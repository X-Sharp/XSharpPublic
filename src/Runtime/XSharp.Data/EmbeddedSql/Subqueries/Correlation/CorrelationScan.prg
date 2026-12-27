//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STRUCTURE SqlCorrelationScan
    INTERNAL Remainder AS SqlExpressionContext
    INTERNAL DirectScope AS SqlAliasScope
    INTERNAL KeyPlans AS List<SqlExpressionPlan>
    INTERNAL Positions AS INT[]
    INTERNAL OuterField AS SqlNameExpressionContext
    INTERNAL Scope AS SqlCorrelationScope
    INTERNAL UseOuterFilter AS LOGIC
    INTERNAL ExistsOnly AS LOGIC
    INTERNAL Counts AS SqlHashMap<USUAL>
END STRUCTURE

// Only complete physical matches are reusable. Each consumer still applies its own residual.
INTERNAL SEALED CLASS SqlCorrelationRecords
    INTERNAL Parent AS IRdd
    INTERNAL Child AS IRdd
    INTERNAL ParentField AS LONG
    INTERNAL ChildField AS LONG
    INTERNAL ParentCount AS LONG
    INTERNAL ChildCount AS LONG
    INTERNAL Tag AS LONG
    INTERNAL Candidates AS List<LONG>
    INTERNAL Records AS List<LONG>
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD CanReuseOuterRecords(scope AS SqlCorrelationScope, rdd AS IRdd) AS LOGIC
        RETURN Object.ReferenceEquals(scope:OuterSource, rdd) .AND. !SetDeleted() .AND. ;
            DbTransactionManager.CurrentLevel == 0 .AND. SqlSourceStability.IsStableProbeSource(rdd) .AND. ;
            rdd:RecCount == scope:OuterCount

    PRIVATE STATIC METHOD CollectCorrelationRange(rdd AS IRdd, bounds AS SqlRangeBounds, rows AS List<LONG>) AS LOGIC
        // Avoid last-key seeks over unbounded duplicate runs. For (low, high] let WHERE discard low.
        IF bounds:HasLower .AND. bounds:HasUpper .AND. bounds:UpperInclusive
            bounds:LowerInclusive := TRUE
        ENDIF
        RETURN SqlWorkarea.RunIndexProbe(rdd, { =>
            TRY
                VAR descending := SqlCdxProbe.IsDescendingOrder(rdd, bounds:OrderNumber)
                VAR fromTop := (!bounds:HasLower .OR. (bounds:HasUpper .AND. bounds:LowerInclusive)) != descending
                VAR step := IIF(fromTop, 1, -1)
                VAR ordinal := bounds:RangeField:Ordinal
                SqlIndexHelper.PositionIndex(rdd, fromTop, descending, bounds)
                DO WHILE !rdd:BoF .AND. !rdd:EoF .AND. bounds:ContainsKey(USUAL{rdd:GetValue(ordinal)})
                    IF rows:Count == SqlCdxProbe.SmallCandidateLimit
                        RETURN FALSE
                    ENDIF
                    rows:Add((LONG)rdd:RecNo)
                    // Reject broad ranges in one skip without penalizing the shortest runs.
                    IF rows:Count == 8
                        VAR current := rdd:RecNo
                        SqlWorkarea.SkipChecked(rdd, step * (SqlCdxProbe.SmallCandidateLimit + 1 - rows:Count))
                        IF !rdd:BoF .AND. !rdd:EoF .AND. bounds:ContainsKey(USUAL{rdd:GetValue(ordinal)})
                            RETURN FALSE
                        ENDIF
                        SqlWorkarea.GoToChecked(rdd, current)
                    ENDIF
                    SqlWorkarea.SkipChecked(rdd, step)
                ENDDO
                RETURN TRUE
            CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
                RETURN FALSE
            END TRY
        }, bounds:OrderNumber)

    // Only a definite FALSE in the leading conjunct can exclude an outer row.
    // The full WHERE still runs in its original order.
    PRIVATE STATIC METHOD CorrelationOuterRecords(scope AS SqlCorrelationScope, rdd AS IRdd, records AS LONG) AS List<LONG>
        VAR leading := SqlExpressionContext.Unwrap(scope:OuterPredicate)
        IF leading == NULL
            RETURN IIF(scope:OuterRecords != NULL .AND. CanReuseOuterRecords(scope, rdd), scope:OuterRecords, NULL)
        ENDIF
        scope:OuterPredicate := NULL
        LOCAL adjacent := NULL AS SqlExpressionContext
        DO WHILE leading IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
            adjacent := SqlExpressionContext.Unwrap(pair:Right)
            leading := SqlExpressionContext.Unwrap(pair:Left)
        ENDDO
        IF !SqlBitmapAccess.SupportsCdxProbes(rdd, records) .OR. !CanSkipPredicate(leading, scope:AliasScope, SqlPredicateUse.Prefix)
            RETURN NULL
        ENDIF
        VAR term := QueryOptimizer.SelectPoints(leading, NULL, scope:AliasScope, rdd)
        IF term == NULL
            VAR leaves := List<SqlExpressionContext>{2}
            leaves:Add(leading)
            IF leading IS SqlCompareExpressionContext .AND. adjacent IS SqlCompareExpressionContext .AND. ;
               CanSkipPredicate(adjacent, scope:AliasScope, SqlPredicateUse.Prefix)
                leaves:Add(adjacent)
            ENDIF
            VAR terms := QueryOptimizer.SelectTerms(NULL, NULL, scope:AliasScope, rdd, OUT VAR _, leaves)
            IF terms == NULL .OR. terms:Count == 0
                RETURN NULL
            ENDIF
            term := terms[0]:Probe
        ENDIF
        IF (term:Keys != NULL .AND. term:Keys:Count > SqlCdxProbe.SmallCandidateLimit) .OR. ;
           !QueryOptimizer.BindSelectRange(term:Bounds)
            RETURN NULL
        ENDIF
        VAR rows := List<LONG>{}
        VAR complete := IIF(term:IsPoint, SqlBitmapAccess.CollectPointRecords(rdd, term, rows), ;
            CollectCorrelationRange(rdd, term:Bounds, rows))
        IF !complete .OR. rows:Count > SqlCdxProbe.SmallCandidateLimit .OR. rdd:RecCount != records .OR. ;
           !SqlJoinHashLookup.ValidateRecords(rdd, rows)
            RETURN NULL
        ENDIF
        scope:OuterSource := rdd
        scope:OuterCount := records
        scope:OuterRecords := rows
        RETURN rows

    // COUNT(*) can use ranks for long duplicate runs. Keep short runs for other projections.
    PRIVATE STATIC METHOD CollectCorrelationCounts(rdd AS IRdd, bounds AS SqlRangeBounds, lookup AS SqlJoinHashLookup, ;
        records AS LONG, limit AS LONG, rows AS List<LONG>, counts AS SqlHashMap<USUAL>, spans OUT INT) AS LOGIC
        spans := 0
        TRY
            VAR field := bounds:RangeField
            VAR keys := SortedDictionary<OBJECT, USUAL[]>{}
            IF !lookup:TryGetKeys(OUT VAR input)
                RETURN FALSE
            ENDIF
            FOREACH VAR key IN input
                IF !SqlJoinIndexProbe.TryNormalize(rdd, field, bounds:OrderNumber, key[1], OUT VAR normalized)
                    RETURN FALSE
                ENDIF
                keys:Add(QueryOptimizer.BuildCanonicalDedupeKey(field:FieldTypeStr, normalized), key)
            NEXT
            VAR runs := SqlPointRuns{}
            VAR reverse := SqlCdxProbe.IsDescendingOrder(rdd, bounds:OrderNumber)
            LOCAL collect := { rec => rows:Add(rec) } AS Action<LONG>
            FOREACH VAR item IN keys
                VAR start := rows:Count
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelationIndexProbes)
                VAR complete := SqlIndexHelper.TryCollectEqualitySeekRecNos(item:Key, Math.Min(SqlCdxProbe.SmallCandidateLimit, limit - start), ;
                    collect, field:Name, field:Ordinal, reverse)
                VAR hits := rows:Count - start
                VAR count := SqlCdxProbe.MeasurePointRun(rdd, bounds, item:Key, records, hits, complete, REF runs)
                IF count > hits
                    // A verified span owns the extra lookahead. Keep the full budget for the next key.
                    rows:RemoveAt(rows:Count - 1)
                ENDIF
                IF count < 0 .OR. rows:Count > limit
                    RETURN FALSE
                ENDIF
                counts:Add(item:Value, count)
            NEXT
            spans := runs:SpanCount
            RETURN SqlJoinHashLookup.ValidateRecords(rdd, rows)
        CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
            RETURN FALSE
        END TRY

    // Publish only a complete trial. A failed trial must leave every accumulator empty.
    PRIVATE STATIC METHOD CorrelationRecords(scan AS SqlCorrelationScan, innerRdd AS IRdd, records AS LONG, bitmap AS RecordBitmap) AS List<LONG>
        IF !SqlBitmapAccess.SupportsCdxProbes(innerRdd, records)
            RETURN NULL
        ENDIF
        VAR outerField := SqlFieldBinding.ResolveSelectField(scan:OuterField, scan:Scope:AliasScope, OUT VAR outerRdd, TRUE)
        IF !SqlKeySemantics.SupportsOrderedKey(outerField) .OR. !StableCorrelationSources(outerRdd, innerRdd)
            RETURN NULL
        ENDIF
        VAR field := innerRdd:GetField(scan:Positions[scan:Positions:Length])
        IF field:FieldType != outerField:FieldType .OR. field:Flags:HasFlag(DBFFieldFlags.Nullable)
            RETURN NULL
        ENDIF
        VAR population := bitmap?:CountMatches() ?? records
        IF population < SqlBitmapAccess.MinCdxProbeRows
            RETURN NULL
        ENDIF
        VAR outerCount := (LONG)outerRdd:RecCount
        VAR filtered := !SparseJoinKeys(population, outerCount)
        IF filtered .AND. (!scan:UseOuterFilter .OR. (scan:Scope:OuterPredicate == NULL .AND. scan:Scope:OuterRecords == NULL))
            RETURN NULL
        ENDIF
        VAR bounds := SqlRangeBounds{}{TableName := innerRdd:Alias, FieldName := field:Name, RangeField := field}
        IF !QueryOptimizer.BindSelectRange(bounds)
            RETURN NULL
        ENDIF
        LOCAL selected := NULL AS List<LONG>
        IF filtered
            selected := CorrelationOuterRecords(scan:Scope, outerRdd, outerCount)
            IF selected == NULL .OR. !SparseJoinKeys(population, selected:Count)
                RETURN NULL
            ENDIF
        ENDIF
        VAR order := bounds:OrderNumber
        VAR cached := scan:Scope:LastLookup
        IF cached != NULL .AND. Object.ReferenceEquals(cached:Parent, outerRdd) .AND. Object.ReferenceEquals(cached:Child, innerRdd) .AND. ;
           cached:ParentField == outerField:Ordinal .AND. cached:ChildField == field:Ordinal .AND. cached:Tag == order .AND. ;
           cached:ParentCount == outerCount .AND. cached:ChildCount == records .AND. Object.ReferenceEquals(cached:Candidates, selected)
            IF cached:Records:Count > population
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelationIndexReuses)
            RETURN cached:Records
        ENDIF
        LOCAL candidates := NULL AS Func<IList<LONG>>
        IF selected != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelationOuterSelections)
            candidates := { => selected }
        ENDIF
        USING VAR lookup := SqlJoinHashLookup{scan:KeyPlans}
        IF !SqlWorkarea.RunIndexProbe(outerRdd, { => lookup:CollectLeftKeys(outerRdd, candidates) }) .OR. ;
           !lookup:CanEnumerate .OR. outerRdd:RecCount != outerCount
            RETURN NULL
        ENDIF
        VAR rows := List<LONG>{lookup:KeyCount}
        // Cap speculative work for a few hot keys even on a very large table.
        VAR limit := Math.Min(population >> 3, Math.Max(2, lookup:KeyCount) * SqlCdxProbe.SmallCandidateLimit)
        VAR firstOnly := scan:ExistsOnly .AND. scan:Remainder == NULL
        VAR spans := 0
        IF lookup:KeyCount > 0 .AND. (!SqlWorkarea.RunIndexProbe(innerRdd, { =>
            IF scan:Counts != NULL
                RETURN CollectCorrelationCounts(innerRdd, bounds, lookup, records, limit, rows, scan:Counts, OUT spans)
            ENDIF
            RETURN lookup:CollectOuterRecords(innerRdd, field, order, limit, rows, ;
                REF SqlOptimizationDiagnostics.CorrelationIndexProbes, firstOnly)
        }, order) .OR. innerRdd:RecCount != records)
            scan:Counts?:Clear()
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelationIndexFallbacks)
            RETURN NULL
        ENDIF
        IF firstOnly
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.CorrelationFirstHits, rows:Count)
        ELSEIF spans > 0
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.CorrelationSpanCounts, spans)
        ELSE
            scan:Scope:LastLookup := SqlCorrelationRecords{}{Parent := outerRdd, Child := innerRdd, ;
                ParentField := outerField:Ordinal, ChildField := field:Ordinal, Tag := order, ;
                ParentCount := outerCount, ChildCount := records, Candidates := selected, Records := rows}
        ENDIF
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelationIndexPlans)
        System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.CorrelationIndexRows, rows:Count)
        RETURN rows

    PRIVATE STATIC METHOD ScanInnerTableForCorrelation(query AS FoxSelectContext, scan AS SqlCorrelationScan, ;
        onRow AS Action<USUAL[]>) AS VOID
        VAR innerTable := (STRING)query:TableList[0]
        VAR innerAliases := query:TableAliases
        VAR remainder := scan:Remainder
        IF !SqlSubqueryPosition.TryEnter(innerTable, OUT VAR position, OUT VAR innerRdd)
            RETURN
        ENDIF
        TRY
            LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG
            IF recordCount <= 0
                RETURN
            ENDIF

            LOCAL predicate := NULL AS SqlExpressionPlan
            LOCAL bitmap := NULL AS RecordBitmap
            LOCAL useDirectBitmap := FALSE AS LOGIC
            LOCAL respectDeleted := SetDeleted() AS LOGIC
            IF remainder != NULL
                predicate := SqlExpressionExecutor.CompilePredicate(remainder, ;
                    SqlExpressionEvaluationContext{innerAliases}{DirectFieldScope := scan:DirectScope})
                VAR candidate := CandidatePredicate(remainder, scan:DirectScope ?? SqlAliasScope{innerAliases}, NULL, TRUE)
                VAR candidateBitmap := SqlBitmapAccess.SingleTableCandidates(candidate, IIF(candidate == remainder, predicate, NULL), ;
                    innerAliases, innerRdd, recordCount, innerTable)
                IF candidateBitmap != NULL .AND. !candidateBitmap:IsAllMatch()
                    bitmap := candidateBitmap
                    IF bitmap:NextMatch(1) == 0
                        RETURN
                    ENDIF
                    useDirectBitmap := SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd)
                ENDIF
            ENDIF

            LOCAL rows := NULL AS List<LONG>
            IF (bitmap == NULL .OR. useDirectBitmap) .AND. !respectDeleted .AND. scan:OuterField != NULL
                rows := CorrelationRecords(scan, innerRdd, recordCount, bitmap)
                IF rows != NULL .AND. bitmap != NULL
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CorrelationBitmapProbes)
                ENDIF
                IF scan:Counts != NULL .AND. scan:Counts:Count > 0
                    RETURN
                ENDIF
            ENDIF
            VAR positions := scan:Positions
            VAR values := USUAL[]{positions:Length}
            VAR firstKey := positions:Length - scan:KeyPlans:Count + 1
            VAR direct := rows != NULL .OR. useDirectBitmap
            VAR index := 0
            VAR rec := 0
            IF !direct
                SqlWorkarea.GoTopChecked(innerRdd)
            ENDIF
            DO WHILE TRUE
                IF rows != NULL
                    IF index == rows:Count
                        EXIT
                    ENDIF
                    rec := rows[index]
                    index++
                    // Sibling subqueries can reuse these records with a different residual.
                    IF bitmap != NULL .AND. bitmap:GetMatchState(rec) != RecordBitmap.RecordMatchState.Match
                        LOOP
                    ENDIF
                ELSEIF useDirectBitmap
                    rec := bitmap:NextMatch(rec + 1)
                    IF rec == 0
                        EXIT
                    ENDIF
                ELSEIF innerRdd:EoF
                    EXIT
                ENDIF
                VAR visible := IIF(direct, SqlWorkarea.PositionVisibleRecord(innerRdd, rec, respectDeleted), ;
                    bitmap == NULL .OR. bitmap:GetMatchState((LONG)innerRdd:RecNo) == RecordBitmap.RecordMatchState.Match)
                IF visible .AND. (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                    VAR valid := TRUE
                    FOR VAR i := 1 TO positions:Length
                        VAR value := SqlValue.FromField(innerRdd:GetValue(positions[i]))
                        values[i] := value
                        IF i >= firstKey .AND. value:IsNull
                            valid := FALSE
                        ENDIF
                    NEXT
                    IF valid
                        onRow(values)
                    ENDIF
                ENDIF
                IF !direct
                    SqlWorkarea.SkipChecked(innerRdd, 1)
                ENDIF
            ENDDO
        FINALLY
            position:Restore()
        END TRY
        RETURN
END CLASS

END NAMESPACE
