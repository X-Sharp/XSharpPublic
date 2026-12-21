//
// Copyright (c) XSharp B.V.  All Rights Reserved.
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
    INTERNAL Counts AS Dictionary<USUAL[], USUAL>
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

// Reading RecNo can force a pending relation and fail after the work area changed.
INTERNAL STRUCTURE SqlSubqueryPosition
    PRIVATE _area AS SqlWorkAreaScope
    PRIVATE _record AS LONG
    PRIVATE _bof AS LOGIC
    PRIVATE _eof AS LOGIC
    PRIVATE _found AS LOGIC

    INTERNAL STATIC METHOD TryEnter(table AS STRING, position OUT SqlSubqueryPosition, rdd OUT IRdd) AS LOGIC
        position := SqlSubqueryPosition{}
        IF !SqlWorkAreaScope.TryEnter(table, OUT position:_area, OUT rdd)
            RETURN FALSE
        ENDIF
        TRY
            position:_record := (LONG)rdd:RecNo
            position:_bof := rdd:BoF
            position:_eof := rdd:EoF
            position:_found := rdd:Found
        CATCH
            position:_area:Restore()
            THROW
        END TRY
        RETURN TRUE

    INTERNAL METHOD Restore(rdd AS IRdd) AS VOID
        SqlEngine.RestoreSourcePosition(rdd, SELF:_record, SELF:_bof, SELF:_eof, SELF:_area)
        rdd:Found := SELF:_found
        RETURN
END STRUCTURE

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD CanOptimizeSubqueries(outerScope := NULL AS SqlCorrelationScope) AS LOGIC
        RETURN RuntimeState.Optimize .AND. SqlOptimizationsEnabled() .AND. ;
            (outerScope == NULL .OR. !outerScope:HasVolatileExpressions)

    INTERNAL STATIC METHOD RestoreSourcePosition(rdd AS IRdd, savedRecNo AS LONG, ;
        wasBof AS LOGIC, wasEof AS LOGIC, areaScope AS SqlWorkAreaScope) AS VOID
        TRY
            RestoreRecordPosition(rdd, savedRecNo, wasBof, wasEof)
        FINALLY
            areaScope:Restore()
        END TRY
        RETURN

    INTERNAL STATIC METHOD RestoreRecordPosition(oRdd AS IRdd, savedRecNo AS LONG, ;
        wasBof AS LOGIC, wasEof AS LOGIC) AS VOID
        IF oRdd == NULL
            RETURN
        ENDIF
        IF wasBof .AND. wasEof
            IF oRdd IS Workarea VAR area .AND. area:HasActiveFilter
                // Finish a filtered GoTop at EOF. SkipFilter restores BOF without
                // executing the caller's filter or rescanning a hidden table.
                SqlWorkarea.GoToChecked(oRdd, 0)
                area:Top := TRUE
                IF !oRdd:SkipFilter(1)
                    SqlWorkarea.ThrowRddError("Restore filtered position", oRdd:Alias)
                ENDIF
            ELSE
                SqlWorkarea.GoTopFiltered(oRdd)
            ENDIF
        ELSEIF wasBof
            SqlWorkarea.GoTopFiltered(oRdd)
            SqlWorkarea.SkipFiltered(oRdd, -1)
        ELSEIF wasEof
            SqlWorkarea.GoBottomChecked(oRdd)
            SqlWorkarea.SkipChecked(oRdd, 1)
        ELSE
            SqlWorkarea.GoToChecked(oRdd, (DWORD)savedRecNo)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD CanUseSubqueryOutput(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind) AS LOGIC
        IF query:DerivedTables:Count != 0 .OR. query:GroupByItems:Count != 0 .OR. query:HavingClause != NULL .OR. ;
           query:OrderByClause:Count != 0 .OR. query:UnionBranches:Count != 0 .OR. ;
           query:TopExpression != NULL .OR. !String.IsNullOrEmpty(query:TopCount)
            RETURN FALSE
        ENDIF
        IF kind == SqlInMemorySubqueryKind.Exists
            RETURN !query:IsDistinct .AND. !query:SelectList:Any({ item => SqlExpressionAnalysis.Analyze(item):ContainsSubquery })
        ENDIF
        RETURN query:TableList:Count > 1 .AND. CanOptimizeSubqueries() .AND. ;
            UnwrapParens(query:SelectList[0]) IS SqlNameExpressionContext .AND. HasStableJoinExpressions(query)

    PRIVATE STATIC METHOD CanReadJoinedValue(query AS FoxSelectContext, aliases AS SqlAliasScope, ;
        plan AS SqlSelectOutputPlan) AS LOGIC
        IF plan:HasDynamicProjections
            RETURN FALSE
        ENDIF
        // Bypass the output DBF only for fields that need no conversion on write.
        VAR field := EarlyExitField(query:SelectList[0], aliases, TRUE)
        VAR column := plan:FieldList[1]
        IF field == NULL .OR. field:FieldType != column:FieldType .OR. ;
           field:Length != column:Width .OR. field:Decimals != column:Decimals
            RETURN FALSE
        ENDIF
        SWITCH field:FieldType
        CASE DbFieldType.Integer
        CASE DbFieldType.Logic
        CASE DbFieldType.Date
        CASE DbFieldType.Currency
        CASE DbFieldType.Double
            RETURN HasStableJoinSources(query)
        CASE DbFieldType.DateTime
            // DBFVFP stores whole seconds and converts blank timestamps to NULL in nullable fields.
            RETURN !plan:Projections[0]:IsNullable .AND. HasStableJoinSources(query, TRUE)
        END SWITCH
        RETURN FALSE

    PRIVATE STATIC METHOD HasStableJoinSources(query AS FoxSelectContext, vfpOnly := FALSE AS LOGIC) AS LOGIC
        FOREACH VAR tableName IN query:TableList
            VAR rdd := SqlWorkarea.TryGetRdd(tableName)
            IF !IsStableJoinSource(rdd) .OR. ;
               (vfpOnly .AND. !String.Equals(rdd:Driver, SqlDatabaseAdapter.VfpDriver, StringComparison.OrdinalIgnoreCase))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD PrepareExistsSelect(query AS FoxSelectContext, aliases AS SqlAliasScope, ;
        subquery REF SqlSubqueryCursorExecution) AS FoxSelectContext
        ValidateExistsProjection(query, aliases)
        // A full scan may still be necessary, but its projection is never used.
        IF !CanStopJoinedExists(query, aliases)
            subquery := NULL
        ENDIF
        VAR branch := CopySelectBranch(query, query:TargetCursor)
        branch:SelectList := List<SqlExpressionContext>{}
        branch:SelectList:Add(SqlLiteralExpressionContext{} { Token := XSqlLexer{"1"}:NextToken() })
        branch:FieldSelectionList := NULL
        RETURN branch

    PRIVATE STATIC METHOD CanStopJoinedExists(query AS FoxSelectContext, aliases AS SqlAliasScope) AS LOGIC
        IF query:TableList:Count < 2 .OR. !CanOptimizeSubqueries() .OR. !HasStableJoinSources(query) .OR. ;
           !IsSafeEarlyExitPredicate(query:WhereClause, aliases)
            RETURN FALSE
        ENDIF
        // Simple two-table joins also support lexical references in ON.
        RETURN HasSafeJoinPredicates(query, aliases, ;
            query:TableList:Count > 2 .OR. query:HasNestedJoinGroups .OR. HasOuterJoin(query))

    // DISTINCT, GROUP BY and UNION evaluate projections. Even a pure cast can fail.
    PRIVATE STATIC METHOD CanSkipMaterializedExistsProjection(query AS FoxSelectContext) AS LOGIC
        VAR aliases := SqlAliasScope{query:TableAliases}
        RETURN !query:SelectList:Any({ item => !(item IS SqlWildcardExpressionContext) .AND. ;
            SafeOperandType(item, aliases) == NULL })

    PRIVATE STATIC METHOD ValidateExistsProjection(query AS FoxSelectContext, ;
        aliasScope := NULL AS IDictionary<STRING,STRING>) AS VOID
        VAR source := (STRING)query:TableList[0]
        LOCAL effectiveAliases := IIF(aliasScope != NULL, aliasScope, ;
            (IDictionary<STRING,STRING>)query:TableAliases) AS IDictionary<STRING,STRING>
        FOREACH VAR item IN query:SelectList
            ValidateExistsProjectionExpression(item, query:TableAliases, effectiveAliases, source)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ValidateExistsProjectionExpression(expression AS SqlExpressionContext, ;
        ownAliases AS Dictionary<STRING,STRING>, aliases AS IDictionary<STRING,STRING>, source AS STRING) AS VOID
        IF expression IS SqlNameExpressionContext VAR field .AND. !field:IsMemoryVariable(aliases)
            IF String.IsNullOrEmpty(field:Table)
                IF aliases IS SqlAliasScope VAR scopedAliases
                    IF !scopedAliases:TryResolveUnqualifiedTable(field:Name, OUT VAR _, OUT VAR _, TRUE) .AND. ;
                       !XSharp.MemVar.TryGet(field:Name, OUT VAR _)
                        THROW Error{"EXISTS projection column not found: " + field:Name}
                    ENDIF
                ELSE
                    VAR sourceRdd := SqlWorkarea.TryGetRdd(source)
                    IF (sourceRdd == NULL .OR. sourceRdd:FieldIndex(field:Name) == 0) .AND. !XSharp.MemVar.TryGet(field:Name, OUT VAR _)
                        THROW Error{"EXISTS projection column not found: " + field:Name}
                    ENDIF
                ENDIF
            ELSE
                VAR tableName := ResolveSourceTable(field:Table, aliases)
                VAR tableRdd := SqlWorkarea.TryGetRdd(tableName)
                IF tableRdd == NULL .OR. tableRdd:FieldIndex(field:Name) == 0
                    THROW Error{"EXISTS projection column not found: " + field:Name}
                ENDIF
            ENDIF
        ELSEIF expression IS SqlWildcardExpressionContext VAR wildcard .AND. ;
               !String.IsNullOrEmpty(wildcard:Table) .AND. !ownAliases:ContainsKey(wildcard:Table)
            THROW Error{"Invalid EXISTS projection alias: " + wildcard:Table}
        ENDIF
        expression:ForEachChild({ child => ValidateExistsProjectionExpression(child, ownAliases, aliases, source) })
        RETURN

    PRIVATE STATIC METHOD TryCollectSimpleGroupColumns(query AS FoxSelectContext, innerTable AS STRING, ;
        groupColumns OUT HashSet<STRING>) AS LOGIC
        groupColumns := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
        IF innerRdd == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR groupItem IN query:GroupByItems
            VAR unwrapped := UnwrapParens(groupItem)
            IF !(unwrapped IS SqlNameExpressionContext VAR field) .OR. field:IsMemoryVariable(query:TableAliases)
                RETURN FALSE
            ENDIF
            IF !String.IsNullOrEmpty(field:Table)
                VAR resolved := ResolveSourceTable(field:Table, query:TableAliases)
                IF !String.Equals(resolved, innerTable, StringComparison.OrdinalIgnoreCase)
                    RETURN FALSE
                ENDIF
            ENDIF
            IF innerRdd:FieldIndex(field:Name) <= 0
                RETURN FALSE
            ENDIF
            groupColumns:Add(field:Name)
        NEXT
        RETURN TRUE

    // Bind only within the current SELECT. Inherited NULLs require live alias resolution.
    PRIVATE STATIC METHOD CanBindSubqueryFields(owner AS SqlCorrelationScope, query AS FoxSelectContext) AS LOGIC
        IF owner == NULL .OR. owner:Parent != NULL .OR. owner:IsDml .OR. owner:NullExtendedTables != NULL .OR. ;
           !CanOptimizeSubqueries(owner) .OR. DbTransactionManager.CurrentLevel != 0
            RETURN FALSE
        ENDIF
        FOREACH VAR table IN owner:OwnAliases:Values
            IF !CanBindSubquerySource(SqlWorkarea.TryGetRdd(table))
                RETURN FALSE
            ENDIF
        NEXT
        FOREACH VAR table IN query:TableList
            IF !CanBindSubquerySource(SqlWorkarea.TryGetRdd(table))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD CanBindSubquerySource(rdd AS IRdd) AS LOGIC
        RETURN IsBuiltinDbf(rdd) .AND. IsStableDbfSource(rdd) .AND. !IsMemoryVariableAlias(rdd)

    // Bind all evaluator kinds to the same inner field order. IN reads its value first.
    PRIVATE STATIC METHOD TryBindCorrelation(query AS FoxSelectContext, outerScope AS SqlCorrelationScope, ;
        allowProbe AS LOGIC, scan OUT SqlCorrelationScan, valuePosition := 0 AS INT) AS LOGIC
        scan := SqlCorrelationScan{}
        VAR pairs := List<SqlEqualityKeyFieldPair>{}
        scan:Remainder := ExtractCorrelatedKeyEqualities(query:WhereClause, query:TableAliases, outerScope, pairs)
        IF pairs:Count == 0 .OR. HasExternalSubqueryDependency(scan:Remainder, query:TableAliases, outerScope, NULL, FALSE, query)
            RETURN FALSE
        ENDIF

        VAR innerTable := (STRING)query:TableList[0]
        VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
        IF innerRdd == NULL
            RETURN FALSE
        ENDIF
        VAR innerScope := SqlAliasScope{query:TableAliases}
        VAR context := SqlExpressionEvaluationContext{outerScope:AliasScope, NULL, NULL, NULL, outerScope:NullExtendedTables}
        IF CanBindSubqueryFields(outerScope, query)
            context:DirectFieldScope := outerScope:AliasScope
            scan:DirectScope := innerScope
        ENDIF
        scan:KeyPlans := List<SqlExpressionPlan>{pairs:Count}
        VAR offset := IIF(valuePosition > 0, 1, 0)
        scan:Positions := INT[]{pairs:Count + offset}
        IF offset > 0
            scan:Positions[1] := valuePosition
        ENDIF
        FOREACH VAR pair IN pairs
            IF !String.Equals(pair:InnerTable, innerTable, StringComparison.OrdinalIgnoreCase) .OR. !pair:Compatible
                RETURN FALSE
            ENDIF
            LOCAL plan AS SqlExpressionPlan
            TRY
                plan := SqlExpressionExecutor.CompileValue(pair:OuterField, context)
            CATCH failure AS Exception
                IF SqlIndexHelper.IsFatalOrStorageException(failure)
                    THROW
                ENDIF
                RETURN FALSE
            END TRY
            VAR pos := (INT)innerRdd:FieldIndex(pair:InnerField:Name)
            IF plan == NULL .OR. pos <= 0
                RETURN FALSE
            ENDIF
            scan:KeyPlans:Add(plan)
            scan:Positions[scan:KeyPlans:Count + offset] := pos
        NEXT
        // A global aggregate can project or test a group even with no physical input row.
        IF allowProbe .AND. pairs:Count == 1 .AND. query:GroupByItems:Count == 0 .AND. ;
           IsSafeEarlyExitPredicate(scan:Remainder, innerScope) .AND. ;
           (outerScope:OutputQuery == NULL .OR. !IsAggregateSelect(outerScope:OutputQuery))
            scan:OuterField := pairs[0]:OuterField
            scan:Scope := outerScope
            scan:UseOuterFilter := TRUE
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD StableCorrelationSources(outerRdd AS IRdd, innerRdd AS IRdd) AS LOGIC
        IF Object.ReferenceEquals(outerRdd, innerRdd) .OR. SetDeleted() .OR. DbTransactionManager.CurrentLevel > 0 .OR. ;
           !IsStableDbfSource(outerRdd) .OR. !IsStableDbfSource(innerRdd) .OR. ;
           IsMemoryVariableAlias(outerRdd) .OR. IsMemoryVariableAlias(innerRdd) .OR. ;
           !SqlWorkarea.IsWorkareaUnfilteredUnordered(outerRdd) .OR. !SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd)
            RETURN FALSE
        ENDIF
        VAR storage := SqlDatabaseAdapter.CursorStorage(outerRdd)
        RETURN storage == NULL .OR. !Object.ReferenceEquals(storage, SqlDatabaseAdapter.CursorStorage(innerRdd))

    PRIVATE STATIC METHOD CanReuseOuterRecords(scope AS SqlCorrelationScope, rdd AS IRdd) AS LOGIC
        RETURN Object.ReferenceEquals(scope:OuterSource, rdd) .AND. !SetDeleted() .AND. ;
            DbTransactionManager.CurrentLevel == 0 .AND. IsStableDbfSource(rdd) .AND. ;
            SqlWorkarea.IsWorkareaUnfilteredUnordered(rdd) .AND. rdd:RecCount == scope:OuterCount

    PRIVATE STATIC METHOD CollectCorrelationRange(rdd AS IRdd, bounds AS SqlRangeBounds, rows AS List<LONG>) AS LOGIC
        // Avoid last-key seeks over unbounded duplicate runs. For (low, high] let WHERE discard low.
        IF bounds:HasLower .AND. bounds:HasUpper .AND. bounds:UpperInclusive
            bounds:LowerInclusive := TRUE
        ENDIF
        RETURN RunIndexProbe(rdd, { =>
            TRY
                VAR descending := SqlCdxProbe.IsDescendingOrder(rdd, bounds:OrderNumber)
                VAR fromTop := (!bounds:HasLower .OR. (bounds:HasUpper .AND. bounds:LowerInclusive)) != descending
                VAR step := IIF(fromTop, 1, -1)
                VAR ordinal := bounds:RangeField:Ordinal
                SqlIndexHelper.PositionIndex(rdd, fromTop, descending, bounds)
                DO WHILE !rdd:BoF .AND. !rdd:EoF .AND. bounds:ContainsKey(USUAL{rdd:GetValue(ordinal)})
                    IF rows:Count == SmallCandidateLimit
                        RETURN FALSE
                    ENDIF
                    rows:Add((LONG)rdd:RecNo)
                    // Reject broad ranges in one skip without penalizing the shortest runs.
                    IF rows:Count == 8
                        VAR current := rdd:RecNo
                        SqlWorkarea.SkipChecked(rdd, step * (SmallCandidateLimit + 1 - rows:Count))
                        IF !rdd:BoF .AND. !rdd:EoF .AND. bounds:ContainsKey(USUAL{rdd:GetValue(ordinal)})
                            RETURN FALSE
                        ENDIF
                        SqlWorkarea.GoToChecked(rdd, current)
                    ENDIF
                    SqlWorkarea.SkipChecked(rdd, step)
                ENDDO
                RETURN TRUE
            CATCH failure AS Exception WHEN !SqlIndexHelper.IsFatalOrStorageException(failure)
                RETURN FALSE
            END TRY
        }, bounds:OrderNumber)

    // Only a definite FALSE in the leading conjunct can exclude an outer row.
    // The full WHERE still runs in its original order.
    PRIVATE STATIC METHOD CorrelationOuterRecords(scope AS SqlCorrelationScope, rdd AS IRdd, records AS LONG) AS List<LONG>
        VAR leading := UnwrapParens(scope:OuterPredicate)
        IF leading == NULL
            RETURN IIF(scope:OuterRecords != NULL .AND. CanReuseOuterRecords(scope, rdd), scope:OuterRecords, NULL)
        ENDIF
        scope:OuterPredicate := NULL
        LOCAL adjacent := NULL AS SqlExpressionContext
        DO WHILE leading IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
            adjacent := UnwrapParens(pair:Right)
            leading := UnwrapParens(pair:Left)
        ENDDO
        IF !SupportsCdxProbes(rdd, records) .OR. !CanSkipPredicate(leading, scope:AliasScope, SqlPredicateUse.Prefix)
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
            term := terms[0]
        ENDIF
        IF (term:Keys != NULL .AND. term:Keys:Count > SmallCandidateLimit) .OR. ;
           !QueryOptimizer.BindSelectRange(term:Bounds)
            RETURN NULL
        ENDIF
        VAR rows := List<LONG>{}
        VAR complete := IIF(term:IsPoint, CollectPointRecords(rdd, term, rows), ;
            CollectCorrelationRange(rdd, term:Bounds, rows))
        IF !complete .OR. rows:Count > SmallCandidateLimit .OR. rdd:RecCount != records .OR. ;
           !SqlJoinHashLookup.ValidateRecords(rdd, rows)
            RETURN NULL
        ENDIF
        scope:OuterSource := rdd
        scope:OuterCount := records
        scope:OuterRecords := rows
        RETURN rows

    // COUNT(*) can use ranks for long duplicate runs. Keep short runs for other projections.
    PRIVATE STATIC METHOD CollectCorrelationCounts(rdd AS IRdd, bounds AS SqlRangeBounds, lookup AS SqlJoinHashLookup, ;
        records AS LONG, limit AS LONG, rows AS List<LONG>, counts AS Dictionary<USUAL[], USUAL>, spans OUT INT) AS LOGIC
        spans := 0
        TRY
            VAR field := bounds:RangeField
            VAR keys := SortedDictionary<OBJECT, USUAL[]>{}
            FOREACH VAR key IN lookup:Keys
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
                VAR complete := SqlIndexHelper.TryCollectEqualitySeekRecNos(item:Key, Math.Min(SmallCandidateLimit, limit - start), ;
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
        CATCH failure AS Exception WHEN !SqlIndexHelper.IsFatalOrStorageException(failure)
            RETURN FALSE
        END TRY

    // Publish only a complete trial. A failed trial must leave every accumulator empty.
    PRIVATE STATIC METHOD CorrelationRecords(scan AS SqlCorrelationScan, innerRdd AS IRdd, records AS LONG, bitmap AS RecordBitmap) AS List<LONG>
        IF !SupportsCdxProbes(innerRdd, records)
            RETURN NULL
        ENDIF
        VAR outerField := ResolveSelectField(scan:OuterField, scan:Scope:AliasScope, OUT VAR outerRdd, TRUE)
        IF !SupportsIndexOrder(outerField) .OR. !StableCorrelationSources(outerRdd, innerRdd)
            RETURN NULL
        ENDIF
        VAR field := innerRdd:GetField(scan:Positions[scan:Positions:Length])
        IF field:FieldType != outerField:FieldType .OR. field:Flags:HasFlag(DBFFieldFlags.Nullable)
            RETURN NULL
        ENDIF
        VAR population := bitmap?:CountMatches() ?? records
        IF population < MinCdxProbeRows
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
        VAR lookup := SqlJoinHashLookup{scan:KeyPlans}
        IF !RunIndexProbe(outerRdd, { => lookup:CollectLeftKeys(outerRdd, candidates) }) .OR. outerRdd:RecCount != outerCount
            RETURN NULL
        ENDIF
        VAR rows := List<LONG>{lookup:KeyCount}
        // Cap speculative work for a few hot keys even on a very large table.
        VAR limit := Math.Min(population >> 3, Math.Max(2, lookup:KeyCount) * SmallCandidateLimit)
        VAR firstOnly := scan:ExistsOnly .AND. scan:Remainder == NULL
        VAR spans := 0
        IF lookup:KeyCount > 0 .AND. (!RunIndexProbe(innerRdd, { =>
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
                    SqlExpressionEvaluationContext{innerAliases, NULL, NULL}{DirectFieldScope := scan:DirectScope})
                VAR candidate := CandidatePredicate(remainder, scan:DirectScope ?? SqlAliasScope{innerAliases}, NULL, TRUE)
                VAR candidateBitmap := SingleTableCandidates(candidate, IIF(candidate == remainder, predicate, NULL), ;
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
                VAR visible := IIF(direct, PositionVisibleSqlRecord(innerRdd, rec, respectDeleted), ;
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
            position:Restore(innerRdd)
        END TRY
        RETURN

    PRIVATE STATIC METHOD TryCollectBranchColumnFieldDefs(branch AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, defs OUT List<SqlFieldDefinition>) AS LOGIC
        defs := List<SqlFieldDefinition>{}
        IF branch == NULL .OR. branch:TableList:Count != 1
            RETURN FALSE
        ENDIF
        VAR branchTable := (STRING)branch:TableList[0]
        IF !Used(branchTable)
            RETURN FALSE
        ENDIF
        VAR branchScope := SqlAliasScope{branch:TableAliases, outerScope?:AliasScope}
        FOREACH VAR item IN branch:SelectList
            IF item IS SqlWildcardExpressionContext VAR wildcard
                IF !String.IsNullOrEmpty(wildcard:Table) .AND. !branch:TableAliases:ContainsKey(wildcard:Table)
                    RETURN FALSE
                ENDIF
                IF !SqlWorkAreaScope.TryEnter(branchTable, OUT VAR areaScope, OUT VAR rdd)
                    RETURN FALSE
                ENDIF
                TRY
                    VAR tableStruct := ReadSqlSchema(rdd)
                    FOR LOCAL col := 1 AS INT TO tableStruct:Length
                        defs:Add(tableStruct[col])
                    NEXT
                FINALLY
                    areaScope:Restore()
                END TRY
            ELSE
                VAR fieldDef := InferScalarProjectionFieldDefinition(item, branchScope, branch:DerivedTables)
                IF fieldDef == NULL
                    RETURN FALSE
                ENDIF
                defs:Add(fieldDef)
            ENDIF
        NEXT
        RETURN defs:Count > 0

    PRIVATE STATIC METHOD AreUnionBranchSchemasCompatible(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, requireSingleColumn AS LOGIC, mergedSingleField OUT SqlFieldDefinition) AS LOGIC
        mergedSingleField := NULL
        IF !TryCollectBranchColumnFieldDefs(query, outerScope, OUT VAR mergedDefs)
            RETURN FALSE
        ENDIF
        IF requireSingleColumn .AND. mergedDefs:Count != 1
            RETURN FALSE
        ENDIF
        FOREACH VAR branch IN query:UnionBranches
            IF !TryCollectBranchColumnFieldDefs(branch, outerScope, OUT VAR branchDefs) .OR. ;
               branchDefs:Count != mergedDefs:Count
                RETURN FALSE
            ENDIF
            FOR LOCAL col := 0 AS INT TO mergedDefs:Count - 1
                IF !TryWidenFieldDefinitions(mergedDefs[col], branchDefs[col], OUT VAR widened)
                    RETURN FALSE
                ENDIF
                mergedDefs[col] := widened
            NEXT
        NEXT
        IF requireSingleColumn
            mergedSingleField := mergedDefs[0]
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD HasSingleBranchExternalReference(branch AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, whereClause AS SqlExpressionContext, localShadow := NULL AS SqlAliasScope) AS LOGIC
        RETURN AnyBranchExpression(branch, whereClause, { expr, allowAliases => ;
            HasExternalSubqueryDependency(expr, branch:TableAliases, outerScope, localShadow, allowAliases, branch) })

    PRIVATE STATIC METHOD AreAllAliasesOpen(aliases AS IDictionary<STRING,STRING>) AS LOGIC
        IF aliases == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR tableName IN aliases:Values
            IF !Used(tableName)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD ExtractCorrelatedKeyEqualities(expression AS SqlExpressionContext, ;
        innerAliases AS IDictionary<STRING,STRING>, outerScope AS SqlCorrelationScope, ;
        keys AS IList<SqlEqualityKeyFieldPair>) AS SqlExpressionContext
        IF expression == NULL .OR. outerScope == NULL
            RETURN expression
        ENDIF
        VAR combinedScope := SqlAliasScope{innerAliases, outerScope:AliasScope}
        LOCAL innerAllOpen := AreAllAliasesOpen(innerAliases) AS LOGIC
        RETURN ExtractCorrelatedKeyEqualitiesCore(expression, combinedScope, innerAllOpen, keys)

    PRIVATE STATIC METHOD ExtractCorrelatedKeyEqualitiesCore(expression AS SqlExpressionContext, ;
        combinedScope AS SqlAliasScope, innerAllOpen AS LOGIC, ;
        keys AS IList<SqlEqualityKeyFieldPair>) AS SqlExpressionContext
        IF expression == NULL
            RETURN NULL
        ENDIF
        IF expression IS SqlParenExpressionContext VAR paren
            VAR residual := ExtractCorrelatedKeyEqualitiesCore(paren:Expr, combinedScope, innerAllOpen, keys)
            IF residual == NULL
                RETURN NULL
            ENDIF
            RETURN SqlParenExpressionContext{} { Open := paren:Open, Expr := residual, Close := paren:Close }
        ENDIF
        IF expression IS SqlLogicExpressionContext VAR logicExpression .AND. logicExpression:Op:Type == XTokenType.AND
            VAR leftResidual := ExtractCorrelatedKeyEqualitiesCore(logicExpression:Left, combinedScope, innerAllOpen, keys)
            VAR rightResidual := ExtractCorrelatedKeyEqualitiesCore(logicExpression:Right, combinedScope, innerAllOpen, keys)
            IF leftResidual == NULL
                RETURN rightResidual
            ELSEIF rightResidual == NULL
                RETURN leftResidual
            ENDIF
            RETURN SqlLogicExpressionContext{} { Left := leftResidual, Op := logicExpression:Op, Right := rightResidual }
        ENDIF
        // Unqualified names can be shadowed by an inner source that has not opened yet.
        IF TryGetEqualityFields(expression, OUT VAR leftField, OUT VAR rightField, OUT VAR extended) .AND. ;
           (innerAllOpen .OR. (!String.IsNullOrEmpty(leftField:Table) .AND. !String.IsNullOrEmpty(rightField:Table))) .AND. ;
           combinedScope:TryResolveField(leftField, OUT VAR leftTable, OUT VAR leftDepth, FALSE) .AND. ;
           combinedScope:TryResolveField(rightField, OUT VAR rightTable, OUT VAR rightDepth, FALSE) .AND. ;
           (leftDepth == 0) != (rightDepth == 0)
            IF extended .AND. (!StableJoinKeySource(leftTable) .OR. !StableJoinKeySource(rightTable))
                RETURN expression
            ENDIF
            IF leftDepth == 0
                keys:Add(SqlEqualityKeyFieldPair{rightField, leftField, rightTable, leftTable})
            ELSE
                keys:Add(SqlEqualityKeyFieldPair{leftField, rightField, leftTable, rightTable})
            ENDIF
            RETURN NULL
        ENDIF
        RETURN expression

    PRIVATE STATIC METHOD AreInnerScalarExpressionFieldsValid(expression AS SqlExpressionContext, ;
        innerAliases AS Dictionary<STRING,STRING>, innerTable AS STRING, innerRdd AS IRdd) AS LOGIC
        IF expression == NULL
            RETURN TRUE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR field
            IF field:IsMemoryVariable(innerAliases)
                RETURN TRUE
            ENDIF
            IF !String.IsNullOrEmpty(field:Table)
                VAR resolved := ResolveSourceTable(field:Table, innerAliases)
                RETURN String.Equals(resolved, innerTable, StringComparison.OrdinalIgnoreCase) .AND. ;
                       innerRdd:FieldIndex(field:Name) > 0
            ENDIF
            RETURN innerRdd:FieldIndex(field:Name) > 0 .OR. XSharp.MemVar.TryGet(field:Name, OUT VAR _)
        ELSEIF expression IS SqlSubqueryExpressionContext
            RETURN FALSE
        ENDIF
        LOCAL valid := TRUE AS LOGIC
        expression:ForEachChild({ child => valid := valid .AND. AreInnerScalarExpressionFieldsValid(child, innerAliases, innerTable, innerRdd) })
        RETURN valid

    PRIVATE STATIC METHOD ContainsInSubqueryExpression(expression AS SqlExpressionContext) AS LOGIC
        RETURN SqlExpressionAnalysis.Analyze(expression):ContainsSubquery

END CLASS
END NAMESPACE
