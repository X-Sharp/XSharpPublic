//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlJoinIndexProbe
    INTERNAL CONST DuplicateLimit := 16 AS INT
    INTERNAL CONST SampleCount := 3 AS INT
    INTERNAL CONST BroadKey := 8 AS INT
    INTERNAL Lookup AS SqlJoinIndexLookup
    INTERNAL Order AS LONG
    INTERNAL Field AS RddFieldInfo
    INTERNAL Keys := OBJECT[]{SampleCount} AS OBJECT[]
    INTERNAL Rows AS List<LONG>[]
    INTERNAL Entries AS INT
    INTERNAL Capped AS LOGIC

    INTERNAL STATIC METHOD TryNormalize(rdd AS IRdd, field AS RddFieldInfo, order AS LONG, ;
        value AS USUAL, normalized OUT OBJECT) AS LOGIC
        normalized := NULL
        RETURN !value:IsNull .AND. !SqlKeySemantics.IsMinimumDate(value) .AND. ;
            (field:FieldType != DbFieldType.Number .OR. QueryOptimizer.IsExactNumber((REAL8)value)) .AND. ;
            QueryOptimizer.TryPrepareEqualitySeekForField(rdd, field:Ordinal, (OBJECT)value, order, FALSE, ;
                OUT normalized) == SqlSeekValueStatus.Valid

    INTERNAL METHOD Measure(samples AS INT, limit AS INT, compareRows AS LOGIC) AS LOGIC
        IF compareRows
            SELF:Rows := List<LONG>[]{samples}
        ENDIF
        LOCAL matches := NULL AS List<LONG>
        LOCAL countEntry := { recNo =>
            SELF:Entries++
            IF matches != NULL .AND. SELF:Lookup:IsAllowedInnerRecord(recNo)
                matches:Add(recNo)
            ENDIF
        } AS Action<LONG>
        TRY
            FOR LOCAL n := 1 AS INT TO samples
                IF SELF:Rows != NULL
                    matches := List<LONG>{DuplicateLimit + 1}
                    SELF:Rows[n] := matches
                ENDIF
                VAR before := SELF:Entries
                VAR complete := SqlIndexHelper.TryCollectEqualitySeekRecNos(SELF:Keys[n], Math.Min(DuplicateLimit, limit - before), ;
                    countEntry, SELF:Field:Name, SELF:Field:Ordinal)
                // The inclusive walk can reach EOF on the extra entry and still report success.
                IF SELF:Entries > limit
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoinKeyEarlyStops)
                    SELF:Capped := TRUE
                    RETURN TRUE
                ELSEIF SELF:Entries - before > DuplicateLimit
                    SELF:Capped := TRUE
                ELSEIF !complete
                    RETURN FALSE
                ENDIF
                IF matches != NULL .AND. matches:Count < BroadKey
                    SELF:Rows := NULL
                    matches := NULL
                ENDIF
            NEXT
        CATCH failure AS Exception
            IF SqlErrors.IsFatalOrStorageException(failure)
                THROW
            ENDIF
            RETURN FALSE
        END TRY
        RETURN TRUE
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD IsIndexJoinSeekFieldPair(outerFieldType AS STRING, innerFieldType AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(outerFieldType) .OR. String.IsNullOrEmpty(innerFieldType)
            RETURN FALSE
        ENDIF
        SWITCH innerFieldType:ToUpperInvariant()
        CASE "I"
            // Require matching integer outer key so CDX integer seek never rounds fractional values.
            RETURN String.Equals(outerFieldType, "I", StringComparison.OrdinalIgnoreCase)
        CASE "N"
        CASE "B"
        CASE "F"
        CASE "D"
            RETURN TRUE
        OTHERWISE
            // Leave C, V, Y, T, L to hash joins (which support exact/ANSI/collation/sub-day semantics).
            RETURN FALSE
        END SWITCH

    PRIVATE STATIC METHOD VerifyJoinTagCoverage(tableName AS STRING, tagOrder AS LONG, recordCount AS LONG) AS LOGIC
        VAR rdd := SqlWorkarea.TryGetRdd(tableName)
        IF rdd == NULL
            RETURN FALSE
        ENDIF
        USING VAR areaScope := SqlWorkAreaScope.CaptureAndSelect(rdd:Area)
        VAR focus := SqlOrderScope{}
        LOCAL readFailure := NULL AS Exception
        TRY
            RETURN focus:TryActivate(rdd, tagOrder, TRUE) .AND. SqlIndexHelper.HasCompleteKeyCoverage(tagOrder, recordCount)
        CATCH failure AS Exception
            IF SqlErrors.IsFatalOrStorageException(failure)
                readFailure := failure
                THROW
            ENDIF
            RETURN FALSE
        FINALLY
            focus:Restore(readFailure)
        END TRY

    PRIVATE STATIC METHOD FindJoinOrder(pair AS SqlEqualityKeyFieldPair, inner := NULL AS IRdd) AS LONG
        IF !pair:Compatible .OR. !IsIndexJoinSeekFieldPair(SqlKeySemantics.FieldType(pair:OuterTable, pair:OuterField:Name), ;
                SqlKeySemantics.FieldType(pair:InnerTable, pair:InnerField:Name))
            RETURN 0
        ENDIF
        IF inner != NULL .AND. !SqlIndexHelper.SupportsBinaryKeyOptimization(inner)
            IF !SqlRddDrivers.Capabilities(inner):HasFlag(SqlRddCapabilities.TypedSeek)
                RETURN 0
            ENDIF
            USING VAR area := SqlWorkAreaScope.CaptureAndSelect(inner:Area)
            TRY
                VAR tag := SqlIndexHelper.FindTypedOrder(inner, inner:FieldIndex(pair:InnerField:Name))
                RETURN IIF(tag == NULL, 0, tag:OrderNumber)
            CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
                RETURN 0
            END TRY
        ENDIF
        RETURN SqlIndexHelper.FindSimpleFieldOrder(pair:InnerTable, pair:InnerField:Name, TRUE)

    PRIVATE STATIC METHOD JoinProbeField(pair AS SqlEqualityKeyFieldPair, scope AS SqlAliasScope, innerRdd AS IRdd, ;
        fieldPos AS INT, order AS LONG, probes AS List<SqlJoinIndexProbe>) AS RddFieldInfo
        IF fieldPos == 0 .OR. !SqlIndexHelper.SupportsBinaryKeyOptimization(innerRdd) .OR. ;
            (probes != NULL .AND. probes:Exists({ p => p:Order == order }))
            RETURN NULL
        ENDIF
        VAR field := innerRdd:GetField(fieldPos)
        IF !SqlKeySemantics.SupportsOrderedKey(field) .OR. SqlFieldBinding.EarlyExitField(pair:OuterField, scope, TRUE)?:FieldType != field:FieldType .OR. ;
           SqlCdxProbe.IsDescendingOrder(innerRdd, order) .OR. !QueryOptimizer.HasExactFieldKey(innerRdd, order, field)
            RETURN NULL
        ENDIF
        RETURN field

    // Sample the same outer rows for every tag. A NULL or unusable key must not look like a cheap miss.
    PRIVATE STATIC METHOD SampleJoinKeys(probes AS List<SqlJoinIndexProbe>, outerRdd AS IRdd, innerRdd AS IRdd, ;
        getOuterRecords AS Func<IList<LONG>>, prefix AS SqlSelectOuterRows) AS INT
        VAR samples := 0
        SqlWorkarea.RunIndexProbe(outerRdd, { =>
            VAR rows := getOuterRecords?:Invoke()
            VAR count := IIF(prefix != NULL, prefix:BufferedCount, IIF(rows != NULL, rows:Count, (INT)outerRdd:RecCount))
            FOREACH VAR pos IN <INT>{0, count >> 1, count - 1}
                IF pos >= count
                    EXIT
                ENDIF
                IF prefix != NULL
                    prefix:PositionRow(pos)
                ELSE
                    SqlWorkarea.GoToChecked(outerRdd, (DWORD)IIF(rows != NULL, rows[pos], pos + 1))
                ENDIF
                VAR valid := TRUE
                FOREACH VAR probe IN probes
                    VAR value := probe:Lookup:OuterKeyPlan:Value()
                    IF !SqlJoinIndexProbe.TryNormalize(innerRdd, probe:Field, probe:Order, value, OUT VAR normalized)
                        valid := FALSE
                        EXIT
                    ENDIF
                    probe:Keys[samples + 1] := normalized
                NEXT
                IF valid
                    samples++
                ENDIF
                IF pos == count - 1
                    EXIT
                ENDIF
            NEXT
            RETURN TRUE
        })
        RETURN samples

    // Intersect the sampled duplicate runs only to estimate work. Execution always reads complete keys.
    PRIVATE STATIC METHOD PreferJoinHash(probes AS List<SqlJoinIndexProbe>, threshold AS INT) AS LOGIC
        VAR total := 0
        VAR overlap := 0
        FOR LOCAL n := 1 AS INT TO SqlJoinIndexProbe.SampleCount
            VAR common := probes[0]:Rows[n]
            VAR smallest := common:Count
            FOR LOCAL i := 1 AS INT TO probes:Count - 1
                VAR rows := probes[i]:Rows[n]
                smallest := Math.Min(smallest, rows:Count)
                common:RemoveAll({ recNo => !rows:Contains(recNo) })
            NEXT
            total += smallest
            overlap += common:Count
        NEXT
        RETURN overlap * 2 <= total .AND. total - overlap >= threshold

    PRIVATE STATIC METHOD ChooseJoinIndex(probes AS List<SqlJoinIndexProbe>, outerRdd AS IRdd, innerRdd AS IRdd, ;
        getOuterRecords AS Func<IList<LONG>>, hashThreshold AS INT, prefix AS SqlSelectOuterRows) AS SqlJoinIndexLookup
        VAR first := probes[0]
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoinKeyTrials)
        VAR samples := SampleJoinKeys(probes, outerRdd, innerRdd, getOuterRecords, prefix)
        IF samples == 0
            RETURN first:Lookup
        ENDIF
        VAR compareRows := hashThreshold > 0 .AND. samples == SqlJoinIndexProbe.SampleCount
        IF compareRows
            // Repeated driving keys can reuse the index lookup cache.
            VAR a := SqlJoinIndexLookup.CacheKey(first:Keys[1])
            VAR b := SqlJoinIndexLookup.CacheKey(first:Keys[2])
            VAR c := SqlJoinIndexLookup.CacheKey(first:Keys[3])
            compareRows := a != b .AND. b != c .AND. a != c
        ENDIF
        VAR bestCost := Int32.MaxValue
        VAR best := first
        FOREACH VAR probe IN probes
            // Keep measuring through an exact tie. Beyond it this tag cannot win.
            VAR limit := IIF(compareRows .OR. probe == first, Int32.MaxValue, Math.Min(bestCost, first:Entries >> 1))
            VAR complete := SqlWorkarea.RunIndexProbe(innerRdd, { => probe:Measure(samples, limit, compareRows) }, probe:Order)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.IndexJoinKeyEntries, probe:Entries)
            IF !complete .OR. first:Entries < SqlJoinIndexProbe.BroadKey * samples
                RETURN first:Lookup
            ENDIF
            compareRows := probe:Rows != NULL
            // Only a unique, fully measured alternative that halves the original cost can win.
            IF !probe:Capped .AND. probe:Entries * 2 <= first:Entries .AND. probe:Entries <= bestCost
                best := IIF(probe:Entries == bestCost, first, probe)
                bestCost := probe:Entries
            ENDIF
        NEXT
        IF best != first
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoinKeySwitches)
        ELSEIF compareRows
            first:Lookup:PreferHash := PreferJoinHash(probes, hashThreshold)
        ENDIF
        RETURN best:Lookup

    PRIVATE STATIC METHOD TryCreateJoinIndexLookup(input AS SqlJoinLookupInput, innerRecords AS IList<LONG>, ;
        innerCandidateBitmap AS RecordBitmap, ;
        keyPairs := NULL AS List<SqlEqualityKeyFieldPair>, query := NULL AS FoxSelectContext, ;
        getOuterRecords := NULL AS Func<IList<LONG>>, hashThreshold := 0 AS INT, prefix := NULL AS SqlSelectOuterRows) AS SqlJoinIndexLookup
        IF !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            RETURN NULL
        ENDIF

        keyPairs ??= CollectJoinEquiKeys(input, OUT VAR _)
        IF keyPairs:Count == 0
            RETURN NULL
        ENDIF

        VAR innerRdd := SqlWorkarea.TryGetRdd(input:InnerTable)
        LOCAL innerRecCount := IIF(innerRdd != NULL, (LONG)innerRdd:RecCount, 0) AS LONG
        IF innerRecCount <= 0
            RETURN NULL
        ENDIF

        VAR outerEvalContext := input:OuterContext()
        LOCAL probes := NULL AS List<SqlJoinIndexProbe>
        LOCAL innerRecordNumbers := NULL AS SqlMatchedRecords
        FOREACH VAR pair IN keyPairs
            VAR tagOrder := FindJoinOrder(pair, innerRdd)
            IF tagOrder <= 0 .OR. !VerifyJoinTagCoverage(input:InnerTable, tagOrder, innerRecCount)
                LOOP
            ENDIF

            LOCAL outerKeyPlan AS SqlExpressionPlan
            LOCAL innerFieldPos := 0 AS INT
            LOCAL innerKeyCodeBlock := NULL AS CODEBLOCK
            TRY
                outerKeyPlan := SqlExpressionExecutor.CompileValue(pair:OuterField, outerEvalContext)
                IF input:DirectScope != NULL
                    innerFieldPos := SqlFieldBinding.BindSelectFieldPosition(pair:InnerField, input:DirectScope, OUT VAR _)
                ENDIF
                IF innerFieldPos == 0
                    innerKeyCodeBlock := MCompile(pair:InnerField:ToResolvedString(input:TableAliases))
                ENDIF
            CATCH failure AS Exception
                IF SqlErrors.IsFatalOrStorageException(failure)
                    THROW
                ENDIF
                LOOP
            END TRY
            IF outerKeyPlan == NULL .OR. (innerFieldPos == 0 .AND. innerKeyCodeBlock == NULL)
                LOOP
            ENDIF

            IF innerRecords != NULL .AND. innerRecordNumbers == NULL
                IF innerRecords:Count == 0
                    RETURN NULL
                ENDIF
                innerRecordNumbers := SqlMatchedRecords{-1, innerRecords}
            ENDIF
            VAR lookup := SqlJoinIndexLookup{input:InnerTable, pair:InnerField:Name, tagOrder, innerRecCount, ;
                outerKeyPlan, innerFieldPos, innerKeyCodeBlock, innerRecordNumbers, innerCandidateBitmap}
            lookup:HasOtherKeys := keyPairs:Count > 1
            IF probes == NULL .AND. (keyPairs:Count < 2 .OR. query == NULL .OR. input:DirectScope == NULL .OR. ;
               !CanFilterJoinSources(query) .OR. !StableJoinSources(query) .OR. ;
               !SqlExpressionSafety.IsSafeEarlyExitPredicate(input:OnClause, input:DirectScope) .OR. ;
               !SqlExpressionSafety.IsSafeEarlyExitPredicate(input:WhereClause, input:DirectScope))
                RETURN lookup
            ENDIF
            VAR field := JoinProbeField(pair, input:DirectScope, innerRdd, innerFieldPos, tagOrder, probes)
            IF field == NULL
                IF probes == NULL
                    RETURN lookup
                ENDIF
                LOOP
            ENDIF
            probes ??= List<SqlJoinIndexProbe>{}
            probes:Add(SqlJoinIndexProbe{}{Lookup := lookup, Order := tagOrder, Field := field})
            IF probes:Count == 4
                EXIT
            ENDIF
        NEXT
        IF probes == NULL
            RETURN NULL
        ELSEIF probes:Count == 1
            RETURN probes[0]:Lookup
        ENDIF
        // A volatile projection can change later matches after a hash has been built.
        IF hashThreshold > 0 .AND. (probes:Count != keyPairs:Count .OR. SqlQueryFacts.HasVolatileOutput(query))
            hashThreshold := 0
        ENDIF
        RETURN ChooseJoinIndex(probes, SqlWorkarea.TryGetRdd(input:OuterTables[0]), innerRdd, getOuterRecords, hashThreshold, prefix)
END CLASS

END NAMESPACE
