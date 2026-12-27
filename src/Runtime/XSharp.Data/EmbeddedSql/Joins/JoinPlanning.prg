//
// Copyright (c) XSharp B.V.  All Rights Reserved.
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

INTERNAL CLASS SqlJoinPredicate
    INTERNAL Plan AS SqlExpressionPlan
    // Only correlated expressions need to be retained for refresh.
    INTERNAL RefreshExpression AS SqlExpressionContext

    INTERNAL CONSTRUCTOR(plan AS SqlExpressionPlan, refreshExpression AS SqlExpressionContext)
        SELF:Plan := plan
        SELF:RefreshExpression := refreshExpression
END CLASS

INTERNAL STRUCTURE SqlJoinLookupInput
    INTERNAL OnClause AS SqlExpressionContext
    INTERNAL WhereClause AS SqlExpressionContext
    INTERNAL TableAliases AS IDictionary<STRING,STRING>
    INTERNAL OuterTables AS IList<STRING>
    INTERNAL InnerTable AS STRING
    INTERNAL FirstOnly AS LOGIC
    INTERNAL NullExtendedTables AS Dictionary<STRING,LOGIC>
    INTERNAL DirectScope AS SqlAliasScope

    INTERNAL CONSTRUCTOR(onClause AS SqlExpressionContext, whereClause AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, outerTables AS IList<STRING>, innerTable AS STRING, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>, directScope := NULL AS SqlAliasScope)
        SELF:OnClause := onClause
        SELF:WhereClause := whereClause
        SELF:TableAliases := tableAliases
        SELF:OuterTables := outerTables
        SELF:InnerTable := innerTable
        SELF:NullExtendedTables := nullExtendedTables
        SELF:DirectScope := directScope

    INTERNAL METHOD OuterContext() AS SqlExpressionEvaluationContext
        VAR context := SqlExpressionEvaluationContext{SELF:TableAliases, NULL, NULL, SELF:NullExtendedTables}
        context:DirectFieldScope := SELF:DirectScope
        RETURN context
END STRUCTURE

// The default result leaves the join on its ordinary scan.
INTERNAL STRUCTURE SqlJoinLookup
    INTERNAL Temporary AS SqlTemporaryLookup
    INTERNAL INITONLY IndexLookup AS SqlJoinIndexLookup
    INTERNAL INITONLY HashLookup AS SqlJoinHashLookup

    INTERNAL CONSTRUCTOR(lookup AS SqlJoinIndexLookup)
        SELF:IndexLookup := lookup
        SELF:HashLookup := NULL

    INTERNAL CONSTRUCTOR(lookup AS SqlJoinHashLookup)
        SELF:HashLookup := lookup
        SELF:IndexLookup := NULL

    INTERNAL PROPERTY HasLookup AS LOGIC GET SELF:IndexLookup != NULL .OR. SELF:HashLookup != NULL .OR. SELF:Temporary != NULL
END STRUCTURE

INTERNAL CLASS SqlSelectJoinPlan
    INTERNAL OnPredicates := List<SqlJoinPredicate>{} AS List<SqlJoinPredicate>
    INTERNAL Cursor AS SqlTwoTableJoinCursor
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE CONST MaxNestedLoopPairs := 16 AS LONG

    PRIVATE STATIC METHOD TrySelectJoinLookup(input AS SqlJoinLookupInput, outerEstCount AS LONG, innerEstCount AS LONG, ;
        innerRecords AS IList<LONG>, innerCandidateBitmap AS RecordBitmap, ;
        getHashInnerRecords AS Func<IList<LONG>>, keys AS List<SqlEqualityKeyFieldPair>, ;
        query AS FoxSelectContext, getOuterRecords := NULL AS Func<IList<LONG>>, ;
        buildLeft := FALSE AS LOGIC, prefix := NULL AS SqlSelectOuterRows, countOnly := FALSE AS LOGIC) AS SqlJoinLookup
        IF outerEstCount <= 0 .OR. innerEstCount <= 0 .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            RETURN SqlJoinLookup{}
        ENDIF
        keys ??= CollectJoinEquiKeys(input, OUT VAR _)
        IF keys:Count == 0
            RETURN SqlJoinLookup{}
        ENDIF

        LOCAL indexLookup := NULL AS SqlJoinIndexLookup
        // Prefer seeking into a larger inner table unless the sampled composite key
        // would avoid at least four candidate visits per filtered inner record.
        IF outerEstCount <= innerEstCount
            VAR threshold := 0
            IF query != NULL .AND. outerEstCount >= 64 .AND. innerEstCount <= 16384 .AND. ;
               (SqlJoinIndexProbe.DuplicateLimit + 1) * outerEstCount >= 4 * innerEstCount
                threshold := (INT)Math.Ceiling((REAL8)(4 * SqlJoinIndexProbe.SampleCount * innerEstCount) / outerEstCount)
            ENDIF
            indexLookup := TryCreateJoinIndexLookup(input, innerRecords, innerCandidateBitmap, ;
                keys, query, getOuterRecords, threshold, prefix)
            IF indexLookup != NULL
                IF !indexLookup:PreferHash
                    RETURN SqlJoinLookup{indexLookup}
                ENDIF
                // A buffered join prefix may contain only part of the outer input.
                buildLeft := prefix == NULL .AND. outerEstCount < innerEstCount
            ENDIF
        ENDIF
        VAR hashInner := innerRecords ?? getHashInnerRecords?:Invoke()
        VAR hashLookup := TryCreateJoinHashLookup(input, hashInner, buildLeft, getOuterRecords, NULL, keys, countOnly)
        IF hashLookup != NULL
            IF indexLookup != NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveHashJoins)
            ENDIF
            RETURN SqlJoinLookup{hashLookup}
        ENDIF
        IF indexLookup != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveHashFallbacks)
        ELSEIF outerEstCount > innerEstCount
            indexLookup := TryCreateJoinIndexLookup(input, innerRecords, innerCandidateBitmap, keys)
        ENDIF
        RETURN SqlJoinLookup{indexLookup}

    // A prior outer join can turn even a non-nullable key into UNKNOWN. Correlated
    // subqueries are refreshed before short-circuit evaluation of the predicate.
    PRIVATE STATIC METHOD JoinCandidate(expression AS SqlExpressionContext, scope AS SqlCorrelationScope, ;
        nullableInputs AS LOGIC) AS SqlExpressionContext
        VAR candidate := CandidatePredicate(expression, scope:AliasScope)
        IF candidate != NULL .AND. candidate != expression .AND. ;
           (nullableInputs .OR. HasCorrelatedInSubquery(expression, scope))
            RETURN NULL
        ENDIF
        RETURN candidate

    INTERNAL STATIC METHOD HasPotentialFlatHashJoin(selectCtx AS FoxSelectContext, ;
        outerScope := NULL AS SqlCorrelationScope) AS LOGIC
        IF !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. selectCtx == NULL .OR. ;
           selectCtx:HasNestedJoinGroups .OR. selectCtx:TableList:Count < 3 .OR. ;
           selectCtx:Joins:Count != selectCtx:TableList:Count - 1
            RETURN FALSE
        ENDIF
        // Materializing a prefix can execute ON even when a later input is empty.
        VAR scope := SqlCorrelationScope.Create(selectCtx:TableAliases, NULL, outerScope)
        IF !HasSafeJoinPredicates(selectCtx, scope:AliasScope, FALSE, SqlPredicateUse.Candidate)
            RETURN FALSE
        ENDIF
        VAR whereKeys := JoinCandidate(selectCtx:WhereClause, scope, FALSE)
        FOR LOCAL joinIndex := 0 AS INT TO selectCtx:Joins:Count - 1
            VAR joinContext := selectCtx:Joins[joinIndex]
            VAR incoming := (STRING)selectCtx:TableList[joinIndex + 1]
            VAR input := SqlJoinLookupInput{joinContext:OnClause, whereKeys, scope:AliasScope, ;
                selectCtx:TableList:GetRange(0, joinIndex + 1), incoming}
            VAR keys := CollectJoinEquiKeys(input, OUT VAR _)
            // Avoid materializing a cross product for an unusable equality.
            IF keys:Exists({ pair => pair:Compatible })
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD CompileJoinPredicate(expression AS SqlExpressionContext, scope AS SqlCorrelationScope, ;
        context AS SqlExpressionEvaluationContext) AS SqlJoinPredicate
        VAR refresh := PrepareSubqueryExpression(expression, scope, ;
            SqlSubqueryPreparationMode.DeferCorrelated, context:SubqueryResults)
        RETURN SqlJoinPredicate{SqlExpressionExecutor.CompilePredicate(expression, context), IIF(refresh, expression, NULL)}

    PRIVATE STATIC METHOD RegisterJoinLookup(lookup AS SqlJoinLookup, selectCtx AS FoxSelectContext, ;
        knownStable := FALSE AS LOGIC) AS VOID
        IF lookup:IndexLookup != NULL
            RegisterIndexJoin(lookup:IndexLookup, selectCtx, knownStable)
        ELSEIF lookup:HashLookup != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD RegisterIndexJoin(lookup AS SqlJoinIndexLookup, selectCtx AS FoxSelectContext, ;
        knownStable := FALSE AS LOGIC) AS VOID
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoins)
        IF knownStable .OR. (HasStableJoinExpressions(selectCtx) .AND. !ContainsPotentiallyVolatileExpression(selectCtx:TopExpression))
            // A skipped miss can change the final source position of unordered TOP.
            lookup:EnableCache(selectCtx:TableList, !HasUnorderedTop(selectCtx))
        ENDIF
        RETURN

    // Only complete integer equalities make every member of a match list interchangeable.
    PRIVATE STATIC METHOD CanCountJoinMatches(query AS FoxSelectContext, scope AS SqlAliasScope, ;
        outerRdd AS IRdd, innerRdd AS IRdd, keys AS List<SqlEqualityKeyFieldPair>) AS LOGIC
        IF scope == NULL .OR. scope:Parent != NULL .OR. query:GroupByClause != NULL .OR. query:HavingClause != NULL .OR. ;
           query:IsDistinct .OR. query:OrderByClause:Count != 0 .OR. query:DerivedTables:Count != 0 .OR. ;
           !JoinCountsOnly(query, scope, TRUE) .OR. !CanFilterJoinSources(query) .OR. !StableJoinSources(query) .OR. ;
           !SqlSourceStability.HasStableFields(outerRdd) .OR. !SqlSourceStability.HasStableFields(innerRdd) .OR. ;
           (INT64)outerRdd:RecCount * (INT64)innerRdd:RecCount > Int32.MaxValue
            RETURN FALSE
        ENDIF
        FOREACH VAR pair IN keys
            VAR first := SqlFieldBinding.EarlyExitField(pair:OuterField, scope, TRUE)
            VAR second := SqlFieldBinding.EarlyExitField(pair:InnerField, scope, TRUE)
            IF first == NULL .OR. first:FieldType != DbFieldType.Integer .OR. first:Length != 4 .OR. ;
               second == NULL .OR. second:FieldType != DbFieldType.Integer .OR. second:Length != 4
                RETURN FALSE
            ENDIF
        NEXT
        RETURN keys:Count > 0

    PRIVATE STATIC METHOD PrepareSelectJoinPlan(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        evaluationContext AS SqlExpressionEvaluationContext, ;
        wherePlan := NULL AS SqlSelectWherePlan, ;
        multiTableWhereCandidates := NULL AS SqlMultiTableWhereCandidates, ;
        childCorrelationScope := NULL AS SqlCorrelationScope, allowCounts := FALSE AS LOGIC) AS SqlSelectJoinPlan
        VAR plan := SqlSelectJoinPlan{}
        VAR effectiveScope := IIF(childCorrelationScope != NULL, childCorrelationScope, ;
            SqlCorrelationScope.Create(selectCtx:TableAliases, evaluationContext:NullExtendedTables))
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Inner .OR. joinContext:Kind == FoxSelectJoinKind.Left
                plan:OnPredicates:Add(CompileJoinPredicate(joinContext:OnClause, effectiveScope, evaluationContext))
            ENDIF
        NEXT

        // Keep the full predicates even when only a prefix supplies lookup keys.
        VAR opaque := effectiveScope:HasVolatileExpressions .AND. SqlTemporaryIndexStore.Enabled .AND. ;
            RuntimeState.SqlOptimizeExpressionIndexes .AND. effectiveScope:Parent == NULL .AND. selectCtx:WhereClause == NULL
        IF EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. (!effectiveScope:HasVolatileExpressions .OR. opaque) .AND. ;
           !selectCtx:HasNestedJoinGroups .AND. ;
           tableNames:Count == 2 .AND. selectCtx:Joins:Count == 1 .AND. ;
           (selectCtx:Joins[0]:Kind == FoxSelectJoinKind.Inner .OR. ;
            selectCtx:Joins[0]:Kind == FoxSelectJoinKind.Cross)
            VAR outerTable := tableNames[0]
            VAR innerTable := tableNames[1]

            VAR onClause := selectCtx:Joins[0]:OnClause
            VAR onKeys := IIF(opaque, NULL, JoinCandidate(onClause, effectiveScope, FALSE))
            LOCAL whereKeys := NULL AS SqlExpressionContext
            IF onKeys == onClause .AND. wherePlan != NULL .AND. !wherePlan:NeedsPerRowSubqueryRefresh
                whereKeys := wherePlan:CandidateClause
            ENDIF
            IF onKeys == NULL .AND. whereKeys == NULL .AND. !SqlTemporaryIndexStore.Enabled
                RETURN plan
            ENDIF

            VAR outerRdd := SqlWorkarea.TryGetRdd(outerTable)
            VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
            VAR outerBitmap := multiTableWhereCandidates?:GetBitmap(outerTable)
            VAR innerBitmap := multiTableWhereCandidates?:GetBitmap(innerTable)
            VAR outerEst := outerBitmap?:CountMatches() ?? IIF(outerRdd != NULL, (LONG)outerRdd:RecCount, 0)
            VAR innerEst := innerBitmap?:CountMatches() ?? IIF(innerRdd != NULL, (LONG)innerRdd:RecCount, 0)

            // For tiny inputs the scan can evaluate every pair before a lookup pays for itself.
            IF outerEst > 0 .AND. innerEst > 0 .AND. outerEst <= MaxNestedLoopPairs / innerEst .AND. ;
               SqlWorkarea.IsWorkareaUnfilteredUnordered(outerRdd) .AND. ;
               SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd) .AND. ;
               (selectCtx:WhereClause == NULL .OR. (wherePlan != NULL .AND. wherePlan:CandidateClause != NULL .AND. ;
                !wherePlan:Facts:ContainsSubquery)) .AND. ;
               !HasVolatileOutput(selectCtx, wherePlan)
                RETURN plan
            ENDIF

            IF outerEst > 0 .AND. innerEst > 0
                VAR stable := outerEst < innerEst .AND. CanPruneCrossTableOr(selectCtx, wherePlan) .AND. ;
                    !HasVolatileTop(selectCtx, wherePlan)
                VAR buildLeft := stable .AND. SqlWorkarea.IsWorkareaUnfilteredUnordered(outerRdd) .AND. ;
                    SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd)
                VAR filteredOuter := outerBitmap != NULL
                LOCAL getOuterRecords := NULL AS Func<IList<LONG>>
                IF outerEst <= innerEst .AND. filteredOuter
                    getOuterRecords := { => multiTableWhereCandidates:GetOrMaterializeRows(outerTable) }
                ENDIF
                VAR scope := evaluationContext:DirectFieldScope
                VAR input := SqlJoinLookupInput{onKeys, whereKeys, effectiveScope:AliasScope, ;
                    <STRING>{outerTable}, innerTable, NULL, scope}
                VAR keys := CollectJoinEquiKeys(input, OUT VAR complete)
                VAR countOnly := allowCounts .AND. complete .AND. onKeys == onClause .AND. whereKeys == selectCtx:WhereClause .AND. ;
                    CanCountJoinMatches(selectCtx, scope, outerRdd, innerRdd, keys)
                VAR lookup := TrySelectJoinLookup(input, outerEst, innerEst, NULL, innerBitmap, ;
                    { => multiTableWhereCandidates?:GetOrMaterializeRows(innerTable) }, keys, ;
                    selectCtx, getOuterRecords, buildLeft, NULL, countOnly)

                IF !lookup:HasLookup .AND. SqlTemporaryIndexStore.Enabled .AND. CanFilterJoinSources(selectCtx) .AND. ;
                   wherePlan?:NeedsPerRowSubqueryRefresh != TRUE
                    lookup:Temporary := TemporaryJoin(effectiveScope, selectCtx, onClause ?? selectCtx:WhereClause, ;
                        input:OuterTables, <STRING>{innerTable}, outerEst, multiTableWhereCandidates?:GetOrMaterializeRows(innerTable), NULL)
                    countOnly := FALSE
                ENDIF
                IF lookup:HasLookup
                    LOCAL outerCandidates := NULL AS List<LONG>
                    IF lookup:HashLookup != NULL .AND. outerEst > innerEst .AND. scope != NULL .AND. ;
                       CanFilterJoinSources(selectCtx)
                        outerCandidates := TryFilterJoinKeys(scope, ;
                            lookup:HashLookup, outerRdd, innerRdd, outerEst, outerBitmap)
                    ENDIF
                    outerCandidates ??= multiTableWhereCandidates?:GetOrMaterializeRows(outerTable)
                    RegisterJoinLookup(lookup, selectCtx, stable)
                    VAR indexLookup := lookup:IndexLookup
                    IF countOnly .AND. indexLookup != NULL
                        VAR field := IIF(keys:Count == 1, JoinProbeField(keys[0], scope, innerRdd, ;
                            innerRdd:FieldIndex(keys[0]:InnerField:Name), indexLookup:TagOrder, NULL), NULL)
                        countOnly := field != NULL
                        IF countOnly .AND. SqlBitmapAccess.SupportsCdxProbes(innerRdd, (LONG)innerRdd:RecCount) .AND. CanBoundEndpoint(field)
                            indexLookup:CountBounds := SqlRangeBounds{}{RangeField := field, OrderNumber := indexLookup:TagOrder}
                        ENDIF
                    ENDIF
                    plan:Cursor := SqlTwoTableJoinCursor{outerTable, outerCandidates, lookup, countOnly}
                    IF innerBitmap != NULL .OR. filteredOuter
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.WherePrefilteredJoins)
                    ENDIF
                ENDIF
            ENDIF
        ENDIF
        RETURN plan

END CLASS
END NAMESPACE
