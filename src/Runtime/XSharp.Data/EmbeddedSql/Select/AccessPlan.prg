//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL ENUM SqlSelectCandidateStrategy
    MEMBER Unfiltered := 0
    MEMBER CorrelationCandidates := 1
    MEMBER SingleTableBitmap := 2
    MEMBER MultiTableCandidates := 3
    MEMBER NegatedBitmap := 4
    MEMBER IndexedOr := 5
END ENUM

INTERNAL ENUM SqlSelectAccessFallbackReason
    MEMBER NoFallback := 0
    MEMBER OptimizationsDisabled := 1
    MEMBER NoPredicate := 2
    MEMBER CorrelatedPredicate := 3
    MEMBER VolatilePredicate := 4
    MEMBER AlternativePlan := 5
    MEMBER NoSelectiveCandidates := 6
END ENUM

INTERNAL ENUM SqlSelectBitmapKind
    MEMBER None
    MEMBER Candidates
    MEMBER Partial
    MEMBER Exact
    MEMBER DirectCount
END ENUM

// Coverage belongs to the whole WHERE, even when only a prefix was indexable.
INTERNAL STRUCTURE SqlSelectBitmapResult
    INTERNAL Kind AS SqlSelectBitmapKind
    INTERNAL Bitmap AS RecordBitmap
    INTERNAL Residual AS SqlExpressionPlan

    INTERNAL CONSTRUCTOR(kind AS SqlSelectBitmapKind, residual AS SqlExpressionPlan, bitmap := NULL AS RecordBitmap)
        SELF:Kind := kind
        SELF:Residual := residual
        SELF:Bitmap := bitmap

    INTERNAL PROPERTY IsExact AS LOGIC GET SELF:Kind == SqlSelectBitmapKind.Exact
END STRUCTURE

INTERNAL CLASS SqlSelectAccessPlan
    INTERNAL RowSource AS ISqlSelectRowSource
    INTERNAL RequiresWhereEvaluation AS LOGIC
    INTERNAL ExactBitmap AS RecordBitmap
    INTERNAL CandidateStrategy AS SqlSelectCandidateStrategy
    INTERNAL FallbackReason AS SqlSelectAccessFallbackReason

    INTERNAL CONSTRUCTOR(rowSource AS ISqlSelectRowSource, requiresWhereEvaluation AS LOGIC, ;
        candidateStrategy AS SqlSelectCandidateStrategy, ;
        fallbackReason AS SqlSelectAccessFallbackReason)
        SELF:RowSource := rowSource
        SELF:RequiresWhereEvaluation := requiresWhereEvaluation
        SELF:CandidateStrategy := candidateStrategy
        SELF:FallbackReason := fallbackReason
        RETURN
END CLASS

INTERNAL ENUM SqlOrderedOutcome
    MEMBER Scan
    MEMBER TopBuffered
    MEMBER AggregateReady
END ENUM

// A short point seek can finish the filter before an ordered probe is needed.
INTERNAL SEALED CLASS SqlOrderedProbe
    INTERNAL Range AS SqlRangeBounds
    INTERNAL Terms AS List<SqlSelectIndexTerm>
    INTERNAL RangeCount AS INT
    INTERNAL Candidates AS RecordBitmap
    INTERNAL PROPERTY IsTrial AS LOGIC GET SELF:Candidates == NULL

    INTERNAL METHOD Matches(rdd AS IRdd) AS LOGIC
        IF SELF:Range != NULL
            VAR value := SqlValue.FromField(rdd:GetValue(SELF:Range:RangeField:Ordinal))
            RETURN !value:IsNull .AND. SELF:Range:ContainsKey(value)
        ENDIF
        FOREACH VAR term IN SELF:Terms
            IF !QueryOptimizer.MatchesSelectTerm(term, rdd:GetValue(term:Bounds:RangeField:Ordinal))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE
END CLASS

INTERNAL STRUCTURE SqlPointRuns
    INTERNAL Previous AS LONG
    INTERNAL Descending AS LOGIC
    INTERNAL Deferred AS LOGIC
    INTERNAL LongKeys AS List<OBJECT>
END STRUCTURE

INTERNAL CLASS SqlFieldEquality
    INTERNAL FieldName AS STRING
    INTERNAL FieldPosition AS INT
    INTERNAL FieldType AS STRING
    INTERNAL Value AS USUAL
    INTERNAL FieldOnRight AS LOGIC
    INTERNAL NullableField AS LOGIC

    INTERNAL CONSTRUCTOR(fieldName AS STRING, fieldPosition AS INT, fieldType AS STRING, ;
        literalValue AS OBJECT, fieldOnRight AS LOGIC, nullableField AS LOGIC)
        SELF:FieldName := fieldName
        SELF:FieldPosition := fieldPosition
        SELF:FieldType := fieldType
        SELF:Value := (USUAL)literalValue
        SELF:FieldOnRight := fieldOnRight
        SELF:NullableField := nullableField

    INTERNAL METHOD Matches(area AS Workarea) AS LOGIC
        VAR fieldValue := SqlValue.FromField(area:GetValue(SELF:FieldPosition))
        IF SELF:FieldOnRight
            RETURN SqlExpressionPlan.CompareValues(SELF:Value, fieldValue, XTokenType.EQ) == SqlTriState.True
        ENDIF
        RETURN SqlExpressionPlan.CompareValues(fieldValue, SELF:Value, XTokenType.EQ) == SqlTriState.True
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD PrepareOrderedRange(state AS SqlSelectExecutionState, aliases AS SqlAliasScope, ;
        projections AS List<SqlSelectProjection>, allowProbe AS LOGIC) AS VOID
        VAR plan := state:WherePlan
        VAR aggregation := state:AggregationContext
        IF aggregation == NULL
            plan:IndexRange := OrderedRange(state:SelectContext, aliases, plan:ThreeValueWhere, ;
                projections, allowProbe, OUT plan:OrderedProbe)
        ELSEIF !aggregation:HasCount .AND. aggregation:MinMaxField != NULL
            plan:IndexRange := TrySelectRange(state:SelectContext, aliases, plan:ThreeValueWhere, ;
                aggregation:SourceRdds[1], aggregation:MinMaxField, allowProbe, OUT plan:OrderedProbe)
            aggregation:IndexRange := plan:IndexRange
            aggregation:OrderedProbe := plan:OrderedProbe
        ENDIF
        RETURN

    PRIVATE STATIC METHOD PrepareSelectAccessPlan(state AS SqlSelectExecutionState, effectiveAliases AS SqlAliasScope, ;
        multiTableWhereCandidates AS SqlMultiTableWhereCandidates, retry := FALSE AS LOGIC) AS SqlSelectAccessPlan
        VAR wherePlan := state:WherePlan
        // The probe supplies its own row source. Only a retry needs a scan plan.
        IF !retry .AND. wherePlan:OrderedProbe?:IsTrial == TRUE
            RETURN SqlSelectAccessPlan{NULL, FALSE, SqlSelectCandidateStrategy.Unfiltered, SqlSelectAccessFallbackReason.NoFallback}
        ENDIF
        VAR selectCtx := state:SelectContext
        VAR tableNames := state:TableNames
        VAR joinPlan := state:JoinPlan
        VAR outerJoinState := state:OuterJoinState
        VAR hasVolatilePredicate := state:ChildCorrelationScope:HasVolatileExpressions
        VAR aggregation := IIF(retry, NULL, state:AggregationContext)
        VAR correlation := IIF(retry, NULL, state:ChildCorrelationScope)
        LOCAL hasWhereClause := wherePlan:HasWhereClause AS LOGIC
        LOCAL needsPerRowSubqueryRefresh := wherePlan:NeedsPerRowSubqueryRefresh AS LOGIC
        LOCAL hasDecorrelatedSubquery := wherePlan:HasDecorrelatedSubquery AS LOGIC
        VAR fullCandidate := hasWhereClause .AND. wherePlan:CandidateClause == selectCtx:WhereClause
        LOCAL optimizationsEnabled := SqlOptimizationsEnabled() AS LOGIC
        LOCAL predicateBitmap := NULL AS RecordBitmap
        LOCAL predicateBitmapIsExact := FALSE AS LOGIC
        LOCAL indexedOrSeed := NULL AS RecordBitmap
        LOCAL candidateRows := NULL AS Dictionary<STRING,List<LONG>>
        LOCAL candidateStrategy := SqlSelectCandidateStrategy.Unfiltered AS SqlSelectCandidateStrategy
        LOCAL hasOuterJoinRows := outerJoinState != NULL .AND. outerJoinState:OuterJoinRows != NULL AS LOGIC

        // A callback can change eligibility, and a per-row subquery can fail before WHERE.
        VAR canPrune := optimizationsEnabled .AND. !hasVolatilePredicate .AND. !needsPerRowSubqueryRefresh
        // The leading predicate only prunes rows. Evaluate the original WHERE on every candidate.
        IF canPrune .AND. correlation?:OuterRecords != NULL .AND. aggregation?:NeedsSourcePositions != TRUE .AND. ;
           wherePlan:OrderedProbe == NULL .AND. wherePlan:IndexRange == NULL .AND. ;
           (hasDecorrelatedSubquery .OR. !fullCandidate) .AND. ;
           CanReuseOuterRecords(correlation, SqlWorkarea.TryGetRdd(tableNames[0]))
            candidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
            candidateRows[tableNames[0]] := correlation:OuterRecords
            candidateStrategy := SqlSelectCandidateStrategy.CorrelationCandidates
        ELSEIF canPrune .AND. hasWhereClause .AND. !wherePlan:HasCorrelatedWhere .AND. ;
               tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
               TryBuildNegatedBitmap(selectCtx, tableNames[0], effectiveAliases, OUT predicateBitmap, OUT predicateBitmapIsExact)
            candidateStrategy := SqlSelectCandidateStrategy.NegatedBitmap
        ELSEIF canPrune
            LOCAL points := NULL AS SqlSelectIndexTerm
            IF tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
               wherePlan:OrderedProbe == NULL .AND. wherePlan:ThreeValueWhere != NULL .AND. ;
               wherePlan:ThreeValueWhere:Kind == SqlExpressionPlanKind.OrOp
                // A seed would walk the first duplicate run before the other keys are known.
                VAR rdd := SqlWorkarea.TryGetRdd(tableNames[0])
                IF rdd != NULL .AND. SupportsCdxProbes(rdd, (LONG)rdd:RecCount) .AND. !SetDeleted() .AND. ;
                   fullCandidate .AND. CanUseExactBitmap(selectCtx, effectiveAliases, rdd)
                    points := QueryOptimizer.SelectPoints(selectCtx:WhereClause, wherePlan:ThreeValueWhere, effectiveAliases, rdd)
                ENDIF
                IF points == NULL
                    indexedOrSeed := TryBuildIndexedOrSeed(selectCtx, tableNames[0], effectiveAliases)
                ENDIF
            ENDIF
            IF indexedOrSeed != NULL
                candidateStrategy := SqlSelectCandidateStrategy.IndexedOr
            ELSEIF wherePlan:IndexRange == NULL .AND. !hasOuterJoinRows
                IF tableNames:Count == 1 .AND. wherePlan:CandidateClause != NULL
                    VAR source := SqlWorkarea.GetRddRequired(tableNames[0], "SELECT bitmap source")
                    VAR result := SelectBitmap(selectCtx, wherePlan:CandidateClause, effectiveAliases, tableNames[0], source, ;
                        wherePlan:ThreeValueWhere, aggregation, wherePlan:OrderedProbe, points)
                    wherePlan:ThreeValueWhere := result:Residual
                    IF result:IsExact .OR. (result:Bitmap != NULL .AND. !result:Bitmap:IsAllMatch())
                        predicateBitmap := result:Bitmap
                        predicateBitmapIsExact := result:IsExact
                        candidateStrategy := SqlSelectCandidateStrategy.SingleTableBitmap
                    ENDIF
                ELSEIF multiTableWhereCandidates != NULL .AND. joinPlan:Cursor == NULL .AND. ;
                       multiTableWhereCandidates:CandidateBitmaps:Count > 0
                    candidateRows := multiTableWhereCandidates:MaterializeAllRows(tableNames)
                    IF candidateRows:Count > 0
                        candidateStrategy := SqlSelectCandidateStrategy.MultiTableCandidates
                    ENDIF
                ENDIF
            ENDIF
        ENDIF

        LOCAL rowSource AS ISqlSelectRowSource
        IF hasOuterJoinRows
            rowSource := outerJoinState:OuterJoinRows
        ELSEIF joinPlan:Cursor != NULL
            IF joinPlan:OuterCandidates != NULL
                candidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
                candidateRows[tableNames[0]] := joinPlan:OuterCandidates
            ENDIF
            rowSource := SqlSelectTwoTableJoinRows{tableNames, candidateRows, joinPlan:Cursor}
        ELSEIF fullCandidate .AND. ;
               TryBuildIndependentOrRows(selectCtx, tableNames, effectiveAliases, wherePlan:Facts, multiTableWhereCandidates, OUT rowSource)
            candidateStrategy := SqlSelectCandidateStrategy.MultiTableCandidates
        ELSE
            // An all-match bitmap proves WHERE for COUNT and projections without restricting traversal.
            VAR unrestricted := candidateStrategy == SqlSelectCandidateStrategy.SingleTableBitmap .AND. ;
                predicateBitmapIsExact .AND. predicateBitmap:IsAllMatch()
            rowSource := SqlSelectScanRows{tableNames, candidateRows, IIF(unrestricted, NULL, predicateBitmap)}
            IF unrestricted
                candidateStrategy := SqlSelectCandidateStrategy.Unfiltered
            ENDIF
        ENDIF

        IF indexedOrSeed != NULL
            rowSource := SqlSelectOrRows{rowSource, tableNames[0], indexedOrSeed, wherePlan:ThreeValueWhere:Right}
        ENDIF

        LOCAL fallbackReason := IIF(predicateBitmapIsExact, SqlSelectAccessFallbackReason.NoFallback, ;
            DetermineAccessFallbackReason(candidateStrategy, optimizationsEnabled, ;
            hasWhereClause, hasDecorrelatedSubquery, needsPerRowSubqueryRefresh, hasOuterJoinRows, ;
            joinPlan, hasVolatilePredicate)) AS SqlSelectAccessFallbackReason

        // Ordinary bitmaps only prune candidates. An exact bitmap or the OR
        // row source has already evaluated the complete predicate.
        VAR requiresWhere := hasWhereClause .AND. !predicateBitmapIsExact .AND. indexedOrSeed == NULL
        RETURN SqlSelectAccessPlan{rowSource, requiresWhere, candidateStrategy, fallbackReason} { ;
            ExactBitmap := IIF(predicateBitmapIsExact, predicateBitmap, NULL) }

    PRIVATE STATIC METHOD TrySelectRange(query AS FoxSelectContext, aliases AS SqlAliasScope, predicate AS SqlExpressionPlan, ;
        rdd AS IRdd, field AS RddFieldInfo, allowProbe AS LOGIC, probe OUT SqlOrderedProbe, topLimit := 0 AS INT) AS SqlRangeBounds
        probe := NULL
        IF predicate == NULL .OR. !SupportsIndexOrder(field) .OR. !IsStableDbfSource(rdd) .OR. ;
           SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_NUMBER) != 0
            RETURN NULL
        ENDIF
        allowProbe := allowProbe .AND. rdd:RecCount >= Math.Max(1024, topLimit * 8)
        VAR direct := QueryOptimizer.SelectRange(query:WhereClause, predicate, aliases, rdd, field, allowProbe, OUT VAR bounds)
        IF bounds != NULL
            probe := SqlOrderedProbe{}{Range := bounds}
        ELSEIF direct == NULL .AND. allowProbe .AND. !SetDeleted() .AND. SupportsCdxProbes(rdd, (LONG)rdd:RecCount) .AND. ;
               CanUseExactBitmap(query, aliases, rdd)
            probe := OrderedPointProbe(query, aliases, predicate, rdd)
        ENDIF
        RETURN direct

    // Consumers that need the full candidate set must be able to finish every term.
    PRIVATE STATIC METHOD BindCandidateTerms(terms AS List<SqlSelectIndexTerm>) AS LOGIC
        IF terms == NULL .OR. terms:Count == 0
            RETURN FALSE
        ENDIF
        FOREACH VAR term IN terms
            IF term:Intervals != NULL .OR. (term:Bounds:OrderNumber == 0 .AND. !QueryOptimizer.BindSelectRange(term:Bounds))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD OrderedPointProbe(query AS FoxSelectContext, aliases AS SqlAliasScope, ;
        predicate AS SqlExpressionPlan, rdd AS IRdd) AS SqlOrderedProbe
        VAR terms := QueryOptimizer.SelectTerms(query:WhereClause, predicate, aliases, rdd, OUT VAR ranges)
        IF terms == NULL .OR. !terms:Exists({ term => term:IsPoint }) .OR. !BindCandidateTerms(terms)
            RETURN NULL
        ENDIF
        // Prefer a complete small candidate set to trial walks on a different tag.
        FOREACH VAR term IN terms
            IF term:IsPoint
                // Several short runs can finish together. Stop only on an expensive duplicate run.
                LOCAL capped AS LOGIC
                VAR bitmap := IIF(terms:Count == 1 .AND. term:Keys != NULL .AND. term:Keys:Count <= SmallCandidateLimit, ;
                    PointSetBitmap(rdd, term, (LONG)rdd:RecCount, NULL, NULL, OUT capped, TRUE), ;
                    PointBitmap(rdd, term, (LONG)rdd:RecCount, TRUE, OUT capped))
                IF !capped
                    IF bitmap != NULL .AND. terms:Count > 1
                        term:Covered := TRUE
                        bitmap := FilterRemainingTerms(rdd, terms, bitmap)
                    ENDIF
                    RETURN IIF(bitmap != NULL, SqlOrderedProbe{}{Candidates := bitmap}, NULL)
                ENDIF
            ENDIF
        NEXT
        RETURN SqlOrderedProbe{}{Terms := terms, RangeCount := ranges}

    PRIVATE STATIC METHOD OrderedRange(query AS FoxSelectContext, aliases AS SqlAliasScope, predicate AS SqlExpressionPlan, ;
        projections AS List<SqlSelectProjection>, allowProbe AS LOGIC, probe OUT SqlOrderedProbe) AS SqlRangeBounds
        probe := NULL
        IF query:OrderByClause:Count != 1 .OR. query:TableList:Count != 1 .OR. query:Joins:Count != 0 .OR. ;
           query:IsDistinct .OR. query:TopPercent .OR. query:HavingClause != NULL .OR. aliases:Parent != NULL .OR. ;
           !RuntimeState.Optimize .OR. !SqlOptimizationsEnabled() .OR. ContainsPotentiallyVolatileExpression(query:TopExpression)
            RETURN NULL
        ENDIF
        VAR expression := query:OrderByClause[0]:Expression
        VAR ordinal := ResolveOrderByProjectionIndex(expression, projections, FALSE)
        VAR field := EarlyExitField(IIF(ordinal > 0, projections[ordinal - 1]:Expression, expression), aliases)
        IF field == NULL .OR. !ResolveOrderedProjections(projections, aliases)
            RETURN NULL
        ENDIF
        VAR topLimit := IIF(allowProbe .AND. query:DerivedTables:Count == 0 .AND. ;
            UnwrapParens(query:TopExpression) IS SqlLiteralExpressionContext VAR literal .AND. ;
            literal:Token:Type == XTokenType.NUMERIC_CONST .AND. Int32.TryParse(literal:Token:Text, OUT VAR limit), limit, 0)
        RETURN TrySelectRange(query, aliases, predicate, SqlWorkarea.TryGetRdd(query:TableList[0]), field, ;
            topLimit > 0 .AND. topLimit <= 256, OUT probe, topLimit)

    // Zero selects the candidate scan. A full ORDER BY must decide before streaming its first row.
    PRIVATE STATIC METHOD OrderedVisitLimit(bitmap AS RecordBitmap, rdd AS IRdd, requested AS INT, ;
        matches REF INT, output := NULL AS SqlSelectOutputPlan) AS INT
        IF bitmap == NULL .OR. bitmap:Length == 0 .OR. bitmap:Length != rdd:RecCount
            RETURN 0
        ENDIF
        VAR records := bitmap:Length
        IF matches < 0
            matches := bitmap:CountMatches()
        ENDIF
        VAR excluded := records - matches
        VAR dense := excluded <= (records >> 2)
        IF !SupportsCdxProbes(rdd, records) .OR. matches <= SmallCandidateLimit
            RETURN IIF(dense, Int32.MaxValue, 0)
        ENDIF
        IF dense
            // One order can miss at most the excluded rows. Several tags share a single allowance.
            RETURN IIF(output == NULL, matches >> 1, Int32.MaxValue)
        ENDIF
        IF requested <= 0
            // Charge the row and its arrays once, then each projected value. Small sorts can
            // afford wide rows, but retaining several MiB can outweigh extra index visits.
            VAR width := 64
            FOREACH VAR field IN output:FieldList
                width += 16 + field:Width
            NEXT
            VAR retained := (INT64)width * matches
#ifdef NET8_0_OR_GREATER
            // The .NET 8 CDX walk allocates about 256 extra bytes per visit on wide projections.
            retained := Math.Max((INT64)0, retained - (INT64)records * 256)
#endif
            VAR savings := Math.Log(matches, 2) / 40.0 + Math.Min(retained, (INT64)(4 * 1024 * 1024)) / (8.0 * 1024 * 1024)
            RETURN IIF(excluded < matches * savings, Int32.MaxValue, 0)
        ENDIF
        // A short lookup can repay a walk even at low density. Bound the loss on clustered misses.
        VAR expected := (INT64)requested * records / matches
        VAR budget := matches >> 2
        IF expected > budget
            RETURN 0
        ENDIF
        RETURN Math.Min(budget, Math.Max(16, (INT)expected * 2))

    PRIVATE STATIC METHOD ResolveOrderedProjections(projections AS List<SqlSelectProjection>, ;
        aliases AS SqlAliasScope, positions := NULL AS INT[]) AS LOGIC
        FOR VAR i := 1 TO projections:Count
            VAR projected := EarlyExitField(projections[i - 1]:Expression, aliases)
            IF projected == NULL
                RETURN FALSE
            ENDIF
            IF positions != NULL
                positions[i] := projected:Ordinal
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD OrderedField(state AS SqlSelectExecutionState, aliases AS SqlAliasScope, index AS INT) AS RddFieldInfo
        VAR output := state:OutputPlan
        VAR ordinal := output:OrderProjectionIndices[index + 1]
        RETURN EarlyExitField(IIF(ordinal > 0, output:Projections[ordinal - 1]:Expression, ;
            state:SelectContext:OrderByClause[index]:Expression), aliases)

    // A small percentage with a known denominator can use either fixed TOP strategy.
    PRIVATE STATIC METHOD ApplyTopPercent(state AS SqlSelectExecutionState, aliases AS SqlAliasScope, ;
        rdd AS IRdd, matches OUT INT, positions OUT INT[]) AS LOGIC
        matches := -1
        positions := NULL
        VAR output := state:OutputPlan
        VAR query := state:SelectContext
        VAR bitmap := state:AccessPlan:ExactBitmap
        IF query:DerivedTables:Count != 0 .OR. SetDeleted() .OR. state:AccessPlan:RequiresWhereEvaluation .OR. ;
           (query:WhereClause != NULL .AND. bitmap == NULL) .OR. !CanUseExactBitmap(query, aliases, rdd) .OR. IsMemoryVariableAlias(rdd)
            RETURN FALSE
        ENDIF
        VAR records := rdd:RecCount
        IF records > Int32.MaxValue .OR. (bitmap != NULL .AND. bitmap:Length != records)
            RETURN FALSE
        ENDIF
        matches := IIF(bitmap == NULL, (INT)records, bitmap:CountMatches())
        VAR limit := output:PercentLimit(matches)
        IF limit <= 0 .OR. limit > (matches >> 3)
            RETURN FALSE
        ENDIF
        FOR VAR i := 0 TO query:OrderByClause:Count - 1
            VAR field := OrderedField(state, aliases, i)
            IF field == NULL .OR. (RuntimeState.FloatDelta != 0 .AND. ;
                (field:FieldType == DbFieldType.Number .OR. field:FieldType == DbFieldType.Float .OR. field:FieldType == DbFieldType.Double))
                RETURN FALSE
            ENDIF
        NEXT
        positions := INT[]{output:Projections:Count}
        IF !ResolveOrderedProjections(output:Projections, aliases, positions)
            RETURN FALSE
        ENDIF
        output:TopPercent := FALSE
        output:MaxRecords := limit
        RETURN TRUE

    PRIVATE STATIC METHOD PrepareOrderedAccess(state AS SqlSelectExecutionState, aliases AS SqlAliasScope, ;
        probe := NULL AS SqlOrderedProbe) AS SqlSelectIndexRows
        VAR output := state:OutputPlan
        VAR query := state:SelectContext
        IF !RuntimeState.Optimize .OR. state:ChildCorrelationScope:HasVolatileExpressions .OR. output:IsDistinct .OR. state:AggregateMode .OR. ;
           aliases:Parent != NULL .OR. state:TableNames:Count != 1 .OR. query:Joins:Count != 0 .OR. ;
           state:HasRowHaving .OR. ;
           (state:AccessPlan:CandidateStrategy != SqlSelectCandidateStrategy.Unfiltered .AND. ;
            state:AccessPlan:CandidateStrategy != SqlSelectCandidateStrategy.SingleTableBitmap)
            RETURN NULL
        ENDIF

        VAR rdd := SqlWorkarea.TryGetRdd(state:TableNames[0])
        VAR matches := -1
        LOCAL positions := NULL AS INT[]
        IF output:TopPercent .AND. !ApplyTopPercent(state, aliases, rdd, OUT matches, OUT positions)
            RETURN NULL
        ENDIF
        IF query:OrderByClause:Count != 1
            RETURN NULL
        ENDIF
        VAR bounds := state:WherePlan:IndexRange
        VAR bitmap := IIF(state:AccessPlan:CandidateStrategy == SqlSelectCandidateStrategy.SingleTableBitmap, ;
            state:AccessPlan:ExactBitmap, NULL)
        IF !(rdd IS Workarea VAR area) .OR. area:HasRelations .OR. ;
           (bounds == NULL .AND. output:MaxRecords > 0 .AND. output:MaxRecords >= rdd:RecCount)
            RETURN NULL
        ENDIF
        VAR limit := 0
        IF state:AccessPlan:CandidateStrategy == SqlSelectCandidateStrategy.SingleTableBitmap
            limit := OrderedVisitLimit(bitmap, rdd, output:MaxRecords, REF matches, output)
            IF limit == 0
                IF output:MaxRecords <= 0 .AND. matches > 0
                    output:OrderedRows:Capacity := matches
                ENDIF
                RETURN NULL
            ENDIF
            // A failed predicate probe already sampled this order. Retry only a guaranteed walk.
            IF limit != Int32.MaxValue .AND. state:WherePlan:OrderedProbe?:IsTrial == TRUE
                RETURN NULL
            ENDIF
        ENDIF
        VAR field := OrderedField(state, aliases, 0)
        IF !TryFindFieldOrder(rdd, field, bounds, OUT VAR temporaryOrder, OUT VAR descending) .OR. ;
           (bounds == NULL .AND. probe == NULL .AND. state:AccessPlan:RequiresWhereEvaluation .AND. ;
            !IsSafeEarlyExitPredicate(query:WhereClause, aliases))
            RETURN NULL
        ENDIF
        IF positions == NULL
            positions := INT[]{output:Projections:Count}
            IF !ResolveOrderedProjections(output:Projections, aliases, positions)
                RETURN NULL
            ENDIF
        ENDIF
        RETURN SqlSelectIndexRows{rdd, output, field:Ordinal, positions, temporaryOrder, descending, query:OrderByClause} { ;
            Probe := probe, Bounds := bounds, Bitmap := bitmap, ;
            VisitLimit := IIF(limit == Int32.MaxValue, 0, limit) }

    PRIVATE STATIC METHOD SupportsIndexOrder(field AS RddFieldInfo) AS LOGIC
        RETURN field != NULL .AND. (field:FieldType == DbFieldType.Date .OR. ;
            (field:FieldType == DbFieldType.Integer .AND. field:Length == 4) .OR. ;
            (field:FieldType == DbFieldType.Number .AND. RuntimeState.FloatDelta == 0))

    PRIVATE STATIC METHOD TryFindFieldOrder(rdd AS IRdd, field AS RddFieldInfo, bounds AS SqlRangeBounds, ;
        temporaryOrder OUT LONG, descending OUT LOGIC) AS LOGIC
        temporaryOrder := 0
        descending := FALSE
        IF !SupportsIndexOrder(field)
            RETURN FALSE
        ENDIF
        VAR order := IIF(bounds != NULL, bounds:OrderNumber, SqlIndexHelper.FindSimpleFieldOrder(rdd:Alias, field:Name, TRUE))
        IF order <= 0
            RETURN FALSE
        ENDIF
        VAR current := SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_NUMBER)
        IF current != 0 .AND. current != order
            RETURN FALSE
        ENDIF
        temporaryOrder := IIF(current == 0, order, 0)
        descending := IsDescendingOrder(rdd, order)
        RETURN TRUE

    PRIVATE STATIC METHOD TryBuildIndexedOrSeed(selectCtx AS FoxSelectContext, tableName AS STRING, ;
        aliases AS IDictionary<STRING,STRING>) AS RecordBitmap
        LOCAL expression := UnwrapParens(selectCtx:WhereClause) AS SqlExpressionContext
        IF !(expression IS SqlLogicExpressionContext VAR disjunction) .OR. disjunction:Op:Type != XTokenType.OR .OR. ;
           !(UnwrapParens(disjunction:Left) IS SqlCompareExpressionContext) .OR. ;
           ContainsPotentiallyVolatileExpression(disjunction:Right)
            RETURN NULL
        ENDIF
        IF ContainsVolatileSelectOutput(selectCtx)
            RETURN NULL
        ENDIF

        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR scope, OUT VAR rdd)
            RETURN NULL
        ENDIF
        TRY
            IF !SqlIndexHelper.SupportsBinaryKeyOptimization(rdd) .OR. ;
               ((LOGIC)DbInfo(DBI_SHARED) .AND. !(LOGIC)DbInfo(DBI_ISTEMPORARY)) .OR. ;
               (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != 0 .OR. ;
               !(rdd IS Workarea VAR area) .OR. area:BoF .OR. area:HasActiveFilter
                RETURN NULL
            ENDIF
            VAR equalities := List<SqlFieldEquality>{}
            IF !CollectFieldEqualities(disjunction:Left, aliases, tableName, equalities)
                RETURN NULL
            ENDIF
            VAR matches := TryBuildFieldEqualityBitmap(tableName, area, equalities[0])
            IF matches != NULL .AND. matches:Length > 0 .AND. (INT64)matches:CountMatches() * 4 >= matches:Length
                RETURN matches
            ENDIF
            RETURN NULL
        CATCH ex AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD ContainsVolatileSelectOutput(selectCtx AS FoxSelectContext) AS LOGIC
        // Expressions executed between rows can invalidate future bitmap entries.
        IF ContainsPotentiallyVolatileExpression(selectCtx:HavingClause)
            RETURN TRUE
        ENDIF
        FOREACH VAR projection IN selectCtx:SelectList
            IF ContainsPotentiallyVolatileExpression(projection)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            IF ContainsPotentiallyVolatileExpression(orderItem:Expression)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR groupItem IN selectCtx:GroupByItems
            IF ContainsPotentiallyVolatileExpression(groupItem)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD TryBuildNegatedBitmap(selectCtx AS FoxSelectContext, tableName AS STRING, ;
        aliases AS IDictionary<STRING,STRING>, bitmap OUT RecordBitmap, isExact OUT LOGIC) AS LOGIC
        bitmap := NULL
        isExact := FALSE
        IF selectCtx:TopExpression != NULL .OR. !String.IsNullOrEmpty(selectCtx:TopCount)
            RETURN FALSE
        ENDIF
        LOCAL expression := UnwrapParens(selectCtx:WhereClause) AS SqlExpressionContext
        IF !(expression IS SqlPrefixExpressionContext VAR negation) .OR. negation:Op:Type != XTokenType.NOT
            RETURN FALSE
        ENDIF

        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR areaScope, OUT VAR rdd)
            RETURN FALSE
        ENDIF
        TRY
            IF !SqlIndexHelper.SupportsBinaryKeyOptimization(rdd) .OR. ;
               ((LOGIC)DbInfo(DBI_SHARED) .AND. !(LOGIC)DbInfo(DBI_ISTEMPORARY)) .OR. ;
               (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != 0 .OR. ;
               !(rdd IS Workarea VAR area) .OR. area:BoF .OR. area:HasActiveFilter
                RETURN FALSE
            ENDIF
            VAR equalities := List<SqlFieldEquality>{}
            IF area:RecCount == 0 .OR. ;
               !CollectFieldEqualities(negation:Expr, aliases, tableName, equalities)
                RETURN FALSE
            ENDIF

            LOCAL savedRecord := area:RecNo AS DWORD
            TRY
                LOCAL innerBitmap := NULL AS RecordBitmap
                LOCAL hasNullableField := FALSE AS LOGIC
                VAR residual := List<SqlFieldEquality>{}
                FOREACH VAR equality IN equalities
                    hasNullableField := hasNullableField .OR. equality:NullableField
                    VAR matches := TryBuildFieldEqualityBitmap(tableName, area, equality)
                    IF matches == NULL
                        residual:Add(equality)
                    ELSEIF innerBitmap == NULL
                        innerBitmap := matches
                    ELSE
                        innerBitmap:And(matches)
                    ENDIF
                NEXT
                IF innerBitmap == NULL .OR. innerBitmap:IsAllMatch()
                    RETURN FALSE
                ENDIF
                LOCAL recNo := innerBitmap:NextMatch(1) AS LONG
                IF recNo == 0
                    RETURN FALSE
                ENDIF

                IF residual:Count > 0
                    DO WHILE recNo != 0
                        SqlWorkarea.GoToChecked(area, (DWORD)recNo)
                        IF area:EoF
                            RETURN FALSE
                        ENDIF
                        FOREACH VAR equality IN residual
                            IF !equality:Matches(area)
                                innerBitmap:SetMatchState(recNo, RecordBitmap.RecordMatchState.NoMatch)
                                EXIT
                            ENDIF
                        NEXT
                        recNo := innerBitmap:NextMatch(recNo + 1)
                    ENDDO
                    IF innerBitmap:NextMatch(1) == 0
                        RETURN FALSE
                    ENDIF
                ENDIF

                innerBitmap:Not()
                bitmap := innerBitmap
                // With nullable operands the complement also includes UNKNOWN rows.
                isExact := !hasNullableField
                RETURN TRUE
            FINALLY
                SqlWorkarea.GoToChecked(area, savedRecord)
            END TRY
        FINALLY
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD CollectFieldEqualities(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, tableName AS STRING, equalities AS List<SqlFieldEquality>) AS LOGIC
        expression := UnwrapParens(expression)
        IF expression IS SqlLogicExpressionContext VAR conjunction .AND. conjunction:Op:Type == XTokenType.AND
            RETURN CollectFieldEqualities(conjunction:Left, tableAliases, tableName, equalities) .AND. ;
                   CollectFieldEqualities(conjunction:Right, tableAliases, tableName, equalities)
        ENDIF
        IF !(expression IS SqlCompareExpressionContext VAR comparison) .OR. comparison:Op:Type != XTokenType.EQ .OR. ;
           !QueryOptimizer.TryExtractSimpleComparison(comparison, tableAliases, OUT VAR info) .OR. ;
           !(info:FieldExpression IS SqlNameExpressionContext) .OR. ;
           !String.Equals(info:TableName, tableName, StringComparison.OrdinalIgnoreCase) .OR. ;
           !TryGetSqlFieldMetadata(tableName, info:FieldName, OUT VAR fieldType, OUT VAR fieldLength)
            RETURN FALSE
        ENDIF

        IF !QueryOptimizer.IsIndexLiteral(info:InvariantExpression)
            RETURN FALSE
        ENDIF
        VAR value := QueryOptimizer.TryEvaluateIndexInvariant(info:InvariantExpression)
        IF value == NULL
            RETURN FALSE
        ENDIF
        VAR rdd := RuntimeState.DataSession:CurrentWorkarea
        LOCAL fieldPosition := IIF(rdd != NULL, rdd:FieldIndex(info:FieldName), (INT)FieldPos(info:FieldName)) AS INT
        IF fieldPosition <= 0
            RETURN FALSE
        ENDIF
        VAR fieldInfo := rdd?:GetField(fieldPosition)
        LOCAL nullableField := fieldInfo != NULL .AND. fieldInfo:Flags:HasFlag(DBFFieldFlags.Nullable) AS LOGIC
        // Reuse QueryOptimizer's binary-CDX seek validation (with exact-length ANSI guard for C).
        IF fieldType == "C"
            IF !(value IS STRING VAR keyText) .OR. keyText:Length != fieldLength .OR. ;
               !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) .OR. !IsMachineSqlCollation()
                RETURN FALSE
            ENDIF
        ENDIF
        VAR seekStatus := QueryOptimizer.TryPrepareEqualitySeekForField(rdd, fieldPosition, value, 0, FALSE, OUT VAR normalizedValue)
        IF seekStatus != SqlSeekValueStatus.Valid
            RETURN FALSE
        ENDIF
        equalities:Add(SqlFieldEquality{info:FieldName, fieldPosition, fieldType, normalizedValue, info:FieldOnRight, nullableField})
        RETURN TRUE

    // Select a complete tag in the current work area, then restore navigation
    // and deletion visibility before the caller uses the bitmap.
    PRIVATE STATIC METHOD TryBuildFieldEqualityBitmap(tableName AS STRING, area AS Workarea, ;
        equality AS SqlFieldEquality) AS RecordBitmap
        VAR orderNumber := SqlIndexHelper.FindSimpleFieldOrder(tableName, equality:FieldName, TRUE)
        IF orderNumber <= 0
            RETURN NULL
        ENDIF
        IF equality:FieldType == "C" .AND. !SqlIndexHelper.IsMachineTagCollation(orderNumber)
            RETURN NULL
        ENDIF
        LOCAL savedRecord := area:RecNo AS DWORD
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        TRY
            SetDeleted(FALSE)
            DbSetOrder(orderNumber)
            LOCAL recordCount := (LONG)area:RecCount AS LONG
            IF !SqlIndexHelper.HasCompleteKeyCoverage(orderNumber, recordCount)
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            LOCAL refine := NULL AS Func<LOGIC>
            IF equality:FieldType != "I"
                refine := { => equality:Matches(area) }
            ENDIF
            RETURN SqlIndexHelper.TryBuildEqualityBitmap((OBJECT)equality:Value, recordCount, refine)
        CATCH ex AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            SetDeleted(savedDeleted)
            DbSetOrder(0)
            SqlWorkarea.GoToChecked(area, savedRecord)
        END TRY

    INTERNAL STATIC METHOD MaterializeCandidateRecordList(candidateTable AS STRING, ;
        candidateBitmap AS RecordBitmap, excludedRecNo := 0 AS LONG, ;
        physicalRecordOrder := FALSE AS LOGIC) AS List<LONG>
        VAR candidateRecNos := List<LONG>{}
        VAR candidateRdd := SqlWorkarea.GetRddRequired(candidateTable, "candidate bitmap materialization")
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        IF physicalRecordOrder .OR. SqlWorkarea.IsWorkareaUnfilteredUnordered(candidateRdd)
            LOCAL nextRec := candidateBitmap:NextMatch(1) AS LONG
            DO WHILE nextRec > 0
                IF nextRec != excludedRecNo
                    IF PositionVisibleSqlRecord(candidateRdd, nextRec, respectDeleted)
                        candidateRecNos:Add(nextRec)
                    ENDIF
                ENDIF
                nextRec := candidateBitmap:NextMatch(nextRec + 1)
            ENDDO
        ELSE
            SqlWorkarea.GoTopChecked(candidateRdd)
            DO WHILE !candidateRdd:EoF
                VAR candidateRecNo := (LONG)candidateRdd:RecNo
                IF candidateRecNo != excludedRecNo .AND. ;
                   candidateBitmap:GetMatchState(candidateRecNo) == RecordBitmap.RecordMatchState.Match
                    candidateRecNos:Add(candidateRecNo)
                ENDIF
                SqlWorkarea.SkipChecked(candidateRdd, 1)
            ENDDO
        ENDIF
        RETURN candidateRecNos

    PRIVATE STATIC METHOD CanFilterJoinSources(query AS FoxSelectContext) AS LOGIC
        IF !RuntimeState.Optimize .OR. SetDeleted() .OR. query:TopExpression != NULL .OR. !String.IsNullOrEmpty(query:TopCount)
            RETURN FALSE
        ENDIF
        FOREACH VAR joinContext IN query:Joins
            IF joinContext:Kind != FoxSelectJoinKind.Inner .AND. !joinContext:IsCommaSource
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD StableJoinSources(query AS FoxSelectContext) AS LOGIC
        IF DbTransactionManager.CurrentLevel > 0
            RETURN FALSE
        ENDIF
        FOREACH VAR tableName IN query:TableList
            VAR rdd := SqlWorkarea.TryGetRdd(tableName)
            IF !IsStableDbfSource(rdd) .OR. IsMemoryVariableAlias(rdd) .OR. !SqlWorkarea.IsWorkareaUnfilteredUnordered(rdd)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD PrepareMultiTableWhereCandidates(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        wherePlan AS SqlSelectWherePlan, hasOuterJoin AS LOGIC, ;
        outerJoinState AS SqlOuterJoinRuntimeState, ;
        aliasScope AS SqlAliasScope) AS SqlMultiTableWhereCandidates
        IF !SqlOptimizationsEnabled() .OR. tableNames == NULL .OR. tableNames:Count <= 1 .OR. ;
           wherePlan:NeedsPerRowSubqueryRefresh .OR. hasOuterJoin .OR. ;
           (outerJoinState != NULL .AND. outerJoinState:OuterJoinRows != NULL)
            RETURN NULL
        ENDIF

        IF (wherePlan:HasWhereClause .AND. wherePlan:CandidateClause == NULL) .OR. ;
           !HasSafeJoinPredicates(selectCtx, aliasScope, FALSE, SqlPredicateUse.Candidate)
            RETURN NULL
        ENDIF
        VAR hasOn := tableNames:Count == 2 .AND. QueryOptimizer.HasJoinRestriction(selectCtx)
        IF !wherePlan:HasWhereClause .AND. !hasOn
            RETURN NULL
        ENDIF
        VAR stable := CanPruneCrossTableOr(selectCtx, wherePlan:Facts)
        VAR adaptive := stable .AND. wherePlan:CandidateClause == selectCtx:WhereClause .AND. ;
            tableNames:Count == 2 .AND. CanFilterJoinSources(selectCtx) .AND. aliasScope:Parent == NULL
        VAR includeOn := hasOn .AND. adaptive .AND. StableJoinSources(selectCtx) .AND. ;
            HasSafeJoinPredicates(selectCtx, aliasScope, FALSE)
        IF !wherePlan:HasWhereClause .AND. !includeOn
            RETURN NULL
        ENDIF
        VAR result := SqlMultiTableWhereCandidates{}
        VAR multiTablePlan := QueryOptimizer.OptimizeMultiTableQuery(wherePlan:CandidateClause, aliasScope, ;
            SqlWorkarea.CollectTableRecordCounts(tableNames), TRUE, stable, ;
            IIF(adaptive, wherePlan:ThreeValueWhere, NULL), IIF(includeOn, selectCtx, NULL))
        FOR LOCAL tableIdx := 1 AS DWORD TO tableNames:Count
            VAR candidateTable := tableNames[(INT)tableIdx - 1]
            IF multiTablePlan:CandidateBitmaps:TryGetValue(candidateTable, OUT VAR candidateBitmap) .AND. ;
               !candidateBitmap:IsAllMatch()
                result:CandidateBitmaps[candidateTable] := candidateBitmap
            ENDIF
        NEXT
        RETURN result

    // Discarding a pair must not suppress a failure in a surrounding AND, even when the OR is UNKNOWN.
    PRIVATE STATIC METHOD IndependentOr(expression AS SqlExpressionContext, aliases AS SqlAliasScope) AS SqlLogicExpressionContext
        IF !(UnwrapParens(expression) IS SqlLogicExpressionContext VAR pair)
            RETURN NULL
        ENDIF
        IF pair:Op:Type == XTokenType.OR
            RETURN pair
        ENDIF
        IF pair:Op:Type == XTokenType.AND
            VAR left := IndependentOr(pair:Left, aliases)
            IF left != NULL
                RETURN IIF(IsSafeEarlyExitPredicate(pair:Right, aliases), left, NULL)
            ENDIF
            VAR right := IndependentOr(pair:Right, aliases)
            IF right != NULL .AND. IsSafeEarlyExitPredicate(pair:Left, aliases)
                RETURN right
            ENDIF
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD TryBuildIndependentOrRows(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        aliases AS IDictionary<STRING,STRING>, facts AS SqlExpressionFacts, candidates AS SqlMultiTableWhereCandidates, ;
        rowSource OUT ISqlSelectRowSource) AS LOGIC
        rowSource := NULL
        IF tableNames:Count != 2 .OR. selectCtx:Joins:Count != 1 .OR. !selectCtx:Joins[0]:IsCommaSource .OR. ;
           !(aliases IS SqlAliasScope VAR scope) .OR. scope:Parent != NULL .OR. candidates == NULL
            RETURN FALSE
        ENDIF
        VAR disjunction := IndependentOr(selectCtx:WhereClause, scope)
        IF disjunction == NULL .OR. !CanPruneCrossTableOr(selectCtx, facts)
            RETURN FALSE
        ENDIF
        VAR leftName := tableNames[0]
        VAR rightName := tableNames[1]
        VAR leftRdd := SqlWorkarea.GetRddRequired(leftName, "SELECT outer source")
        VAR rightRdd := SqlWorkarea.GetRddRequired(rightName, "SELECT inner source")
        IF Object.ReferenceEquals(leftRdd, rightRdd) .OR. ;
           !SqlWorkarea.IsWorkareaUnfilteredUnordered(leftRdd) .OR. !SqlWorkarea.IsWorkareaUnfilteredUnordered(rightRdd)
            RETURN FALSE
        ENDIF
        VAR leftRows := candidates:GetOrMaterializeRows(leftName)
        VAR rightRows := candidates:GetOrMaterializeRows(rightName)
        IF (leftRows != NULL .AND. leftRows:Count == 0) .OR. (rightRows != NULL .AND. rightRows:Count == 0)
            RETURN FALSE
        ENDIF
        VAR leftCount := (LONG)leftRdd:RecCount
        VAR rightCount := (LONG)rightRdd:RecCount
        VAR restricted := !Object.ReferenceEquals(disjunction, UnwrapParens(selectCtx:WhereClause))
        IF !QueryOptimizer.TryBuildIndependentOrBitmaps(disjunction, scope, leftName, rightName, leftCount, rightCount, ;
            restricted, OUT VAR leftBitmap, OUT VAR rightBitmap)
            RETURN FALSE
        ENDIF

        // Compare with the pairs the ordinary scan would visit after common restrictions.
        IF candidates:TryGetBitmap(leftName, OUT VAR leftBase)
            leftBitmap:And(leftBase)
            leftCount := leftBase:CountMatches()
        ENDIF
        IF candidates:TryGetBitmap(rightName, OUT VAR rightBase)
            rightBitmap:And(rightBase)
            rightCount := rightBase:CountMatches()
        ENDIF
        VAR leftMatches := leftBitmap:CountMatches()
        VAR candidatePairs := (DECIMAL)leftMatches * rightCount + (DECIMAL)(leftCount - leftMatches) * rightBitmap:CountMatches()
        IF candidatePairs * 2 > (DECIMAL)leftCount * rightCount
            RETURN FALSE
        ENDIF

        LOCAL rightCandidates AS List<LONG>
        IF rightRows != NULL
            rightCandidates := rightRows:FindAll({ recNo => rightBitmap:GetMatchState(recNo) == RecordBitmap.RecordMatchState.Match })
        ELSE
            VAR savedRecNo := rightRdd:RecNo
            TRY
                rightCandidates := MaterializeCandidateRecordList(rightName, rightBitmap)
            FINALLY
                SqlWorkarea.GoToChecked(rightRdd, savedRecNo)
            END TRY
        ENDIF
        rowSource := SqlSelectIndependentOrRows{leftRdd, rightRdd, leftBitmap, rightCandidates, leftRows, rightRows}
        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndependentCrossTableOrPlans)
        RETURN TRUE

    PRIVATE STATIC METHOD CanPruneCrossTableOr(selectCtx AS FoxSelectContext, ;
        whereAnalysis := NULL AS SqlExpressionFacts) AS LOGIC
        RETURN !selectCtx:HasNestedJoinGroups .AND. !HasOuterJoin(selectCtx) .AND. ;
            HasStableJoinExpressions(selectCtx, whereAnalysis)

    PRIVATE STATIC METHOD HasStableJoinExpressions(selectCtx AS FoxSelectContext, ;
        whereAnalysis := NULL AS SqlExpressionFacts) AS LOGIC
        IF whereAnalysis == NULL
            whereAnalysis := SqlExpressionAnalysis.Analyze(selectCtx:WhereClause)
        ENDIF
        IF whereAnalysis:ContainsSubquery .OR. whereAnalysis:ContainsPotentiallyVolatileOperation
            RETURN FALSE
        ENDIF
        FOREACH VAR joinContext IN selectCtx:Joins
            VAR onAnalysis := SqlExpressionAnalysis.Analyze(joinContext:OnClause)
            IF onAnalysis:ContainsSubquery .OR. onAnalysis:ContainsPotentiallyVolatileOperation
                RETURN FALSE
            ENDIF
        NEXT
        RETURN !ContainsVolatileSelectOutput(selectCtx)

    INTERNAL STATIC METHOD BindSelectField(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        logicalOnly := FALSE AS LOGIC) AS SqlExpressionPlan
        VAR pos := BindSelectFieldPosition(expression, aliases, OUT VAR rdd, logicalOnly)
        RETURN IIF(pos > 0, SqlExpressionPlan.ForField(rdd, (DWORD)pos), NULL)

    PRIVATE STATIC METHOD BindSelectFieldPosition(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        rdd OUT IRdd, logicalOnly := FALSE AS LOGIC) AS INT
        VAR field := ResolveSelectField(expression, aliases, OUT rdd, TRUE)
        IF field == NULL .OR. (logicalOnly .AND. field:FieldType != DbFieldType.Logic)
            RETURN 0
        ENDIF
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.DirectFieldBindings)
        RETURN (INT)field:Ordinal

    PRIVATE STATIC METHOD CanBindSelectFields(query AS FoxSelectContext, tableNames AS IList<STRING>, ;
        aliases AS SqlAliasScope, whereFacts := NULL AS SqlExpressionFacts) AS LOGIC
        IF !RuntimeState.Optimize .OR. !SqlOptimizationsEnabled() .OR. ;
           !HasStableJoinExpressions(query, whereFacts) .OR. ContainsPotentiallyVolatileExpression(query:TopExpression)
            RETURN FALSE
        ENDIF
        // A comma group can read the original position of an out-of-scope source.
        IF tableNames:Count > 2 .AND. (query:FromRoot == NULL .OR. ;
           !JoinOperandsInScope(query:FromRoot, query, aliases, OUT VAR _, OUT VAR _))
            RETURN FALSE
        ENDIF
        FOREACH VAR tableName IN tableNames
            VAR rdd := SqlWorkarea.TryGetRdd(tableName)
            IF !IsStableDbfSource(rdd, FALSE) .OR. IsMemoryVariableAlias(rdd)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    // The macro compiler interprets a physical M->field as a memory variable.
    PRIVATE STATIC METHOD IsMemoryVariableAlias(rdd AS IRdd) AS LOGIC
        RETURN String.Equals(rdd:Alias, "M", StringComparison.OrdinalIgnoreCase)

    // Custom drivers can observe individual field reads and record positioning.
    PRIVATE STATIC METHOD IsBuiltinDbf(rdd AS IRdd) AS LOGIC
        RETURN rdd != NULL .AND. (rdd:Driver == "DBFVFP" .OR. rdd:Driver == "DBFCDX" .OR. rdd:Driver == "DBF") .AND. ;
            RegisteredRDD.Find(rdd:Driver)?:RddType == rdd:GetType()

    PRIVATE STATIC METHOD IsStableDbfSource(rdd AS IRdd, requireExclusive := TRUE AS LOGIC) AS LOGIC
        RETURN rdd IS Workarea VAR area .AND. (!requireExclusive .OR. area:Exclusive) .AND. ;
            !area:HasRelations .AND. !area:HasActiveFilter .AND. ;
            rdd:Info(DBI_ISDBF, NULL) IS LOGIC VAR dbf .AND. dbf .AND. ;
            !(DbTransactionManager.CurrentLevel > 0 .AND. DbTransactionManager.IsRddTransactable(rdd))

    // Only the root conjunction has a one-to-one mapping to the compiled AND leaves.
    PRIVATE STATIC METHOD RemoveExactTerms(plan AS SqlExpressionPlan, terms AS SqlTermCoverage[], pos REF INT) AS SqlExpressionPlan
        IF pos >= terms:Length
            RETURN plan
        ENDIF
        IF plan:Kind != SqlExpressionPlanKind.AndOp
            pos++
            RETURN IIF(terms[pos] == SqlTermCoverage.Exact, NULL, plan)
        ENDIF
        VAR left := RemoveExactTerms(plan:Left, terms, REF pos)
        VAR right := RemoveExactTerms(plan:Right, terms, REF pos)
        IF left == NULL .OR. right == NULL
            RETURN left ?? right
        ENDIF
        plan:Left := left
        plan:Right := right
        RETURN plan

    // CDX positions are one-based in physical key order, even for descending tags.
    // Zero denotes an empty range. A missing or inconsistent position requires a scan.
    PRIVATE STATIC METHOD RangePosition(rdd AS IRdd, bounds AS SqlRangeBounds, records AS LONG, ;
        descending AS LOGIC, lower AS LOGIC) AS LONG
        VAR endPosition := IIF(lower, 1, records)
        IF !IIF(lower, bounds:HasLower, bounds:HasUpper)
            RETURN endPosition
        ENDIF
        VAR fromTop := lower != descending
        VAR ordinal := bounds:RangeField:Ordinal
        SqlIndexHelper.PositionIndex(rdd, fromTop, descending, NULL)
        IF !rdd:BoF .AND. !rdd:EoF .AND. bounds:ContainsKey(USUAL{rdd:GetValue(ordinal)})
            RETURN endPosition
        ENDIF
        SqlIndexHelper.PositionIndex(rdd, fromTop, descending, bounds)
        IF rdd:BoF .OR. rdd:EoF .OR. !bounds:ContainsKey(USUAL{rdd:GetValue(ordinal)})
            RETURN 0
        ENDIF
        // Position walks preceding CDX leaves. Near the end, a very short range
        // is cheaper to collect directly. Otherwise use the position after the skip.
        VAR ahead := IIF(lower, Math.Min(64, records >> 10), 0)
        IF ahead > 0
            VAR start := rdd:RecNo
            SqlWorkarea.SkipChecked(rdd, IIF(descending, -ahead, ahead))
            IF rdd:BoF .OR. rdd:EoF .OR. (bounds:HasUpper .AND. !bounds:ContainsKey(USUAL{rdd:GetValue(ordinal)}))
                // CDX treats simultaneous BOF and EOF as an empty tag until repositioned by record number.
                IF rdd:BoF .AND. rdd:EoF
                    SqlWorkarea.GoToChecked(rdd, start)
                ENDIF
                RETURN -1
            ENDIF
        ENDIF
        RuntimeState.LastRddError := NULL
        VAR raw := rdd:OrderInfo(DBOI_POSITION, DbOrderInfo{})
        IF RuntimeState.LastRddError IS Exception VAR failure
            THROW failure
        ENDIF
        IF raw IS DWORD VAR position .AND. position > ahead .AND. position <= records .AND. ;
           (LONG)position - ahead != endPosition
            RETURN (LONG)position - ahead
        ENDIF
        RETURN -1

    INTERNAL STATIC METHOD IsDescendingOrder(rdd AS IRdd, order AS LONG) AS LOGIC
        RETURN (LOGIC)rdd:OrderInfo(DBOI_ISDESC, DbOrderInfo{}{Order := order})

    PRIVATE STATIC METHOD RangeSpan(rdd AS IRdd, bounds AS SqlRangeBounds, records AS LONG, descending AS LOGIC, ;
        first OUT LONG, last OUT LONG, pending := NULL AS SqlSelectIndexTerm) AS LONG
        IF pending != NULL .AND. pending:FirstPosition > 0
            first := pending:FirstPosition
            last := pending:LastPosition
            RETURN last - first + 1
        ENDIF
        first := RangePosition(rdd, bounds, records, descending, TRUE)
        last := IIF(first > 0, RangePosition(rdd, bounds, records, descending, FALSE), first)
        IF last == 0
            RETURN 0
        ENDIF
        RETURN IIF(first > 0 .AND. last >= first, last - first + 1, -1)

    // Count sorted, disjoint intervals under one order. Never publish a partial count.
    PRIVATE STATIC METHOD IndexedRangeCount(rdd AS IRdd, intervals AS List<SqlRangeBounds>, records AS LONG) AS LONG
        VAR bounds := intervals[0]
        VAR total := 0
        IF !RunIndexProbe(rdd, { =>
            VAR descending := IsDescendingOrder(rdd, bounds:OrderNumber)
            VAR previous := 0
            FOREACH VAR range IN intervals
                range:Compare := bounds:Compare
                VAR matches := RangeSpan(rdd, range, records, descending, OUT VAR first, OUT VAR last)
                IF matches < 0 .OR. (matches > 0 .AND. first <= previous)
                    RETURN FALSE
                ENDIF
                IF matches > 0
                    total += matches
                    previous := last
                ENDIF
            NEXT
            RETURN TRUE
        }, bounds:OrderNumber) .OR. rdd:RecCount != records
            RETURN -1
        ENDIF
        RETURN total

    PRIVATE CONST SmallCandidateLimit := 64 AS INT

    PRIVATE STATIC METHOD RangeBitmap(rdd AS IRdd, bounds AS SqlRangeBounds, records AS LONG, ;
        aggregation AS SqlSelectAggregationContext, pending := NULL AS SqlSelectIndexTerm) AS RecordBitmap
        LOCAL bitmap := NULL AS RecordBitmap
        VAR matches := -1
        IF !RunIndexProbe(rdd, { =>
            VAR descending := IsDescendingOrder(rdd, bounds:OrderNumber)
            VAR resume := pending != NULL .AND. pending:FirstPosition > 0
            matches := RangeSpan(rdd, bounds, records, descending, OUT VAR first, OUT VAR last, pending)
            // A deferred equality has already seen another match beyond the probe limit and its extra entry.
            IF pending != NULL .AND. pending:IsPoint
                IF matches <= SmallCandidateLimit + 1
                    RETURN FALSE
                ENDIF
            ELSEIF pending != NULL .AND. !resume .AND. matches > SmallCandidateLimit .AND. records - matches > SmallCandidateLimit
                // Try another range first only if both the matches and their complement are costly.
                pending:FirstPosition := first
                pending:LastPosition := last
                RETURN TRUE
            ENDIF
            IF matches >= 0 .AND. aggregation != NULL .AND. aggregation:HasCount .AND. ;
               (aggregation:CountOnly .OR. aggregation:MinMaxField?:Ordinal == bounds:RangeField:Ordinal)
                RETURN TRUE
            ENDIF
            bitmap := RecordBitmap{}{Length := records}
            IF matches == 0
                RETURN TRUE
            ENDIF
            VAR field := bounds:RangeField
            IF matches <= (records >> 1)
                // Only a validated upper-only range is still at its first key. Lower probes can look ahead.
                VAR upperPosition := IIF(!resume .AND. !bounds:HasLower .AND. matches > 0, last, 0)
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
                RETURN QueryOptimizer.CollectRangeBitmap(bitmap, descending, bounds:LowerValue, bounds:LowerInclusive, ;
                    bounds:UpperValue, bounds:UpperInclusive, field:FieldTypeStr, field:Ordinal, TRUE, NULL, upperPosition) != NULL
            ENDIF
            // The two excluded tails are disjoint. Invert only after both scans succeed.
            IF (first > 1 .AND. QueryOptimizer.CollectRangeBitmap(bitmap, descending, NULL, FALSE, ;
                    bounds:LowerValue, !bounds:LowerInclusive, field:FieldTypeStr, field:Ordinal, TRUE) == NULL) .OR. ;
               (last < records .AND. QueryOptimizer.CollectRangeBitmap(bitmap, descending, ;
                    bounds:UpperValue, !bounds:UpperInclusive, NULL, FALSE, field:FieldTypeStr, field:Ordinal, TRUE) == NULL)
                RETURN FALSE
            ENDIF
            bitmap:Not()
            RETURN TRUE
        }, bounds:OrderNumber) .OR. rdd:RecCount != records
            RETURN NULL
        ENDIF
        IF bitmap == NULL .AND. aggregation != NULL
            aggregation:RangeCount := matches
            aggregation:RangeRecords := records
            IF !aggregation:CountOnly
                aggregation:IndexRange := bounds
            ENDIF
        ELSEIF bitmap != NULL .AND. matches > (records >> 1)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.BroadRangePlans)
        ENDIF
        RETURN bitmap

    PRIVATE STATIC METHOD SmallCandidateSet(bitmap AS RecordBitmap) AS LOGIC
        VAR rec := bitmap:NextMatch(1)
        FOR VAR i := 1 TO SmallCandidateLimit
            IF rec == 0 .OR. rec == bitmap:Length
                RETURN TRUE
            ENDIF
            rec := bitmap:NextMatch(rec + 1)
        NEXT
        RETURN rec == 0

    PRIVATE STATIC METHOD TermRangeBitmap(rdd AS IRdd, term AS SqlSelectIndexTerm, records AS LONG, ;
        usePositions AS LOGIC) AS RecordBitmap
        VAR bitmap := RangeBitmap(rdd, term:Bounds, records, NULL, IIF(usePositions, term, NULL))
        VAR ranges := term:Intervals
        IF ranges == NULL .OR. bitmap == NULL
            RETURN bitmap
        ENDIF
        FOR VAR i := 1 TO ranges:Count - 1
            VAR bounds := ranges[i]
            bounds:OrderNumber := term:Bounds:OrderNumber
            bounds:Compare := term:Bounds:Compare
            VAR part := RangeBitmap(rdd, bounds, records, NULL)
            IF part == NULL
                RETURN NULL
            ENDIF
            bitmap:Or(part)
        NEXT
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.MergedRangePlans)
        RETURN bitmap

    PRIVATE STATIC METHOD SortDeferredRanges(ranges AS List<SqlSelectIndexTerm>, records AS LONG) AS VOID
        // A broad range scans its excluded tails. For equal work prefer the smaller result.
        ranges:Sort({ left, right =>
            VAR a := left:LastPosition - left:FirstPosition + 1
            VAR b := right:LastPosition - right:FirstPosition + 1
            VAR cost := Math.Min(a, records - a):CompareTo(Math.Min(b, records - b))
            IF cost != 0
                RETURN cost
            ENDIF
            RETURN IIF(a != b, a:CompareTo(b), left:Bounds:RangeField:Ordinal:CompareTo(right:Bounds:RangeField:Ordinal))
        })
        RETURN

    PRIVATE STATIC METHOD FilterCandidates(rdd AS IRdd, term AS SqlSelectIndexTerm, bitmap AS RecordBitmap) AS VOID
        VAR field := term:Bounds:RangeField:Ordinal
        VAR rec := bitmap:NextMatch(1)
        DO WHILE rec > 0
            SqlWorkarea.GoToChecked(rdd, (DWORD)rec)
            IF !QueryOptimizer.MatchesSelectTerm(term, rdd:GetValue(field))
                bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.NoMatch)
            ENDIF
            rec := bitmap:NextMatch(rec + 1)
        ENDDO
        RETURN

    // A long literal list can cost more to seek than to test once per remaining record.
    PRIVATE STATIC METHOD ScanPointSet(rdd AS IRdd, term AS SqlSelectIndexTerm, records AS LONG, ;
        candidates AS RecordBitmap) AS RecordBitmap
        VAR bitmap := candidates?:Clone() ?? RecordBitmap{}{Length := records}
        IF !RunIndexProbe(rdd, { =>
            IF candidates != NULL
                FilterCandidates(rdd, term, bitmap)
                RETURN TRUE
            ENDIF
            VAR ordinal := term:Bounds:RangeField:Ordinal
            SqlWorkarea.GoTopChecked(rdd)
            FOR VAR rec := 1 TO records
                IF rdd:EoF
                    RETURN FALSE
                ENDIF
                IF QueryOptimizer.MatchesSelectTerm(term, rdd:GetValue(ordinal))
                    bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
                ENDIF
                SqlWorkarea.SkipChecked(rdd, 1)
            NEXT
            RETURN TRUE
        }) .OR. rdd:RecCount != records
            RETURN NULL
        ENDIF
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.PointScanPlans)
        RETURN bitmap

    // Short runs are already in the bitmap. Collect only the remaining long runs,
    // or replace the bitmap with the complement of the gaps between sorted keys.
    PRIVATE STATIC METHOD FinishPointSet(bitmap AS RecordBitmap, keys AS List<OBJECT>, runs AS List<OBJECT>, ;
        field AS RddFieldInfo, descending AS LOGIC, matches AS LONG) AS LOGIC
        IF matches > (bitmap:Length >> 1)
            bitmap:Clear()
            IF matches < bitmap:Length
                LOCAL lower := NULL AS OBJECT
                FOR VAR i := 0 TO keys:Count
                    VAR upper := IIF(i < keys:Count, keys[i], NULL)
                    IF QueryOptimizer.CollectRangeBitmap(bitmap, descending, lower, FALSE, upper, FALSE, ;
                        field:FieldTypeStr, field:Ordinal, TRUE) == NULL
                        RETURN FALSE
                    ENDIF
                    lower := upper
                NEXT
            ENDIF
            bitmap:Not()
        ELSE
            FOREACH VAR key IN runs
                IF QueryOptimizer.CollectRangeBitmap(bitmap, descending, key, TRUE, key, TRUE, ;
                    field:FieldTypeStr, field:Ordinal, TRUE) == NULL
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        RETURN bitmap:CountMatches() == matches

    // Count-only probes need at most the first few record numbers for a sparse bitmap.
    PRIVATE STATIC METHOD PointResult(records AS LONG, rows AS List<LONG>, matches AS LONG, ;
        aggregation AS SqlSelectAggregationContext) AS RecordBitmap
        IF aggregation != NULL .AND. matches > SmallCandidateLimit
            aggregation:RangeCount := matches
            aggregation:RangeRecords := records
            RETURN NULL
        ENDIF
        VAR bitmap := RecordBitmap{}{Length := records}
        FOREACH VAR rec IN rows
            bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
        NEXT
        RETURN bitmap

    // Keys arrive in ascending SQL order. A long run needs verified, disjoint CDX positions.
    PRIVATE STATIC METHOD MeasurePointRun(rdd AS IRdd, bounds AS SqlRangeBounds, key AS OBJECT, records AS LONG, ;
        hits AS LONG, complete AS LOGIC, runs REF SqlPointRuns, stopOnRun := FALSE AS LOGIC) AS LONG
        IF !complete
            IF hits <= SmallCandidateLimit
                RETURN -1
            ENDIF
            bounds:HasLower := TRUE
            bounds:HasUpper := TRUE
            bounds:LowerInclusive := TRUE
            bounds:UpperInclusive := TRUE
            bounds:LowerValue := key
            bounds:UpperValue := key
            // The inclusive probe can stop just beyond a complete 65-entry run.
            IF bounds:ContainsKey(USUAL{rdd:GetValue(bounds:RangeField:Ordinal)})
                IF stopOnRun
                    runs:Deferred := TRUE
                    RETURN -1
                ENDIF
                IF runs:LongKeys == NULL
                    runs:LongKeys := List<OBJECT>{}
                    runs:Descending := IsDescendingOrder(rdd, bounds:OrderNumber)
                ENDIF
                // CDX walks every duplicate to seek the last key. For integers, seek the
                // exclusive upper bound instead. At Int32.MaxValue the tag ends here.
                IF key IS INT VAR n .AND. bounds:RangeField:FieldType == DbFieldType.Integer .AND. n < Int32.MaxValue
                    bounds:UpperInclusive := FALSE
                    bounds:UpperValue := n + 1
                ENDIF
                VAR span := RangeSpan(rdd, bounds, records, runs:Descending, OUT VAR first, OUT VAR last)
                IF span <= hits .OR. first <= runs:Previous
                    RETURN -1
                ENDIF
                runs:Previous := last
                runs:LongKeys:Add(key)
                RETURN span
            ENDIF
        ENDIF
        IF hits > records - runs:Previous
            RETURN -1
        ENDIF
        runs:Previous += hits
        RETURN hits

    PRIVATE STATIC METHOD PointSetBitmap(rdd AS IRdd, term AS SqlSelectIndexTerm, records AS LONG, ;
        aggregation AS SqlSelectAggregationContext, candidates AS RecordBitmap, capped OUT LOGIC, ;
        stopOnRun := FALSE AS LOGIC) AS RecordBitmap
        capped := FALSE
        VAR remaining := candidates?:CountMatches() ?? records
        VAR scan := FALSE
        IF (INT64)term:Keys:Count * 4 >= remaining
            RETURN ScanPointSet(rdd, term, records, candidates)
        ENDIF
        VAR bounds := term:Bounds
        VAR keys := List<OBJECT>{term:Keys}
        keys:Sort()
        VAR rows := IIF(aggregation != NULL, List<LONG>{}, NULL)
        VAR bitmap := IIF(aggregation == NULL, RecordBitmap{}{Length := records}, NULL)
        VAR hits := 0
        LOCAL collect := { rec =>
            hits++
            IF bitmap != NULL
                bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
            ELSEIF rows:Count < SmallCandidateLimit
                rows:Add(rec)
            ENDIF
        } AS Action<LONG>
        VAR runs := SqlPointRuns{}
        VAR matches := 0
        VAR success := RunIndexProbe(rdd, { =>
            TRY
                FOREACH VAR key IN keys
                    hits := 0
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
                    VAR complete := SqlIndexHelper.TryCollectEqualitySeekRecNos(key, SmallCandidateLimit, ;
                        collect, bounds:FieldName, bounds:RangeField:Ordinal)
                    VAR count := MeasurePointRun(rdd, bounds, key, records, hits, complete, REF runs, stopOnRun)
                    IF count < 0
                        RETURN FALSE
                    ENDIF
                    matches += count
                NEXT
                IF aggregation != NULL .OR. runs:LongKeys == NULL
                    RETURN TRUE
                ENDIF
                IF candidates != NULL .AND. Math.Min(matches, records - matches) >= remaining
                    scan := TRUE
                    RETURN TRUE
                ENDIF
                RETURN FinishPointSet(bitmap, keys, runs:LongKeys, bounds:RangeField, runs:Descending, matches)
            CATCH failure AS Exception WHEN !SqlIndexHelper.IsFatalOrStorageException(failure)
                RETURN FALSE
            END TRY
        }, bounds:OrderNumber)
        capped := runs:Deferred .AND. rdd:RecCount == records
        IF !success .OR. rdd:RecCount != records
            RETURN NULL
        ENDIF
        IF scan
            RETURN ScanPointSet(rdd, term, records, candidates)
        ENDIF
        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.InListSeeks)
        IF aggregation != NULL
            RETURN PointResult(records, rows, matches, aggregation)
        ENDIF
        IF runs:LongKeys != NULL .AND. matches > (records >> 1)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.BroadRangePlans)
        ENDIF
        RETURN bitmap

    // Keep an incomplete duplicate run out of the candidate bitmap. All speculative IN keys share one budget.
    PRIVATE STATIC METHOD PointBitmap(rdd AS IRdd, term AS SqlSelectIndexTerm, records AS LONG, ;
        bounded AS LOGIC, capped OUT LOGIC, aggregation := NULL AS SqlSelectAggregationContext, ;
        adaptive := FALSE AS LOGIC, candidates := NULL AS RecordBitmap) AS RecordBitmap
        VAR bounds := term:Bounds
        capped := FALSE
        IF bounds:OrderNumber == 0 .AND. !QueryOptimizer.BindSelectRange(bounds)
            RETURN NULL
        ENDIF
        IF adaptive .AND. term:Keys != NULL
            RETURN PointSetBitmap(rdd, term, records, aggregation, candidates, OUT capped)
        ENDIF
        IF !bounded .AND. term:Keys == NULL
            RETURN RangeBitmap(rdd, bounds, records, NULL, term)
        ENDIF
        IF bounded .AND. term:Keys != NULL .AND. term:Keys:Count > SmallCandidateLimit
            capped := TRUE
            RETURN NULL
        ENDIF
        VAR rows := IIF(bounded, List<LONG>{}, NULL)
        VAR bitmap := IIF(bounded, NULL, RecordBitmap{}{Length := records})
        VAR success := CollectPointRecords(rdd, term, records, rows, bitmap)
        IF rdd:RecCount != records
            RETURN NULL
        ENDIF
        IF !success
            capped := bounded .AND. rows:Count > SmallCandidateLimit
            IF capped .AND. adaptive
                RETURN RangeBitmap(rdd, bounds, records, aggregation, term)
            ENDIF
            RETURN NULL
        ENDIF
        IF bounded
            RETURN PointResult(records, rows, rows:Count, aggregation)
        ENDIF
        RETURN bitmap

    // A bounded probe can return record numbers directly without a table-sized bitmap.
    PRIVATE STATIC METHOD CollectPointRecords(rdd AS IRdd, term AS SqlSelectIndexTerm, records AS LONG, ;
        rows AS List<LONG>, bitmap AS RecordBitmap) AS LOGIC
        VAR bounds := term:Bounds
        VAR bounded := rows != NULL
        LOCAL collect := { rec =>
            IF bounded
                rows:Add(rec)
            ELSE
                bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
            ENDIF
        } AS Action<LONG>
        LOCAL seek := { key =>
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            RETURN SqlIndexHelper.TryCollectEqualitySeekRecNos(key, IIF(bounded, SmallCandidateLimit - rows:Count, records), ;
                collect, bounds:FieldName, bounds:RangeField:Ordinal)
        } AS Func<OBJECT, LOGIC>
        RETURN RunIndexProbe(rdd, { =>
            TRY
                IF term:Keys == NULL
                    VAR complete := seek(bounds:LowerValue)
                    // The inclusive walk advances past the extra match. A new key also ends the run.
                    RETURN complete .OR. (rows:Count > SmallCandidateLimit .AND. ;
                        !bounds:ContainsKey(USUAL{rdd:GetValue(bounds:RangeField:Ordinal)}))
                ENDIF
                FOREACH VAR key IN term:Keys
                    IF !seek(key) .OR. (bounded .AND. rows:Count > SmallCandidateLimit)
                        RETURN FALSE
                    ENDIF
                NEXT
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.InListSeeks)
                RETURN TRUE
            CATCH failure AS Exception WHEN !SqlIndexHelper.IsFatalOrStorageException(failure)
                rows?:Clear()
                RETURN FALSE
            END TRY
        }, bounds:OrderNumber)

    PRIVATE STATIC METHOD CompoundBitmap(rdd AS IRdd, records AS LONG, ;
        terms AS List<SqlSelectIndexTerm>, rangeCount AS INT, complete OUT LOGIC, coverage OUT SqlTermCoverage[], ;
        requireComplete := FALSE AS LOGIC, pointsCapped := FALSE AS LOGIC) AS RecordBitmap
        complete := TRUE
        coverage := NULL
        LOCAL result := NULL AS RecordBitmap
        LOCAL pending := NULL AS SqlSelectIndexTerm
        LOCAL deferred := NULL AS List<SqlSelectIndexTerm>
        LOCAL points := NULL AS List<SqlSelectIndexTerm>
        VAR nextDeferred := 0
        VAR checkSize := FALSE
        // Try short point lookups, bounded and open-ended ranges, then any deferred points.
        FOR VAR priority := 0 TO 3
            VAR pass := IIF(priority == 3, points, terms)
            IF pass == NULL
                EXIT
            ENDIF
            VAR i := 0
            DO WHILE i < pass:Count .OR. (pending != NULL .AND. priority == 2)
                // Resume a single range after the next intersection. A batch waits for all probes.
                VAR term := pending
                VAR resume := pending != NULL .AND. (i == pass:Count .OR. (checkSize .AND. deferred == NULL))
                IF !resume
                    term := pass[i]
                    i++
                    IF priority != 3 .AND. (term:Probed .OR. term:Priority != priority)
                        LOOP
                    ENDIF
                    term:Probed := TRUE
                ENDIF
                IF checkSize .AND. SmallCandidateSet(result)
                    IF requireComplete
                        RETURN FilterRemainingTerms(rdd, terms, result)
                    ENDIF
                    complete := FALSE
                    EXIT
                ENDIF
                checkSize := FALSE
                LOCAL bitmap AS RecordBitmap
                IF term:IsPoint
                    VAR capped := pointsCapped .AND. priority == 0
                    bitmap := IIF(capped, NULL, PointBitmap(rdd, term, records, priority == 0, OUT capped, ;
                        NULL, priority == 3, result))
                    IF bitmap == NULL
                        IF capped
                            points ??= List<SqlSelectIndexTerm>{}
                            points:Add(term)
                        ELSEIF requireComplete
                            RETURN NULL
                        ENDIF
                        LOOP
                    ENDIF
                ELSE
                    IF resume
                        IF deferred != NULL
                            IF nextDeferred == 0
                                SortDeferredRanges(deferred, records)
                            ENDIF
                            term := deferred[nextDeferred]
                            nextDeferred++
                        ENDIF
                        IF deferred == NULL .OR. nextDeferred == deferred:Count
                            pending := NULL
                        ENDIF
                    ELSE
                        IF term:Intervals == NULL
                            rangeCount--
                        ENDIF
                        IF term:Bounds:OrderNumber == 0 .AND. !QueryOptimizer.BindSelectRange(term:Bounds)
                            LOOP
                        ENDIF
                    ENDIF
                    VAR defer := term:Intervals == NULL .AND. (rangeCount > 0 .OR. deferred != NULL)
                    bitmap := TermRangeBitmap(rdd, term, records, defer .OR. resume)
                    IF bitmap == NULL
                        IF !resume .AND. term:FirstPosition > 0 .AND. rdd:RecCount == records
                            IF pending == NULL
                                pending := term
                            ELSE
                                deferred ??= List<SqlSelectIndexTerm>{} { pending }
                                deferred:Add(term)
                            ENDIF
                            LOOP
                        ENDIF
                        RETURN NULL
                    ENDIF
                ENDIF
                term:Covered := TRUE
                IF result == NULL
                    result := bitmap
                ELSE
                    result:And(bitmap)
                ENDIF
                IF result:NextMatch(1) == 0
                    RETURN IIF(rdd:RecCount == records, result, NULL)
                ENDIF
                checkSize := TRUE
            ENDDO
            IF !complete
                EXIT
            ENDIF
        NEXT
        IF result == NULL .OR. rdd:RecCount != records
            RETURN NULL
        ENDIF
        IF requireComplete
            RETURN result
        ENDIF
        coverage := SqlTermCoverage[]{terms:Count}
        FOR VAR i := 0 TO terms:Count - 1
            IF terms[i]:Covered
                coverage[i + 1] := SqlTermCoverage.Exact
            ELSE
                complete := FALSE
            ENDIF
        NEXT
        RETURN result

    PRIVATE CONST MinCdxProbeRows := 1024 AS INT

    PRIVATE STATIC METHOD SupportsCdxProbes(rdd AS IRdd, records AS LONG) AS LOGIC
        RETURN records >= MinCdxProbeRows .AND. (rdd:Driver == "DBFCDX" .OR. rdd:Driver == "DBFVFP")

    PRIVATE STATIC METHOD SingleTableCandidates(candidate AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, records AS LONG, table := NULL AS STRING) AS RecordBitmap
        IF candidate == NULL
            RETURN NULL
        ENDIF
        RETURN IIF(predicate != NULL, AdaptiveCandidates(candidate, predicate, aliases, rdd, records), NULL) ?? ;
            QueryOptimizer.OptimizeQuery(candidate, records, aliases, TRUE, table)

    INTERNAL STATIC METHOD AdaptiveCandidates(query AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, records AS LONG, ;
        sourceTerms := NULL AS IList<SqlExpressionContext>) AS RecordBitmap
        IF rdd == NULL .OR. !SupportsCdxProbes(rdd, records) .OR. SetDeleted() .OR. !IsStableDbfSource(rdd) .OR. ;
           IsMemoryVariableAlias(rdd) .OR. SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_NUMBER) != 0
            RETURN NULL
        ENDIF
        VAR terms := QueryOptimizer.SelectTerms(query, predicate, aliases, rdd, OUT VAR rangeCount, sourceTerms)
        IF !BindCandidateTerms(terms)
            RETURN NULL
        ENDIF
        IF terms:Count == 1
            VAR term := terms[0]
            IF term:IsPoint
                RETURN PointBitmap(rdd, term, records, TRUE, OUT VAR _, NULL, TRUE)
            ENDIF
            RETURN RangeBitmap(rdd, term:Bounds, records, NULL)
        ENDIF
        RETURN CompoundBitmap(rdd, records, terms, rangeCount, OUT VAR _, OUT VAR _, TRUE)

    PRIVATE STATIC METHOD FilterRemainingTerms(rdd AS IRdd, terms AS List<SqlSelectIndexTerm>, bitmap AS RecordBitmap) AS RecordBitmap
        IF !RunIndexProbe(rdd, { =>
            FOREACH VAR term IN terms
                IF term:Covered
                    LOOP
                ENDIF
                FilterCandidates(rdd, term, bitmap)
                term:Covered := TRUE
            NEXT
            RETURN TRUE
        }) .OR. rdd:RecCount != bitmap:Length
            RETURN NULL
        ENDIF
        RETURN bitmap

    PRIVATE STATIC METHOD CanUseExactBitmap(query AS FoxSelectContext, aliases AS IDictionary<STRING,STRING>, rdd AS IRdd) AS LOGIC
        RETURN RuntimeState.Optimize .AND. ;
            aliases IS SqlAliasScope VAR scope .AND. scope:Parent == NULL .AND. IsStableDbfSource(rdd) .AND. ;
            SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_NUMBER) == 0 .AND. !ContainsVolatileSelectOutput(query) .AND. ;
            !ContainsPotentiallyVolatileExpression(query:TopExpression)

    PRIVATE STATIC METHOD SelectBitmap(query AS FoxSelectContext, candidate AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, tableName AS STRING, rdd AS IRdd, predicate AS SqlExpressionPlan, ;
        aggregation := NULL AS SqlSelectAggregationContext, probe := NULL AS SqlOrderedProbe, ;
        points := NULL AS SqlSelectIndexTerm) AS SqlSelectBitmapResult
        IF candidate == NULL .OR. IsMemoryVariableAlias(rdd)
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.None, predicate}
        ENDIF
        VAR fullPredicate := candidate == query:WhereClause
        VAR records := (LONG)rdd:RecCount
        VAR canUseExact := points != NULL .OR. CanUseExactBitmap(query, aliases, rdd)
        VAR bitmap := probe?:Candidates
        IF bitmap != NULL
            RETURN ResolveBitmap(bitmap, predicate, canUseExact, NULL)
        ENDIF
        IF fullPredicate .AND. canUseExact .AND. predicate != NULL .AND. !SetDeleted() .AND. SupportsCdxProbes(rdd, records)
            VAR result := SelectIndexBitmap(query:WhereClause, aliases, rdd, records, predicate, aggregation, probe, points)
            IF result:Kind != SqlSelectBitmapKind.None
                RETURN result
            ENDIF
        ENDIF

        bitmap := QueryOptimizer.TryEvaluateExpression(candidate, (LONG)rdd:RecCount, ;
            aliases, TRUE, tableName, OUT VAR complete, OUT VAR terms)
        IF complete .AND. !fullPredicate
            // A single covered leaf has no conjunction coverage array.
            terms ??= <SqlTermCoverage>{SqlTermCoverage.Exact}
            complete := FALSE
        ENDIF
        RETURN ResolveBitmap(bitmap, predicate, canUseExact .AND. complete, IIF(canUseExact, terms, NULL), query:WhereClause)

    PRIVATE STATIC METHOD ResolveBitmap(bitmap AS RecordBitmap, predicate AS SqlExpressionPlan, ;
        complete AS LOGIC, terms AS SqlTermCoverage[], unboundWhere := NULL AS SqlExpressionContext) AS SqlSelectBitmapResult
        IF bitmap == NULL
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.None, predicate}
        ENDIF
        IF complete
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ExactBitmapPlans)
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.Exact, NULL, bitmap}
        ENDIF
        // Only bound index terms already prove the stability of prepared subqueries.
        IF terms != NULL .AND. predicate?:Kind == SqlExpressionPlanKind.AndOp .AND. ;
           (unboundWhere == NULL .OR. !ContainsPotentiallyVolatileExpression(unboundWhere))
            VAR pos := 0
            VAR residual := RemoveExactTerms(predicate, terms, REF pos)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.PartialBitmapPlans)
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.Partial, residual, bitmap}
        ENDIF
        RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.Candidates, predicate, bitmap}

    PRIVATE STATIC METHOD SelectIndexBitmap(whereClause AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        rdd AS IRdd, records AS LONG, predicate AS SqlExpressionPlan, aggregation AS SqlSelectAggregationContext, ;
        probe AS SqlOrderedProbe, points AS SqlSelectIndexTerm) AS SqlSelectBitmapResult
        LOCAL bitmap := NULL AS RecordBitmap
        LOCAL terms := NULL AS SqlTermCoverage[]
        VAR complete := TRUE
        // Scalar subqueries enter here without the outer SELECT's OR seed check.
        IF predicate:Kind == SqlExpressionPlanKind.OrOp .AND. aggregation != NULL .AND. aggregation:CountOnly
            points ??= QueryOptimizer.SelectPoints(whereClause, predicate, aliases, rdd)
        ENDIF
        VAR bounds := IIF(probe != NULL, probe:Range, ;
            QueryOptimizer.SelectRange(whereClause, predicate, aliases, rdd, NULL, FALSE, OUT VAR _))
        IF probe?:Terms != NULL
            // Every point lookup already exceeded its limit before the ordered trial.
            IF probe:Terms:Count == 1
                bitmap := PointBitmap(rdd, probe:Terms[0], records, FALSE, OUT VAR _, NULL, TRUE)
            ELSE
                bitmap := CompoundBitmap(rdd, records, probe:Terms, probe:RangeCount, OUT complete, OUT terms, FALSE, TRUE)
            ENDIF
        ELSEIF bounds != NULL .AND. !bounds:RangeField:Flags:HasFlag(DBFFieldFlags.Nullable)
            bitmap := RangeBitmap(rdd, bounds, records, aggregation)
        ELSEIF points != NULL .OR. (predicate:Kind == SqlExpressionPlanKind.InOp .AND. ;
               SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_ORDERCOUNT) > 0) .OR. ;
               (predicate:Kind == SqlExpressionPlanKind.Compare .AND. (predicate:Op == XTokenType.EQ .OR. predicate:Op == XTokenType.EEQ))
            VAR negated := predicate:Kind == SqlExpressionPlanKind.InOp .AND. predicate:Negated
            points ??= QueryOptimizer.SelectPoints(whereClause, predicate, aliases, rdd, negated)
            IF points != NULL
                bitmap := PointBitmap(rdd, points, records, TRUE, OUT VAR _, ;
                    IIF(aggregation != NULL .AND. aggregation:CountOnly, aggregation, NULL), TRUE)
                // Only a standalone, NULL-free NOT IN can invert the full set of matches.
                IF negated
                    IF bitmap != NULL
                        bitmap:Not()
                    ELSEIF aggregation != NULL .AND. aggregation:RangeCount >= 0
                        aggregation:RangeCount := records - aggregation:RangeCount
                    ENDIF
                ENDIF
            ENDIF
        ELSEIF predicate:Kind == SqlExpressionPlanKind.OrOp .AND. aggregation != NULL .AND. aggregation:CountOnly
            VAR intervals := QueryOptimizer.SelectIntervals(whereClause, predicate, aliases, rdd, OUT VAR merged)
            IF intervals != NULL .AND. QueryOptimizer.BindSelectRange(intervals[0])
                VAR count := IndexedRangeCount(rdd, intervals, records)
                IF count >= 0
                    aggregation:RangeCount := count
                    aggregation:RangeRecords := records
                    IF merged
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.MergedRangePlans)
                    ENDIF
                ENDIF
            ENDIF
        ELSEIF (predicate:Kind == SqlExpressionPlanKind.AndOp .OR. predicate:Kind == SqlExpressionPlanKind.OrOp) .AND. ;
               SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_ORDERCOUNT) > 0
            VAR probes := QueryOptimizer.SelectTerms(whereClause, predicate, aliases, rdd, OUT VAR rangeCount, NULL, TRUE)
            IF probes != NULL
                bitmap := CompoundBitmap(rdd, records, probes, rangeCount, OUT complete, OUT terms)
            ENDIF
        ENDIF
        IF aggregation != NULL .AND. aggregation:RangeCount >= 0
            // The aggregate owns the count and range. A rejected count still needs the original filter.
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.DirectCount, predicate}
        ENDIF
        RETURN ResolveBitmap(bitmap, predicate, complete, terms)

    PRIVATE STATIC METHOD DetermineAccessFallbackReason(candidateStrategy AS SqlSelectCandidateStrategy, ;
        optimizationsEnabled AS LOGIC, hasWhereClause AS LOGIC, hasDecorrelatedSubquery AS LOGIC, ;
        needsPerRowSubqueryRefresh AS LOGIC, hasOuterJoinRows AS LOGIC, joinPlan AS SqlSelectJoinPlan, ;
        hasVolatilePredicate AS LOGIC) AS SqlSelectAccessFallbackReason
        IF candidateStrategy != SqlSelectCandidateStrategy.Unfiltered
            RETURN SqlSelectAccessFallbackReason.NoFallback
        ENDIF
        IF !optimizationsEnabled
            RETURN SqlSelectAccessFallbackReason.OptimizationsDisabled
        ELSEIF !hasWhereClause
            RETURN SqlSelectAccessFallbackReason.NoPredicate
        ELSEIF hasDecorrelatedSubquery
            RETURN SqlSelectAccessFallbackReason.AlternativePlan
        ELSEIF needsPerRowSubqueryRefresh
            RETURN SqlSelectAccessFallbackReason.CorrelatedPredicate
        ELSEIF hasOuterJoinRows .OR. joinPlan:Cursor != NULL
            RETURN SqlSelectAccessFallbackReason.AlternativePlan
        ELSEIF hasVolatilePredicate
            RETURN SqlSelectAccessFallbackReason.VolatilePredicate
        ENDIF
        RETURN SqlSelectAccessFallbackReason.NoSelectiveCandidates

    PRIVATE STATIC METHOD PrepareSelectSources(tableList AS IList<STRING>) AS SqlSelectSourceSet
        VAR sources := SqlSelectSourceSet{}
        TRY
            FOREACH VAR tableName IN tableList
                sources:OpenSource(tableName)
            NEXT
            RETURN sources
        CATCH failure AS Exception
            sources:CloseNewlyOpenedSources(failure)
            THROW
        END TRY
END CLASS

END NAMESPACE
