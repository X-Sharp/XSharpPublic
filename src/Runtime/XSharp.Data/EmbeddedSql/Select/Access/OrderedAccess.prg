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

INTERNAL ENUM SqlOrderedOutcome
    MEMBER Scan
    MEMBER TopBuffered
    MEMBER AggregateReady
END ENUM

// A short point seek can finish the filter before an ordered probe is needed.
INTERNAL SEALED CLASS SqlOrderedProbe
    INTERNAL Range AS SqlRangeBounds
    INTERNAL Terms AS List<SqlSelectIndexSlot>
    INTERNAL RangeCount AS INT
    INTERNAL Candidates AS RecordBitmap
    INTERNAL PROPERTY IsTrial AS LOGIC GET SELF:Candidates == NULL

    INTERNAL METHOD Matches(rdd AS IRdd) AS LOGIC
        IF SELF:Range != NULL
            VAR value := SqlValue.FromField(rdd:GetValue(SELF:Range:RangeField:Ordinal))
            RETURN !value:IsNull .AND. SELF:Range:ContainsKey(value)
        ENDIF
        FOREACH VAR slot IN SELF:Terms
            VAR term := slot:Probe
            IF !QueryOptimizer.MatchesSelectTerm(term, rdd:GetValue(term:Bounds:RangeField:Ordinal))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE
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

    PRIVATE STATIC METHOD TrySelectRange(query AS FoxSelectContext, aliases AS SqlAliasScope, predicate AS SqlExpressionPlan, ;
        rdd AS IRdd, field AS RddFieldInfo, allowProbe AS LOGIC, probe OUT SqlOrderedProbe, topLimit := 0 AS INT) AS SqlRangeBounds
        probe := NULL
        IF predicate == NULL .OR. !SqlKeySemantics.SupportsOrderedKey(field) .OR. !SqlSourceStability.IsStableFieldSource(rdd) .OR. ;
           SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_NUMBER) != 0
            RETURN NULL
        ENDIF
        allowProbe := allowProbe .AND. rdd:RecCount >= Math.Max(1024, topLimit * 8)
        VAR direct := QueryOptimizer.SelectRange(query:WhereClause, predicate, aliases, rdd, field, allowProbe, OUT VAR bounds)
        IF bounds != NULL
            probe := SqlOrderedProbe{}{Range := bounds}
        ELSEIF direct == NULL .AND. allowProbe .AND. !SetDeleted() .AND. SqlBitmapAccess.SupportsCdxProbes(rdd, (LONG)rdd:RecCount) .AND. ;
               CanUseExactBitmap(query, aliases, rdd)
            probe := OrderedPointProbe(query, aliases, predicate, rdd)
        ENDIF
        RETURN direct

    PRIVATE STATIC METHOD OrderedPointProbe(query AS FoxSelectContext, aliases AS SqlAliasScope, ;
        predicate AS SqlExpressionPlan, rdd AS IRdd) AS SqlOrderedProbe
        VAR terms := QueryOptimizer.SelectTerms(query:WhereClause, predicate, aliases, rdd, OUT VAR ranges)
        IF terms == NULL .OR. !terms:Exists({ slot => slot:Probe:IsPoint }) .OR. !SqlBitmapAccess.BindCandidateTerms(terms)
            RETURN NULL
        ENDIF
        // Prefer a complete small candidate set to trial walks on a different tag.
        FOREACH VAR slot IN terms
            VAR term := slot:Probe
            IF term:IsPoint
                // Several short runs can finish together. Stop only on an expensive duplicate run.
                LOCAL capped AS LOGIC
                VAR bitmap := IIF(terms:Count == 1 .AND. term:Keys != NULL .AND. term:Keys:Count <= SqlCdxProbe.SmallCandidateLimit, ;
                    SqlBitmapAccess.PointSetBitmap(rdd, term, (LONG)rdd:RecCount, FALSE, OUT VAR _, NULL, OUT capped, TRUE), ;
                    SqlBitmapAccess.PointBitmap(rdd, term, (LONG)rdd:RecCount, TRUE, OUT capped, FALSE, OUT VAR _))
                IF !capped
                    IF bitmap != NULL .AND. terms:Count > 1
                        term:Covered := TRUE
                        bitmap := SqlBitmapAccess.FilterRemainingTerms(rdd, terms, bitmap)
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
           !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. ContainsPotentiallyVolatileExpression(query:TopExpression)
            RETURN NULL
        ENDIF
        VAR expression := query:OrderByClause[0]:Expression
        VAR ordinal := ResolveOrderByProjectionIndex(expression, projections, query:TableAliases, FALSE)
        VAR field := SqlFieldBinding.EarlyExitField(IIF(ordinal > 0, projections[ordinal - 1]:Expression, expression), aliases)
        IF field == NULL .OR. !ResolveOrderedProjections(projections, aliases)
            RETURN NULL
        ENDIF
        VAR topLimit := IIF(allowProbe .AND. query:DerivedTables:Count == 0 .AND. ;
            SqlExpressionContext.Unwrap(query:TopExpression) IS SqlLiteralExpressionContext VAR literal .AND. ;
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
        IF !SqlBitmapAccess.SupportsCdxProbes(rdd, records) .OR. matches <= SqlCdxProbe.SmallCandidateLimit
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
            FOREACH VAR field IN output:Writer:FieldList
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
            VAR projected := SqlFieldBinding.EarlyExitField(projections[i - 1]:Expression, aliases)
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
        RETURN SqlFieldBinding.EarlyExitField(IIF(ordinal > 0, output:Projections[ordinal - 1]:Expression, ;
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
           (query:WhereClause != NULL .AND. bitmap == NULL) .OR. ;
           !CanUseExactBitmap(query, aliases, rdd, state:WherePlan)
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

    // A temporary TOP prefix restricts the scan. Only an ordered row source
    // can supply projection values and stream the final order directly.
    PRIVATE STATIC METHOD PrepareSelectOrder(state AS SqlSelectExecutionState, aliasScope AS SqlAliasScope, ;
        subquery AS SqlSubqueryCursorExecution) AS SqlOrderedOutcome
        VAR outcome := RunOrderedTrial(state, aliasScope)
        IF outcome == SqlOrderedOutcome.TopBuffered
            RETURN SqlOrderedOutcome.TopBuffered
        ENDIF
        VAR outputPlan := state:OutputPlan
        VAR accessPlan := state:AccessPlan
        LOCAL indexedOrder := NULL AS SqlSelectIndexRows
        IF outputPlan:HasOrderBy .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. ;
           !outputPlan:HasDynamicProjections .AND. !(state:AggregateMode .AND. outputPlan:IsDistinct)
            indexedOrder := PrepareOrderedAccess(state, aliasScope)
            IF indexedOrder != NULL .AND. indexedOrder:VisitLimit > 0
                IF subquery == NULL .AND. outputPlan:Writer:OriginalTarget == NULL .AND. TryAdaptiveTop(state, indexedOrder)
                    RETURN SqlOrderedOutcome.TopBuffered
                ENDIF
                indexedOrder := NULL
            ENDIF
            IF indexedOrder == NULL .AND. SqlTemporaryIndexStore.Enabled .AND. subquery == NULL
                accessPlan:RowSource := TemporaryOrder(state, aliasScope) ?? accessPlan:RowSource
            ENDIF
            IF indexedOrder == NULL .AND. outputPlan:MaxRecords > 0
                outputPlan:Collector:TopRows := SqlTopRows{outputPlan, state:SelectContext:OrderByClause}
            ENDIF
        ENDIF
        outputPlan:Collector:BufferRows := outputPlan:TopPercent .OR. ;
            (outputPlan:HasOrderBy .AND. (indexedOrder == NULL .OR. outputPlan:MaxRecords > 0))
        IF indexedOrder != NULL
            accessPlan:RowSource := indexedOrder
            IF indexedOrder:Bounds != NULL
                accessPlan:RequiresWhereEvaluation := FALSE
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexRangeOrderPlans)
            ELSEIF indexedOrder:Bitmap != NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.BitmapIndexOrderPlans)
            ENDIF
            IF outputPlan:Collector:BufferRows
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexOrderedTopPlans)
            ELSE
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexOrderedPlans)
            ENDIF
        ENDIF
        RETURN outcome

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
                    output:Collector:OrderedRows:Capacity := matches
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

    PRIVATE STATIC METHOD TryFindFieldOrder(rdd AS IRdd, field AS RddFieldInfo, bounds AS SqlRangeBounds, ;
        temporaryOrder OUT LONG, descending OUT LOGIC) AS LOGIC
        temporaryOrder := 0
        descending := FALSE
        IF !SqlKeySemantics.SupportsOrderedKey(field)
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
        descending := SqlCdxProbe.IsDescendingOrder(rdd, order)
        RETURN TRUE

    // Fixed TOP buffers rows until finalization. A failed trial can therefore discard them safely.
    PRIVATE STATIC METHOD TryAdaptiveTop(state AS SqlSelectExecutionState, rows AS SqlSelectIndexRows) AS LOGIC
        IF rows == NULL .OR. state:OutputPlan:HasDynamicProjections
            RETURN FALSE
        ENDIF
        VAR scan := state:AccessPlan:RowSource
        state:AccessPlan:RowSource := rows
        state:OutputPlan:Collector:BufferRows := TRUE
        VAR rdd := SqlWorkarea.TryGetRdd(state:TableNames[0])
        VAR success := SqlWorkarea.RunIndexProbe(rdd, { =>
            MaterializeWithOrder(state, NULL, rows, FALSE)
            RETURN !rows:Abandoned
        })
        IF !success
            state:AccessPlan:RowSource := scan
            state:OutputPlan:Collector:OrderedRows:Clear()
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveTopFallbacks)
            RETURN FALSE
        ENDIF
        IF rows:Bitmap != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.BitmapIndexOrderPlans)
        ELSE
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveTopPlans)
        ENDIF
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexOrderedTopPlans)
        RETURN TRUE

    PRIVATE STATIC METHOD RunOrderedTrial(state AS SqlSelectExecutionState, aliases AS SqlAliasScope) AS SqlOrderedOutcome
        VAR probe := state:WherePlan:OrderedProbe
        IF probe == NULL .OR. !probe:IsTrial
            RETURN SqlOrderedOutcome.Scan
        ENDIF
        VAR aggregation := state:AggregationContext
        IF aggregation != NULL
            IF TryReadIndexMinMax(aggregation, aggregation:Groups[0], probe)
                RETURN SqlOrderedOutcome.AggregateReady
            ENDIF
        ELSEIF TryAdaptiveTop(state, PrepareOrderedAccess(state, aliases, probe))
            RETURN SqlOrderedOutcome.TopBuffered
        ENDIF

        // Ordered trials have one source. Reuse its bounds without repeating the trial.
        state:AccessPlan := PrepareSelectAccessPlan(state, aliases, NULL, TRUE)
        RETURN SqlOrderedOutcome.Scan
END CLASS

END NAMESPACE
