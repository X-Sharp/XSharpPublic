//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

/// Prepared WHERE execution state for a single SELECT.
INTERNAL CLASS SqlSelectWherePlan
    INTERNAL PROPERTY HasWhereClause AS LOGIC GET SELF:Facts != NULL
    // Structural facts belong to this SELECT branch and are discarded with its execution plan.
    INTERNAL Facts AS SqlExpressionFacts
    INTERNAL StableExpressions AS Nullable<LOGIC>
    INTERNAL VolatileOutput AS Nullable<LOGIC>
    INTERNAL VolatileTop AS Nullable<LOGIC>
    INTERNAL HasCorrelatedWhere AS LOGIC
    INTERNAL NeedsPerRowSubqueryRefresh AS LOGIC
    INTERNAL CandidateClause AS SqlExpressionContext
    INTERNAL WhereCodeBlock AS CODEBLOCK
    INTERNAL ThreeValueWhere AS SqlExpressionPlan
    INTERNAL IndexRange AS SqlRangeBounds
    INTERNAL OrderedProbe AS SqlOrderedProbe
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD PrepareProjectionSubqueries(selectCtx AS FoxSelectContext, ;
        childCorrelationScope AS SqlCorrelationScope, subqueryResults AS SqlSubqueryResultStore) AS LOGIC[]
        LOCAL projectionRefresh := NULL AS LOGIC[]
        VAR nextShared := 0
        FOR VAR i := 0 TO selectCtx:SelectList:Count - 1
            IF childCorrelationScope:CanProbeCorrelation .AND. subqueryResults:StableSelect .AND. ;
               i >= nextShared .AND. i + 1 < selectCtx:SelectList:Count .AND. ;
               SqlExpressionContext.Unwrap(selectCtx:SelectList[i]) IS SqlSubqueryExpressionContext .AND. ;
               SqlExpressionContext.Unwrap(selectCtx:SelectList[i + 1]) IS SqlSubqueryExpressionContext .AND. ;
               TryPrepareSharedAggregates(selectCtx, i, childCorrelationScope, subqueryResults, OUT nextShared)
                i := nextShared - 1
                LOOP
            ENDIF
            IF PrepareSubqueryExpression(selectCtx:SelectList[i], childCorrelationScope, ;
                SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
                projectionRefresh ??= LOGIC[]{selectCtx:SelectList:Count}
                projectionRefresh[i + 1] := TRUE
            ENDIF
        NEXT
        RETURN projectionRefresh

    PRIVATE STATIC METHOD PrepareSelectInput(state AS SqlSelectExecutionState, aliasScope AS SqlAliasScope, ;
        expressionEvaluationContext AS SqlExpressionEvaluationContext, projections AS List<SqlSelectProjection>, ;
        topLevel AS LOGIC, cursorOutput AS LOGIC) AS VOID
        VAR selectCtx := state:SelectContext
        VAR tableNames := state:TableNames
        VAR outerJoinState := state:OuterJoinState
        VAR childCorrelationScope := state:ChildCorrelationScope
        VAR wherePlan := SqlSelectWherePlan{}
        IF selectCtx:WhereClause != NULL
            wherePlan:Facts := SqlExpressionAnalysis.Analyze(selectCtx:WhereClause)
        ENDIF
        IF outerJoinState != NULL
            expressionEvaluationContext:DirectFieldScope := outerJoinState:DirectFieldScope
        ELSEIF topLevel .AND. cursorOutput .AND. CanBindSelectFields(selectCtx, tableNames, aliasScope, wherePlan)
            expressionEvaluationContext:DirectFieldScope := aliasScope
        ENDIF
        childCorrelationScope:OutputQuery := NULL
        PrepareSelectWherePlan(selectCtx, expressionEvaluationContext, childCorrelationScope, wherePlan)
        VAR multiTableWhereCandidates := PrepareMultiTableWhereCandidates(selectCtx, tableNames, wherePlan, ;
            state:HasOuterJoin, outerJoinState, aliasScope)
        // The prepared join source already owns and evaluates its ON predicates.
        VAR joinPlan := IIF(outerJoinState?:OuterJoinRows != NULL, SqlSelectJoinPlan{}, ;
            PrepareSelectJoinPlan(selectCtx, tableNames, expressionEvaluationContext, ;
                wherePlan, multiTableWhereCandidates, childCorrelationScope, cursorOutput))
        VAR aggregationContext := PrepareSelectAggregation(selectCtx, expressionEvaluationContext, state:HasStarSelection)
        LOCAL aggregateMode := aggregationContext != NULL AS LOGIC
        IF aggregateMode
            PrepareGroupCorrelations(aggregationContext, selectCtx, childCorrelationScope)
        ENDIF
        state:WherePlan := wherePlan
        state:JoinPlan := joinPlan
        state:AggregationContext := aggregationContext
        IF wherePlan:HasWhereClause .AND. !childCorrelationScope:HasVolatileExpressions
            PrepareOrderedRange(state, aliasScope, projections, state:OutputPlan:OriginalTarget == NULL .AND. cursorOutput)
        ENDIF
        state:AccessPlan := PrepareSelectAccessPlan(state, aliasScope, multiTableWhereCandidates)
        RETURN

    PRIVATE STATIC METHOD PrepareSelectExecution(state AS SqlSelectExecutionState, aliasScope AS SqlAliasScope, ;
        subquery REF SqlSubqueryCursorExecution, outerScope AS SqlCorrelationScope, ;
        resolvedLongFieldNames AS List<STRING>, hasVolatileExpressions AS LOGIC, rootSelect AS LOGIC) AS VOID
        VAR selectCtx := state:SelectContext
        VAR tableNames := state:TableNames
        VAR outerJoinState := state:OuterJoinState
        // Prepare uncorrelated projection subqueries once. Correlated values are
        // deferred until their current outer row or group is positioned.
        LOCAL nullExtendedTables := IIF(outerJoinState != NULL .AND. outerJoinState:NullExtendedTables != NULL, ;
            outerJoinState:NullExtendedTables, outerScope?:BuildInheritedNullExtendedTables(selectCtx:TableList)) AS Dictionary<STRING,LOGIC>
        VAR childCorrelationScope := SqlCorrelationScope.Create(selectCtx:TableAliases, nullExtendedTables, outerScope)
        childCorrelationScope:HasVolatileExpressions := hasVolatileExpressions
        childCorrelationScope:OutputQuery := selectCtx
        childCorrelationScope:OuterPredicate := selectCtx:WhereClause
        childCorrelationScope:CanProbeCorrelation := rootSelect .AND. outerScope == NULL .AND. subquery == NULL .AND. ;
            tableNames:Count == 1 .AND. selectCtx:DerivedTables:Count == 0 .AND. selectCtx:GroupByItems:Count == 0 .AND. ;
            selectCtx:TopExpression == NULL .AND. String.IsNullOrEmpty(selectCtx:TopCount)
        VAR subqueryResults := SqlSubqueryResultStore{}{StableSelect := CanOptimizeSubqueries(childCorrelationScope)}

        VAR projectionRefresh := PrepareProjectionSubqueries(selectCtx, childCorrelationScope, subqueryResults)
        LOCAL projections := PrepareSelectProjections(selectCtx, tableNames, OUT VAR fieldList, ;
            subqueryResults, aliasScope, projectionRefresh, nullExtendedTables) AS List<SqlSelectProjection>
        IF resolvedLongFieldNames != NULL
            resolvedLongFieldNames:Clear()
            FOREACH VAR projection IN projections
                resolvedLongFieldNames:Add(IIF(!String.IsNullOrEmpty(projection:LongOutputName), ;
                    projection:LongOutputName, projection:OutputName))
            NEXT
        ENDIF

        LOCAL havingNeedsRefresh := FALSE AS LOGIC
        IF selectCtx:HavingClause != NULL
            havingNeedsRefresh := PrepareSubqueryExpression(selectCtx:HavingClause, childCorrelationScope, ;
                SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
        ENDIF
        LOCAL orderNeedsRefresh := LOGIC[]{selectCtx:OrderByClause:Count} AS LOGIC[]
        FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
            orderNeedsRefresh[orderIndex + 1] := PrepareSubqueryExpression(selectCtx:OrderByClause[orderIndex]:Expression, ;
                childCorrelationScope, SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
        NEXT

        VAR expressionEvaluationContext := SqlExpressionEvaluationContext{aliasScope, NULL, subqueryResults, NULL, nullExtendedTables, TRUE}

        state:ChildCorrelationScope := childCorrelationScope
        state:SubqueryResults := subqueryResults
        state:HavingNeedsSubqueryRefresh := havingNeedsRefresh
        PrepareSelectInput(state, aliasScope, expressionEvaluationContext, projections, outerScope == NULL, subquery == NULL)
        VAR aggregateMode := state:AggregateMode
        CompileProjectionEvaluators(projections, aggregateMode, expressionEvaluationContext)

        VAR outputPlan := state:OutputPlan
        PrepareSelectOutputPlan(selectCtx, outputPlan, fieldList, projections, ;
            aggregateMode, expressionEvaluationContext, orderNeedsRefresh)
        IF subquery != NULL .AND. subquery:Kind != SqlInMemorySubqueryKind.Exists .AND. ;
           !CanReadJoinedValue(selectCtx, aliasScope, outputPlan)
            subquery := NULL
        ENDIF
        IF subquery == NULL .AND. !outputPlan:HasDynamicProjections
            CreateSelectOutputCursor(outputPlan)
        ENDIF

        state:HasRowHaving := selectCtx:HavingClause != NULL .AND. !aggregateMode
        IF state:HasRowHaving
            state:HavingCodeBlock := SqlExpressionExecutor.CompilePredicate( ;
                selectCtx:HavingClause, expressionEvaluationContext)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD PrepareSelectWherePlan(selectCtx AS FoxSelectContext, ;
        expressionContext AS SqlExpressionEvaluationContext, ;
        childCorrelationScope AS SqlCorrelationScope, plan AS SqlSelectWherePlan) AS VOID
        VAR whereFacts := plan:Facts
        IF whereFacts == NULL
            RETURN
        ENDIF

        plan:HasCorrelatedWhere := HasCorrelatedInSubquery(selectCtx:WhereClause, childCorrelationScope)
        LOCAL preparationMode := IIF(plan:HasCorrelatedWhere, ;
            SqlSubqueryPreparationMode.DeferCorrelated, ;
            SqlSubqueryPreparationMode.ExecuteImmediately) AS SqlSubqueryPreparationMode
        plan:NeedsPerRowSubqueryRefresh := PrepareSubqueryExpression(selectCtx:WhereClause, childCorrelationScope, ;
            preparationMode, expressionContext:SubqueryResults)
        IF !childCorrelationScope:HasVolatileExpressions .AND. !plan:NeedsPerRowSubqueryRefresh .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            plan:CandidateClause := CandidatePredicate(selectCtx:WhereClause, childCorrelationScope:AliasScope, ;
                expressionContext:SubqueryResults, selectCtx:TableList:Count == 1 .AND. !whereFacts:ContainsSubquery)
        ENDIF

        IF whereFacts:ContainsNullSensitiveOperation .OR. ;
           whereFacts:ContainsSubquery .OR. ;
           whereFacts:ContainsNegatedMembership .OR. ;
           expressionContext:NullExtendedTables != NULL
            plan:ThreeValueWhere := SqlExpressionExecutor.CompilePredicate( ;
                selectCtx:WhereClause, expressionContext)
        ELSEIF expressionContext:DirectFieldScope != NULL
            plan:ThreeValueWhere := SqlFieldBinding.BindSelectField(selectCtx:WhereClause, expressionContext:DirectFieldScope, TRUE)
        ENDIF
        IF plan:ThreeValueWhere == NULL
            plan:WhereCodeBlock := MCompile(selectCtx:WhereClause:ToResolvedString(expressionContext:TableAliases))
        ENDIF
        RETURN
END CLASS

END NAMESPACE
