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
    INTERNAL QueryFacts AS SqlQueryFacts
    INTERNAL HasCorrelatedWhere AS LOGIC
    INTERNAL Filter AS SqlBoundWhere
    INTERNAL PROPERTY NeedsPerRowSubqueryRefresh AS LOGIC GET SELF:Filter:NeedsRefresh
    INTERNAL CandidateClause AS SqlExpressionContext
    INTERNAL IndexRange AS SqlRangeBounds
    INTERNAL OrderedProbe AS SqlOrderedProbe

    INTERNAL STATIC METHOD HasVolatileOutput(query AS FoxSelectContext, plan := NULL AS SqlSelectWherePlan) AS LOGIC
        IF plan == NULL
            RETURN SqlQueryFacts.HasVolatileOutput(query)
        ENDIF
        plan:QueryFacts:VolatileOutput ??= SqlQueryFacts.HasVolatileOutput(query)
        RETURN plan:QueryFacts:VolatileOutput:Value

    INTERNAL STATIC METHOD HasVolatileTop(query AS FoxSelectContext, plan AS SqlSelectWherePlan) AS LOGIC
        IF plan == NULL
            RETURN SqlExpressionSafety.ContainsPotentiallyVolatileExpression(query:TopExpression)
        ENDIF
        plan:QueryFacts:VolatileTop ??= SqlExpressionSafety.ContainsPotentiallyVolatileExpression(query:TopExpression)
        RETURN plan:QueryFacts:VolatileTop:Value

    INTERNAL STATIC METHOD HasStableJoinExpressions(selectCtx AS FoxSelectContext, ;
        plan := NULL AS SqlSelectWherePlan) AS LOGIC
        IF plan == NULL
            RETURN SqlQueryFacts.HasStableJoinExpressions(selectCtx)
        ENDIF
        plan:QueryFacts:StableExpressions ??= SqlQueryFacts.HasStableJoinExpressions(selectCtx, plan:Facts, plan:QueryFacts:VolatileOutput)
        RETURN plan:QueryFacts:StableExpressions:Value

    INTERNAL CONSTRUCTOR(predicate AS SqlExpressionContext)
        IF predicate != NULL
            SELF:Facts := SqlExpressionAnalysis.Analyze(predicate)
        ENDIF

    INTERNAL METHOD Bind(selectCtx AS FoxSelectContext, ;
        expressionContext AS SqlExpressionEvaluationContext, ;
        childCorrelationScope AS SqlCorrelationScope) AS VOID
        VAR whereFacts := SELF:Facts
        IF whereFacts == NULL
            RETURN
        ENDIF

        SELF:HasCorrelatedWhere := SELF:Filter:PrepareSubqueries(selectCtx:WhereClause, childCorrelationScope, expressionContext:SubqueryResults)
        IF !childCorrelationScope:HasVolatileExpressions .AND. !SELF:NeedsPerRowSubqueryRefresh .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            SELF:CandidateClause := SqlExpressionSafety.CandidatePredicate(selectCtx:WhereClause, childCorrelationScope:AliasScope, ;
                expressionContext:SubqueryResults, selectCtx:TableList:Count == 1 .AND. !whereFacts:ContainsSubquery)
        ENDIF

        SELF:Filter:Predicate := SqlExpressionExecutor.CompilePredicate(selectCtx:WhereClause, expressionContext, whereFacts)
        SELF:Filter:BindQualification(selectCtx:WhereClause, whereFacts, childCorrelationScope)
        RETURN
END CLASS

INTERNAL SEALED PARTIAL CLASS SqlSelectExecutionState
    PRIVATE STATIC METHOD PrepareProjectionSubqueries(selectCtx AS FoxSelectContext, ;
        childCorrelationScope AS SqlCorrelationScope, subqueryResults AS SqlSubqueryResultStore) AS LOGIC[]
        LOCAL projectionRefresh := NULL AS LOGIC[]
        VAR nextShared := 0
        FOR VAR i := 0 TO selectCtx:SelectList:Count - 1
            IF childCorrelationScope:CanProbeCorrelation .AND. subqueryResults:StableSelect .AND. ;
               i >= nextShared .AND. i + 1 < selectCtx:SelectList:Count .AND. ;
               SqlExpressionContext.Unwrap(selectCtx:SelectList[i]) IS SqlSubqueryExpressionContext .AND. ;
               SqlExpressionContext.Unwrap(selectCtx:SelectList[i + 1]) IS SqlSubqueryExpressionContext .AND. ;
               SqlSharedCorrelationAggregates.TryPrepareSharedAggregates(selectCtx, i, childCorrelationScope, subqueryResults, OUT nextShared)
                i := nextShared - 1
                LOOP
            ENDIF
            IF SqlSubqueryPreparation.PrepareExpression(selectCtx:SelectList[i], childCorrelationScope, ;
                SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
                projectionRefresh ??= LOGIC[]{selectCtx:SelectList:Count}
                projectionRefresh[i + 1] := TRUE
            ENDIF
        NEXT
        RETURN projectionRefresh

    PRIVATE METHOD BindOutputExpressions(expressionContext AS SqlExpressionEvaluationContext) AS VOID
        VAR selectCtx := SELF:SelectContext
        // Compile grouped expressions after aggregate input sharing has finalized the slots.
        // TOP belongs to the source scope and must be checked before ORDER BY.
        IF SELF:AggregateMode
            expressionContext := SqlExpressionEvaluationContext{SELF:ChildCorrelationScope:AliasScope, ;
                SELF:SubqueryResults, SELF:GroupScope, expressionContext:NullExtendedTables, TRUE}
        ENDIF
        IF selectCtx:HavingClause != NULL
            expressionContext:GroupColumnError := SqlErrorCode.InvalidHavingClause
            SELF:HavingCodeBlock := SqlExpressionExecutor.CompilePredicate(selectCtx:HavingClause, expressionContext)
            expressionContext:GroupColumnError := SqlErrorCode.InvalidGroupByClause
        ENDIF
        IF SELF:AggregateMode
            SELF:OutputPlan:CompileProjectionEvaluators(expressionContext)
        ENDIF
        SELF:OutputPlan:BindOrder(selectCtx, SELF:ChildCorrelationScope:AliasScope, expressionContext)
        RETURN

    PRIVATE METHOD PrepareSelectInput(aliasScope AS SqlAliasScope, ;
        expressionEvaluationContext AS SqlExpressionEvaluationContext, ;
        topLevel AS LOGIC, cursorOutput AS LOGIC) AS VOID
        VAR selectCtx := SELF:SelectContext
        VAR tableNames := SELF:TableNames
        VAR outerJoinState := SELF:OuterJoinState
        VAR childCorrelationScope := SELF:ChildCorrelationScope
        VAR wherePlan := SqlSelectWherePlan{selectCtx:WhereClause}
        IF outerJoinState != NULL
            expressionEvaluationContext:DirectFieldScope := outerJoinState:DirectFieldScope
        ELSEIF topLevel .AND. cursorOutput .AND. SqlOptimizationEligibility.CanBindSelectFields(selectCtx, tableNames, aliasScope, wherePlan)
            expressionEvaluationContext:DirectFieldScope := aliasScope
        ENDIF
        childCorrelationScope:OutputQuery := NULL
        wherePlan:Bind(selectCtx, expressionEvaluationContext, childCorrelationScope)
        VAR multiTableWhereCandidates := SqlSelectAccessPlanner.PrepareMultiTableWhereCandidates(selectCtx, tableNames, wherePlan, ;
            SELF:HasOuterJoin, outerJoinState, aliasScope)
        // The prepared join source already owns and evaluates its ON predicates.
        VAR joinPlan := IIF(outerJoinState != NULL, SqlSelectJoinPlan{}, ;
            SqlJoinPlanner.PrepareSelectJoinPlan(selectCtx, tableNames, expressionEvaluationContext, ;
                wherePlan, multiTableWhereCandidates, childCorrelationScope, cursorOutput))
        SELF:WherePlan := wherePlan
        SELF:JoinPlan := joinPlan
        SELF:AggregationContext := SqlAggregatePlanner.PrepareSelectAggregation(selectCtx, expressionEvaluationContext, SELF:HasStarSelection)
        IF SELF:AggregateMode
            SELF:GroupScope := SqlGroupEvaluationScope{selectCtx, SELF:AggregationContext}
            SELF:GroupScope:BindCorrelations(childCorrelationScope, SELF:SubqueryResults, tableNames, outerJoinState)
        ENDIF
        IF wherePlan:HasWhereClause .AND. wherePlan:Filter:Qualification == NULL .AND. !childCorrelationScope:HasVolatileExpressions
            SqlOrderedAccess.PrepareOrderedRange(SELF, aliasScope, SELF:OutputPlan:Projections, SELF:OutputPlan:Writer:Destination:OriginalTarget == NULL .AND. cursorOutput)
        ENDIF
        SELF:AccessPlan := SqlSelectAccessPlanner.Prepare(SELF, aliasScope, multiTableWhereCandidates)
        RETURN

    PRIVATE METHOD Prepare(aliasScope AS SqlAliasScope, subquery REF SqlSubqueryCursorExecution, rootSelect AS LOGIC) AS VOID
        VAR outerScope := SELF:_outerScope
        VAR selectCtx := SELF:SelectContext
        VAR tableNames := SELF:TableNames
        VAR outerJoinState := SELF:OuterJoinState
        // Prepare uncorrelated projection subqueries once. Correlated values are
        // deferred until their current outer row or group is positioned.
        LOCAL nullExtendedTables := IIF(outerJoinState != NULL .AND. outerJoinState:NullExtendedTables != NULL, ;
            outerJoinState:NullExtendedTables, outerScope?:BuildInheritedNullExtendedTables(selectCtx:TableList)) AS Dictionary<STRING,LOGIC>
        VAR childCorrelationScope := SqlCorrelationScope.Create(selectCtx:TableAliases, nullExtendedTables, outerScope)
        childCorrelationScope:HasVolatileExpressions := SELF:_volatile
        childCorrelationScope:OutputQuery := selectCtx
        childCorrelationScope:OuterPredicate := selectCtx:WhereClause
        childCorrelationScope:CanProbeCorrelation := rootSelect .AND. outerScope == NULL .AND. subquery == NULL .AND. ;
            tableNames:Count == 1 .AND. selectCtx:DerivedTables:Count == 0 .AND. selectCtx:GroupByItems:Count == 0 .AND. ;
            selectCtx:TopExpression == NULL .AND. String.IsNullOrEmpty(selectCtx:TopCount)
        VAR subqueryResults := SqlSubqueryResultStore{}{StableSelect := SqlOptimizationEligibility.CanOptimize(childCorrelationScope)}

        VAR projectionRefresh := PrepareProjectionSubqueries(selectCtx, childCorrelationScope, subqueryResults)
        LOCAL projections := SqlProjectionBinder.PrepareSelectProjections(selectCtx, tableNames, OUT VAR fieldList, ;
            subqueryResults, aliasScope, projectionRefresh, nullExtendedTables, SELF:SubqueryOutput, outerScope) AS List<SqlSelectProjection>
        IF SELF:_longNames != NULL
            SELF:_longNames:Clear()
            FOREACH VAR projection IN projections
                SELF:_longNames:Add(IIF(!String.IsNullOrEmpty(projection:LongOutputName), ;
                    projection:LongOutputName, projection:OutputName))
            NEXT
        ENDIF

        LOCAL havingNeedsRefresh := FALSE AS LOGIC
        IF selectCtx:HavingClause != NULL
            havingNeedsRefresh := SqlSubqueryPreparation.PrepareExpression(selectCtx:HavingClause, childCorrelationScope, ;
                SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
        ENDIF
        LOCAL orderNeedsRefresh := LOGIC[]{selectCtx:OrderByClause:Count} AS LOGIC[]
        FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
            orderNeedsRefresh[orderIndex + 1] := SqlSubqueryPreparation.PrepareExpression(selectCtx:OrderByClause[orderIndex]:Expression, ;
                childCorrelationScope, SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
        NEXT

        VAR expressionEvaluationContext := SqlExpressionEvaluationContext{aliasScope, subqueryResults, NULL, nullExtendedTables, TRUE}

        SELF:ChildCorrelationScope := childCorrelationScope
        SELF:SubqueryResults := subqueryResults
        SELF:HavingNeedsSubqueryRefresh := havingNeedsRefresh
        VAR outputPlan := SELF:OutputPlan
        outputPlan:Writer:Schema := SqlResultSchema{fieldList}
        outputPlan:Projections := projections
        outputPlan:OrderNeedsSubqueryRefresh := orderNeedsRefresh
        SELF:PrepareSelectInput(aliasScope, expressionEvaluationContext, outerScope == NULL, subquery == NULL)
        outputPlan:Prepare(selectCtx, SELF:AggregateMode, childCorrelationScope, expressionEvaluationContext)
        SELF:BindOutputExpressions(expressionEvaluationContext)
        IF subquery != NULL .AND. subquery:Kind != SqlInMemorySubqueryKind.Exists .AND. ;
           !SqlSubqueryEligibility.CanReadJoinedValue(selectCtx, aliasScope, outputPlan)
            subquery := NULL
        ENDIF
        IF subquery == NULL
            outputPlan:Writer:Capture:Bind(fieldList, SELF:SubqueryOutput, projections)
        ENDIF
        IF subquery == NULL .AND. !outputPlan:HasDynamicProjections
            outputPlan:Writer:Create()
        ENDIF
        RETURN
END CLASS

END NAMESPACE
