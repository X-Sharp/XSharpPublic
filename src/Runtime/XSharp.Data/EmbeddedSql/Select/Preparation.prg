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
    INTERNAL NeedsPerRowSubqueryRefresh AS LOGIC
    INTERNAL Qualification AS SqlExpressionPlan
    INTERNAL CandidateClause AS SqlExpressionContext
    INTERNAL ThreeValueWhere AS SqlExpressionPlan
    INTERNAL IndexRange AS SqlRangeBounds
    INTERNAL OrderedProbe AS SqlOrderedProbe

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

        SELF:HasCorrelatedWhere := SqlSubqueryAnalysis.HasCorrelatedInSubquery(selectCtx:WhereClause, childCorrelationScope)
        LOCAL preparationMode := IIF(SELF:HasCorrelatedWhere, ;
            SqlSubqueryPreparationMode.DeferCorrelated, ;
            SqlSubqueryPreparationMode.ExecuteImmediately) AS SqlSubqueryPreparationMode
        SELF:NeedsPerRowSubqueryRefresh := SqlSubqueryPreparation.PrepareExpression(selectCtx:WhereClause, childCorrelationScope, ;
            preparationMode, expressionContext:SubqueryResults)
        IF !childCorrelationScope:HasVolatileExpressions .AND. !SELF:NeedsPerRowSubqueryRefresh .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            SELF:CandidateClause := SqlExpressionSafety.CandidatePredicate(selectCtx:WhereClause, childCorrelationScope:AliasScope, ;
                expressionContext:SubqueryResults, selectCtx:TableList:Count == 1 .AND. !whereFacts:ContainsSubquery)
        ENDIF

        SELF:ThreeValueWhere := SqlExpressionExecutor.CompilePredicate(selectCtx:WhereClause, expressionContext, whereFacts)
        IF SELF:NeedsPerRowSubqueryRefresh
            SELF:Qualification := SqlExpressionSafety.ScalarQualification(selectCtx:WhereClause, REF SELF:ThreeValueWhere, whereFacts, childCorrelationScope)
        ENDIF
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
            SELF:GroupScope := SqlGroupEvaluationScope{selectCtx, SELF:AggregationContext}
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
        VAR joinPlan := IIF(outerJoinState?:OuterJoinRows != NULL, SqlSelectJoinPlan{}, ;
            SqlJoinPlanner.PrepareSelectJoinPlan(selectCtx, tableNames, expressionEvaluationContext, ;
                wherePlan, multiTableWhereCandidates, childCorrelationScope, cursorOutput))
        SELF:WherePlan := wherePlan
        SELF:JoinPlan := joinPlan
        SELF:AggregationContext := SqlAggregatePlanner.PrepareSelectAggregation(selectCtx, expressionEvaluationContext, SELF:HasStarSelection)
        IF SELF:AggregateMode
            SqlAggregatePlanner.PrepareGroupCorrelations(SELF)
        ENDIF
        IF wherePlan:HasWhereClause .AND. wherePlan:Qualification == NULL .AND. !childCorrelationScope:HasVolatileExpressions
            SqlOrderedAccess.PrepareOrderedRange(SELF, aliasScope, SELF:OutputPlan:Projections, SELF:OutputPlan:Writer:OriginalTarget == NULL .AND. cursorOutput)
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
        outputPlan:Writer:FieldList := fieldList
        outputPlan:Projections := projections
        outputPlan:OrderNeedsSubqueryRefresh := orderNeedsRefresh
        SELF:PrepareSelectInput(aliasScope, expressionEvaluationContext, outerScope == NULL, subquery == NULL)
        outputPlan:Prepare(selectCtx, SELF:AggregateMode, expressionEvaluationContext)
        SELF:BindOutputExpressions(expressionEvaluationContext)
        IF subquery != NULL .AND. subquery:Kind != SqlInMemorySubqueryKind.Exists .AND. ;
           !SqlSubqueryEligibility.CanReadJoinedValue(selectCtx, aliasScope, outputPlan)
            subquery := NULL
        ENDIF
        IF subquery == NULL
            outputPlan:Writer:CaptureSubquery(SELF:SubqueryOutput, projections)
        ENDIF
        IF subquery == NULL .AND. !outputPlan:HasDynamicProjections
            outputPlan:Writer:Create()
        ENDIF
        RETURN
END CLASS

END NAMESPACE
