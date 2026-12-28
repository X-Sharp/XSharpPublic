//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlAggregatePlanner
    INTERNAL STATIC METHOD PrepareSelectAggregation(selectCtx AS FoxSelectContext, ;
        evaluationContext AS SqlExpressionEvaluationContext, hasStarSelection AS LOGIC) AS SqlAggregateExecution
        VAR aggregates := SqlAggregateAnalysis.CollectSelectAggregates(selectCtx)
        IF aggregates:Count == 0 .AND. selectCtx:GroupByItems:Count == 0
            RETURN NULL
        ENDIF
        IF hasStarSelection
            THROW Error{"SELECT * is not valid with GROUP BY or aggregate functions"}
        ENDIF

        VAR context := SqlAggregateExecution{aggregates}
        context:SourceRdds := SqlWorkarea.ResolveRdds(selectCtx:TableList)
        FOREACH VAR groupItem IN selectCtx:GroupByItems
            VAR resolvedGroupItem := SqlAggregateAnalysis.ResolveGroupItem(groupItem, selectCtx)
            VAR groupAggregates := List<SqlAggregateExpressionContext>{}
            SqlAggregateAnalysis.CollectAggregates(resolvedGroupItem, groupAggregates)
            IF groupAggregates:Count > 0
                VAR code := IIF(resolvedGroupItem == groupItem, SqlErrorCode.InvalidGroupByClause, SqlErrorCode.GroupByAggregate)
                THROW SqlErrors.Create(code, "Aggregate functions are not allowed in GROUP BY")
            ENDIF
            ValidateGroupByFieldType(resolvedGroupItem, evaluationContext:TableAliases)
            context:Grouping:GroupExpressions:Add(resolvedGroupItem)
            context:Grouping:GroupCodeBlocks:Add(SqlExpressionExecutor.CompileValue(resolvedGroupItem, evaluationContext))
        NEXT

        VAR shareInputs := evaluationContext:DirectFieldScope != NULL .AND. aggregates:Count > 1
        IF shareInputs
            FOREACH VAR source IN context:SourceRdds
                shareInputs := shareInputs .AND. source:Exclusive
            NEXT
        ENDIF
        FOR LOCAL i := 0 AS INT TO aggregates:Count - 1
            VAR aggregate := aggregates[i]
            VAR functionType := aggregate:FunctionToken:Type
            IF !SqlAggregateState.IsSupported(functionType)
                THROW Error{"Unsupported aggregate function: " + aggregate:FunctionToken:Text}
            ENDIF
            context:Plan:CurrencyAggregates[i + 1] := SqlFieldInference.IsCurrencyAggregate(functionType, aggregate:Argument, ;
                evaluationContext:TableAliases, selectCtx:DerivedTables, evaluationContext:SubqueryResults)
            IF !aggregate:IsStar .AND. !SqlAggregateAnalysis.IsLiteralCount(aggregate, context:SourceRdds)
                VAR evaluator := SqlExpressionExecutor.CompileValue(aggregate:Argument, evaluationContext)
                context:Plan:SetInput(i + 1, evaluator)
                shareInputs := shareInputs .AND. evaluator:Kind == SqlExpressionPlanKind.FieldRef
            ELSEIF !SqlAggregateState.IsCount(functionType)
                THROW Error{"Only COUNT(*) is supported with '*'"}
            ENDIF
        NEXT
        IF shareInputs
            context:InputValues := context:Plan:ShareFieldInputs()
        ENDIF

        IF context:Grouping:GroupExpressions:Count == 0
            VAR emptyGroup := SqlAggregateGroup{USUAL[]{0}, context:Plan:Aggregates, context:Plan:CurrencyAggregates, 0}
            context:Store:Rows:AddGlobal(emptyGroup)
            SqlDirectAggregatePlanner.PrepareDirectAggregate(selectCtx, context, evaluationContext:TableAliases)
        ELSE
            context:Store:LookupKey := USUAL[]{context:Grouping:GroupExpressions:Count}
            PrepareGroupedCounts(context, IIF(evaluationContext:DirectFieldScope != NULL .AND. ;
                context:SourceRdds:Length == 1 .AND. selectCtx:DerivedTables:Count == 0 .AND. selectCtx:Joins:Count == 0, ;
                context:SourceRdds[1], NULL))
        ENDIF
        RETURN context

    // Check the final slots, including HAVING and ORDER BY. A total can have taken over a count.
    INTERNAL STATIC METHOD PrepareGroupedCounts(context AS SqlAggregateExecution, source AS IRdd) AS VOID
        IF context:Plan:Aggregates:Count == 0 .OR. !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            RETURN
        ENDIF
        FOR VAR slot := 1 TO context:Plan:Aggregates:Count
            IF context:Plan:AggregateInputs[slot] == 0
                LOOP
            ENDIF
            VAR item := context:Plan:Aggregates[slot - 1]
            VAR plan := context:Plan:AggregateEvaluators[slot]
            IF item:IsDistinct .OR. !SqlAggregateState.IsCount(item:FunctionToken:Type) .OR. ;
               plan:Kind != SqlExpressionPlanKind.FieldRef .OR. plan:Column:Source:Nulls != NULL .OR. ;
               !Object.ReferenceEquals(source, plan:Column:Source:Rdd) .OR. !SqlSourceStability.HasStableFields(source) .OR. !source:Exclusive .OR. ;
               DbTransactionManager.CurrentLevel > 0 .OR. !SqlWorkarea.IsWorkareaUnfilteredUnordered(source)
                RETURN
            ENDIF
            VAR field := plan:Column:Field
            IF field == NULL .OR. !SqlDirectAggregatePlanner.CanCountField(field) .OR. !((field:FieldType == DbFieldType.Integer .AND. field:Length == 4) .OR. ;
               (field:FieldType == DbFieldType.Logic .AND. field:Length == 1))
                RETURN
            ENDIF
        NEXT
        context:Grouping:GroupedCountOnly := TRUE
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.GroupedCountPlans)
        RETURN

    PRIVATE STATIC METHOD ValidateGroupByFieldType(resolvedGroupItem AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>) AS VOID
        IF !(SqlExpressionContext.Unwrap(resolvedGroupItem) IS SqlNameExpressionContext VAR groupField) .OR. ;
           groupField:IsMemoryVariable(aliases)
            RETURN
        ENDIF
        VAR sourceRdd := SqlFieldBinding.ResolveFieldSource(groupField, aliases, OUT VAR _)
        IF sourceRdd != NULL
            VAR fieldPosition := sourceRdd:FieldIndex(groupField:Name)
            IF fieldPosition > 0
                VAR fieldInfo := sourceRdd:GetField(fieldPosition)
                IF fieldInfo != NULL .AND. ;
                   (fieldInfo:FieldType == DbFieldType.Memo .OR. ;
                    fieldInfo:FieldType == DbFieldType.General .OR. ;
                    fieldInfo:FieldType == DbFieldType.Blob)
                    THROW Error{"Memo, General, and Blob fields cannot be used as GROUP BY keys"}
                ENDIF
            ENDIF
        ENDIF
        RETURN

    INTERNAL STATIC METHOD PrepareGroupCorrelations(state AS SqlSelectExecutionState) AS VOID
        VAR query := state:SelectContext
        FOREACH VAR expression IN query:SelectList
            RegisterGroupSubqueries(state, expression)
        NEXT
        RegisterGroupSubqueries(state, query:HavingClause)
        FOREACH VAR item IN query:OrderByClause
            RegisterGroupSubqueries(state, item:Expression)
        NEXT
        RETURN

    PRIVATE STATIC METHOD RegisterGroupSubqueries(state AS SqlSelectExecutionState, expression AS SqlExpressionContext, ;
        inputRow := FALSE AS LOGIC) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        VAR rowScope := inputRow .OR. expression IS SqlAggregateExpressionContext
        expression:ForEachChild({ child => RegisterGroupSubqueries(state, child, rowScope) })
        IF expression IS SqlSubqueryExpressionContext VAR node .AND. SqlSubqueryAnalysis.HasExternalSubqueryReference(node:Subquery, state:ChildCorrelationScope)
            IF !rowScope
                // Duplicate and derived sources have distinct work areas only after binding.
                VAR query := state:SelectContext
                IF (query:GroupByItems:Count > 0 .OR. node:IsScalar()) .AND. ;
                   SqlSubqueryAnalysis.HasUngroupedOuterReferenceInQuery(node:Subquery, query, state:ChildCorrelationScope:AliasScope)
                    THROW SqlColumnValidation.UngroupedCorrelationError()
                ENDIF
                state:AggregationContext:Grouping:NeedsSourcePositions := TRUE
            ENDIF
            state:SubqueryResults:GetOrCreate(node):Execution:GroupState := state
        ENDIF
        RETURN
END CLASS

END NAMESPACE
