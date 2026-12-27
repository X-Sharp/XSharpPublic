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

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD CollectAggregates(expression AS SqlExpressionContext, ;
        aggregates AS List<SqlAggregateExpressionContext>, insideAggregate := FALSE AS LOGIC) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        LOCAL childInsideAggregate := insideAggregate AS LOGIC
        IF expression IS SqlAggregateExpressionContext VAR aggregate
            IF insideAggregate
                THROW Error{"Nested aggregate functions are not supported"}
            ENDIF
            IF !aggregates:Contains(aggregate)
                aggregates:Add(aggregate)
            ENDIF
            childInsideAggregate := TRUE
        ENDIF
        expression:ForEachChild({ child => CollectAggregates(child, aggregates, childInsideAggregate) })
        RETURN

    PRIVATE STATIC METHOD ResolveGroupItem(groupItem AS SqlExpressionContext, selectCtx AS FoxSelectContext) AS SqlExpressionContext
        IF SqlExpressionAnalysis.TryOrdinal(groupItem, OUT VAR ordinal)
            IF ordinal < 1 .OR. ordinal > selectCtx:SelectList:Count
                THROW SqlErrors.Create(SqlErrorCode.InvalidGroupByClause, "GROUP BY ordinal is outside the SELECT list")
            ENDIF
            RETURN selectCtx:SelectList[ordinal - 1]
        ENDIF
        IF SqlExpressionContext.Unwrap(groupItem) IS SqlNameExpressionContext VAR nameExpr .AND. ;
           SqlExpressionAnalysis.TrySelectAlias(nameExpr, selectCtx, OUT VAR aliasedExpr)
            RETURN aliasedExpr
        ENDIF
        RETURN groupItem

    // Aliases compile to their original expression. Refresh that node on its first
    // read in a group, or on every input row when evaluating an aggregate argument.
    INTERNAL STATIC METHOD RefreshGroupSubquery(expression AS SqlSubqueryExpressionContext, result AS SqlSubqueryResult) AS VOID
        VAR state := result:GroupState
        VAR group := state:GroupScope:CurrentGroup
        IF group != NULL
            IF group == result:LastGroup
                RETURN
            ENDIF
            IF group:SourceRecordNumbers != NULL
                PositionJoinSources(state:TableNames, state:AggregationContext:SourceRdds, group:SourceRecordNumbers, state:OuterJoinState)
            ENDIF
        ENDIF
        PrepareSubquery(expression, state:ChildCorrelationScope, SqlSubqueryPreparationMode.RefreshCorrelated, state:SubqueryResults)
        result:LastGroup := group
        RETURN

    // Keep the original argument for result names and metadata.
    PRIVATE STATIC METHOD IsLiteralCount(item AS SqlAggregateExpressionContext, sources := NULL AS IRdd[]) AS LOGIC
        IF item:IsDistinct .OR. !SqlAggregateState.IsCount(item:FunctionToken:Type) .OR. ;
           !SqlExpressionAnalysis.TryExtractIntLiteral(item:Argument, OUT VAR _) .OR. !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            RETURN FALSE
        ENDIF
        // Folding a literal can enable shared field reads or skip an entire scan.
        IF sources != NULL
            FOREACH VAR source IN sources
                IF !SqlSourceStability.HasStableFields(source)
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD CollectSelectAggregates(selectCtx AS FoxSelectContext) AS List<SqlAggregateExpressionContext>
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        FOREACH VAR expression IN selectCtx:SelectList
            CollectAggregates(expression, aggregates)
        NEXT
        CollectAggregates(selectCtx:HavingClause, aggregates)
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            CollectAggregates(orderItem:Expression, aggregates)
        NEXT
        RETURN aggregates

    PRIVATE STATIC METHOD PrepareSelectAggregation(selectCtx AS FoxSelectContext, ;
        evaluationContext AS SqlExpressionEvaluationContext, hasStarSelection AS LOGIC) AS SqlSelectAggregationContext
        VAR aggregates := CollectSelectAggregates(selectCtx)
        IF aggregates:Count == 0 .AND. selectCtx:GroupByItems:Count == 0
            RETURN NULL
        ENDIF
        IF hasStarSelection
            THROW Error{"SELECT * is not valid with GROUP BY or aggregate functions"}
        ENDIF

        VAR context := SqlSelectAggregationContext{aggregates}
        context:SourceRdds := SqlWorkarea.ResolveRdds(selectCtx:TableList)
        FOREACH VAR groupItem IN selectCtx:GroupByItems
            VAR resolvedGroupItem := ResolveGroupItem(groupItem, selectCtx)
            VAR groupAggregates := List<SqlAggregateExpressionContext>{}
            CollectAggregates(resolvedGroupItem, groupAggregates)
            IF groupAggregates:Count > 0
                VAR code := IIF(resolvedGroupItem == groupItem, SqlErrorCode.InvalidGroupByClause, SqlErrorCode.GroupByAggregate)
                THROW SqlErrors.Create(code, "Aggregate functions are not allowed in GROUP BY")
            ENDIF
            ValidateGroupByFieldType(resolvedGroupItem, evaluationContext:TableAliases)
            context:GroupExpressions:Add(resolvedGroupItem)
            context:GroupCodeBlocks:Add(SqlExpressionExecutor.CompileValue(resolvedGroupItem, evaluationContext))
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
            context:CurrencyAggregates[i + 1] := IsCurrencyAggregate(functionType, aggregate:Argument, ;
                evaluationContext:TableAliases, selectCtx:DerivedTables, evaluationContext:SubqueryResults)
            IF !aggregate:IsStar .AND. !IsLiteralCount(aggregate, context:SourceRdds)
                VAR evaluator := SqlExpressionExecutor.CompileValue(aggregate:Argument, evaluationContext)
                context:SetInput(i + 1, evaluator)
                shareInputs := shareInputs .AND. evaluator:Kind == SqlExpressionPlanKind.FieldRef
            ELSEIF !SqlAggregateState.IsCount(functionType)
                THROW Error{"Only COUNT(*) is supported with '*'"}
            ENDIF
        NEXT
        IF shareInputs
            context:ShareFieldInputs()
        ENDIF

        IF context:GroupExpressions:Count == 0
            VAR emptyGroup := SqlAggregateGroup{USUAL[]{0}, context:Aggregates, context:CurrencyAggregates, 0}
            context:Groups:AddGlobal(emptyGroup)
            PrepareDirectAggregate(selectCtx, context, evaluationContext:TableAliases)
        ELSE
            context:LookupKey := USUAL[]{context:GroupExpressions:Count}
            PrepareGroupedCounts(context, IIF(evaluationContext:DirectFieldScope != NULL .AND. ;
                context:SourceRdds:Length == 1 .AND. selectCtx:DerivedTables:Count == 0 .AND. selectCtx:Joins:Count == 0, ;
                context:SourceRdds[1], NULL))
        ENDIF
        RETURN context

    // Check the final slots, including HAVING and ORDER BY. A total can have taken over a count.
    PRIVATE STATIC METHOD PrepareGroupedCounts(context AS SqlSelectAggregationContext, source AS IRdd) AS VOID
        IF context:Aggregates:Count == 0 .OR. !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            RETURN
        ENDIF
        FOR VAR slot := 1 TO context:Aggregates:Count
            IF context:AggregateInputs[slot] == 0
                LOOP
            ENDIF
            VAR item := context:Aggregates[slot - 1]
            VAR plan := context:AggregateEvaluators[slot]
            IF item:IsDistinct .OR. !SqlAggregateState.IsCount(item:FunctionToken:Type) .OR. ;
               plan:Kind != SqlExpressionPlanKind.FieldRef .OR. plan:NullExtendedTables != NULL .OR. ;
               !Object.ReferenceEquals(source, plan:FieldRdd) .OR. !SqlSourceStability.HasStableFields(source) .OR. !source:Exclusive .OR. ;
               DbTransactionManager.CurrentLevel > 0 .OR. !SqlWorkarea.IsWorkareaUnfilteredUnordered(source)
                RETURN
            ENDIF
            VAR field := source:GetField((INT)plan:FieldPosition)
            IF field == NULL .OR. !CanCountField(field) .OR. !((field:FieldType == DbFieldType.Integer .AND. field:Length == 4) .OR. ;
               (field:FieldType == DbFieldType.Logic .AND. field:Length == 1))
                RETURN
            ENDIF
        NEXT
        context:GroupedCountOnly := TRUE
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

    PRIVATE STATIC METHOD PrepareGroupCorrelations(state AS SqlSelectExecutionState) AS VOID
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
        IF expression IS SqlSubqueryExpressionContext VAR node .AND. HasExternalSubqueryReference(node:Subquery, state:ChildCorrelationScope)
            IF !rowScope
                // Duplicate and derived sources have distinct work areas only after binding.
                VAR query := state:SelectContext
                IF (query:GroupByItems:Count > 0 .OR. node:IsScalar()) .AND. ;
                   HasUngroupedOuterReferenceInQuery(node:Subquery, query, state:ChildCorrelationScope:AliasScope)
                    THROW UngroupedCorrelationError()
                ENDIF
                state:AggregationContext:NeedsSourcePositions := TRUE
            ENDIF
            state:SubqueryResults:GetOrCreate(node):GroupState := state
        ENDIF
        RETURN
END CLASS

END NAMESPACE
