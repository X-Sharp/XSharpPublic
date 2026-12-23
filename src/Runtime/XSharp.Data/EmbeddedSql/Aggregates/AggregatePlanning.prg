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
        IF groupItem IS SqlLiteralExpressionContext VAR literal .AND. ;
           literal:Token:Type == XTokenType.NUMERIC_CONST
            IF Int32.TryParse(literal:Token:Text, OUT VAR ordinal)
                IF ordinal < 1 .OR. ordinal > selectCtx:SelectList:Count
                    THROW Error{"GROUP BY ordinal is outside the SELECT list"}
                ENDIF
                RETURN selectCtx:SelectList[ordinal - 1]
            ENDIF
        ENDIF
        IF groupItem IS SqlNameExpressionContext VAR aliasName
            FOR LOCAL i := 0 AS INT TO selectCtx:FieldSelectionList:Count - 1
                IF !String.IsNullOrEmpty(selectCtx:FieldSelectionList[i]:Alias) .AND. ;
                   aliasName:Name:Equals(selectCtx:FieldSelectionList[i]:Alias, StringComparison.OrdinalIgnoreCase)
                    RETURN selectCtx:FieldSelectionList[i]:Expression
                ENDIF
            NEXT
        ENDIF
        RETURN groupItem

    PRIVATE STATIC METHOD RefreshGroupSubquery(state AS SqlSelectExecutionState, group AS SqlAggregateGroup, ;
        expression AS SqlExpressionContext) AS VOID
        IF group:SourceRecordNumbers != NULL .AND. group:SourceRecordNumbers:Length == state:TableNames:Count
            PositionJoinSources(state:TableNames, state:AggregationContext:SourceRdds, group:SourceRecordNumbers, state:OuterJoinState)
        ENDIF
        PrepareSubqueryExpression(expression, state:ChildCorrelationScope, SqlSubqueryPreparationMode.RefreshCorrelated, state:SubqueryResults)
        RETURN

    // Keep the original argument for result names and metadata.
    PRIVATE STATIC METHOD IsLiteralCount(item AS SqlAggregateExpressionContext, sources := NULL AS IRdd[]) AS LOGIC
        IF item:IsDistinct .OR. !SqlAggregateState.IsCount(item:FunctionToken:Type) .OR. ;
           !TryExtractIntLiteral(item:Argument, OUT VAR _) .OR. !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            RETURN FALSE
        ENDIF
        // Folding a literal can enable shared field reads or skip an entire scan.
        IF sources != NULL
            FOREACH VAR source IN sources
                IF !SqlSourceStability.IsBuiltinDbf(source)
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
                THROW Error{"Aggregate functions are not allowed in GROUP BY"}
            ENDIF
            ValidateGroupByFieldType(resolvedGroupItem, evaluationContext:TableAliases)
            context:GroupExpressions:Add(resolvedGroupItem)
            context:GroupCodeBlocks:Add(SqlExpressionExecutor.CompileValue(resolvedGroupItem, evaluationContext))
        NEXT

        context:ResolvedGroupExpressions := STRING[]{context:GroupExpressions:Count}
        FOR LOCAL i := 0 AS INT TO context:GroupExpressions:Count - 1
            context:ResolvedGroupExpressions[i + 1] := context:GroupExpressions[i]:ToResolvedString(evaluationContext:TableAliases)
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
                evaluationContext:TableAliases, selectCtx:DerivedTables)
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
            context:Groups:Add(emptyGroup)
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
               !Object.ReferenceEquals(source, plan:FieldRdd) .OR. !SqlSourceStability.IsBuiltinDbf(source) .OR. !source:Exclusive .OR. ;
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
        IF !(resolvedGroupItem IS SqlNameExpressionContext VAR groupField) .OR. ;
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

    // Even a decorrelated lookup may read the first source row of the group.
    PRIVATE STATIC METHOD PrepareGroupCorrelations(context AS SqlSelectAggregationContext, ;
        query AS FoxSelectContext, scope AS SqlCorrelationScope) AS VOID
        context:CorrelatedHaving := HasCorrelatedProjectionSubquery(query:HavingClause, scope)
        context:NeedsSourcePositions := context:CorrelatedHaving
        context:CorrelatedSelect := LOGIC[]{query:SelectList:Count}
        FOR VAR i := 1 TO context:CorrelatedSelect:Length
            context:CorrelatedSelect[i] := HasCorrelatedProjectionSubquery(query:SelectList[i - 1], scope)
            context:NeedsSourcePositions := context:NeedsSourcePositions .OR. context:CorrelatedSelect[i]
        NEXT
        context:CorrelatedOrder := LOGIC[]{query:OrderByClause:Count}
        FOR VAR i := 1 TO context:CorrelatedOrder:Length
            context:CorrelatedOrder[i] := HasCorrelatedProjectionSubquery(query:OrderByClause[i - 1]:Expression, scope)
            context:NeedsSourcePositions := context:NeedsSourcePositions .OR. context:CorrelatedOrder[i]
        NEXT
        RETURN
END CLASS

END NAMESPACE
