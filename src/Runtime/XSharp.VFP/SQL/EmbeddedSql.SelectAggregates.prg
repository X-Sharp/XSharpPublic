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

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlAggregateState
    PUBLIC PROPERTY FunctionType AS XTokenType AUTO
    PUBLIC PROPERTY Count AS LONG AUTO
    PUBLIC PROPERTY NumericTotal AS FLOAT AUTO
    PUBLIC PROPERTY Value AS USUAL AUTO
    PUBLIC PROPERTY HasValue AS LOGIC AUTO

    INTERNAL CONSTRUCTOR(functionType AS XTokenType)
        SELF:FunctionType := functionType
        SELF:Count := 0
        SELF:NumericTotal := 0
        SELF:HasValue := FALSE
        RETURN
END CLASS

INTERNAL CLASS SqlAggregateGroup
    PUBLIC PROPERTY KeyValues AS USUAL[] AUTO
    PUBLIC PROPERTY States AS SqlAggregateState[] AUTO
    PUBLIC PROPERTY Sequence AS LONG AUTO
    PUBLIC PROPERTY InputCount AS LONG AUTO
    PUBLIC PROPERTY SourceRecordNumbers AS LONG[] AUTO

    INTERNAL CONSTRUCTOR(keyValues AS USUAL[], aggregates AS IList<SqlAggregateExpressionContext>, sequence AS LONG)
        SELF:KeyValues := keyValues
        SELF:Sequence := sequence
        SELF:InputCount := 0
        SELF:States := SqlAggregateState[]{aggregates:Count}
        FOR LOCAL i := 0 AS INT TO aggregates:Count - 1
            SELF:States[i + 1] := SqlAggregateState{aggregates[i]:FunctionToken:Type}
        NEXT
        RETURN
END CLASS

INTERNAL CLASS SqlSelectAggregationContext
    INTERNAL Aggregates AS List<SqlAggregateExpressionContext>
    INTERNAL AggregateIndexMap AS Dictionary<SqlAggregateExpressionContext, INT>
    INTERNAL AggregateEvaluators AS SqlExpressionPlan[]
    INTERNAL AggregateIsStar AS LOGIC[]
    INTERNAL GroupExpressions AS List<SqlExpressionContext>
    INTERNAL ResolvedGroupExpressions AS STRING[]
    INTERNAL GroupCodeBlocks AS List<SqlExpressionPlan>
    INTERNAL GroupsByKey AS Dictionary<USUAL[],SqlAggregateGroup>
    INTERNAL Groups AS List<SqlAggregateGroup>

    INTERNAL CONSTRUCTOR(aggregates AS List<SqlAggregateExpressionContext>)
        SELF:Aggregates := aggregates
        SELF:AggregateIndexMap := Dictionary<SqlAggregateExpressionContext, INT>{}
        SELF:AggregateEvaluators := SqlExpressionPlan[]{aggregates:Count}
        SELF:AggregateIsStar := LOGIC[]{aggregates:Count}
        FOR LOCAL i := 0 AS INT TO aggregates:Count - 1
            SELF:AggregateIndexMap[aggregates[i]] := i + 1
            SELF:AggregateIsStar[i + 1] := aggregates[i]:IsStar
        NEXT
        SELF:GroupExpressions := List<SqlExpressionContext>{}
        SELF:ResolvedGroupExpressions := STRING[]{0}
        SELF:GroupCodeBlocks := List<SqlExpressionPlan>{}
        SELF:GroupsByKey := Dictionary<USUAL[],SqlAggregateGroup>{SqlEqualityKeyComparer{}}
        SELF:Groups := List<SqlAggregateGroup>{}
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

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

    PRIVATE STATIC METHOD AggregateLiteral(value AS USUAL) AS STRING
        VAR sb := StringBuilder{}
        SqlExpressionContext.AppendLiteralValue(sb, value)
        RETURN sb:ToString()

    PRIVATE STATIC METHOD UpdateAggregate(state AS SqlAggregateState, value AS USUAL, isStar AS LOGIC) AS VOID
        IF state:FunctionType == XTokenType.COUNT .OR. state:FunctionType == XTokenType.CNT
            IF isStar .OR. !value:IsNull
                state:Count++
            ENDIF
            RETURN
        ENDIF
        IF value:IsNull
            RETURN
        ENDIF
        IF state:FunctionType == XTokenType.SUM .OR. state:FunctionType == XTokenType.AVG
            IF value:IsNumeric
                state:NumericTotal += (FLOAT)value
                state:Count++
            ELSE
                THROW Error{i"{state:FunctionType} requires a numeric expression"}
            ENDIF
            RETURN
        ENDIF
        IF !state:HasValue
            state:Value := value
            state:HasValue := TRUE
            RETURN
        ENDIF
        VAR comparison := value:CompareTo(state:Value)
        IF (state:FunctionType == XTokenType.MIN .AND. comparison < 0) .OR. ;
           (state:FunctionType == XTokenType.MAX .AND. comparison > 0)
            state:Value := value
        ENDIF
        state:Count++
        RETURN

    PRIVATE STATIC METHOD AggregateValue(aggregate AS SqlAggregateExpressionContext, ;
        group AS SqlAggregateGroup, context AS SqlSelectAggregationContext) AS USUAL
        VAR state := group:States[context:AggregateIndexMap[aggregate]]
        IF group:InputCount == 0
            RETURN NIL
        ENDIF
        SWITCH state:FunctionType
        CASE XTokenType.COUNT
        CASE XTokenType.CNT
            RETURN state:Count
        CASE XTokenType.SUM
            IF state:Count == 0
                RETURN NIL
            ENDIF
            RETURN state:NumericTotal
        CASE XTokenType.AVG
            IF state:Count == 0
                RETURN NIL
            ENDIF
            RETURN state:NumericTotal / state:Count
        CASE XTokenType.MIN
        CASE XTokenType.MAX
            IF !state:HasValue
                RETURN NIL
            ENDIF
            RETURN state:Value
        OTHERWISE
            THROW Error{"Unsupported aggregate function: " + state:FunctionType:ToString()}
        END SWITCH

    PRIVATE STATIC METHOD TryMatchGroupExpressionIndex(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, context AS SqlSelectAggregationContext, ;
        groupIndex OUT INT) AS LOGIC
        groupIndex := -1
        IF context:GroupExpressions:Count == 0
            RETURN FALSE
        ENDIF
        VAR resolved := expression:ToResolvedString(tableAliases)
        FOR LOCAL i := 0 AS INT TO context:GroupExpressions:Count - 1
            IF resolved:Equals(context:ResolvedGroupExpressions[i + 1], StringComparison.OrdinalIgnoreCase)
                groupIndex := i
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD GroupExpressionValue(expression AS SqlExpressionContext, selectCtx AS FoxSelectContext, ;
        group AS SqlAggregateGroup, context AS SqlSelectAggregationContext, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS STRING
        IF expression IS SqlSubqueryExpressionContext VAR scalarSubquery .AND. scalarSubquery:IsScalar()
            IF subqueryResults != NULL
                RETURN AggregateLiteral(subqueryResults:GetRequired(scalarSubquery, "Scalar"):Value)
            ENDIF
            RETURN AggregateLiteral(scalarSubquery:Value)
        ENDIF
        IF !SqlExpressionAnalysis.Analyze(expression):ContainsSubquery
            LOCAL matchedGroupIndex AS INT
            IF TryMatchGroupExpressionIndex(expression, selectCtx:TableAliases, context, OUT matchedGroupIndex)
                RETURN AggregateLiteral(group:KeyValues[matchedGroupIndex + 1])
            ENDIF
        ENDIF
        IF expression IS SqlAggregateExpressionContext VAR aggregate
            RETURN AggregateLiteral(AggregateValue(aggregate, group, context))
        ENDIF
        IF expression IS SqlFunctionCallExpressionContext VAR functionCall
            VAR functionArguments := List<STRING>{functionCall:Exprs:Count}
            FOREACH VAR argument IN functionCall:Exprs
                functionArguments:Add(GroupExpressionValue(argument, selectCtx, group, context, subqueryResults))
            NEXT
            RETURN functionCall:FunctionToken:Text + "(" + String.Join(", ", functionArguments) + ")"
        ENDIF
        IF expression IS SqlNameExpressionContext VAR name
            FOR LOCAL selectIndex := 0 AS INT TO selectCtx:FieldSelectionList:Count - 1
                IF !String.IsNullOrEmpty(selectCtx:FieldSelectionList[selectIndex]:Alias) .AND. ;
                   name:Name:Equals(selectCtx:FieldSelectionList[selectIndex]:Alias, StringComparison.OrdinalIgnoreCase)
                    VAR aliasedExpr := selectCtx:FieldSelectionList[selectIndex]:Expression
                    IF !SqlExpressionAnalysis.Analyze(aliasedExpr):ContainsSubquery
                        LOCAL aliasedGroupIndex AS INT
                        IF TryMatchGroupExpressionIndex(aliasedExpr, selectCtx:TableAliases, context, OUT aliasedGroupIndex)
                            RETURN AggregateLiteral(group:KeyValues[aliasedGroupIndex + 1])
                        ENDIF
                    ENDIF
                    RETURN GroupExpressionValue(aliasedExpr, selectCtx, group, context, subqueryResults)
                ENDIF
            NEXT
            VAR groupExpressions := context:GroupExpressions
            FOR LOCAL i := 0 AS INT TO groupExpressions:Count - 1
                IF groupExpressions[i] IS SqlNameExpressionContext VAR groupName
                    IF name:Name:Equals(groupName:Name, StringComparison.OrdinalIgnoreCase) .AND. ;
                       (String.IsNullOrEmpty(name:Table) .OR. String.IsNullOrEmpty(groupName:Table) .OR. ;
                        name:Table:Equals(groupName:Table, StringComparison.OrdinalIgnoreCase))
                        RETURN AggregateLiteral(group:KeyValues[i + 1])
                    ENDIF
                ENDIF
                IF groupExpressions[i]:ToString():Equals(name:Name, StringComparison.OrdinalIgnoreCase) .AND. ;
                   i < selectCtx:SelectList:Count
                    RETURN AggregateLiteral(group:KeyValues[i + 1])
                ENDIF
                IF i < selectCtx:FieldSelectionList:Count .AND. ;
                   !String.IsNullOrEmpty(selectCtx:FieldSelectionList[i]:Alias) .AND. ;
                   name:Name:Equals(selectCtx:FieldSelectionList[i]:Alias, StringComparison.OrdinalIgnoreCase)
                    RETURN AggregateLiteral(group:KeyValues[i + 1])
                ENDIF
            NEXT
            THROW Error{"Column '" + name:Name + "' must appear in GROUP BY or be used in an aggregate"}
        ENDIF
        IF expression IS SqlCompositeExpressionContext VAR composite
            VAR sb := StringBuilder{}
            FOREACH VAR child IN composite:Exprs
                sb:Append(GroupExpressionValue(child, selectCtx, group, context, subqueryResults))
            NEXT
            RETURN sb:ToString()
        ENDIF
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN "(" + GroupExpressionValue(paren:Expr, selectCtx, group, context, subqueryResults) + ")"
        ENDIF
        IF expression IS SqlBinaryExpressionContext VAR binary
            RETURN GroupExpressionValue(binary:Left, selectCtx, group, context, subqueryResults) + ;
                binary:Op:Leadingws + binary:Op:Text + ;
                GroupExpressionValue(binary:Right, selectCtx, group, context, subqueryResults)
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN prefix:Op:Text + GroupExpressionValue(prefix:Expr, selectCtx, group, context, subqueryResults)
        ENDIF
        RETURN expression:ToResolvedString(selectCtx:TableAliases)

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

    PRIVATE STATIC METHOD EvaluateGroupedExpression(expression AS SqlExpressionContext, selectCtx AS FoxSelectContext, ;
        group AS SqlAggregateGroup, context AS SqlSelectAggregationContext, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS USUAL
        IF group:InputCount == 0
            RETURN NIL
        ENDIF
        IF expression IS SqlAggregateExpressionContext VAR aggregate
            RETURN AggregateValue(aggregate, group, context)
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR scalarSubquery .AND. scalarSubquery:IsScalar()
            IF subqueryResults != NULL
                RETURN subqueryResults:GetRequired(scalarSubquery, "Scalar"):Value
            ENDIF
            RETURN scalarSubquery:Value
        ENDIF
        VAR expressionFacts := SqlExpressionAnalysis.Analyze(expression)
        IF !expressionFacts:ContainsSubquery
            LOCAL matchedGroupIndex AS INT
            IF TryMatchGroupExpressionIndex(expression, selectCtx:TableAliases, context, OUT matchedGroupIndex)
                RETURN group:KeyValues[matchedGroupIndex + 1]
            ENDIF
        ENDIF
        IF expressionFacts:ContainsNullSensitiveOperation .OR. expressionFacts:ContainsSubquery
            LOCAL groupedExpressionResolver AS Func<SqlExpressionContext,STRING>
            groupedExpressionResolver := { groupedExpression => ;
                GroupExpressionValue(groupedExpression, selectCtx, group, context, subqueryResults) }
            VAR evaluationContext := SqlExpressionEvaluationContext{selectCtx:TableAliases, groupedExpressionResolver, subqueryResults}
            VAR evaluator := SqlExpressionExecutor.CompileValue(expression, evaluationContext)
            RETURN evaluator:Value()
        ENDIF
        VAR source := GroupExpressionValue(expression, selectCtx, group, context, subqueryResults)
        VAR groupEvalBlock := MCompile(source)
        IF groupEvalBlock == NULL
            THROW Error{"Could not compile grouped expression: " + source}
        ENDIF
        RETURN groupEvalBlock:Eval()

    PRIVATE STATIC METHOD UpdateGroup(group AS SqlAggregateGroup, context AS SqlSelectAggregationContext) AS VOID
        group:InputCount++
        VAR evaluators := context:AggregateEvaluators
        VAR isStars := context:AggregateIsStar
        VAR states := group:States
        FOR LOCAL i := 1 AS INT TO states:Length
            LOCAL value := NIL AS USUAL
            IF !isStars[i]
                value := evaluators[i]:Value()
            ENDIF
            UpdateAggregate(states[i], value, isStars[i])
        NEXT
        RETURN

    PRIVATE STATIC METHOD PositionAggregateGroupSources(selectCtx AS FoxSelectContext, group AS SqlAggregateGroup) AS VOID
        IF group:SourceRecordNumbers == NULL .OR. group:SourceRecordNumbers:Length != selectCtx:TableList:Count
            RETURN
        ENDIF
        FOR LOCAL sourceIndex := 0 AS INT TO selectCtx:TableList:Count - 1
            DbGoto(group:SourceRecordNumbers[sourceIndex + 1], selectCtx:TableList[sourceIndex])
        NEXT
        RETURN

    PRIVATE STATIC METHOD PrepareSelectAggregation(selectCtx AS FoxSelectContext, ;
        evaluationContext AS SqlExpressionEvaluationContext, hasStarSelection AS LOGIC) AS SqlSelectAggregationContext
        VAR aggregates := List<SqlAggregateExpressionContext>{}
        FOREACH VAR expression IN selectCtx:SelectList
            CollectAggregates(expression, aggregates)
        NEXT
        CollectAggregates(selectCtx:HavingClause, aggregates)
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            CollectAggregates(orderItem:Expression, aggregates)
        NEXT

        IF aggregates:Count == 0 .AND. selectCtx:GroupByItems:Count == 0
            RETURN NULL
        ENDIF
        IF hasStarSelection
            THROW Error{"SELECT * is not valid with GROUP BY or aggregate functions"}
        ENDIF

        VAR context := SqlSelectAggregationContext{aggregates}
        FOREACH VAR groupItem IN selectCtx:GroupByItems
            VAR resolvedGroupItem := ResolveGroupItem(groupItem, selectCtx)
            VAR groupAggregates := List<SqlAggregateExpressionContext>{}
            CollectAggregates(resolvedGroupItem, groupAggregates)
            IF groupAggregates:Count > 0
                THROW Error{"Aggregate functions are not allowed in GROUP BY"}
            ENDIF
            ValidateGroupByFieldType(resolvedGroupItem, selectCtx)
            context:GroupExpressions:Add(resolvedGroupItem)
            context:GroupCodeBlocks:Add(SqlExpressionExecutor.CompileValue(resolvedGroupItem, evaluationContext))
        NEXT

        context:ResolvedGroupExpressions := STRING[]{context:GroupExpressions:Count}
        FOR LOCAL i := 0 AS INT TO context:GroupExpressions:Count - 1
            context:ResolvedGroupExpressions[i + 1] := context:GroupExpressions[i]:ToResolvedString(selectCtx:TableAliases)
        NEXT

        FOR LOCAL i := 0 AS INT TO aggregates:Count - 1
            VAR aggregate := aggregates[i]
            VAR functionType := aggregate:FunctionToken:Type
            IF functionType != XTokenType.COUNT .AND. functionType != XTokenType.CNT .AND. ;
               functionType != XTokenType.SUM .AND. functionType != XTokenType.AVG .AND. ;
               functionType != XTokenType.MIN .AND. functionType != XTokenType.MAX
                THROW Error{"Unsupported aggregate function: " + aggregate:FunctionToken:Text}
            ENDIF
            IF !aggregate:IsStar
                context:AggregateEvaluators[i + 1] := SqlExpressionExecutor.CompileValue( ;
                    aggregate:Argument, evaluationContext)
            ELSEIF functionType != XTokenType.COUNT .AND. functionType != XTokenType.CNT
                THROW Error{"Only COUNT(*) is supported with '*'"}
            ENDIF
        NEXT

        IF context:GroupExpressions:Count == 0
            VAR emptyGroup := SqlAggregateGroup{USUAL[]{0}, context:Aggregates, 0}
            context:GroupsByKey[emptyGroup:KeyValues] := emptyGroup
            context:Groups:Add(emptyGroup)
        ENDIF
        RETURN context

    PRIVATE STATIC METHOD ValidateGroupByFieldType(resolvedGroupItem AS SqlExpressionContext, ;
        selectCtx AS FoxSelectContext) AS VOID
        IF !(resolvedGroupItem IS SqlNameExpressionContext VAR groupField)
            RETURN
        ENDIF
        LOCAL sourceTable := groupField:Table AS STRING
        IF !String.IsNullOrEmpty(sourceTable)
            sourceTable := ResolveSourceTable(sourceTable, selectCtx:TableAliases)
        ELSE
            FOREACH VAR tableAlias IN selectCtx:TableAliases
                VAR candidateTable := tableAlias:Value
                IF (candidateTable)->FieldPos(groupField:Name) > 0
                    sourceTable := candidateTable
                    EXIT
                ENDIF
            NEXT
        ENDIF
        IF !String.IsNullOrEmpty(sourceTable)
            VAR fieldPosition := (sourceTable)->FieldPos(groupField:Name)
            IF fieldPosition > 0
                VAR groupFieldType := ((STRING)(sourceTable)->DbStruct()[fieldPosition][2]):ToUpperInvariant()
                IF groupFieldType == "M" .OR. groupFieldType == "G" .OR. groupFieldType == "W"
                    THROW Error{"Memo, General, and Blob fields cannot be used as GROUP BY keys"}
                ENDIF
            ENDIF
        ENDIF
        RETURN

    PRIVATE STATIC METHOD AccumulateSelectAggregationRow(context AS SqlSelectAggregationContext, ;
        tableNames AS ARRAY) AS VOID
        LOCAL keyValues := USUAL[]{context:GroupCodeBlocks:Count} AS USUAL[]
        FOR LOCAL keyIndex := 1 AS INT TO context:GroupCodeBlocks:Count
            keyValues[keyIndex] := context:GroupCodeBlocks[keyIndex - 1]:Value()
        NEXT
        LOCAL group AS SqlAggregateGroup
        IF !context:GroupsByKey:TryGetValue(keyValues, OUT group)
            group := SqlAggregateGroup{keyValues, context:Aggregates, (LONG)context:Groups:Count}
            context:GroupsByKey[keyValues] := group
            context:Groups:Add(group)
        ENDIF
        IF group:InputCount == 0
            group:SourceRecordNumbers := LONG[]{ALen(tableNames)}
            FOR LOCAL sourceIndex := 1 AS INT TO ALen(tableNames)
                group:SourceRecordNumbers[sourceIndex] := (LONG)(tableNames[sourceIndex])->RecNo()
            NEXT
        ENDIF
        UpdateGroup(group, context)
        RETURN

    PRIVATE STATIC METHOD ProjectSelectAggregationRows(context AS SqlSelectAggregationContext, ;
        selectCtx AS FoxSelectContext, scalarMemos AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) ;
        AS List<SqlSelectResultRow>
        LOCAL correlatedFlags := LOGIC[]{selectCtx:SelectList:Count} AS LOGIC[]
        FOR LOCAL selectIndex := 0 AS INT TO selectCtx:SelectList:Count - 1
            correlatedFlags[selectIndex + 1] := HasCorrelatedProjectionSubquery(selectCtx:SelectList[selectIndex])
        NEXT

        VAR resultRows := List<SqlSelectResultRow>{context:Groups:Count}
        FOREACH VAR group IN context:Groups
            IF selectCtx:HavingClause != NULL
                VAR havingValue := EvaluateGroupedExpression(selectCtx:HavingClause, selectCtx, group, ;
                    context, subqueryResults)
                IF havingValue:IsNull .OR. !(LOGIC)havingValue
                    LOOP
                ENDIF
            ENDIF

            LOCAL resultValues := USUAL[]{selectCtx:SelectList:Count} AS USUAL[]
            FOR LOCAL selectIndex := 0 AS INT TO selectCtx:SelectList:Count - 1
                IF correlatedFlags[selectIndex + 1]
                    PositionAggregateGroupSources(selectCtx, group)
                    PrepareSubqueryExpression(selectCtx:SelectList[selectIndex], ;
                        selectCtx:TableAliases, SqlSubqueryPreparationMode.RefreshCorrelated, scalarMemos, subqueryResults)
                ENDIF
                resultValues[selectIndex + 1] := EvaluateGroupedExpression( ;
                    selectCtx:SelectList[selectIndex], selectCtx, group, context, subqueryResults)
            NEXT

            LOCAL sortValues := USUAL[]{selectCtx:OrderByClause:Count} AS USUAL[]
            FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
                sortValues[orderIndex + 1] := EvaluateGroupedExpression( ;
                    selectCtx:OrderByClause[orderIndex]:Expression, selectCtx, group, context, subqueryResults)
            NEXT
            resultRows:Add(SqlSelectResultRow{resultValues, sortValues, group:Sequence})
        NEXT
        RETURN resultRows

END CLASS

END NAMESPACE
