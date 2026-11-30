//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using XSharp.Data
using XSharp.Data.Query
using XSharp.Parsers
using XSharp.Internal
using XSharp.RDD
using XSharp.RDD.Support
using XSharp.RDD.Enums
using System.Collections.Generic
using System.IO
using System.Linq
using System.Text
using System.Text.RegularExpressions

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
    PUBLIC PROPERTY States AS Dictionary<SqlAggregateExpressionContext,SqlAggregateState> AUTO
    PUBLIC PROPERTY Sequence AS LONG AUTO
    PUBLIC PROPERTY InputCount AS LONG AUTO
    PUBLIC PROPERTY SourceRecordNumbers AS LONG[] AUTO
    INTERNAL CONSTRUCTOR(keyValues AS USUAL[], aggregates AS IList<SqlAggregateExpressionContext>, sequence AS LONG)
        SELF:KeyValues := keyValues
        SELF:Sequence := sequence
        SELF:InputCount := 0
        SELF:States := Dictionary<SqlAggregateExpressionContext,SqlAggregateState>{}
        FOREACH VAR aggregate IN aggregates
            SELF:States[aggregate] := SqlAggregateState{aggregate:FunctionToken:Type}
        NEXT
        RETURN
END CLASS

INTERNAL CLASS SqlSelectAggregationContext
    INTERNAL Aggregates AS List<SqlAggregateExpressionContext>
    INTERNAL GroupExpressions AS List<SqlExpressionContext>
    INTERNAL GroupCodeBlocks AS List<SqlExpressionPlan>
    INTERNAL AggregateCodeBlocks AS Dictionary<SqlAggregateExpressionContext,SqlExpressionPlan>
    INTERNAL GroupsByKey AS Dictionary<USUAL[],SqlAggregateGroup>
    INTERNAL Groups AS List<SqlAggregateGroup>

    INTERNAL CONSTRUCTOR(aggregates AS List<SqlAggregateExpressionContext>)
        SELF:Aggregates := aggregates
        SELF:GroupExpressions := List<SqlExpressionContext>{}
        SELF:GroupCodeBlocks := List<SqlExpressionPlan>{}
        SELF:AggregateCodeBlocks := Dictionary<SqlAggregateExpressionContext,SqlExpressionPlan>{}
        SELF:GroupsByKey := Dictionary<USUAL[],SqlAggregateGroup>{SqlEqualityKeyComparer{}}
        SELF:Groups := List<SqlAggregateGroup>{}
        RETURN
END CLASS


PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD CollectAggregates(expression AS SqlExpressionContext, aggregates AS List<SqlAggregateExpressionContext>, insideAggregate := FALSE AS LOGIC) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlAggregateExpressionContext VAR aggregate
            IF insideAggregate
                THROW Error{"Nested aggregate functions are not supported"}
            ENDIF
            IF !aggregates:Contains(aggregate)
                aggregates:Add(aggregate)
            ENDIF
            IF aggregate:Argument != NULL
                CollectAggregates(aggregate:Argument, aggregates, TRUE)
            ENDIF
        ELSEIF expression IS SqlCompositeExpressionContext VAR composite
            FOREACH VAR child IN composite:Exprs
                CollectAggregates(child, aggregates, insideAggregate)
            NEXT
        ELSEIF expression IS SqlParenExpressionContext VAR parenthesized
            CollectAggregates(parenthesized:Expr, aggregates, insideAggregate)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binary
            CollectAggregates(binary:Left, aggregates, insideAggregate)
            CollectAggregates(binary:Right, aggregates, insideAggregate)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix
            CollectAggregates(prefix:Expr, aggregates, insideAggregate)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD AggregateLiteral(value AS USUAL) AS STRING
        IF value:IsNull
            RETURN "NIL"
        ENDIF
        SWITCH UsualType(value)
        CASE __UsualType.String
        CASE __UsualType.Memo
            RETURN Chr(34) + value:ToString():Replace(Chr(34), Chr(34) + Chr(34)) + Chr(34)
        CASE __UsualType.Logic
            RETURN IIF((LOGIC)value, ".T.", ".F.")
        CASE __UsualType.Date
            RETURN "CTOD(" + Chr(34) + value:ToString():Replace(Chr(34), Chr(34) + Chr(34)) + Chr(34) + ")"
        OTHERWISE
            RETURN value:ToString():Replace(",", ".")
        END SWITCH

    PRIVATE STATIC METHOD IsAggregateNumeric(value AS USUAL) AS LOGIC
        SWITCH UsualType(value)
        CASE __UsualType.Long
        CASE __UsualType.Float
        CASE __UsualType.Fixed
        CASE __UsualType.Byte
        CASE __UsualType.ShortInt
        CASE __UsualType.Word
        CASE __UsualType.DWord
        CASE __UsualType.Real4
        CASE __UsualType.Real8
        CASE __UsualType.Int64
        CASE __UsualType.UInt64
        CASE __UsualType.Decimal
        CASE __UsualType.Currency
            RETURN TRUE
        OTHERWISE
            RETURN FALSE
        END SWITCH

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
        VAR valueType := UsualType(value)
        IF state:FunctionType == XTokenType.SUM .OR. state:FunctionType == XTokenType.AVG
            SWITCH valueType
            CASE __UsualType.Long
            CASE __UsualType.Float
            CASE __UsualType.Fixed
            CASE __UsualType.Byte
            CASE __UsualType.ShortInt
            CASE __UsualType.Word
            CASE __UsualType.DWord
            CASE __UsualType.Real4
            CASE __UsualType.Real8
            CASE __UsualType.Int64
            CASE __UsualType.UInt64
            CASE __UsualType.Decimal
            CASE __UsualType.Currency
                state:NumericTotal += (FLOAT)value
                state:Count++
            OTHERWISE
                THROW Error{i"{state:FunctionType} requires a numeric expression"}
            END SWITCH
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

    PRIVATE STATIC METHOD AggregateValue(aggregate AS SqlAggregateExpressionContext, group AS SqlAggregateGroup) AS USUAL
        VAR state := group:States[aggregate]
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

    PRIVATE STATIC METHOD GroupExpressionValue(expression AS SqlExpressionContext, selectCtx AS FoxSelectContext, ;
        group AS SqlAggregateGroup, aggregates AS IList<SqlAggregateExpressionContext>, ;
        groupExpressions AS IList<SqlExpressionContext>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS STRING
        IF expression IS SqlSubqueryExpressionContext VAR scalarSubquery .AND. scalarSubquery:IsScalar()
            IF subqueryResults != NULL
                RETURN AggregateLiteral(subqueryResults:GetRequired(scalarSubquery, "Scalar"):Value)
            ENDIF
            RETURN AggregateLiteral(scalarSubquery:Value)
        ENDIF
        IF !SqlExpressionAnalysis.Analyze(expression):ContainsSubquery
            FOR LOCAL groupIndex := 0 AS INT TO groupExpressions:Count - 1
                IF expression:ToResolvedString(selectCtx:TableAliases):Equals( ;
                   groupExpressions[groupIndex]:ToResolvedString(selectCtx:TableAliases), StringComparison.OrdinalIgnoreCase)
                    RETURN AggregateLiteral(group:KeyValues[groupIndex+1])
                ENDIF
            NEXT
        ENDIF
        IF expression IS SqlAggregateExpressionContext VAR aggregate
            RETURN AggregateLiteral(AggregateValue(aggregate, group))
        ENDIF
        IF expression IS SqlFunctionCallExpressionContext VAR functionCall
            VAR functionArguments := List<STRING>{}
            FOREACH VAR argument IN functionCall:Exprs
                functionArguments:Add(GroupExpressionValue(argument, selectCtx, group, aggregates, groupExpressions, subqueryResults))
            NEXT
            RETURN functionCall:FunctionToken:Text + "(" + String.Join(", ", functionArguments) + ")"
        ENDIF
        IF expression IS SqlNameExpressionContext VAR name
            FOR LOCAL selectIndex := 0 AS INT TO selectCtx:FieldSelectionList:Count - 1
                IF !String.IsNullOrEmpty(selectCtx:FieldSelectionList[selectIndex]:Alias) .AND. ;
                   name:Name:Equals(selectCtx:FieldSelectionList[selectIndex]:Alias, StringComparison.OrdinalIgnoreCase)
                    VAR aliasedExpr := selectCtx:FieldSelectionList[selectIndex]:Expression
                    IF !SqlExpressionAnalysis.Analyze(aliasedExpr):ContainsSubquery
                        FOR LOCAL groupIndex := 0 AS INT TO groupExpressions:Count - 1
                            IF aliasedExpr:ToResolvedString(selectCtx:TableAliases):Equals( ;
                               groupExpressions[groupIndex]:ToResolvedString(selectCtx:TableAliases), StringComparison.OrdinalIgnoreCase)
                                RETURN AggregateLiteral(group:KeyValues[groupIndex+1])
                            ENDIF
                        NEXT
                    ENDIF
                    RETURN GroupExpressionValue(aliasedExpr, ;
                        selectCtx, group, aggregates, groupExpressions, subqueryResults)
                ENDIF
            NEXT
            FOR LOCAL i := 0 AS INT TO groupExpressions:Count - 1
                IF groupExpressions[i] IS SqlNameExpressionContext VAR groupName
                    IF name:Name:Equals(groupName:Name, StringComparison.OrdinalIgnoreCase) .AND. ;
                       (String.IsNullOrEmpty(name:Table) .OR. String.IsNullOrEmpty(groupName:Table) .OR. ;
                        name:Table:Equals(groupName:Table, StringComparison.OrdinalIgnoreCase))
                        RETURN AggregateLiteral(group:KeyValues[i+1])
                    ENDIF
                ENDIF
                IF groupExpressions[i]:ToString():Equals(name:Name, StringComparison.OrdinalIgnoreCase) .AND. ;
                   i < selectCtx:SelectList:Count
                    RETURN AggregateLiteral(group:KeyValues[i+1])
                ENDIF
                IF i < selectCtx:FieldSelectionList:Count .AND. ;
                   !String.IsNullOrEmpty(selectCtx:FieldSelectionList[i]:Alias) .AND. ;
                   name:Name:Equals(selectCtx:FieldSelectionList[i]:Alias, StringComparison.OrdinalIgnoreCase)
                    RETURN AggregateLiteral(group:KeyValues[i+1])
                ENDIF
            NEXT
            THROW Error{"Column '" + name:Name + "' must appear in GROUP BY or be used in an aggregate"}
        ENDIF
        IF expression IS SqlCompositeExpressionContext VAR composite
            VAR sb := StringBuilder{}
            FOREACH VAR child IN composite:Exprs
                sb:Append(GroupExpressionValue(child, selectCtx, group, aggregates, groupExpressions, subqueryResults))
            NEXT
            RETURN sb:ToString()
        ENDIF
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN "(" + GroupExpressionValue(paren:Expr, selectCtx, group, aggregates, groupExpressions, subqueryResults) + ")"
        ENDIF
        IF expression IS SqlBinaryExpressionContext VAR binary
            RETURN GroupExpressionValue(binary:Left, selectCtx, group, aggregates, groupExpressions, subqueryResults) + ;
                binary:Op:Leadingws + binary:Op:Text + ;
                GroupExpressionValue(binary:Right, selectCtx, group, aggregates, groupExpressions, subqueryResults)
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN prefix:Op:Text + GroupExpressionValue(prefix:Expr, selectCtx, group, aggregates, groupExpressions, subqueryResults)
        ENDIF
        RETURN expression:ToResolvedString(selectCtx:TableAliases)

    PRIVATE STATIC METHOD ResolveGroupItem(groupItem AS SqlExpressionContext, selectCtx AS FoxSelectContext) AS SqlExpressionContext
        IF groupItem IS SqlLiteralExpressionContext VAR literal .AND. ;
           literal:Token:Type == XTokenType.NUMERIC_CONST
            IF Int32.TryParse(literal:Token:Text, OUT VAR ordinal)
                IF ordinal < 1 .OR. ordinal > selectCtx:SelectList:Count
                    THROW Error{"GROUP BY ordinal is outside the SELECT list"}
                ENDIF
                RETURN selectCtx:SelectList[ordinal-1]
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
        group AS SqlAggregateGroup, aggregates AS List<SqlAggregateExpressionContext>, ;
        groupExpressions AS IList<SqlExpressionContext>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS USUAL
        IF group:InputCount == 0
            RETURN NIL
        ENDIF
        IF expression IS SqlAggregateExpressionContext VAR aggregate
            RETURN AggregateValue(aggregate, group)
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR scalarSubquery .AND. scalarSubquery:IsScalar()
            IF subqueryResults != NULL
                RETURN subqueryResults:GetRequired(scalarSubquery, "Scalar"):Value
            ENDIF
            RETURN scalarSubquery:Value
        ENDIF
        VAR expressionFacts := SqlExpressionAnalysis.Analyze(expression)
        IF !expressionFacts:ContainsSubquery
            FOR LOCAL i := 0 AS INT TO groupExpressions:Count - 1
                IF expression:ToResolvedString(selectCtx:TableAliases):Equals( ;
                   groupExpressions[i]:ToResolvedString(selectCtx:TableAliases), StringComparison.OrdinalIgnoreCase)
                    RETURN group:KeyValues[i+1]
                ENDIF
            NEXT
        ENDIF
        IF expressionFacts:ContainsNullSensitiveOperation .OR. expressionFacts:ContainsSubquery
            LOCAL groupedExpressionResolver AS Func<SqlExpressionContext,STRING>
            groupedExpressionResolver := { groupedExpression => ;
                GroupExpressionValue(groupedExpression, selectCtx, group, aggregates, groupExpressions, subqueryResults) }
            VAR evaluationContext := SqlExpressionEvaluationContext{selectCtx:TableAliases, groupedExpressionResolver, subqueryResults}
            VAR evaluator := SqlExpressionExecutor.CompileValue(expression, evaluationContext)
            RETURN evaluator:Value()
        ENDIF
        VAR source := GroupExpressionValue(expression, selectCtx, group, aggregates, groupExpressions, subqueryResults)
        VAR groupEvalBlock := MCompile(source)
        IF groupEvalBlock == NULL
            THROW Error{"Could not compile grouped expression: " + source}
        ENDIF
        RETURN groupEvalBlock:Eval()

    PRIVATE STATIC METHOD UpdateGroup(group AS SqlAggregateGroup, aggregates AS List<SqlAggregateExpressionContext>, ;
        aggregateCodeBlocks AS Dictionary<SqlAggregateExpressionContext,SqlExpressionPlan>) AS VOID
        group:InputCount++
        FOREACH VAR aggregate IN aggregates
            LOCAL value AS USUAL
            IF aggregate:IsStar
                value := NIL
            ELSE
                value := aggregateCodeBlocks[aggregate]:Value()
            ENDIF
            UpdateAggregate(group:States[aggregate], value, aggregate:IsStar)
        NEXT
        RETURN

    PRIVATE STATIC METHOD PositionAggregateGroupSources(selectCtx AS FoxSelectContext, group AS SqlAggregateGroup) AS VOID
        IF group:SourceRecordNumbers == NULL .OR. group:SourceRecordNumbers:Length != selectCtx:TableList:Count
            RETURN
        ENDIF
        FOR LOCAL sourceIndex := 0 AS INT TO selectCtx:TableList:Count - 1
            DbGoto(group:SourceRecordNumbers[sourceIndex+1], selectCtx:TableList[sourceIndex])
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
            IF resolvedGroupItem IS SqlNameExpressionContext VAR groupField
                LOCAL sourceTable := groupField:Table AS STRING
                IF !String.IsNullOrEmpty(sourceTable)
                    selectCtx:TableAliases:TryGetValue(sourceTable, OUT sourceTable)
                ELSE
                    FOREACH VAR tableAlias IN selectCtx:TableAliases
                        VAR candidateTable := tableAlias:Value
                        VAR fieldPosition := (candidateTable)->FieldPos(groupField:Name)
                        IF fieldPosition > 0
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
            ENDIF
            context:GroupExpressions:Add(resolvedGroupItem)
            VAR groupCodeBlock := SqlExpressionExecutor.CompileValue( ;
                resolvedGroupItem, evaluationContext)
            context:GroupCodeBlocks:Add(groupCodeBlock)
        NEXT

        FOREACH VAR aggregate IN aggregates
            IF aggregate:FunctionToken:Type != XTokenType.COUNT .AND. aggregate:FunctionToken:Type != XTokenType.CNT .AND. ;
               aggregate:FunctionToken:Type != XTokenType.SUM .AND. aggregate:FunctionToken:Type != XTokenType.AVG .AND. ;
               aggregate:FunctionToken:Type != XTokenType.MIN .AND. aggregate:FunctionToken:Type != XTokenType.MAX
                THROW Error{"Unsupported aggregate function: " + aggregate:FunctionToken:Text}
            ENDIF
            IF !aggregate:IsStar
                VAR argumentCodeBlock := SqlExpressionExecutor.CompileValue( ;
                    aggregate:Argument, evaluationContext)
                context:AggregateCodeBlocks[aggregate] := argumentCodeBlock
            ELSEIF aggregate:FunctionToken:Type != XTokenType.COUNT .AND. ;
                   aggregate:FunctionToken:Type != XTokenType.CNT
                THROW Error{"Only COUNT(*) is supported with '*'"}
            ENDIF
        NEXT

        IF context:GroupExpressions:Count == 0
            VAR emptyGroup := SqlAggregateGroup{USUAL[]{0}, context:Aggregates, 0}
            context:GroupsByKey[emptyGroup:KeyValues] := emptyGroup
            context:Groups:Add(emptyGroup)
        ENDIF
        RETURN context

    PRIVATE STATIC METHOD AccumulateSelectAggregationRow(context AS SqlSelectAggregationContext, ;
        tableNames AS ARRAY) AS VOID
        LOCAL keyValues := USUAL[]{context:GroupCodeBlocks:Count} AS USUAL[]
        FOR LOCAL keyIndex := 1 AS INT TO context:GroupCodeBlocks:Count
            keyValues[keyIndex] := context:GroupCodeBlocks[keyIndex-1]:Value()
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
        UpdateGroup(group, context:Aggregates, context:AggregateCodeBlocks)
        RETURN

    PRIVATE STATIC METHOD ProjectSelectAggregationRows(context AS SqlSelectAggregationContext, ;
        selectCtx AS FoxSelectContext, scalarMemos AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) ;
        AS List<SqlSelectResultRow>
        VAR resultRows := List<SqlSelectResultRow>{}
        FOREACH VAR group IN context:Groups
            IF selectCtx:HavingClause != NULL
                VAR havingValue := EvaluateGroupedExpression(selectCtx:HavingClause, selectCtx, group, ;
                    context:Aggregates, context:GroupExpressions, subqueryResults)
                IF havingValue:IsNull .OR. !(LOGIC)havingValue
                    LOOP
                ENDIF
            ENDIF

            LOCAL resultValues := USUAL[]{selectCtx:SelectList:Count} AS USUAL[]
            FOR LOCAL selectIndex := 0 AS INT TO selectCtx:SelectList:Count - 1
                IF HasCorrelatedProjectionSubquery(selectCtx:SelectList[selectIndex])
                    PositionAggregateGroupSources(selectCtx, group)
                    PrepareSubqueryExpression(selectCtx:SelectList[selectIndex], ;
                        selectCtx:TableAliases, SqlSubqueryPreparationMode.RefreshCorrelated, scalarMemos, subqueryResults)
                ENDIF
                resultValues[selectIndex+1] := EvaluateGroupedExpression( ;
                    selectCtx:SelectList[selectIndex], selectCtx, group, ;
                    context:Aggregates, context:GroupExpressions, subqueryResults)
            NEXT

            LOCAL sortValues := USUAL[]{selectCtx:OrderByClause:Count} AS USUAL[]
            FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
                sortValues[orderIndex+1] := EvaluateGroupedExpression( ;
                    selectCtx:OrderByClause[orderIndex]:Expression, selectCtx, group, ;
                    context:Aggregates, context:GroupExpressions, subqueryResults)
            NEXT
            resultRows:Add(SqlSelectResultRow{resultValues, sortValues, group:Sequence})
        NEXT
        RETURN resultRows


END CLASS

END NAMESPACE
