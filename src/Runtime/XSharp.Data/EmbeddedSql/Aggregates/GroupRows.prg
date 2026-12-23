//
// Copyright (c) XSharp B.V. All Rights Reserved.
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
    PRIVATE STATIC METHOD AccumulateSelectAggregationRow(context AS SqlSelectAggregationContext, ;
        tableNames AS IList<STRING>, outerJoinState := NULL AS SqlOuterJoinRuntimeState) AS VOID
        IF context:LookupKey == NULL
            AccumulateGroupRow(context:Groups[0], context, tableNames, outerJoinState)
            RETURN
        ENDIF
        VAR keyValues := context:LookupKey
        FOR LOCAL keyIndex := 1 AS INT TO context:GroupCodeBlocks:Count
            keyValues[keyIndex] := context:GroupCodeBlocks[keyIndex - 1]:Value()
        NEXT
        AccumulateGroupRow(context:GetGroup(keyValues), context, tableNames, outerJoinState)
        RETURN

    PRIVATE STATIC METHOD AccumulateGroupRow(group AS SqlAggregateGroup, context AS SqlSelectAggregationContext, ;
        tableNames AS IList<STRING>, outerJoinState AS SqlOuterJoinRuntimeState) AS VOID
        IF context:NeedsSourcePositions .AND. group:InputCount == 0
            LOCAL tableCount := tableNames:Count AS INT
            group:SourceRecordNumbers := LONG[]{tableCount}
            FOR LOCAL sourceIndex := 1 AS INT TO tableCount
                VAR tableName := tableNames[(INT)sourceIndex - 1]
                IF outerJoinState != NULL .AND. outerJoinState:IsNullExtended(tableName)
                    group:SourceRecordNumbers[sourceIndex] := 0
                ELSE
                    group:SourceRecordNumbers[sourceIndex] := (LONG)context:SourceRdds[sourceIndex]:RecNo
                ENDIF
            NEXT
        ENDIF
        group:AddRow(context)
        RETURN

    PRIVATE STATIC METHOD ProjectSelectAggregationRows(state AS SqlSelectExecutionState) AS List<SqlSelectResultRow>
        VAR context := state:AggregationContext
        VAR selectCtx := state:SelectContext
        VAR topRows := state:OutputPlan:TopRows
        VAR subqueryResults := state:SubqueryResults
        // Accumulation is complete. Only the ordered group list is needed for projection.
        context:GroupsByKey := NULL
        context:LookupKey := NULL
        LOCAL selectCount := selectCtx:SelectList:Count AS INT
        LOCAL orderCount := selectCtx:OrderByClause:Count AS INT
        VAR nullExtendedTables := state:OuterJoinState?:NullExtendedTables ?? state:ChildCorrelationScope:NullExtendedTables
        VAR effectiveAliases := state:ChildCorrelationScope:AliasScope

        // Precompile HAVING, SELECT, and ORDER BY plans once per query using
        // group-key and aggregate-slot readers (zero per-group MCompile calls).
        VAR groupScope := SqlGroupEvaluationScope{selectCtx, context}
        VAR evalContext := SqlExpressionEvaluationContext{effectiveAliases, NULL, subqueryResults, groupScope, nullExtendedTables, TRUE}

        LOCAL havingPlan := NULL AS SqlExpressionPlan
        IF selectCtx:HavingClause != NULL
            havingPlan := SqlExpressionExecutor.CompilePredicate(selectCtx:HavingClause, evalContext)
        ENDIF

        VAR integerAverages := LOGIC[]{selectCount}
        LOCAL selectPlans := SqlExpressionPlan[]{selectCount} AS SqlExpressionPlan[]
        FOR LOCAL selectIndex := 0 AS INT TO selectCount - 1
            VAR selExpr := selectCtx:SelectList[selectIndex]
            IF SqlExpressionContext.Unwrap(selExpr) IS SqlAggregateExpressionContext VAR agg .AND. ;
                    agg:FunctionToken:Type == XTokenType.AVG .AND. SqlExpressionContext.Unwrap(agg:Argument) IS SqlNameExpressionContext
                VAR arg := InferScalarProjectionFieldDefinition(agg:Argument, effectiveAliases, selectCtx:DerivedTables, subqueryResults)
                integerAverages[selectIndex + 1] := arg != NULL .AND. arg:FieldType == DbFieldType.Integer
            ENDIF
            selectPlans[selectIndex + 1] := SqlExpressionExecutor.CompileValue(selExpr, evalContext)
        NEXT

        LOCAL orderOrdinals := INT[]{orderCount} AS INT[]
        LOCAL orderPlans := SqlExpressionPlan[]{orderCount} AS SqlExpressionPlan[]
        FOR LOCAL orderIndex := 0 AS INT TO orderCount - 1
            VAR orderExpr := selectCtx:OrderByClause[orderIndex]:Expression
            IF orderExpr IS SqlLiteralExpressionContext VAR literal .AND. ;
               literal:Token != NULL .AND. literal:Token:Type == XTokenType.NUMERIC_CONST .AND. ;
               Int32.TryParse(literal:Token:Text:Trim(), OUT VAR ord)
                IF ord < 1 .OR. ord > selectCount
                    THROW Error{"ORDER BY ordinal is outside the SELECT list"}
                ENDIF
                orderOrdinals[orderIndex + 1] := ord
            ELSE
                orderPlans[orderIndex + 1] := SqlExpressionExecutor.CompileValue(orderExpr, evalContext)
            ENDIF
        NEXT

        VAR shareSortValues := orderCount > 0 .AND. CanShareSortValues(orderOrdinals, selectCount)
        LOCAL implicitOrder := orderCount == 0 .AND. context:GroupExpressions:Count > 0 .AND. ;
            selectCtx:TopExpression == NULL .AND. String.IsNullOrEmpty(selectCtx:TopCount) .AND. SqlKeySemantics.IsMachineCollation() AS LOGIC
        LOCAL encoding := NULL AS Encoding
        IF implicitOrder
            encoding := RuntimeState.WinEncoding
        ENDIF
        VAR resultRows := List<SqlSelectResultRow>{IIF(topRows == NULL .AND. havingPlan == NULL, context:Groups:Count, 0)}
        LOCAL spare := NULL AS SqlSelectResultRow
        FOR VAR index := 0 TO context:Groups:Count - 1
            VAR group := context:Groups[index]
            context:Groups[index] := NULL
            groupScope:CurrentGroup := group

            IF havingPlan != NULL
                IF context:CorrelatedHaving
                    RefreshGroupSubquery(state, group, selectCtx:HavingClause)
                ENDIF
                IF havingPlan:Evaluate() != SqlTriState.True
                    LOOP
                ENDIF
            ENDIF

            VAR resultValues := spare?:Values ?? USUAL[]{selectCount}
            FOR LOCAL selectIndex := 0 AS INT TO selectCount - 1
                IF context:CorrelatedSelect[selectIndex + 1]
                    RefreshGroupSubquery(state, group, selectCtx:SelectList[selectIndex])
                ENDIF
                VAR projected := selectPlans[selectIndex + 1]:Value()
                IF integerAverages[selectIndex + 1] .AND. projected:IsNumeric
                    projected := Math.Truncate((REAL8)projected)
                ENDIF
                resultValues[selectIndex + 1] := projected
            NEXT

            LOCAL sortValues := NULL AS USUAL[]
            IF shareSortValues
                sortValues := resultValues
            ELSEIF orderCount > 0
                sortValues := spare?:SortValues ?? USUAL[]{orderCount}
                FOR LOCAL orderIndex := 0 AS INT TO orderCount - 1
                    IF orderOrdinals[orderIndex + 1] > 0
                        sortValues[orderIndex + 1] := resultValues[orderOrdinals[orderIndex + 1]]
                    ELSE
                        IF context:CorrelatedOrder[orderIndex + 1]
                            RefreshGroupSubquery(state, group, selectCtx:OrderByClause[orderIndex]:Expression)
                        ENDIF
                        sortValues[orderIndex + 1] := orderPlans[orderIndex + 1]:Value()
                    ENDIF
                NEXT
            ELSEIF implicitOrder
                sortValues := BuildMachineGroupSortKeys(group:KeyValues, encoding)
            ENDIF
            VAR projectedRow := spare
            IF projectedRow == NULL
                projectedRow := SqlSelectResultRow{resultValues, sortValues, group:Sequence}
            ELSE
                projectedRow:Sequence := group:Sequence
            ENDIF
            IF topRows != NULL
                spare := state:OutputPlan:Collect(projectedRow)
            ELSE
                resultRows:Add(projectedRow)
            ENDIF
        NEXT
        groupScope:CurrentGroup := NULL
        context:Groups := NULL
        IF implicitOrder
            resultRows:Sort(SqlSelectResultRowComparer{NULL})
        ENDIF
        RETURN resultRows

    PRIVATE STATIC METHOD BuildMachineGroupSortKeys(groupKeys AS USUAL[], encoding AS Encoding) AS USUAL[]
        LOCAL sortKeys := NULL AS USUAL[]
        FOR LOCAL i := 1 AS INT TO groupKeys:Length
            VAR value := groupKeys[i]
            IF !value:IsNull .AND. (value:IsString .OR. UsualType(value) == __UsualType.Memo)
                sortKeys ??= (USUAL[])groupKeys:Clone()
                sortKeys[i] := __Binary{encoding:GetBytes(value:ToString():TrimEnd(c' '))}
            ENDIF
        NEXT
        RETURN sortKeys ?? groupKeys
END CLASS

END NAMESPACE
