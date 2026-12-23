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
            VAR plan := context:GroupCodeBlocks[keyIndex - 1]
            VAR value := plan:Value()
            IF plan:CastField != NULL
                value := SqlSelectProjection.ConvertValue(value, SqlSelectProjection.NumericConversion(plan:Source, plan:CastField))
            ENDIF
            keyValues[keyIndex] := value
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
        // Accumulation is complete. Only the ordered group list is needed for projection.
        context:GroupsByKey := NULL
        context:LookupKey := NULL
        LOCAL selectCount := selectCtx:SelectList:Count AS INT
        LOCAL orderCount := selectCtx:OrderByClause:Count AS INT
        VAR groupScope := state:GroupScope
        VAR havingPlan := state:HavingCodeBlock
        VAR projections := state:OutputPlan:Projections
        VAR orderOrdinals := state:OutputPlan:OrderProjectionIndices
        VAR orderPlans := state:OutputPlan:OrderCodeBlocks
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
                IF state:HavingNeedsSubqueryRefresh
                    RefreshGroupSubquery(state, group, selectCtx:HavingClause)
                ENDIF
                IF !MatchesPredicate(havingPlan)
                    LOOP
                ENDIF
            ENDIF

            VAR resultValues := spare?:Values ?? USUAL[]{selectCount}
            FOR LOCAL selectIndex := 0 AS INT TO selectCount - 1
                IF projections[selectIndex]:HasCorrelatedSubquery
                    RefreshGroupSubquery(state, group, selectCtx:SelectList[selectIndex])
                ENDIF
                resultValues[selectIndex + 1] := projections[selectIndex]:Value()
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
                        IF state:OutputPlan:OrderNeedsSubqueryRefresh[orderIndex + 1]
                            RefreshGroupSubquery(state, group, selectCtx:OrderByClause[orderIndex]:Expression)
                        ENDIF
                        sortValues[orderIndex + 1] := orderPlans[orderIndex]:Value()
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
