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
    PRIVATE STATIC METHOD ProjectSelectAggregationRows(state AS SqlSelectExecutionState) AS SqlResultRows
        VAR context := state:AggregationContext
        VAR selectCtx := state:SelectContext
        VAR topRows := state:OutputPlan:Collector:TopRows
        context:Store:FinishGrouping()
        LOCAL selectCount := selectCtx:SelectList:Count AS INT
        LOCAL orderCount := selectCtx:OrderByClause:Count AS INT
        VAR groupScope := state:GroupScope
        VAR havingPlan := state:HavingCodeBlock
        VAR projections := state:OutputPlan:Projections
        // VFP checks the grouped column before HAVING removes the row.
        // Keep callbacks and subqueries on the accepted-row path.
        VAR rejectedChecks := IIF(havingPlan == NULL, NULL, projections:FindAll({ p => ;
            p:Binding:CheckValues .AND. SqlExpressionSafety.IsStableForReuse(p:Expression, FALSE) }))
        LOCAL implicitOrder := orderCount == 0 .AND. context:Grouping:GroupExpressions:Count > 0 .AND. ;
            selectCtx:TopExpression == NULL .AND. String.IsNullOrEmpty(selectCtx:TopCount) .AND. SqlKeySemantics.IsMachineCollation() AS LOGIC
        LOCAL encoding := NULL AS Encoding
        IF implicitOrder
            encoding := RuntimeState.WinEncoding
        ENDIF
        VAR resultRows := SqlResultRows{context:Store:Rows:Count > 1, IIF(topRows == NULL .AND. havingPlan == NULL, context:Store:Rows:Count, 0)}
        LOCAL spare := NULL AS SqlSelectResultRow
        FOR VAR index := 0 TO context:Store:Rows:Count - 1
            VAR group := context:Store:Rows:Take(index)
            groupScope:CurrentGroup := group

            IF havingPlan != NULL .AND. !SqlRowQualification.MatchesPredicate(havingPlan)
                FOREACH VAR projection IN rejectedChecks
                    projection:Value()
                NEXT
                LOOP
            ENDIF

            VAR resultValues := spare?:Values ?? USUAL[]{selectCount}
            state:OutputPlan:Project(state, NULL, resultValues)
            VAR sortValues := state:OutputPlan:SortKeys(state, NULL, resultValues, spare)
            IF implicitOrder
                sortValues := BuildMachineGroupSortKeys(group:KeyValues, encoding)
            ENDIF
            VAR projectedRow := spare
            IF projectedRow == NULL
                projectedRow := SqlSelectResultRow{resultValues, sortValues, group:Sequence}
            ELSE
                projectedRow:Sequence := group:Sequence
            ENDIF
            IF topRows != NULL
                spare := state:OutputPlan:Collector:Collect(projectedRow)
            ELSE
                resultRows:Add(projectedRow)
            ENDIF
        NEXT
        groupScope:CurrentGroup := NULL
        context:Store:Rows:Dispose()
        context:Store:Rows := NULL
        IF implicitOrder
            resultRows:Order(SqlSelectResultRowComparer{NULL})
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
