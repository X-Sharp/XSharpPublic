//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlTemporaryOrder
    // Restrict projection to the TOP prefix and its ties. The output plan retains
    // responsibility for final ordering, schema and destination handling.
    INTERNAL STATIC METHOD Prepare(state AS SqlSelectExecutionState, aliases AS SqlAliasScope) AS ISqlSelectRowSource
        VAR output := state:OutputPlan
        VAR query := state:SelectContext
        IF state:TableNames:Count != 1 .OR. aliases:Parent != NULL .OR. output:IsDistinct .OR. ;
           state:AggregateMode .OR. state:HasRowHaving .OR. output:TopPercent .OR. output:MaxRecords <= 0 .OR. ;
           state:ChildCorrelationScope:HasVolatileExpressions .OR. SetDeleted() .OR. state:AccessPlan:RequiresWhereEvaluation .OR. ;
           (query:WhereClause != NULL .AND. state:AccessPlan:ExactBitmap == NULL)
            RETURN NULL
        ENDIF
        VAR rdd := SqlWorkarea.TryGetRdd(state:TableNames[0])
        IF !SqlSourceStability.CanIndexFields(rdd) .OR. ;
           output:MaxRecords > (rdd:RecCount >> 3) .OR. !SqlOrderedAccess.ResolveOrderedProjections(output:Projections, aliases)
            RETURN NULL
        ENDIF
        VAR count := query:OrderByClause:Count
        IF count > output:Projections:Count
            RETURN NULL
        ENDIF
        VAR plans := List<SqlExpressionPlan>{count}
        VAR keys := STRING[]{count}
        VAR descending := LOGIC[]{count}
        FOR VAR i := 1 TO count
            VAR item := query:OrderByClause[i - 1]
            VAR ordinal := output:OrderProjectionIndices[i]
            VAR expr := IIF(ordinal > 0, output:Projections[ordinal - 1]:Expression, item:Expression)
            IF SqlExpressionSafety.SafeOperandType(expr, aliases, SqlPredicateUse.Candidate) == NULL
                RETURN NULL
            ENDIF
            keys[i] := expr:ToResolvedString(aliases)
            descending[i] := item:Descending
            plans:Add(IIF(ordinal > 0, output:Projections[ordinal - 1]:Evaluator, output:OrderCodeBlocks[i - 1]))
        NEXT
        VAR index := state:ChildCorrelationScope:TemporaryIndexes:AcquireRecords(rdd, NULL, keys, plans, ;
            output:Projections:Count - count, descending)
        IF index == NULL
            RETURN NULL
        ENDIF
        VAR bitmap := state:AccessPlan:ExactBitmap
        VAR limit := output:MaxRecords
        IF bitmap != NULL
            VAR found := 0
            limit := 0
            DO WHILE limit < index:Count .AND. found < output:MaxRecords
                limit++
                IF bitmap:GetMatchState(index:SlotAt(limit)) == RecordBitmap.RecordMatchState.Match
                    found++
                ENDIF
            ENDDO
        ENDIF
        limit := index:TopWithTies(limit)
        IF limit > index:MatchLimit
            RETURN NULL
        ENDIF
        VAR rows := List<LONG>{}
        index:Collect(1, limit + 1, rows)
        IF bitmap != NULL
            rows:RemoveAll({ rec => bitmap:GetMatchState(rec) != RecordBitmap.RecordMatchState.Match })
        ENDIF
        SqlOptimizationDiagnostics.RecordProbe()
        RETURN SqlSelectScanRows{state:TableNames, NULL, NULL, rows}
END CLASS

END NAMESPACE
