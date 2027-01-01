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

INTERNAL STRUCTURE SqlAggregatePlan
    INTERNAL Aggregates AS List<SqlAggregateExpressionContext>
    INTERNAL AggregateIndexMap AS Dictionary<SqlAggregateExpressionContext, INT>
    INTERNAL AggregateEvaluators AS SqlExpressionPlan[]
    // Each input is zero for a row count, its own slot, or an earlier slot for the same field.
    INTERNAL AggregateInputs AS INT[]
    INTERNAL CurrencyAggregates AS LOGIC[]

    INTERNAL CONSTRUCTOR(aggregates AS List<SqlAggregateExpressionContext>)
        SELF:Aggregates := aggregates
        SELF:CurrencyAggregates := LOGIC[]{aggregates:Count}
        SELF:AggregateIndexMap := Dictionary<SqlAggregateExpressionContext, INT>{}
        SELF:AggregateEvaluators := SqlExpressionPlan[]{aggregates:Count}
        SELF:AggregateInputs := INT[]{aggregates:Count}
        FOR LOCAL i := 0 AS INT TO aggregates:Count - 1
            SELF:AggregateIndexMap[aggregates[i]] := i + 1
        NEXT

    INTERNAL METHOD SetInput(slot AS INT, evaluator AS SqlExpressionPlan) AS VOID
        SELF:AggregateInputs[slot] := slot
        SELF:AggregateEvaluators[slot] := evaluator
        RETURN

    // Keep every expression in the slot map. SUM and AVG already count non-NULL inputs.
    INTERNAL METHOD ShareFieldInputs() AS USUAL[]
        LOCAL values := NULL AS USUAL[]
        VAR fields := SELF:AggregateEvaluators
        VAR used := 0
        FOR VAR i := 1 TO fields:Length
            VAR item := SELF:Aggregates[i - 1]
            VAR kind := item:FunctionToken:Type
            VAR rowCount := SELF:AggregateInputs[i] == 0
            VAR input := IIF(rowCount, 0, used + 1)
            VAR slot := used + 1
            FOR VAR j := 1 TO used
                VAR previous := SELF:Aggregates[j - 1]
                IF rowCount != (SELF:AggregateInputs[j] == 0) .OR. (!rowCount .AND. ;
                   !fields[i]:Column:SameField(fields[j]:Column))
                    LOOP
                ENDIF
                input := SELF:AggregateInputs[j]
                IF item:IsDistinct != previous:IsDistinct
                    LOOP
                ENDIF
                VAR previousKind := previous:FunctionToken:Type
                IF kind != previousKind .AND. !(SqlAggregateState.IsCount(kind) .AND. SqlAggregateState.IsCount(previousKind))
                    // Never move a potentially overflowing total ahead of an intervening operation.
                    VAR promote := SqlAggregateState.IsCount(previousKind) .AND. j == used .AND. SqlAggregateState.IsTotal(kind)
                    VAR reuse := SqlAggregateState.IsTotal(previousKind) .AND. ;
                        (SqlAggregateState.IsTotal(kind) .OR. SqlAggregateState.IsCount(kind))
                    IF !(promote .OR. reuse) .OR. ;
                       !SqlKeySemantics.IsNumeric(fields[i]:Column:Field?:FieldTypeStr)
                        LOOP
                    ENDIF
                    IF promote
                        SELF:Aggregates[j - 1] := item
                        SELF:CurrencyAggregates[j] := SELF:CurrencyAggregates[i]
                    ENDIF
                ENDIF
                slot := j
                EXIT
            NEXT
            IF slot != i
                SELF:AggregateIndexMap[item] := slot
            ENDIF
            IF slot <= used
                LOOP
            ENDIF
            used++
            IF used != i
                SELF:Aggregates[used - 1] := item
                fields[used] := fields[i]
                SELF:CurrencyAggregates[used] := SELF:CurrencyAggregates[i]
            ENDIF
            SELF:AggregateInputs[used] := input
            IF input > 0 .AND. input < used
                values ??= USUAL[]{fields:Length}
            ENDIF
        NEXT
        IF used < fields:Length
            SELF:Aggregates:RemoveRange(used, fields:Length - used)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.SharedAggregateStates, fields:Length - used)
        ENDIF
        RETURN values
END STRUCTURE

INTERNAL STRUCTURE SqlGroupingPlan
    INTERNAL GroupExpressions AS List<SqlExpressionContext>
    INTERNAL GroupCodeBlocks AS List<SqlExpressionPlan>
    INTERNAL NeedsSourcePositions AS LOGIC
    INTERNAL GroupedCountOnly AS LOGIC

    INTERNAL METHOD TryMatchExpression(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, groupIndex OUT INT) AS LOGIC
        groupIndex := -1
        FOR LOCAL i := 0 AS INT TO SELF:GroupExpressions:Count - 1
            IF SqlGroupExpression.Matches(expression, SELF:GroupExpressions[i], tableAliases)
                groupIndex := i
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE
END STRUCTURE

INTERNAL STRUCTURE SqlDirectAggregatePlan
    INTERNAL HasCount AS LOGIC
    INTERNAL PROPERTY CountOnly AS LOGIC GET SELF:HasCount .AND. SELF:Endpoints == NULL
    INTERNAL PROPERTY CanReadDirect AS LOGIC GET SELF:HasCount .OR. SELF:Endpoints != NULL
    INTERNAL Endpoints AS List<SqlAggregateEndpoints>
    INTERNAL PROPERTY MinMaxField AS RddFieldInfo GET IIF(SELF:Endpoints?:Count == 1, SELF:Endpoints[0]:Field, NULL)
END STRUCTURE

END NAMESPACE
