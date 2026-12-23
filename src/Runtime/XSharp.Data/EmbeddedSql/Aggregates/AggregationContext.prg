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

INTERNAL CLASS SqlSelectAggregationContext
    INTERNAL Aggregates AS List<SqlAggregateExpressionContext>
    INTERNAL AggregateIndexMap AS Dictionary<SqlAggregateExpressionContext, INT>
    INTERNAL AggregateEvaluators AS SqlExpressionPlan[]
    // Each input is zero for a row count, its own slot, or an earlier slot for the same field.
    INTERNAL AggregateInputs AS INT[]
    INTERNAL InputValues AS USUAL[]
    INTERNAL CurrencyAggregates AS LOGIC[]
    INTERNAL GroupExpressions AS List<SqlExpressionContext>
    INTERNAL ResolvedGroupExpressions AS STRING[]
    INTERNAL GroupCodeBlocks AS List<SqlExpressionPlan>
    INTERNAL LookupKey AS USUAL[]
    INTERNAL GroupsByKey AS Dictionary<USUAL[],SqlAggregateGroup>
    INTERNAL Groups AS List<SqlAggregateGroup>
    INTERNAL SourceRdds AS IRdd[]
    INTERNAL CorrelatedSelect AS LOGIC[]
    INTERNAL CorrelatedOrder AS LOGIC[]
    INTERNAL CorrelatedHaving AS LOGIC
    INTERNAL NeedsSourcePositions AS LOGIC
    INTERNAL GroupedCountOnly AS LOGIC
    INTERNAL HasCount AS LOGIC
    INTERNAL PROPERTY CountOnly AS LOGIC GET SELF:HasCount .AND. SELF:Endpoints == NULL
    INTERNAL PROPERTY CanReadDirect AS LOGIC GET SELF:HasCount .OR. SELF:Endpoints != NULL
    INTERNAL RangeCount := -1 AS LONG
    INTERNAL RangeRecords AS LONG
    INTERNAL Endpoints AS List<SqlAggregateEndpoints>
    INTERNAL PROPERTY MinMaxField AS RddFieldInfo GET IIF(SELF:Endpoints?:Count == 1, SELF:Endpoints[0]:Field, NULL)
    INTERNAL IndexRange AS SqlRangeBounds
    INTERNAL ProbeAliases AS SqlAliasScope
    INTERNAL OrderedProbe AS SqlOrderedProbe
    INTERNAL ExactBitmap AS RecordBitmap

    INTERNAL CONSTRUCTOR(aggregates AS List<SqlAggregateExpressionContext>)
        SELF:Aggregates := aggregates
        SELF:CurrencyAggregates := LOGIC[]{aggregates:Count}
        SELF:AggregateIndexMap := Dictionary<SqlAggregateExpressionContext, INT>{}
        SELF:AggregateEvaluators := SqlExpressionPlan[]{aggregates:Count}
        SELF:AggregateInputs := INT[]{aggregates:Count}
        FOR LOCAL i := 0 AS INT TO aggregates:Count - 1
            SELF:AggregateIndexMap[aggregates[i]] := i + 1
        NEXT
        SELF:GroupExpressions := List<SqlExpressionContext>{}
        SELF:ResolvedGroupExpressions := STRING[]{0}
        SELF:GroupCodeBlocks := List<SqlExpressionPlan>{}
        SELF:GroupsByKey := Dictionary<USUAL[],SqlAggregateGroup>{SqlEqualityKeyComparer{}}
        SELF:Groups := List<SqlAggregateGroup>{}
        RETURN

    INTERNAL METHOD SetInput(slot AS INT, evaluator AS SqlExpressionPlan) AS VOID
        SELF:AggregateInputs[slot] := slot
        SELF:AggregateEvaluators[slot] := evaluator
        RETURN

    // Keep every expression in the slot map. SUM and AVG already count non-NULL inputs.
    INTERNAL METHOD ShareFieldInputs() AS VOID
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
                   (fields[i]:FieldPosition != fields[j]:FieldPosition .OR. !Object.ReferenceEquals(fields[i]:FieldRdd, fields[j]:FieldRdd)))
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
                       !SqlKeySemantics.IsNumeric(fields[i]:FieldRdd:GetField((INT)fields[i]:FieldPosition)?:FieldTypeStr)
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
                SELF:InputValues ??= USUAL[]{fields:Length}
            ENDIF
        NEXT
        IF used < fields:Length
            SELF:Aggregates:RemoveRange(used, fields:Length - used)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.SharedAggregateStates, fields:Length - used)
        ENDIF
        RETURN

    INTERNAL METHOD TryMatchExpression(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, groupIndex OUT INT) AS LOGIC
        groupIndex := -1
        IF SELF:GroupExpressions:Count == 0
            RETURN FALSE
        ENDIF
        VAR resolved := expression:ToResolvedString(tableAliases)
        FOR LOCAL i := 0 AS INT TO SELF:GroupExpressions:Count - 1
            IF resolved:Equals(SELF:ResolvedGroupExpressions[i + 1], StringComparison.OrdinalIgnoreCase)
                groupIndex := i
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL METHOD GetGroup(keyValues AS USUAL[]) AS SqlAggregateGroup
        IF !SELF:GroupsByKey:TryGetValue(keyValues, OUT VAR group)
            // A correlated scan owns its scratch buffer. GROUP BY can transfer its key instead.
            IF SELF:LookupKey == NULL
                keyValues := (USUAL[])keyValues:Clone()
            ELSE
                SELF:LookupKey := USUAL[]{keyValues:Length}
            ENDIF
            group := SqlAggregateGroup{keyValues, SELF:Aggregates, SELF:CurrencyAggregates, ;
                (LONG)SELF:Groups:Count, SELF:GroupedCountOnly}
            SELF:GroupsByKey:Add(keyValues, group)
            SELF:Groups:Add(group)
        ENDIF
        RETURN group
END CLASS

END NAMESPACE
