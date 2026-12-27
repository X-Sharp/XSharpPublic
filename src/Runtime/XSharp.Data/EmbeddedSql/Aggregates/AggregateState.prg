//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

// The common singleton case needs only the first non-NULL operand. Allocate
// a set only when a second, unequal value is actually seen.
INTERNAL SEALED CLASS SqlAggregateDistinct
    INTERNAL First AS USUAL
    INTERNAL Id AS INT
    PRIVATE INITONLY _comparer := SqlEqualityValueComparer.Instance AS SqlEqualityValueComparer
    PRIVATE _values AS HashSet<USUAL>

    INTERNAL METHOD Add(item AS USUAL, groups AS SqlGroupRows) AS LOGIC
        IF SELF:_values != NULL
            RETURN SELF:_values:Add(item)
        ELSEIF SELF:Id != 0
            RETURN groups:Distinct:Add(SELF:Id, item)
        ELSEIF SqlExpressionPlan.IsUnknown(SELF:First)
            SELF:First := item
            RETURN TRUE
        ELSEIF SELF:_comparer:Equals(SELF:First, item)
            RETURN FALSE
        ENDIF
        IF SqlTemporaryStorage.HashStorage != NULL
            groups:Distinct ??= SqlGroupedSet{SELF:_comparer}
            SELF:Id := ++groups:Distinct:NextId
            groups:Distinct:Add(SELF:Id, SELF:First)
            RETURN groups:Distinct:Add(SELF:Id, item)
        ENDIF
        SELF:_values := HashSet<USUAL>{SELF:_comparer}
        SELF:_values:Add(SELF:First)
        RETURN SELF:_values:Add(item)
END CLASS

INTERNAL CLASS SqlAggregateState
    PUBLIC PROPERTY FunctionType AS XTokenType AUTO
    PUBLIC PROPERTY IsDistinct AS LOGIC AUTO
    INTERNAL DistinctValues AS SqlAggregateDistinct
    PUBLIC PROPERTY Count AS LONG AUTO
    PUBLIC PROPERTY NumericTotal AS FLOAT AUTO
    INTERNAL CurrencyTotal AS System.Decimal
    INTERNAL INITONLY IsCurrency AS LOGIC
    PRIVATE INITONLY _dialect AS SqlDialectEvaluator
    PUBLIC PROPERTY Value AS USUAL AUTO
    PUBLIC PROPERTY HasValue AS LOGIC AUTO

    INTERNAL STATIC METHOD IsCount(kind AS XTokenType) AS LOGIC
        RETURN kind == XTokenType.COUNT .OR. kind == XTokenType.CNT

    INTERNAL STATIC METHOD IsTotal(kind AS XTokenType) AS LOGIC
        RETURN kind == XTokenType.SUM .OR. kind == XTokenType.AVG

    INTERNAL STATIC METHOD NumericOperandError(kind AS XTokenType) AS Error
        RETURN SqlErrors.Create(SqlErrorCode.NonNumericAggregate, i"{kind} requires a numeric expression")

    INTERNAL STATIC METHOD IsSupported(kind AS XTokenType) AS LOGIC
        RETURN IsCount(kind) .OR. IsTotal(kind) .OR. kind == XTokenType.MIN .OR. kind == XTokenType.MAX

    INTERNAL CONSTRUCTOR(functionType AS XTokenType, isDistinct := FALSE AS LOGIC, isCurrency := FALSE AS LOGIC)
        SELF:FunctionType := functionType
        IF functionType == XTokenType.MIN .OR. functionType == XTokenType.MAX
            SELF:_dialect := SqlDialectEvaluator.Current
        ENDIF
        SELF:IsDistinct := isDistinct
        IF isDistinct
            SELF:DistinctValues := SqlAggregateDistinct{}
        ENDIF
        SELF:Count := 0
        SELF:NumericTotal := 0
        SELF:IsCurrency := isCurrency
        SELF:HasValue := FALSE
        RETURN

    INTERNAL METHOD Add(value AS USUAL, isStar AS LOGIC, groups AS SqlGroupRows) AS VOID
        IF IsCount(SELF:FunctionType)
            IF isStar
                SELF:Count++
            ELSEIF !IsNil(value) .AND. !value:IsNull
                IF !SELF:IsDistinct .OR. SELF:DistinctValues:Add(value, groups)
                    SELF:Count++
                ENDIF
            ENDIF
            RETURN
        ENDIF
        IF IsNil(value) .OR. value:IsNull
            RETURN
        ENDIF
        IF SELF:IsDistinct .AND. !SELF:DistinctValues:Add(value, groups)
            RETURN
        ENDIF
        IF IsTotal(SELF:FunctionType)
            // Wrapped totals and HAVING can expose a single non-numeric input.
            // Combining a second value requires a numeric operand.
            IF SELF:HasValue .OR. (SELF:Count != 0 .AND. !value:IsNumeric)
                THROW SqlErrors.Create(SqlErrorCode.OperatorOperandMismatch, "Operator/operand type mismatch")
            ENDIF
            IF value:IsNumeric
                IF SELF:IsCurrency
                    SELF:CurrencyTotal += SqlCurrency.Operand(value)
                    IF !SqlCurrency.InRange(SELF:CurrencyTotal)
                        THROW SqlCurrency.OutOfRange()
                    ENDIF
                ELSE
                    SELF:NumericTotal += (FLOAT)value
                ENDIF
                SELF:Count++
            ELSE
                SELF:HasValue := TRUE
                SELF:Value := value
            ENDIF
            RETURN
        ENDIF
        IF !SELF:HasValue
            SELF:Value := value
            SELF:HasValue := TRUE
            RETURN
        ENDIF
        VAR comparison := SELF:_dialect:CompareAggregate(value, SELF:Value)
        IF (SELF:FunctionType == XTokenType.MIN .AND. comparison < 0) .OR. ;
           (SELF:FunctionType == XTokenType.MAX .AND. comparison > 0)
            SELF:Value := value
        ENDIF
        SELF:Count++
        RETURN

    INTERNAL METHOD Result(hasInputRows AS LOGIC, kind AS XTokenType) AS USUAL
        IF SELF:HasValue .AND. IsTotal(kind)
            RETURN SELF:Value
        ENDIF
        SWITCH kind
        CASE XTokenType.COUNT
        CASE XTokenType.CNT
            RETURN SELF:Count
        CASE XTokenType.SUM
            IF !hasInputRows .OR. SELF:Count == 0
                RETURN SqlValue.NullValue
            ENDIF
            IF SELF:IsCurrency
                RETURN (CURRENCY)SELF:CurrencyTotal
            ENDIF
            RETURN SELF:NumericTotal
        CASE XTokenType.AVG
            IF !hasInputRows .OR. SELF:Count == 0
                RETURN SqlValue.NullValue
            ENDIF
            IF SELF:IsCurrency
                RETURN (CURRENCY)Math.Round(SELF:CurrencyTotal / SELF:Count, 4, MidpointRounding.AwayFromZero)
            ENDIF
            RETURN SELF:NumericTotal / SELF:Count
        CASE XTokenType.MIN
        CASE XTokenType.MAX
            IF !hasInputRows .OR. !SELF:HasValue
                RETURN SqlValue.NullValue
            ENDIF
            RETURN SELF:Value
        OTHERWISE
            THROW Error{"Unsupported aggregate function: " + kind:ToString()}
        END SWITCH
END CLASS

INTERNAL CLASS SqlAggregateGroup
    PUBLIC PROPERTY KeyValues AS USUAL[] AUTO
    PUBLIC PROPERTY States AS SqlAggregateState[] AUTO
    PUBLIC PROPERTY Sequence AS LONG AUTO
    PUBLIC PROPERTY InputCount AS LONG AUTO
    INTERNAL CountRowsOnly AS LOGIC
    PUBLIC PROPERTY SourceRecordNumbers AS LONG[] AUTO

    INTERNAL CONSTRUCTOR(keyValues AS USUAL[], aggregates AS IList<SqlAggregateExpressionContext>, ;
        currencyAggregates AS LOGIC[], sequence AS LONG, countRowsOnly := FALSE AS LOGIC)
        SELF:KeyValues := keyValues
        SELF:Sequence := sequence
        SELF:InputCount := 0
        IF countRowsOnly
            SELF:CountRowsOnly := TRUE
            RETURN
        ENDIF
        SELF:States := SqlAggregateState[]{aggregates:Count}
        FOR LOCAL i := 0 AS INT TO aggregates:Count - 1
            SELF:States[i + 1] := SqlAggregateState{aggregates[i]:FunctionToken:Type, aggregates[i]:IsDistinct, currencyAggregates[i + 1]}
        NEXT
        RETURN

    INTERNAL METHOD AddRow(context AS SqlSelectAggregationContext) AS VOID
        SELF:InputCount++
        IF SELF:CountRowsOnly
            IF context:Groups:Spilled
                context:Groups[SELF:Sequence] := SELF
            ENDIF
            RETURN
        ENDIF
        VAR evaluators := context:AggregateEvaluators
        VAR inputs := context:AggregateInputs
        VAR values := context:InputValues
        VAR states := SELF:States
        FOR LOCAL i := 1 AS INT TO states:Length
            VAR input := inputs[i]
            LOCAL value := NIL AS USUAL
            IF input == i
                value := evaluators[i]:Value()
                IF values != NULL
                    values[i] := value
                ENDIF
            ELSEIF input > 0
                value := values[input]
            ENDIF
            states[i]:Add(value, input == 0, context:Groups)
        NEXT
        IF context:Groups:Spilled
            context:Groups[SELF:Sequence] := SELF
        ENDIF
        RETURN

    INTERNAL METHOD Value(slotIndex AS INT, kind AS XTokenType) AS USUAL
        IF SELF:CountRowsOnly
            RETURN SELF:InputCount
        ENDIF
        RETURN SELF:States[slotIndex]:Result(SELF:InputCount > 0, kind)
END CLASS

END NAMESPACE
