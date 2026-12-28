//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL CLASS SqlExpressionPlan
    PRIVATE METHOD GetScalarValue() AS USUAL
        IF SELF:SubqueryResults != NULL
            VAR result := SELF:SubqueryResults:GetRequired(SELF:Subquery, "Scalar")
            IF result:Strategy:ScalarEvaluator != NULL
                RETURN result:Strategy:ScalarEvaluator:Evaluate()
            ENDIF
            RETURN result:Value
        ENDIF
        RETURN SELF:Subquery:Value

    PRIVATE METHOD GetExistsHasRows() AS LOGIC
        IF SELF:SubqueryResults != NULL
            VAR result := SELF:SubqueryResults:GetRequired(SELF:Subquery, "EXISTS")
            IF result:Strategy:ExistsEvaluator != NULL
                RETURN result:Strategy:ExistsEvaluator:HasRows()
            ENDIF
            RETURN result:HasRows
        ENDIF
        RETURN SELF:Subquery:HasRows

    INTERNAL METHOD Value() AS USUAL
        IF SELF:Kind == SqlExpressionPlanKind.FieldRef
            RETURN SELF:Column:Read()
        ELSEIF SELF:Kind == SqlExpressionPlanKind.GroupKey
            RETURN SELF:GroupScope:CurrentGroup:KeyValues[SELF:SlotIndex]
        ELSEIF SELF:Kind == SqlExpressionPlanKind.AggregateRef
            RETURN SELF:GroupScope:CurrentGroup:Value(SELF:SlotIndex, SELF:Op)
        ENDIF
        IF SELF:Subquery != NULL .AND. SELF:Subquery:IsScalar()
            VAR scalarValue := SELF:GetScalarValue()
            IF IsNil(scalarValue)
                RETURN SqlValue.NullValue
            ENDIF
            RETURN scalarValue
        ENDIF
        IF SELF:IsLiteral .AND. SELF:ValueBlock == NULL
            RETURN SELF:_literalValue
        ENDIF
        IF SELF:ValueBlock != NULL
            VAR result := SELF:ValueBlock:Eval()
            // Outside FoxPro the macro compiler returns NIL for database NULLs.
            IF IsNil(result) .AND. RuntimeState.Dialect != XSharpDialect.FoxPro
                result := SqlValue.NullValue
            ENDIF
            IF SELF:IsLiteral
                SELF:_literalValue := result
                SELF:ValueBlock := NULL
            ENDIF
            RETURN result
        ENDIF
        SWITCH SELF:Kind
        CASE SqlExpressionPlanKind.NullLiteral
            RETURN SqlValue.NullValue
        CASE SqlExpressionPlanKind.Compare
        CASE SqlExpressionPlanKind.InOp
        CASE SqlExpressionPlanKind.NotOp
        CASE SqlExpressionPlanKind.AndOp
        CASE SqlExpressionPlanKind.OrOp
        CASE SqlExpressionPlanKind.Exists
        CASE SqlExpressionPlanKind.Quantified
        CASE SqlExpressionPlanKind.LikeOp
        CASE SqlExpressionPlanKind.BetweenOp
        CASE SqlExpressionPlanKind.ContainsOp
            RETURN StateValue(SELF:Evaluate())
        CASE SqlExpressionPlanKind.IsNull
            LOCAL isNullVal := IsUnknown(SELF:Left:Value()) AS LOGIC
            RETURN IIF(SELF:Negated, !isNullVal, isNullVal)
        CASE SqlExpressionPlanKind.CastOp
            RETURN SqlCastConversion.Evaluate(SELF:Left:Value(), (SqlCastExpressionContext)SELF:Source, ;
                SELF:CastInput, SELF:CastField, SELF:ConstantArithmetic)
        CASE SqlExpressionPlanKind.FunctionCall
            RETURN SELF:EvaluateFunction()
        CASE SqlExpressionPlanKind.Arithmetic
        CASE SqlExpressionPlanKind.Prefix
            RETURN SELF:EvaluateMacroOperation()
        END SWITCH
        RETURN NIL

    INTERNAL STATIC METHOD IsUnknown(value AS USUAL) AS LOGIC
        RETURN SqlValue.IsUnknown(value)

    INTERNAL STATIC METHOD StateValue(state AS SqlTriState) AS USUAL
        IF state == SqlTriState.Unknown
            RETURN SqlValue.NullValue
        ENDIF
        RETURN state == SqlTriState.True

    // Validate the projected value even on an empty scan. Nested casts
    // remain subject to the evaluation order of their enclosing expression.
    INTERNAL METHOD ValidateProjection() AS VOID
        IF SELF:Kind == SqlExpressionPlanKind.CastOp .AND. SELF:CastInput != NULL
            SqlCastConversion.ValidateCastTypes(SELF:CastInput:TypeCode, SELF:CastField:TypeCode)
        ENDIF
        RETURN
END CLASS

END NAMESPACE
