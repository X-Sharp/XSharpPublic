//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlDialectMetadata
    PRIVATE STATIC INITONLY host := SqlDialectMetadata{} AS SqlDialectMetadata
    PRIVATE STATIC INITONLY fox := SqlVfpDialectMetadata{} AS SqlDialectMetadata

    INTERNAL STATIC PROPERTY Current AS SqlDialectMetadata GET IIF(RuntimeState.Dialect == XSharpDialect.FoxPro, fox, host)

    INTERNAL VIRTUAL METHOD ProjectionSamples(expression AS SqlExpressionContext, inference AS SqlFunctionInference) AS SqlProjectionSamples
        RETURN NULL

    INTERNAL VIRTUAL METHOD CharacterField(fn AS SqlFunctionCallExpressionContext, inference AS SqlFunctionInference) AS SqlFieldDefinition
        RETURN NULL

    INTERNAL VIRTUAL METHOD NumericResult(kind AS XTokenType, args AS IList<SqlExpressionContext>, ;
        inference AS SqlFunctionInference, integerResult OUT LOGIC) AS SqlFieldDefinition
        integerResult := FALSE
        RETURN NULL

    INTERNAL VIRTUAL METHOD NegatedField(operand AS SqlExpressionDefinition) AS SqlFieldDefinition
        RETURN NULL

    INTERNAL VIRTUAL METHOD NumericFunctionField(kind AS XTokenType, width AS INT, operand := NULL AS SqlFieldDefinition) AS SqlFieldDefinition
        RETURN SqlFunctionInference.Definition("N", width)

    INTERNAL VIRTUAL METHOD AggregateOperand(field AS SqlFieldDefinition) AS SqlFieldDefinition
        RETURN NULL

    INTERNAL VIRTUAL METHOD SubtractionSign(expression AS SqlBinaryExpressionContext) AS INT
        RETURN 1

    INTERNAL VIRTUAL METHOD ConditionalField(fn AS SqlFunctionCallExpressionContext, inference AS SqlFunctionInference, ;
        field AS SqlFieldDefinition, checkValues OUT LOGIC) AS SqlFieldDefinition
        checkValues := FALSE
        RETURN field

    INTERNAL VIRTUAL METHOD PreserveFloatScale(op AS XTokenType) AS LOGIC
        RETURN FALSE

    INTERNAL VIRTUAL METHOD ValidateArithmetic(op AS XTokenType, lhs AS SqlExpressionContext, rhs AS SqlExpressionContext, ;
        inference AS SqlFunctionInference) AS VOID
        RETURN

    INTERNAL VIRTUAL METHOD ArithmeticField(op AS XTokenType, leftExpr AS SqlExpressionContext, rightExpr AS SqlExpressionContext, ;
        lhs AS SqlFieldDefinition, rhs AS SqlFieldDefinition) AS SqlFieldDefinition
        RETURN NULL
END CLASS

INTERNAL SEALED PARTIAL CLASS SqlVfpDialectMetadata INHERIT SqlDialectMetadata
    INTERNAL OVERRIDE METHOD NumericFunctionField(kind AS XTokenType, width AS INT, operand := NULL AS SqlFieldDefinition) AS SqlFieldDefinition
        SWITCH kind
        CASE XTokenType.FN_YEAR
            width := 5
        CASE XTokenType.FN_MONTH
        CASE XTokenType.FN_DAY
        CASE XTokenType.FN_HOUR
        CASE XTokenType.FN_MINUTE
        CASE XTokenType.FN_SEC
            width := 3
        CASE XTokenType.FN_ASC
            width := 4
        CASE XTokenType.FN_SIGN
            width := 20
        CASE XTokenType.FN_INT
        CASE XTokenType.FN_CEILING
        CASE XTokenType.FN_FLOOR
            IF operand?:FieldType == DbFieldType.Currency
                RETURN SqlFunctionInference.Definition("Y", 8, 4)
            ENDIF
            IF kind != XTokenType.FN_INT .OR. operand?:FieldType == DbFieldType.Double
                width := 20
            ELSEIF operand?:FieldType == DbFieldType.Integer
                width := 11
            ELSEIF operand != NULL
                width := operand:Width
            ENDIF
        END SWITCH
        RETURN SqlFunctionInference.Definition("N", width)

    // Aggregate storage widths apply only to standalone results. In an
    // expression VFP uses ten integer digits and the input's decimal scale.
    INTERNAL OVERRIDE METHOD AggregateOperand(field AS SqlFieldDefinition) AS SqlFieldDefinition
        IF field == NULL .OR. field:FieldType == DbFieldType.Currency .OR. !SqlKeySemantics.IsNumeric(field:TypeCode)
            RETURN NULL
        ENDIF
        VAR scale := field:Decimals
        RETURN SqlFunctionInference.Definition("N", IIF(scale == 0, 10, Math.Min(20, 11 + scale)), scale)

    INTERNAL OVERRIDE METHOD SubtractionSign(expression AS SqlBinaryExpressionContext) AS INT
        RETURN IIF(SqlExpressionAnalysis.IsConstantArithmetic(expression), 1, 0)

    // Only the result column has a fixed type. CAST, predicates and aggregate
    // arguments still consume the selected branch's original value.
    INTERNAL OVERRIDE METHOD ConditionalField(fn AS SqlFunctionCallExpressionContext, inference AS SqlFunctionInference, ;
        field AS SqlFieldDefinition, checkValues OUT LOGIC) AS SqlFieldDefinition
        checkValues := field == NULL .OR. field:FieldType == DbFieldType.DateTime
        IF checkValues .OR. field:FieldType == DbFieldType.VarChar
            VAR index := inference:Sampler:PreferredArgument(fn:FunctionToken:Type, fn:Exprs)
            IF index >= 0 .AND. !SqlExpressionAnalysis.IsNullLiteralExpression(fn:Exprs[index])
                VAR chosen := inference:ResultField(fn:Exprs[index], OUT VAR _, OUT VAR _)
                IF chosen != NULL
                    IF field?:FieldType == DbFieldType.VarChar
                        RETURN SqlFunctionInference.Definition("V", chosen:Width)
                    ENDIF
                    field := chosen
                ENDIF
            ENDIF
        ENDIF
        IF field?:FieldType == DbFieldType.Integer
            RETURN SqlFunctionInference.Definition("N", 11)
        ENDIF
        RETURN field

    INTERNAL OVERRIDE METHOD PreserveFloatScale(op AS XTokenType) AS LOGIC
        RETURN op == XTokenType.PLUS .OR. op == XTokenType.MINUS .OR. op == XTokenType.MULT .OR. op == XTokenType.DIV

    INTERNAL OVERRIDE METHOD ArithmeticField(op AS XTokenType, leftExpr AS SqlExpressionContext, rightExpr AS SqlExpressionContext, ;
        lhs AS SqlFieldDefinition, rhs AS SqlFieldDefinition) AS SqlFieldDefinition
        IF lhs == NULL .OR. rhs == NULL
            RETURN NULL
        ENDIF
        IF op == XTokenType.MOD .OR. op == XTokenType.EXP
            IF !SqlKeySemantics.IsNumeric(lhs:TypeCode) .OR. !SqlKeySemantics.IsNumeric(rhs:TypeCode)
                THROW SqlExpressionPlan.LogicalError(SqlErrorCode.InvalidFunctionArgument)
            ENDIF
            IF op == XTokenType.MOD
                RETURN ModuloField(leftExpr, lhs, rhs)
            ENDIF
            RETURN PowerField(leftExpr, rightExpr, lhs, rhs)
        ENDIF
        VAR a := lhs:TypeCode
        VAR b := rhs:TypeCode
        VAR firstDate := a == "D" .OR. a == "T"
        VAR secondDate := b == "D" .OR. b == "T"
        IF !firstDate .AND. !secondDate
            RETURN NULL
        ENDIF
        IF op == XTokenType.MULT .OR. op == XTokenType.DIV
            THROW SqlExpressionPlan.LogicalError(SqlErrorCode.DataTypeMismatch)
        ENDIF
        IF op == XTokenType.MINUS .AND. a == b
            IF a == "D"
                RETURN NULL
            ENDIF
            RETURN SqlFieldDefinition{NULL, "N", 20, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        IF op == XTokenType.PLUS .OR. op == XTokenType.MINUS
            IF (firstDate .AND. SqlKeySemantics.IsNumeric(b) .AND. b != "Y") .OR. ;
               (secondDate .AND. op == XTokenType.PLUS .AND. SqlKeySemantics.IsNumeric(a) .AND. a != "Y")
                RETURN NULL
            ENDIF
            THROW SqlVfpDialectEvaluator.OperandMismatch()
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD PowerField(baseExpr AS SqlExpressionContext, exponent AS SqlExpressionContext, ;
        lhs AS SqlFieldDefinition, rhs AS SqlFieldDefinition) AS SqlFieldDefinition
        // A nonnegative constant power keeps the base scale. Variable powers
        // and reciprocals reserve at least SET DECIMALS places.
        VAR scale := lhs:Decimals
        IF lhs:TypeCode == "Y" .OR. rhs:TypeCode == "Y" .OR. ;
           !SqlExpressionAnalysis.IsConstantArithmetic(baseExpr) .OR. !SqlExpressionAnalysis.IsConstantArithmetic(exponent) .OR. ;
           !SqlMetadataSampler{}:TrySample(exponent, OUT VAR powerValue) .OR. ;
           !powerValue:IsNumeric .OR. (REAL8)powerValue < 0
            scale := Math.Max(scale, (INT)RuntimeState.Decimals)
        ENDIF
        scale := Math.Min(18, scale)
        VAR width := IIF(scale == 0, 10, Math.Min(20, 11 + scale))
        RETURN SqlFieldDefinition{NULL, "N", width, scale, NULL, (LONG)DBFFieldFlags.Nullable}

    INTERNAL OVERRIDE METHOD ValidateArithmetic(op AS XTokenType, lhs AS SqlExpressionContext, rhs AS SqlExpressionContext, ;
        inference AS SqlFunctionInference) AS VOID
        IF op == XTokenType.MOD
            ValidateDivisor(rhs, inference)
        ELSEIF op == XTokenType.EXP .AND. inference:Sampler:TrySample(lhs, OUT VAR a) .AND. a:IsNumeric .AND. ;
               inference:Sampler:TrySample(rhs, OUT VAR b) .AND. b:IsNumeric
            SqlVfpDialectEvaluator.Power(a, b)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD ModuloField(dividend AS SqlExpressionContext, lhs AS SqlFieldDefinition, ;
        rhs AS SqlFieldDefinition) AS SqlFieldDefinition
        VAR code := lhs:TypeCode
        IF code == "Y" .OR. (rhs:TypeCode == "Y" .AND. (code == "I" .OR. ;
           (lhs:Decimals == 0 .AND. SqlExpressionAnalysis.IndexLiteral(dividend, TRUE) != NULL)))
            RETURN SqlFieldDefinition{NULL, "Y", 8, 4, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        VAR width := IIF(code == "I", 12, IIF(code == "B", 20, Math.Min(lhs:Width + 1, 20)))
        RETURN SqlFieldDefinition{NULL, "N", width, lhs:Decimals, NULL, (LONG)DBFFieldFlags.Nullable}

    // Check a safely sampled divisor even if WHERE removes the first record.
    PRIVATE STATIC METHOD ValidateDivisor(expression AS SqlExpressionContext, inference AS SqlFunctionInference) AS VOID
        IF inference:Sampler:TrySample(expression, OUT VAR value)
            IF SqlExpressionPlan.IsUnknown(value)
                // A typed NULL cast supplies a blank in VFP's metadata pass.
                IF SqlExpressionContext.Unwrap(expression) IS SqlCastExpressionContext
                    THROW SqlVfpDialectEvaluator.ZeroDivisor()
                ENDIF
            ELSEIF value:IsNumeric .AND. (REAL8)value == 0
                THROW SqlVfpDialectEvaluator.ZeroDivisor()
            ENDIF
        ENDIF
        RETURN
END CLASS

END NAMESPACE
