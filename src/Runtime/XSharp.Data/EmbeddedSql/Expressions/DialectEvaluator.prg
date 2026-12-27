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

INTERNAL ENUM SqlFunctionNullMode
    MEMBER PassThrough := 0
    MEMBER Propagate := 1
    MEMBER Runtime := 2
END ENUM

// Stateless policies. Bind once per expression plan, never on a cached syntax node.
INTERNAL CLASS SqlDialectEvaluator
    PRIVATE STATIC INITONLY host := SqlDialectEvaluator{} AS SqlDialectEvaluator
    PRIVATE STATIC INITONLY fox := SqlVfpDialectEvaluator{} AS SqlDialectEvaluator

    INTERNAL STATIC PROPERTY Current AS SqlDialectEvaluator GET IIF(RuntimeState.Dialect == XSharpDialect.FoxPro, fox, host)

    INTERNAL VIRTUAL METHOD CompareAggregate(candidate AS USUAL, retained AS USUAL) AS INT
        RETURN candidate:CompareTo(retained)

    INTERNAL VIRTUAL METHOD ProjectionSamples(expression AS SqlExpressionContext, inference AS SqlFunctionInference) AS SqlProjectionSamples
        RETURN NULL

    INTERNAL VIRTUAL METHOD RequiresOperand(code AS STRING) AS LOGIC
        RETURN code == "Y"

    INTERNAL VIRTUAL METHOD RequiresToken(kind AS XTokenType) AS LOGIC
        RETURN kind == XTokenType.DOLLAR

    INTERNAL VIRTUAL METHOD FunctionNullMode(kind AS XTokenType, count AS INT) AS SqlFunctionNullMode
        RETURN IIF(SqlFunctionMetadata.IsKnownNullPropagatingFunction(kind), ;
            SqlFunctionNullMode.Propagate, SqlFunctionNullMode.PassThrough)

    INTERNAL VIRTUAL METHOD BindOperation(kind AS XTokenType) AS CODEBLOCK
        RETURN NULL

    INTERNAL VIRTUAL METHOD CharacterField(fn AS SqlFunctionCallExpressionContext, inference AS SqlFunctionInference) AS SqlFieldDefinition
        RETURN NULL

    INTERNAL VIRTUAL METHOD ProjectNumber(value AS REAL8, scale AS INT) AS REAL8
        RETURN Math.Round(value, scale, MidpointRounding.AwayFromZero)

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

// SQL-local VFP compatibility. Retire each override when the corresponding
// runtime operator and its projection metadata agree with VFP.
INTERNAL SEALED PARTIAL CLASS SqlVfpDialectEvaluator INHERIT SqlDialectEvaluator
    INTERNAL OVERRIDE METHOD RequiresOperand(code AS STRING) AS LOGIC
        RETURN code == "T" .OR. code == "D" .OR. code == "X" .OR. SUPER:RequiresOperand(code)

    INTERNAL OVERRIDE METHOD RequiresToken(kind AS XTokenType) AS LOGIC
        RETURN kind == XTokenType.DATE_CONST .OR. kind == XTokenType.DATETIME_CONST .OR. ;
            kind == XTokenType.MOD .OR. kind == XTokenType.EXP .OR. SUPER:RequiresToken(kind)

    // Only the VFP overloads that accept USUAL in every position handle NULL themselves.
    INTERNAL OVERRIDE METHOD FunctionNullMode(kind AS XTokenType, count AS INT) AS SqlFunctionNullMode
        SWITCH kind
        CASE XTokenType.FN_LEFT
        CASE XTokenType.FN_RIGHT
        CASE XTokenType.FN_REPLICATE
            IF count == 2
                RETURN SqlFunctionNullMode.Runtime
            ENDIF
        CASE XTokenType.FN_STR
            IF count >= 1 .AND. count <= 3
                RETURN SqlFunctionNullMode.Runtime
            ENDIF
        CASE XTokenType.FN_SPACE
            IF count == 1
                RETURN SqlFunctionNullMode.Runtime
            ENDIF
        CASE XTokenType.FN_PADL
        CASE XTokenType.FN_PADR
        CASE XTokenType.FN_PADC
            IF count == 2 .OR. count == 3
                RETURN SqlFunctionNullMode.Runtime
            ENDIF
        END SWITCH
        RETURN SUPER:FunctionNullMode(kind, count)

    INTERNAL OVERRIDE METHOD BindOperation(kind AS XTokenType) AS CODEBLOCK
        SWITCH kind
        CASE XTokenType.MOD
            RETURN {|a,b| Modulo(a, b)}
        CASE XTokenType.EXP
            RETURN {|a,b| Power(a, b)}
        CASE XTokenType.PLUS
            RETURN {|a,b| TemporalOperation(a, b, FALSE)}
        CASE XTokenType.MINUS
            RETURN {|a,b| TemporalOperation(a, b, TRUE)}
        END SWITCH
        RETURN NULL

    INTERNAL OVERRIDE METHOD CompareAggregate(candidate AS USUAL, retained AS USUAL) AS INT
        IF candidate:IsString .AND. retained:IsString .AND. SqlKeySemantics.IsMachineCollation()
            // MIN and MAX compare only through the incoming text. A shorter
            // prefix ties, while a longer extension can replace the maximum.
            VAR text := (STRING)candidate
            RETURN String.CompareOrdinal(text, 0, (STRING)retained, 0, text:Length)
        ENDIF
        RETURN SUPER:CompareAggregate(candidate, retained)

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

    INTERNAL STATIC METHOD ConditionalValue(value AS USUAL, column AS SqlFieldDefinition) AS USUAL
        SWITCH column:TypeCode
        CASE "D"
        CASE "T"
            IF value:IsDate
                RETURN IIF(column:TypeCode == "D", value, (USUAL)(DateTime)(DATE)value)
            ELSEIF value:IsDateTime
                RETURN IIF(column:TypeCode == "T", value, (USUAL)(DATE)(DateTime)value)
            ENDIF
        CASE "C"
        CASE "V"
        CASE "M"
            IF value:IsString .OR. UsualType(value) == __UsualType.Memo
                RETURN value
            ENDIF
        CASE "Q"
        CASE "W"
            IF UsualType(value) == __UsualType.Binary
                RETURN value
            ENDIF
        CASE "L"
            IF value:IsLogic
                RETURN value
            ENDIF
        OTHERWISE
            IF value:IsNumeric .AND. SqlKeySemantics.IsNumeric(column:TypeCode)
                RETURN value
            ENDIF
        END SWITCH
        THROW SqlProjectionError{}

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
            THROW OperandMismatch()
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
            Power(a, b)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD Power(a AS USUAL, b AS USUAL) AS USUAL
        IF !a:IsNumeric .OR. !b:IsNumeric
            THROW SqlExpressionPlan.LogicalError(SqlErrorCode.InvalidFunctionArgument)
        ENDIF
        VAR number := (REAL8)a
        VAR exponent := (REAL8)b
        VAR value := Math.Pow(number, exponent)
        IF Double.IsNaN(value) .OR. (number == 0 .AND. exponent < 0)
            THROW SqlErrors.Create(SqlErrorCode.PowerDomain, "** or ^ domain error.")
        ENDIF
        IF Double.IsInfinity(value)
            THROW SqlErrors.Create(SqlErrorCode.NumericOverflow, "Numeric overflow. Data was lost.")
        ENDIF
        RETURN value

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
                    THROW ZeroDivisor()
                ENDIF
            ELSEIF value:IsNumeric .AND. (REAL8)value == 0
                THROW ZeroDivisor()
            ENDIF
        ENDIF
        RETURN

    PRIVATE STATIC METHOD ZeroDivisor() AS Error
        RETURN SqlErrors.Create(SqlErrorCode.DivisionByZero, "Cannot divide by 0.")

    PRIVATE STATIC METHOD Modulo(a AS USUAL, b AS USUAL) AS USUAL
        IF !a:IsNumeric .OR. !b:IsNumeric
            THROW SqlExpressionPlan.LogicalError(SqlErrorCode.InvalidFunctionArgument)
        ENDIF
        VAR divisor := (REAL8)b
        IF divisor == 0
            THROW ZeroDivisor()
        ENDIF
        VAR dividend := (REAL8)a
        // Scientific notation may exceed Decimal's range in either direction.
        IF Math.Abs(dividend) >= 1e28 .OR. Math.Abs(divisor) >= 1e28 .OR. ;
           Math.Abs(divisor) < 1e-28 .OR. (dividend != 0 .AND. Math.Abs(dividend) < 1e-28)
            VAR ratio := dividend / divisor
            RETURN IIF(Double.IsInfinity(ratio), Math.IEEERemainder(dividend, divisor), dividend - Math.Floor(ratio) * divisor)
        ENDIF
        // Use the unrounded divisor even for a Currency dividend.
        VAR x := IIF(a:IsCurrency, SqlCurrency.Operand(a), (System.Decimal)dividend)
        VAR y := IIF(b:IsCurrency, SqlCurrency.Operand(b), (System.Decimal)divisor)
        VAR remainder := System.Decimal.Remainder(x, y)
        IF remainder != 0 .AND. (remainder < 0) != (y < 0)
            remainder += y
        ENDIF
        IF a:IsCurrency .OR. (b:IsCurrency .AND. UsualType(a) == __UsualType.Long)
            RETURN (CURRENCY)SqlCurrency.RoundOperand(remainder)
        ENDIF
        RETURN (REAL8)remainder

    PRIVATE STATIC METHOD OperandMismatch() AS Error
        RETURN SqlErrors.Create(SqlErrorCode.OperatorOperandMismatch, "Operator/operand type mismatch")

    PRIVATE STATIC METHOD TemporalOperation(a AS USUAL, b AS USUAL, subtract AS LOGIC) AS USUAL
        IF a:IsDateTime .OR. a:IsDate
            IF subtract .AND. UsualType(a) == UsualType(b)
                IF Empty(a) .OR. Empty(b)
                    RETURN 0
                ENDIF
                IF a:IsDateTime
                    RETURN ((DateTime)a - (DateTime)b):TotalSeconds
                ENDIF
                RETURN (DATE)a - (DATE)b
            ENDIF
            RETURN OffsetDate(a, b, subtract)
        ELSEIF b:IsDateTime .OR. b:IsDate
            IF subtract
                THROW OperandMismatch()
            ENDIF
            RETURN OffsetDate(b, a, FALSE)
        ENDIF
        RETURN IIF(subtract, a - b, a + b)

    PRIVATE STATIC METHOD OffsetDate(value AS USUAL, amount AS USUAL, subtract AS LOGIC) AS USUAL
        IF !amount:IsNumeric .OR. amount:IsCurrency
            THROW OperandMismatch()
        ENDIF
        IF Empty(value)
            RETURN value
        ENDIF
        VAR offset := (REAL8)amount * IIF(subtract, -1, 1)
        TRY
            IF value:IsDateTime
                RETURN ((DateTime)value):AddSeconds(Math.Round(offset, MidpointRounding.AwayFromZero))
            ENDIF
            RETURN (DATE)((DateTime)(DATE)value):AddDays(Math.Floor(offset))
        CATCH AS ArgumentOutOfRangeException
            RETURN IIF(value:IsDateTime, (USUAL)DateTime.MinValue, (USUAL)DATE{})
        END TRY
END CLASS

END NAMESPACE
