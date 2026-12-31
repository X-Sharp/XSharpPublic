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
    PRIVATE STATIC INITONLY hostAutoIncrement := SqlAutoIncrementDialectEvaluator{} AS SqlDialectEvaluator
    PRIVATE STATIC INITONLY logicalConstants := Dictionary<STRING, XTokenType>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING, XTokenType>

    STATIC CONSTRUCTOR
        logicalConstants:Add("TRUE", XTokenType.TRUE_CONST)
        logicalConstants:Add("FALSE", XTokenType.FALSE_CONST)
        logicalConstants:Add("FALS", XTokenType.FALSE_CONST)
        RETURN

    // Keep these as identifiers until the source fields and variables are known.
    INTERNAL STATIC METHOD LookupLogicalConstant(name AS STRING) AS XTokenType
        IF name == NULL .OR. (name:Length != 4 .AND. name:Length != 5) .OR. ;
           !logicalConstants:TryGetValue(name, OUT VAR kind)
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        // Only dialects with four-letter keyword abbreviations accept FALS.
        IF kind == XTokenType.FALSE_CONST .AND. name:Length == 4 .AND. ;
           RuntimeState.Dialect != XSharpDialect.FoxPro .AND. RuntimeState.Dialect != XSharpDialect.VO .AND. ;
           RuntimeState.Dialect != XSharpDialect.Harbour
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        RETURN kind

    INTERNAL STATIC PROPERTY AutoIncrement AS SqlDialectEvaluator GET IIF(RuntimeState.Dialect == XSharpDialect.FoxPro, fox, hostAutoIncrement)
    INTERNAL STATIC PROPERTY Current AS SqlDialectEvaluator GET IIF(RuntimeState.Dialect == XSharpDialect.FoxPro, fox, host)

    INTERNAL VIRTUAL METHOD CompareAggregate(candidate AS USUAL, retained AS USUAL) AS INT
        RETURN candidate:CompareTo(retained)

    INTERNAL VIRTUAL METHOD RequiresOperand(code AS STRING) AS LOGIC
        RETURN code == "Y"

    INTERNAL VIRTUAL METHOD RequiresToken(kind AS XTokenType) AS LOGIC
        RETURN kind == XTokenType.DOLLAR

    INTERNAL VIRTUAL METHOD FunctionNullMode(kind AS XTokenType, count AS INT) AS SqlFunctionNullMode
        RETURN IIF(SqlFunctionMetadata.IsKnownNullPropagatingFunction(kind), ;
            SqlFunctionNullMode.Propagate, SqlFunctionNullMode.PassThrough)

    INTERNAL VIRTUAL METHOD BindOperation(kind AS XTokenType) AS CODEBLOCK
        RETURN NULL

    INTERNAL VIRTUAL METHOD ProjectNumber(value AS REAL8, scale AS INT) AS REAL8
        RETURN Math.Round(value, scale, MidpointRounding.AwayFromZero)

END CLASS

// Other hosts use Pow for AUTOINC even when both operands are integers.
INTERNAL SEALED CLASS SqlAutoIncrementDialectEvaluator INHERIT SqlDialectEvaluator
    INTERNAL OVERRIDE METHOD RequiresToken(kind AS XTokenType) AS LOGIC
        RETURN kind == XTokenType.EXP .OR. SUPER:RequiresToken(kind)

    INTERNAL OVERRIDE METHOD BindOperation(kind AS XTokenType) AS CODEBLOCK
        IF kind == XTokenType.EXP
            RETURN {|a,b| Pow(a, b)}
        ENDIF
        RETURN SUPER:BindOperation(kind)
END CLASS

// SQL-local VFP compatibility. Retire each override when the corresponding
// runtime operator and its projection metadata agree with VFP.
INTERNAL SEALED CLASS SqlVfpDialectEvaluator INHERIT SqlDialectEvaluator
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

    // VFP normalizes three guard digits before applying the field scale.
    // For N(7,2), 1.0049949 becomes 1.00 and 1.004995 becomes 1.01.
    // Keep this separate from ROUND() and from unprojected expression values.
    INTERNAL OVERRIDE METHOD ProjectNumber(value AS REAL8, scale AS INT) AS REAL8
        IF Math.Abs(value) < Math.Pow(10.0, 15 - scale)
            VAR guard := Math.Round((System.Decimal)value, scale + 3, MidpointRounding.AwayFromZero)
            RETURN (REAL8)Math.Round(guard, scale, MidpointRounding.AwayFromZero)
        ENDIF
        RETURN SUPER:ProjectNumber(value, scale)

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

    INTERNAL STATIC METHOD Power(a AS USUAL, b AS USUAL) AS USUAL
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

    INTERNAL STATIC METHOD ZeroDivisor() AS Error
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

    INTERNAL STATIC METHOD OperandMismatch() AS Error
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
