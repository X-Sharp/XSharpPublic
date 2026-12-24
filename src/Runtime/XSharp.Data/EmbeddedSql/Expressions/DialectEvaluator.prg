//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

// Stateless policies. Bind once per expression plan, never on a cached syntax node.
INTERNAL CLASS SqlDialectEvaluator
    PRIVATE STATIC INITONLY host := SqlDialectEvaluator{} AS SqlDialectEvaluator
    PRIVATE STATIC INITONLY fox := SqlVfpDialectEvaluator{} AS SqlDialectEvaluator

    INTERNAL STATIC PROPERTY Current AS SqlDialectEvaluator GET IIF(RuntimeState.Dialect == XSharpDialect.FoxPro, fox, host)

    INTERNAL VIRTUAL METHOD RequiresOperand(code AS STRING) AS LOGIC
        RETURN code == "Y"

    INTERNAL VIRTUAL METHOD RequiresToken(kind AS XTokenType) AS LOGIC
        RETURN kind == XTokenType.DOLLAR

    INTERNAL VIRTUAL METHOD BindOperation(kind AS XTokenType) AS CODEBLOCK
        RETURN NULL

    INTERNAL VIRTUAL METHOD PreserveFloatScale(op AS XTokenType) AS LOGIC
        RETURN FALSE

    INTERNAL VIRTUAL METHOD ArithmeticField(expression AS SqlBinaryExpressionContext, ;
        lhs AS SqlFieldDefinition, rhs AS SqlFieldDefinition) AS SqlFieldDefinition
        RETURN NULL
END CLASS

// SQL-local VFP compatibility. Retire each override when the corresponding
// runtime operator and its projection metadata agree with VFP.
INTERNAL SEALED CLASS SqlVfpDialectEvaluator INHERIT SqlDialectEvaluator
    INTERNAL OVERRIDE METHOD RequiresOperand(code AS STRING) AS LOGIC
        RETURN code == "T" .OR. code == "D" .OR. code == "X" .OR. SUPER:RequiresOperand(code)

    INTERNAL OVERRIDE METHOD RequiresToken(kind AS XTokenType) AS LOGIC
        RETURN kind == XTokenType.DATE_CONST .OR. kind == XTokenType.DATETIME_CONST .OR. SUPER:RequiresToken(kind)

    INTERNAL OVERRIDE METHOD BindOperation(kind AS XTokenType) AS CODEBLOCK
        SWITCH kind
        CASE XTokenType.PLUS
            RETURN {|a,b| TemporalOperation(a, b, FALSE)}
        CASE XTokenType.MINUS
            RETURN {|a,b| TemporalOperation(a, b, TRUE)}
        END SWITCH
        RETURN NULL

    INTERNAL OVERRIDE METHOD PreserveFloatScale(op AS XTokenType) AS LOGIC
        RETURN op == XTokenType.PLUS .OR. op == XTokenType.MINUS .OR. op == XTokenType.MULT .OR. op == XTokenType.DIV

    INTERNAL OVERRIDE METHOD ArithmeticField(expression AS SqlBinaryExpressionContext, ;
        lhs AS SqlFieldDefinition, rhs AS SqlFieldDefinition) AS SqlFieldDefinition
        VAR op := expression:Op:Type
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
