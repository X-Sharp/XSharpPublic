//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlArithmeticInference
    // Read literal tokens only. Inferring a schema must not evaluate expressions.
    PRIVATE STATIC METHOD ConstantDivisionWidth(expression AS SqlBinaryExpressionContext, width AS INT, ;
        scale AS INT, decimals AS INT) AS INT
        VAR digits := width - scale - IIF(scale > 0, 1, 0)
        IF decimals > scale .AND. Double.TryParse(SqlExpressionAnalysis.IndexLiteral(expression:Right, TRUE)?:Token:Text, ;
           NumberStyles.Float, CultureInfo.InvariantCulture, OUT VAR divisor) .AND. divisor > 0 .AND. divisor < 1 .AND. ;
           Double.TryParse(SqlExpressionAnalysis.IndexLiteral(expression:Left, TRUE)?:Token:Text, ;
           NumberStyles.Float, CultureInfo.InvariantCulture, OUT VAR dividend)
            VAR quotient := dividend / divisor
            IF quotient >= 1
                digits := Math.Max(digits, (INT)Math.Floor(Math.Log10(quotient)) + 1)
            ENDIF
        ENDIF
        RETURN digits + decimals + IIF(decimals > 0, 1, 0)

    INTERNAL STATIC METHOD Infer(expression AS SqlBinaryExpressionContext, ;
        inference AS SqlFunctionInference, integerResult OUT LOGIC) AS SqlFieldDefinition
        integerResult := FALSE
        IF IsUntypedAggregate(expression:Left) .OR. IsUntypedAggregate(expression:Right)
            THROW SqlErrors.Create(SqlErrorCode.OperatorOperandMismatch, "Operator/operand type mismatch")
        ENDIF
        LOCAL leftIsNull := SqlExpressionAnalysis.IsNullLiteralExpression(expression:Left) AS LOGIC
        LOCAL rightIsNull := SqlExpressionAnalysis.IsNullLiteralExpression(expression:Right) AS LOGIC
        VAR lhs := inference:Operand(expression:Left, leftIsNull)
        VAR rhs := inference:Operand(expression:Right, rightIsNull)
        VAR leftDefinition := lhs:Field
        VAR rightDefinition := rhs:Field
        IF leftIsNull .AND. rightDefinition != NULL
            RETURN SqlFieldDefinition{NULL, SqlFieldDefinition.FieldTypeCode(rightDefinition), rightDefinition:Width, rightDefinition:Decimals, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF rightIsNull .AND. leftDefinition != NULL
            RETURN SqlFieldDefinition{NULL, SqlFieldDefinition.FieldTypeCode(leftDefinition), leftDefinition:Width, leftDefinition:Decimals, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF leftDefinition == NULL .OR. rightDefinition == NULL
            RETURN NULL
        ENDIF
        VAR opType := expression:Op:Type
        integerResult := lhs:IntegerResult .AND. rhs:IntegerResult .AND. ;
            (opType == XTokenType.PLUS .OR. opType == XTokenType.MINUS .OR. opType == XTokenType.MULT .OR. opType == XTokenType.MOD)
        VAR dialect := SqlDialectMetadata.Current
        VAR dialectField := dialect:ArithmeticField(opType, expression:Left, expression:Right, leftDefinition, rightDefinition)
        IF dialectField != NULL
            RETURN dialectField
        ENDIF
        VAR leftType := SqlFieldDefinition.FieldTypeCode(leftDefinition)
        VAR rightType := SqlFieldDefinition.FieldTypeCode(rightDefinition)
        LOCAL leftNumeric := SqlKeySemantics.IsNumeric(leftType) AS LOGIC
        LOCAL rightNumeric := SqlKeySemantics.IsNumeric(rightType) AS LOGIC
        IF leftNumeric .AND. rightNumeric
            IF (leftType == "Y" .OR. rightType == "Y") .AND. ;
               (opType == XTokenType.PLUS .OR. opType == XTokenType.MINUS .OR. opType == XTokenType.MULT .OR. opType == XTokenType.DIV)
                RETURN SqlFieldDefinition{NULL, "Y", 8, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            VAR leftWidth := lhs:NaturalWidth
            VAR rightWidth := rhs:NaturalWidth
            LOCAL leftDecimals := (INT)leftDefinition:Decimals AS INT
            LOCAL rightDecimals := (INT)rightDefinition:Decimals AS INT
            LOCAL numericWidth := Math.Max(leftWidth, rightWidth) AS INT
            LOCAL numericDecimals := Math.Max(leftDecimals, rightDecimals) AS INT
            VAR hasDouble := leftType == "B" .OR. rightType == "B"
            VAR floating := hasDouble .OR. leftType == "F" .OR. rightType == "F"
            IF (floating .AND. !dialect:PreserveFloatScale(opType)) .OR. leftType == "Y" .OR. rightType == "Y"
                RETURN SqlFieldDefinition{NULL, "N", 20, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            IF opType == XTokenType.PLUS .OR. opType == XTokenType.MINUS
                VAR sign := IIF(opType == XTokenType.MINUS .AND. !floating, dialect:SubtractionSign(expression), 0)
                numericWidth := Math.Max(leftWidth - leftDecimals, rightWidth - rightDecimals + sign) + numericDecimals + 1
            ELSEIF opType == XTokenType.MULT
                numericWidth := leftWidth + rightWidth + IIF(leftDecimals == 0 .OR. rightDecimals == 0, 1, 0)
                numericDecimals := Math.Min(18, leftDecimals + rightDecimals)
            ELSEIF opType == XTokenType.DIV
                // The runtime quotient retains full precision. Only a projected
                // constant uses the sum of the literal scales, including zero.
                IF SqlExpressionAnalysis.IsConstantArithmetic(expression)
                    numericDecimals := Math.Min(18, leftDecimals + rightDecimals)
                    IF inference:InsideConstant .AND. lhs:IntegerResult .AND. rhs:IntegerResult
                        integerResult := SqlVfpDialectMetadata.IntegerQuotient(expression)
                    ENDIF
                    numericWidth := ConstantDivisionWidth(expression, leftWidth, leftDecimals, numericDecimals)
                ELSE
                    numericDecimals := Math.Min(18, Math.Max((INT)RuntimeState.Decimals + 2, numericDecimals))
                    numericWidth := leftWidth - leftDecimals + rightWidth - rightDecimals + numericDecimals - ;
                        IIF(leftDecimals > 0 .OR. rightDecimals > 0, 1, 0)
                ENDIF
            ENDIF
            // Double's eight bytes describe storage, not the printable width.
            numericWidth := IIF(hasDouble, 20, Math.Min(20, Math.Max(numericDecimals + IIF(numericDecimals > 0, 2, 1), numericWidth)))
            RETURN SqlFieldDefinition{NULL, "N", numericWidth, numericDecimals, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        IF (opType == XTokenType.PLUS .OR. opType == XTokenType.MINUS)
            IF (leftType == "D" .AND. rightNumeric) .OR. (leftNumeric .AND. rightType == "D" .AND. opType == XTokenType.PLUS)
                RETURN SqlFieldDefinition{NULL, "D", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSEIF leftType == "D" .AND. rightType == "D" .AND. opType == XTokenType.MINUS
                RETURN SqlFieldDefinition{NULL, "N", 10, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSEIF (leftType == "T" .AND. rightNumeric) .OR. (leftNumeric .AND. rightType == "T" .AND. opType == XTokenType.PLUS)
                RETURN SqlFieldDefinition{NULL, "T", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSEIF (leftType == "T" .OR. rightType == "T") .AND. (leftType == "D" .OR. leftType == "T") .AND. ;
                   (rightType == "D" .OR. rightType == "T") .AND. opType == XTokenType.MINUS
                RETURN SqlFieldDefinition{NULL, "N", 20, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            IF SqlProjectionValidation.IsTextField(leftType) .AND. SqlProjectionValidation.IsTextField(rightType)
                IF RuntimeState.Dialect == XSharpDialect.FoxPro
                    RETURN SqlVfpDialectMetadata.Concatenation(lhs, rhs, inference)
                ENDIF
                IF leftType == "M" .OR. rightType == "M"
                    RETURN SqlFieldDefinition{NULL, "M", 4, 0, NULL, (LONG)DBFFieldFlags.Nullable}
                ENDIF
                VAR characterLength := (INT)leftDefinition:Width + (INT)rightDefinition:Width
                IF characterLength > 254
                    RETURN SqlFieldDefinition{NULL, "M", 4, 0, NULL, (LONG)DBFFieldFlags.Nullable}
                ENDIF
                LOCAL textType := IIF(leftType == "V" .OR. rightType == "V", "V", "C") AS STRING
                RETURN SqlFieldDefinition{NULL, textType, Math.Max(1, characterLength), 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
        ENDIF
        IF SqlExpressionContext.Unwrap(expression:Left) IS SqlAggregateExpressionContext .OR. ;
           SqlExpressionContext.Unwrap(expression:Right) IS SqlAggregateExpressionContext
            THROW SqlErrors.Create(SqlErrorCode.OperatorOperandMismatch, "Operator/operand type mismatch")
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD IsUntypedAggregate(expression AS SqlExpressionContext) AS LOGIC
        RETURN SqlExpressionContext.Unwrap(expression) IS SqlAggregateExpressionContext VAR call .AND. ;
            !SqlAggregateState.IsCount(call:FunctionToken:Type) .AND. SqlExpressionAnalysis.IsNullLiteralExpression(call:Argument)
END CLASS

END NAMESPACE
