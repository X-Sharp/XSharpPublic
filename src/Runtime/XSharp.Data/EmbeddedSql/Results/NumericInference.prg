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

INTERNAL SEALED PARTIAL CLASS SqlVfpDialectEvaluator
    // VFP normalizes three guard digits before applying the field scale.
    // For N(7,2), 1.0049949 becomes 1.00 and 1.004995 becomes 1.01.
    // Keep this separate from ROUND() and from unprojected expression values.
    INTERNAL OVERRIDE METHOD ProjectNumber(value AS REAL8, scale AS INT) AS REAL8
        IF Math.Abs(value) < Math.Pow(10.0, 15 - scale)
            VAR guard := Math.Round((System.Decimal)value, scale + 3, MidpointRounding.AwayFromZero)
            RETURN (REAL8)Math.Round(guard, scale, MidpointRounding.AwayFromZero)
        ENDIF
        RETURN SUPER:ProjectNumber(value, scale)

    // Scale zero alone does not imply an integer. In particular a numeric CAST
    // and ROUND retain their declared widths, even for small whole values.
    INTERNAL STATIC METHOD IntegerOperand(expr AS SqlExpressionContext, field AS SqlFieldDefinition) AS LOGIC
        IF field:FieldType == DbFieldType.Integer
            RETURN TRUE
        ENDIF
        IF field:Decimals != 0 .OR. (field:FieldType != DbFieldType.Number .AND. field:FieldType != DbFieldType.Float)
            RETURN FALSE
        ENDIF
        IF expr IS SqlNameExpressionContext
            RETURN field:Width < 10
        ELSEIF expr IS SqlLiteralExpressionContext VAR literal
            RETURN SqlExpressionAnalysis.TryExtractIntLiteral(literal, OUT VAR _)
        ELSEIF expr IS SqlAggregateExpressionContext
            RETURN TRUE
        ENDIF
        RETURN FALSE

    INTERNAL STATIC METHOD IntegerQuotient(expr AS SqlBinaryExpressionContext) AS LOGIC
        IF SqlExpressionAnalysis.TryExtractIntLiteral(expr:Right, OUT VAR divisor) .AND. ;
           SqlExpressionAnalysis.TryExtractIntLiteral(expr:Left, OUT VAR dividend)
            RETURN divisor != 0 .AND. (INT64)dividend % divisor == 0
        ENDIF
        // Only compound integer constants reach this path. Use the same
        // arithmetic as the expression evaluator, without evaluating host calls.
        RETURN SqlFunctionInference{}:TrySample(expr, OUT VAR result, TRUE) .AND. result:IsNumeric .AND. ;
            (REAL8)result == Math.Truncate((REAL8)result)

    INTERNAL STATIC METHOD ConstantOperand(expression AS SqlExpressionContext, field AS SqlFieldDefinition, ;
        integerResult AS LOGIC) AS SqlFieldDefinition
        IF integerResult .OR. field?:FieldType != DbFieldType.Number
            RETURN field
        ENDIF
        VAR places := (INT)RuntimeState.Decimals
        IF expression IS SqlBinaryExpressionContext VAR binary
            IF binary:Op:Type == XTokenType.MOD
                RETURN field
            ELSEIF binary:Op:Type == XTokenType.DIV .AND. ;
                   SqlExpressionAnalysis.TryExtractIntLiteral(binary:Right, OUT VAR divisor) .AND. divisor == 0
                places += 2
            ENDIF
        ENDIF
        VAR scale := Math.Min(18, places)
        IF scale <= field:Decimals
            RETURN field
        ENDIF
        VAR width := field:Width + scale - field:Decimals + IIF(field:Decimals == 0, 1, 0)
        RETURN SqlFunctionInference.Definition("N", Math.Min(20, width), scale)

    INTERNAL OVERRIDE METHOD NegatedField(operand AS SqlExpressionDefinition) AS SqlFieldDefinition
        SWITCH operand:Field:FieldType
        CASE DbFieldType.Integer
        CASE DbFieldType.Float
        CASE DbFieldType.Double
            RETURN SqlFunctionInference.Definition("N", Math.Min(20, operand:NaturalWidth + 1), operand:Field:Decimals)
        END SWITCH
        RETURN NULL

    INTERNAL OVERRIDE METHOD NumericResult(kind AS XTokenType, args AS IList<SqlExpressionContext>, ;
        inference AS SqlFunctionInference, integerResult OUT LOGIC) AS SqlFieldDefinition
        integerResult := FALSE
        SWITCH kind
        CASE XTokenType.FN_ROUND
        CASE XTokenType.FN_ABS
        CASE XTokenType.FN_VAL
        CASE XTokenType.FN_SQRT
        CASE XTokenType.FN_EXP
        CASE XTokenType.FN_LOG
        CASE XTokenType.FN_LOG10
            IF args?:Count != IIF(kind == XTokenType.FN_ROUND, 2, 1)
                RETURN NULL
            ENDIF
        OTHERWISE
            RETURN NULL
        END SWITCH
        // A directly signed argument retains its own scale, e.g. ABS(-1.0).
        IF SqlExpressionContext.Unwrap(args[0]) IS SqlPrefixExpressionContext .AND. SqlExpressionAnalysis.IsConstantArithmetic(args[0])
            inference:InsideConstant := TRUE
        ENDIF
        VAR operand := inference:Operand(args[0])
        VAR input := operand:Field
        IF input == NULL .OR. (kind != XTokenType.FN_VAL .AND. !SqlKeySemantics.IsNumeric(input:TypeCode))
            RETURN NULL
        ENDIF
        VAR places := Math.Min(18, Math.Max(0, (INT)RuntimeState.Decimals))
        VAR scale := Math.Max(places, (INT)input:Decimals)
        VAR width := operand:NaturalWidth
        SWITCH kind
        CASE XTokenType.FN_VAL
            width := TextWidth(inference, args[0], input)
            IF width < 0
                RETURN NULL
            ENDIF
            width += IIF(places > 0, places + 1, 0)
            scale := places
        CASE XTokenType.FN_ROUND
            IF input:FieldType == DbFieldType.Currency .OR. !Dimension(inference, args[1], OUT VAR precision)
                RETURN NULL
            ENDIF
            scale := Math.Min(18, Math.Max(0, precision))
            width += 1 + Math.Max(0, scale - (INT)input:Decimals)
        CASE XTokenType.FN_ABS
            IF input:FieldType == DbFieldType.Currency
                RETURN input
            ENDIF
            scale := input:Decimals
            integerResult := operand:IntegerResult
            IF integerResult
                width := 10
            ENDIF
        CASE XTokenType.FN_SQRT
            width += scale - (INT)input:Decimals + IIF(input:Decimals == 0, 1, 0)
        CASE XTokenType.FN_EXP
            width := IIF(scale > 0, 11 + scale, 10)
        OTHERWISE
            width := 20
        END SWITCH
        RETURN SqlFunctionInference.Definition("N", Math.Min(20, Math.Max(1, width)), scale)
END CLASS

END NAMESPACE
