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

    // Integer and Double descriptors contain storage sizes, not display widths.
    PRIVATE STATIC METHOD PrintableWidth(field AS SqlFieldDefinition) AS INT
        SWITCH field:FieldType
        CASE DbFieldType.Integer
            RETURN 11
        CASE DbFieldType.Double
        CASE DbFieldType.Currency
            RETURN 20
        END SWITCH
        RETURN field:Width

    INTERNAL OVERRIDE METHOD NegatedField(operand AS SqlFieldDefinition) AS SqlFieldDefinition
        SWITCH operand:FieldType
        CASE DbFieldType.Integer
        CASE DbFieldType.Float
        CASE DbFieldType.Double
            RETURN SqlFunctionInference.Definition("N", Math.Min(20, PrintableWidth(operand) + 1), operand:Decimals)
        END SWITCH
        RETURN NULL

    INTERNAL OVERRIDE METHOD NumericResult(kind AS XTokenType, args AS IList<SqlExpressionContext>, inference AS SqlFunctionInference) AS SqlFieldDefinition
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
        VAR input := inference:Argument(args[0])
        IF input == NULL .OR. (kind != XTokenType.FN_VAL .AND. !SqlKeySemantics.IsNumeric(input:TypeCode))
            RETURN NULL
        ENDIF
        VAR places := Math.Min(18, Math.Max(0, (INT)RuntimeState.Decimals))
        VAR scale := Math.Max(places, (INT)input:Decimals)
        VAR width := PrintableWidth(input)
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
            IF scale == 0
                width := Math.Max(10, (INT)input:Width)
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
