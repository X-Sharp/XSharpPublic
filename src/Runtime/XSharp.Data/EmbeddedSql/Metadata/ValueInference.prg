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

INTERNAL PARTIAL STATIC CLASS SqlFieldInference
    PRIVATE STATIC METHOD LiteralField(literalExpression AS SqlLiteralExpressionContext) AS SqlFieldDefinition
        VAR token := literalExpression:Token
        SWITCH token:Type
        CASE XTokenType.DOLLAR
            RETURN SqlFieldDefinition{NULL, "Y", 8, 4, NULL, (LONG)DBFFieldFlags.Nullable}
        CASE XTokenType.NUMERIC_CONST
            VAR numberText := token:Text:Trim()
            IF numberText:IndexOf("e", StringComparison.OrdinalIgnoreCase) >= 0
                RETURN SqlFieldDefinition{NULL, "B", 8, 8, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            VAR decimalPoint := numberText:IndexOf(".")
            // DBF Numeric width includes the decimal point character.
            LOCAL numericWidth := numberText:Length AS INT
            LOCAL numericDecimals := 0 AS INT
            IF decimalPoint >= 0
                numericDecimals := numberText:Length - decimalPoint - 1
            ENDIF
            RETURN SqlFieldDefinition{NULL, "N", Math.Min(20, Math.Max(1, numericWidth)), numericDecimals, NULL, ;
                (LONG)DBFFieldFlags.Nullable}
        CASE XTokenType.STRING_CONST
            VAR stringText := literalExpression:DecodeString() ?? token:Text
            VAR width := IIF(RuntimeState.Dialect == XSharpDialect.FoxPro, stringText:Length, Math.Min(254, Math.Max(1, stringText:Length)))
            RETURN SqlFieldDefinition{NULL, "C", width, 0, NULL, ;
                (LONG)DBFFieldFlags.Nullable}
        CASE XTokenType.TRUE_CONST
        CASE XTokenType.FALSE_CONST
            RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        CASE XTokenType.DATE_CONST
            RETURN SqlFieldDefinition{NULL, "D", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        CASE XTokenType.DATETIME_CONST
            RETURN SqlFieldDefinition{NULL, "T", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        CASE XTokenType.NULL
            RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        OTHERWISE
            RETURN NULL
        END SWITCH

    INTERNAL STATIC METHOD InferFieldDefinitionFromRuntimeValue(val AS USUAL, ;
        flags := (LONG)DBFFieldFlags.Nullable AS LONG) AS SqlFieldDefinition
        IF IsNil(val) .OR. val:IsNull
            RETURN NULL
        ENDIF
        SWITCH UsualType(val)
        CASE __UsualType.Byte
        CASE __UsualType.ShortInt
        CASE __UsualType.Word
        CASE __UsualType.Long
            RETURN SqlFieldDefinition{NULL, "I", 4, 0, NULL, flags}
        CASE __UsualType.DWord
            RETURN SqlFieldDefinition{NULL, "N", 10, 0, NULL, flags}
        CASE __UsualType.Int64
        CASE __UsualType.UInt64
            RETURN SqlFieldDefinition{NULL, "N", 20, 0, NULL, flags}
        CASE __UsualType.Float
        CASE __UsualType.Real4
        CASE __UsualType.Real8
            RETURN SqlFieldDefinition{NULL, "N", 20, 4, NULL, flags}
        CASE __UsualType.Decimal
            VAR bits := System.Decimal.GetBits((System.Decimal)val)
            LOCAL scale := (bits[4] >> 16) & 0xFF AS INT
            LOCAL decimals := Math.Min(10, Math.Max(4, scale)) AS INT
            RETURN SqlFieldDefinition{NULL, "N", 20, decimals, NULL, flags}
        CASE __UsualType.Currency
            RETURN SqlFieldDefinition{NULL, "Y", 8, 4, NULL, flags}
        CASE __UsualType.Logic
            RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, flags}
        CASE __UsualType.Date
            RETURN SqlFieldDefinition{NULL, "D", 8, 0, NULL, flags}
        CASE __UsualType.DateTime
            RETURN SqlFieldDefinition{NULL, "T", 8, 0, NULL, flags}
        CASE __UsualType.String
        CASE __UsualType.Memo
            LOCAL textLen := val:ToString():Length AS INT
            IF textLen > 254
                IF RuntimeState.Dialect != XSharpDialect.FoxPro .OR. UsualType(val) == __UsualType.Memo
                    RETURN SqlFieldDefinition{NULL, "M", 4, 0, NULL, flags}
                ENDIF
                textLen := 254
            ENDIF
            RETURN SqlFieldDefinition{NULL, "C", Math.Max(1, textLen), 0, NULL, flags}
        CASE __UsualType.Binary
            VAR binVal := (BINARY)val
            LOCAL binLen := IIF(binVal:Value != NULL, binVal:Value:Length, 0) AS INT
            IF binLen > 254
                RETURN SqlFieldDefinition{NULL, "W", 4, 0, NULL, flags}
            ENDIF
            RETURN SqlFieldDefinition{NULL, "Q", Math.Max(1, binLen), 0, NULL, flags}
        END SWITCH
        RETURN NULL
END CLASS

END NAMESPACE
