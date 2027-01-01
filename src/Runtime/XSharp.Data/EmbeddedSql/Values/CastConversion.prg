//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING System.Globalization
USING System.Text.RegularExpressions

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlCastConversion
    INTERNAL STATIC METHOD ValidateCastTypes(input AS STRING, target AS STRING) AS VOID
        IF ((input == "D" .OR. input == "T") .AND. (target == "L" .OR. SqlKeySemantics.IsNumeric(target))) .OR. ;
           ((target == "D" .OR. target == "T") .AND. (input == "L" .OR. SqlKeySemantics.IsNumeric(input)))
            THROW UnsupportedCast()
        ENDIF
        RETURN

    PRIVATE STATIC METHOD UnsupportedCast() AS Error
        RETURN SqlErrors.Create(SqlErrorCode.UnsupportedConversion, "Type conversion is not supported.")

    INTERNAL STATIC METHOD Evaluate(rawValue AS USUAL, spec AS SqlCastExpressionContext, ;
        input AS SqlFieldDefinition, field AS SqlFieldDefinition, constantArithmetic AS LOGIC) AS USUAL
        IF SqlValue.IsUnknown(rawValue)
            IF input != NULL
                ValidateCastTypes(input:TypeCode, field:TypeCode)
            ENDIF
            IF spec:Nullable:HasValue .AND. !spec:Nullable:Value
                THROW SqlErrors.Create(SqlErrorCode.CastDoesNotAcceptNull, "CAST expression does not accept NULL values")
            ENDIF
            RETURN SqlValue.NullValue
        ENDIF
        SWITCH spec:TargetTypeToken
        CASE XTokenType.TYPE_CHAR
        CASE XTokenType.TYPE_VARCHAR
            VAR text := CastText(rawValue, input, constantArithmetic)
            VAR width := field:Width
            IF text:Length > width
                RETURN text:Substring(0, width)
            ELSEIF text:Length < width .AND. spec:TargetTypeToken == XTokenType.TYPE_CHAR
                RETURN text:PadRight(width)
            ENDIF
            RETURN text
        CASE XTokenType.TYPE_MEMO
            RETURN CastText(rawValue, input, constantArithmetic)
        CASE XTokenType.TYPE_DATE
        CASE XTokenType.TYPE_DATETIME
            VAR withTime := spec:TargetTypeToken == XTokenType.TYPE_DATETIME
            IF rawValue:IsDate
                VAR day := (DATE)rawValue
                IF !withTime
                    RETURN day
                ENDIF
                RETURN IIF(day:IsEmpty, DateTime.MinValue, (DateTime)day)
            ENDIF
            IF !rawValue:IsDateTime .AND. !SqlValue.IsTextType(UsualType(rawValue))
                THROW UnsupportedCast()
            ENDIF
            VAR stamp := IIF(rawValue:IsDateTime, (DateTime)rawValue, SqlDateConversion.ParseSqlDate(rawValue:ToString(), withTime))
            IF withTime
                RETURN stamp
            ENDIF
            RETURN DATE{stamp}
        END SWITCH
        IF rawValue:IsDate .OR. rawValue:IsDateTime
            THROW UnsupportedCast()
        ENDIF
        IF spec:TargetTypeToken == XTokenType.TYPE_LOGICAL
            IF rawValue:IsLogic
                RETURN rawValue
            ELSEIF rawValue:IsNumeric
                RETURN Convert.ToDouble(rawValue:Value) != 0.0
            ENDIF
            VAR flag := rawValue:ToString()
            RETURN flag:Length == 0 .OR. flag:StartsWith("T", StringComparison.OrdinalIgnoreCase) .OR. ;
                flag:StartsWith("Y", StringComparison.OrdinalIgnoreCase) .OR. flag:StartsWith(".T.", StringComparison.OrdinalIgnoreCase)
        ENDIF
        VAR money := spec:TargetTypeToken == XTokenType.TYPE_CURRENCY
        IF SqlValue.IsTextType(UsualType(rawValue))
            rawValue := CastNumber(rawValue:ToString(), money)
        ENDIF
        IF money
            RETURN SqlCurrency.FromNumber(rawValue)
        ENDIF
        VAR number := Convert.ToDouble(rawValue:Value, System.Globalization.CultureInfo.InvariantCulture)
        IF spec:TargetTypeToken == XTokenType.TYPE_INTEGER
            RETURN Convert.ToInt32(Math.Truncate(number))
        ENDIF
        // N, F and B apply the target scale on projection, after arithmetic and predicates.
        RETURN number

    // CAST reads a decimal prefix. Currency accepts a leading dollar sign
    // and stops before an exponent.
    PRIVATE STATIC INITONLY castNumberPattern := Regex{ ;
        "\A\s*(?<sign>\$)?(?<amount>[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+))(?<exponent>[Ee][+-]?[0-9]+)?"} AS Regex

    INTERNAL STATIC METHOD CastNumber(text AS STRING, money AS LOGIC) AS USUAL
        VAR parts := castNumberPattern:Match(text):Groups
        IF !parts["amount"]:Success .OR. (!money .AND. parts["sign"]:Success)
            RETURN 0
        ENDIF
        VAR amount := parts["amount"]:Value
        IF money
            IF Decimal.TryParse(amount, NumberStyles.Float, CultureInfo.InvariantCulture, OUT VAR number) .AND. ;
               SqlCurrency.InRange(SqlCurrency.RoundOperand(number))
                RETURN number
            ENDIF
            RETURN 0
        ENDIF
        RETURN Double.Parse(amount + parts["exponent"]:Value, NumberStyles.Float, CultureInfo.InvariantCulture)

    INTERNAL STATIC METHOD CastText(value AS USUAL, source AS SqlFieldDefinition, constantArithmetic AS LOGIC) AS STRING
        IF value:IsLogic
            RETURN IIF((LOGIC)value, "T", "F")
        ELSEIF value:IsDate
            RETURN DToC((DATE)value)
        ELSEIF value:IsDateTime
            VAR stamp := (DateTime)value
            VAR seconds := RuntimeState.GetValue<LOGIC>(Set.Seconds)
            VAR twelve := RuntimeState.GetValue<LONG>(Set.Hours) == 12
            VAR format := IIF(twelve, "hh:mm", "HH:mm") + IIF(seconds, ":ss", "") + IIF(twelve, " tt", "")
            VAR time := stamp:ToString(format, CultureInfo.InvariantCulture)
            IF stamp == DateTime.MinValue
                time := IIF(seconds, "  :  :  ", "  :  ") + IIF(twelve, " AM", "")
            ENDIF
            RETURN DToC(DATE{stamp}) + " " + time
        ELSEIF value:IsCurrency
            RETURN Convert.ToDecimal(value:Value, CultureInfo.InvariantCulture):ToString("F4", CultureInfo.InvariantCulture):Replace(c'.', (CHAR)RuntimeState.DecimalSep)
        ELSEIF value:IsNumeric .AND. source != NULL .AND. SqlKeySemantics.IsNumeric(source:TypeCode)
            VAR scale := IIF(constantArithmetic .AND. value:IsFloat, Math.Max((INT)RuntimeState.Decimals, (INT)source:Decimals), (INT)source:Decimals)
            RETURN VfpNumericText.Format((REAL8)value, 40, scale):TrimStart()
        ENDIF
        RETURN value:ToString()
END CLASS

END NAMESPACE
