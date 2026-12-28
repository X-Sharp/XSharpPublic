//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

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
