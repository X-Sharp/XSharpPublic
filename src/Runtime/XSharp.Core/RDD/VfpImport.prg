//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Globalization
USING System.Text.RegularExpressions
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.RDD.Support

INTERNAL STATIC CLASS VfpImport
    PRIVATE STATIC INITONLY numberPrefix := Regex{ ;
        "\A\s*(\$)?([+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+))(?:[Ee][+-]?[0-9]+)?"} AS Regex

    // Only CSV currency accepts a dollar sign and stops at the exponent.
    PRIVATE STATIC METHOD Prefix(text AS STRING, csvCurrency AS LOGIC) AS STRING
        VAR prefix := numberPrefix:Match(text)
        IF !prefix:Success .OR. (!csvCurrency .AND. prefix:Groups[1]:Success)
            RETURN ""
        ENDIF
        RETURN IIF(csvCurrency, prefix:Groups[2]:Value, prefix:Value)

    // FoxPro APPEND FROM reads a numeric prefix. Return NULL for nonnumeric destinations.
    INTERNAL STATIC METHOD ParseNumber(text AS STRING, target AS DbFieldType, csv AS LOGIC) AS OBJECT
        SWITCH target
        CASE DbFieldType.Currency
            VAR style := IIF(csv, NumberStyles.AllowLeadingSign | NumberStyles.AllowDecimalPoint, NumberStyles.Float)
            IF !Decimal.TryParse(text, style, CultureInfo.InvariantCulture, OUT VAR amount) .AND. ;
                    !Decimal.TryParse(Prefix(text, csv), NumberStyles.Float, CultureInfo.InvariantCulture, OUT amount)
                RETURN 0m
            ENDIF
            amount := Math.Round(amount, 4, MidpointRounding.AwayFromZero)
            RETURN IIF(amount >= -922337203685477.5808m .AND. amount <= 922337203685477.5807m, amount, 0m)
        CASE DbFieldType.Integer
        CASE DbFieldType.Number
        CASE DbFieldType.Float
        CASE DbFieldType.Double
            IF !System.Double.TryParse(text, NumberStyles.Float, CultureInfo.InvariantCulture, OUT VAR number) .OR. ;
                    System.Double.IsNaN(number) .OR. System.Double.IsInfinity(number)
                VAR token := Prefix(text, FALSE)
                IF token:Length == 0
                    RETURN 0
                ENDIF
                IF !System.Double.TryParse(token, NumberStyles.Float, CultureInfo.InvariantCulture, OUT number) .OR. ;
                        System.Double.IsInfinity(number)
                    RETURN IIF(target == DbFieldType.Integer, Int32.MinValue, 0)
                ENDIF
            ENDIF
            IF target == DbFieldType.Integer
                number := Math.Truncate(number)
                RETURN IIF(number >= Int32.MinValue .AND. number <= Int32.MaxValue, (INT)number, Int32.MinValue)
            ENDIF
            RETURN number
        END SWITCH
        RETURN NULL
END CLASS

END NAMESPACE
