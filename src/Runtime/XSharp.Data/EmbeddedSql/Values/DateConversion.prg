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

INTERNAL STATIC CLASS SqlDateConversion
    // INSERT and CAST use SET DATE. The general conversion helper also tries other date orders.
    PRIVATE STATIC INITONLY insertDatePattern := Regex{ ;
        "\A(?<caret>\^)?(?<first>[0-9]{1,4})[./ -](?<second>[0-9]{1,2})(?:[./ -](?<third>[0-9]{0,4}))?(?:[ T](?<time>.+))?\z"} AS Regex
    PRIVATE STATIC INITONLY insertTimePattern := Regex{ ;
        "\A(?<hour>[0-9]{1,2})(?::(?<minute>[0-9]{1,2})(?::(?<second>[0-9]{1,2})(?:\.[0-9]+)?)?)? *(?<period>[AaPp][Mm]?)?Z?\z"} AS Regex

    INTERNAL STATIC METHOD ParseSqlDate(text AS STRING, withTime AS LOGIC) AS DateTime
        IF String.IsNullOrWhiteSpace(text)
            RETURN DateTime.MinValue
        ENDIF
        text := text:Trim()
        VAR parts := insertDatePattern:Match(text)
        IF !parts:Success
            RETURN IIF(withTime, InsertTime(DateTime{1899, 12, 30}, text), DateTime.MinValue)
        ENDIF
        VAR dayValue := InsertCalendarDate(parts:Groups)
        IF !parts:Groups["time"]:Success
            RETURN dayValue
        ENDIF
        IF !withTime .OR. dayValue == DateTime.MinValue
            RETURN DateTime.MinValue
        ENDIF
        RETURN InsertTime(dayValue, parts:Groups["time"]:Value:TrimStart())

    PRIVATE STATIC METHOD InsertCalendarDate(parts AS GroupCollection) AS DateTime
        VAR first := parts["first"]:Value
        VAR second := parts["second"]:Value
        VAR third := parts["third"]:Value
        VAR order := RuntimeState.DateFormat[0]
        IF parts["caret"]:Success
            order := c'Y'
        ENDIF
        VAR yearText := IIF(order == c'Y', first, third)
        VAR dayText := IIF(order == c'D', first, IIF(order == c'Y', third, second))
        VAR monthText := IIF(order == c'M', first, second)
        IF dayText:Length == 0 .OR. dayText:Length > 2 .OR. monthText:Length > 2
            RETURN DateTime.MinValue
        ENDIF
        VAR dayNumber := Int32.Parse(dayText, CultureInfo.InvariantCulture)
        VAR monthNumber := Int32.Parse(monthText, CultureInfo.InvariantCulture)
        VAR yearNumber := IIF(yearText:Length == 0, DateTime.Today:Year, Int32.Parse(yearText, CultureInfo.InvariantCulture))
        // ConDateTime expands short years using SET EPOCH.
        IF yearText:Length <= 2
            RETURN ConDateTime((DWORD)yearNumber, (DWORD)monthNumber, (DWORD)dayNumber)
        ENDIF
        IF yearNumber == 0 .OR. monthNumber < 1 .OR. monthNumber > 12 .OR. dayNumber < 1 .OR. ;
                dayNumber > DateTime.DaysInMonth(yearNumber, monthNumber)
            RETURN DateTime.MinValue
        ENDIF
        RETURN DateTime{yearNumber, monthNumber, dayNumber}

    PRIVATE STATIC METHOD InsertTime(dayValue AS DateTime, text AS STRING) AS DateTime
        VAR match := insertTimePattern:Match(text)
        IF !match:Success
            RETURN DateTime.MinValue
        ENDIF
        VAR parts := match:Groups
        VAR hours := Int32.Parse(parts["hour"]:Value, CultureInfo.InvariantCulture)
        Int32.TryParse(parts["minute"]:Value, OUT VAR minutes)
        Int32.TryParse(parts["second"]:Value, OUT VAR seconds)
        IF parts["period"]:Success
            IF hours < 1 .OR. hours > 12
                RETURN DateTime.MinValue
            ENDIF
            VAR pm := parts["period"]:Value:StartsWith("P", StringComparison.OrdinalIgnoreCase)
            hours := hours % 12 + IIF(pm, 12, 0)
        ENDIF
        IF hours > 23 .OR. minutes > 59 .OR. seconds > 59
            RETURN DateTime.MinValue
        ENDIF
        RETURN dayValue:Add(TimeSpan{hours, minutes, seconds})
END CLASS

END NAMESPACE
