//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System.Globalization
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql
INTERNAL STATIC CLASS SqlDateTime
    STATIC METHOD Parse(cCharacterExpression AS STRING) AS System.DateTime
        IF String.IsNullOrEmpty(cCharacterExpression)
            RETURN DateTime.MinValue
        ENDIF

        LOCAL lcInput := SqlDateTime.NormalizeWhitespace(cCharacterExpression) AS STRING
        LOCAL ldResult AS System.DateTime

        IF SqlDateTime.TryParseVfpDateTime(lcInput, OUT ldResult)
            RETURN ldResult
        ENDIF

        IF DateTime.TryParse(lcInput, CultureInfo.InvariantCulture, DateTimeStyles.None, OUT ldResult)
            RETURN ldResult
        ENDIF

        RETURN DateTime.MinValue

    STATIC METHOD NormalizeWhitespace(tcInput AS STRING) AS STRING
        IF String.IsNullOrEmpty(tcInput)
            RETURN tcInput
        ENDIF

        LOCAL lcResult := tcInput:Trim() AS STRING
        LOCAL aWhitespaceChars := <CHAR>{c' ', c'\t', c'\n', c'\r'} AS CHAR[]
        LOCAL lcNormalized := "" AS STRING
        LOCAL lInWhitespace := FALSE AS LOGIC

        FOREACH cChar AS CHAR IN lcResult
            IF Array.IndexOf(aWhitespaceChars, cChar) >= 0
                IF !lInWhitespace
                    lcNormalized += " "
                    lInWhitespace := TRUE
                ENDIF
            ELSE
                lcNormalized += cChar:ToString()
                lInWhitespace := FALSE
            ENDIF
        NEXT

        RETURN lcNormalized:Trim()
    END METHOD

    STATIC METHOD TryParseVfpDateTime(tcInput AS STRING, result OUT System.DateTime) AS LOGIC
        LOCAL culture := CultureInfo.InvariantCulture AS CultureInfo
        LOCAL lHours := RuntimeState.GetValue<LONG>(Set.Hours) AS LONG
        LOCAL lSeconds := RuntimeState.GetValue<LOGIC>(Set.Seconds) AS LOGIC

        // Generate time formats
        LOCAL aTimeFormats := GetTimeFormatsForParsing(lHours, lSeconds) AS STRING[]
        LOCAL aAllDateFormats := GetAllFlexibleDateFormats() AS STRING[]

        // vfp format
        LOCAL aSpecialFormats := GetVfpSpecialFormats() AS STRING[]
        FOREACH format AS STRING IN aSpecialFormats
            IF DateTime.TryParseExact(tcInput, format, culture, DateTimeStyles.None, OUT result)
                RETURN TRUE
            ENDIF
        NEXT

        // Just date first
        FOREACH dateFormat AS STRING IN aAllDateFormats
            IF DateTime.TryParseExact(tcInput, dateFormat, culture, DateTimeStyles.None, OUT result)
                RETURN TRUE
            ENDIF
        NEXT

        // date + time (with space)
        FOREACH dateFormat AS STRING IN aAllDateFormats
            FOREACH timeFormat AS STRING IN aTimeFormats
                LOCAL combinedFormat := i"{dateFormat} {timeFormat}" AS STRING
                IF DateTime.TryParseExact(tcInput, combinedFormat, culture, DateTimeStyles.None, OUT result)
                    RETURN TRUE
                ENDIF
            NEXT
        NEXT

        // date + time (no space)
        FOREACH dateFormat AS STRING IN aAllDateFormats
            FOREACH timeFormat AS STRING IN aTimeFormats
                LOCAL combinedFormat := i"{dateFormat}{timeFormat}" AS STRING
                IF DateTime.TryParseExact(tcInput, combinedFormat, culture, DateTimeStyles.None, OUT result)
                    RETURN TRUE
                ENDIF
            NEXT
        NEXT

        result := DateTime.MinValue
        RETURN FALSE
    END METHOD

    STATIC METHOD GetVfpSpecialFormats() AS STRING[]
        LOCAL aFormats := List<STRING>{} AS List<STRING>

        // just date
        aFormats:Add("yyyyMMdd")        // "20250813"

        // date + time
        aFormats:Add("yyyyMMddHHmmss")  // "20250813143045"

        // Fecha + hora sin segundos
        aFormats:Add("yyyyMMddHHmm")    // "202508131430"

        // ISO format
        aFormats:Add("yyyyMMddTHHmmss") // "20250813T143045"
        aFormats:Add("yyyyMMddTHHmm")   // "20250813T1430"

        // Standard ISO
        aFormats:Add("yyyy-MM-ddTHH:mm:ss")     // "2025-08-13T14:30:45"
        aFormats:Add("yyyy-MM-ddTHH:mm")        // "2025-08-13T14:30"
        aFormats:Add("yyyy-MM-dd HH:mm:ss")     // "2025-08-13 14:30:45"
        aFormats:Add("yyyy-MM-dd HH:mm")        // "2025-08-13 14:30"
        aFormats:Add("yyyy-MM-dd")              // "2025-08-13"

        // VFP supported format
        aFormats:Add("yyyyMMddHHmmssfff")       // Con milisegundos
        aFormats:Add("yyyyMMddTHHmmssfff")      // Con T y milisegundos

        RETURN aFormats:ToArray()
    END METHOD

    STATIC METHOD GetAllFlexibleDateFormats() AS STRING[]
        LOCAL aFormats := List<STRING>{} AS List<STRING>
        LOCAL aSeparators := <STRING>{"/", "-", "."} AS STRING[]
        LOCAL aYearFormats := <STRING>{"yyyy", "yy"} AS STRING[]

        FOREACH separator AS STRING IN aSeparators
            FOREACH yearFormat AS STRING IN aYearFormats
                // AMERICAN (MM/dd/yyyy)
                aFormats:Add(i"MM{separator}dd{separator}{yearFormat}")
                aFormats:Add(i"M{separator}dd{separator}{yearFormat}")
                aFormats:Add(i"MM{separator}d{separator}{yearFormat}")
                aFormats:Add(i"M{separator}d{separator}{yearFormat}")

                // EUROPEAN (dd/MM/yyyy)
                aFormats:Add(i"dd{separator}MM{separator}{yearFormat}")
                aFormats:Add(i"d{separator}MM{separator}{yearFormat}")
                aFormats:Add(i"dd{separator}M{separator}{yearFormat}")
                aFormats:Add(i"d{separator}M{separator}{yearFormat}")

                // ISO (yyyy/MM/dd)
                aFormats:Add(i"{yearFormat}{separator}MM{separator}dd")
                aFormats:Add(i"{yearFormat}{separator}M{separator}dd")
                aFormats:Add(i"{yearFormat}{separator}MM{separator}d")
                aFormats:Add(i"{yearFormat}{separator}M{separator}d")
            NEXT
        NEXT

        RETURN aFormats:ToArray()
    END METHOD

    STATIC METHOD GetDateFormatsForParsing(tcDateFormat AS STRING, tcSeparator AS STRING, tlCentury AS LOGIC) AS STRING[]
        LOCAL aFormats := List<STRING>{} AS List<STRING>

        // Include always year formats for flexibility
        LOCAL aYearFormats := <STRING>{"yyyy", "yy"} AS STRING[]

        SWITCH tcDateFormat:ToUpper()
        // AMERICAN
        CASE "MM/DD/YY"
        CASE "MM/DD/YYYY"
        // USA, MDY
        CASE "MM-DD-YY"
        CASE "MM-DD-YYYY"
            FOREACH yearFormat AS STRING IN aYearFormats
                aFormats:Add(i"MM{tcSeparator}dd{tcSeparator}{yearFormat}")
                aFormats:Add(i"M{tcSeparator}dd{tcSeparator}{yearFormat}")
                aFormats:Add(i"MM{tcSeparator}d{tcSeparator}{yearFormat}")
                aFormats:Add(i"M{tcSeparator}d{tcSeparator}{yearFormat}")
            NEXT
        // BRITISH, FRENCH, DMY
        CASE "DD/MM/YY"
        CASE "DD/MM/YYYY"
            FOREACH yearFormat AS STRING IN aYearFormats
                aFormats:Add(i"dd{tcSeparator}MM{tcSeparator}{yearFormat}")
                aFormats:Add(i"d{tcSeparator}MM{tcSeparator}{yearFormat}")
                aFormats:Add(i"dd{tcSeparator}M{tcSeparator}{yearFormat}")
                aFormats:Add(i"d{tcSeparator}M{tcSeparator}{yearFormat}")
            NEXT
        // GERMAN
        CASE "DD.MM.YY"
        CASE "DD.MM.YYYY"
        // ITALIAN
        CASE "DD-MM-YY"
        CASE "DD-MM-YYYY"
            FOREACH yearFormat AS STRING IN aYearFormats
                aFormats:Add(i"dd{tcSeparator}MM{tcSeparator}{yearFormat}")
                aFormats:Add(i"d{tcSeparator}MM{tcSeparator}{yearFormat}")
                aFormats:Add(i"dd{tcSeparator}M{tcSeparator}{yearFormat}")
                aFormats:Add(i"d{tcSeparator}M{tcSeparator}{yearFormat}")
            NEXT

        // ANSI
        CASE "YY.MM.DD"
        CASE "YYYY.MM.DD"
        // JAPAN, TAIWAN, YMD
        CASE "YY/MM/DD"
        CASE "YYYY/MM/DD"
            FOREACH yearFormat AS STRING IN aYearFormats
                aFormats:Add(i"{yearFormat}{tcSeparator}MM{tcSeparator}dd")
                aFormats:Add(i"{yearFormat}{tcSeparator}M{tcSeparator}dd")
                aFormats:Add(i"{yearFormat}{tcSeparator}MM{tcSeparator}d")
                aFormats:Add(i"{yearFormat}{tcSeparator}M{tcSeparator}d")
            NEXT
        OTHERWISE
            // Default to AMERICAN (MM/DD/YY[YY])
            FOREACH yearFormat AS STRING IN aYearFormats
                aFormats:Add(i"MM{tcSeparator}dd{tcSeparator}{yearFormat}")
                aFormats:Add(i"M{tcSeparator}d{tcSeparator}{yearFormat}")
            NEXT
        END SWITCH

        RETURN aFormats:ToArray()
    END METHOD

    STATIC METHOD GetTimeFormatsForParsing(tlHours AS LONG, tlSeconds AS LOGIC) AS STRING[]
        LOCAL aFormats := List<STRING>{} AS List<STRING>

        IF tlSeconds
            aFormats:Add("HH:mm:ss")
            aFormats:Add("H:mm:ss")

            // Formato 12 horas
            aFormats:Add("hh:mm:ss tt")
            aFormats:Add("h:mm:ss tt")
            aFormats:Add("hh:mm:ss t")
            aFormats:Add("h:mm:ss t")
        ELSE
            aFormats:Add("HH:mm")
            aFormats:Add("H:mm")

            // Formato 12 horas
            aFormats:Add("hh:mm tt")
            aFormats:Add("h:mm tt")
            aFormats:Add("hh:mm t")
            aFormats:Add("h:mm t")
        ENDIF

        RETURN aFormats:ToArray()
    END METHOD

END CLASS
END NAMESPACE
