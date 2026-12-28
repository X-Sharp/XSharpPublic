//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlFieldWidening
    INTERNAL STATIC METHOD TryWiden(firstField AS SqlFieldDefinition, secondField AS SqlFieldDefinition, ;
        merged OUT SqlFieldDefinition) AS LOGIC
        merged := NULL
        IF firstField == NULL .OR. secondField == NULL
            RETURN FALSE
        ENDIF
        LOCAL firstCode := firstField:TypeCode AS STRING
        LOCAL secondCode := secondField:TypeCode AS STRING
        IF String.IsNullOrEmpty(firstCode) .OR. String.IsNullOrEmpty(secondCode)
            RETURN FALSE
        ENDIF

        LOCAL firstFlags := (LONG)firstField:Flags AS LONG
        LOCAL secondFlags := (LONG)secondField:Flags AS LONG
        LOCAL mergedFlags := firstFlags | (secondFlags & (LONG)DBFFieldFlags.Nullable) AS LONG

        LOCAL firstText := firstCode == "C" .OR. firstCode == "V" .OR. firstCode == "M" AS LOGIC
        LOCAL secondText := secondCode == "C" .OR. secondCode == "V" .OR. secondCode == "M" AS LOGIC
        IF firstText .AND. secondText
            IF firstCode == "M" .OR. secondCode == "M"
                merged := SqlFieldDefinition{firstField:Name, "M", 4, 0, firstField:Name, mergedFlags}
                RETURN TRUE
            ENDIF
            LOCAL maxWidth := Math.Max((INT)firstField:Width, (INT)secondField:Width) AS INT
            VAR fox := RuntimeState.Dialect == XSharpDialect.FoxPro
            IF !fox .AND. maxWidth > 254
                merged := SqlFieldDefinition{firstField:Name, "M", 4, 0, firstField:Name, mergedFlags}
            ELSE
                LOCAL textType := IIF(firstCode == "V" .OR. secondCode == "V", "V", "C") AS STRING
                merged := SqlFieldDefinition{firstField:Name, textType, IIF(fox, maxWidth, Math.Max(1, maxWidth)), 0, firstField:Name, mergedFlags}
            ENDIF
            RETURN TRUE
        ENDIF

        LOCAL firstNumeric := SqlKeySemantics.IsNumeric(firstCode) AS LOGIC
        LOCAL secondNumeric := SqlKeySemantics.IsNumeric(secondCode) AS LOGIC
        IF firstNumeric .AND. secondNumeric
            IF firstCode == "I" .AND. secondCode == "I"
                merged := SqlFieldDefinition{firstField:Name, "I", 4, 0, firstField:Name, mergedFlags}
                RETURN TRUE
            ENDIF
            IF firstCode == "Y" .AND. secondCode == "Y"
                merged := SqlFieldDefinition{firstField:Name, "Y", 8, 4, firstField:Name, mergedFlags}
                RETURN TRUE
            ENDIF
            IF (firstCode == "B" .AND. (secondCode == "I" .OR. secondCode == "B")) .OR. ;
               (firstCode == "I" .AND. secondCode == "B")
                merged := SqlFieldDefinition{firstField:Name, "B", 8, Math.Max(firstField:Decimals, secondField:Decimals), firstField:Name, mergedFlags}
                RETURN TRUE
            ENDIF
            LOCAL w1 := IIF(firstCode == "I", 11, IIF(firstCode == "Y", 16, (INT)firstField:Width)) AS INT
            LOCAL d1 := IIF(firstCode == "I", 0, IIF(firstCode == "Y", 4, (INT)firstField:Decimals)) AS INT
            LOCAL w2 := IIF(secondCode == "I", 11, IIF(secondCode == "Y", 16, (INT)secondField:Width)) AS INT
            LOCAL d2 := IIF(secondCode == "I", 0, IIF(secondCode == "Y", 4, (INT)secondField:Decimals)) AS INT
            LOCAL int1 := w1 - IIF(d1 > 0, d1 + 1, 0) AS INT
            LOCAL int2 := w2 - IIF(d2 > 0, d2 + 1, 0) AS INT
            LOCAL mergedDec := Math.Max(d1, d2) AS INT
            LOCAL mergedInt := Math.Max(int1, int2) AS INT
            LOCAL mergedWidth := Math.Min(20, mergedInt + IIF(mergedDec > 0, mergedDec + 1, 0)) AS INT
            mergedWidth := Math.Max(mergedWidth, mergedDec + IIF(mergedDec > 0, 2, 1))
            merged := SqlFieldDefinition{firstField:Name, "N", mergedWidth, mergedDec, firstField:Name, mergedFlags}
            RETURN TRUE
        ENDIF

        IF (firstCode == "D" .OR. firstCode == "T") .AND. (secondCode == "D" .OR. secondCode == "T")
            LOCAL temporalType := IIF(firstCode == "T" .OR. secondCode == "T", "T", "D") AS STRING
            merged := SqlFieldDefinition{firstField:Name, temporalType, 8, 0, firstField:Name, mergedFlags}
            RETURN TRUE
        ENDIF

        IF (firstCode == "Q" .OR. firstCode == "W") .AND. (secondCode == "Q" .OR. secondCode == "W")
            IF firstCode == "W" .OR. secondCode == "W"
                merged := SqlFieldDefinition{firstField:Name, "W", 4, 0, firstField:Name, mergedFlags}
            ELSE
                LOCAL maxBin := Math.Max((INT)firstField:Width, (INT)secondField:Width) AS INT
                IF maxBin > 254
                    merged := SqlFieldDefinition{firstField:Name, "W", 4, 0, firstField:Name, mergedFlags}
                ELSE
                    merged := SqlFieldDefinition{firstField:Name, "Q", Math.Max(1, maxBin), 0, firstField:Name, mergedFlags}
                ENDIF
            ENDIF
            RETURN TRUE
        ENDIF

        IF firstCode == secondCode
            merged := SqlFieldDefinition{firstField:Name, firstCode, firstField:Width, firstField:Decimals, firstField:Name, mergedFlags}
            RETURN TRUE
        ENDIF
        RETURN FALSE
END CLASS

END NAMESPACE
