//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL STATIC CLASS SqlIndexHelper
    INTERNAL STATIC METHOD BuildNextAsciiPrefix(prefix AS STRING) AS STRING
        LOCAL nextLastChar := (CHAR)((INT)prefix[prefix:Length - 1] + 1) AS CHAR
        RETURN prefix:Substring(0, prefix:Length - 1) + nextLastChar:ToString()

    /// <summary>
    /// Performs a single-seek bounded ASCII prefix scan on a fixed-width
    /// MACHINE-collated Character tag (simple field, expression, or composite key).
    /// Pads the search bounds with NUL (0x00) to full key width so DbfCdx
    /// bypasses partial-key padding and captures every key starting with prefix.
    /// </summary>
    PUBLIC STATIC METHOD TryCollectPrefixRangeRecNos(prefix AS STRING, keyLength AS INT, ;
        descending AS LOGIC, fieldPos AS INT, maxTraversal AS LONG, ;
        onMatch AS Action<LONG>, entriesScanned OUT LONG, ;
        getCurrentKey := NULL AS Func<USUAL>) AS LOGIC
        entriesScanned := 0
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. String.IsNullOrEmpty(prefix) .OR. prefix:Length > keyLength .OR. ;
           (fieldPos <= 0 .AND. getCurrentKey == NULL)
            RETURN FALSE
        ENDIF

        IF !descending
            LOCAL lowerKey := prefix:PadRight(keyLength, c'\0') AS STRING
            IF !SqlWorkarea.Seek(oRdd, lowerKey, TRUE, FALSE)
                RETURN FALSE
            ENDIF
        ELSE
            LOCAL upperPrefix := BuildNextAsciiPrefix(prefix) AS STRING
            LOCAL upperKey := upperPrefix:PadRight(keyLength, c'\0') AS STRING
            IF !SqlWorkarea.Seek(oRdd, upperKey, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            IF oRdd:EoF
                IF !oRdd:GoTop()
                    RETURN SqlWorkarea.NavigationFailure(oRdd, "GoTop")
                ENDIF
            ELSEIF !oRdd:Skip(1)
                RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
            ENDIF
        ENDIF

        DO WHILE !oRdd:EoF .AND. !oRdd:BoF
            IF entriesScanned >= maxTraversal
                RETURN FALSE
            ENDIF
            entriesScanned++

            VAR currentVal := IIF(getCurrentKey != NULL, getCurrentKey(), USUAL{oRdd:GetValue(fieldPos)})
            IF IsNil(currentVal) .OR. currentVal:IsNull
                IF descending
                    EXIT
                ENDIF
                IF !oRdd:Skip(1)
                    RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                ENDIF
                LOOP
            ENDIF

            LOCAL text := currentVal:ToString() AS STRING
            IF !text:StartsWith(prefix, StringComparison.Ordinal)
                EXIT
            ENDIF

            VAR physicalRecNo := (LONG)oRdd:RecNo
            IF physicalRecNo < 1 .OR. physicalRecNo > maxTraversal
                RETURN FALSE
            ENDIF
            onMatch(physicalRecNo)
            IF !oRdd:Skip(1)
                RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
            ENDIF
        ENDDO
        RETURN TRUE

    /// <summary>
    /// Traverses a one-sided or two-sided range over the fixed-width leading ASCII
    /// prefix segment of a MACHINE-collated composite Character tag, padding every
    /// seek bound to full tag keyLength to bypass partial-key CDX padding.
    /// </summary>
    PUBLIC STATIC METHOD TryCollectCompositePrefixRangeRecNos( ;
        hasLower AS LOGIC, lowerPrefix AS STRING, lowerInclusive AS LOGIC, ;
        hasUpper AS LOGIC, upperPrefix AS STRING, upperInclusive AS LOGIC, ;
        prefixWidth AS INT, keyLength AS INT, descending AS LOGIC, ;
        maxTraversal AS LONG, getCurrentKey AS Func<USUAL>, ;
        onMatch AS Action<LONG>, entriesScanned OUT LONG) AS LOGIC
        entriesScanned := 0
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. (!hasLower .AND. !hasUpper) .OR. prefixWidth <= 0 .OR. ;
           keyLength <= prefixWidth .OR. getCurrentKey == NULL
            RETURN FALSE
        ENDIF

        LOCAL skipDirection := 1 AS LONG
        LOCAL stopPrefix := NULL AS STRING
        LOCAL stopOnGreater := FALSE AS LOGIC
        LOCAL stopInclusive := FALSE AS LOGIC

        IF hasLower .AND. hasUpper
            IF !descending
                LOCAL seekPrefix := IIF(lowerInclusive, lowerPrefix, BuildNextAsciiPrefix(lowerPrefix)) AS STRING
                IF !SqlWorkarea.Seek(oRdd, seekPrefix:PadRight(keyLength, c'\0'), TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
                stopPrefix := upperPrefix
                stopOnGreater := TRUE
                stopInclusive := upperInclusive
            ELSE
                LOCAL seekPrefix := IIF(upperInclusive, BuildNextAsciiPrefix(upperPrefix), upperPrefix) AS STRING
                IF !SqlWorkarea.Seek(oRdd, seekPrefix:PadRight(keyLength, c'\0'), TRUE, TRUE)
                    RETURN FALSE
                ENDIF
                IF oRdd:EoF
                    IF !oRdd:GoTop()
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "GoTop")
                    ENDIF
                ELSEIF !oRdd:Skip(1)
                    RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                ENDIF
                skipDirection := 1
                stopPrefix := lowerPrefix
                stopOnGreater := FALSE
                stopInclusive := lowerInclusive
            ENDIF
        ELSEIF hasLower
            LOCAL seekPrefix := IIF(lowerInclusive, lowerPrefix, BuildNextAsciiPrefix(lowerPrefix)) AS STRING
            IF !descending
                IF !SqlWorkarea.Seek(oRdd, seekPrefix:PadRight(keyLength, c'\0'), TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
            ELSE
                IF !SqlWorkarea.Seek(oRdd, seekPrefix:PadRight(keyLength, c'\0'), TRUE, TRUE)
                    RETURN FALSE
                ENDIF
                skipDirection := -1
            ENDIF
        ELSE
            LOCAL seekPrefix := IIF(upperInclusive, BuildNextAsciiPrefix(upperPrefix), upperPrefix) AS STRING
            IF !descending
                IF !SqlWorkarea.Seek(oRdd, seekPrefix:PadRight(keyLength, c'\0'), TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                IF oRdd:EoF
                    IF !oRdd:GoBottom()
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "GoBottom")
                    ENDIF
                ELSEIF !oRdd:Skip(-1)
                    RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                ENDIF
                skipDirection := -1
            ELSE
                IF !SqlWorkarea.Seek(oRdd, seekPrefix:PadRight(keyLength, c'\0'), TRUE, TRUE)
                    RETURN FALSE
                ENDIF
                IF oRdd:EoF
                    IF !oRdd:GoTop()
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "GoTop")
                    ENDIF
                ELSEIF !oRdd:Skip(1)
                    RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                ENDIF
                skipDirection := 1
            ENDIF
        ENDIF

        DO WHILE !oRdd:EoF .AND. !oRdd:BoF
            IF entriesScanned >= maxTraversal
                RETURN FALSE
            ENDIF
            entriesScanned++

            IF stopPrefix != NULL
                VAR currentVal := getCurrentKey()
                IF IsNil(currentVal) .OR. currentVal:IsNull
                    RETURN FALSE
                ENDIF
                LOCAL fullText := currentVal:ToString() AS STRING
                LOCAL currentPrefix := IIF(fullText:Length >= prefixWidth, fullText:Substring(0, prefixWidth), fullText) AS STRING
                LOCAL cmp := String.Compare(currentPrefix, stopPrefix, StringComparison.Ordinal) AS INT
                IF stopOnGreater
                    IF (stopInclusive .AND. cmp > 0) .OR. (!stopInclusive .AND. cmp >= 0)
                        EXIT
                    ENDIF
                ELSE
                    IF (stopInclusive .AND. cmp < 0) .OR. (!stopInclusive .AND. cmp <= 0)
                        EXIT
                    ENDIF
                ENDIF
            ENDIF

            VAR physicalRecNo := (LONG)oRdd:RecNo
            IF physicalRecNo < 1 .OR. physicalRecNo > maxTraversal
                RETURN FALSE
            ENDIF
            onMatch(physicalRecNo)
            IF !oRdd:Skip(skipDirection)
                RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
            ENDIF
        ENDDO
        RETURN TRUE
END CLASS

END NAMESPACE
