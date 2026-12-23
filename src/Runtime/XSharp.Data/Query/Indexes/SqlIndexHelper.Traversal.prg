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
    /// <summary>
    /// Seeks the duplicate run equal to seekValue in the currently selected work
    /// area and invokes onMatch for each physical RecNo. Returns FALSE if index
    /// navigation could not reach the run endpoint (caller should fall back).
    /// </summary>
    PUBLIC STATIC METHOD TryCollectEqualitySeekRecNos(seekValue AS OBJECT, maxTraversal AS LONG, ;
        onMatch AS Action<LONG>, fieldName := "" AS STRING) AS LOGIC
        RETURN TryCollectEqualitySeekRecNos(seekValue, maxTraversal, onMatch, fieldName, 0)

    INTERNAL STATIC METHOD TryCollectEqualitySeekRecNos(seekValue AS OBJECT, maxTraversal AS LONG, ;
        onMatch AS Action<LONG>, fieldName AS STRING, fieldPos AS INT, reverse := FALSE AS LOGIC) AS LOGIC
        // Reverse a descending typed CDX walk to start at the physical first duplicate.
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. !SqlWorkarea.Seek(oRdd, seekValue, FALSE, reverse)
            RETURN FALSE
        ENDIF
        IF !oRdd:Found
            RETURN TRUE
        ENDIF

        // Fast 1-seek path for non-character keys: every matching entry in the
        // duplicate run has the exact same typed field value as the first match.
        IF !(seekValue IS STRING) .AND. !String.IsNullOrEmpty(fieldName)
            IF fieldPos == 0
                fieldPos := oRdd:FieldIndex(fieldName)
            ENDIF
            IF fieldPos > 0
                VAR firstVal := USUAL{oRdd:GetValue(fieldPos)}
                LOCAL traversed := 0 AS LONG
                DO WHILE traversed <= maxTraversal .AND. !oRdd:EoF .AND. !oRdd:BoF
                    VAR currentVal := USUAL{oRdd:GetValue(fieldPos)}
                    IF currentVal:IsNull .OR. !(currentVal == firstVal)
                        RETURN TRUE
                    ENDIF
                    onMatch((LONG)oRdd:RecNo)
                    IF !oRdd:Skip(IIF(reverse, -1, 1))
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                    ENDIF
                    traversed++
                ENDDO
                RETURN oRdd:EoF .OR. oRdd:BoF
            ENDIF
        ENDIF

        VAR firstRecNo := (LONG)oRdd:RecNo
        IF !SqlWorkarea.Seek(oRdd, seekValue, FALSE, TRUE)
            RETURN FALSE
        ENDIF
        IF !oRdd:Found
            RETURN FALSE
        ENDIF
        VAR lastRecNo := (LONG)oRdd:RecNo
        IF firstRecNo == lastRecNo
            onMatch(firstRecNo)
            RETURN TRUE
        ENDIF

        IF !SqlWorkarea.Seek(oRdd, seekValue, FALSE, FALSE)
            RETURN FALSE
        ENDIF
        IF !oRdd:Found .OR. (LONG)oRdd:RecNo != firstRecNo
            RETURN FALSE
        ENDIF

        // Skip(1) always advances to the next entry in the active order,
        // including when that order is descending.
        LOCAL dupTraversed := 0 AS LONG
        DO WHILE dupTraversed <= maxTraversal .AND. !oRdd:EoF .AND. !oRdd:BoF
            VAR physicalRecNo := (LONG)oRdd:RecNo
            onMatch(physicalRecNo)
            IF physicalRecNo == lastRecNo
                RETURN TRUE
            ENDIF
            IF !oRdd:Skip(1)
                RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
            ENDIF
            dupTraversed++
        ENDDO
        RETURN FALSE

    // The caller has verified that the tag covers the table and that the seek
    // can find every SQL match. Refine keys with the SQL predicate if needed.
    INTERNAL STATIC METHOD TryBuildEqualityBitmap(value AS OBJECT, recordCount AS LONG, ;
        matchesPredicate AS Func<LOGIC>) AS RecordBitmap
        VAR matches := RecordBitmap{}
        matches:Length := recordCount
        LOCAL valid := TRUE AS LOGIC
        LOCAL lastRecord := 0 AS LONG
        IF !TryCollectEqualitySeekRecNos(value, recordCount, { recNo =>
            IF recNo < 1 .OR. recNo > recordCount .OR. recNo == lastRecord
                valid := FALSE
            ELSEIF matchesPredicate == NULL .OR. matchesPredicate()
                matches:SetMatchState(recNo, RecordBitmap.RecordMatchState.Match)
            ENDIF
            lastRecord := recNo
        })
            RETURN NULL
        ENDIF
        RETURN IIF(valid, matches, NULL)

    INTERNAL STATIC METHOD PositionIndex(rdd AS IRdd, fromTop AS LOGIC, descending AS LOGIC, bounds AS SqlRangeBounds) AS VOID
        IF bounds != NULL
            VAR lower := fromTop != descending
            IF IIF(lower, bounds:HasLower, bounds:HasUpper)
                VAR op := IIF(lower, IIF(bounds:LowerInclusive, XTokenType.GTE, XTokenType.GT), ;
                    IIF(bounds:UpperInclusive, XTokenType.LTE, XTokenType.LT))
                VAR key := IIF(lower, bounds:LowerValue, bounds:UpperValue)
                VAR wasFound := rdd:Found
                TRY
                    IF !TryPositionRangeStart(rdd, key, op, descending, OUT VAR _)
                        THROW RddError{"Range seek failed on work area: " + rdd:Alias}
                    ENDIF
                FINALLY
                    rdd:Found := wasFound
                END TRY
                RETURN
            ENDIF
        ENDIF
        IF fromTop
            SqlWorkarea.GoTopChecked(rdd)
        ELSE
            SqlWorkarea.GoBottomChecked(rdd)
        ENDIF
        RETURN

    /// <summary>
    /// Positions the currently selected order at the starting entry of a
    /// range operator (&lt;, &lt;=, &gt;, &gt;=) and returns the skip direction.
    /// </summary>
    PRIVATE STATIC METHOD TryPositionRangeStart(oRdd AS IRdd, boundValue AS OBJECT, op AS XTokenType, ;
        descending AS LOGIC, skipDirection OUT LONG) AS LOGIC
        skipDirection := 0
        IF !descending
            SWITCH op
            CASE XTokenType.GTE
                IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
                RETURN TRUE
            CASE XTokenType.GT
                IF !SqlWorkarea.Seek(oRdd, boundValue, FALSE, TRUE)
                    RETURN FALSE
                ENDIF
                IF oRdd:Found
                    IF !oRdd:Skip(1)
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                    ENDIF
                ELSEIF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
                RETURN TRUE
            CASE XTokenType.LT
                IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, FALSE)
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
                RETURN TRUE
            CASE XTokenType.LTE
                IF !SqlWorkarea.Seek(oRdd, boundValue, FALSE, TRUE)
                    RETURN FALSE
                ENDIF
                IF !oRdd:Found
                    IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, FALSE)
                        RETURN FALSE
                    ENDIF
                    IF oRdd:EoF
                        IF !oRdd:GoBottom()
                            RETURN SqlWorkarea.NavigationFailure(oRdd, "GoBottom")
                        ENDIF
                    ELSEIF !oRdd:Skip(-1)
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                    ENDIF
                ENDIF
                skipDirection := -1
                RETURN TRUE
            END SWITCH
            RETURN FALSE
        ENDIF

        // Descending index: Top holds largest keys, Bottom holds smallest keys.
        // Seek(val, TRUE, TRUE) maps to internal Last=FALSE in DbfCdx, landing on
        // the smallest key >= val (or EOF if all keys are < val).
        SWITCH op
        CASE XTokenType.GTE
            IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            skipDirection := -1
            RETURN TRUE
        CASE XTokenType.GT
            IF !SqlWorkarea.Seek(oRdd, boundValue, FALSE, FALSE)
                RETURN FALSE
            ENDIF
            IF oRdd:Found
                IF !oRdd:Skip(-1)
                    RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                ENDIF
            ELSEIF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            skipDirection := -1
            RETURN TRUE
        CASE XTokenType.LT
            IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, TRUE)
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
            RETURN TRUE
        CASE XTokenType.LTE
            IF !SqlWorkarea.Seek(oRdd, boundValue, FALSE, FALSE)
                RETURN FALSE
            ENDIF
            IF !oRdd:Found
                IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, TRUE)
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
            skipDirection := 1
            RETURN TRUE
        END SWITCH
        RETURN FALSE

    /// <summary>
    /// Traverses a one-sided or two-sided bounded range on the currently active
    /// index order, invoking onMatch for each physical RecNo within the range.
    /// For two-sided ranges, always walks forward (Skip(+1)) and terminates
    /// immediately upon crossing the opposite boundary.
    /// </summary>
    PUBLIC STATIC METHOD TryCollectRangeRecNos( ;
        hasLower AS LOGIC, lowerValue AS OBJECT, lowerInclusive AS LOGIC, ;
        hasUpper AS LOGIC, upperValue AS OBJECT, upperInclusive AS LOGIC, ;
        descending AS LOGIC, fieldPos AS INT, maxTraversal AS LONG, ;
        compareToBound AS Func<USUAL, OBJECT, INT>, ;
        onMatch AS Action<LONG>, entriesScanned OUT LONG, ;
        getCurrentKey := NULL AS Func<USUAL>) AS LOGIC
        entriesScanned := 0
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. (!hasLower .AND. !hasUpper)
            RETURN FALSE
        ENDIF

        LOCAL startOp AS XTokenType
        LOCAL startValue AS OBJECT
        LOCAL stopValue := NULL AS OBJECT
        LOCAL stopOnGreater := FALSE AS LOGIC
        LOCAL stopInclusive := FALSE AS LOGIC

        IF hasLower .AND. hasUpper
            IF compareToBound == NULL .OR. (fieldPos <= 0 .AND. getCurrentKey == NULL)
                RETURN FALSE
            ENDIF
            IF !descending
                startOp := IIF(lowerInclusive, XTokenType.GTE, XTokenType.GT)
                startValue := lowerValue
                stopValue := upperValue
                stopOnGreater := TRUE
                stopInclusive := upperInclusive
            ELSE
                startOp := IIF(upperInclusive, XTokenType.LTE, XTokenType.LT)
                startValue := upperValue
                stopValue := lowerValue
                stopOnGreater := FALSE
                stopInclusive := lowerInclusive
            ENDIF
        ELSEIF hasLower
            startOp := IIF(lowerInclusive, XTokenType.GTE, XTokenType.GT)
            startValue := lowerValue
        ELSE
            startOp := IIF(upperInclusive, XTokenType.LTE, XTokenType.LT)
            startValue := upperValue
        ENDIF

        IF !TryPositionRangeStart(oRdd, startValue, startOp, descending, OUT VAR skipDirection)
            RETURN FALSE
        ENDIF
        RETURN CollectPositionedRange(oRdd, skipDirection, descending, maxTraversal, onMatch, OUT entriesScanned, ;
            fieldPos, getCurrentKey, stopValue, stopOnGreater, stopInclusive, compareToBound)

    INTERNAL STATIC METHOD CollectPositionedRange(oRdd AS IRdd, skipDirection AS LONG, descending AS LOGIC, ;
        maxTraversal AS LONG, onMatch AS Action<LONG>, entriesScanned OUT LONG, fieldPos := 0 AS INT, ;
        getCurrentKey := NULL AS Func<USUAL>, stopValue := NULL AS OBJECT, stopOnGreater := FALSE AS LOGIC, ;
        stopInclusive := FALSE AS LOGIC, compareToBound := NULL AS Func<USUAL, OBJECT, INT>) AS LOGIC
        entriesScanned := 0
        LOCAL movingTowardSmaller := (!descending .AND. skipDirection < 0) .OR. ;
                                     (descending .AND. skipDirection > 0) AS LOGIC

        DO WHILE !oRdd:EoF .AND. !oRdd:BoF
            IF entriesScanned >= maxTraversal
                RETURN FALSE
            ENDIF
            entriesScanned++

            IF getCurrentKey != NULL .OR. fieldPos > 0
                VAR currentVal := IIF(getCurrentKey != NULL, getCurrentKey(), USUAL{oRdd:GetValue(fieldPos)})
                IF IsNil(currentVal) .OR. currentVal:IsNull
                    // NULL keys sort before all non-NULL values in CDX.
                    IF movingTowardSmaller
                        EXIT
                    ENDIF
                    IF !oRdd:Skip(skipDirection)
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                    ENDIF
                    LOOP
                ENDIF
                IF stopValue != NULL
                    LOCAL cmp := compareToBound(currentVal, stopValue) AS INT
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

    /// <summary>
    /// Collects physical RecNos for NULL entries on the currently active nullable
    /// CDX tag in O(K) time. CDX encodes NULL keys with leading marker byte 0x00
    /// (sorting strictly before non-NULL 0x80 keys), so NULLs sit contiguously at
    /// GoTop() on ascending tags and GoBottom() on descending tags.
    /// </summary>
    PUBLIC STATIC METHOD TryCollectNullRecNos(descending AS LOGIC, fieldPos AS INT, ;
        maxTraversal AS LONG, onMatch AS Action<LONG>, entriesScanned OUT LONG) AS LOGIC
        entriesScanned := 0
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. fieldPos <= 0
            RETURN FALSE
        ENDIF
        LOCAL skipDirection := IIF(descending, -1, 1) AS LONG
        IF !descending
            IF !oRdd:GoTop()
                RETURN SqlWorkarea.NavigationFailure(oRdd, "GoTop")
            ENDIF
        ELSE
            IF !oRdd:GoBottom()
                RETURN SqlWorkarea.NavigationFailure(oRdd, "GoBottom")
            ENDIF
        ENDIF

        DO WHILE !oRdd:EoF .AND. !oRdd:BoF
            IF entriesScanned >= maxTraversal
                RETURN FALSE
            ENDIF
            entriesScanned++

            VAR currentVal := USUAL{oRdd:GetValue(fieldPos)}
            IF !IsNil(currentVal) .AND. !currentVal:IsNull
                EXIT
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
