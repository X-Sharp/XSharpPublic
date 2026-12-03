//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Query

/// <summary>
/// Shared index-order inspection and equality duplicate-run seek utilities
/// used by both QueryOptimizer and join index lookup plans.
/// </summary>
PUBLIC STATIC CLASS SqlIndexHelper

    /// <summary>
    /// Returns TRUE when the given orderNumber in the currently selected workarea
    /// is a non-unique, unfiltered, unscoped simple-field key matching fieldName.
    /// </summary>
    PRIVATE STATIC METHOD IsSimpleFieldOrderNumber(orderNumber AS LONG, fieldName AS STRING) AS LOGIC
        IF orderNumber <= 0
            RETURN FALSE
        ENDIF
        VAR isUnique := (USUAL)DbOrderInfo(DBOI_UNIQUE, "", orderNumber)
        IF !IsNil(isUnique) .AND. !isUnique:IsNull .AND. (LOGIC)isUnique
            RETURN FALSE
        ENDIF
        VAR isCustom := (USUAL)DbOrderInfo(DBOI_CUSTOM, "", orderNumber)
        IF !IsNil(isCustom) .AND. !isCustom:IsNull .AND. (LOGIC)isCustom
            RETURN FALSE
        ENDIF
        VAR keyExpression := (USUAL)DbOrderInfo(DBOI_EXPRESSION, "", orderNumber)
        VAR condition := (USUAL)DbOrderInfo(DBOI_CONDITION, "", orderNumber)
        VAR scopeTop := (USUAL)DbOrderInfo(DBOI_SCOPETOP, "", orderNumber, NIL)
        VAR scopeBottom := (USUAL)DbOrderInfo(DBOI_SCOPEBOTTOM, "", orderNumber, NIL)
        IF IsNil(keyExpression) .OR. keyExpression:IsNull .OR. ;
           !String.Equals(keyExpression:ToString():Trim(), fieldName:Trim(), StringComparison.OrdinalIgnoreCase) .OR. ;
           (!IsNil(condition) .AND. !condition:IsNull .AND. !String.IsNullOrWhiteSpace(condition:ToString())) .OR. ;
           (!IsNil(scopeTop) .AND. !scopeTop:IsNull) .OR. ;
           (!IsNil(scopeBottom) .AND. !scopeBottom:IsNull)
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD IsWorkareaFilterActive() AS LOGIC
        VAR rddObject := DbInfo(DBI_RDD_OBJECT)
        RETURN rddObject IS Workarea VAR workarea .AND. ;
               workarea:FilterInfo != NULL .AND. workarea:FilterInfo:Active

    /// <summary>
    /// Returns TRUE when the active order of tableName is a non-unique,
    /// unfiltered, unscoped simple-field key matching fieldName.
    /// </summary>
    PUBLIC STATIC METHOD IsActiveSimpleFieldOrder(tableName AS STRING, fieldName AS STRING, ;
        requireUnfilteredWorkarea := FALSE AS LOGIC) AS LOGIC
        LOCAL previousArea := DbSelect() AS DWORD
        TRY
            IF !DbSelectArea(tableName)
                RETURN FALSE
            ENDIF
            VAR orderNumber := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL)
            IF !IsSimpleFieldOrderNumber(orderNumber, fieldName)
                RETURN FALSE
            ENDIF
            IF requireUnfilteredWorkarea .AND. IsWorkareaFilterActive()
                RETURN FALSE
            ENDIF
            RETURN TRUE
        CATCH AS Exception
            RETURN FALSE
        FINALLY
            IF previousArea > 0
                DbSelectArea(previousArea)
            ENDIF
        END TRY

    /// <summary>
    /// Rushmore-style tag discovery: returns the 1-based order number of any open
    /// non-unique, unfiltered, unscoped simple-field index matching fieldName
    /// (preferring the currently active order), or 0 if none is eligible.
    /// </summary>
    PUBLIC STATIC METHOD FindSimpleFieldOrder(tableName AS STRING, fieldName AS STRING, ;
        requireUnfilteredWorkarea := FALSE AS LOGIC) AS LONG
        LOCAL previousArea := DbSelect() AS DWORD
        TRY
            IF !DbSelectArea(tableName)
                RETURN 0
            ENDIF
            IF requireUnfilteredWorkarea .AND. IsWorkareaFilterActive()
                RETURN 0
            ENDIF
            LOCAL activeOrder := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) AS LONG
            IF IsSimpleFieldOrderNumber(activeOrder, fieldName)
                RETURN activeOrder
            ENDIF
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            FOR LOCAL orderNumber := 1 AS LONG TO orderCount
                IF orderNumber == activeOrder
                    LOOP
                ENDIF
                IF IsSimpleFieldOrderNumber(orderNumber, fieldName)
                    RETURN orderNumber
                ENDIF
            NEXT
            RETURN 0
        CATCH AS Exception
            RETURN 0
        FINALLY
            IF previousArea > 0
                DbSelectArea(previousArea)
            ENDIF
        END TRY

    /// <summary>
    /// Seeks the duplicate run equal to seekValue in the currently selected work
    /// area and invokes onMatch for each physical RecNo. Returns FALSE if index
    /// navigation could not reach the run endpoint (caller should fall back).
    /// </summary>
    PUBLIC STATIC METHOD TryCollectEqualitySeekRecNos(seekValue AS OBJECT, maxTraversal AS LONG, ;
        onMatch AS Action<LONG>, fieldName := "" AS STRING) AS LOGIC
        IF !CoreDb.Seek(seekValue, FALSE, FALSE)
            RETURN FALSE
        ENDIF
        IF !CoreDb.Found()
            RETURN TRUE
        ENDIF

        // Fast 1-seek path for non-character keys: every matching entry in the
        // duplicate run has the exact same typed field value as the first match.
        IF !(seekValue IS STRING) .AND. !String.IsNullOrEmpty(fieldName)
            VAR fieldPos := FieldPos(fieldName)
            IF fieldPos > 0
                VAR firstVal := (USUAL)FieldGet(fieldPos)
                LOCAL traversed := 0 AS LONG
                DO WHILE traversed <= maxTraversal .AND. !CoreDb.Eof() .AND. !CoreDb.Bof()
                    VAR currentVal := (USUAL)FieldGet(fieldPos)
                    IF currentVal:IsNull .OR. !(currentVal == firstVal)
                        RETURN TRUE
                    ENDIF
                    onMatch((LONG)CoreDb.Recno())
                    IF !CoreDb.Skip(1)
                        RETURN FALSE
                    ENDIF
                    traversed++
                ENDDO
                RETURN CoreDb.Eof() .OR. CoreDb.Bof()
            ENDIF
        ENDIF

        VAR firstRecNo := (LONG)CoreDb.Recno()
        IF !CoreDb.Seek(seekValue, FALSE, TRUE)
            RETURN FALSE
        ENDIF
        IF !CoreDb.Found()
            RETURN FALSE
        ENDIF
        VAR lastRecNo := (LONG)CoreDb.Recno()
        IF firstRecNo == lastRecNo
            onMatch(firstRecNo)
            RETURN TRUE
        ENDIF

        IF !CoreDb.Seek(seekValue, FALSE, FALSE)
            RETURN FALSE
        ENDIF
        IF !CoreDb.Found() .OR. (LONG)CoreDb.Recno() != firstRecNo
            RETURN FALSE
        ENDIF

        // DbSkip(1) always advances to the next entry in the active order,
        // including when that order is descending.
        LOCAL dupTraversed := 0 AS LONG
        DO WHILE dupTraversed <= maxTraversal .AND. !CoreDb.Eof() .AND. !CoreDb.Bof()
            VAR physicalRecNo := (LONG)CoreDb.Recno()
            onMatch(physicalRecNo)
            IF physicalRecNo == lastRecNo
                RETURN TRUE
            ENDIF
            IF !CoreDb.Skip(1)
                RETURN FALSE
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

    /// <summary>
    /// Returns TRUE when both the active runtime FoxPro collation and the
    /// index tag's stored collation use default MACHINE ordering.
    /// </summary>
    PUBLIC STATIC METHOD IsMachineTagCollation(orderNumber AS LONG) AS LOGIC
        LOCAL foxCollation := RuntimeState.GetValue<STRING>(Set.CollateFox) AS STRING
        IF !String.IsNullOrEmpty(foxCollation) .AND. ;
           !String.Equals(foxCollation, "MACHINE", StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF
        VAR tagCollation := (USUAL)DbOrderInfo(DBOI_COLLATION, "", orderNumber)
        IF !IsNil(tagCollation) .AND. !tagCollation:IsNull
            LOCAL collationName := tagCollation:ToString() AS STRING
            IF !String.IsNullOrEmpty(collationName) .AND. ;
               !String.Equals(collationName, "MACHINE", StringComparison.OrdinalIgnoreCase)
                RETURN FALSE
            ENDIF
        ENDIF
        RETURN TRUE

    /// <summary>
    /// Verifies that the active orderNumber in the currently selected, unfiltered
    /// workarea covers every physical record (DBOI_KEYCOUNT == recordCount with
    /// SET DELETED OFF). Restores SET DELETED before returning.
    /// </summary>
    PUBLIC STATIC METHOD HasCompleteKeyCoverage(orderNumber AS LONG, recordCount AS LONG) AS LOGIC
        IF orderNumber <= 0 .OR. recordCount < 0
            RETURN FALSE
        ENDIF
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        TRY
            SetDeleted(FALSE)
            IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != orderNumber
                RETURN FALSE
            ENDIF
            VAR keyCount := (USUAL)DbOrderInfo(DBOI_KEYCOUNT, "", orderNumber)
            IF IsNil(keyCount) .OR. keyCount:IsNull
                RETURN FALSE
            ENDIF
            RETURN (LONG)keyCount == recordCount
        CATCH AS Exception
            RETURN FALSE
        FINALLY
            SetDeleted(savedDeleted)
        END TRY

    /// <summary>
    /// Positions the currently selected order at the starting entry of a
    /// range operator (&lt;, &lt;=, &gt;, &gt;=) and returns the skip direction.
    /// </summary>
    PRIVATE STATIC METHOD TryPositionRangeStart(boundValue AS OBJECT, op AS XTokenType, ;
        descending AS LOGIC, skipDirection OUT LONG) AS LOGIC
        skipDirection := 0
        IF !descending
            SWITCH op
            CASE XTokenType.GTE
                IF !CoreDb.Seek(boundValue, TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
                RETURN TRUE
            CASE XTokenType.GT
                IF !CoreDb.Seek(boundValue, FALSE, TRUE)
                    RETURN FALSE
                ENDIF
                IF CoreDb.Found()
                    IF !CoreDb.Skip(1)
                        RETURN FALSE
                    ENDIF
                ELSEIF !CoreDb.Seek(boundValue, TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
                RETURN TRUE
            CASE XTokenType.LT
                IF !CoreDb.Seek(boundValue, TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                IF CoreDb.Eof()
                    IF !CoreDb.GoBottom()
                        RETURN FALSE
                    ENDIF
                ELSEIF !CoreDb.Skip(-1)
                    RETURN FALSE
                ENDIF
                skipDirection := -1
                RETURN TRUE
            CASE XTokenType.LTE
                IF !CoreDb.Seek(boundValue, FALSE, TRUE)
                    RETURN FALSE
                ENDIF
                IF !CoreDb.Found()
                    IF !CoreDb.Seek(boundValue, TRUE, FALSE)
                        RETURN FALSE
                    ENDIF
                    IF CoreDb.Eof()
                        IF !CoreDb.GoBottom()
                            RETURN FALSE
                        ENDIF
                    ELSEIF !CoreDb.Skip(-1)
                        RETURN FALSE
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
            IF !CoreDb.Seek(boundValue, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            skipDirection := -1
            RETURN TRUE
        CASE XTokenType.GT
            IF !CoreDb.Seek(boundValue, FALSE, FALSE)
                RETURN FALSE
            ENDIF
            IF CoreDb.Found()
                IF !CoreDb.Skip(-1)
                    RETURN FALSE
                ENDIF
            ELSEIF !CoreDb.Seek(boundValue, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            skipDirection := -1
            RETURN TRUE
        CASE XTokenType.LT
            IF !CoreDb.Seek(boundValue, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            IF CoreDb.Eof()
                IF !CoreDb.GoTop()
                    RETURN FALSE
                ENDIF
            ELSEIF !CoreDb.Skip(1)
                RETURN FALSE
            ENDIF
            skipDirection := 1
            RETURN TRUE
        CASE XTokenType.LTE
            IF !CoreDb.Seek(boundValue, FALSE, FALSE)
                RETURN FALSE
            ENDIF
            IF !CoreDb.Found()
                IF !CoreDb.Seek(boundValue, TRUE, TRUE)
                    RETURN FALSE
                ENDIF
                IF CoreDb.Eof()
                    IF !CoreDb.GoTop()
                        RETURN FALSE
                    ENDIF
                ELSEIF !CoreDb.Skip(1)
                    RETURN FALSE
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
        onMatch AS Action<LONG>, entriesScanned OUT LONG) AS LOGIC
        entriesScanned := 0
        IF !hasLower .AND. !hasUpper
            RETURN FALSE
        ENDIF

        LOCAL startOp AS XTokenType
        LOCAL startValue AS OBJECT
        LOCAL stopValue := NULL AS OBJECT
        LOCAL stopOnGreater := FALSE AS LOGIC
        LOCAL stopInclusive := FALSE AS LOGIC

        IF hasLower .AND. hasUpper
            IF compareToBound == NULL .OR. fieldPos <= 0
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

        LOCAL skipDirection AS LONG
        IF !TryPositionRangeStart(startValue, startOp, descending, OUT skipDirection)
            RETURN FALSE
        ENDIF

        LOCAL movingTowardSmaller := (!descending .AND. skipDirection < 0) .OR. ;
                                     (descending .AND. skipDirection > 0) AS LOGIC

        DO WHILE !CoreDb.Eof() .AND. !CoreDb.Bof()
            IF entriesScanned >= maxTraversal
                RETURN FALSE
            ENDIF
            entriesScanned++

            IF fieldPos > 0
                VAR currentVal := (USUAL)FieldGet(fieldPos)
                IF IsNil(currentVal) .OR. currentVal:IsNull
                    // NULL keys sort before all non-NULL values in CDX.
                    IF movingTowardSmaller
                        EXIT
                    ENDIF
                    IF !CoreDb.Skip(skipDirection)
                        RETURN FALSE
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

            VAR physicalRecNo := (LONG)CoreDb.Recno()
            IF physicalRecNo < 1 .OR. physicalRecNo > maxTraversal
                RETURN FALSE
            ENDIF
            onMatch(physicalRecNo)
            IF !CoreDb.Skip(skipDirection)
                RETURN FALSE
            ENDIF
        ENDDO
        RETURN TRUE

    /// <summary>
    /// Performs a single-seek bounded ASCII prefix scan on a fixed-width
    /// MACHINE-collated Character tag for LIKE 'prefix%' predicates.
    /// Pads the search bounds with NUL (0x00) to full field width so DbfCdx
    /// bypasses partial-key padding and captures every key starting with prefix.
    /// </summary>
    PUBLIC STATIC METHOD TryCollectPrefixRangeRecNos(prefix AS STRING, fieldLength AS INT, ;
        descending AS LOGIC, fieldPos AS INT, maxTraversal AS LONG, ;
        onMatch AS Action<LONG>, entriesScanned OUT LONG) AS LOGIC
        entriesScanned := 0
        IF String.IsNullOrEmpty(prefix) .OR. prefix:Length > fieldLength .OR. fieldPos <= 0
            RETURN FALSE
        ENDIF

        IF !descending
            LOCAL lowerKey := prefix:PadRight(fieldLength, c'\0') AS STRING
            IF !CoreDb.Seek(lowerKey, TRUE, FALSE)
                RETURN FALSE
            ENDIF
        ELSE
            LOCAL nextLastChar := (CHAR)((INT)prefix[prefix:Length - 1] + 1) AS CHAR
            LOCAL upperPrefix := prefix:Substring(0, prefix:Length - 1) + nextLastChar:ToString() AS STRING
            LOCAL upperKey := upperPrefix:PadRight(fieldLength, c'\0') AS STRING
            IF !CoreDb.Seek(upperKey, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            IF CoreDb.Eof()
                IF !CoreDb.GoTop()
                    RETURN FALSE
                ENDIF
            ELSEIF !CoreDb.Skip(1)
                RETURN FALSE
            ENDIF
        ENDIF

        DO WHILE !CoreDb.Eof() .AND. !CoreDb.Bof()
            IF entriesScanned >= maxTraversal
                RETURN FALSE
            ENDIF
            entriesScanned++

            VAR currentVal := (USUAL)FieldGet(fieldPos)
            IF IsNil(currentVal) .OR. currentVal:IsNull
                IF descending
                    EXIT
                ENDIF
                IF !CoreDb.Skip(1)
                    RETURN FALSE
                ENDIF
                LOOP
            ENDIF

            LOCAL text := currentVal:ToString() AS STRING
            IF !text:StartsWith(prefix, StringComparison.Ordinal)
                EXIT
            ENDIF

            VAR physicalRecNo := (LONG)CoreDb.Recno()
            IF physicalRecNo < 1 .OR. physicalRecNo > maxTraversal
                RETURN FALSE
            ENDIF
            onMatch(physicalRecNo)
            IF !CoreDb.Skip(1)
                RETURN FALSE
            ENDIF
        ENDDO
        RETURN TRUE

END CLASS

END NAMESPACE
