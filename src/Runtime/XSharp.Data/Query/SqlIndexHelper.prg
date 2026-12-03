//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp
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
        CoreDb.Seek(seekValue, FALSE, FALSE)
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
                    CoreDb.Skip(1)
                    traversed++
                ENDDO
                RETURN CoreDb.Eof() .OR. CoreDb.Bof()
            ENDIF
        ENDIF

        VAR firstRecNo := (LONG)CoreDb.Recno()
        CoreDb.Seek(seekValue, FALSE, TRUE)
        IF !CoreDb.Found()
            RETURN FALSE
        ENDIF
        VAR lastRecNo := (LONG)CoreDb.Recno()
        IF firstRecNo == lastRecNo
            onMatch(firstRecNo)
            RETURN TRUE
        ENDIF

        CoreDb.Seek(seekValue, FALSE, FALSE)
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
            CoreDb.Skip(1)
            dupTraversed++
        ENDDO
        RETURN FALSE

    // The caller has selected a complete, unscoped integer field tag.
    INTERNAL STATIC METHOD TryBuildExactIntegerEqualityBitmap(value AS LONG, recordCount AS LONG) AS RecordBitmap
        IF !CoreDb.Seek(value, FALSE, FALSE) .OR. !CoreDb.Found()
            RETURN NULL
        ENDIF
        LOCAL firstRecord := (LONG)CoreDb.Recno() AS LONG
        IF !CoreDb.Seek(value, FALSE, TRUE) .OR. !CoreDb.Found()
            RETURN NULL
        ENDIF
        LOCAL lastRecord := (LONG)CoreDb.Recno() AS LONG
        IF !CoreDb.Seek(value, FALSE, FALSE) .OR. !CoreDb.Found() .OR. CoreDb.Recno() != firstRecord
            RETURN NULL
        ENDIF

        VAR matches := RecordBitmap{}
        matches:Length := recordCount
        FOR LOCAL count := 1 AS LONG TO recordCount
            LOCAL recNo := (LONG)CoreDb.Recno() AS LONG
            IF recNo < 1 .OR. recNo > recordCount .OR. CoreDb.Eof() .OR. CoreDb.Bof() .OR. ;
               matches:GetMatchState(recNo) == RecordBitmap.RecordMatchState.Match
                RETURN NULL
            ENDIF
            matches:SetMatchState(recNo, RecordBitmap.RecordMatchState.Match)
            IF recNo == lastRecord
                // A sparse run rarely repays the setup cost of materializing its bitmap.
                IF (INT64)count * 4 >= recordCount
                    RETURN matches
                ENDIF
                RETURN NULL
            ENDIF
            IF !CoreDb.Skip(1)
                RETURN NULL
            ENDIF
        NEXT
        RETURN NULL

END CLASS

END NAMESPACE
