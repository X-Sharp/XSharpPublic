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
    /// Returns TRUE when the active order of tableName is an unfiltered,
    /// unscoped simple-field key matching fieldName.
    /// </summary>
    PUBLIC STATIC METHOD IsActiveSimpleFieldOrder(tableName AS STRING, fieldName AS STRING, ;
        requireUnfilteredWorkarea := FALSE AS LOGIC) AS LOGIC
        LOCAL previousArea := DbSelect() AS DWORD
        TRY
            IF !DbSelectArea(tableName)
                RETURN FALSE
            ENDIF
            VAR orderNumber := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL)
            IF orderNumber <= 0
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
            IF requireUnfilteredWorkarea
                VAR rddObject := DbInfo(DBI_RDD_OBJECT)
                IF rddObject IS Workarea VAR workarea .AND. ;
                   workarea:FilterInfo != NULL .AND. workarea:FilterInfo:Active
                    RETURN FALSE
                ENDIF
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
    /// Seeks the duplicate run equal to seekValue in the currently selected work
    /// area and invokes onMatch for each physical RecNo. Returns FALSE if index
    /// navigation could not reach the run endpoint (caller should fall back).
    /// </summary>
    PUBLIC STATIC METHOD TryCollectEqualitySeekRecNos(seekValue AS OBJECT, maxTraversal AS LONG, ;
        onMatch AS Action<LONG>) AS LOGIC
        CoreDb.Seek(seekValue, FALSE, FALSE)
        IF !CoreDb.Found()
            RETURN TRUE
        ENDIF
        VAR firstRecNo := (LONG)CoreDb.Recno()
        CoreDb.Seek(seekValue, FALSE, TRUE)
        IF !CoreDb.Found()
            RETURN FALSE
        ENDIF
        VAR lastRecNo := (LONG)CoreDb.Recno()
        CoreDb.Seek(seekValue, FALSE, FALSE)
        IF !CoreDb.Found() .OR. (LONG)CoreDb.Recno() != firstRecNo
            RETURN FALSE
        ENDIF

        // DbSkip(1) always advances to the next entry in the active order,
        // including when that order is descending.
        LOCAL traversed := 0 AS LONG
        DO WHILE traversed <= maxTraversal .AND. !CoreDb.Eof() .AND. !CoreDb.Bof()
            VAR physicalRecNo := (LONG)CoreDb.Recno()
            onMatch(physicalRecNo)
            IF physicalRecNo == lastRecNo
                RETURN TRUE
            ENDIF
            CoreDb.Skip(1)
            traversed++
        ENDDO
        RETURN FALSE

END CLASS

END NAMESPACE
