// VFPDbDataSource.prg
//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// Subclass of XSharp.DbDataSource, owned by XSharp.VFP.UI so that fixes can be
// applied and tested independently of the main XSharp runtime.
//
// Changes vs the original DbDataSource:
//  1. AddNew(): hides base method to reset _index := -1 after Append() so the next
//     indexer access uses an absolute GoTop+Skip instead of a stale relative skip
//     that would overshoot EOF.
//  2. AppendRecord(): new method used by Grid._StartNewRow(). Appends a record and
//     resets _index. Grid calls this then calls BindingSource.ResetBindings(false) to
//     make DataGridView rebuild its row collection (ListChanged(Reset) bypasses the
//     addNewIsBeingAdded flag that BindingSource.AddNew() would set, which causes
//     DataGridView to skip the row insertion).
//  3. Count and the indexer: when records can be hidden (SET DELETED ON, a filter, an index with
//     a condition or a scope), the rows come from a list with the visible record numbers. The base
//     class returns RecCount as Count but reaches the rows with Skip(), so a grid had one extra
//     row, positioned on EOF, for each hidden record.

USING System.Collections.Generic
USING System.ComponentModel
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.VFP.UI

/// <summary>
/// <see cref="DbDataSource"/> subclass that fixes three bugs for VFP grid support.<br/>
/// 1. <see cref="AddNew"/> resets <c>_index</c> to -1 after <c>Append()</c> so the next indexer read
///    uses <c>GoTop+Skip</c> rather than a stale relative skip that overshoots EOF.<br/>
/// 2. <see cref="AppendRecord"/> is a new method used by <c>Grid._StartNewRow()</c>: appends a record
///    and resets <c>_index</c> so the caller can follow with <c>BindingSource.ResetBindings(false)</c>
///    to force <c>DataGridView</c> to rebuild its row collection without triggering the
///    <c>addNewIsBeingAdded</c> flag that <c>BindingSource.AddNew()</c> would set.<br/>
/// 3. <see cref="Count"/> and the indexer only return the visible records. The list is a snapshot:
///    <see cref="RefreshRows"/> reads it again (called when the grid or its form is refreshed).
/// </summary>
CLASS VFPDbDataSource INHERIT DbDataSource

// Record numbers of the visible rows, or NULL when no record can be hidden: the rows are then
// reached directly, without reading the table first.
PRIVATE _rows              AS List<DWORD>
PRIVATE _rowsRead          AS LOGIC
// Sort for which _rows was read. The base ApplySort() is not virtual and is called through
// IBindingList, so a new sort is detected by comparing.
PRIVATE _rowsSortProperty  AS System.ComponentModel.PropertyDescriptor
PRIVATE _rowsSortDirection AS ListSortDirection

/// <summary>Condition for the rows (BROWSE FOR), or NULL. The table itself has no filter.</summary>
INTERNAL PROPERTY RowCondition AS CODEBLOCK AUTO

CONSTRUCTOR(oRDD AS IRdd)
    SUPER(oRDD)
    RETURN

/// <summary>Number of visible records.</summary>
OVERRIDE PROPERTY Count AS INT
    GET
        SELF:_CheckRows()
        RETURN IIF(SELF:_rows == NULL, SUPER:Count, SELF:_rows:Count)
    END GET
END PROPERTY

/// <summary>Returns the record for a (zero based) row, and moves the work area to it.</summary>
OVERRIDE PROPERTY SELF[index AS INT] AS OBJECT
    GET
        SELF:_CheckRows()
        IF SELF:_rows == NULL
            RETURN SUPER[index]
        ENDIF
        IF index < 0 .OR. index >= SELF:_rows:Count
            // A row that no longer exists: the empty record at EOF, like the base class
            SELF:_oRDD:GoTo((DWORD) SELF:_oRDD:RecCount + 1)
            SELF:_index := -1
            RETURN DbRecord{SELF:_oRDD:RecNo, SELF}
        ENDIF
        LOCAL record AS DbRecord
        IF ! SELF:_records:TryGetValue(index, OUT record)
            record := DbRecord{SELF:_rows[index], SELF}
            SELF:_records:Add(index, record)
        ENDIF
        SELF:_oRDD:GoTo(record:RecNo)
        SELF:_index := index
        RETURN record
    END GET
    SET
        SUPER[index] := VALUE
    END SET
END PROPERTY

/// <summary>
/// Returns the (zero based) row of a record, <see cref="Count"/> when the record number is past the
/// last record (EOF), or -1 when the record is hidden.
/// </summary>
INTERNAL METHOD RowOf(nRecno AS DWORD) AS INT
    SELF:_CheckRows()
    IF SELF:_rows == NULL
        RETURN (INT) nRecno - 1
    ENDIF
    IF nRecno > (DWORD) SELF:_oRDD:RecCount
        RETURN SELF:_rows:Count
    ENDIF
    RETURN SELF:_rows:IndexOf(nRecno)

/// <summary>
/// Reads the visible records again, because a record was deleted, a filter was set, etc.<br/>
/// Returns .T. when the rows have changed: the caller must then reset the bindings.
/// </summary>
INTERNAL METHOD RefreshRows() AS LOGIC
    IF ! SELF:_rowsRead
        RETURN FALSE        // nothing has been shown yet
    ENDIF
    VAR oldRows := SELF:_rows
    VAR newRows := SELF:_ReadRows()
    IF oldRows == NULL .AND. newRows == NULL
        RETURN FALSE
    ENDIF
    IF oldRows != NULL .AND. newRows != NULL .AND. System.Linq.Enumerable.SequenceEqual(oldRows, newRows)
        RETURN FALSE
    ENDIF
    SELF:_SetRows(newRows)
    RETURN TRUE

// Reads the rows the first time, and after a new sort
PRIVATE METHOD _CheckRows() AS VOID
    IF ! SELF:_rowsRead .OR. SELF:SortProperty != SELF:_rowsSortProperty .OR. SELF:SortDirection != SELF:_rowsSortDirection
        SELF:_SetRows(SELF:_ReadRows())
    ENDIF

PRIVATE METHOD _SetRows(rows AS List<DWORD>) AS VOID
    SELF:_rows              := rows
    SELF:_rowsRead          := TRUE
    SELF:_rowsSortProperty  := SELF:SortProperty
    SELF:_rowsSortDirection := SELF:SortDirection
    SELF:_records:Clear()
    SELF:_index := -1

// Returns the record numbers of the visible records in the current order, or NULL when no record
// can be hidden. The position of the work area does not change.
PRIVATE METHOD _ReadRows() AS List<DWORD>
    IF ! SELF:_CanHideRecords()
        RETURN NULL
    ENDIF
    VAR rows   := List<DWORD>{}
    VAR nRecno := SELF:SavePosition()
    VAR lEof   := SELF:_oRDD:EoF
    VAR lBof   := SELF:_oRDD:BoF
    XSharp.RuntimeState.PushCurrentWorkarea(SELF:_oRDD:Area)
    TRY
        SELF:_oRDD:GoTop()
        DO WHILE ! SELF:_oRDD:EoF
            IF SELF:RowCondition == NULL .OR. (LOGIC) Eval(SELF:RowCondition)
                rows:Add(SELF:_oRDD:RecNo)
            ENDIF
            SELF:_oRDD:Skip(1)
        ENDDO
    FINALLY
        XSharp.RuntimeState.PopCurrentWorkarea()
        SELF:RestorePosition(nRecno, lEof, lBof)
    END TRY
    RETURN rows

PRIVATE METHOD _CanHideRecords() AS LOGIC
    IF XSharp.RuntimeState.Deleted .OR. SELF:RowCondition != NULL
        RETURN TRUE
    ENDIF
    IF SELF:_oRDD IS Workarea VAR oArea
        IF oArea:HasActiveFilter
            RETURN TRUE
        ENDIF
    ELSEIF ! String.IsNullOrEmpty(SELF:_oRDD:FilterText)
        RETURN TRUE
    ENDIF
    // An index can have less keys than the table has records: FOR condition, UNIQUE, scope
    TRY
        IF String.IsNullOrEmpty(SELF:_oRDD:OrderInfo(DBOI_EXPRESSION, DbOrderInfo{}) ASTYPE STRING)
            RETURN FALSE
        ENDIF
        RETURN Convert.ToInt64(SELF:_oRDD:OrderInfo(DBOI_KEYCOUNT, DbOrderInfo{})) != (INT64) SELF:_oRDD:RecCount
    CATCH
        RETURN FALSE        // RDD without indexes
    END TRY

// The new record is shown, also when a filter would hide it
PRIVATE METHOD _RecordAppended() AS VOID
    IF SELF:_rows != NULL
        SELF:_rows:Add(SELF:_oRDD:RecNo)
    ENDIF
    SELF:_index := -1

/// <summary>
/// Hides the base <c>AddNew()</c> to reset <c>_index</c> to -1 after <c>Append()</c>, preventing a stale relative skip on the next indexer access. Direct callers on this concrete type get the fix; <c>BindingSource</c> interface-vtable callers still hit the base.
/// </summary>
METHOD AddNew() AS OBJECT STRICT
    LOCAL result := SUPER:AddNew() AS OBJECT
    IF result != NULL
        SELF:_RecordAppended()
    ENDIF
    RETURN result

/// <summary>
/// Appends a blank record to the RDD and resets <c>_index</c>. Called by <c>Grid._StartNewRow()</c>, which then calls <c>BindingSource.ResetBindings(false)</c> to re-sync the <c>DataGridView</c> row count.
/// </summary>
INTERNAL METHOD AppendRecord() AS LOGIC
    IF SELF:_oRDD:Append(TRUE)
        SELF:_RecordAppended()
        RETURN TRUE
    ENDIF
    RETURN FALSE

/// <summary>Returns the current RDD record number — used by <c>Grid.Refresh()</c> to save position before repaint.</summary>
INTERNAL METHOD SavePosition() AS DWORD
    RETURN SELF:_oRDD:RecNo

/// <summary>Is the work area still open? It is not after <c>USE</c>, or when another cursor with the same alias was created.</summary>
INTERNAL PROPERTY IsOpen AS LOGIC GET Object.ReferenceEquals(XSharp.RuntimeState.Workareas:GetRDD(SELF:_oRDD:Area), SELF:_oRDD)

/// <summary>Current RDD BOF flag — saved by <c>Grid.Refresh()</c> alongside <see cref="SavePosition"/>.</summary>
INTERNAL PROPERTY BoF AS LOGIC GET SELF:_oRDD:BoF

/// <summary>
/// Restores the RDD to a previously saved position, including EOF/BOF state.<br/>
/// <list type="bullet">
/// <item>EOF: <c>GoBottom()</c> + <c>Skip(1)</c> — lands past the last record with <c>EoF = .T.</c></item>
/// <item>BOF: <c>GoTop()</c> + <c>Skip(-1)</c> — lands before the first record with <c>BoF = .T.</c></item>
/// <item>Normal: <c>GoTo(nRecno)</c> — positions on that physical record.</item>
/// </list>
/// A plain <c>GoTo</c> always clears both flags, so EOF/BOF must be replayed explicitly.
/// </summary>
INTERNAL METHOD RestorePosition(nRecno AS DWORD, lEof AS LOGIC, lBof AS LOGIC) AS VOID
    IF lEof
        SELF:_oRDD:GoBottom()
        SELF:_oRDD:Skip(1)
        // Clear the row cache: a stale entry for the last row would cause the next
        // indexer access ([i]) to call GoTo(lastRecNo), silently clearing EOF.
        SELF:_records:Clear()
    ELSEIF lBof
        SELF:_oRDD:GoTop()
        SELF:_oRDD:Skip(-1)
        SELF:_records:Clear()
    ELSE
        SELF:_oRDD:GoTo(nRecno)
    ENDIF
    SELF:_index := -1

/// <summary>Restores the RDD to a previously saved record number and resets the internal index so the next access uses absolute navigation.</summary>
INTERNAL METHOD RestorePosition(nRecno AS DWORD) AS VOID
    SELF:RestorePosition(nRecno, FALSE, FALSE)

/// <summary>
/// Factory method: retrieves the <see cref="XSharp.RDD.IRdd"/> object for the current work area and wraps it in a <see cref="VFPDbDataSource"/>. Returns <c>NULL</c> if no work area is open.
/// </summary>
STATIC METHOD CreateForCurrentArea() AS VFPDbDataSource
    LOCAL oResult := NULL AS OBJECT
    IF CoreDb.Info(DBI_RDD_OBJECT, REF oResult)
        RETURN VFPDbDataSource{(IRdd)oResult}
    ENDIF
    RETURN NULL

END CLASS

END NAMESPACE
