//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Drawing
USING System.Windows.Forms
USING XSharp.VFP

BEGIN NAMESPACE XSharp.VFP.UI

    /// <summary>
    /// The window of the BROWSE command: a <see cref="Grid"/> on the current work area.<br/>
    /// Keys, like in VFP: Ctrl+W, Ctrl+End and Esc close the window (Esc and Ctrl+Q drop the change in the current
    /// cell), Ctrl+Y adds a record, Ctrl+T deletes or recalls the current one (also a click on the row header).<br/>
    /// When the window closes, the work area stays on the record that was selected in the grid.
    /// </summary>
    PUBLIC CLASS BrowseWindow INHERIT System.Windows.Forms.Form
        PRIVATE _settings  AS BrowseSettings
        PRIVATE _area      AS DWORD
        PRIVATE _timer     AS System.Windows.Forms.Timer
        PRIVATE _cbDeleted AS CODEBLOCK
        PRIVATE _firstRecno AS DWORD
        PRIVATE _started   AS LOGIC
        PRIVATE _calculated AS Dictionary<Column, CODEBLOCK>    // calculated fields

        /// <summary>The grid that shows the records.</summary>
        PUBLIC PROPERTY Grid AS Grid AUTO GET PRIVATE SET

        CONSTRUCTOR(oSettings AS BrowseSettings)
            SUPER()
            SELF:_settings     := oSettings
            SELF:_calculated   := Dictionary<Column, CODEBLOCK>{}
            SELF:_area         := DbGetSelect()
            SELF:_cbDeleted    := {|| Deleted() }
            SELF:Text          := oSettings:Title
            SELF:StartPosition := FormStartPosition.CenterParent
            SELF:ClientSize    := Size{640, 400}
            SELF:ShowInTaskbar := FALSE
            SELF:MinimizeBox   := FALSE
            SELF:KeyPreview    := TRUE

            VAR nRecno := XSharp.RT.Functions.RecNo()
            SELF:_CreateGrid()
            SELF:Controls:Add(SELF:Grid)
            SELF:Grid:RecordSource := oSettings:Alias
            SELF:_FinishColumns()
            SELF:_firstRecno := nRecno
            IF oSettings:Timeout > 0
                SELF:_timer := System.Windows.Forms.Timer{}
                SELF:_timer:Interval := Math.Max(1, (INT) (oSettings:Timeout * 1000))
                SELF:_timer:Tick += { o, e => SELF:Close() }
            ENDIF
            RETURN

        PRIVATE METHOD _CreateGrid() AS VOID
            VAR oGrid := Grid{}
            SELF:Grid := oGrid
            oGrid:Dock            := DockStyle.Fill
            oGrid:MultiSelect     := FALSE
            oGrid:BackgroundColor := SystemColors.Window
            oGrid:RowHeadersWidth := 36       // record mark and deleted mark
            oGrid:AllowUpdate     := ! SELF:_settings:NoEdit
            oGrid:_rowCondition   := SELF:_settings:ForCondition
            IF SELF:_settings:Fields:Count == 0
                oGrid:ColumnCount := -1
            ELSE
                oGrid:ColumnCount := 0
                FOREACH oField AS BrowseField IN SELF:_settings:Fields
                    oGrid:Columns:Add(SELF:_CreateColumn(oField))
                NEXT
            ENDIF
            oGrid:CellFormatting      += DataGridViewCellFormattingEventHandler{SELF, @OnCellFormatting()}
            oGrid:CellPainting        += DataGridViewCellPaintingEventHandler{SELF, @OnCellPainting()}
            oGrid:RowPostPaint        += DataGridViewRowPostPaintEventHandler{SELF, @OnRowPostPaint()}
            oGrid:RowHeaderMouseClick += DataGridViewCellMouseEventHandler{SELF, @OnRowHeaderClick()}

        PRIVATE METHOD _CreateColumn(oField AS BrowseField) AS Column
            VAR oCol := Column{}
            VAR nWidth := 100
            oCol:Name     := oField:Name
            oCol:ReadOnly := oField:ReadOnly
            IF oField:IsCalculated
                SELF:_calculated[oCol] := MCompile("{|| " + oField:Expression + "}")
            ELSE
                VAR nPos := FieldPos(oField:Name)
                IF nPos == 0
                    THROW Error.ArgumentError("BROWSE", "FIELDS", "Field not found: " + oField:Name)
                ENDIF
                oCol:DataPropertyName := FieldName(nPos)
                nWidth := XSharp.VFP.UI.Grid._ColumnWidth((STRING) DbFieldInfo(DBS_TYPE, nPos), (INT) DbFieldInfo(DBS_LEN, nPos))
            ENDIF
            oCol:HeaderText := IIF(oField:Caption == NULL, _ProperName(oField:Name), oField:Caption)
            oCol:Width      := IIF(oField:Width > 0, Math.Max(30, oField:Width * 8), nWidth)
            RETURN oCol

        // A BROWSE header shows the field name with one capital, and a click on it does not sort
        PRIVATE METHOD _FinishColumns() AS VOID
            FOREACH oCol AS DataGridViewColumn IN SELF:Grid:Columns
                oCol:SortMode := DataGridViewColumnSortMode.NotSortable
                IF SELF:_settings:Fields:Count == 0
                    oCol:HeaderText := _ProperName(oCol:DataPropertyName)
                ENDIF
            NEXT

        PRIVATE STATIC METHOD _ProperName(cName AS STRING) AS STRING
            IF cName:Length < 2
                RETURN cName:ToUpper()
            ENDIF
            RETURN cName:Substring(0, 1):ToUpper() + cName:Substring(1):ToLower()

        PROTECTED OVERRIDE METHOD OnShown(e AS EventArgs) AS VOID
            SUPER:OnShown(e)
            SELF:_SelectFirstRecord()
            IF SELF:_timer != NULL
                SELF:_timer:Start()
            ENDIF

        // VFP starts on the current record, but on the first row with a FOR clause, and on the last row at EOF
        // With NOWAIT this is called directly after Show(), because the Shown event comes later
        INTERNAL METHOD _SelectFirstRecord() AS VOID
            IF SELF:_started
                RETURN
            ENDIF
            SELF:_started := TRUE
            VAR nRows := SELF:Grid:Rows:Count
            IF nRows > 0 .AND. SELF:Grid:Columns:Count > 0
                VAR nRow := 0
                IF SELF:_settings:ForCondition == NULL
                    nRow := Math.Max(0, Math.Min(nRows - 1, SELF:Grid:_RowOfRecord(SELF:_firstRecno)))
                ENDIF
                SELF:Grid:CurrentCell := SELF:Grid:Rows[nRow]:Cells[0]
            ENDIF
            SELF:_SyncWorkArea()

        // Puts the work area on the current row of the grid, at EOF when there is none
        PRIVATE METHOD _SyncWorkArea() AS VOID
            VAR nOldArea := DbGetSelect()
            DbSelectArea(SELF:_area)
            TRY
                IF Used() .AND. String.Compare(Alias(), SELF:_settings:Alias, TRUE) == 0
                    VAR nRecno := (DWORD) 0
                    IF SELF:Grid:CurrentCell != NULL
                        nRecno := SELF:Grid:_RecNoOf(SELF:Grid:CurrentCell:RowIndex)
                    ENDIF
                    DbGoto(IIF(nRecno == 0, RecCount() + 1, nRecno))
                ENDIF
            FINALLY
                DbSelectArea(nOldArea)
            END TRY

        PROTECTED OVERRIDE METHOD OnFormClosing(e AS FormClosingEventArgs) AS VOID
            IF SELF:_timer != NULL
                SELF:_timer:Stop()
            ENDIF
            IF ! SELF:Grid:EndEdit()
                e:Cancel := TRUE        // the value in the cell is not valid
            ENDIF
            SUPER:OnFormClosing(e)
            IF ! e:Cancel
                SELF:_SyncWorkArea()
            ENDIF

        PROTECTED OVERRIDE METHOD Dispose(disposing AS LOGIC) AS VOID
            IF disposing .AND. SELF:_timer != NULL
                SELF:_timer:Dispose()
            ENDIF
            SUPER:Dispose(disposing)

        PROTECTED OVERRIDE METHOD ProcessCmdKey(msg REF Message, keyData AS Keys) AS LOGIC
            IF SELF:_timer != NULL .AND. SELF:_timer:Enabled
                // TIMEOUT counts the time without input
                SELF:_timer:Stop()
                SELF:_timer:Start()
            ENDIF
            IF SELF:HandleKey(keyData)
                RETURN TRUE
            ENDIF
            RETURN SUPER:ProcessCmdKey(REF msg, keyData)

        /// <summary>Handles one of the BROWSE keys. Returns .F. when the key is not one of them.</summary>
        PUBLIC METHOD HandleKey(keyData AS Keys) AS LOGIC
            SWITCH keyData
            CASE Keys.Escape
            CASE Keys.Control | Keys.Q
                SELF:Grid:CancelEdit()
                SELF:Close()
            CASE Keys.Control | Keys.W
            CASE Keys.Control | Keys.End
                SELF:Close()
            CASE Keys.Control | Keys.Y
                IF ! SELF:_settings:NoAppend
                    SELF:Grid:_StartNewRow()
                ENDIF
            CASE Keys.Control | Keys.T
                IF ! SELF:_settings:NoDelete .AND. SELF:Grid:CurrentCell != NULL
                    SELF:Grid:_ToggleDeleted(SELF:Grid:CurrentCell:RowIndex)
                ENDIF
            OTHERWISE
                RETURN FALSE
            END SWITCH
            RETURN TRUE

        // Calculated fields
        PRIVATE METHOD OnCellFormatting(sender AS OBJECT, e AS DataGridViewCellFormattingEventArgs) AS VOID
            IF e:RowIndex >= 0 .AND. e:ColumnIndex >= 0 .AND. SELF:Grid:Columns[e:ColumnIndex] IS Column VAR oCol
                IF SELF:_calculated:TryGetValue(oCol, OUT VAR oBlock)
                    e:Value := AsString(SELF:Grid:_EvalOnRow(e:RowIndex, oBlock))
                    e:FormattingApplied := TRUE
                ENDIF
            ENDIF

        // The Grid draws its own record mark: no second arrow from the DataGridView in the row header
        PRIVATE METHOD OnCellPainting(sender AS OBJECT, e AS DataGridViewCellPaintingEventArgs) AS VOID
            IF e:ColumnIndex == -1 .AND. e:RowIndex >= 0
                e:Paint(e:CellBounds, _AND(DataGridViewPaintParts.All, _NOT(DataGridViewPaintParts.ContentBackground)))
                e:Handled := TRUE
            ENDIF

        // Deleted mark: a black box at the right of the row header
        PRIVATE METHOD OnRowPostPaint(sender AS OBJECT, e AS DataGridViewRowPostPaintEventArgs) AS VOID
            IF SELF:IsRowDeleted(e:RowIndex)
                VAR nTop := e:RowBounds:Top + (e:RowBounds:Height - 8) / 2
                e:Graphics:FillRectangle(Brushes.Black, SELF:Grid:RowHeadersWidth - 11, nTop, 7, 8)
            ENDIF

        /// <summary>Is the record of this (zero based) row marked for deletion?</summary>
        PUBLIC METHOD IsRowDeleted(nRow AS INT) AS LOGIC
            VAR uDeleted := SELF:Grid:_EvalOnRow(nRow, SELF:_cbDeleted)
            RETURN IsLogic(uDeleted) .AND. (LOGIC) uDeleted

        PRIVATE METHOD OnRowHeaderClick(sender AS OBJECT, e AS DataGridViewCellMouseEventArgs) AS VOID
            IF ! SELF:_settings:NoDelete .AND. e:Button == MouseButtons.Left .AND. e:X >= SELF:Grid:RowHeadersWidth - 14
                SELF:Grid:_ToggleDeleted(e:RowIndex)
            ENDIF
    END CLASS
END NAMESPACE
