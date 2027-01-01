// Grid.prg
//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.


USING System
USING System.Collections.Generic
USING System.Text
USING System.Windows.Forms
USING System.ComponentModel
USING XSharp.VFP
USING XSharp.RT

BEGIN NAMESPACE XSharp.VFP.UI

    /// <summary>
    /// VFP-compatible data grid that wraps <see cref="System.Windows.Forms.DataGridView"/>.<br/>
    /// Provides full VFP Grid property coverage: data binding via <see cref="RecordSource"/>,
    /// column management via <see cref="Column(int)"/> / <see cref="ColumnCount"/>,
    /// display properties (<see cref="GridLines"/>, <see cref="GridLineColor"/>, <see cref="RowHeight"/>,
    /// <see cref="HeaderHeight"/>, <see cref="HighlightStyle"/>, <see cref="AlternatingRowColor"/>,
    /// <see cref="NullDisplay"/>, <see cref="Themes"/>), editing controls
    /// (<see cref="AllowAddNew"/>, <see cref="AllowDelete"/>, <see cref="AllowUpdate"/>,
    /// <see cref="AllowHeaderSizing"/>, <see cref="AllowRowSizing"/>, <see cref="AllowAutoColumnFit"/>),
    /// and navigation (<see cref="ActiveRow"/>, <see cref="ActiveColumn"/>, <see cref="RowColChange"/>,
    /// <see cref="DoScroll"/>).<br/>
    /// VFP events: <see cref="vfpAfterRowColChange"/>, <see cref="vfpBeforeRowColChange"/>,
    /// <see cref="vfpBeforeEditCell"/>, <see cref="vfpAfterEditCell"/>, <see cref="vfpColumnHeaderClick"/>,
    /// <see cref="vfpScrolled"/>, <see cref="vfpResize"/>, <see cref="vfpMoved"/> — plus the standard
    /// VFP control events (<c>vfpInit</c>, <c>vfpDestroy</c>, <c>vfpClick</c>, <c>vfpGotFocus</c>, etc.)
    /// inherited from the shared <c>VFPContainer.xh</c> include.<br/>
    /// New-row lifecycle (<see cref="AllowAddNew"/>) is managed entirely by this class — it never sets
    /// <c>DataGridView.AllowUserToAddRows</c> — to avoid WinForms ghost-row crash chains.
    /// </summary>
    PARTIAL CLASS Grid INHERIT System.Windows.Forms.DataGridView IMPLEMENTS IDynamicProperties, IDynamicProperties2, IVFPOwner



        // ── Selection colours ────────────────────────────────────────────────
        /// <summary>
        /// Background colour of the selected cell(s), mapped to <c>DefaultCellStyle.SelectionBackColor</c>.
        /// </summary>
        PROPERTY HighlightBackColor AS System.Drawing.Color
            GET ; RETURN SELF:DefaultCellStyle:SelectionBackColor ; END GET
            SET ; SELF:DefaultCellStyle:SelectionBackColor := VALUE ; END SET
        END PROPERTY

        /// <summary>
        /// Text colour of the selected cell(s), mapped to <c>DefaultCellStyle.SelectionForeColor</c>.
        /// </summary>
        PROPERTY HighlightForeColor AS System.Drawing.Color
            GET ; RETURN SELF:DefaultCellStyle:SelectionForeColor ; END GET
            SET ; SELF:DefaultCellStyle:SelectionForeColor := VALUE ; END SET
        END PROPERTY

        // ── Alternating row colour ───────────────────────────────────────────
        /// <summary>
        /// Background colour for even-numbered (alternating) rows, mapped to <c>AlternatingRowsDefaultCellStyle.BackColor</c>.
        /// </summary>
        PROPERTY AlternatingRowColor AS System.Drawing.Color
            GET ; RETURN SELF:AlternatingRowsDefaultCellStyle:BackColor ; END GET
            SET ; SELF:AlternatingRowsDefaultCellStyle:BackColor := VALUE ; END SET
        END PROPERTY

        // ── Row / column editing permissions ────────────────────────────────
        /// <summary>
        /// When <c>.T.</c>, the user can append new rows by pressing Down/Tab/Enter on the last row.<br/>
        /// Decoupled from <c>DataGridView.AllowUserToAddRows</c> (kept permanently <c>FALSE</c>);
        /// this class owns the entire new-row lifecycle via <c>_StartNewRow</c> / <c>_CommitNewRow</c>
        /// / <c>_DiscardNewRow</c> to avoid WinForms ghost-row crash chains.
        /// </summary>
        PROPERTY AllowAddNew AS LOGIC
            GET ; RETURN SELF:_allowAddNew ; END GET
            SET ; SELF:_allowAddNew := VALUE ; END SET
        END PROPERTY

        /// <summary>
        /// When <c>.T.</c>, the user can delete rows. Maps to <see cref="System.Windows.Forms.DataGridView.AllowUserToDeleteRows"/>.
        /// </summary>
        PROPERTY AllowDelete AS LOGIC
            GET ; RETURN SELF:AllowUserToDeleteRows ; END GET
            SET ; SELF:AllowUserToDeleteRows := VALUE ; END SET
        END PROPERTY

        /// <summary>
        /// When <c>.F.</c>, all cells are read-only. Maps to the inverse of <see cref="System.Windows.Forms.DataGridView.ReadOnly"/>.
        /// </summary>
        PROPERTY AllowUpdate AS LOGIC
            GET ; RETURN !SELF:ReadOnly ; END GET
            SET ; SELF:ReadOnly := !VALUE ; END SET
        END PROPERTY

        // ── RecordMark / DeleteMark ──────────────────────────────────────────
        /// <summary>
        /// When <c>.T.</c>, shows the row-header panel with a current-record arrow on the left.<br/>
        /// Maps to <see cref="System.Windows.Forms.DataGridView.RowHeadersVisible"/>. The constructor
        /// sets this to <c>.F.</c>; assigning <c>.T.</c> re-enables the row header panel.
        /// </summary>
        PROPERTY RecordMark AS LOGIC
            GET ; RETURN SELF:RowHeadersVisible ; END GET
            SET ; SELF:RowHeadersVisible := VALUE ; END SET
        END PROPERTY

        /// <summary>
        /// VFP DeleteMark — no direct WinForms equivalent; stored for source compatibility.
        /// </summary>
        PROPERTY DeleteMark AS LOGIC AUTO
        /// <summary>
        /// VFP Panel — no direct WinForms equivalent; stored for source compatibility.
        /// </summary>
        PROPERTY Panel AS INT AUTO



        PRIVATE _oldRowIndex AS LONG
        PRIVATE _oldColIndex AS LONG
        PRIVATE _rowColChange AS LONG

        PRIVATE _allowAddNew          AS LOGIC
        PRIVATE _pendingNewRow        AS LOGIC
        PRIVATE _pendingNewRowIndex   AS INT
        PRIVATE _pendingNewRowDirty   AS LOGIC
        PRIVATE _autoColumns          AS LOGIC
        // Row index (0-based) of the row that shows the RecordMark ▶ arrow; -1 = none.
        PRIVATE _recordMarkRow        AS INT
        // Re-entrancy guard: TRUE while WndProc is already inside a WM_PAINT call.
        PRIVATE _inWmPaint            AS LOGIC
        // Position snapshot taken by Form.Refresh() before painting; restored afterwards.
        PRIVATE _formSaveRecno        AS DWORD
        PRIVATE _formSaveEof          AS LOGIC
        PRIVATE _formSaveBof          AS LOGIC
        PRIVATE _formHasSave          AS LOGIC

        #define VFP_NAMED_MEMBERS   // __NamedMembers()
        #include "Headers/VFPContainer.xh"
        #include "Headers/VFPPropertiesDynamic.xh"
        #include "VFPProperties.xh"

        #include "ControlProperties.xh"


        CONSTRUCTOR(  ) STRICT
            SUPER()
            // Force a minimum value to the Row Template
            SELF:RowTemplate:Height := 24
            // We will manage the process through ColumnCount
            SELF:AutoGenerateColumns := FALSE
            // VFP RecordMark defaults to .T. — show a narrow row-header column with the current-record arrow
            SELF:RecordMark := TRUE
            SELF:RowHeadersWidth := 20
            SELF:RowHeadersWidthSizeMode := DataGridViewRowHeadersWidthSizeMode.DisableResizing
            // Per Default, in VFP you cannot add new rows to the grid
            SELF:AllowAddNew := FALSE
            // AllowUserToAddRows is always FALSE — we manage new rows ourselves
            SELF:AllowUserToAddRows := FALSE
            // TODO : Not sure about this one, but I guess that by default you cannot delete rows in a VFP Grid
            SELF:AllowUserToDeleteRows := FALSE
            // Per default, AutoColumns
            SELF:ColumnCount := -1
            // No RecordMark row yet — set after data binds
            SELF:_recordMarkRow := -1
            // Without RecordSource the grid shows the table that is open now
            SELF:_initialAlias := Alias()

            //
            SELF:SelectionChanged += System.EventHandler{ SELF, @VFPSelectionChanged() }
            SELF:CurrentCellChanged += System.EventHandler{ SELF, @VFPCurrentCellChanged() }
            SELF:CellLeave += System.Windows.Forms.DataGridViewCellEventHandler{ SELF, @VFPCellLeave() }
            SELF:CellBeginEdit += System.Windows.Forms.DataGridViewCellCancelEventHandler{ SELF, @VFPCellBeginEdit() }
            SELF:CellEndEdit += System.Windows.Forms.DataGridViewCellEventHandler{ SELF, @VFPCellEndEdit() }
            SELF:CellValueChanged += System.Windows.Forms.DataGridViewCellEventHandler{ SELF, @VFPCellValueChanged() }
            SELF:ColumnHeaderMouseClick += System.Windows.Forms.DataGridViewCellMouseEventHandler{ SELF, @VFPColumnHeaderMouseClick() }
            SELF:Size := System.Drawing.Size{320, 200}

            RETURN

        /// <summary>
        /// Returns the <see cref="Column"/> at the given 1-based index.<br/>
        /// VFP grids address columns as <c>Grid.Column(1)</c> … <c>Grid.Column(n)</c>;
        /// the underlying <c>DataGridView.Columns</c> collection is 0-based.
        /// </summary>
        PUBLIC METHOD Column( i AS INT ) AS Column
            // Warning, i is one-based; but the columns collection is zero based
            RETURN (Column)SELF:Columns[ i-1 ]


            // Todo
        PROPERTY FontSize AS Single
            GET
                VAR ft := SELF:Font
                RETURN ft:Size
            END GET
            SET
                VAR ft := SELF:Font
                VAR newFont := System.Drawing.Font{ ft:Name, (Single)VALUE, ft:Style, ft:Unit}
                SELF:Font := newFont
            END SET
        END PROPERTY


        /// <summary>
        /// Number of columns in the grid.<br/>
        /// Getting returns <c>Columns.Count</c>, or -1 as long as the columns must still be generated. Setting adds or removes
        /// <see cref="Column"/> objects to reach the requested count, also when the grid is data-bound. -1 removes all columns,
        /// and generates one for every field when the record source is set; a smaller value throws <see cref="System.ArgumentOutOfRangeException"/>.
        /// </summary>
        PUBLIC NEW PROPERTY ColumnCount AS LONG
            GET
                SELF:_CheckSource()
                IF SELF:_autoColumns
                    RETURN -1
                ENDIF
                RETURN Columns:Count
            END GET
            SET
                IF VALUE < -1
                    THROW ArgumentOutOfRangeException{ "ColumnCount" }
                ENDIF
                SELF:_CheckSource()
                SELF:_sourceWasClosed := FALSE
                IF VALUE == -1
                    // VFP ColumnCount = -1 means auto-generate when the record source is set. The existing columns are removed
                    SELF:_autoColumns := TRUE
                    SELF:Columns:Clear()
                    RETURN
                ENDIF
                SELF:_autoColumns := FALSE
                SELF:_SetColumnCount( VALUE )
            END SET
        END PROPERTY


        // Like in VFP a new column gets the first free name (Column1, Column2, ..), and the caption Header1
        PRIVATE METHOD _NewColumn() AS Column
            VAR oCol := Column{}
            oCol:Name := SELF:__FreeMemberName( "Column" )
            oCol:_SetDefaultHeader()
            RETURN oCol

        // oGrid.Column1 or, when the column has another name, oGrid.colName
        PRIVATE METHOD __NamedMembers() AS List<NameValuePair>
            VAR aMembers := List<NameValuePair>{}
            FOREACH oCol AS System.Windows.Forms.DataGridViewColumn IN SELF:Columns
                IF ! String.IsNullOrEmpty( oCol:Name )
                    aMembers:Add( NameValuePair{ oCol:Name, oCol } )
                ENDIF
            NEXT
            RETURN aMembers

        PRIVATE METHOD _SetColumnCount( columnMax AS LONG ) AS VOID
            LOCAL count AS LONG
            LOCAL count2 AS LONG
            //
            IF columnMax == Columns:Count
                RETURN
            ENDIF
            IF columnMax == 0
                Columns:Clear()
                RETURN
            ENDIF
            IF columnMax < Columns:Count
                WHILE columnMax < Columns:Count
                    count := Columns:Count
                    Columns:RemoveAt(count - 1)
                    IF Columns:Count >= count
                        EXIT
                    ENDIF
                END WHILE
                RETURN
            ENDIF
            WHILE columnMax > Columns:Count
                count2 := Columns:Count
                Columns:Add( SELF:_NewColumn() )
                IF Columns:Count <= count2
                    EXIT
                ENDIF
            END WHILE

            PROTECTED _currentSource	AS VFPDbDataSource
        INTERNAL _rowCondition     AS CODEBLOCK  // BROWSE FOR, set before RecordSource
        PRIVATE _inRefreshRows     AS LOGIC      // .T. while the visible records are read again
        PROTECTED _nameOfTable		AS STRING
        PROTECTED _bindingSource	AS System.Windows.Forms.BindingSource
        PRIVATE _initialAlias      AS STRING     // the current work area when the grid was created
        PRIVATE _hadSource         AS LOGIC      // .T. when the columns have shown the fields of a record source
        PRIVATE _disconnecting     AS LOGIC      // .T. while the grid is disconnected from its table
        PRIVATE _sourceWasClosed   AS LOGIC      // .T. when the columns were removed because the table was closed

            /// <summary>
        /// Name of the VFP work area (alias) that provides data for the grid.<br/>
        /// When set at runtime (not in design mode), <see cref="ApplyRecordSource"/> is called
        /// immediately: it opens the alias, creates a <see cref="VFPDbDataSource"/> and a
        /// <see cref="System.Windows.Forms.BindingSource"/>, binds them as the grid's <c>DataSource</c>,
        /// and calls <c>CreateDataColumns</c> to set header text for bound columns.<br/>
        /// Like in VFP a grid that already shows a table keeps its columns when it gets another record source: the first
        /// column then shows the first field, and so on. With an empty string, or a table that is not open, the columns
        /// stay in the grid without a field.
        /// </summary>
        PROPERTY RecordSource AS STRING
            SET
                IF SELF:DesignMode
                    IF !String.IsNullOrEmpty( VALUE )
                        SELF:_nameOfTable := VALUE
                    ENDIF
                    RETURN
                ENDIF
                SELF:_CheckSource()
                IF SELF:_sourceWasClosed
                    // The columns have been removed: start again with a column for every field
                    SELF:_sourceWasClosed := FALSE
                    SELF:_autoColumns := TRUE
                ENDIF
                SELF:_ReleaseSource()
                SELF:_nameOfTable := VALUE
                SELF:ApplyRecordSource()
            END SET
            GET
                RETURN IIF( String.IsNullOrEmpty(SELF:_nameOfTable), String.Empty, SELF:_nameOfTable )
            END GET
        END PROPERTY

        // Disconnects the grid from its table. The columns stay, but they do not show a field anymore
        PRIVATE METHOD _ReleaseSource() AS VOID
            IF SELF:_currentSource == NULL
                RETURN
            ENDIF
            IF SELF:IsCurrentCellInEditMode
                SELF:EndEdit()
            ENDIF
            VAR oSource := SELF:_currentSource
            VAR nRecno := oSource:SavePosition()
            VAR lEof := oSource:EoF
            VAR lBof := oSource:BoF
            SELF:_DisconnectSource()
            oSource:RestorePosition( nRecno, lEof, lBof )
            FOREACH oCol AS System.Windows.Forms.DataGridViewColumn IN SELF:Columns
                oCol:DataPropertyName := ""
            NEXT

        PRIVATE METHOD _DisconnectSource() AS VOID
            VAR oBinding := SELF:_bindingSource
            SELF:_disconnecting := TRUE
            SELF:_currentSource := NULL
            SELF:_bindingSource := NULL
            SELF:_pendingNewRow := FALSE
            SELF:_formHasSave := FALSE
            SELF:_recordMarkRow := -1
            TRY
                SELF:DataSource := NULL
                oBinding?:Dispose()
            FINALLY
                SELF:_disconnecting := FALSE
            END TRY

        // DataGridView shows a dialog when it cannot read a cell. Not when the table has been closed: the cells
        // are about to disappear, see _CheckSource()
        PROTECTED OVERRIDE METHOD OnDataError(displayErrorDialogIfNoHandler AS LOGIC, e AS System.Windows.Forms.DataGridViewDataErrorEventArgs) AS VOID
            IF SELF:_disconnecting .OR. ( SELF:_currentSource != NULL .AND. ! SELF:_currentSource:IsOpen )
                e:ThrowException := FALSE
                RETURN
            ENDIF
            SUPER:OnDataError(displayErrorDialogIfNoHandler, e)

        // Like in VFP the columns are removed when the table of the grid has been closed
        PRIVATE METHOD _CheckSource() AS VOID
            IF SELF:_currentSource != NULL .AND. ! SELF:_currentSource:IsOpen
                IF SELF:IsCurrentCellInEditMode
                    SELF:CancelEdit()
                ENDIF
                SELF:_DisconnectSource()
                SELF:Columns:Clear()
                SELF:_autoColumns := FALSE
                SELF:_hadSource := FALSE
                SELF:_sourceWasClosed := TRUE
            ENDIF

        // Like in VFP a grid without RecordSource shows the table that was open in the current work area
        // when the grid was created.
        INTERNAL METHOD _UseWorkArea() AS VOID
            IF ! SELF:DesignMode .AND. String.IsNullOrEmpty( SELF:_nameOfTable ) .AND. ! SELF:_hadSource .AND. ;
                ! String.IsNullOrEmpty( SELF:_initialAlias ) .AND. Used( SELF:_initialAlias )
                SELF:RecordSource := SELF:_initialAlias
            ENDIF

        /// <summary>
        /// Shows the current work area when there is no <see cref="RecordSource"/>. A form with a
        /// <see cref="DataEnvironment"/> sets the record source itself, see <see cref="Form.DoBindings"/>.
        /// </summary>
        PROTECTED OVERRIDE METHOD OnHandleCreated(e AS System.EventArgs) AS VOID
            SUPER:OnHandleCreated(e)
            IF ! ( SELF:FindForm() IS Form VAR oForm .AND. oForm:DataEnvironment != NULL )
                SELF:_UseWorkArea()
            ENDIF

        METHOD ApplyRecordSource() AS VOID
            IF String.IsNullOrEmpty(SELF:_nameOfTable) .OR. SELF:_currentSource != NULL
                RETURN
            ENDIF
            TRY
                VAR current := DbGetSelect()
                IF Used( SELF:_nameOfTable )
                    DbSelectArea( SELF:_nameOfTable )
                    SELF:_currentSource := VFPDbDataSource.CreateForCurrentArea()
                    IF SELF:_currentSource != NULL
                        SELF:_currentSource:ShowDeleted := SELF:_showDeleted
                        SELF:_currentSource:ShowRecno := FALSE
                        SELF:_currentSource:RowCondition := SELF:_rowCondition
                        DbSelectArea( current )
                        // Like in VFP the record pointer does not move
                        VAR nRecno := SELF:_currentSource:SavePosition()
                        VAR lEof := SELF:_currentSource:EoF
                        VAR lBof := SELF:_currentSource:BoF
                        SELF:_bindingSource := System.Windows.Forms.BindingSource{}
                        SELF:_bindingSource:DataSource := SELF:_currentSource
                        SELF:DataSource := SELF:_bindingSource
                        SELF:CreateDataColumns()
                        // Row 0 is the current one after binding: go to the row of the current record
                        VAR nRow := SELF:_currentSource:RowOf( nRecno )
                        IF nRow > 0 .AND. nRow < SELF:_currentSource:Count
                            SELF:_bindingSource:Position := nRow
                        ENDIF
                        SELF:_recordMarkRow := 0
                        SELF:_UpdateRecordMark( nRecno )
                        SELF:_currentSource:RestorePosition( nRecno, lEof, lBof )
                    ENDIF
                ENDIF
            CATCH
                NOP
            END TRY

        /// <summary>
        /// VFP RecordSourceType — how the RecordSource is interpreted (0=Table/Alias, 4=SQL). Stored; binding always uses the alias name directly via <see cref="VFPDbDataSource"/>.
        /// </summary>
        PROPERTY RecordSourceType AS LONG AUTO

        /// <summary>
        /// VFP SplitBar — split-view support; no WinForms equivalent. Stored for source compatibility.
        /// </summary>
        PROPERTY SplitBar AS LOGIC AUTO

        /// <summary>
        /// VFP Scrollbars setting: 0=None, 1=Horizontal, 2=Vertical, 3=Both.<br/>
        /// Maps to <see cref="System.Windows.Forms.DataGridView.ScrollBars"/>.
        /// </summary>
        PROPERTY VFPScrollbars AS LONG
            GET
                LOCAL _set := 0 AS LONG
                SWITCH SELF:ScrollBars
                    CASE System.Windows.Forms.ScrollBars.Horizontal
                        _set := 1
                    CASE System.Windows.Forms.ScrollBars.Vertical
                        _set := 2
                    CASE System.Windows.Forms.ScrollBars.Both
                        _set := 3
                END SWITCH
                RETURN _set
            END GET
            SET
                SWITCH VALUE
                    CASE 0
                        SELF:ScrollBars := System.Windows.Forms.ScrollBars.None
                    CASE 1
                        SELF:ScrollBars := System.Windows.Forms.ScrollBars.Horizontal
                    CASE 2
                        SELF:ScrollBars := System.Windows.Forms.ScrollBars.Vertical
                    CASE 3
                        SELF:ScrollBars := System.Windows.Forms.ScrollBars.Both
                END SWITCH
            END SET
        END PROPERTY

        /// <summary>
        /// Default height in pixels for data rows, applied via <c>RowTemplate.Height</c>.
        /// </summary>
        PROPERTY RowHeight AS INT GET SELF:RowTemplate:Height SET SELF:RowTemplate:Height := VALUE

        PROTECTED METHOD CreateDataColumns() AS VOID
            IF SELF:_hadSource .AND. SELF:ColumnCount > 0
                SELF:_ShowFields()
                RETURN
            ENDIF
            SELF:_hadSource := TRUE
            // When no columns were defined in the SCX (VFP auto-column mode), generate one per field.
            IF SELF:ColumnCount < 0 .AND. SELF:_currentSource != NULL
                SELF:_AutoGenerateColumns()
            ENDIF
            // Set HeaderText for explicitly-defined columns bound via ControlSource.
            LOCAL f AS INT
            FOR f := 1 UPTO SELF:ColumnCount
                LOCAL oCol AS Column
                oCol := (Column)SELF:Columns[ f-1 ]
                IF oCol:_IsNew .AND. String.IsNullOrEmpty( oCol:DataPropertyName )
                    // Like in VFP a new column without ControlSource shows the field with the same number
                    oCol:ControlSource := SELF:_FieldName( f )
                ENDIF
                IF !oCol:_IsNew .AND. !String.IsNullOrEmpty( oCol:DataPropertyName )
                    IF String.IsNullOrEmpty( oCol:HeaderText ) .OR. oCol:HeaderText == oCol:Name
                        oCol:HeaderText := oCol:DataPropertyName
                    ENDIF
                ENDIF
            NEXT

        // The grid has another record source: like in VFP every column shows the field with the same number, also when
        // it had another ControlSource. Only the captions that were made by the grid change.
        PRIVATE METHOD _ShowFields() AS VOID
            FOR VAR f := 1 UPTO SELF:ColumnCount
                VAR oCol := SELF:Columns[ f-1 ]
                VAR cField := SELF:_FieldName( f )
                oCol:DataPropertyName := cField
                IF oCol:HeaderCell IS Header VAR oHeader .AND. oHeader:_HasFieldCaption
                    oHeader:_SetFieldCaption( cField )
                ENDIF
            NEXT

        // Name of a field of the record source, empty when there are not so many fields
        PRIVATE METHOD _FieldName( nField AS INT ) AS STRING
            VAR nOld := DbGetSelect()
            TRY
                DbSelectArea( SELF:_nameOfTable )
                RETURN IIF( nField <= (INT) FCount(), FieldName( (DWORD) nField ), "" )
            CATCH
                RETURN ""
            FINALLY
                DbSelectArea( nOld )
            END TRY


        PRIVATE METHOD _AutoGenerateColumns() AS VOID
            VAR nOld := DbGetSelect()
            TRY
                DbSelectArea( SELF:_nameOfTable )
                VAR nFields := FCount()
                FOR VAR i := 1 UPTO nFields
                    VAR cName := FieldName( (DWORD) i )
                    VAR cType := (STRING) DbFieldInfo( DBS_TYPE, i )
                    VAR nLen  := (INT) DbFieldInfo( DBS_LEN, i )
                    VAR oCol := SELF:_NewColumn()
                    oCol:ControlSource := cName
                    oCol:Header:_SetFieldCaption( cName )
                    oCol:Width := _ColumnWidth( cType, nLen )
                    SELF:Columns:Add( oCol )
                NEXT
                // Like in VFP ColumnCount is now the number of columns
                SELF:_autoColumns := FALSE
            CATCH
                NOP
            FINALLY
                DbSelectArea( nOld )
            END TRY

        // Returns a pixel width appropriate for the VFP field type + declared length.
        // DBS_LEN is a binary storage size for I/B/T/Y/D/L/M, not a display width.
        INTERNAL STATIC METHOD _ColumnWidth( cType AS STRING, nLen AS INT ) AS INT
            SWITCH cType:ToUpper()
            CASE "L"   ; RETURN 40            // Logical: .T./.F.
            CASE "D"   ; RETURN 90            // Date: MM/DD/YYYY
            CASE "T"   ; RETURN 140           // DateTime
            CASE "I"   ; RETURN 65            // Integer (4-byte binary storage)
            CASE "B"   ; RETURN 80            // Double  (8-byte binary storage)
            CASE "Y"   ; RETURN 90            // Currency(8-byte binary storage)
            CASE "M"   ; RETURN 100           // Memo
            CASE "G"   ; RETURN 60            // General/OLE
            CASE "N"   ; RETURN Math.Max( 50, Math.Min( 150, nLen * 9 ) )   // Numeric
            OTHERWISE  ; RETURN Math.Max( 50, Math.Min( 250, nLen * 7 ) )   // Character and others
            END SWITCH


        PRIVATE _VFPAfterRowColChange AS VFPOverride
        /// <summary>
        /// Name of the VFP method called after the active row or column changes. Receives the new 1-based row index as <c>nLocation</c>. Wired to <c>DataGridView.CurrentCellChanged</c>.
        /// </summary>
        PROPERTY vfpAfterRowColChange AS STRING GET _VFPAfterRowColChange?:SendTo SET SELF:Set_AfterRowColChange( VFPOverride{SELF, VALUE} )

        METHOD Set_AfterRowColChange( methodCall AS VFPOverride ) AS VOID
            SELF:_VFPAfterRowColChange := methodCall

        /// <summary>
        /// Virtual VFP event method — override in a subclass to handle AfterRowColChange without a callback string. The base implementation calls <see cref="vfpAfterRowColChange"/>.
        /// </summary>
        VIRTUAL METHOD AfterRowColChange( nLocation AS LONG ) AS VOID
            IF SELF:_VFPAfterRowColChange != NULL
                SELF:_VFPAfterRowColChange:Call( <USUAL>{nLocation} )
            ENDIF

        VIRTUAL METHOD AfterRowColChange( ) AS VOID
            LOCAL nLocation := 0 AS LONG
            AfterRowColChange( nLocation )

        PRIVATE _VFPBeforeRowColChange AS VFPOverride
        /// <summary>
        /// Name of the VFP method called before the active row or column changes. Receives the old 1-based row index as <c>nLocation</c>. Wired to <c>DataGridView.CellLeave</c> for correct pre-move timing.
        /// </summary>
        PROPERTY vfpBeforeRowColChange AS STRING GET _VFPBeforeRowColChange?:SendTo SET SELF:Set_BeforeRowColChange( VFPOverride{SELF, VALUE} )

        METHOD Set_BeforeRowColChange( methodCall AS VFPOverride ) AS VOID
            SELF:_VFPBeforeRowColChange := methodCall

        /// <summary>
        /// Virtual VFP event method — override in a subclass to handle BeforeRowColChange without a callback string. The base implementation calls <see cref="vfpBeforeRowColChange"/>.
        /// </summary>
        VIRTUAL METHOD BeforeRowColChange( nLocation AS LONG ) AS VOID
            IF SELF:_VFPBeforeRowColChange != NULL
                SELF:_VFPBeforeRowColChange:Call( <USUAL>{nLocation} )
            ENDIF

        VIRTUAL METHOD BeforeRowColChange( ) AS VOID
            LOCAL nLocation := 0 AS LONG
            BeforeRowColChange( nLocation )

        // ── BeforeEditCell / AfterEditCell ────────────────────────────────────
        PRIVATE _VFPBeforeEditCell AS VFPOverride
        /// <summary>
        /// Name of the VFP method called before a cell enters edit mode. Receives 1-based <c>nRow</c> and <c>nCol</c>. Wired to <c>DataGridView.CellBeginEdit</c>.
        /// </summary>
        PROPERTY vfpBeforeEditCell AS STRING GET _VFPBeforeEditCell?:SendTo SET SELF:Set_BeforeEditCell( VFPOverride{SELF, VALUE} )

        METHOD Set_BeforeEditCell( methodCall AS VFPOverride ) AS VOID
            SELF:_VFPBeforeEditCell := methodCall

        VIRTUAL METHOD BeforeEditCell( nRow AS LONG, nCol AS LONG ) AS VOID
            IF SELF:_VFPBeforeEditCell != NULL
                SELF:_VFPBeforeEditCell:Call( <USUAL>{nRow, nCol} )
            ENDIF

        VIRTUAL METHOD BeforeEditCell( ) AS VOID
            LOCAL nRow := 0 AS LONG
            LOCAL nCol := 0 AS LONG
            BeforeEditCell( nRow, nCol )

        METHOD VFPCellBeginEdit( sender AS OBJECT, e AS System.Windows.Forms.DataGridViewCellCancelEventArgs ) AS VOID
            SELF:BeforeEditCell( e:RowIndex + 1, e:ColumnIndex + 1 )

        PRIVATE _VFPAfterEditCell AS VFPOverride
        /// <summary>
        /// Name of the VFP method called after a cell exits edit mode. Receives 1-based <c>nRow</c> and <c>nCol</c>. Wired to <c>DataGridView.CellEndEdit</c>.
        /// </summary>
        PROPERTY vfpAfterEditCell AS STRING GET _VFPAfterEditCell?:SendTo SET SELF:Set_AfterEditCell( VFPOverride{SELF, VALUE} )

        METHOD Set_AfterEditCell( methodCall AS VFPOverride ) AS VOID
            SELF:_VFPAfterEditCell := methodCall

        VIRTUAL METHOD AfterEditCell( nRow AS LONG, nCol AS LONG ) AS VOID
            IF SELF:_VFPAfterEditCell != NULL
                SELF:_VFPAfterEditCell:Call( <USUAL>{nRow, nCol} )
            ENDIF

        VIRTUAL METHOD AfterEditCell( ) AS VOID
            LOCAL nRow := 0 AS LONG
            LOCAL nCol := 0 AS LONG
            AfterEditCell( nRow, nCol )

        METHOD VFPCellEndEdit( sender AS OBJECT, e AS System.Windows.Forms.DataGridViewCellEventArgs ) AS VOID
            SELF:AfterEditCell( e:RowIndex + 1, e:ColumnIndex + 1 )

        // ── OnColumnHeaderClick ───────────────────────────────────────────────
        PRIVATE _VFPColumnHeaderClick AS VFPOverride
        /// <summary>
        /// Name of the VFP method called when the user clicks any column header. Receives the 1-based column index as <c>nCol</c>. Wired to <c>DataGridView.ColumnHeaderMouseClick</c>.
        /// </summary>
        PROPERTY vfpColumnHeaderClick AS STRING GET _VFPColumnHeaderClick?:SendTo SET SELF:Set_ColumnHeaderClick( VFPOverride{SELF, VALUE} )

        METHOD Set_ColumnHeaderClick( methodCall AS VFPOverride ) AS VOID
            SELF:_VFPColumnHeaderClick := methodCall

        VIRTUAL METHOD ColumnHeaderClick( nCol AS LONG ) AS VOID
            IF SELF:_VFPColumnHeaderClick != NULL
                SELF:_VFPColumnHeaderClick:Call( <USUAL>{nCol} )
            ENDIF

        METHOD VFPColumnHeaderMouseClick( sender AS OBJECT, e AS System.Windows.Forms.DataGridViewCellMouseEventArgs ) AS VOID
            SELF:ColumnHeaderClick( e:ColumnIndex + 1 )

        // CellLeave fires before focus moves to the next cell — correct timing for BeforeRowColChange.
        // e.RowIndex / e.ColumnIndex are the cell being LEFT (VFP nLocation = old position).
        METHOD VFPCellLeave( sender AS OBJECT, e AS System.Windows.Forms.DataGridViewCellEventArgs ) AS VOID
            SELF:BeforeRowColChange( e:RowIndex + 1 )

        /// <summary>
        /// Internal CurrentCellChanged. Fires AfterRowColChange with the NEW cell position.
        /// </summary>
        /// <param name="sender"></param>
        /// <param name="e"></param>
        METHOD VFPCurrentCellChanged(sender AS OBJECT, e AS System.EventArgs) AS VOID
            // Detect leaving the pending new row
            IF SELF:_pendingNewRow .AND. SELF:_oldRowIndex == SELF:_pendingNewRowIndex
                IF SELF:CurrentCell == NULL .OR. SELF:CurrentCell:RowIndex != SELF:_pendingNewRowIndex
                    IF SELF:_pendingNewRowDirty
                        SELF:_CommitNewRow()
                    ELSE
                        SELF:_DiscardNewRow()
                    ENDIF
                ENDIF
            ENDIF
            // Track what changed (row, col, or both) for the RowColChange property.
            IF SELF:CurrentCell != NULL
                IF SELF:_oldRowIndex != SELF:CurrentCell:RowIndex
                    SELF:_rowColChange := 1 // Row
                ENDIF
                IF SELF:_oldColIndex != SELF:CurrentCell:ColumnIndex
                    SELF:_rowColChange += 2 // == 2 Col only; == 3 Both
                ENDIF
                // Move the RecordMark ▶ to the new current row and repaint the headers.
                LOCAL nNewRow := SELF:CurrentCell:RowIndex AS INT
                IF nNewRow != SELF:_recordMarkRow
                    LOCAL nOld := SELF:_recordMarkRow AS INT
                    SELF:_recordMarkRow := nNewRow
                    IF nOld >= 0 .AND. nOld < SELF:Rows:Count
                        SELF:InvalidateRow(nOld)
                    ENDIF
                    SELF:InvalidateRow(nNewRow)
                ENDIF
                // AfterRowColChange receives the NEW location (1-based row index).
                SELF:AfterRowColChange( SELF:CurrentCell:RowIndex + 1 )
            ENDIF

        /// <summary>
        /// Internal SelectionChanged, use to get "old" Row & Col
        /// </summary>
        /// <param name="sender"></param>
        /// <param name="e"></param>
        METHOD VFPSelectionChanged(sender AS OBJECT, e AS System.EventArgs) AS VOID
            //
            IF SELF:CurrentCell != NULL
                SELF:_oldRowIndex  := SELF:CurrentCell:RowIndex
                SELF:_oldColIndex  := SELF:CurrentCell:ColumnIndex
                SELF:_rowColChange := 0
            ELSE
                SELF:_oldRowIndex  := 0
                SELF:_oldColIndex  := 0
                SELF:_rowColChange := 0
            ENDIF

        /// <summary>
        /// After <see cref="AfterRowColChange"/> fires, indicates what changed: 0=nothing, 1=row,
        /// 2=column, 3=both row and column. Reset to 0 on <c>SelectionChanged</c>.
        /// </summary>
        PROPERTY RowColChange AS LONG GET SELF:_rowColChange

        /// <summary>
        /// Synchronises the binding-source position to the current RDD record number, then fires
        /// <see cref="vfpRefresh"/> (if set), and finally calls <c>base.Refresh()</c> to repaint.<br/>
        /// The RDD record pointer is saved before the repaint (DataGridView rows access the RDD
        /// sequentially, leaving it at the last painted row) and restored afterwards.
        /// </summary>
        OVERRIDE METHOD Refresh() AS VOID
            // Update the RecordMark ▶ position from the current RDD state.
            // Save/restore of the RDD pointer is handled in WndProc (WM_PAINT), which fires
            // for every repaint regardless of whether Refresh() or a form-level cascade caused it.
            SELF:_CheckSource()
            IF SELF:_currentSource != NULL
                SELF:_RefreshRows()
                SELF:_UpdateRecordMark( SELF:_currentSource:RecNo )
            ENDIF
            IF SELF:_VFPRefresh != NULL .AND. !SELF:_VFPRefresh:InCall
                SELF:_VFPRefresh:Call()
            ENDIF
            SUPER:Refresh()

        /// <summary>
        /// Intercepts every <c>WM_PAINT</c> (0x000F) message to save and restore the RDD record
        /// pointer around the DataGridView repaint.<br/>
        /// <c>DataGridView</c> accesses rows sequentially through <see cref="VFPDbDataSource"/>
        /// during painting, leaving the RDD at the last visible row. This override restores it to
        /// whatever record was current before the paint, regardless of whether the repaint was
        /// triggered by a direct <see cref="Refresh"/> call or by a parent-form WM_PAINT cascade
        /// (which bypasses the <c>Refresh()</c> virtual method entirely).
        /// </summary>
        PROTECTED OVERRIDE METHOD WndProc(m REF System.Windows.Forms.Message) AS VOID
            IF m:Msg == 0x000F .AND. !SELF:_inWmPaint
                SELF:_CheckSource()
            ENDIF
            IF m:Msg == 0x000F .AND. !SELF:_inWmPaint .AND. SELF:_currentSource != NULL
                LOCAL nSavedRecno := SELF:_currentSource:SavePosition() AS DWORD
                LOCAL lSavedEof   := SELF:_currentSource:EoF           AS LOGIC
                LOCAL lSavedBof   := SELF:_currentSource:BoF           AS LOGIC
                SELF:_inWmPaint := TRUE
                TRY
                    SUPER:WndProc(REF m)
                FINALLY
                    SELF:_inWmPaint := FALSE
                    SELF:_currentSource:RestorePosition(nSavedRecno, lSavedEof, lSavedBof)
                END TRY
                RETURN
            ENDIF
            SUPER:WndProc(REF m)

        /// <summary>
        /// Called by <see cref="Form.Refresh"/> before painting begins. Snapshots the current RDD
        /// position so <see cref="RestoreRDDPosition"/> can undo any navigation the BindingSource
        /// performs after the paint (cache-hit accesses via <c>DbDataSource[Position]</c> that
        /// bypass <see cref="WndProc"/>'s own save/restore).
        /// </summary>
        INTERNAL METHOD SaveRDDPosition() AS VOID
            SELF:_CheckSource()
            IF SELF:_currentSource != NULL
                SELF:_formSaveRecno := SELF:_currentSource:SavePosition()
                SELF:_formSaveEof   := SELF:_currentSource:EoF
                SELF:_formSaveBof   := SELF:_currentSource:BoF
                SELF:_formHasSave   := TRUE
                SELF:_RefreshRows()
                // Update the RecordMark ▶ row NOW, before the repaint (and before Cursor.Sync)
                // moves the RDD pointer.  At EOF RecNo = RecCount+1, which is out of bounds for
                // the DataGridView; clamp it to the last real row so the arrow stays visible.
                SELF:_UpdateRecordMark( SELF:_formSaveRecno )
            ENDIF

        // Moves the RecordMark ▶ to the row of a record. The mark does not move when the record is hidden.
        PRIVATE METHOD _UpdateRecordMark( nRecno AS DWORD ) AS VOID
            LOCAL nPos := SELF:_currentSource:RowOf( nRecno ) AS INT
            IF nPos < 0
                IF nRecno > 0
                    RETURN
                ENDIF
                nPos := 0
            ELSEIF SELF:Rows:Count > 0 .AND. nPos >= SELF:Rows:Count
                // EOF: RecNo = RecCount+1 (out of bounds) — keep arrow at last real row.
                nPos := SELF:Rows:Count - 1
            ENDIF
            SELF:_recordMarkRow := nPos

        // Reads the visible records again (SET DELETED ON, filter, ...) and rebuilds the rows when they have
        // changed. Not while the user is editing a cell or a new row. The RDD position is not changed.
        PRIVATE METHOD _RefreshRows() AS VOID
            IF SELF:_inRefreshRows .OR. SELF:_bindingSource == NULL .OR. SELF:_pendingNewRow .OR. SELF:IsCurrentCellInEditMode
                RETURN
            ENDIF
            LOCAL nSavedRecno := SELF:_currentSource:SavePosition() AS DWORD
            LOCAL lSavedEof   := SELF:_currentSource:EoF           AS LOGIC
            LOCAL lSavedBof   := SELF:_currentSource:BoF           AS LOGIC
            SELF:_inRefreshRows := TRUE
            TRY
                IF SELF:_currentSource:RefreshRows()
                    SELF:_bindingSource:ResetBindings( FALSE )
                    SELF:_currentSource:RestorePosition( nSavedRecno, lSavedEof, lSavedBof )
                ENDIF
            FINALLY
                SELF:_inRefreshRows := FALSE
            END TRY

        /// <summary>
        /// Called by <see cref="Form.Refresh"/> after <c>SUPER:Refresh()</c> completes (after
        /// all painting AND any post-paint BindingSource data access). Restores the RDD to the
        /// state captured by <see cref="SaveRDDPosition"/>.
        /// </summary>
        INTERNAL METHOD RestoreRDDPosition() AS VOID
            IF SELF:_formHasSave .AND. SELF:_currentSource != NULL
                SELF:_currentSource:RestorePosition(SELF:_formSaveRecno, SELF:_formSaveEof, SELF:_formSaveBof)
                SELF:_formHasSave := FALSE
            ENDIF

        /// <summary>
        /// Draws the VFP RecordMark ▶ glyph in the row-header area of the current-record row.<br/>
        /// The DataGridView's built-in current-row indicator is not relied upon because it is
        /// suppressed at narrow header widths and by certain visual-style themes.
        /// <see cref="_recordMarkRow"/> (0-based) is updated by <see cref="Refresh"/> (external
        /// navigation) and by <see cref="VFPCurrentCellChanged"/> (in-grid navigation).
        /// </summary>
        PROTECTED OVERRIDE METHOD OnRowPostPaint(e AS System.Windows.Forms.DataGridViewRowPostPaintEventArgs) AS VOID
            SUPER:OnRowPostPaint(e)
            // Only paint when RecordMark is on and this is the marked row.
            IF !SELF:RecordMark .OR. SELF:_recordMarkRow < 0 .OR. e:RowIndex != SELF:_recordMarkRow
                RETURN
            ENDIF
            // Draw a solid right-pointing triangle centred in the row-header column.
            LOCAL g  := e:Graphics                        AS System.Drawing.Graphics
            LOCAL rh := SELF:RowHeadersWidth              AS INT
            LOCAL rht := e:RowBounds:Top                  AS INT
            LOCAL rhh := e:RowBounds:Height               AS INT
            // Triangle dimensions: scale with row height, but cap to fit the header column.
            LOCAL arrowH := Math.Min(rhh / 2, rh - 6)    AS INT
            IF arrowH < 4 ; arrowH := 4 ; ENDIF
            LOCAL arrowW := arrowH                        AS INT
            LOCAL x := (rh - arrowW) / 2                 AS INT
            LOCAL y := rht + (rhh - arrowH) / 2          AS INT
            VAR pts := <System.Drawing.Point>{ ;
                System.Drawing.Point{x,          y}, ;
                System.Drawing.Point{x,          y + arrowH}, ;
                System.Drawing.Point{x + arrowW, y + arrowH / 2} }
            //
            BEGIN USING VAR brush := System.Drawing.SolidBrush{ System.Drawing.SystemColors.ControlText }
                g:SmoothingMode := System.Drawing.Drawing2D.SmoothingMode.AntiAlias
                g:FillPolygon(brush, pts)
                g:SmoothingMode := System.Drawing.Drawing2D.SmoothingMode.Default
            END USING

        /// <summary>
        /// Selects the cell at the given 1-based row and column indices.
        /// </summary>
        METHOD ActivateCell( nRow AS INT, nCol AS INT ) AS VOID
            //
            IF ( nRow <= SELF:Rows:Count )
                //dgView.rows[0].Cells[0].selected = true,
                VAR oneRow := SELF:Rows[ nRow - 1]
                IF ( nCol < oneRow:Cells:Count )
                    oneRow:Cells[ nCol - 1 ]:Selected := TRUE
                ENDIF
            ENDIF
        END METHOD

        /// <summary>
        /// 1-based row index of the currently active cell, or 0 when no cell is active.
        /// </summary>
        PROPERTY ActiveRow AS INT
            GET
                LOCAL nRow := 0 AS INT
                IF SELF:CurrentCell != NULL
                    nRow := SELF:CurrentCell:RowIndex + 1  // 1-based
                ENDIF
                RETURN nRow
            END GET
        END PROPERTY

        /// <summary>
        /// 1-based column index of the currently active cell, or 0 when no cell is active.
        /// </summary>
        PROPERTY ActiveColumn AS INT
            GET
                LOCAL nCol := 0 AS INT
                IF SELF:CurrentCell != NULL
                    nCol := SELF:CurrentCell:ColumnIndex + 1  // 1-based
                ENDIF
                RETURN nCol
            END GET
        END PROPERTY


        PRIVATE _gridLineWidth AS INT
        /// <summary>
        /// Height (in pixels) of the divider line drawn below each row. Reads from the first row's <c>DividerHeight</c>; writing sets <c>DividerHeight</c> on all existing rows.
        /// </summary>
        PROPERTY GridLineWidth AS INT
            GET
                // Let's say that the first row will give the info
                IF SELF:Rows:Count > 0
                    VAR firstRow := SELF:Rows[0]
                    _gridLineWidth := firstRow:DividerHeight
                ELSE
                    _gridLineWidth := 1
                ENDIF
                RETURN _gridLineWidth
            END GET

            SET
                IF SELF:Rows:Count > 0
                    FOREACH dRow AS DataGridViewRow IN SELF:Rows
                        dRow:DividerHeight := VALUE
                    NEXT
                ENDIF
            END SET
        END PROPERTY

        // ── AllowHeaderSizing ─────────────────────────────────────────────────
        /// <summary>
        /// When <c>.T.</c>, the user can drag the column-header row height. Maps to <see cref="System.Windows.Forms.DataGridView.ColumnHeadersHeightSizeMode"/> (<c>EnableResizing</c> vs <c>DisableResizing</c>).
        /// </summary>
        PROPERTY AllowHeaderSizing AS LOGIC
            GET ; RETURN SELF:ColumnHeadersHeightSizeMode == DataGridViewColumnHeadersHeightSizeMode.EnableResizing ; END GET
            SET ; SELF:ColumnHeadersHeightSizeMode := IIF(VALUE, DataGridViewColumnHeadersHeightSizeMode.EnableResizing, DataGridViewColumnHeadersHeightSizeMode.DisableResizing) ; END SET
        END PROPERTY

        // ── AllowRowSizing ────────────────────────────────────────────────────
        /// <summary>
        /// When <c>.T.</c>, the user can drag row dividers to resize individual rows. Maps to <see cref="System.Windows.Forms.DataGridView.AllowUserToResizeRows"/>.
        /// </summary>
        PROPERTY AllowRowSizing AS LOGIC
            GET ; RETURN SELF:AllowUserToResizeRows ; END GET
            SET ; SELF:AllowUserToResizeRows := VALUE ; END SET
        END PROPERTY

        // ── HighlightStyle ────────────────────────────────────────────────────
        /// <summary>
        /// VFP selection style: 0=full-row highlight (default), 1=cell-level box.<br/>
        /// Maps to <see cref="System.Windows.Forms.DataGridView.SelectionMode"/>
        /// (<c>FullRowSelect</c> or <c>CellSelect</c>).
        /// </summary>
        PROPERTY HighlightStyle AS LONG
            GET
                SWITCH SELF:SelectionMode
                CASE DataGridViewSelectionMode.CellSelect ; RETURN 1
                OTHERWISE                                 ; RETURN 0
                END SWITCH
            END GET
            SET
                SWITCH VALUE
                CASE 1 ; SELF:SelectionMode := DataGridViewSelectionMode.CellSelect
                OTHERWISE ; SELF:SelectionMode := DataGridViewSelectionMode.FullRowSelect
                END SWITCH
            END SET
        END PROPERTY

        // ── AllowAutoColumnFit ────────────────────────────────────────────────
        /// <summary>
        /// 0=columns keep their defined widths; 1=columns auto-size to fit their content.<br/>
        /// Maps to <see cref="System.Windows.Forms.DataGridView.AutoSizeColumnsMode"/>
        /// (<c>None</c> or <c>AllCells</c>).
        /// </summary>
        PROPERTY AllowAutoColumnFit AS LONG
            GET ; RETURN IIF(SELF:AutoSizeColumnsMode == DataGridViewAutoSizeColumnsMode.None, 0, 1) ; END GET
            SET ; SELF:AutoSizeColumnsMode := IIF(VALUE != 0, DataGridViewAutoSizeColumnsMode.AllCells, DataGridViewAutoSizeColumnsMode.None) ; END SET
        END PROPERTY

        // ── Themes ────────────────────────────────────────────────────────────
        /// <summary>
        /// When <c>.T.</c>, column headers use OS visual styles (XP themes). Maps to <see cref="System.Windows.Forms.DataGridView.EnableHeadersVisualStyles"/>.
        /// </summary>
        PROPERTY Themes AS LOGIC
            GET ; RETURN SELF:EnableHeadersVisualStyles ; END GET
            SET ; SELF:EnableHeadersVisualStyles := VALUE ; END SET
        END PROPERTY

        /// <summary>
        /// The value of the currently active cell as a VFP USUAL, or <c>NIL</c> when no cell is active.
        /// </summary>
        PROPERTY Value AS USUAL
            GET
                IF SELF:CurrentCell != NULL
                    RETURN SELF:CurrentCell:Value
                ENDIF
                RETURN NIL
            END GET
        END PROPERTY

        /// <summary>
        /// When <c>.T.</c>, deleted RDD records are included in the grid display.<br/>
        /// Forwarded to <see cref="VFPDbDataSource.ShowDeleted"/> when the data source is active.
        /// </summary>
        PRIVATE _showDeleted AS LOGIC
        PROPERTY ShowDeleted AS LOGIC
            GET
                RETURN _showDeleted
            END GET
            SET
                _showDeleted := VALUE
                IF SELF:_currentSource != NULL
                    SELF:_currentSource:ShowDeleted := VALUE
                ENDIF
            END SET
        END PROPERTY

        // DataGridView does not subscribe to KeyPress automatically.
        // ControlEventHandlers.xh only stores the handler; we must dispatch it here.
        PROTECTED OVERRIDE METHOD OnKeyPress(e AS System.Windows.Forms.KeyPressEventArgs) AS VOID
            SUPER:OnKeyPress(e)
            SELF:OnVFPKeyPress(SELF, e)

        // ── GridLines ─────────────────────────────────────────────────────────
        /// <summary>
        /// VFP GridLines: 0=None, 1=Horizontal, 2=Vertical, 3=Both (default).<br/>
        /// Maps to <see cref="System.Windows.Forms.DataGridView.CellBorderStyle"/>
        /// (<c>None</c>, <c>SingleHorizontal</c>, <c>SingleVertical</c>, <c>Single</c>).
        /// </summary>
        PROPERTY GridLines AS LONG
            GET
                SWITCH SELF:CellBorderStyle
                CASE DataGridViewCellBorderStyle.SingleHorizontal  ; RETURN 1
                CASE DataGridViewCellBorderStyle.SingleVertical    ; RETURN 2
                CASE DataGridViewCellBorderStyle.Single            ; RETURN 3
                OTHERWISE                                          ; RETURN 0
                END SWITCH
            END GET
            SET
                SWITCH VALUE
                CASE 0 ; SELF:CellBorderStyle := DataGridViewCellBorderStyle.None
                CASE 1 ; SELF:CellBorderStyle := DataGridViewCellBorderStyle.SingleHorizontal
                CASE 2 ; SELF:CellBorderStyle := DataGridViewCellBorderStyle.SingleVertical
                OTHERWISE ; SELF:CellBorderStyle := DataGridViewCellBorderStyle.Single
                END SWITCH
            END SET
        END PROPERTY

        // ── GridLineColor ─────────────────────────────────────────────────────
        /// <summary>
        /// Colour of the grid cell borders, mapped to <see cref="System.Windows.Forms.DataGridView.GridColor"/>.
        /// </summary>
        PROPERTY GridLineColor AS System.Drawing.Color
            GET ; RETURN SELF:GridColor ; END GET
            SET ; SELF:GridColor := VALUE ; END SET
        END PROPERTY

        // ── HeaderHeight ──────────────────────────────────────────────────────
        /// <summary>
        /// Height in pixels of the column-header row.<br/>
        /// Setting this property also sets <see cref="System.Windows.Forms.DataGridView.ColumnHeadersHeightSizeMode"/>
        /// to <c>DisableResizing</c> so the explicit height is preserved.
        /// Values ≤ 0 are ignored.
        /// </summary>
        PROPERTY HeaderHeight AS INT
            GET
                RETURN SELF:ColumnHeadersHeight
            END GET
            SET
                IF VALUE > 0
                    SELF:ColumnHeadersHeight := VALUE
                    SELF:ColumnHeadersHeightSizeMode := DataGridViewColumnHeadersHeightSizeMode.DisableResizing
                ENDIF
            END SET
        END PROPERTY

        // ── NullDisplay ───────────────────────────────────────────────────────
        /// <summary>
        /// String displayed in a cell when its value is <c>NULL</c>. Mapped to <c>DefaultCellStyle.NullValue</c>.
        /// </summary>
        PROPERTY NullDisplay AS STRING
            GET
                RETURN (STRING) SELF:DefaultCellStyle:NullValue
            END GET
            SET
                SELF:DefaultCellStyle:NullValue := VALUE
            END SET
        END PROPERTY

        // ── Resize / Moved events ─────────────────────────────────────────────
        PRIVATE _VFPResize AS VFPOverride
        /// <summary>
        /// Name of the VFP method called when the grid control is resized.
        /// </summary>
        [System.ComponentModel.Category("VFP Events"), System.ComponentModel.DefaultValue("")];
        PROPERTY vfpResize AS STRING GET _VFPResize?:SendTo SET _VFPResize := VFPOverride{SELF, VALUE}

        PROTECTED OVERRIDE METHOD OnResize(e AS System.EventArgs) AS VOID
            SUPER:OnResize(e)
            IF SELF:_VFPResize != NULL
                SELF:_VFPResize:Call()
            ENDIF

        PRIVATE _VFPMoved AS VFPOverride
        /// <summary>
        /// Name of the VFP method called when the grid control is moved.
        /// </summary>
        [System.ComponentModel.Category("VFP Events"), System.ComponentModel.DefaultValue("")];
        PROPERTY vfpMoved AS STRING GET _VFPMoved?:SendTo SET _VFPMoved := VFPOverride{SELF, VALUE}

        PROTECTED OVERRIDE METHOD OnMove(e AS System.EventArgs) AS VOID
            SUPER:OnMove(e)
            IF SELF:_VFPMoved != NULL
                SELF:_VFPMoved:Call()
            ENDIF

        // ── Scrolled event ────────────────────────────────────────────────────
        PRIVATE _VFPScrolled AS VFPOverride
        /// <summary>
        /// Name of the VFP method called when the grid is scrolled. Receives a direction code as <c>nDirection</c>:
        /// 1=up, 2=down, 3=left, 4=right, 5=page-up, 6=page-down, 7=leftmost, 8=rightmost.<br/>
        /// Assigning this property wires the <c>DataGridView.Scroll</c> event automatically.
        /// </summary>
        [System.ComponentModel.Category("VFP Events"), System.ComponentModel.DefaultValue("")];
        PROPERTY vfpScrolled AS STRING GET _VFPScrolled?:SendTo SET SELF:Set_Scrolled( VFPOverride{SELF, VALUE} )

        METHOD Set_Scrolled( methodCall AS VFPOverride ) AS VOID
            SELF:Scroll += System.Windows.Forms.ScrollEventHandler{ SELF, @VFPOnScroll() }
            SELF:_VFPScrolled := methodCall

        VIRTUAL METHOD Scrolled( nDirection AS LONG ) AS VOID
            IF SELF:_VFPScrolled != NULL
                SELF:_VFPScrolled:Call( <USUAL>{nDirection} )
            ENDIF

        PRIVATE METHOD VFPOnScroll( sender AS OBJECT, e AS System.Windows.Forms.ScrollEventArgs ) AS VOID
            LOCAL nDir AS LONG
            IF e:ScrollOrientation == System.Windows.Forms.ScrollOrientation.VerticalScroll
                SWITCH e:Type
                CASE System.Windows.Forms.ScrollEventType.SmallDecrement  ; nDir := 1
                CASE System.Windows.Forms.ScrollEventType.SmallIncrement  ; nDir := 2
                CASE System.Windows.Forms.ScrollEventType.LargeDecrement  ; nDir := 5
                CASE System.Windows.Forms.ScrollEventType.LargeIncrement  ; nDir := 6
                OTHERWISE                                                   ; nDir := 0
                END SWITCH
            ELSE
                SWITCH e:Type
                CASE System.Windows.Forms.ScrollEventType.SmallDecrement  ; nDir := 3
                CASE System.Windows.Forms.ScrollEventType.SmallIncrement  ; nDir := 4
                CASE System.Windows.Forms.ScrollEventType.First           ; nDir := 7
                CASE System.Windows.Forms.ScrollEventType.Last            ; nDir := 8
                OTHERWISE                                                   ; nDir := 0
                END SWITCH
            ENDIF
            IF nDir != 0
                SELF:Scrolled( nDir )
            ENDIF

        // ── DeleteColumns ─────────────────────────────────────────────────────
        /// <summary>
        /// Removes the column at the given 1-based index. Silently ignored if <c>n</c> is out of range.
        /// </summary>
        METHOD DeleteColumns( n AS INT ) AS VOID
            IF n >= 1 .AND. n <= SELF:Columns:Count
                SELF:Columns:RemoveAt( n - 1 )
            ENDIF

        // ── DoScroll ──────────────────────────────────────────────────────────
        /// <summary>
        /// Programmatically scrolls the grid. <c>nDirection</c> uses the same codes as <see cref="vfpScrolled"/>:
        /// 1=up one row, 2=down one row, 3=left one column, 4=right one column,
        /// 5=page up, 6=page down, 7=leftmost column, 8=rightmost column.
        /// </summary>
        METHOD DoScroll( nDirection AS INT ) AS VOID
            SWITCH nDirection
            CASE 1 // up one row
                IF SELF:FirstDisplayedScrollingRowIndex > 0
                    SELF:FirstDisplayedScrollingRowIndex -= 1
                ENDIF
            CASE 2 // down one row
                IF SELF:FirstDisplayedScrollingRowIndex < SELF:RowCount - 1
                    SELF:FirstDisplayedScrollingRowIndex += 1
                ENDIF
            CASE 3 // left one column
                IF SELF:FirstDisplayedScrollingColumnIndex > 0
                    SELF:FirstDisplayedScrollingColumnIndex -= 1
                ENDIF
            CASE 4 // right one column
                IF SELF:FirstDisplayedScrollingColumnIndex < SELF:ColumnCount - 1
                    SELF:FirstDisplayedScrollingColumnIndex += 1
                ENDIF
            CASE 5 // page up
                VAR visRows := SELF:DisplayedRowCount(FALSE)
                SELF:FirstDisplayedScrollingRowIndex := Math.Max(0, SELF:FirstDisplayedScrollingRowIndex - visRows)
            CASE 6 // page down
                VAR visRows2 := SELF:DisplayedRowCount(FALSE)
                SELF:FirstDisplayedScrollingRowIndex := Math.Min(SELF:RowCount - 1, SELF:FirstDisplayedScrollingRowIndex + visRows2)
            CASE 7 // leftmost
                SELF:FirstDisplayedScrollingColumnIndex := 0
            CASE 8 // rightmost
                SELF:FirstDisplayedScrollingColumnIndex := SELF:ColumnCount - 1
            END SWITCH
        END METHOD


        METHOD VFPCellValueChanged( sender AS OBJECT, e AS System.Windows.Forms.DataGridViewCellEventArgs ) AS VOID
            IF SELF:_pendingNewRow .AND. e:RowIndex == SELF:_pendingNewRowIndex
                SELF:_pendingNewRowDirty := TRUE
            ENDIF

        PROTECTED OVERRIDE METHOD ProcessDataGridViewKey( e AS System.Windows.Forms.KeyEventArgs ) AS LOGIC
            IF SELF:_allowAddNew .AND. !SELF:_pendingNewRow .AND. SELF:_bindingSource != NULL .AND. SELF:CurrentCell != NULL
                LOCAL isLastRow := (SELF:CurrentCell:RowIndex == SELF:Rows:Count - 1) AS LOGIC
                IF isLastRow
                    DO CASE
                    CASE e:KeyCode == System.Windows.Forms.Keys.Down
                        SELF:_StartNewRow()
                        RETURN TRUE
                    CASE e:KeyCode == System.Windows.Forms.Keys.Tab .AND. !e:Shift
                        IF SELF:CurrentCell:ColumnIndex == SELF:Columns:Count - 1
                            SELF:_StartNewRow()
                            RETURN TRUE
                        ENDIF
                    CASE e:KeyCode == System.Windows.Forms.Keys.Return
                        SELF:_StartNewRow()
                        RETURN TRUE
                    END CASE
                ENDIF
            ENDIF
            RETURN SUPER:ProcessDataGridViewKey( e )
        END METHOD

        INTERNAL METHOD _StartNewRow() AS VOID
            IF SELF:_currentSource == NULL
                RETURN
            ENDIF
            TRY
                SELF:EndEdit()
                // AppendRecord appends to the RDD directly (bypasses BindingSource.AddNew which
                // sets addNewIsBeingAdded and causes DataGridView to skip the row insertion).
                // ResetBindings(false) fires ListChanged(Reset), making DataGridView rebuild its
                // row collection from RecCount (now N+1) without addNewIsBeingAdded interference.
                IF ! SELF:_currentSource:AppendRecord()
                    RETURN
                ENDIF
                SELF:_bindingSource:ResetBindings(FALSE)
                SELF:_pendingNewRow      := TRUE
                SELF:_pendingNewRowIndex := SELF:Rows:Count - 1
                SELF:_pendingNewRowDirty := FALSE
                IF SELF:Columns:Count > 0
                    SELF:CurrentCell := SELF:Rows[SELF:_pendingNewRowIndex]:Cells[0]
                ENDIF
            CATCH ex AS Exception
                System.Diagnostics.Debug.WriteLine( "_StartNewRow: " + ex:Message )
            END TRY
        END METHOD

        PRIVATE METHOD _CommitNewRow() AS VOID
            TRY
                SELF:_bindingSource:EndEdit()
            CATCH
                NOP
            END TRY
            SELF:_pendingNewRow      := FALSE
            SELF:_pendingNewRowDirty := FALSE
        END METHOD

        PRIVATE METHOD _DiscardNewRow() AS VOID
            // Proper deletion would require DbDataSource.Count to exclude deleted records
            // (so DataGridView rebuilds with N-1 rows). That change is deferred.
            // For now: just reset pending state; the empty row stays in the grid/RDD.
            // TODO: delete empty record and refresh when DbDataSource supports filtered Count.
            SELF:_pendingNewRow      := FALSE
            SELF:_pendingNewRowDirty := FALSE
        END METHOD

        // ── Used by the BROWSE window ─────────────────────────────────────────
        /// <summary>Record number of a (zero based) row, 0 when there is no such row.</summary>
        INTERNAL METHOD _RecNoOf( nRow AS INT ) AS DWORD
            IF SELF:_currentSource == NULL .OR. nRow < 0 .OR. nRow >= SELF:_currentSource:Count
                RETURN 0
            ENDIF
            RETURN ((DbRecord) SELF:_currentSource[nRow]):RecNo

        /// <summary>Row of a record, -1 when it is hidden. Also right when an index is active.</summary>
        INTERNAL METHOD _RowOfRecord( nRecno AS DWORD ) AS INT
            VAR nRow := IIF( SELF:_currentSource == NULL, -1, SELF:_currentSource:RowOf( nRecno ) )
            IF nRow < 0 .OR. nRow >= SELF:Rows:Count .OR. SELF:_RecNoOf( nRow ) == nRecno
                RETURN nRow
            ENDIF
            FOR nRow := 0 TO SELF:Rows:Count - 1
                IF SELF:_RecNoOf( nRow ) == nRecno
                    RETURN nRow
                ENDIF
            NEXT
            RETURN -1

        /// <summary>Evaluates a codeblock on the record of a (zero based) row. The position does not change.</summary>
        INTERNAL METHOD _EvalOnRow( nRow AS INT, oBlock AS CODEBLOCK ) AS USUAL
            IF SELF:_currentSource == NULL
                RETURN NIL
            ENDIF
            LOCAL nSavedRecno := SELF:_currentSource:SavePosition() AS DWORD
            LOCAL lSavedEof   := SELF:_currentSource:EoF           AS LOGIC
            LOCAL lSavedBof   := SELF:_currentSource:BoF           AS LOGIC
            VAR nOldArea := DbGetSelect()
            TRY
                DbSelectArea( SELF:_nameOfTable )
                IF SELF:_RecNoOf( nRow ) == 0
                    RETURN NIL
                ENDIF
                RETURN Eval( oBlock )
            CATCH
                RETURN NIL
            FINALLY
                DbSelectArea( nOldArea )
                SELF:_currentSource:RestorePosition( nSavedRecno, lSavedEof, lSavedBof )
            END TRY


        /// <summary>Deletes or recalls the record of a (zero based) row.</summary>
        INTERNAL METHOD _ToggleDeleted( nRow AS INT ) AS VOID
            IF SELF:_RecNoOf( nRow ) != 0
                SELF:EndEdit()
                SELF:_currentSource:RemoveAt( nRow )
                SELF:Refresh()
            ENDIF

    END CLASS

END NAMESPACE // XSharp.VFP.UI
