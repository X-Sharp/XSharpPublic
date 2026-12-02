//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Drawing
USING System.Windows.Forms

BEGIN NAMESPACE XSharp.VFP.UI

    /// <summary>
    /// A line of the list in the Code Page dialog.
    /// </summary>
    INTERNAL CLASS CodePageItem
        INTERNAL INITONLY CodePage AS LONG
        INTERNAL INITONLY Name     AS STRING
        INTERNAL INITONLY Platform AS LONG

        INTERNAL CONSTRUCTOR(nCodePage AS LONG, cName AS STRING, nPlatform AS LONG) STRICT
            SELF:CodePage := nCodePage
            SELF:Name     := cName
            SELF:Platform := nPlatform
            RETURN

        PUBLIC OVERRIDE METHOD ToString() AS STRING STRICT
            RETURN SELF:CodePage:ToString() + " - " + SELF:Name

    END CLASS

    /// <summary>
    /// Modal dialog that supports the VFP function GETCP(): a list of code pages
    /// that can be filtered by platform, with Select and Cancel buttons.
    /// </summary>
    INTERNAL CLASS CodePageForm INHERIT System.Windows.Forms.Form
        PRIVATE CONST DefaultTitle := "Code Page" AS STRING
        PRIVATE CONST DefaultText  := "Please select a code page for cross-platform data sharing." AS STRING

        PRIVATE CONST PlatformNone    := -1 AS LONG
        PRIVATE CONST PlatformAll     := 0 AS LONG
        PRIVATE CONST PlatformWindows := 1 AS LONG
        PRIVATE CONST PlatformDos     := 2 AS LONG
        PRIVATE CONST PlatformMac     := 3 AS LONG

        // Same names, same order (VFP sorts the lines as text) and same platforms as in VFP.
        // 1257 has no platform there, it is only listed with All.
        // 620 and 895 are commented out because .NET has no encoding for them.
        PRIVATE STATIC INITONLY _codePages := <CodePageItem>{ ;
            CodePageItem{10000, "Standard Macintosh", PlatformMac}, ;
            CodePageItem{10006, "Greek Macintosh", PlatformMac}, ;
            CodePageItem{10007, "Russian Macintosh", PlatformMac}, ;
            CodePageItem{10029, "Eastern European Macintosh", PlatformMac}, ;
            CodePageItem{1250, "Windows EE", PlatformWindows}, ;
            CodePageItem{1251, "Russian Windows", PlatformWindows}, ;
            CodePageItem{1252, "Windows ANSI", PlatformWindows}, ;
            CodePageItem{1253, "Greek Windows", PlatformWindows}, ;
            CodePageItem{1254, "Turkish Windows", PlatformWindows}, ;
            CodePageItem{1257, "Baltic Windows", PlatformNone}, ;
            CodePageItem{437, "U.S. MS-DOS", PlatformDos}, ;
            /* CodePageItem{620, "Mazovia (Polish) MS-DOS", PlatformDos}, */ ;
            CodePageItem{737, "Greek MS-DOS (437G)", PlatformDos}, ;
            CodePageItem{850, "International MS-DOS", PlatformDos}, ;
            CodePageItem{852, "EE MS-DOS (Latin II)", PlatformDos}, ;
            CodePageItem{857, "Turkish MS-DOS", PlatformDos}, ;
            CodePageItem{861, "Icelandic MS-DOS", PlatformDos}, ;
            CodePageItem{863, "French-Canadian MS-DOS", PlatformDos}, ;
            CodePageItem{865, "Nordic MS-DOS", PlatformDos}, ;
            CodePageItem{866, "Russian MS-DOS", PlatformDos}, ;
            CodePageItem{874, "Thai Windows/MS-DOS", PlatformWindows}, ;
            /* CodePageItem{895, "Kamenicky (Czech) MS-DOS", PlatformWindows}, */ ;
            CodePageItem{932, "Japan Shift-JIS", PlatformWindows}, ;
            CodePageItem{936, "PRC GBK", PlatformWindows}, ;
            CodePageItem{949, "Hangul(Wansung)", PlatformWindows}, ;
            CodePageItem{950, "Taiwan Big 5", PlatformWindows} ;
            } AS CodePageItem[]

        PRIVATE _list   AS System.Windows.Forms.ListBox
        PRIVATE _select AS System.Windows.Forms.Button
        PRIVATE _cancel AS System.Windows.Forms.Button

        PUBLIC CONSTRUCTOR(nCodePage AS LONG, cText AS STRING, cDialogTitle AS STRING) STRICT
            SUPER()
            IF String.IsNullOrEmpty(cText)
                cText := DefaultText
            ENDIF
            IF String.IsNullOrEmpty(cDialogTitle)
                cDialogTitle := DefaultTitle
            ENDIF
            SELF:BuildLayout(cText, cDialogTitle)
            SELF:FillList(PlatformAll)
            SELF:SelectCodePage(nCodePage)
            RETURN

        PRIVATE METHOD BuildLayout(cText AS STRING, cDialogTitle AS STRING) AS VOID STRICT
            SELF:SuspendLayout()

            VAR oText := System.Windows.Forms.Label{}
            oText:AutoSize    := FALSE
            oText:UseMnemonic := FALSE
            oText:Location    := System.Drawing.Point{12, 10}
            oText:Size        := System.Drawing.Size{404, 30}
            oText:Text        := cText

            VAR oPlatform := System.Windows.Forms.GroupBox{}
            oPlatform:Text     := "Platform"
            oPlatform:Location := System.Drawing.Point{12, 44}
            oPlatform:Size     := System.Drawing.Size{98, 122}
            oPlatform:TabIndex := 0
            SELF:AddOption(oPlatform, "&All", PlatformAll, 20)
            SELF:AddOption(oPlatform, "&Windows", PlatformWindows, 44)
            SELF:AddOption(oPlatform, "MS-&DOS", PlatformDos, 68)
            SELF:AddOption(oPlatform, "&Macintosh", PlatformMac, 92)

            VAR oListLabel := System.Windows.Forms.Label{}
            oListLabel:AutoSize := TRUE
            oListLabel:Location := System.Drawing.Point{120, 46}
            oListLabel:Text     := "Code Page:"

            SELF:_list          := System.Windows.Forms.ListBox{}
            SELF:_list:Location := System.Drawing.Point{120, 64}
            SELF:_list:Size     := System.Drawing.Size{218, 102}
            SELF:_list:TabIndex := 1
            SELF:_list:SelectedIndexChanged += System.EventHandler{ SELF, @OnSelectionChanged() }

            SELF:_select              := System.Windows.Forms.Button{}
            SELF:_select:Text         := "&Select"
            SELF:_select:DialogResult := System.Windows.Forms.DialogResult.OK
            SELF:_select:Location     := System.Drawing.Point{348, 64}
            SELF:_select:Size         := System.Drawing.Size{68, 24}
            SELF:_select:TabIndex     := 2

            SELF:_cancel              := System.Windows.Forms.Button{}
            SELF:_cancel:Text         := "Cancel"
            SELF:_cancel:DialogResult := System.Windows.Forms.DialogResult.Cancel
            SELF:_cancel:Location     := System.Drawing.Point{348, 94}
            SELF:_cancel:Size         := System.Drawing.Size{68, 24}
            SELF:_cancel:TabIndex     := 3

            SELF:Controls:Add(oText)
            SELF:Controls:Add(oPlatform)
            SELF:Controls:Add(oListLabel)
            SELF:Controls:Add(SELF:_list)
            SELF:Controls:Add(SELF:_select)
            SELF:Controls:Add(SELF:_cancel)

            SELF:CancelButton    := SELF:_cancel
            SELF:Text            := cDialogTitle
            SELF:FormBorderStyle := System.Windows.Forms.FormBorderStyle.FixedDialog
            SELF:StartPosition   := System.Windows.Forms.FormStartPosition.CenterScreen
            SELF:MaximizeBox     := FALSE
            SELF:MinimizeBox     := FALSE
            SELF:ShowIcon        := FALSE
            SELF:ShowInTaskbar   := FALSE
            SELF:ClientSize      := System.Drawing.Size{428, 178}

            SELF:ResumeLayout(FALSE)
            RETURN

        PRIVATE METHOD AddOption(oGroup AS System.Windows.Forms.GroupBox, cCaption AS STRING, nPlatform AS LONG, nTop AS LONG) AS VOID STRICT
            VAR oOption := System.Windows.Forms.RadioButton{}
            oOption:Text     := cCaption
            oOption:Tag      := nPlatform
            oOption:Location := System.Drawing.Point{8, nTop}
            oOption:Size     := System.Drawing.Size{84, 20}
            oOption:Checked  := nPlatform == PlatformAll
            oOption:CheckedChanged += System.EventHandler{ SELF, @OnPlatformChanged() }
            oGroup:Controls:Add(oOption)
            RETURN

        PRIVATE METHOD OnPlatformChanged(sender AS OBJECT, e AS System.EventArgs) AS VOID STRICT
            VAR oOption := (System.Windows.Forms.RadioButton) sender
            IF oOption:Checked
                SELF:FillList((LONG) oOption:Tag)
            ENDIF
            RETURN

        PRIVATE METHOD OnSelectionChanged(sender AS OBJECT, e AS System.EventArgs) AS VOID STRICT
            SELF:UpdateButtons()
            RETURN

        // Fills the list with the code pages of a platform. All keeps the selection;
        // a platform moves it to the code page of this machine for that platform, like VFP does.
        PRIVATE METHOD FillList(nPlatform AS LONG) AS VOID STRICT
            LOCAL nSelect := SELF:GetSelectedCodePage() AS LONG
            SELF:_list:BeginUpdate()
            SELF:_list:Items:Clear()
            FOREACH oItem AS CodePageItem IN _codePages
                IF nPlatform == PlatformAll .OR. oItem:Platform == nPlatform
                    SELF:_list:Items:Add(oItem)
                ENDIF
            NEXT
            SELF:_list:EndUpdate()

            SWITCH nPlatform
            CASE PlatformWindows
                nSelect := XSharp.RuntimeState.WinCodePage
            CASE PlatformDos
                nSelect := XSharp.RuntimeState.DosCodePage
            CASE PlatformMac
                nSelect := 10000
            END SWITCH
            SELF:SelectCodePage(nSelect)
            RETURN

        PRIVATE METHOD SelectCodePage(nCodePage AS LONG) AS VOID STRICT
            SELF:_list:ClearSelected()
            FOREACH oItem AS CodePageItem IN SELF:_list:Items
                IF oItem:CodePage == nCodePage
                    SELF:_list:SelectedItem := oItem
                    EXIT
                ENDIF
            NEXT
            SELF:UpdateButtons()
            RETURN

        // Without a selection Select is disabled and Enter cancels, like in VFP
        PRIVATE METHOD UpdateButtons() AS VOID STRICT
            IF SELF:_list:SelectedItem != NULL
                SELF:_select:Enabled := TRUE
                SELF:AcceptButton    := SELF:_select
            ELSE
                SELF:_select:Enabled := FALSE
                SELF:AcceptButton    := SELF:_cancel
            ENDIF
            RETURN

        PRIVATE METHOD GetSelectedCodePage() AS LONG STRICT
            IF SELF:_list:SelectedItem != NULL
                RETURN ((CodePageItem) SELF:_list:SelectedItem):CodePage
            ENDIF
            RETURN 0

        PUBLIC METHOD GetResult() AS LONG STRICT
            IF SELF:DialogResult == System.Windows.Forms.DialogResult.OK
                RETURN SELF:GetSelectedCodePage()
            ENDIF
            RETURN 0

    END CLASS

END NAMESPACE
