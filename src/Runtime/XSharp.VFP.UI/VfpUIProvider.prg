//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Management
USING System.Drawing
USING System.Drawing.Printing
USING System.Windows.Forms
USING Microsoft.Win32
USING System.Reflection
USING System.Text
USING System.IO
USING XSharp.VFP

BEGIN NAMESPACE XSharp.VFP.UI
    /// <summary>
    /// Official implementation of Windows Forms for VFP dialogs
    /// This class will be instantiated via Reflection from XSharp.VFP.dll
    /// </summary>
    PUBLIC CLASS VfpUIProvider IMPLEMENTS IVfpUIProvider
        #region (Sysmetric, MessageBox, etc)
        PUBLIC METHOD ShowMessageBox(cMessage AS STRING, nDialogBoxType AS LONG, cTitleBarText AS STRING, nTimeOut AS LONG) AS LONG
            LOCAL nResult AS LONG
            LOCAL dwTimeOut := IIF(nTimeOut > 0, (DWORD)nTimeOut, 0xFFFFFFFF) AS DWORD

            VAR sw := System.Diagnostics.Stopwatch.StartNew()
            nResult := VfpWin32UI.MessageBoxTimeout( ;
                IntPtr.Zero, ;
                cMessage, ;
                cTitleBarText, ;
                (DWORD)nDialogBoxType, ;
                0, ;
                dwTimeOut)

            sw:Stop()

            // In native API 32000 (0x7D00) means TIMEOUT
            IF nResult == 32000
                RETURN -1
            ENDIF

            IF nTimeOut > 0 .AND. sw:ElapsedMilliseconds >= (nTimeOut - 50)
                VAR nDefaultButtonID := (nDialogBoxType & 0xF00) >> 8
                IF nResult <= 1 .OR. nResult == (LONG)nDefaultButtonID
                    RETURN -1
                ENDIF
            ENDIF

            RETURN nResult
        END METHOD

        PUBLIC METHOD SysMetric(nScreenElement AS LONG) AS LONG
            SWITCH nScreenElement
            CASE 1;  RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXSCREEN)
            CASE 2;  RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYSCREEN)
            CASE 3;  RETURN SystemInformation.MinimizedWindowSpacingSize:Width
            CASE 4;  RETURN SystemInformation.MinimizedWindowSpacingSize:Height
            CASE 5;  RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXVSCROLL)
            CASE 6;  RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYVSCROLL)
            CASE 7;  RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXHSCROLL)
            CASE 8;  RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYHSCROLL)
            CASE 9;  RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYCAPTION)
            CASE 10; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXBORDER)
            CASE 11; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYBORDER)
            CASE 12; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXDLGFRAME)
            CASE 13; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYDLGFRAME)
            CASE 14; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXHTHUMB)
            CASE 15; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYVTHUMB)
            CASE 16; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXICON)
            CASE 17; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYICON)
            CASE 18; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXCURSOR)
            CASE 19; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYCURSOR)
            CASE 20; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYMENU)
            CASE 21; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXFULLSCREEN)
            CASE 22; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYFULLSCREEN)
            CASE 23; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYKANJIWINDOW)
            CASE 24; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXMINTRACK)
            CASE 25; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYMINTRACK)
            CASE 26; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXMIN)
            CASE 27; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYMIN)
            CASE 28; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXSIZE)
            CASE 29; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYSIZE)
            CASE 30; RETURN IIF(VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_MOUSEPRESENT) != 0, 1, 0)
            CASE 31; RETURN IIF(VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_DEBUG) != 0, 1, 0)
            CASE 32; RETURN IIF(VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_SWAPBUTTON) != 0, 1, 0)
            CASE 33; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CXSMSIZE)
            CASE 34; RETURN VfpWin32UI.GetSystemMetrics(VfpWin32UI.SM_CYSMSIZE)
            END SWITCH
            RETURN 0
        END METHOD

        PUBLIC METHOD ShowAssertDialog(cExpression AS STRING, cMessage AS STRING) AS AssertResult
            LOCAL oDlg AS AssertDialog
            oDlg := AssertDialog{}
            oDlg:Text := "Assertion failed"
            oDlg:Message := cMessage
            oDlg:ShowDialog()

            RETURN oDlg:Result
        END METHOD

        PUBLIC METHOD GetColor(nDefaultColorNumber AS USUAL) AS INT
            LOCAL hRegKey AS RegistryKey
            LOCAL iColorref := -1 AS INT
            LOCAL cRegKeyName := "Software\Microsoft\VisualFoxPro\9.0\ChooseColor" AS STRING

            IF ! IsNumeric(nDefaultColorNumber)
                nDefaultColorNumber := 0
            ENDIF

            VAR iCustomColorsArr := INT[]{16}
            IF RuntimeState.RunningOnWindows
                IF ( hRegKey := Registry.CurrentUser:OpenSubKey( cRegKeyName , TRUE )) != NULL
                    iCustomColorsArr := __ReadColors( hRegKey )
                    hRegKey:Close()
                ELSE
                    hRegKey := Registry.CurrentUser:CreateSubKey(cRegKeyName )
                    var white        := 16777215
                    iCustomColorsArr :=	<INT> { white, white, white, white, white, white , white, white, ;
                        white, white, white, white, white, white , white, white}
                    __WriteColors( hRegKey , iCustomColorsArr )
                    hRegKey:Close()
                ENDIF
            ENDIF

            VAR oDlg := ColorDialog{}
            oDlg:Color := ColorTranslator.FromWin32((INT)nDefaultColorNumber)
            IF RuntimeState.RunningOnWindows
                oDlg:CustomColors := iCustomColorsArr
            ENDIF

            IF oDlg:ShowDialog() == DialogResult.OK
                iColorref := ColorTranslator.ToWin32(oDlg:Color)
                IF RuntimeState.RunningOnWindows
                    IF ( hRegKey := Registry.CurrentUser:OpenSubKey( cRegKeyName , TRUE )) != NULL
                        __WriteColors( hRegKey , oDlg:CustomColors )
                        hRegKey:Close()
                    ENDIF
                ENDIF
            ENDIF
            RETURN iColorref
        END METHOD

        PRIVATE METHOD __WriteColors ( hSubKey AS RegistryKey , iCustomColorsArr AS INT[] ) AS VOID
            LOCAL i, j AS INT
            VAR bRegistryArr := BYTE[]{iCustomColorsArr:Length * 4}
            j := 1
            FOR i := 1 TO iCustomColorsArr:Length
                VAR oColor := ColorTranslator.FromWin32(iCustomColorsArr [i])
                bRegistryArr[j] := oColor:R
                bRegistryArr[j+1] := oColor:G
                bRegistryArr[j+2] := oColor:B
                j := j + 4
            NEXT
            hSubKey:SetValue ( "" , bRegistryArr , RegistryValueKind.Binary)
            RETURN
        END METHOD

        PRIVATE METHOD __ReadColors ( hSubKey AS RegistryKey) AS INT[]
            LOCAL i, j AS INT
            LOCAL iCustomColorsArr AS INT[]
            VAR bRegistryArr := (BYTE[]) hSubKey:GetValue("")
            IF bRegistryArr != NULL
                j := 1
                iCustomColorsArr :=INT[]{bRegistryArr:Length / 4}
                FOR i := 1 TO bRegistryArr:Length STEP 4
                    VAR oColor := Color.FromArgb ( 0 , bRegistryArr[i] , bRegistryArr[i+1] , bRegistryArr[i+2] )
                    iCustomColorsArr[j] := ColorTranslator.ToWin32(oColor)
                    j ++
                NEXT
            ELSE
                iCustomColorsArr := INT[]{0}
            ENDIF
            RETURN iCustomColorsArr
        END METHOD

      PUBLIC METHOD GetFont(cFontName AS USUAL, nFontSize AS USUAL, cFontStyle AS USUAL, nFontCharSet AS USUAL) AS STRING
            LOCAL oDlg AS FontDialog
            LOCAL cSelectedFont := "" AS STRING
            LOCAL eFontstyle AS FontStyle
            LOCAL lReturnCharSet AS LOGIC

            oDlg := FontDialog{}
            oDlg:ShowEffects := FALSE
            oDlg:ShowHelp := TRUE
            oDlg:MinSize := 4
            oDlg:MaxSize := 127

            lReturnCharSet := !IsNil(nFontCharSet)

            IF !IsNil(cFontName)
                LOCAL nSize := 10 AS INT
                IF IsNumeric(nFontSize) .AND. nFontSize > 0
                    nSize := (INT)nFontSize
                ENDIF

                eFontstyle := FontStyle.Regular
                IF IsString(cFontStyle)
                    VAR sStyle := ((STRING)cFontStyle):ToUpper()
                    IF sStyle:Contains("B") ; eFontstyle |= FontStyle.Bold ; ENDIF
                    IF sStyle:Contains("I") ; eFontstyle |= FontStyle.Italic ; ENDIF
                ENDIF

                LOCAL nCharSet := 1 AS BYTE
                IF IsNumeric(nFontCharSet)
                    nCharSet := (BYTE)nFontCharSet
                ENDIF

                TRY
                    oDlg:Font := Font{(STRING)cFontName, (Single)nSize, eFontstyle, GraphicsUnit.Point, nCharSet}
                CATCH
                    NOP
                END TRY
            ENDIF

            IF oDlg:ShowDialog() == DialogResult.OK
                VAR ft := oDlg:Font
                LOCAL sStyle := "" AS STRING
                sStyle := IIF(ft:Bold, "B", "") + IIF(ft:Italic, "I", "")
                IF String.IsNullOrEmpty(sStyle) ; sStyle := "N" ; ENDIF

                cSelectedFont := ft:Name + "," + ;
                                 ((INT)Math.Round(ft:SizeInPoints)):ToString() + "," + ;
                                 sStyle

                IF lReturnCharSet
                    cSelectedFont += "," + ft:GdiCharSet:ToString()
                ENDIF
            ENDIF

            RETURN cSelectedFont
        END METHOD

        PUBLIC METHOD GetPrinters(nValue AS INT) AS ARRAY
            LOCAL iCount AS INT
            LOCAL aResult AS ARRAY
            LOCAL cPrinterName AS STRING

            iCount := PrinterSettings.InstalledPrinters:Count
            IF iCount > 0
                VAR nCols := (DWORD)IIF(nValue > 0, 5, 2)
                aResult := __FoxArray{(DWORD)iCount, nCols}

                FOR VAR i := 0 TO iCount - 1
                    cPrinterName := PrinterSettings.InstalledPrinters[i]

                    TRY
                        VAR oProperty := ManagementObject{"Win32_Printer.DeviceID='" + cPrinterName + "'"}

                        aResult[i + 1, 1] := cPrinterName
                        aResult[i + 1, 2] := IIF(oProperty["PortName"] == NULL, "", (STRING)oProperty["PortName"])

                        IF nValue > 0
                            aResult[i + 1, 3] := IIF(oProperty["DriverName"] == NULL, "", (STRING)oProperty["DriverName"])
                            aResult[i + 1, 4] := IIF(oProperty["Comment"] == NULL, "", (STRING)oProperty["Comment"])
                            aResult[i + 1, 5] := IIF(oProperty["Location"] == NULL, "", (STRING)oProperty["Location"])
                        ENDIF
                    CATCH
                        aResult[i + 1, 1] := cPrinterName
                        aResult[i + 1, 2] := "Unknown"
                    END TRY
                NEXT
                RETURN aResult
            ENDIF

            RETURN {}
        END METHOD

        PUBLIC METHOD GetPrinter() AS STRING
            RETURN VfpWin32UI.ShowPrintSetup(IntPtr.Zero)
        END METHOD

        METHOD LoadPicture(cFileName AS STRING) AS OBJECT
            LOCAL oImage AS OBJECT

            TRY
                oImage := System.Drawing.Image.FromFile(cFileName)
            CATCH e AS Exception
                VAR err := Error.WrapRawException(e)
                err:FuncSym := "LOADPICTURE"
                THROW err
            END TRY

            RETURN oImage
        END METHOD
        #endregion

        #region GET* Dialogs
        PUBLIC METHOD GetDir(cDirectory AS STRING, cText AS STRING, cCaption AS STRING, nFlags AS LONG, lRootOnly AS LOGIC) AS STRING
            VAR oDlg := FolderBrowserDialog{}

            IF !String.IsNullOrEmpty(cText)
                oDlg:Description := cText
            ENDIF

            IF !String.IsNullOrEmpty(cDirectory)
                VAR cFullPath := Path.GetFullPath(cDirectory)
                IF Directory.Exists(cFullPath)
                    oDlg:SelectedPath := cFullPath
                    IF lRootOnly
                        oDlg:RootFolder := Environment.SpecialFolder.MyComputer
                    ENDIF
                ENDIF
            ENDIF

            IF oDlg:ShowDialog() == DialogResult.OK
                VAR cResult := oDlg:SelectedPath
                IF !cResult:EndsWith(Path.DirectorySeparatorChar:ToString())
                    cResult += Path.DirectorySeparatorChar:ToString()
                ENDIF
                RETURN cResult
            ENDIF

            RETURN ""
        END METHOD

        PUBLIC METHOD GetFile(cFileExtensions AS STRING, cText AS STRING, cOpenButtonCaption AS STRING, nButtonType AS LONG, cTitleBarCaption AS STRING) AS STRING
            VAR oDlg := OpenFileDialog{}

            IF !String.IsNullOrEmpty(cTitleBarCaption)
                oDlg:Title := cTitleBarCaption
            ELSEIF !String.IsNullOrEmpty(cText)
                oDlg:Title := cText
            ENDIF

            oDlg:Filter := SELF:ParseVfpFilter(cFileExtensions, FALSE)
            oDlg:CheckFileExists := TRUE

            IF oDlg:ShowDialog() == DialogResult.OK
                RETURN oDlg:FileName
            ENDIF

            RETURN ""
        END METHOD

        PUBLIC METHOD GetPict(cFileExtensions AS STRING, cFileNameCaption AS STRING, cOpenButtonCaption AS STRING) AS STRING
            VAR oDlg := OpenFileDialog{}

            oDlg:Title := IIF(String.IsNullOrEmpty(cFileNameCaption), "Open Picture", cFileNameCaption)
            oDlg:Filter := SELF:ParseVfpFilter(cFileExtensions, TRUE)
            oDlg:CheckFileExists := TRUE

            IF oDlg:ShowDialog() == DialogResult.OK
                RETURN oDlg:FileName
            ENDIF

            RETURN ""
        END METHOD

        PUBLIC METHOD PutFile(cCustomText AS STRING, cFileName AS STRING, cFileExtensions AS STRING) AS STRING
            VAR oDlg := SaveFileDialog{}

            IF !String.IsNullOrEmpty(cCustomText)
                oDlg:Title := cCustomText
            ENDIF

            IF !String.IsNullOrEmpty(cFileName)
                oDlg:FileName := cFileName
            ENDIF

            oDlg:Filter := SELF:ParsePutFileFilter(cFileExtensions)

            VAR cDefExt := SELF:FirstExtension(cFileExtensions)
            IF !String.IsNullOrEmpty(cDefExt)
                oDlg:DefaultExt   := cDefExt
                oDlg:AddExtension := TRUE
            ENDIF

            IF oDlg:ShowDialog() == DialogResult.OK
                RETURN oDlg:FileName
            ENDIF

            RETURN ""
        END METHOD
        #endregion

        #region Private Helper: Filter Parser
        PRIVATE METHOD ParseVfpFilter(cVfpFilter AS STRING, lIsPicture AS LOGIC) AS STRING
            IF String.IsNullOrWhiteSpace(cVfpFilter)
                IF lIsPicture
                    RETURN "All Pictures|*.bmp;*.dib;*.jpg;*.jpeg;*.jpe;*.jfif;*.gif;*.png;*.ico;*.cur;*.ani;*.tif;*.tiff;*.emf|" + ;
                           "Bitmaps (*.bmp;*.dib)|*.bmp;*.dib|" + ;
                           "JPEG (*.jpg;*.jpeg;*.jpe;*.jfif)|*.jpg;*.jpeg;*.jpe;*.jfif|" + ;
                           "GIF (*.gif)|*.gif|" + ;
                           "PNG (*.png)|*.png|" + ;
                           "Icons/Cursors (*.ico;*.cur;*.ani)|*.ico;*.cur;*.ani|" + ;
                           "All Files (*.*)|*.*"
                ELSE
                    RETURN "All Files (*.*)|*.*"
                ENDIF
            ENDIF

            VAR sb := StringBuilder{}
            VAR aParts := cVfpFilter:Split(<CHAR>{c';'}, StringSplitOptions.RemoveEmptyEntries)

            FOREACH cPart AS STRING IN aParts
                VAR cDesc := ""
                VAR cExts := ""
                VAR nColon := cPart:IndexOf(":")

                IF nColon >= 0
                    cDesc := cPart:Substring(0, nColon):Trim()
                    cExts := cPart:Substring(nColon + 1):Trim()
                ELSE
                    cExts := cPart:Trim()
                    cDesc := cExts:ToUpper() + " Files"
                ENDIF

                VAR aExtList := cExts:Split(<char>{c','}, StringSplitOptions.RemoveEmptyEntries)
                VAR cCleanedExts := ""

                FOREACH cRawExt AS STRING IN aExtList
                    VAR cE := cRawExt:Trim()
                    IF !cE:StartsWith("*.")
                        IF cE:StartsWith(".")
                            cE := "*" + cE
                        ELSE
                            cE := "*." + cE
                        ENDIF
                    ENDIF
                    cCleanedExts += cE + ";"
                NEXT

                cCleanedExts := cCleanedExts:TrimEnd(<char>{c';'})

                IF sb:Length > 0
                    sb:Append("|")
                ENDIF

                sb:Append(cDesc):Append("|"):Append(cCleanedExts)
            NEXT

            IF !cVfpFilter:Contains("*.*")
                sb:Append("|All Files (*.*)|*.*")
            ENDIF

            RETURN sb:ToString()
        END METHOD

        // Filter syntax of PUTFILE (just extensions, no descriptions):
        //   ""        -> all files
        //   "PRG"     -> just .prg
        //   ";"       -> file with no extension
        //   wilcards (*, ?) are allowed
        PRIVATE METHOD ParsePutFileFilter(cExt AS STRING) AS STRING
            IF String.IsNullOrEmpty(cExt)
                RETURN "All Files (*.*)|*.*"
            ENDIF

            VAR aExts := cExt:Split(<CHAR>{c';', c'|'})
            VAR cPatterns := ""
            FOREACH cRaw AS STRING IN aExts
                VAR cE  := cRaw:Trim()
                VAR cPat := IIF(cE:Length == 0, "*.", "*." + cE)
                cPatterns += IIF(cPatterns:Length > 0, ";", "") + cPat
            NEXT

            IF cPatterns:Length == 0
                RETURN "All Files (*.*)|*.*"
            ENDIF
            RETURN "Files (" + cPatterns + ")|" + cPatterns
        END METHOD

        PRIVATE METHOD FirstExtension(cExt AS STRING) AS STRING
            IF String.IsNullOrEmpty(cExt)
                RETURN ""
            ENDIF
            VAR aExts := cExt:Split(<CHAR>{c';', c'|'})
            FOREACH cRaw AS STRING IN aExts
                VAR cE := cRaw:Trim()
                IF cE:Length > 0 .AND. cE:IndexOfAny(<CHAR>{c'*', c'?'}) < 0
                    RETURN cE
                ENDIF
            NEXT
            RETURN ""
        END METHOD
        #endregion

        METHOD FontMetric(nAttribute AS LONG, cFontName AS USUAL, nFontSize AS USUAL, cFontStyle AS USUAL) AS LONG
            LOCAL oFont AS Font
            LOCAL hDC AS IntPtr
            LOCAL hFont AS IntPtr
            LOCAL hOldFont AS IntPtr
            LOCAL tm AS VfpWin32UI.TEXTMETRIC
            LOCAL nResult AS LONG

            VAR cName := "Microsoft Sans Serif"
            LOCAL nSize := (Real4) 8.25 as Single
            VAR eStyle := FontStyle.Regular

            IF IsString(cFontName) .AND. !String.IsNullOrEmpty(cFontName)
                cName := (STRING)cFontName
            ENDIF
            IF IsNumeric(cFontName) .AND. (int)nFontSize > 0
                nSize := (Single)(INT)nFontSize
            ENDIF

            IF IsString(cFontStyle)
                VAR sStyle := ((STRING)cFontStyle):ToUpper()
                IF sStyle:Contains("B") ; eStyle |= FontStyle.Bold ; ENDIF
                IF sStyle:Contains("I") ; eStyle |= FontStyle.Italic ; ENDIF
                IF sStyle:Contains("U") ; eStyle |= FontStyle.Underline ; ENDIF
                IF sStyle:Contains("-") ; eStyle |= FontStyle.Strikeout ; ENDIF
            ENDIF

            TRY
                oFont := Font{cName, nSize, eStyle, GraphicsUnit.Point}
            CATCH
                oFont := Font{"Microsoft Sans Serif", (Real4) 8.25, FontStyle.Regular, GraphicsUnit.Point}
            END TRY

            nResult := 0
            hDC := IntPtr.Zero
            hFont := IntPtr.Zero
            hOldFont := IntPtr.Zero

            TRY
                hDC := VfpWin32UI.GetDC(IntPtr.Zero)
                hFont := oFont:ToHfont()
                hOldFont := VfpWin32UI.SelectObject(hDC, hFont)

                IF VfpWin32UI.GetTextMetrics(hDC, OUT tm)
                    SWITCH nAttribute
                    CASE 1;  nResult := tm:tmHeight
                    CASE 2;  nResult := tm:tmAscent
                    CASE 3;  nResult := tm:tmDescent
                    CASE 4;  nResult := tm:tmInternalLeading
                    CASE 5;  nResult := tm:tmExternalLeading
                    CASE 6;  nResult := tm:tmAveCharWidth
                    CASE 7;  nResult := tm:tmMaxCharWidth
                    CASE 8;  nResult := tm:tmWeight
                    CASE 9;  nResult := IIF(tm:tmItalic != 0, 1, 0)
                    CASE 10; nResult := IIF(tm:tmUnderlined != 0, 1, 0)
                    CASE 11; nResult := IIF(tm:tmStruckOut != 0, 1, 0)
                    CASE 12; nResult := (INT)tm:tmFirstChar
                    CASE 13; nResult := (INT)tm:tmLastChar
                    CASE 14; nResult := (INT)tm:tmDefaultChar
                    CASE 15; nResult := (INT)tm:tmBreakChar
                    CASE 16; nResult := (INT)tm:tmPitchAndFamily
                    CASE 17; nResult := (INT)tm:tmCharSet
                    CASE 18; nResult := tm:tmOverhang
                    CASE 19; nResult := tm:tmDigitizedAspectX
                    CASE 20; nResult := tm:tmDigitizedAspectY
                    END SWITCH
                ENDIF
            FINALLY
                IF hOldFont != IntPtr.Zero
                    VfpWin32UI.SelectObject(hDC, hOldFont)
                ENDIF
                IF hFont != IntPtr.Zero
                    VfpWin32UI.DeleteObject(hFont)
                ENDIF
                IF hDC != IntPtr.Zero
                    VfpWin32UI.ReleaseDC(IntPtr.Zero, hDC)
                ENDIF
                IF oFont != NULL
                    oFont:Dispose()
                ENDIF
            END TRY

            return nResult
        END METHOD

        PUBLIC METHOD InputBox(cInputPrompt AS STRING, cDialogCaption AS STRING, cDefaultValue AS STRING, ;
                               nTimeout AS LONG, cTimeoutValue AS STRING, cCancelValue AS STRING) AS STRING
            BEGIN USING VAR oForm := InputBoxForm{cInputPrompt, cDialogCaption, cDefaultValue, nTimeout, cTimeoutValue, cCancelValue}
                oForm:ShowDialog()
                RETURN oForm:GetResult()
            END USING
        END METHOD

        PUBLIC METHOD Browse(oSettings AS BrowseSettings) AS OBJECT
            VAR oWindow := BrowseWindow{oSettings}
            IF oSettings:NoWait
                oWindow:Show()
                oWindow:_SelectFirstRecord()
                RETURN oWindow:Grid
            ENDIF
            BEGIN USING oWindow
                oWindow:ShowDialog(System.Windows.Forms.Form.ActiveForm)
            END USING
            RETURN NULL
        END METHOD

        PUBLIC METHOD GetCp(nCodePage AS LONG, cText AS STRING, cDialogTitle AS STRING) AS LONG
            BEGIN USING VAR oForm := CodePageForm{nCodePage, cText, cDialogTitle}
                oForm:ShowDialog()
                RETURN oForm:GetResult()
            END USING
        END METHOD
    END CLASS

END NAMESPACE
