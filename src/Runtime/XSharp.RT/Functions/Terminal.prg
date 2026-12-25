//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using System.Collections.Generic
using System.Runtime.InteropServices
using XSharp.Internal

#define PM_NOREMOVE   0x0000
#define MB_TOPMOST              0x00040000
#define MB_ICONEXCLAMATION      0x00000030

    //INTERNAL FUNCTION PrintFileOpen(lAdditive as LOGIC) AS VOID
    //    PrintFileClose()
    //    ConsoleHelpers.PrintFileHandle := ConsoleHelpers.FileOpen(RuntimeState.PrintFile, lAdditive)
    //    RETURN
    //
    //INTERNAL FUNCTION PrintFileClose() AS VOID
    //    IF PrintFileHandle != IntPtr.Zero
    //        FClose(PrintFileHandle)
    //        PrintFileHandle := IntPtr.Zero
    //    ENDIF
    //    RETURN


#region SET ALTERNATE

INTERNAL FUNCTION AltWrite(cText AS STRING) AS VOID
    IF RuntimeState.Alternate
        ConsoleHelpers.AltFile:Write(cText)
    ENDIF
    RETURN

#endregion

#region SET TEXT TO FILE

/// <include file="XSharp.RT.Docs.xml" path="doc/_TextRestore/*" />
FUNCTION _TextRestore() AS VOID
    SetTextFile( "" , FALSE)
    RETURN
/// <include file="XSharp.RT.Docs.xml" path="doc/_TextSave/*" />
FUNCTION _TextSave(cFile AS STRING) AS VOID
    SetTextFile( cFile , FALSE)
    RETURN

INTERNAL FUNCTION TextWrite(cText AS STRING) AS VOID
    ConsoleHelpers.TextFile:Write(cText)
    RETURN

#endregion

#region SET DEVICE
INTERNAL FUNCTION DevWrite(cText AS STRING) AS VOID
    IF XSharp.RuntimeState.GetValue<STRING>(Set.Device) == "FILE" .AND. ConsoleHelpers.DevFileHandle != IntPtr.Zero
        ConsoleHelpers.Write(ConsoleHelpers.DevFileHandle, cText)
    ENDIF
    RETURN

INTERNAL FUNCTION DevWriteLine() AS VOID
    IF XSharp.RuntimeState.GetValue<STRING>(Set.Device) == "FILE" .AND. ConsoleHelpers.DevFileHandle != IntPtr.Zero
        ConsoleHelpers.WriteLine(ConsoleHelpers.DevFileHandle)
    ENDIF
    RETURN
#endregion

#region SET CONSOLE

INTERNAL FUNCTION ConsoleWriteLine() AS VOID
    IF RuntimeState.Console
        Console.WriteLine()
    ENDIF
    RETURN

INTERNAL FUNCTION ConsoleWrite(cText as STRING) AS VOID
    IF RuntimeState.Console
        Console.Write(cText)
    ENDIF
    RETURN

#endregion

#region QOUT

INTERNAL FUNCTION QWriteLine() AS VOID
    ConsoleWriteLine()
    AltWrite(NULL)
    TextWrite(NULL)
    DevWriteLine()
    RETURN

INTERNAL FUNCTION QWrite(cText as STRING) AS VOID
    IF cText != NULL
        ConsoleWrite(cText)
        AltWrite(cText)
        TextWrite(cText)
        DevWrite(cText)
    ENDIF
    RETURN

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/qout/*" />
FUNCTION QOut() AS VOID STRICT
    QWriteLine()
    RETURN

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/qout/*" />
FUNCTION QOut( uValueList AS USUAL ) AS VOID
    QWriteLine()
    QQOut( uValueList )
    RETURN

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/qout/*" />
FUNCTION QOut( uValueList PARAMS USUAL[] ) AS VOID
    QWriteLine()
    QQOut( uValueList )
    RETURN

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/qqout/*" />
FUNCTION QQOut( uValueList AS USUAL ) AS VOID
    QWrite(AsString( uValueList ) )
    RETURN

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/qqout/*" />
FUNCTION QQOut( uValueList PARAMS  USUAL[] ) AS VOID
    LOCAL count := uValueList:Length AS INT
    LOCAL x                 AS INT
    LOCAL lAddSpace         AS LOGIC
    lAddSpace := RuntimeState.GetValue<LOGIC>(Set.Space)
    FOR x := 1 UPTO count
        QWrite( AsString(uValueList[x]) )
        IF x < count .and. lAddSpace
            QWrite( " " )
        ENDIF
    NEXT
    RETURN

#endregion

#region Positions

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/cls/*" />
FUNCTION cls() AS VOID STRICT
    IF !System.Console.IsOutputRedirected
        Console.Clear()
    ENDIF
    RETURN

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/col/*" />
FUNCTION Col() AS SHORT STRICT
    RETURN (SHORT) Console.CursorLeft


/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/row/*" />
FUNCTION Row() AS SHORT
    RETURN (SHORT) Console.CursorTop

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/setpos/*" />
FUNCTION SetPos( iRow AS INT, iCol AS INT ) AS VOID
    Console.SetCursorPosition( iCol, iRow )
    RETURN
#endregion
#region Input

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/_accept/*" />
FUNCTION _accept() AS STRING STRICT
    RETURN _accept( "" )

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/_accept/*" />
FUNCTION _accept( uValuePrompt AS STRING ) AS STRING
    LOCAL retval AS STRING

    Console.WriteLine()
    Console.Write( uValuePrompt )

    TRY
        retval := Console.ReadLine()
    CATCH AS System.InvalidOperationException
        retval := ""
    END TRY

    RETURN IIF( retval == NULL, "", retval )


/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/_wait/*" />
FUNCTION _wait() AS STRING STRICT
    RETURN _wait( __CavoStr(VOErrors.TMSG_PRESSANYKEY))

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/_wait/*" />
FUNCTION _wait( uValuePrompt AS STRING ) AS STRING
    LOCAL info AS ConsoleKeyInfo
    LOCAL retval AS STRING
    Console.WriteLine()
    Console.Write( uValuePrompt )
    TRY
        info   := Console.ReadKey()
        retval := info:KeyChar:ToString()
    CATCH AS System.InvalidOperationException
        UnSafeNativeMethods.MessageBox(IntPtr.Zero,  uValuePrompt + chr(10) + chr(10) + "Wait", "Wait", MB_ICONEXCLAMATION| MB_TOPMOST )
        retval := ""
    END TRY

    RETURN retval
#endregion

/// <exclude/>
FUNCTION DoEvents() AS VOID
    UnSafeNativeMethods.DoEvents()


/// <include file="XSharp.RT.Docs.xml" path="doc/ShowArray/*" />
FUNCTION ShowArray  (aTest as array, cPrefix := "" as STRING) AS VOID
    LOCAL i         AS DWORD
    LOCAL n         AS DWORD
    LOCAL x         AS USUAL
    LOCAL cOut      AS STRING
    LOCAL cOutTemp := "" AS STRING
    IF aTest:GetType():FullName:ToLower() == "xsharp.__foxarray"
        IF __Array.FoxArrayHelpers:ShowArray != NULL
            __Array.FoxArrayHelpers:ShowArray( aTest, cPrefix)
        ELSE
            _CallClipFunc(#ShowFoxArray, aTest, cPrefix)
        ENDIF
        RETURN
    ENDIF
    IF cPrefix:Length == 0
        cPrefix := "a"
    ENDIF

    n := ALen(aTest)

    FOR i := 1 TO n
        cOut := cPrefix + "[" + NTrim(i) + "]"
        x    := aTest[i]

        IF x:IsArray
            cOutTemp := cOut
        ENDIF

        cOut += " = "
        cOut += AsString(x)
        cOut += " ("
        cOut += ValType(x)
        cOut += ")"
        QOut(cOut)

        IF x:IsArray
            ShowArray(x, cOutTemp)
        ENDIF

    NEXT
    RETURN




/// <include file="XSharp.RT.Docs.xml" path="doc/ShowObject/*" />
FUNCTION ShowObject(oObject as OBJECT,cPrefix := "" as STRING) AS VOID
    LOCAL aNames := IvarList(oObject) AS ARRAY
    IF cPrefix:Length == 0
        cPrefix := "o"
    ENDIF
    var nLen := 10
    FOREACH cName AS STRING in aNames
        nLen := Max(nLen, cName:Length)
    NEXT
    FOREACH cName AS STRING in aNames
        ? cPrefix+":"+PadR(cName,nLen), IVarGet(oObject, cName)
    NEXT
    ?
    RETURN


/// <include file="XSharp.RT.Docs.xml" path="doc/ShowPrivates/*" />
FUNCTION ShowPrivates(lCurrentOnly := FALSE AS LOGIC) AS VOID
    VAR cName := _PrivateFirst(lCurrentOnly)
    var aNames := List<string>{}
    var nLen   := 10
    do while ! String.IsNullOrEmpty(cName)
        aNames:Add(cName)
        nLen  := Math.Max(nLen, cName:Length)
        cName := _PrivateNext()
    enddo
    FOREACH var cElement in aNames
        ? PadR(cElement,nLen), MemVarGet(cElement)
    NEXT
    RETURN


/// <include file="XSharp.RT.Docs.xml" path="doc/ShowPublics/*" />
FUNCTION ShowPublics() AS VOID
    VAR cName := _PublicFirst()
    var aNames := List<string>{}
    var nLen   := 10
    do while ! String.IsNullOrEmpty(cName)
        aNames:Add(cName)
        nLen  := Math.Max(nLen, cName:Length)
        cName := _PublicNext()
    enddo
    FOREACH var cElement in aNames
        ? PadR(cElement,nLen), MemVarGet(cElement)
    NEXT
    RETURN


/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/pause/*" />
FUNCTION Pause() AS DWORD
    RETURN (DWORD) UnSafeNativeMethods.MessageBox(IntPtr.Zero, "Pause","Waiting",0)


FUNCTION GetColor() AS STRING
    RETURN ConsoleHelpers.ColNum2String(Console.ForegroundColor)+"/"+ConsoleHelpers.ColNum2String(Console.BackgroundColor)


FUNCTION SetColor() AS STRING
    RETURN GetColor()

FUNCTION SetColor(cNewColor as STRING) AS STRING
    LOCAL nFore, nBack		 AS BYTE
    VAR cOldCol  := GetColor()
    IF IsString(cNewColor)
        var newColor := ConsoleHelpers.String2Color(cNewColor)
        nBack := _AND(newColor, 0xF0) >> 4
        nFore := _AND(newColor, 0x0F)
        TRY
            Console.ForegroundColor := (ConsoleColor) nFore
            Console.BackgroundColor := (ConsoleColor) nBack
        CATCH
            NOP
        END TRY
    ENDIF
    RETURN cOldCol

#pragma options ("az", on)
// Each destination keeps the same lock across file switches.
INTERNAL SEALED CLASS RedirectedFile
    PRIVATE _handle AS IntPtr
    INTERNAL FileName := "" AS STRING
    INTERNAL Enabled AS LOGIC

    INTERNAL METHOD Redirect(name AS STRING, additive AS LOGIC) AS STRING
        BEGIN LOCK SELF
            VAR previous := SELF:FileName
            ConsoleHelpers.FileClose(REF SELF:_handle)
            SELF:FileName := ""
            SELF:Enabled := FALSE
            IF !String.IsNullOrEmpty(name)
                SELF:_handle := ConsoleHelpers.FileOpen(name, additive)
                SELF:FileName := name
                SELF:Enabled := TRUE
            ENDIF
            RETURN previous
        END LOCK

    INTERNAL METHOD Write(text AS STRING) AS VOID
        BEGIN LOCK SELF
            IF !SELF:Enabled
                RETURN
            ENDIF
            IF text == NULL
                ConsoleHelpers.WriteLine(SELF:_handle)
            ELSE
                ConsoleHelpers.Write(SELF:_handle, text)
            ENDIF
        END LOCK
        RETURN
END CLASS

INTERNAL STATIC CLASS ConsoleHelpers
    INTERNAL STATIC INITONLY AltFile := RedirectedFile{} AS RedirectedFile
    INTERNAL STATIC INITONLY TextFile := RedirectedFile{} AS RedirectedFile
    [ThreadStatic];
    INTERNAL STATIC DevFileHandle := IntPtr.Zero AS IntPtr


    //INTERNAL STATIC PrintFileHandle := IntPtr.Zero as IntPtr

    INTERNAL STATIC aColors := <STRING> {"N", "B","G","R","BG","RG","W","N+", "B+","G+","R+","BG+","RG+","W+"}  AS STRING[]
    INTERNAL STATIC METHOD ColNum2String(nColor AS ConsoleColor) AS STRING
        var bColor := (Byte) nColor
        IF bColor < aColors:Length
            RETURN aColors[bColor]
        ENDIF
        RETURN "?"


    INTERNAL STATIC METHOD String2Color(cColor AS STRING) AS BYTE
        LOCAL nColor        AS BYTE
        LOCAL nFore, nBack  AS BYTE
        LOCAL lFore		    AS LOGIC
        LOCAL nHigh		    AS BYTE
        nFore  := nBack := nColor := nHigh := 0
        lFore  := TRUE
        FOREACH VAR cChar in cColor
            local done := FALSE AS LOGIC
            SWITCH cChar
            CASE c'N'
            CASE c'n'
                nColor := 0 // never combined
            CASE c'W'
            CASE c'w'
                nColor := 7 // never combined
            CASE c'B'
            CASE c'b'
                nColor += 1 // can be combined
            CASE c'G'
            CASE c'g'
                nColor += 2 // can be combined
            CASE c'R'
            CASE c'r'
                nColor += 4 // can be combined
            CASE c'*'
                nHigh  := 8 // flashing: not available, so intense
            CASE c'+'
                nHigh  := 8 // intense
            CASE c'/'
                IF lFore
                    nFore 	:= nColor + nHigh
                    nColor	:= nHigh := 0
                    lFore 	:= FALSE
                ELSE
                    done := TRUE
                ENDIF
            CASE c','
                done := TRUE
            OTHERWISE
                // Ignore other characters
                NOP
            END SWITCH
            IF done
                EXIT
            ENDIF
        NEXT
        nBack	   := nColor + nHigh
        nColor := (nBack<< 4) + nFore
        RETURN nColor

    INTERNAL STATIC METHOD FileOpen(cFile as STRING, lAdditive as LOGIC) AS IntPtr
        LOCAL hFile := IntPtr.Zero as IntPtr
        IF ! String.IsNullOrEmpty(cFile)
            IF File(cFile)
                cFile := FPathName()
            ENDIF
            IF File(cFile) .and. lAdditive
                hFile := FOpen2(cFile,FO_WRITE)
                IF hFile != F_ERROR .AND. FSeek64(hFile, 0, FS_END) < 0
                    VAR failure := RuntimeState.FileException
                    FClose(hFile)
                    Error{failure}:Throw()
                ENDIF
            ELSE
                hFile := FCreate(cFile)
            endif
            if hFile == F_ERROR
                var error := Error{RuntimeState.FileException}
                error:Throw()
            endif
        ENDIF
        RETURN hFile
    INTERNAL STATIC METHOD FileClose(hFile REF IntPtr) AS VOID
        IF hFile != IntPtr.Zero
            FClose(hFile)
            hFile := IntPtr.Zero
        ENDIF

    INTERNAL STATIC METHOD Write(hFile as IntPtr, cText as STRING) AS VOID
        IF hFile != IntPtr.Zero .AND. cText != NULL
            FWrite(hFile,cText, cText:Length)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD WriteLine(hFile as IntPtr) AS VOID
        IF hFile != IntPtr.Zero
            FWriteLine(hFile,"",0)
        ENDIF
        RETURN

END CLASS


INTERNAL CLASS UnSafeNativeMethods

    [DllImport("User32.dll", CharSet := CharSet.Ansi)];
    STATIC METHOD MessageBox(hwnd AS IntPtr, lpText AS STRING, lpCaption AS STRING, uType AS DWORD) AS INT

    STATIC METHOD DoEvents() AS VOID
        local msg    as xMessage
        msg     := xMessage{}
        DO WHILE UnSafeNativeMethods.PeekMessage( REF msg,IntPtr.Zero, 0,0, PM_NOREMOVE)
            IF UnSafeNativeMethods.GetMessage( REF msg, IntPtr.Zero,0,0 )
                UnSafeNativeMethods.TranslateMessage(REF msg)
                UnSafeNativeMethods.DispatchMessage(REF msg)
            ENDIF
        ENDDO
        RETURN

    [VoStruct(28, 4)];
    INTERNAL STRUCT xMessage
        INTERNAL hWnd   AS IntPtr
        INTERNAL msg    AS LONG
        INTERNAL wParam as IntPtr
        INTERNAL lParam as IntPtr
        INTERNAL result as IntPtr
        INTERNAL pt     as xPoint
        END STRUCT
    [VoStruct(8, 4)];
    INTERNAL STRUCT xPoint
        INTERNAL x AS LONG
        INTERNAL y AS LONG
    END STRUCT

    // Private Helper methods
    [DllImport("User32.dll", CharSet := CharSet.Ansi)];
    PRIVATE STATIC METHOD PeekMessage(msg REF xMessage, hwnd as IntPtr, msgMin as INT, msgMax as INT, iremove as Int) AS LOGIC
        [DllImport("User32.dll", CharSet := CharSet.Unicode)];
    PRIVATE STATIC METHOD PostMessage(msg AS xMessage, hwnd as IntPtr, imsg as INT, wParam AS IntPtr, lParam as IntPtr) AS LOGIC
        [DllImport("User32.dll", CharSet := CharSet.Unicode)];
    PRIVATE STATIC METHOD GetMessage(msg REF xMessage, hwnd as IntPtr, msgMin as INT, msgMax as INT) AS LOGIC
        [DllImport("User32.dll", CharSet := CharSet.Unicode)];
    PRIVATE STATIC METHOD TranslateMessage(msg REF xMessage) AS LOGIC
        [DllImport("User32.dll", CharSet := CharSet.Unicode)];
    PRIVATE STATIC METHOD DispatchMessage(msg REF xMessage) AS LOGIC


END CLASS







