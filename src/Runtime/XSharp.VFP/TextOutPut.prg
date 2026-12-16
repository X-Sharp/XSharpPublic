//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using XSharp.Internal
using System.Collections.Generic
#command GETSTATE <type> <SET>	      =>				 ;
RETURN XSharp.RuntimeState.GetValue\< <type> \>( <SET> )

#command SETSTATE <type> <SET>	<VALUE> =>				 ;
RETURN XSharp.RuntimeState.SetValue\< <type> \>( <SET> , <VALUE> )


/// <include file="XSharp.VFP.Docs.xml" path="doc/SetTextMerge/*" />
function SetTextMerge() as logic
    getstate logic Set.TextMerge


/// <include file="XSharp.VFP.Docs.xml" path="doc/SetTextMerge_2/*" />
function SetTextMerge(lSet as logic) as logic
    setstate logic Set.TextMerge lSet


/// <include file="XSharp.VFP.Docs.xml" path="doc/SetTextMergeDelimiters/*" />
function SetTextMergeDelimiters(cLeft as string, cRight as string) as string[]
    return XSharp.RuntimeState.SetValue<string[]>(Set.TextMergeDelimiters, <string>{cLeft, cRight})

/// <include file="XSharp.VFP.Docs.xml" path="doc/SetTextMergeDelimiters_2/*" />
function SetTextMergeDelimiters() as string[]
    return XSharp.RuntimeState.GetValue<string[]>(Set.TextMergeDelimiters)

/// <include file="XSharp.VFP.Docs.xml" path="doc/SetTextFile/*" />
function SetTextFile(cFile as string) as logic
    local hFile as IntPtr
    if _TEXT != -1
        hFile := IntPtr{_TEXT}
        XSharp.Core.Functions.FClose(hFile)
        _TEXT := -1
    endif
    FoxTextOut.TextFileName := ""
    if !String.IsNullOrEmpty(cFile)
        hFile := XSharp.Core.Functions.FCreate(cFile)
        if FError() == 0
            _TEXT := hFile:ToInt64()
            FoxTextOut.TextFileName := FoxTextOut.FullName(cFile)
        endif
    endif
    return _TEXT != -1

[NeedsAccessToLocals(TRUE)];
function __TextOut(cText as string, lNewLine as logic) as void
    FoxTextOut.NoShow := FoxTextOut.SetNoShow
    cText := FoxTextOut.MergeLine(cText)
    FoxTextOut.Write(cText, lNewLine)
    FoxTextOut.UpdateTargetVar()
    return

/// <summary>Runtime support for SET TEXTMERGE [ON | OFF] [SHOW | NOSHOW].</summary>
/// <param name="nOnOff">0 = unchanged, 1 = ON, 2 = OFF</param>
/// <param name="nShow">0 = unchanged, 1 = SHOW, 2 = NOSHOW</param>
/// <exclude />
function __SetTextMergeOptions(nOnOff as long, nShow as long) as void
    if nOnOff != 0
        SetTextMerge(nOnOff == 1)
    endif
    if nShow != 0
        FoxTextOut.SetNoShow := (nShow == 2)
    endif
    return

/// <summary>Runtime support for SET TEXTMERGE TO [FileName [ADDITIVE]].</summary>
/// <param name="cFile">The file that receives the textmerge output. An empty string closes the current file
/// and stops the output to a MEMVAR variable.</param>
/// <param name="lAdditive">Append to an existing file.</param>
/// <exclude />
function __SetTextMergeTo(cFile as string, lAdditive as logic) as logic
    FoxTextOut.TargetVar := null
    if lAdditive .and. ! String.IsNullOrEmpty(cFile) .and. File(cFile)
        if _TEXT != -1
            XSharp.Core.Functions.FClose(IntPtr{_TEXT})
            _TEXT := -1
        endif
        var hFile := XSharp.Core.Functions.FOpen(cFile, FO_READWRITE)
        if FError() == 0
            FSeek3(hFile, 0, FS_END)
            _TEXT := hFile:ToInt64()
            FoxTextOut.TextFileName := FoxTextOut.FullName(cFile)
        endif
        return _TEXT != -1
    endif
    return SetTextFile(cFile)

/// <summary>Runtime support for SET TEXTMERGE ON | OFF &amp;cShow, where the macro gives SHOW, NOSHOW or nothing.</summary>
/// <param name="nOnOff">1 = ON, 2 = OFF</param>
/// <param name="cShow">"SHOW", "NOSHOW" or an empty string (SHOW/NOSHOW unchanged).</param>
/// <exclude />
function __SetTextMergeShow(nOnOff as long, cShow as string) as void
    local nShow := 0 as long
    switch AllTrim(cShow):ToUpperInvariant()
    case "SHOW"
        nShow := 1
    case "NOSHOW"
        nShow := 2
    end switch
    __SetTextMergeOptions(nOnOff, nShow)
    return

/// <summary>Runtime support for SET TEXTMERGE TO MEMVAR VarName [ADDITIVE].</summary>
/// <param name="cVarName">The name of the variable (a LOCAL, PRIVATE or PUBLIC) that receives the textmerge output.</param>
/// <param name="lAdditive">Keep the current contents of the variable.</param>
/// <remarks>The output to the variable replaces the output to a file.</remarks>
/// <exclude />
[NeedsAccessToLocals(TRUE)];
function __SetTextMergeToMemVar(cVarName as string, lAdditive as logic) as logic
    SetTextFile("")
    if cVarName:StartsWith("m.", StringComparison.OrdinalIgnoreCase)
        cVarName := cVarName:Substring(2)
    endif
    FoxTextOut.TargetVar := cVarName
    FoxTextOut.TargetText:Clear()
    if lAdditive
        local uValue := XSharp.MemVar.Get(cVarName) as usual
        if IsString(uValue)
            FoxTextOut.TargetText:Append((string) uValue)
        endif
    endif
    FoxTextOut.UpdateTargetVar()
    return true


internal static class FoxTextOut
    static lTextMerge as logic
    static nPreText as long
    static cPreText as string
    static NoShow   as logic
    static Flags    as long
    static DeleteSpaces := false as logic
    static DeleteTabs   := false as logic
    static DeleteCR     := false as logic
    static DeleteLF     := false as logic
    // SET TEXTMERGE NOSHOW
    static SetNoShow    := false as logic
    // SET TEXTMERGE TO <file>: the full name of the file, as SET("TEXTMERGE", 2) returns it (lower case, like VFP 9)
    static TextFileName := "" as string
    // SET TEXTMERGE TO MEMVAR: the name of the variable and its contents
    static TargetVar    := null as string
    static TargetText   := System.Text.StringBuilder{} as System.Text.StringBuilder
    // The lines of a TEXT .. ENDTEXT block without TO
    static TextLines    := System.Text.StringBuilder{} as System.Text.StringBuilder

    static method FullName(cFile as string) as string
        try
            return System.IO.Path.GetFullPath(cFile):ToLowerInvariant()
        catch
            return cFile:ToLowerInvariant()
        end try

    static method UpdateTargetVar() as void
        if TargetVar != null
            XSharp.MemVar.Put(TargetVar, TargetText:ToString())
        endif
        return


    static method Init(lMerge as logic, lNoShow as logic, nFlags as long, uPreText as usual) as void
        lTextMerge := lMerge
        if IsString(uPreText)
            cPreText := uPreText
        else
            cPreText := _PRETEXT
        endif
        if IsNumeric(uPreText)
            nPreText        := uPreText
            DeleteSpaces   := _and(nPreText, 1) == 1
            DeleteTabs     := _and(nPreText, 2) == 2
            DeleteCR       := _and(nPreText, 4) == 4
            DeleteLF       := _and(nPreText, 8) == 8
        else
            nPreText := -1
        endif
        NoShow := lNoShow
        Flags  := nFlags
        return

    static method WriteLine(cText as string) as string
        return Write(cText, true)

    static method Write(cText as string, lNewLine as logic) as string
        var result := System.Text.StringBuilder{cText:Length}
        local lStartOfLine as logic
        lStartOfLine := true
        result:Append(cPreText)
        foreach var cChar in cText
            switch cChar
                case c' '
                    if lStartOfLine .and. DeleteSpaces
                        nop
                    else
                        result:Append(cChar)
                    endif
                case c'\t'
                    if lStartOfLine .and. DeleteTabs
                        nop
                    else
                        result:Append(cChar)
                    endif
                case c'\r'   // CR
                    if DeleteCR
                        nop
                    else
                        result:Append(cChar)
                    endif
                    lStartOfLine := true
                case c'\n'   // LF
                    if DeleteLF
                        nop
                    else
                        result:Append(cChar)
                        result:Append(cPreText)
                    endif
                    lStartOfLine := true
                otherwise
                    result:Append(cChar)
                    lStartOfLine := false
            end switch
        next
        cText := result:ToString()
        if ! NoShow
            if lNewLine
                QOut(cText)
            else
                QQOut(cText)
            endif
        endif
        if _and(Flags ,1) != 1
            // Output to _TEXT
            if _TEXT != -1
                local hFile as IntPtr
                hFile := IntPtr{ _TEXT}
                if NoShow .and. _and(Flags,2) == 2
                    XSharp.Core.Functions.FWrite(hFile, System.Environment.NewLine)
                endif
                XSharp.Core.Functions.FWrite(hFile, cText)
            endif
        endif
        if lNewLine
            result:AppendLine()
            cText := result:ToString()
        endif
        if TargetVar != null .and. _and(Flags ,1) != 1
            TargetText:Append(cText)
        endif
        return cText

    static method MergeLine(cText as string) as string
        var aDelim := SetTextMergeDelimiters()
        var pattern := "("+aDelim[1]+")|("+aDelim[2]+")"      // "(<<)|(>>)"
        var aElements := System.Text.RegularExpressions.Regex.Split(cText, pattern)
        if aElements:Length > 1
            // "aaa << bbb >> ccc << ddd >>"
            // should return an array
            // {"aaa ","<<"," bbb ", ">>", " cccc ","<<"," ddd ",">>"}
            // validate that the elements 2,6 etc are "<<"
            // validate that the elements 4, 8 etc are "<<"
            local valid := true as logic
            for var i := 2 to aElements:Length step 4
                if aElements[i] != aDelim[1]
                    valid := false
                elseif i+2 <= aElements:Length
                    if aElements[i+2] != aDelim[2]
                        valid := false
                    endif
                    local cMacro := aElements[i+1] as string
                    local uResult as usual
                    aElements[i]   := ""
                    aElements[i+2] := ""
                    try
                        // the macro compiler does not accept SELF and THIS
                        // we replace this with _THIS
                        // when merging the compiler adds a local _THIS with the value of SELF/This
                        if cMacro:IndexOfAny(<char>{c'.',c':'}) >= 0
                            var pattern2 := "(:)|(\.)"
                            var aTokens := System.Text.RegularExpressions.Regex.Split(cMacro, pattern2)
                            for var j := 1 to aTokens:Length
                                if aTokens[j]:Length == 4
                                    switch aTokens[j]:ToLower()
                                    case "self"
                                    case "this"
                                         aTokens[j] := "_THIS"
                                    end switch
                                endif
                            next
                            cMacro := String.Concat(aTokens)
                        endif
                        uResult := &(cMacro)
                    catch
                        uResult := "** Error in expression (" +cMacro+") **"
                    end try
                    aElements[i+1] := AsString(uResult)
                else
                    valid := false
                endif
            next
            if valid
                cText := String.Concat(aElements)
            endif
        endif
        return cText

    static method TextMerge(cText as string) as string
        var lines := cText:Split(<string>{e"\r\n"},StringSplitOptions.None)
        var result := List<string>{}
        if ! lTextMerge
            result:AddRange(lines)
        else
            foreach var line in lines
                result:Add(MergeLine(line))
            next
        endif
        var sb := System.Text.StringBuilder{cText:Length}
        foreach var line in result
            sb:Append(WriteLine(line))
        next
        return sb:ToString()

end class

function __TextInit(lMerge as logic, lNoShow as logic, nFlags as long, uPreText as usual) as logic
    FoxTextOut.Init(lMerge, lNoShow, nFlags, uPreText)
    return true

function __TextLine(cText as string) as string
    return cText+CRLF

/// <summary>Collects a line of a TEXT .. ENDTEXT block without TO.</summary>
/// <exclude />
function __TextOutLine(cText as string) as logic
    FoxTextOut.TextLines:Append(cText):Append(CRLF)
    return true

/// <summary>Writes a TEXT .. ENDTEXT block without TO to the textmerge output:
/// the screen (unless NOSHOW), the file in _TEXT and the SET TEXTMERGE TO MEMVAR variable.</summary>
/// <exclude />
[NeedsAccessToLocals(TRUE)];
function __TextOutEnd() as logic
    var cText := FoxTextOut.TextLines:ToString()
    FoxTextOut.TextLines:Clear()
    if cText:EndsWith(CRLF)
        cText := cText:Substring(0, cText:Length - 2)
    endif
    if FoxTextOut.SetNoShow
        FoxTextOut.NoShow := true
    endif
    FoxTextOut.TextMerge(cText)
    FoxTextOut.UpdateTargetVar()
    return true

[NeedsAccessToLocals(TRUE)];
function __TextEnd(cString as string) as string
    cString := FoxTextOut.TextMerge(cString)
    if cString:EndsWith(e"\r\n\r\n")
        cString := cString:Substring(0, cString:Length-2)
    endif
    FoxTextOut.UpdateTargetVar()
    return cString

/// <include file="VFPDocs.xml" path="Runtimefunctions/textmerge/*" />
[NeedsAccessToLocals(FALSE)];
[FoxProFunction("TEXTMERGE", FoxFunctionCategory.StringAndCharacter, FoxEngine.Macro, FoxFunctionStatus.Full, FoxCriticality.High)];
function TextMerge( cExpression , lRecursive , cLeftDelim , cRightDelim) as string clipper
    var delims := SetTextMergeDelimiters()
    if ! IsString(cExpression)
        throw Error.ArgumentError( __function__ , NAMEOF(cExpression), 1, <object>{ cExpression} )
    endif
    if IsNil(lRecursive)
        lRecursive := false
    elseif ! IsLogic(lRecursive)
        throw Error.ArgumentError( __function__ , NAMEOF(lRecursive), 2, <object>{ lRecursive} )
    endif
    if IsNil(cLeftDelim)
        cLeftDelim := delims[1]
    elseif ! IsString(cLeftDelim)
        throw Error.ArgumentError( __function__ , NAMEOF(cLeftDelim), 3, <object>{ cLeftDelim} )
    endif
    if IsNil(cRightDelim)
        cLeftDelim := delims[2]
    elseif ! IsString(cRightDelim)
        throw Error.ArgumentError( __function__ , NAMEOF(cRightDelim), 4, <object>{ cRightDelim} )
    endif
    try
        SetTextMergeDelimiters(cLeftDelim, cRightDelim)
        cExpression := FoxTextOut.TextMerge(cExpression)
    finally
        SetTextMergeDelimiters(delims[1], delims[2])
    end try
    return cExpression
