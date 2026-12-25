//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//


/// <include file="XSharp.RT.Docs.xml" path="doc/Set/*" />
FUNCTION Set(nDefine, newValue) AS USUAL CLIPPER
    LOCAL state AS XSharp.RuntimeState
    LOCAL oOld  := NULL AS OBJECT
    LOCAL nSetting AS XSharp.Set
    LOCAL cOriginalDefine := "" AS STRING

    IF IsString(nDefine)
        LOCAL cDefine := nDefine as STRING
        cOriginalDefine := cDefine:ToUpperInvariant()

        IF ! Enum.TryParse(cDefine, TRUE, OUT nSetting)
            // match start of define ?
            LOCAL found := FALSE AS LOGIC
            FOREACH setting AS STRING IN Enum.GetNames(TYPEOF(XSharp.Set))
                IF setting:StartsWith(cDefine,StringComparison.OrdinalIgnoreCase)
                    Enum.TryParse(setting, TRUE, OUT nSetting)
                    found := TRUE
                    EXIT
                ENDIF
            NEXT
            IF ! found
                THROW Error.ArgumentError(__FUNCTION__,NAMEOF(nDefine), "Invalid argument: "+cDefine+". This could not be translated to a valid setting in the Set enum")
            ENDIF
        ENDIF
    ELSEIF ! IsNumeric(nDefine)
        throw Error.ArgumentError(__FUNCTION__, nameof(nDefine), "Invalid argument: "+AsString(nDefine)+". This should be a number, Set Enum value or a string")
    ELSE
        nSetting := nDefine
    ENDIF


    IF PCount() > 1
        // Some settings are not simply written but have side effects
        // These are handled here
        SWITCH nSetting
        CASE Set.DateFormat
            // Special handling, because we want to keep DateFormat, DateFormatNet and DateFormatEmpty in sync
            IF IsString(newValue)
                RETURN SetDateFormat(newValue)
            ENDIF
        CASE Set.Default
            // Special handling, validation on path for FoxPro and this also resets the path array
            IF IsString(newValue)
                LOCAL cOld := SetDefault(newValue) AS STRING
                IF XSharp.RuntimeState.Dialect == XSharpDialect.FoxPro .AND. !String.IsNullOrEmpty(cOld)
                    cOld := cOld:ToUpperInvariant()
                    // If user called SET("DEFAULT", "c:\..."), we just return previous value drive letter
                    IF cOriginalDefine == "DEFAULT" .AND. cOld:Length >= 2 .AND. cOld[1] == c':'
                        cOld := cOld:Substring(0, 2)
                    ENDIF
                ENDIF
                RETURN cOld
            ENDIF
        CASE Set.Path
            // Special handling, clear path array
            IF IsString(newValue)
                RETURN SetPath(newValue)
            ENDIF
        CASE Set.CharSet
            // Map SET_CHARSET to SetAnsi
            IF IsNumeric(newValue)
                RETURN SetAnsi(newValue == 0)  // Ansi = 0, Oem == 1
            ENDIF
        CASE Set.Ansi
            // Map SET_CHARSET to SetAnsi
            IF IsLogic(newValue)
                RETURN SetAnsi(newValue )
            ENDIF
        CASE Set.Century
            // Keep date format in sync
            IF IsString(newValue)
                RETURN SetCentury(Upper(newValue) == "ON" )
            ELSEIF IsLogic(newValue)
                RETURN SetCentury(newValue)
            ENDIF
        CASE Set.Compatible
            IF IsString(newValue)
                VAR cComp := ((STRING)newValue):ToUpper()
                RETURN SetCompatible(cComp == "ON" || cComp == "DB4")
            ELSEIF IsLogic(newValue)
                RETURN SetCompatible(newValue)
            ENDIF
        CASE Set.DateCountry
            IF IsNumeric(newValue)
                RETURN SetDateCountry(newValue )
            ENDIF
        CASE Set.DecimalSep
            IF IsString(newValue) .AND. !String.IsNullOrEmpty((STRING)newValue)
                VAR uOldSep := SetDecimalSep((DWORD)((STRING)newValue)[0])
                IF RuntimeState.Dialect == XSharpDialect.FoxPro
                    RETURN Convert.ToChar((DWORD)uOldSep):ToString()
                ENDIF
                RETURN uOldSep
            ELSEIF IsNumeric(newValue)
                VAR uOldSep := SetDecimalSep(newValue)
                IF RuntimeState.Dialect == XSharpDialect.FoxPro
                    RETURN Convert.ToChar((DWORD)uOldSep):ToString()
                ENDIF
                RETURN uOldSep
            ENDIF

        CASE Set.ThousandSep
            IF IsString(newValue) .AND. !String.IsNullOrEmpty((STRING)newValue)
                VAR uOldThous := SetThousandSep((DWORD)((STRING)newValue)[0])
                IF RuntimeState.Dialect == XSharpDialect.FoxPro
                    RETURN Convert.ToChar((DWORD)uOldThous):ToString()
                ENDIF
                RETURN uOldThous
            ELSEIF IsNumeric(newValue)
                VAR uOldThous := SetThousandSep(newValue)
                IF RuntimeState.Dialect == XSharpDialect.FoxPro
                    RETURN Convert.ToChar((DWORD)uOldThous):ToString()
                ENDIF
                RETURN uOldThous
            ENDIF

        CASE Set.Epoch
            IF IsNumeric(newValue)
                RETURN SetEpoch(newValue)
            ENDIF
        CASE Set.Collation
            IF IsString(newValue) .OR. IsSymbol(newValue)
                RETURN SetCollation(newValue)
            ENDIF
        CASE Set.NatDLL
            IF IsString(newValue) .OR. IsSymbol(newValue)
                RETURN SetNatDLL(newValue)
            ENDIF
        CASE Set.International
            IF IsString(newValue) .OR. IsSymbol(newValue)
                RETURN SetInternational(newValue)
            ENDIF
        CASE Set.Hours
            SetHours(newValue)
            return SetHours()
        CASE Set.Bell
            IF IsNumeric(newValue) .AND. newValue == 1
                RETURN ""
            ENDIF
        CASE Set.Device
            IF IsString(newValue)
                VAR cNewDev := ((STRING)newValue):ToUpperInvariant()
                IF cNewDev:StartsWith("FILE:")
                    VAR cFileName := ((STRING)newValue):Substring(5):Trim()
                    IF String.IsNullOrWhiteSpace(cFileName)
                        THROW ArgumentException{"SET DEVICE TO FILE requires a non-empty filename.", nameof(newValue)}
                    ENDIF

                    IF ConsoleHelpers.DevFileHandle != IntPtr.Zero
                        ConsoleHelpers.FileClose(REF ConsoleHelpers.DevFileHandle)
                    ENDIF

                    ConsoleHelpers.DevFileHandle := ConsoleHelpers.FileOpen(cFileName, FALSE)
                    newValue := "FILE"
                ELSE
                    IF ConsoleHelpers.DevFileHandle != IntPtr.Zero
                        ConsoleHelpers.FileClose(REF ConsoleHelpers.DevFileHandle)
                    ENDIF
                ENDIF
            ENDIF
        END SWITCH
    ENDIF


    state := XSharp.RuntimeState.GetInstance()
    IF state:Settings:ContainsKey(nSetting)
        oOld := state:Settings[nSetting]
    ENDIF
    IF PCount() > 1
        LOCAL oNew := newValue AS OBJECT
        IF oOld != NULL_OBJECT
            IF oOld IS LOGIC .AND. oNew IS STRING VAR cNew
                // XBase++ uses ON / OFF strings in stead of TRUE and FALSE
                state:Settings[nSetting] := cNew:ToUpper() == "ON"
            ELSE
                TRY
                    VAR oOldType := oOld:GetType()
                    IF oNew:GetType() != oOldType
                        oNew := OOPHelpers.ValueConvert(oNew, oOldType)
                    ENDIF
                    state:Settings[nSetting] := oNew
                CATCH
                    NOP // can't convert, so ignore assignment
                END TRY
            ENDIF
        ENDIF
    ENDIF

    IF RuntimeState.Dialect == XSharpDialect.FoxPro
        IF nSetting == Set.Default .AND. oOld != NULL_OBJECT .AND. oOld IS STRING VAR cOldStr
            cOldStr := cOldStr:ToUpperInvariant()
            IF cOriginalDefine == "DEFAULT" .AND. cOldStr:Length >= 2 .AND. cOldStr[1] == c':'
                oOld := cOldStr:Substring(0, 2)
            ELSE
                oOld := cOldStr
            ENDIF
        ENDIF

        IF nSetting == Set.DecimalSep .OR. nSetting == Set.ThousandSep
            IF oOld != NULL_OBJECT
                TRY
                    VAR iChar := Convert.ToInt32(oOld)
                    oOld := Convert.ToChar(iChar):ToString()
                CATCH
                    NOP
                END TRY
            ENDIF
        ENDIF

        // FoxPro returns the country keyword ?SET("DATE")
        IF cOriginalDefine == "DATE"
            VAR eCountry := (XSharp.DateCountry) RuntimeState.DateCountry
            SWITCH eCountry
            CASE XSharp.DateCountry.Japanese
                // VFP returns JAPAN
                oOld := "JAPAN"
            CASE XSharp.DateCountry.System
                oOld := "SHORT"
            CASE XSharp.DateCountry.Italian
                oOld := "ITALIAN"
            OTHERWISE
                oOld := Enum.GetName(typeof(XSharp.DateCountry), eCountry):ToUpperInvariant()
            END SWITCH
        ENDIF

    ENDIF

    RETURN oOld



FUNCTION SetAltFile() AS STRING
    RETURN RuntimeState.AltFile

FUNCTION SetAltFile(cFileName as STRING, lAdditive := FALSE as LOGIC) AS STRING
    var old := RuntimeState.AltFile
    ConsoleHelpers.FileClose(REF ConsoleHelpers.AltFileHandle)
    TRY
        ConsoleHelpers.AltFileHandle := ConsoleHelpers.FileOpen(cFileName, lAdditive)
    CATCH
        RuntimeState.AltFile := ""
        SetAlternate(FALSE)
        THROW
    END TRY
    RuntimeState.AltFile := cFileName
    SetAlternate(!String.IsNullOrEmpty(cFileName))
    RETURN old

FUNCTION SetAlternate(lNewSetting AS LOGIC) AS LOGIC
    VAR lOld := RuntimeState.Alternate
    RuntimeState.Alternate := lNewSetting
    RETURN lOld

FUNCTION SetAlternate() AS LOGIC
    RETURN RuntimeState.Alternate

FUNCTION SetConsole() AS LOGIC
    RETURN RuntimeState.Console

FUNCTION SetConsole(lNewSetting AS LOGIC) AS LOGIC
    VAR lOld := RuntimeState.Console
    RuntimeState.Console := lNewSetting
    RETURN lOld


FUNCTION SetTextFile() AS STRING
    RETURN ConsoleHelpers.TextFile

FUNCTION SetTextFile(cFileName as STRING, lAdditive := FALSE as LOGIC) AS STRING
    var old := ConsoleHelpers.TextFile
    ConsoleHelpers.FileClose(REF ConsoleHelpers.TextFileHandle)
    TRY
        ConsoleHelpers.TextFileHandle := ConsoleHelpers.FileOpen(cFileName, lAdditive)
    CATCH
        ConsoleHelpers.TextFile := ""
        SetTextOutPut(FALSE)
        THROW
    END TRY
    ConsoleHelpers.TextFile := cFileName
    SetTextOutPut(!String.IsNullOrEmpty(cFileName))
    RETURN old

FUNCTION SetTextOutPut(lNewSetting AS LOGIC) AS LOGIC
    VAR lOld := ConsoleHelpers.TextOutPut
    ConsoleHelpers.TextOutPut := lNewSetting
    RETURN lOld


FUNCTION SetTextOutPut() AS LOGIC
    RETURN ConsoleHelpers.TextOutPut


