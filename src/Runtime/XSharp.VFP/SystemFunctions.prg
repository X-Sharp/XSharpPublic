// SystemFunctions.prg

USING System
USING System.Collections.Generic
USING System.Text

/// <include file="VFPDocs.xml" path="Runtimefunctions/sys/*" />
[FoxProFunction("SYS", FoxFunctionCategory.EnvironmentAndSystem, FoxEngine.RuntimeCore, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION Sys(nSetting, uNewValue, uContextParam3) AS USUAL CLIPPER
    LOCAL retVal AS OBJECT
    retVal := FALSE
    //
    SWITCH nSetting

    CASE 0 // Network machine information.
        retVal := __GetEnv("COMPUTERNAME") + " # " + __GetEnv("USERNAME")

    CASE 1 // Returns the current system date as a Julian day number character string.
        VAR currentDate := DateTime.Now
        VAR julianDay := currentDate:ToOADate() + 2415018.5
        retVal := ((INT)julianDay):ToString()

    CASE 3
        // Legal File Name
        VAR tempFileName := System.Guid.NewGuid():ToString()
        tempFileName := tempFileName:Replace("-", "")
        retVal := Left(tempFileName,8)

    CASE 5 // Default drive or volume.
        var strRet := GetDefault()
        retVal := strRet
        IF ( String.IsNullOrEmpty(strRet ))
            retVal := CurDrive() + ":"
        ELSE
            // "SET DEFAULT TO" can contain a Path, get the Drive
            retVal := ( strRet ):Substring(0,1) + ":"
        ENDIF

    CASE 16 // Executing program file name.
        // VAR asm := AppDomain.CurrentDomain.BaseDirectory
        // VAR asm := System.Reflection.Assembly.GetExecutingAssembly()
        // VAR path := asm:Location
        // retVal := path
        VAR level := 1
        // Add one, due to Issue #1704
        VAR calling := ProcName(level + 1)
        // Change Colon to Dot, to provide a VFP-Compatible result
        calling := calling:Replace(":", ".")
        // Remove the static FUNCTIONS class from X#
        IF calling:StartsWith("FUNCTIONS.")
            calling := calling:Substring(10)
        ENDIF
        // Where ?
        VAR file := ProcFile(level)
        file := "PROCEDURE " + calling + " " + file
        retVal := file:ToUpper()

    CASE 987 // Map Remote Data to ANSI.
        RETURN FALSE

    CASE 2003 // Current directory.
        VAR strRetVal := Environment.CurrentDirectory
        IF ( strRetVal:IndexOf(":") >= 0 )
            strRetVal := strRetVal:Substring( strRetVal:IndexOf(":")+1 )
        ENDIF
        retVal := strRetVal

    CASE 2000 // SYS(2000, cFileSkeleton [, 1]): the first file name that matches cFileSkeleton, with 1 the next one
        retVal := __Sys2000(uNewValue, uContextParam3)

    CASE 2015 // Returns a unique 10-character procedure name that begins with an underscore followed by a combination of letters and numbers.
        VAR strRet := "_" + Sys(3)
        retVal := Left(strRet,10)

    CASE 2023 // Temporary Path.
        retVal := __GetEnv("TEMP")


    CASE 2600 // Read (or write) nLength bytes of memory at an address: SYS(2600, nAddress, nLength [, cNewString])
        // VFP byte string: one character per byte, Windows code page (as STRCONV and the DLL calls)
        retVal := __Sys2600(uNewValue, uContextParam3, IIF(PCount() > 3, _GetFParam(4), NIL))

    CASE 3050 // Set the foreground or background buffer memory size
        // Try to set a value
        IF !IsNil(uNewValue)
            IF IsNumeric(uContextParam3) .AND. (uContextParam3 > 0 )
                retVal := Str( uContextParam3 ) // Bring you back your setting
            ELSE
                SWITCH uNewValue // This what VFP returns on MY computer ;)
                CASE 1
                    retVal := "1466695680"
                CASE 2
                    retVal := "366739456"
                END SWITCH
            ENDIF
        END IF

    OTHERWISE
        THROW NotImplementedException{}
    END SWITCH
    RETURN retVal

INTERNAL STATIC CLASS Sys2000State
    // the files found by the last SYS(2000, cFileSkeleton) and the position of the next one, per thread
    [ThreadStatic];
    STATIC Files AS List<STRING>
    [ThreadStatic];
    STATIC NextFile AS INT
END CLASS

// VFP returns the file name without its path, in upper case, and "" when there is no (more) matching file.
// SYS(2000, cFileSkeleton, 1) continues with the files of the last SYS(2000, cFileSkeleton) call.
INTERNAL FUNCTION __Sys2000(cFileSkeleton AS USUAL, nNext AS USUAL) AS STRING
    IF IsNumeric(nNext) .AND. nNext == 1
        IF Sys2000State.Files != NULL .AND. Sys2000State.NextFile < Sys2000State.Files:Count
            Sys2000State.NextFile += 1
            RETURN Sys2000State.Files[Sys2000State.NextFile - 1]  // List<>: 0-based, also in this 1-based project
        ENDIF
        RETURN ""
    ENDIF
    VAR files := List<STRING>{}
    IF IsString(cFileSkeleton) .AND. ! String.IsNullOrWhiteSpace(cFileSkeleton)
        // the same file search as ADIR(): files only, no hidden or system files
        VAR aDirInfo := XSharp.RT.Functions.Directory((STRING) cFileSkeleton, "")
        FOREACH aFile AS ARRAY IN aDirInfo
            files:Add(((STRING) aFile[1]):ToUpper())
        NEXT
    ENDIF
    Sys2000State.Files := files
    Sys2000State.NextFile := 0
    RETURN __Sys2000(NIL, 1)

INTERNAL FUNCTION __Sys2600(nAddress AS USUAL, nLength AS USUAL, cNewString AS USUAL) AS STRING
    IF ! IsNumeric(nAddress) .OR. ! IsNumeric(nLength)
        THROW Error.ArgumentError(__FUNCTION__, nameof(nAddress), "SYS(2600) needs a numeric address and length")
    ENDIF
    LOCAL nLen := (INT) nLength AS INT
    IF nLen < 0
        THROW Error.ArgumentError(__FUNCTION__, nameof(nLength), "The length cannot be negative")
    ENDIF
    // A VFP address is a number: in a 32-bit process it can be above 2 GB (stored as an unsigned value)
    LOCAL nAddr := (INT64) nAddress AS INT64
    LOCAL pMemory AS IntPtr
    IF IntPtr.Size == 4
        pMemory := IntPtr{ UNCHECKED( (INT) nAddr ) }
    ELSE
        pMemory := IntPtr{ nAddr }
    ENDIF
    // One character per byte, as CHR(), FILETOSTR() and CTOBIN() see them (VfpByteChars)
    IF IsString(cNewString)
        // Write: the first nLength characters of the string; the result is the string written
        LOCAL cNew := (STRING) cNewString AS STRING
        LOCAL nWrite := Math.Min(nLen, cNew:Length) AS INT
        LOCAL abNew := BYTE[]{ nWrite } AS BYTE[]
        FOR VAR i := 1 TO nWrite
            abNew[i] := VfpByteChars.ToByte(cNew[i - 1])
        NEXT
        System.Runtime.InteropServices.Marshal.Copy(abNew, 0, pMemory, nWrite)
        RETURN cNew:Substring(0, nWrite)
    ENDIF
    LOCAL abData := BYTE[]{ nLen } AS BYTE[]
    System.Runtime.InteropServices.Marshal.Copy(pMemory, abData, 0, nLen)
    LOCAL aChars := CHAR[]{ nLen } AS CHAR[]
    FOR VAR i := 1 TO nLen
        aChars[i] := VfpByteChars.ToChar(abData[i])
    NEXT
    RETURN STRING{ aChars }

INTERNAL FUNCTION __GetEnv(cVariableName AS STRING) AS STRING
    LOCAL cRetVal AS STRING
    cRetVal := Environment.GetEnvironmentVariable(cVariableName)
    RETURN cRetVal
