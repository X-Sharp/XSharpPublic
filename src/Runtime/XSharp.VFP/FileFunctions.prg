//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.IO

// VFP standard flags
DEFINE S2F_FLAG_OVERWRITE           := 0x0000
DEFINE S2F_FLAG_APPEND              := 0x0001
DEFINE S2F_FLAG_UNICODE_LE          := 0x0002
DEFINE S2F_FLAG_UTF8                := 0x0004
// X# extension flags
DEFINE S2F_FLAG_UNICODE_BE          := 0x0008
DEFINE S2F_FLAG_UNICODE_FORMATS     := S2F_FLAG_UNICODE_LE | S2F_FLAG_UTF8 | S2F_FLAG_UNICODE_BE
DEFINE S2F_FLAG_UNICODE_TEXT        := 0x0100

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/mkdir/*" />
FUNCTION MkDir(cPath AS STRING) AS INT
    LOCAL nRet AS INT
    IF System.IO.Directory.Exists(cPath)
        nRet := 6
    ELSE
        TRY
            System.IO.Directory.CreateDirectory(cPath)
            nRet := 0
        CATCH
            nRet := 1
        END TRY
    END IF
    RETURN nRet

// VFP writes a Blob verbatim, so these overloads take the value as it comes and
// send a binary to the file as raw bytes instead of its 0h... representation

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/strtofile/*" />
FUNCTION StrToFile (uExpression AS USUAL, cFileName AS STRING) AS INT
    RETURN StrToFile(uExpression, cFileName, S2F_FLAG_OVERWRITE)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/strtofile/*" />
FUNCTION StrToFile (uExpression AS USUAL, cFileName AS STRING, lAdditive AS Boolean) AS INT
    RETURN StrToFile(uExpression, cFileName, IIF(lAdditive, S2F_FLAG_APPEND, S2F_FLAG_OVERWRITE))

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/strtofile/*" />
FUNCTION StrToFile (uExpression AS USUAL, cFileName AS STRING, nFlags AS INT) AS INT
    IF IsBinary(uExpression)
        RETURN FileHelpers.WriteBytes((BINARY) uExpression, cFileName, nFlags)
    ENDIF
    RETURN StrToFile((STRING) uExpression, cFileName, nFlags)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/strtofile/*" />
[FoxProFunction("STRTOFILE", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION StrToFile (cExpression AS STRING, cFileName AS STRING) AS INT
    RETURN StrToFile(cExpression, cFileName, S2F_FLAG_OVERWRITE)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/strtofile/*" />
FUNCTION StrToFile (cExpression AS STRING, cFileName AS STRING, lAdditive AS Boolean) AS INT
    RETURN StrToFile(cExpression, cFileName, IIF(lAdditive, S2F_FLAG_APPEND, S2F_FLAG_OVERWRITE))

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/strtofile/*" />
FUNCTION StrToFile (cExpression AS STRING, cFileName AS STRING, nFlags AS INT) AS INT
    LOCAL Additive := .F. AS LOGIC
    LOCAL BOM := "" AS STRING
    LOCAL Result := 0 AS DWORD
    LOCAL FHandle AS IntPtr
    LOCAL VFPBehavior := .T. AS LOGIC      // it means the string must hold an already prepared buffer, or it is binary
    LOCAL UnicodeEncoding AS System.Text.Encoding
    LOCAL IOError AS Exception
    UnicodeEncoding := System.Text.Encoding.Default
    SWITCH nFlags
    CASE S2F_FLAG_OVERWRITE
        // Just overwrite the file.
        Additive := .F.
    CASE S2F_FLAG_APPEND
        // VFP behavior, append to a file with no Unicode encoding
        Additive := .T.

    CASE S2F_FLAG_UNICODE_LE
        // VFP behavior, create a Unicode file (source buffer already prepared)
        BOM := e"\xFF\xFE"

    CASE S2F_FLAG_UTF8
        // VFP behavior, create a UTF-8 file (source buffer already prepared)
        BOM := e"\xEF\xBB\xBF"

    CASE S2F_FLAG_UNICODE_BE
        // extension to VFP behavior, create a Unicode Big-Endian file (source buffer already prepared)
        BOM := e"\xFE\xFF"

    OTHERWISE
        // if not simply overwrite, the file will be treated as a Unicode text file

        IF _AND(nFlags , S2F_FLAG_UNICODE_TEXT) != 0

            VFPBehavior := .F.
            Additive    := _AND(nFlags , S2F_FLAG_APPEND) != 0

            // set the Unicode encoding
            SWITCH _AND(nFlags,S2F_FLAG_UNICODE_FORMATS)
            CASE S2F_FLAG_UNICODE_LE
                UnicodeEncoding := System.Text.Encoding.Unicode

            CASE S2F_FLAG_UTF8
                UnicodeEncoding := System.Text.Encoding.UTF8

            CASE S2F_FLAG_UNICODE_BE
                UnicodeEncoding := System.Text.Encoding.BigEndianUnicode

            OTHERWISE
                // error if Unicode encoding not properly set
                THROW ArgumentException{"Incorrect Encoding Parameter",nameof(nFlags)}

            END SWITCH
        ELSE
            THROW ArgumentException{"Incorrect Parameter",nameof(nFlags)}
        ENDIF
    END SWITCH

    //* append mode?
    IF Additive

        IF VFPBehavior

            // VFP appends the buffer as it is and creates the file when it does not exist.
            // The bytes are the same ones FWrite() would produce for the string.
            Result := (DWORD) FileHelpers.WriteBytes(String2Bytes(cExpression), cFileName, S2F_FLAG_APPEND)

        ELSE
            // in non-VFP behavior, just append the Unicode string to an existing file
            TRY
                File.AppendAllText(cFileName, cExpression, UnicodeEncoding)
            CATCH
                THROW
            END TRY

            Result := (DWORD) cExpression:Length

        ENDIF

    ELSE

        // TODO: check on SET("Safety")

        // create a new file
        IF VFPBehavior

            // get an handle for a new file
            FHandle := XSharp.Core.Functions.FCreate(cFileName)
            IF FHandle != F_ERROR
                // start with the BOM of the file
                IF !String.IsNullOrEmpty(BOM)
                    Result := XSharp.Core.Functions.FWrite(FHandle, BOM, (DWORD) BOM:Length)
                ENDIF
                // try to write the contents from the buffer
                IF FError() == 0
                    Result += XSharp.Core.Functions.FWrite(FHandle, cExpression, (DWORD) cExpression:Length)
                ENDIF
                // and close the file
                IF FError() == 0
                    XSharp.Core.Functions.FClose(FHandle)
                    IF FError() != 0
                        THROW FException()
                    ENDIF
                    // if an error occurred...
                ELSE
                    IOError := FException()
                    XSharp.Core.Functions.FClose(FHandle)     // ... try to not leave the handle open, in any case
                    THROW IOError
                ENDIF
            ELSE
                THROW FException()
            ENDIF

        ELSE

            // write the Unicode string to a text file
            TRY
                File.WriteAllText(cFileName, cExpression, UnicodeEncoding)
            CATCH
                THROW
            END TRY
            Result := (DWORD) cExpression:Length
        ENDIF

    ENDIF

    // return the length of bytes / characters
    RETURN (INT) Result

END FUNCTION

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/filetostr/*" />
/// <summary>Runtime support for the VFP commands ERASE and DELETE FILE.</summary>
/// <param name="cFile">The name of the file to delete. It may contain the wildcards * and ?.</param>
/// <param name="uRecycle">.T. or the string "RECYCLE" moves the files to the Recycle Bin instead of deleting them.
/// .F., NIL or another string (such as "NORECYCLE" or "") deletes them.</param>
/// <returns>.T. when all files were deleted or moved.</returns>
/// <exclude />
FUNCTION __VFPErase(cFile AS STRING, uRecycle AS USUAL) AS LOGIC
    LOCAL lRecycle := FALSE AS LOGIC
    IF IsLogic(uRecycle)
        lRecycle := uRecycle
    ELSEIF IsString(uRecycle)
        lRecycle := AllTrim(Upper(uRecycle)) == "RECYCLE"
    ENDIF
    cFile := AllTrim(cFile)
    IF cFile:IndexOfAny(<CHAR>{c'*', c'?'}) >= 0
        LOCAL cFolder := System.IO.Path.GetDirectoryName(cFile) AS STRING
        IF String.IsNullOrEmpty(cFolder)
            cFolder := System.IO.Directory.GetCurrentDirectory()
        ENDIF
        LOCAL lOk := TRUE AS LOGIC
        FOREACH VAR cName IN System.IO.Directory.GetFiles(cFolder, System.IO.Path.GetFileName(cFile))
            lOk := __VFPErase(cName, lRecycle) .AND. lOk
        NEXT
        RETURN lOk
    ENDIF
    IF lRecycle .AND. System.IO.File.Exists(cFile)
        RETURN XSharp.VFP.Win32.SendToRecycleBin(System.IO.Path.GetFullPath(cFile))
    ENDIF
    RETURN FErase(cFile)

[FoxProFunction("FILETOSTR", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION FileToStr (cFileName AS STRING) AS STRING
    RETURN FileToStr(cFileName, 0)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/filetostr/*" />
FUNCTION FileToStr (cFileName AS STRING, Flags AS INT) AS STRING
    LOCAL FHandle AS IntPtr
    LOCAL StrLen AS DWORD
    LOCAL Result := "" AS STRING
    LOCAL IOError AS Exception

    IF _AND(Flags, S2F_FLAG_UNICODE_TEXT) == 0      // VFP behavior, read file as binary, even if it is a Unicode text

        IF File(cFileName)
            cFileName := FPathName()
        ENDIF
        FHandle := XSharp.Core.Functions.FOpen(cFileName, FO_READ + FO_SHARED)
        IF FHandle != F_ERROR
            // success opening the file, get its size...
            StrLen := (DWORD) XSharp.Core.Functions.FSize(FHandle)
            IF StrLen > 0
                // ...and allocate a buffer for it
                Result := Space(StrLen)
                IF XSharp.Core.Functions.FRead(FHandle, REF Result, StrLen) != StrLen
                    Result := ""
                ENDIF
            ELSE
                Result := ""
            ENDIF
            // any IO error will throw an exception
            IF FError() != 0
                IOError := FException()
                XSharp.Core.Functions.FClose(FHandle)
                THROW IOError
            ELSE
                XSharp.Core.Functions.FClose(FHandle)
            ENDIF
        ELSE
            THROW FException()
        ENDIF

    ELSE

        // for a Unicode text file, just read it into a string
        TRY
            Result := File.ReadAllText(cFileName)     // read a text file
        CATCH
            THROW
        END TRY

    ENDIF

    // return the contents of the file
    RETURN Result

END FUNCTION

/// <include file="VFPDocs.xml" path="Runtimefunctions/defaultext/*" />
[FoxProFunction("DEFAULTEXT", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION DefaultExt( cFileName AS STRING, cDefault  AS STRING) AS STRING
    var ext := Path.GetExtension(cFileName)
    if ext == "" .and. ! cFileName:EndsWith(".")
        cFileName := Path.ChangeExtension(cFileName, cDefault)
    endif
    return cFileName


/// <include file="VFPDocs.xml" path="Runtimefunctions/drivetype/*" />
[FoxProFunction("DRIVETYPE", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION DriveType( cDrive as string) as DWORD
    RETURN Win32.GetDriveType(cDrive)


/// <include file="VFPDocs.xml" path="Runtimefunctions/fullpath/*" />
[FoxProFunction("FULLPATH", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION FullPath( cFileName1 as string, cFileName2 := "" as STRING) AS STRING
    IF File(cFileName1)
        RETURN FPathName()
    ENDIF
    cFileName1 := Path.Combine(Environment.CurrentDirectory, cFileName1)
    // todo: when cFileName2 is not empty, then the relative path must be calculated
    // unfortunately System.UI.Path.RelativePath() does not exist in the .Net Framework
//     if File(cFileName2)
//         cFileName2 := FPathName()
//     Endif
//     var cFilePath := Path.GetDirectoryName(cFileName2)
//     RETURN Path.GetRelativePath(cFileName1, cFilePath)
    RETURN cFileName1

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/fname/*" />
[FoxProFunction("FNAME", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Medium, "X# Extension")];
FUNCTION FName(cFileName AS STRING) AS STRING
    IF XSharp.Core.Functions.File(cFileName)
        RETURN System.IO.Path.GetFileName(XSharp.Core.Functions.FPathName())
    ENDIF

    RETURN ""

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/fattrib/*" />
[FoxProFunction("FATTRIB", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Medium, "X# Extension")];
FUNCTION FAttrib(cFileName AS STRING) AS DWORD
    IF XSharp.Core.Functions.File(cFileName)
        VAR cFullPath := XSharp.Core.Functions.FPathName()
        VAR info := System.IO.FileInfo{cFullPath}
        RETURN (DWORD) info:Attributes
    ENDIF

    RETURN 0

/// <include file="VFPDocs.xml" path="Runtimefunctions/displaypath/*" />
[FoxProFunction("DISPLAYPATH", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION DisplayPath( cFileName AS STRING, nMaxLength AS INT) AS STRING
    IF nMaxLength < 10 .OR. nMaxLength > 256
        THROW Error.ArgumentError(__FUNCTION__, NAMEOF(nMaxLength), __VfpStr(VFPErrors.VFP_INVALID_PARAMETER, NAMEOF(nMaxLength)), 2)
    ENDIF

    IF String.IsNullOrEmpty(cFileName)
        RETURN ""
    ENDIF

    cFileName := cFileName:ToLower()
    IF cFileName:Length <= nMaxLength
        RETURN cFileName
    ENDIF

    VAR cFile := System.IO.Path.GetFileName(cFileName)
    VAR cFullDir := System.IO.Path.GetDirectoryName(cFileName)
    VAR cRoot := System.IO.Path.GetPathRoot(cFileName)
    VAR cBaseFixed := cRoot + "..." + System.IO.Path.DirectorySeparatorChar:ToString() + cFile

    IF cBaseFixed:Length > nMaxLength
        RETURN cBaseFixed:Substring(0, nMaxLength)
    ENDIF

    VAR cFoldersOnly := ""
    IF cFullDir:StartsWith(cRoot)
        cFoldersOnly := cFullDir:Substring(cRoot:Length)
    ELSE
        cFoldersOnly := cFullDir
    ENDIF

    VAR aParts := cFoldersOnly:Split(<CHAR>{System.IO.Path.DirectorySeparatorChar}, StringSplitOptions.RemoveEmptyEntries)
    VAR cFoldersToDisplay := ""

    FOR VAR i := aParts:Length DOWNTO 1
        VAR cNextFolder := aParts[i] + System.IO.Path.DirectorySeparatorChar:ToString()
        IF (cRoot + "..." + System.IO.Path.DirectorySeparatorChar:ToString() + cNextFolder + cFoldersToDisplay + cFile):Length <= nMaxLength
            cFoldersToDisplay := cNextFolder + cFoldersToDisplay
        ELSE
            EXIT
        ENDIF
    NEXT

    RETURN cRoot + "..." + System.IO.Path.DirectorySeparatorChar:ToString() + cFoldersToDisplay + cFile


INTERNAL STATIC CLASS FileHelpers

    // Writes a prepared buffer to a file and returns the number of bytes written,
    // which is what VFP does with a Blob: the bytes go to disk as they are. The
    // flags work like they do for a string, except for the Unicode text extension,
    // which does not apply because a binary is already the buffer.
    INTERNAL STATIC METHOD WriteBytes(aBytes AS BYTE[], cFileName AS STRING, nFlags AS INT) AS INT
        LOCAL aBom := NULL AS BYTE[]
        LOCAL oMode := FileMode.Create AS FileMode
        LOCAL Result := 0 AS INT

        SWITCH nFlags
        CASE S2F_FLAG_OVERWRITE
            oMode := FileMode.Create

        CASE S2F_FLAG_APPEND
            oMode := FileMode.Append

        CASE S2F_FLAG_UNICODE_LE
            aBom := <BYTE>{0xFF, 0xFE}

        CASE S2F_FLAG_UTF8
            aBom := <BYTE>{0xEF, 0xBB, 0xBF}

        CASE S2F_FLAG_UNICODE_BE
            aBom := <BYTE>{0xFE, 0xFF}

        OTHERWISE
            THROW ArgumentException{"Incorrect Parameter", nameof(nFlags)}

        END SWITCH

        USING VAR oStream := FileStream{cFileName, oMode, FileAccess.Write, FileShare.Read}
        IF aBom != NULL
            oStream:Write(aBom, 0, aBom:Length)
            Result += aBom:Length
        ENDIF
        oStream:Write(aBytes, 0, aBytes:Length)
        Result += aBytes:Length

        RETURN Result
    END METHOD

END CLASS
