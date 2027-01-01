//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

// String Functions


USING System
USING System.Collections.Generic
USING System.Text
USING System.IO
USING System.Globalization
USING System.Text.RegularExpressions

INTERNAL STATIC CLASS PathHelpers
    INTERNAL STATIC PROPERTY PathChar AS STRING AUTO
    STATIC CONSTRUCTOR()
        PathChar := Path.DirectorySeparatorChar:ToString()

    // The full name of a folder without the last separator, to compare two
    // folders of SET PATH that may be written in a different way
    INTERNAL STATIC METHOD FullFolderName(cFolder AS STRING) AS STRING
        cFolder := cFolder:Trim()
        TRY
            cFolder := Path.GetFullPath(cFolder)
        CATCH
            // not a valid folder name, compare it as it was written
            NOP
        END TRY
        RETURN cFolder:TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar)
END CLASS


/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/addbs/*" />
/// <seealso cref='DefaultExt' />
/// <seealso cref='JustDrive' />
/// <seealso cref='JustExt' />
/// <seealso cref='JustFName' />
/// <seealso cref='JustPath' />
/// <seealso cref='JustStem' />
[FoxProFunction("ADDBS", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION AddBs (cPath AS STRING) AS STRING
    IF String.IsNullOrEmpty(cPath)
        RETURN ""
    ENDIF
    cPath := cPath:TrimEnd()
    IF ! cPath:EndsWith(PathHelpers.PathChar)
        cPath += PathHelpers.PathChar
    ENDIF
    RETURN cPath


/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/forceext/*" />
[FoxProFunction("FORCEEXT", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION ForceExt( cFileName AS STRING, cExtension AS STRING) AS STRING
    IF String.IsNullOrEmpty(cFileName)
        RETURN ""
    ENDIF
    VAR result := Path.ChangeExtension(cFileName,cExtension)
    RETURN result

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/forceext/*" />
FUNCTION ForceExt( cFileName AS STRING, cExtension AS STRING, tlOptAsVfp9 AS LOGIC) AS STRING
    //-- current take on matters is that the Dotnet-Version should be Default behaviour
    //-- as vfp9 version behaviour in edge cases could be seen as erroneous
    //-- work in progress and not tested, as existing code should only call 2-parameter overload should be safe
    IF tlOptAsVfp9 == .f.
        RETURN ForceExt( cFileName, cExtension)
    ENDIF
    cFileName := JustFName(cFileName)
    IF cFileName:EndsWith(".")
        //-- if filename ends with dot, cut that
        //-- but only rightmost one, ending in several dots cuts still only 1
        cFileName := cFileName:Substring(0 , cFileName:Length-1)
    ENDIF
    IF cExtension:StartsWith(".")
        cExtension := cExtension:Substring(1)
    ENDIF
    LOCAL cResult AS STRING
    IF Min(cFileName:Length, cExtension:Length)>0
        cResult := cFileName + "." + cExtension
    ELSE
        cResult := ""
    ENDIF
    RETURN cResult

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/forcepath/*" />
[FoxProFunction("FORCEPATH", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION ForcePath( cFileName AS STRING, cPath AS STRING) AS STRING
    //-- check if path needs also check...
    IF String.IsNullOrEmpty(cFileName)
        RETURN ""
    ENDIF
    VAR cReturn := AddBs(cPath) + JustFName(cFileName)
    RETURN cReturn



/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/justdrive/*" />
/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/justcommon/*" />
[FoxProFunction("JUSTDRIVE", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION JustDrive(cPath AS STRING) AS STRING
    IF String.IsNullOrEmpty(cPath)
        RETURN ""
    ENDIF
    VAR result := System.IO.Directory.GetDirectoryRoot(cPath)
    result := result:Replace(PathHelpers.PathChar,"")
    RETURN result


/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/justext/*" />
/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/justcommon/*" />
[FoxProFunction("JUSTEXT", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION JustExt(cPath AS STRING) AS STRING
    //-- Default for new parameter  lOptWithLeadingDot ist .f.
    //-- As returning all extensions with leading dot could lead to breaking changes
    RETURN JustExt(cPath, .f.)


/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/justdrive/*" />
/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/justcommon/*" />
FUNCTION JustExt(cPath AS STRING, lOptWithLeadingDot AS LOGIC) AS STRING
    IF String.IsNullOrEmpty(cPath)
        RETURN ""
    ENDIF
    VAR result := Path.GetExtension(cPath)
    IF lOptWithLeadingDot == .f. .AND. result:StartsWith(".")
        result := result:Substring(1)
    ENDIF
    RETURN result


/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/justfname/*" />
/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/justcommon/*" />
[FoxProFunction("JUSTFNAME", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION JustFName(cPath AS STRING) AS STRING
    IF String.IsNullOrEmpty(cPath)
        RETURN ""
    ENDIF
    VAR result := Path.GetFileName(cPath)
    RETURN result


/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/justpath/*" />
/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/justcommon/*" />
[FoxProFunction("JUSTPATH", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION JustPath(cPath AS STRING) AS STRING
    IF String.IsNullOrEmpty(cPath)
        RETURN ""
    ENDIF
    LOCAL result := cPath AS STRING
    LOCAL nPos := result:LastIndexOf(PathHelpers.PathChar) AS LONG
    IF  nPos >= 0
        result := result:Substring(0, nPos )
    ENDIF
    RETURN result


/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/juststem/*" />
/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/justcommon/*" />
[FoxProFunction("JUSTSTEM", FoxFunctionCategory.FileAndIO, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION JustStem(cPath AS STRING) AS STRING
    IF String.IsNullOrEmpty(cPath)
        RETURN ""
    ENDIF
    VAR result := Path.GetFileNameWithoutExtension(cPath)
    RETURN result

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/leftc/*" />
[FoxProFunction("LEFTC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION LeftC( cExpression AS STRING, nExpression AS DWORD) AS STRING
    RETURN Left(cExpression, nExpression)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/lenc/*" />
[FoxProFunction("LENC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION LenC( cExpression AS STRING ) AS DWORD
    RETURN SLen(cExpression)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/likec/*" />
[FoxProFunction("LIKEC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION LikeC( cExpression1, cExpression2) AS LOGIC CLIPPER
    RETURN Like(cExpression1, cExpression2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/rightc/*" />
[FoxProFunction("RIGHTC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION RightC( cExpression AS STRING, nCharacters AS DWORD) AS STRING
    RETURN Right(cExpression, nCharacters)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/stuffc/*" />
[FoxProFunction("STUFFC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION StuffC( cExpression, nStartReplacement, nCharactersReplaced, cReplacement) AS STRING CLIPPER
    RETURN Stuff(cExpression, nStartReplacement, nCharactersReplaced, cReplacement)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/substrc/*" />
[FoxProFunction("SUBSTRC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION SubStrC(cExpression, nStartPosition , nCharactersReturned ) AS STRING CLIPPER
    RETURN SubStr(cExpression, nStartPosition, nCharactersReturned)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/ratc/*" />
[FoxProFunction("RATC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION RAtC(cSearchExpression AS STRING , cExpressionSearched AS STRING , dwOccurrence := 1 AS DWORD ) AS DWORD
    RETURN RAt(cSearchExpression , cExpressionSearched , dwOccurrence )


/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/rat/*" />
[FoxProFunction("RAT", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION RAt(cSearchExpression AS STRING , cExpressionSearched AS STRING , dwOccurrence := 1 AS DWORD ) AS DWORD
    LOCAL dwPosition, dwOccurred AS DWORD
    LOCAL i , iPosition  AS INT
    dwOccurred := 0
    dwPosition := 0
    IF ! String.IsNullOrEmpty(cExpressionSearched) .AND. ! String.IsNullOrEmpty(cSearchExpression)

        iPosition := cExpressionSearched:Length

        FOR i := 1 UPTO dwOccurrence

            IF ( iPosition := cExpressionSearched:LastIndexOf(cSearchExpression,iPosition,StringComparison.Ordinal) ) == -1
                EXIT
            ENDIF

            dwOccurred++


            IF dwOccurred == dwOccurrence
                // Assign the found position before leaving the loop.
                dwPosition := (DWORD) (iPosition + 1)
                EXIT
            ENDIF

            //  Doing always a
            //
            //  iPosition--
            //
            //	, like the c# sources do, is not correct.
            //  That's only necessary if the len of the search string
            //  is 1.

            IF cSearchExpression:Length == 1 .AND. --iPosition < 0

                // something like:
                //
                // RAt("a","abracadabra", 12 )
                //
                // ends up here. If you do not check the iPosition value
                // the next search loop would cause a exception.
                //

                EXIT
            ENDIF
        NEXT
    ENDIF
    RETURN dwPosition

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/chrtranc/*" />
[FoxProFunction("CHRTRANC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION ChrTranC( cSearchIn AS STRING , cSearchFor AS STRING, cReplaceWith  AS STRING ) AS STRING
    RETURN ChrTran( cSearchIn , cSearchFor , cReplaceWith )

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/chrtran/*" />
[FoxProFunction("CHRTRAN", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION ChrTran( cSearchIn AS STRING , cSearchFor AS STRING, cReplaceWith  AS STRING ) AS STRING
    LOCAL cRetVal ,cReplaceChar AS STRING
    LOCAL i AS INT
    cRetVal := ""

    IF  cSearchIn != NULL  .AND. cSearchFor != NULL .AND. cReplaceWith != NULL

        cRetVal := cSearchIn


        FOR i := 1 UPTO cSearchFor:Length

            IF cReplaceWith:Length <= i-1
                cReplaceChar := ""
            ELSE
                cReplaceChar := cReplaceWith[i-1]:ToString()
            ENDIF

            cRetVal := cRetVal:Replace(cSearchFor[i-1]:ToString(), cReplaceChar )
            //	    cRetVal := StrTran(cRetVal , cSearchFor[i-1]:ToString(), cReplaceChar , , SLen ( cRetVal ) )

        NEXT

    ENDIF

    RETURN cRetVal

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/at/*" />
[FoxProFunction("AT", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION At(cSearchExpression AS STRING, cExpressionSearched AS STRING, dwOccurrence := 1 AS DWORD) AS DWORD
    LOCAL position := 0 AS DWORD
    IF ( cExpressionSearched != NULL .AND. cSearchExpression != NULL )
        IF cExpressionSearched:Length != 0 .AND. cSearchExpression:Length != 0
            DO WHILE dwOccurrence  > 0
                IF ( position := (DWORD) ( cExpressionSearched:IndexOf(cSearchExpression, (INT) position,StringComparison.Ordinal) + 1 ) ) == 0
                    EXIT
                ENDIF
                dwOccurrence -= 1
            ENDDO
        END IF
    ENDIF
    RETURN position

/// <inheritdoc cref="At" />
/// <remarks>This is an alias for the At() function. X# works with unicode and the difference
/// between single byte and multi byte characters does not exist in Unicode</remarks>
[FoxProFunction("AT_C", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION At_C(cSearchExpression AS STRING, cExpressionSearched AS STRING, dwOccurrence := 1 AS DWORD) AS DWORD
    RETURN At(cSearchExpression, cExpressionSearched, dwOccurrence)


/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/atc/*" />
[FoxProFunction("ATC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION AtC(cSearchExpression AS STRING, cExpressionSearched AS STRING, dwOccurrence := 1 AS DWORD) AS DWORD
    LOCAL position := 0 AS DWORD
    IF ( cExpressionSearched != NULL .AND. cSearchExpression != NULL )
        IF cExpressionSearched:Length != 0 .AND. cSearchExpression:Length != 0
            DO WHILE dwOccurrence  > 0
                IF ( position := (DWORD) ( cExpressionSearched:IndexOf(cSearchExpression, (INT) position,StringComparison.OrdinalIgnoreCase) + 1) ) == 0
                    EXIT
                ENDIF
                dwOccurrence -= 1
            ENDDO
        END IF
    ENDIF
    RETURN position

/// <inheritdoc cref="AtC" />
/// <remarks>This is an alias for the AtC() function. X# works with unicode and the difference
/// between single byte and multi byte characters does not exist in Unicode</remarks>
[FoxProFunction("ATCC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION AtCC(cSearchExpression AS STRING, cExpressionSearched AS STRING, dwOccurrence := 1 AS DWORD) AS DWORD
    RETURN AtC(cSearchExpression, cExpressionSearched, dwOccurrence)

/// <inheritdoc cref="M:XSharp.Core.Functions.AllTrim(System.String)" />
/// <param name="Expression">Specifies an expression to remove leading and trailing spaces or 0 bytes from</param>
/// <param name="Flags">Specifies if trimming is case-sensitive when one or more parse characters
/// (cParseChar, cParseChar2, etc.) are included. Trimming is case-sensitive if nFlags is zero or is omitted.
/// Trimming is case-insensitive if nFlags = 1.</param>
/// <param name="TrimChars">Specifies one or more character strings that are trimmed from the beginning of cExpression.
/// If cParseChar isn't included, then leading spaces or 0 bytes are removed from Expression. </param>
[FoxProFunction("ALLTRIM", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION AllTrim(Expression AS STRING, Flags AS INT, TrimChars PARAMS STRING[]) AS STRING STRICT
    RETURN Trim_helper(.T., .T., Expression, Flags, TrimChars)

/// <inheritdoc cref="M:XSharp.Core.Functions.LTrim(System.String)" />
/// <param name="Expression">Specifies an expression to remove leading spaces or 0 bytes from, respectively</param>
/// <param name="TrimChars">Specifies one or more character strings that are trimmed from the beginning of cExpression.
/// If cParseChar isn't included, then leading spaces or 0 bytes are removed from Expression. </param>
[FoxProFunction("LTRIM", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION LTrim(Expression AS STRING, Flags AS INT, TrimChars PARAMS STRING[]) AS STRING STRICT
    RETURN Trim_helper(.T., .F., Expression, Flags, TrimChars)

/// <inheritdoc cref="M:XSharp.Core.Functions.RTrim(System.String)" />
/// <param name="Expression">Specifies an expression to remove leading spaces or 0 bytes from, respectively</param>
/// <param name="TrimChars">Specifies one or more character strings that are trimmed from the beginning of cExpression.
/// If cParseChar isn't included, then leading spaces or 0 bytes are removed from Expression. </param>
[FoxProFunction("RTRIM", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION RTrim(Expression AS STRING, Flags AS INT, TrimChars PARAMS STRING[]) AS STRING STRICT
    RETURN Trim_helper(.F., .T., Expression, Flags, TrimChars)

/// <inheritdoc cref="M:XSharp.Core.Functions.Trim(System.String)" />
/// <param name="Expression">Specifies an expression to remove trailing spaces or 0 bytes from</param>
/// <param name="Flags">Specifies if trimming is case-sensitive when one or more parse characters
/// (cParseChar, cParseChar2,
/// are included. Trimming is case-sensitive if nFlags is zero or is omitted.
/// Trimming is case-insensitive if nFlags = 1.</param>
/// <param name="TrimChars">Specifies one or more character strings that are trimmed from the beginning of cExpression.
/// If cParseChar isn't included, then leading spaces or 0 bytes are removed from Expression. </param>
[FoxProFunction("TRIM", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION Trim(Expression AS STRING, Flags AS INT, TrimChars PARAMS STRING[]) AS STRING STRICT
    RETURN Trim_helper(.F., .T., Expression, Flags, TrimChars)

STATIC FUNCTION Trim_helper(TrimLeft AS Boolean, TrimRight AS Boolean, Expression AS STRING, Flags AS INT, TrimChars PARAMS STRING[]) AS STRING STRICT

    LOCAL parmNdx AS INT
    LOCAL Trimmed  := .T. AS Boolean
    LOCAL LRTrimmed AS INT
    LOCAL comparison := StringComparison.Ordinal AS System.StringComparison
    LOCAL compared AS STRING

    IF Expression = NULL
        RETURN Expression
    END IF

    IF Flags = 1
        comparison := StringComparison.OrdinalIgnoreCase
    END IF

    DO WHILE Trimmed

        Trimmed := .F.

        FOR parmNdx := 1 TO TrimChars:Length

            compared := TrimChars[parmNdx]

            IF TrimLeft
                LRTrimmed := 0

                DO WHILE String.Compare(Expression, LRTrimmed, compared, 0, compared:Length, comparison) = 0
                    LRTrimmed += compared:Length
                END DO
                IF LRTrimmed > 0
                    Expression := Expression:Substring(LRTrimmed)
                    Trimmed := .T.
                END IF
            END IF

            IF TrimRight
                LRTrimmed := Expression:Length - compared:Length

                DO WHILE LRTrimmed >= 0 .AND. String.Compare(Expression, LRTrimmed, compared, 0, compared:Length, comparison) = 0
                    LRTrimmed -= compared:Length
                END DO
                IF LRTrimmed < (Expression:Length - compared:Length)
                    Expression := Expression:Substring(0, LRTrimmed + compared:Length)
                    Trimmed := .T.
                END IF
            END IF

        NEXT

    END DO

    RETURN Expression

END FUNCTION


/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/transform/*" />
[FoxProFunction("TRANSFORM", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION Transform( uValue AS USUAL ) AS STRING
    RETURN AsString(uValue)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/str/*" />
[FoxProFunction("STR", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Str(nNumber, nLength, nDecimals) AS STRING CLIPPER
    IF PCount() < 1 .OR. PCount() > 3
        RETURN ""
    ENDIF
    Default(REF nLength, 10)
    Default(REF nDecimals, 0)
    // Legacy calls check numeric dimensions even when another argument needs RT conversion.
    VAR width := IIF(nLength:IsNumeric, VfpStrFormat.Width(nLength), -1)
    VAR places := IIF(nDecimals:IsNumeric, VfpStrFormat.Places(nDecimals), -1)
    IF width == 0 .AND. nNumber:IsNumeric
        RETURN ""
    ENDIF
    IF !nNumber:IsNumeric .OR. width < 0 .OR. places < 0
        RETURN XSharp.RT.Functions.Str(nNumber, nLength, nDecimals)
    ENDIF
    RETURN VfpStrFormat.Format(nNumber, nLength, nDecimals, width, places)

/// <summary>Formats a number like STR and propagates FoxPro NULL arguments.</summary>
FUNCTION StrNullable(nNumber, nLength, nDecimals) AS USUAL CLIPPER
    IF PCount() < 1 .OR. PCount() > 3
        RETURN ""
    ENDIF
    IF PCount() == 3 .AND. nLength:IsNil
        THROW VfpStringArguments.Failure("Str", NAMEOF(nLength), 2)
    ENDIF
    IF nNumber:IsNull .OR. nLength:IsNull
        RETURN DBNull.Value
    ENDIF
    // VFP checks the width before a NULL decimals argument.
    Default(REF nLength, 10)
    VAR width := VfpStrFormat.Width(nLength)
    IF nDecimals:IsNull
        RETURN DBNull.Value
    ENDIF
    Default(REF nDecimals, 0)
    VAR places := VfpStrFormat.Places(nDecimals)
    IF !nNumber:IsNumeric
        THROW VfpStringArguments.Failure("Str", NAMEOF(nNumber), 1)
    ENDIF
    IF width == 0
        RETURN ""
    ENDIF
    RETURN VfpStrFormat.Format(nNumber, nLength, nDecimals, width, places)

INTERNAL STATIC CLASS VfpStrFormat
    INTERNAL STATIC METHOD Width(nLength IN USUAL) AS INT
        IF !nLength:IsNumeric
            THROW VfpStringArguments.Failure("Str", NAMEOF(nLength), 2)
        ENDIF
        VAR width := (INT)nLength
        IF width < 0 .OR. width > 237
            THROW VfpStringArguments.Failure("Str", NAMEOF(nLength), 2, VfpStringError.InvalidFormat)
        ENDIF
        RETURN width

    INTERNAL STATIC METHOD Places(nDecimals IN USUAL) AS INT
        IF !nDecimals:IsNumeric
            THROW VfpStringArguments.Failure("Str", NAMEOF(nDecimals), 3)
        ENDIF
        VAR places := (INT)nDecimals
        IF places < 0 .OR. places > 18
            THROW VfpStringArguments.Failure("Str", NAMEOF(nDecimals), 3, VfpStringError.InvalidFormat)
        ENDIF
        RETURN places

    INTERNAL STATIC METHOD Format(nNumber IN USUAL, nLength IN USUAL, nDecimals IN USUAL, width AS INT, places AS INT) AS STRING
        VAR result := XSharp.RT.Functions.Str(nNumber, nLength, nDecimals)
        IF places == 0
            IF result:Length == 0 .OR. result[0] != c'*'
                RETURN result:PadLeft(width)
            ENDIF
            IF nNumber:IsLong .AND. (INT)nNumber != Int32.MinValue
                // VFP 9 restarts the integer overflow marker at one asterisk after width six.
                RETURN IIF(result:Length > 6, result:Substring(6), result)
            ENDIF
            RETURN VfpStrFormat.Scientific((REAL8)nNumber, width, 0)
        ENDIF
        VAR point := result:Length - places - 1
        IF point < 1 .OR. result[point] != (CHAR)SetDecimalSep()
            RETURN VfpStrFormat.Narrow((REAL8)nNumber, width, places)
        ENDIF
        RETURN result

    // A clipped RT string has already lost the digits needed for rounding.
    // Retry from the original number, accounting for a carry into the whole part.
    INTERNAL STATIC METHOD Narrow(number AS REAL8, width AS INT, decimals AS INT) AS STRING
        VAR places := decimals
        VAR magnitude := Math.Abs(number)
        DO WHILE TRUE
            VAR format := IIF(places == 0, "0", "0." + String{c'0', places})
            VAR digits := magnitude:ToString(format, CultureInfo.InvariantCulture)
            VAR negative := number < 0 .AND. digits:Trim(c'0', c'.'):Length > 0
            VAR size := digits:Length + IIF(negative, 1, 0)
            IF size > width .AND. places > 0 .AND. digits[0] == c'0'
                digits := digits:Substring(1)
                size--
            ENDIF
            IF size <= width
                IF negative
                    digits := "-" + digits
                ENDIF
                RETURN digits:Replace(c'.', (CHAR)SetDecimalSep()):PadLeft(width)
            ENDIF
            IF places == 0
                EXIT
            ENDIF
            places := Math.Max(0, places - (size - width))
        ENDDO
        RETURN Scientific(number, width, decimals)

    INTERNAL STATIC METHOD Scientific(number AS REAL8, width AS INT, decimals AS INT) AS STRING
        // Round at the requested precision plus three guard digits before truncating the mantissa.
        VAR magnitude := Math.Abs(number)
        IF magnitude < 1E15
            magnitude := (REAL8)Math.Round((System.Decimal)magnitude, decimals + 3, MidpointRounding.AwayFromZero)
        ENDIF
        // VFP reserves one position for the sign.
        VAR scientific := magnitude:ToString("E15", CultureInfo.InvariantCulture)
        VAR exponent := scientific:IndexOf(c'E')
        IF exponent > 0
            VAR suffix := "E+" + scientific:Substring(exponent+2):TrimStart(c'0')
            VAR length := width - suffix:Length - 1
            IF length >= 2 .AND. length <= exponent
                RETURN IIF(number < 0, "-", " ") + scientific:Substring(0, length):Replace(c'.', (CHAR)SetDecimalSep()) + suffix
            ENDIF
        ENDIF
        RETURN String{c'*', width}
END CLASS

/// <include file="VfpDocs.xml" path="Runtimefunctions/strextract/*" />
[FoxProFunction("STREXTRACT", FoxFunctionCategory.StringAndCharacter, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION StrExtract(cSearchExpression as string, cBeginDelim as string, cEndDelim := "" as string, nOccurrence := 1 as int, nFlag := 0 as int) AS STRING
    if String.IsNullOrEmpty(cSearchExpression) || String.IsNullOrEmpty(cBeginDelim)
        return ""
    endif

    // Flag breakdown:
    // Bit 0 (1): Case insensitive search
    // Bit 1 (2): End delimiter not required (if not found, return rest of string)
    // Bit 2 (4): Include delimiters in result

    local lCaseInsensitive as logic
    local lNoEndDelim as logic
    local lIncludeDelims as logic

    lCaseInsensitive := (logic)((nFlag & 1) != 0)
    lNoEndDelim := (logic)((nFlag & 2) != 0)
    lIncludeDelims := (logic)((nFlag & 4) != 0)

    local compareType as StringComparison
    if lCaseInsensitive
        compareType := StringComparison.OrdinalIgnoreCase
    else
        compareType := StringComparison.Ordinal
    endif

    local nStart := 0 as int
    local i as int

    for i := 1 to nOccurrence
        var nAt := cSearchExpression:IndexOf(cBeginDelim, nStart, compareType)

        if nAt == -1
            return ""
        endif

        if lIncludeDelims .and. (i == nOccurrence)
            nStart := nAt
        else
            nStart := nAt + cBeginDelim:Length
        endif
    next

    local nSearchEndFrom as int
    if lIncludeDelims
        nSearchEndFrom := nStart + cBeginDelim:Length
    else
        nSearchEndFrom := nStart
    endif

    if String.IsNullOrEmpty(cEndDelim)
        return cSearchExpression:Substring(nStart)
    else
        var nAtEnd := cSearchExpression:IndexOf(cEndDelim, nSearchEndFrom, compareType)

        if nAtEnd == -1
            if lNoEndDelim
                return cSearchExpression:Substring(nStart)
            else
                return ""
            endif
        else
            local nLen as int
            nLen := nAtEnd - nStart

            if lIncludeDelims
                nLen += cEndDelim:Length
            endif

            return cSearchExpression:Substring(nStart, nLen)
        endif
    endif

END FUNCTION

/// <include file="VfpDocs.xml" path="Runtimefunctions/difference/*" />
[FoxProFunction("DIFFERENCE", FoxFunctionCategory.StringAndCharacter, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION Difference( cExpression1 as string, cExpression2 as string) as int
    if String.IsNullOrEmpty(cExpression1) || String.IsNullOrEmpty(cExpression2)
        return 0
    endif

    local cS1 := SoundEx(cExpression1) as string
    local cS2 := SoundEx(cExpression2) as string

    local nDiff := 0 as int

    // We use a 0-3 loop because strings are 0-based in .NET
    for var i := 0 to 3
        if cS1[i] == cS2[i]
            nDiff += 1
        endif
    next

    return nDiff
END FUNCTION

/// <include file="VfpDocs.xml" path="Runtimefunctions/strconv/*" />
[FoxProFunction("STRCONV", FoxFunctionCategory.StringAndCharacter, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION StrConv(cExpression AS USUAL, nConversionSetting AS INT, nRegionalIdentifier := 0 AS INT, nRegionalIDType := 0 AS INT) AS USUAL

    local nCP := XSharp.RuntimeState.WinCodePage as int
    if nCP == 0; nCP := 1252; endif

    // working variables
    local encDefault := Encoding.GetEncoding(nCP) as Encoding
    local encUTF8 := Encoding.UTF8 as Encoding
    local encUnicode := Encoding.Unicode as Encoding
    local encTarget as Encoding

    // validate & normalize parameters
    local bytesInput as binary
    local strInput as string
    local isBinaryInput as logic

    // Unpack usual input
    if IsString(cExpression)
        strInput := (STRING)cExpression
        isBinaryInput := false
        bytesInput := encDefault:GetBytes(strInput)
    elseif IsBinary(cExpression)
        bytesInput := (BINARY)cExpression
        isBinaryInput := true
        strInput := encDefault:GetString(bytesInput)
    else
        throw Error.ArgumentError(__FUNCTION__, nameof(cExpression), "Expects String or Binary", 1)
    endif

    local uResult as usual

    try
        switch nConversionSetting

        // 1. Single-byte to Double-byte (DBCS)
        case STRCNV_SB_DBCS
            if nRegionalIDType == STRCNV_ID_LCID
                encTarget := StrConvHelpers.GetEncoding(nRegionalIdentifier, STRCNV_ID_LCID)
                uResult := encDefault:GetString(Encoding.Convert(encDefault, encTarget, bytesInput))
            else
                throw Error.ArgumentError(__FUNCTION__, nameof(nRegionalIDType), "Must be LCID for this conversion", 4)
            endif

        // 2. Double-byte to Single-byte
        case STRCNV_DBCS_SB
            if nRegionalIDType == STRCNV_ID_LCID
                encTarget := StrConvHelpers.GetEncoding(nRegionalIdentifier, STRCNV_ID_LCID)
                uResult := (BINARY) Encoding.Convert(encDefault, encTarget, bytesInput)
            else
                throw Error.ArgumentError(__FUNCTION__, nameof(nRegionalIDType), "Must be LCID for this conversion", 4)
            endif

        // 5. DBCS to Unicode
        case STRCNV_DBCS_UNI
            encTarget := StrConvHelpers.GetEncoding(nRegionalIdentifier, nRegionalIDType)
            if isBinaryInput
                // X#: the bytes, in the given code page, become text
                uResult := encUnicode:GetString(Encoding.Convert(encTarget, encUnicode, bytesInput))
            else
                // As in VFP: a string of the UTF-16 bytes of the text, one character per byte (the representation of
                // VFP byte strings, as FILETOSTR() and DLL calls use), e.g. for a Unicode Windows function
                local text := IIF(nRegionalIdentifier == 0, strInput, encTarget:GetString(bytesInput)) as string
                uResult := encDefault:GetString(encUnicode:GetBytes(text))
            endif

        // 6. Unicode to DBCS
        case STRCNV_UNI_DBCS
            // As in VFP: the argument holds UTF-16 bytes (a string with one character per byte, or a binary), the
            // result is the text. Without a code page, all characters are kept (STRCONV(STRCONV(x,5),6) == x);
            // with one, the text is converted to that code page, as in VFP
            if nRegionalIdentifier == 0
                uResult := encUnicode:GetString(bytesInput, 0, bytesInput:Length - bytesInput:Length % 2)
            else
                encTarget := StrConvHelpers.GetEncoding(nRegionalIdentifier, nRegionalIDType)
                uResult := encDefault:GetString(Encoding.Convert(encUnicode, encTarget, bytesInput))
            endif

        // 7. Lowercase
        case STRCNV_LOWER
            var culture := StrConvHelpers.GetCulture(nRegionalIdentifier)
            if isBinaryInput
                uResult := (BINARY) encDefault:GetBytes(encDefault:GetString(bytesInput):ToLower(culture))
            else
                uResult := strInput:ToLower(culture)
            endif

        // 8. Uppercase
        case STRCNV_UPPER
            var culture := StrConvHelpers.GetCulture(nRegionalIdentifier)
            if isBinaryInput
                uResult := (BINARY) encDefault:GetBytes(encDefault:GetString(bytesInput):ToUpper(culture))
            else
                uResult := strInput:ToUpper(culture)
            endif

        // 9. DBCS to UTF8
        case STRCNV_DBCS_UTF8
            encTarget := StrConvHelpers.GetEncoding(nRegionalIdentifier, nRegionalIDType)
            uResult := (BINARY) Encoding.Convert(encTarget, encUTF8, bytesInput)

        // 10. Unicode to UTF8
        case STRCNV_UNI_UTF8
            uResult := (BINARY) Encoding.Convert(encUnicode, encUTF8, encUnicode:GetBytes(strInput))

        // 11. UTF8 to DBCS
        case STRCNV_UTF8_DBCS
            encTarget := StrConvHelpers.GetEncoding(nRegionalIdentifier, nRegionalIDType)
            uResult := encDefault:GetString(Encoding.Convert(encUTF8, encTarget, bytesInput))

        // 12. UTF8 to Unicode
        case STRCNV_UTF8_UNI
            uResult := encUnicode:GetString(Encoding.Convert(encUTF8, encUnicode, bytesInput))

        // 13. Base64 Encode
        case STRCNV_SB_BASE64
            uResult := Convert.ToBase64String(bytesInput)

        // 14. Base64 Decode
        case STRCNV_BASE64_SB
            uResult := (BINARY) Convert.FromBase64String(strInput)

        // 15. Hex Encode
        case STRCNV_SB_HEX
            uResult := BitConverter.ToString(bytesInput):Replace("-","")

        // 16. Hex Decode
        case STRCNV_HEX_SB
            local nLen := strInput:Length as int
            local hexBytes := BYTE[]{nLen / 2} as byte[]
            for var i := 0 to nLen - 1 step 2
                var bVal := Convert.ToByte(strInput:Substring(i, 2), 16)
                hexBytes:SetValue(bVal, i / 2)
            next
            uResult := (BINARY) hexBytes

        // X# Extensions
        case STRCNV_UNI_SB
            uResult := (BINARY) encUnicode:GetBytes(strInput)

        case STRCNV_UNIBE_SB
            uResult := (BINARY) Encoding.BigEndianUnicode:GetBytes(strInput)
        otherwise
            throw NotImplementedException{"Conversion setting " + nConversionSetting:ToString() + " not implemented."}
        end switch
    catch ex as Exception
        throw Error.ArgumentError(__FUNCTION__, nameof(cExpression), ex:Message, 1)
    end try

    return uResult
END FUNCTION

// Internal class for not contaminating the global namespace
INTERNAL STATIC CLASS StrConvHelpers
    STATIC METHOD GetCulture(nLCID AS INT) AS CultureInfo
        if nLCID != 0
            RETURN CultureInfo.GetCultureInfo(nLCID)
        endif
        return CultureInfo.CurrentCulture
    END METHOD

    static method GetEncoding(nRegionalIdentifier as int, nRegionalIDType as int) as Encoding
        switch nRegionalIDType
        case STRCNV_ID_LCID
            var culture := GetCulture(nRegionalIdentifier)
            return Encoding.GetEncoding(culture:TextInfo:ANSICodePage)
        case STRCNV_ID_CODEPAGE
            return Encoding.GetEncoding(nRegionalIdentifier)
        case STRCNV_ID_CHARSET
            // Maps from charset to codepage (Legacy VFP logic)
            local nCP := 1252 as int
            switch nRegionalIdentifier
            case 128; nCP := 932
            case 129; nCP := 949
            case 130; nCP := 1361
            case 134; nCP := 936
            case 136; nCP := 950
            case 161; nCP := 1253
            case 162; nCP := 1254
            case 163; nCP := 1258
            case 177; nCP := 1255
            case 178; nCP := 1256
            case 186; nCP := 1257
            case 204; nCP := 1251
            case 222; nCP := 874
            case 238; nCP := 1250
            end switch

            return Encoding.GetEncoding(nCP)
        end switch

        // Default: WinCodePage
        return Encoding.GetEncoding(XSharp.RuntimeState.WinCodePage)
    end method

END CLASS

/// <include file="VFPDocs.xml" path="Runtimefunctions/normalize/*" />
[FoxProFunction("NORMALIZE", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Partial, FoxCriticality.Low)];
FUNCTION Normalize( cExpression AS STRING) AS STRING
    IF String.IsNullOrEmpty(cExpression)
        RETURN ""
    ENDIF

    VAR sb := StringBuilder{cExpression:Length}

    VAR lInString1 := FALSE // Single quotes '
    VAR lInString2 := FALSE // Double quotes "
    VAR lInString3 := FALSE // Brackets [ ]

    VAR nLen := cExpression:Length
    LOCAL cChar AS CHAR
    LOCAL cNext AS CHAR

    FOR VAR i := 0 TO nLen - 1
        cChar := cExpression[i]
        cNext := IIF(i < nLen - 1, cExpression[i+1], c'0')

        IF !lInString1 .AND. !lInString2 .AND. !lInString3
            IF cChar == c'\''
                lInString1 := TRUE
                sb:Append(cChar)
                LOOP
            ELSEIF cChar == c'"'
                lInString2 := TRUE
                sb:Append(cChar)
                LOOP
            ELSEIF cChar == c'['
                lInString3 := TRUE
                sb:Append(cChar)
                LOOP
            ENDIF

            IF cChar == c'-' .AND. cNext == c'>'
                sb:Append('.')
                i++
                LOOP
            ENDIF

            sb:Append(Char.ToUpper(cChar))
        ELSE
            sb:Append(cChar)
            IF lInString1 .AND. cChar == c'\''
                lInString1 := FALSE
            ELSEIF lInString2 .AND. cChar == c'"'
                lInString2 := FALSE
            ELSEIF lInString3 .AND. cChar == c']'
                lInString3 := FALSE
            ENDIF
        ENDIF
    NEXT

    VAR cResult := sb:ToString()

    LOCAL evalLogics AS MatchEvaluator
    evalLogics := { m as Match =>
        IF m:Groups[(INT)1]:Success
            RETURN m:Groups[(INT)1]:Value
        ENDIF
        RETURN "." + m:Groups[(INT)2]:Value + "."
    }

    VAR patternLogics := "(""[^""]*""|'[^']*'|\[[^\]]*\])|(?<!\.)\b(AND|OR|NOT)\b(?!\.)"
    cResult := Regex.Replace(cResult, patternLogics, evalLogics)

    LOCAL evalSpaces AS MatchEvaluator
    evalSpaces := {m AS Match =>
        IF m:Groups[(INT)1]:Success
            RETURN m:Groups[(INT)1]:Value
        ENDIF

        IF m:Groups[(INT)2]:Success
            RETURN m:Groups[(INT)2]:Value
        ELSEIF m:Groups[(INT)3]:Success
            RETURN m:Groups[(INT)3]:Value
        ELSE
            RETURN m:Groups[(INT)4]:Value
        ENDIF
    }

    VAR patternSpaces := "(""[^""]*""|'[^']*'|\[[^\]]*\])|\s+([=<>!])\s+|\s+([=<>!])|([=<>!])\s+"
    cResult := Regex.Replace(cResult, patternSpaces, evalSpaces)

    RETURN cResult

/// <include file="VFPDocs.xml" path="Runtimefunctions/bintoc/*" />
[FoxProFunction("BINTOC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION BinToC(nExpression AS USUAL, eFlags := "" AS USUAL) AS STRING
    LOCAL cFlags := "" AS STRING
    IF IsNumeric(eFlags)
        cFlags := AsString(eFlags)
    ELSEIF IsString(eFlags)
        cFlags := (STRING) eFlags
    ENDIF
    cFlags := cFlags:ToUpper()

    LOCAL lReverse := cFlags:Contains("R") AS LOGIC
    LOCAL lNoSignToggle := cFlags:Contains("S") AS LOGIC
    LOCAL nSize := 4 AS INT
    LOCAL cType := c'I' AS CHAR

    IF cFlags:Contains("1")
        nSize := 1
    ELSEIF cFlags:Contains("2")
        nSize := 2
    ELSEIF cFlags:Contains("4")
        nSize := 4
    ELSEIF cFlags:Contains("8")
        nSize := 8
        cType := IIF(nExpression IS Currency, c'Y', c'B')
    ELSEIF cFlags:Contains("F")
        nSize := 4
        cType := c'F'
    ELSEIF cFlags:Contains("B")
        nSize := 8
        cType := c'B'
    ENDIF

    LOCAL aBytes := <BYTE>{} AS BYTE[]
    SWITCH cType
    CASE c'I'
        IF nSize == 1
            LOCAL nVal1 AS SByte
            nVal1 := (SByte) (INT) nExpression
            IF !lNoSignToggle
                nVal1 := (SByte) _XOR((BYTE) nVal1, 0x80)
            ENDIF
            aBytes := <BYTE>{ (BYTE) nVal1 }
        ELSEIF nSize == 2
            LOCAL nVal2 AS SHORT
            nVal2 := (SHORT) (INT) nExpression
            IF !lNoSignToggle
                nVal2 := (SHORT) _XOR((WORD) nVal2, 0x8000)
            ENDIF
            aBytes := BitConverter.GetBytes(nVal2)
            IF BitConverter.IsLittleEndian
                Array.Reverse(aBytes)
            ENDIF
        ELSEIF nSize == 4
            LOCAL nVal4 AS INT
            nVal4 := (INT) nExpression
            IF !lNoSignToggle
                nVal4 := (INT) _XOR((DWORD) nVal4, 0x80000000)
            ENDIF
            aBytes := BitConverter.GetBytes(nVal4)
            IF BitConverter.IsLittleEndian
                Array.Reverse(aBytes)
            ENDIF
        ELSE // 8 bytes
            LOCAL nVal8 AS INT64
            nVal8 := (INT64) nExpression
            aBytes := BitConverter.GetBytes(nVal8)
            IF BitConverter.IsLittleEndian
                Array.Reverse(aBytes)
            ENDIF
            IF !lNoSignToggle
                aBytes[1] := (BYTE) _XOR(aBytes[1], 0x80)
            ENDIF
        ENDIF
    CASE c'Y'
        LOCAL nValY AS INT64
        nValY := (INT64) ( (DECIMAL) nExpression * 10000m )
        aBytes := BitConverter.GetBytes(nValY)
        IF BitConverter.IsLittleEndian
            Array.Reverse(aBytes)
        ENDIF
        IF !lNoSignToggle
            aBytes[1] := (BYTE) _XOR(aBytes[1], 0x80)
        ENDIF
    CASE c'F'
        LOCAL rValF AS REAL4
        rValF := (REAL4) nExpression
        aBytes := BitConverter.GetBytes(rValF)
        IF BitConverter.IsLittleEndian
            Array.Reverse(aBytes)
        ENDIF
        IF !lNoSignToggle
            IF _AND(aBytes[1], 0x80) != 0
                FOR VAR i := 1 TO 4
                    aBytes[i] := (BYTE) ~aBytes[i]
                NEXT
            ELSE
                aBytes[1] |= 0x80
            ENDIF
        ENDIF
    CASE c'B'
        LOCAL rValB AS REAL8
        rValB := (REAL8) nExpression
        aBytes := BitConverter.GetBytes(rValB)
        IF BitConverter.IsLittleEndian
            Array.Reverse(aBytes)
        ENDIF
        IF !lNoSignToggle
            IF _AND(aBytes[1], 0x80) != 0
                FOR VAR i := 1 TO 8
                    aBytes[i] := (BYTE) ~aBytes[i]
                NEXT
            ELSE
                aBytes[1] |= 0x80
            ENDIF
        ENDIF
    END SWITCH

    IF lReverse
        Array.Reverse(aBytes)
    ENDIF

    LOCAL nLen := aBytes:Length AS INT
    LOCAL aChars := CHAR[]{nLen} AS CHAR[]
    FOR VAR i := 1 TO nLen
        aChars[i] := VfpByteChars.ToChar(aBytes[i])
    NEXT

    RETURN STRING{aChars}
END FUNCTION

/// <summary>
/// The characters of a VFP byte string (one character per byte), as CHR(), ASC(), FILETOSTR(), STRCONV(x,5), SYS(2600)
/// and the DLL calls use them: a byte is the character it is in the Windows code page (0x80 is the euro sign in 1252).
/// BINTOC(), CTOBIN() and SYS(2600) use it, so that CTOBIN(SYS(2600, nAddress, 4)) and CTOBIN(CHR(128) + ...) give
/// the bytes back. With a code page that is not single-byte, a byte is the character of the same number.
/// </summary>
INTERNAL STATIC CLASS VfpByteChars
    PRIVATE STATIC _codePage := -1 AS INT
    PRIVATE STATIC _toChar AS CHAR[]
    PRIVATE STATIC _toByte AS Dictionary<CHAR, BYTE>

    PRIVATE STATIC METHOD Init() AS VOID
        LOCAL cp := (INT) XSharp.RuntimeState.WinCodePage AS INT
        IF cp == 0
            cp := 1252
        ENDIF
        IF cp == _codePage
            RETURN
        ENDIF
        LOCAL enc := NULL AS Encoding
        TRY
            enc := Encoding.GetEncoding(cp)
        CATCH
            enc := NULL
        END TRY
        LOCAL toChar := CHAR[]{256} AS CHAR[]
        LOCAL toByte := Dictionary<CHAR, BYTE>{} AS Dictionary<CHAR, BYTE>
        FOR VAR i := 0 TO 255
            LOCAL c := (CHAR) i AS CHAR
            IF enc != NULL .AND. enc:IsSingleByte
                VAR s := enc:GetString(<BYTE>{ (BYTE) i })
                IF s:Length == 1
                    c := s[0]
                ENDIF
            ENDIF
            toChar[i + 1] := c
            IF ! toByte:ContainsKey(c)
                toByte:Add(c, (BYTE) i)
            ENDIF
        NEXT
        _toChar := toChar
        _toByte := toByte
        _codePage := cp

    /// <summary>The character of a byte.</summary>
    STATIC METHOD ToChar(b AS BYTE) AS CHAR
        Init()
        RETURN _toChar[(INT) b + 1]

    /// <summary>The byte of a character; a character that is not in the code page keeps its low byte.</summary>
    STATIC METHOD ToByte(c AS CHAR) AS BYTE
        Init()
        LOCAL b AS BYTE
        IF _toByte:TryGetValue(c, OUT b)
            RETURN b
        ENDIF
        RETURN (BYTE) _AND((DWORD) c, 0xFF)
END CLASS

/// <include file="VFPDocs.xml" path="Runtimefunctions/ctobin/*" />
[FoxProFunction("CTOBIN", FoxFunctionCategory.General, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION CToBin (cExpression AS STRING, cFlags := "" AS USUAL) AS USUAL
    LOCAL cFlagStr := "" AS STRING
    IF IsNumeric(cFlags)
        cFlagStr := AsString(cFlags)
    ELSEIF IsString(cFlags)
        cFlagStr := (STRING) cFlags
    ENDIF
    cFlagStr := cFlagStr:ToUpper()

    LOCAL lReverse := cFlagStr:Contains("R") AS LOGIC
    LOCAL lNoSignToggle := cFlagStr:Contains("S") AS LOGIC
    LOCAL nSize := (INT) cExpression:Length AS INT
    LOCAL cType := c'I' AS CHAR

    IF cFlagStr:Contains("1")
        nSize := 1 ; cType := c'I'
    ELSEIF cFlagStr:Contains("2")
        nSize := 2 ; cType := c'I'
    ELSEIF cFlagStr:Contains("4")
        nSize := 4 ; cType := c'I'
    ELSEIF cFlagStr:Contains("8")
        nSize := 8 ; cType := IIF(cFlagStr:Contains("Y"), c'Y', c'B')
    ELSEIF cFlagStr:Contains("F")
        nSize := 4 ; cType := c'F'
    ELSEIF cFlagStr:Contains("B")
        nSize := 8 ; cType := c'B'
    ELSEIF cFlagStr:Contains("Y")
        nSize := 8 ; cType := c'Y'
    ELSE
        SWITCH nSize
        CASE 4
            cType := c'I'
        CASE 8
            cType := c'B'
        END SWITCH
    ENDIF

    LOCAL nMax := Math.Min(nSize, (INT)cExpression:Length) AS INT
    LOCAL aBytes := BYTE[]{nSize} AS BYTE[]

    FOR VAR i := 1 TO nMax
        aBytes[i] := VfpByteChars.ToByte(cExpression[i-1])
    NEXT

    IF lReverse
        Array.Reverse(aBytes)
    ENDIF

    SWITCH cType
    CASE c'I'
        IF nSize == 1
            LOCAL nVal1 AS SByte
            nVal1 := (SByte) aBytes[1]
            IF !lNoSignToggle
                nVal1 := (SByte) _XOR((BYTE) nVal1, 0x80)
            ENDIF
            RETURN (INT) nVal1
        ELSEIF nSize == 2
            IF BitConverter.IsLittleEndian
                Array.Reverse(aBytes)
            ENDIF
            LOCAL nVal2 AS SHORT
            nVal2 := BitConverter.ToInt16(aBytes, 0)
            IF !lNoSignToggle
                nVal2 := (SHORT) _XOR((WORD) nVal2, 0x8000)
            ENDIF
            RETURN (INT) nVal2
        ELSEIF nSize == 4
            IF BitConverter.IsLittleEndian
                Array.Reverse(aBytes)
            ENDIF
            LOCAL nVal4 AS INT
            nVal4 := BitConverter.ToInt32(aBytes, 0)
            IF !lNoSignToggle
                nVal4 := (INT) _XOR((DWORD) nVal4, 0x80000000)
            ENDIF
            RETURN nVal4
        ELSE // 8 bytes
            IF !lNoSignToggle
                aBytes[1] := (BYTE) _XOR(aBytes[1], 0x80)
            ENDIF
            IF BitConverter.IsLittleEndian
                Array.Reverse(aBytes)
            ENDIF
            LOCAL nVal8 AS INT64
            nVal8 := BitConverter.ToInt64(aBytes, 0)
            RETURN nVal8
        ENDIF
    CASE c'Y'
        IF !lNoSignToggle
            aBytes[1] := (BYTE) _XOR(aBytes[1], 0x80)
        ENDIF
        IF BitConverter.IsLittleEndian
            Array.Reverse(aBytes)
        ENDIF
        LOCAL nValY AS INT64
        nValY := BitConverter.ToInt64(aBytes, 0)
        RETURN (CURRENCY) ( (DECIMAL) nValY / 10000m )
    CASE c'F'
        IF !lNoSignToggle
            IF _AND(aBytes[1], 0x80) == 0
                FOR VAR i := 1 TO 4
                    aBytes[i] := (BYTE) ~aBytes[i]
                NEXT
            ELSE
                aBytes[1] &= 0x7F
            ENDIF
        ENDIF
        IF BitConverter.IsLittleEndian
            Array.Reverse(aBytes)
        ENDIF
        RETURN BitConverter.ToSingle(aBytes, 0)
    CASE c'B'
        IF !lNoSignToggle
            IF _AND(aBytes[1], 0x80) == 0
                FOR VAR i := 1 TO 8
                    aBytes[i] := (BYTE) ~aBytes[i]
                NEXT
            ELSE
                aBytes[1] &= 0x7F
            ENDIF
        ENDIF
        IF BitConverter.IsLittleEndian
            Array.Reverse(aBytes)
        ENDIF
        RETURN BitConverter.ToDouble(aBytes, 0)
    END SWITCH

    RETURN 0
END FUNCTION
