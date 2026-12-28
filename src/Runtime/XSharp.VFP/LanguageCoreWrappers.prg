//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING XSharp.Internal

INTERNAL ENUM VfpStringError AS DWORD
    MEMBER InvalidArgument := 11
    MEMBER StringTooLong := 1903
    MEMBER InvalidFormat := 1908
END ENUM

INTERNAL STATIC CLASS VfpStringArguments
    // Maximum size of a VFP 9 character expression, including temporary strings.
    INTERNAL CONST MaxLength := 16777184 AS INT

    PRIVATE STATIC METHOD IsText(value IN USUAL) AS LOGIC
        RETURN value:IsString .OR. value:IsBinary .OR. value:IsSymbol

    // Check both arguments for FoxPro NULL before converting either to a typed value.
    INTERNAL STATIC METHOD CheckStringCount(func AS STRING, cExpression IN USUAL, nCount IN USUAL) AS LOGIC
        IF cExpression:IsNull .OR. nCount:IsNull
            RETURN FALSE
        ENDIF
        IF !IsText(cExpression)
            THROW Failure(func, NAMEOF(cExpression), 1)
        ENDIF
        IF !nCount:IsNumeric
            THROW Failure(func, NAMEOF(nCount), 2)
        ENDIF
        RETURN TRUE

    INTERNAL STATIC METHOD CheckPadding(func AS STRING, nLength AS INT64) AS INT
        IF nLength < 0 .OR. nLength > MaxLength
            THROW Failure(func, NAMEOF(nLength), 2)
        ENDIF
        RETURN (INT)nLength

    INTERNAL STATIC METHOD TryPadding(func AS STRING, uValue IN USUAL, nLength IN USUAL, ;
        cFillChar IN USUAL, length OUT INT, fill OUT STRING) AS LOGIC
        IF uValue:IsNull .OR. nLength:IsNull .OR. cFillChar:IsNull
            length := 0
            fill := NULL_STRING
            RETURN FALSE
        ENDIF
        IF !IsText(uValue) .AND. !uValue:IsNumeric .AND. !uValue:IsDate .AND. !uValue:IsDateTime
            THROW Failure(func, NAMEOF(uValue), 1)
        ENDIF
        IF !nLength:IsNumeric
            THROW Failure(func, NAMEOF(nLength), 2)
        ENDIF
        length := CheckPadding(func, (INT64)nLength)
        IF !IsText(cFillChar)
            THROW Failure(func, NAMEOF(cFillChar), 3)
        ENDIF
        fill := (STRING)cFillChar
        IF fill:Length == 0
            THROW Failure(func, NAMEOF(cFillChar), 3)
        ENDIF
        RETURN TRUE

    INTERNAL STATIC METHOD Failure(func AS STRING, name AS STRING, position AS DWORD, ;
        code := VfpStringError.InvalidArgument AS VfpStringError) AS Error
        VAR err := Error.ArgumentError(func, name, position)
        err:SubCode := (DWORD)code
        RETURN err
END CLASS

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/left/*" />
[FoxProFunction("LEFT", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Left(cString AS STRING, dwCount AS DWORD) AS STRING
    IF dwCount > System.Int32.MaxValue
        RETURN ""
    ENDIF
    RETURN XSharp.Core.Functions.Left(cString, dwCount)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/left/*" />
FUNCTION Left(cExpression AS STRING, nExpression AS INT) AS STRING
    RETURN XSharp.Core.Functions.Left(cExpression, (DWORD)System.Math.Max(0, nExpression))

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/left/*" />
FUNCTION Left(cExpression AS USUAL, nExpression AS USUAL) AS USUAL
    IF !VfpStringArguments.CheckStringCount(__FUNCTION__, cExpression, nExpression)
        RETURN DBNull.Value
    ENDIF
    RETURN Left((STRING)cExpression, (INT)nExpression)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/right/*" />
[FoxProFunction("RIGHT", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Right(cString AS STRING, dwCount AS DWORD) AS STRING
    IF dwCount > System.Int32.MaxValue
        RETURN ""
    ENDIF
    RETURN XSharp.Core.Functions.Right(cString, dwCount)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/right/*" />
FUNCTION Right(cExpression AS STRING, nCharacters AS INT) AS STRING
    RETURN XSharp.Core.Functions.Right(cExpression, (DWORD)System.Math.Max(0, nCharacters))

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/right/*" />
FUNCTION Right(cExpression AS USUAL, nCharacters AS USUAL) AS USUAL
    IF !VfpStringArguments.CheckStringCount(__FUNCTION__, cExpression, nCharacters)
        RETURN DBNull.Value
    ENDIF
    RETURN Right((STRING)cExpression, (INT)nCharacters)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/len/*" />
[FoxProFunction("LEN", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Len(uValue IN USUAL) AS DWORD
    // VFP: LEN() of a Varbinary or Blob value is its number of bytes
    IF uValue:IsBinary
        RETURN (DWORD) ((BINARY) uValue):Length
    ENDIF
    RETURN XSharp.RT.Functions.Len(uValue)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/upper/*" />
[FoxProFunction("UPPER", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Upper(cString AS STRING) AS STRING
    RETURN XSharp.Core.Functions.Upper(cString)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/lower/*" />
[FoxProFunction("LOWER", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Lower(cString AS STRING) AS STRING
    RETURN XSharp.Core.Functions.Lower(cString)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/empty/*" />
[FoxProFunction("EMPTY", FoxFunctionCategory.General, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Empty(uValue AS USUAL) AS LOGIC
    RETURN XSharp.RT.Functions.Empty(uValue)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/between/*" />
[FoxProFunction("BETWEEN", FoxFunctionCategory.General, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Between(uValue AS USUAL, uMin AS USUAL, uMax AS USUAL) AS LOGIC
    RETURN XSharp.RT.Functions.Between(uValue, uMin, uMax)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/inlist/*" />
[FoxProFunction("INLIST", FoxFunctionCategory.General, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION InList(uValue AS USUAL, uValueList PARAMS USUAL[]) AS LOGIC
    RETURN XSharp.RT.Functions.InList(uValue, uValueList)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/occurs/*" />
[FoxProFunction("OCCURS", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Occurs(uSearch AS STRING, cTarget AS STRING) AS DWORD
    RETURN XSharp.Core.Functions.Occurs(uSearch, cTarget)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/strtran/*" />
[FoxProFunction("STRTRAN", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION StrTran(cSearched, cExpressionSought, cReplacement, nStartOccurrence, nNumberOfOccurrences, nFlags) AS STRING CLIPPER
    IF nStartOccurrence:IsNumeric
        IF (INT)nStartOccurrence == -1
            nStartOccurrence := 1
        ELSEIF (INT)nStartOccurrence < 1
            THROW VfpStringArguments.Failure(__FUNCTION__, NAMEOF(nStartOccurrence), 4)
        ENDIF
    ENDIF
    IF nNumberOfOccurrences:IsNumeric .AND. ((INT)nNumberOfOccurrences == 0 .OR. (INT)nNumberOfOccurrences < -1)
        THROW VfpStringArguments.Failure(__FUNCTION__, NAMEOF(nNumberOfOccurrences), 5)
    ENDIF
    VAR flags := VfpStrTran.CheckFlags(nFlags)
    IF flags != 0
        RETURN VfpStrTran.Replace(cSearched, cExpressionSought, cReplacement, nStartOccurrence, nNumberOfOccurrences, flags)
    ENDIF
    switch PCount()
    case 3
        RETURN XSharp.RT.Functions.StrTran(cSearched, cExpressionSought, cReplacement)
    case 4
        RETURN XSharp.RT.Functions.StrTran(cSearched, cExpressionSought, cReplacement, nStartOccurrence)
    case 5
    case 6
        RETURN XSharp.RT.Functions.StrTran(cSearched, cExpressionSought, cReplacement, nStartOccurrence, nNumberOfOccurrences)
    end switch
    RETURN XSharp.RT.Functions.StrTran(cSearched, cExpressionSought, cReplacement)

// STRTRAN() with nFlags 1, 2 or 3. Without flags the function in XSharp.RT does the work.
INTERNAL STATIC CLASS VfpStrTran
    INTERNAL CONST IgnoreCase := 1 AS INT
    INTERNAL CONST MatchCase := 2 AS INT

    // The help says that -1 is the same as 0, but VFP 9 gives error 11 for it.
    INTERNAL STATIC METHOD CheckFlags(nFlags IN USUAL) AS INT
        IF nFlags:IsNil
            RETURN 0
        ENDIF
        IF !nFlags:IsNumeric .OR. (INT)nFlags < 0 .OR. (INT)nFlags > (IgnoreCase | MatchCase)
            THROW VfpStringArguments.Failure("StrTran", NAMEOF(nFlags), 6)
        ENDIF
        RETURN (INT)nFlags

    INTERNAL STATIC METHOD Replace(cSearched IN USUAL, cExpressionSought IN USUAL, cReplacement IN USUAL, ;
        nStartOccurrence IN USUAL, nNumberOfOccurrences IN USUAL, flags AS INT) AS STRING
        IF !cSearched:IsString
            THROW VfpStringArguments.Failure("StrTran", NAMEOF(cSearched), 1)
        ENDIF
        IF !cExpressionSought:IsString
            THROW VfpStringArguments.Failure("StrTran", NAMEOF(cExpressionSought), 2)
        ENDIF
        IF !cReplacement:IsString .AND. !cReplacement:IsNil
            THROW VfpStringArguments.Failure("StrTran", NAMEOF(cReplacement), 3)
        ENDIF
        IF !nStartOccurrence:IsNumeric .AND. !nStartOccurrence:IsNil
            THROW VfpStringArguments.Failure("StrTran", NAMEOF(nStartOccurrence), 4)
        ENDIF
        IF !nNumberOfOccurrences:IsNumeric .AND. !nNumberOfOccurrences:IsNil
            THROW VfpStringArguments.Failure("StrTran", NAMEOF(nNumberOfOccurrences), 5)
        ENDIF
        VAR source := (STRING)cSearched
        VAR search := (STRING)cExpressionSought
        VAR replacement := IIF(cReplacement:IsNil, "", (STRING)cReplacement)
        VAR first := IIF(nStartOccurrence:IsNil, 1, (INT)nStartOccurrence)
        // -1 never gets to zero in the loop, so it replaces all the occurrences.
        VAR remaining := IIF(nNumberOfOccurrences:IsNil, -1, (INT)nNumberOfOccurrences)
        IF search:Length == 0
            RETURN source
        ENDIF
        VAR comparison := IIF((flags & IgnoreCase) != 0, StringComparison.OrdinalIgnoreCase, StringComparison.Ordinal)
        VAR result := System.Text.StringBuilder{source:Length}
        VAR copied := 0
        VAR occurrence := 0
        VAR position := source:IndexOf(search, comparison)
        DO WHILE position >= 0 .AND. remaining != 0
            occurrence += 1
            IF occurrence >= first
                result:Append(source, copied, position - copied)
                IF (flags & MatchCase) != 0
                    result:Append(ApplyCase(source:Substring(position, search:Length), replacement))
                ELSE
                    result:Append(replacement)
                ENDIF
                copied := position + search:Length
                remaining -= 1
            ENDIF
            position := source:IndexOf(search, position + search:Length, comparison)
        ENDDO
        result:Append(source, copied, source:Length - copied)
        RETURN result:ToString()

    // The first letter decides: lowercase gives a lowercase replacement, also for mixed case like "aBc".
    // Other mixed case text, and text without letters, leaves the replacement as it is.
    PRIVATE STATIC METHOD ApplyCase(found AS STRING, replacement AS STRING) AS STRING
        VAR upper := 0
        VAR lower := 0
        FOREACH VAR letter IN found
            IF Char.IsUpper(letter)
                upper += 1
            ELSEIF Char.IsLower(letter)
                IF upper == 0
                    RETURN replacement:ToLowerInvariant()
                ENDIF
                lower += 1
            ENDIF
        NEXT
        IF upper > 0 .AND. lower == 0
            RETURN replacement:ToUpperInvariant()
        ENDIF
        IF upper == 1 .AND. Char.IsUpper(found[0]) .AND. replacement:Length > 0
            RETURN replacement:Substring(0, 1):ToUpperInvariant() + replacement:Substring(1):ToLowerInvariant()
        ENDIF
        RETURN replacement
END CLASS

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/val/*" />
[FoxProFunction("VAL", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Val(cNumber AS STRING) AS USUAL
    RETURN XSharp.RT.Functions.Val(cNumber)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/int/*" />
[FoxProFunction("INT", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Int(nValue IN USUAL) AS USUAL
    IF UsualType(nValue) == __UsualType.Float
        // A product or quotient can land one representable step below an integer.
        // VFP retains the fraction once magnitude and scale exceed 13 digits.
        VAR number := (FLOAT)nValue
        VAR magnitude := System.Math.Abs((REAL8)number)
        VAR nearest := System.Math.Round(magnitude)
        IF nearest > magnitude .AND. ;
                System.BitConverter.DoubleToInt64Bits(nearest) - System.BitConverter.DoubleToInt64Bits(magnitude) == 1 .AND. ;
                (nearest == 1 .OR. magnitude < System.Math.Pow(10.0d, 13 - (INT)number:Decimals))
            RETURN XSharp.RT.Functions.Integer((FLOAT)System.Math.Round((REAL8)number))
        ENDIF
    ENDIF
    RETURN XSharp.RT.Functions.Integer(nValue)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/abs/*" />
[FoxProFunction("ABS", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION Abs(nValue IN USUAL) AS USUAL
    IF UsualType(nValue) == __UsualType.Long .AND. (INT)nValue == System.Int32.MinValue
        RETURN -(INT64)System.Int32.MinValue
    ENDIF
    RETURN XSharp.RT.Functions.Abs(nValue)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/sqrt/*" />
[FoxProFunction("SQRT", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION SQrt(nNumber IN USUAL) AS FLOAT
    RETURN XSharp.RT.Functions.SQrt(nNumber)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/pi/*" />
[FoxProFunction("PI", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION PI() AS REAL8
    RETURN XSharp.Core.Functions.PI

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/day/*" />
[FoxProFunction("DAY", FoxFunctionCategory.DateAndTime, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Day(dDate AS DATE) AS DWORD
    RETURN XSharp.RT.Functions.Day(dDate)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/month/*" />
[FoxProFunction("MONTH", FoxFunctionCategory.DateAndTime, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Month(dDate AS DATE) AS DWORD
    RETURN XSharp.RT.Functions.Month(dDate)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/year/*" />
[FoxProFunction("YEAR", FoxFunctionCategory.DateAndTime, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Year(dDate AS DATE) AS DWORD
    RETURN XSharp.RT.Functions.Year(dDate)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/dtos/*" />
[FoxProFunction("DTOS", FoxFunctionCategory.DateAndTime, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION DToS(dDate AS DATE) AS STRING
    RETURN XSharp.RT.Functions.DToS(dDate)

//-------------------------------------------------------------------------------//
// TODO(irwin): revisar de aquí en adelante
//-------------------------------------------------------------------------------//
/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/asc/*" />
[FoxProFunction("ASC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Asc(cString AS STRING) AS DWORD
    RETURN XSharp.Core.Functions.Asc(cString)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/chr/*" />
[FoxProFunction("CHR", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Chr(dwCode AS DWORD) AS STRING
    RETURN XSharp.Core.Functions.Chr(dwCode)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/atcline/*" />
[FoxProFunction("ATCLINE", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION ATCLine(cSearch AS STRING, cTarget AS STRING) AS DWORD
    RETURN XSharp.Core.Functions.ATCLine(cSearch, cTarget)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/atline/*" />
[FoxProFunction("ATLINE", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION ATLine(cSearch AS STRING, cTarget AS STRING) AS DWORD
    RETURN XSharp.Core.Functions.ATLine(cSearch, cTarget)

/// <include file="VfpDocs.xml" path="Runtimefunctions/padl/*" />
[FoxProFunction("PADL", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION PadL(uValue AS USUAL, nLength AS INT, cFillChar := " " AS STRING) AS STRING
    RETURN XSharp.RT.Functions.PadL(uValue, VfpStringArguments.CheckPadding(__FUNCTION__, nLength), cFillChar)

/// <include file="VfpDocs.xml" path="Runtimefunctions/padl/*" />
FUNCTION PadL(uValue AS USUAL, nLength AS DWORD, cFillChar := " " AS STRING) AS STRING
    RETURN XSharp.RT.Functions.PadL(uValue, VfpStringArguments.CheckPadding(__FUNCTION__, nLength), cFillChar)

/// <summary>Applies PADL with a space fill and propagates FoxPro NULL arguments.</summary>
FUNCTION PadLNullable(uValue AS USUAL, nLength AS USUAL) AS USUAL
    RETURN PadLNullable(uValue, nLength, " ")

/// <summary>Applies PADL and propagates FoxPro NULL arguments.</summary>
FUNCTION PadLNullable(uValue AS USUAL, nLength AS USUAL, cFillChar AS USUAL) AS USUAL
    IF !VfpStringArguments.TryPadding("PadL", uValue, nLength, cFillChar, OUT VAR length, OUT VAR fill)
        RETURN DBNull.Value
    ENDIF
    RETURN XSharp.RT.Functions.PadL(uValue, length, fill)

/// <include file="VfpDocs.xml" path="Runtimefunctions/padr/*" />
[FoxProFunction("PADR", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION PadR(uValue AS USUAL, nLength AS INT, cFillChar := " " AS STRING) AS STRING
    RETURN XSharp.RT.Functions.PadR(uValue, VfpStringArguments.CheckPadding(__FUNCTION__, nLength), cFillChar)

/// <include file="VfpDocs.xml" path="Runtimefunctions/padr/*" />
FUNCTION PadR(uValue AS USUAL, nLength AS DWORD, cFillChar := " " AS STRING) AS STRING
    RETURN XSharp.RT.Functions.PadR(uValue, VfpStringArguments.CheckPadding(__FUNCTION__, nLength), cFillChar)

/// <summary>Applies PADR with a space fill and propagates FoxPro NULL arguments.</summary>
FUNCTION PadRNullable(uValue AS USUAL, nLength AS USUAL) AS USUAL
    RETURN PadRNullable(uValue, nLength, " ")

/// <summary>Applies PADR and propagates FoxPro NULL arguments.</summary>
FUNCTION PadRNullable(uValue AS USUAL, nLength AS USUAL, cFillChar AS USUAL) AS USUAL
    IF !VfpStringArguments.TryPadding("PadR", uValue, nLength, cFillChar, OUT VAR length, OUT VAR fill)
        RETURN DBNull.Value
    ENDIF
    RETURN XSharp.RT.Functions.PadR(uValue, length, fill)

/// <include file="VfpDocs.xml" path="Runtimefunctions/padc/*" />
[FoxProFunction("PADC", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION PadC(uValue AS USUAL, nLength AS INT, cFillChar := " " AS STRING) AS STRING
    RETURN XSharp.RT.Functions.PadC(uValue, VfpStringArguments.CheckPadding(__FUNCTION__, nLength), cFillChar)

/// <include file="VfpDocs.xml" path="Runtimefunctions/padc/*" />
FUNCTION PadC(uValue AS USUAL, nLength AS DWORD, cFillChar := " " AS STRING) AS STRING
    RETURN XSharp.RT.Functions.PadC(uValue, VfpStringArguments.CheckPadding(__FUNCTION__, nLength), cFillChar)

/// <summary>Applies PADC with a space fill and propagates FoxPro NULL arguments.</summary>
FUNCTION PadCNullable(uValue AS USUAL, nLength AS USUAL) AS USUAL
    RETURN PadCNullable(uValue, nLength, " ")

/// <summary>Applies PADC and propagates FoxPro NULL arguments.</summary>
FUNCTION PadCNullable(uValue AS USUAL, nLength AS USUAL, cFillChar AS USUAL) AS USUAL
    IF !VfpStringArguments.TryPadding("PadC", uValue, nLength, cFillChar, OUT VAR length, OUT VAR fill)
        RETURN DBNull.Value
    ENDIF
    RETURN XSharp.RT.Functions.PadC(uValue, length, fill)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/proper/*" />
[FoxProFunction("PROPER", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION Proper(cText AS STRING) AS STRING
    RETURN XSharp.Core.Functions.Proper(cText)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/ratline/*" />
[FoxProFunction("RATLINE", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION RAtLine(cSearch AS STRING, cTarget AS STRING) AS DWORD
    RETURN XSharp.Core.Functions.RAtLine(cSearch, cTarget)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/replicate/*" />
[FoxProFunction("REPLICATE", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Replicate(cString AS STRING, dwCount AS DWORD) AS STRING
    IF System.String.IsNullOrEmpty(cString)
        RETURN ""
    ENDIF
    IF (INT64)dwCount * cString:Length > VfpStringArguments.MaxLength
        THROW VfpStringArguments.Failure(__FUNCTION__, NAMEOF(dwCount), 2, VfpStringError.StringTooLong)
    ENDIF
    RETURN XSharp.Core.Functions.Replicate(cString, dwCount)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/replicate/*" />
FUNCTION Replicate(cExpression AS STRING, nTimes AS INT) AS STRING
    IF nTimes < 0 .AND. !System.String.IsNullOrEmpty(cExpression)
        THROW VfpStringArguments.Failure(__FUNCTION__, NAMEOF(nTimes), 2, VfpStringError.StringTooLong)
    ENDIF
    RETURN Replicate(cExpression, (DWORD)System.Math.Max(0, nTimes))

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/replicate/*" />
FUNCTION Replicate(cExpression AS USUAL, nTimes AS USUAL) AS USUAL
    IF !VfpStringArguments.CheckStringCount(__FUNCTION__, cExpression, nTimes)
        RETURN DBNull.Value
    ENDIF
    RETURN Replicate((STRING)cExpression, (INT)nTimes)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/soundex/*" />
[FoxProFunction("SOUNDEX", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION SoundEx(cString AS STRING) AS STRING
    RETURN XSharp.Core.Functions.SoundEx(cString)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/space/*" />
[FoxProFunction("SPACE", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Space(dwSize AS DWORD) AS STRING
    IF dwSize > System.Int32.MaxValue
        THROW VfpStringArguments.Failure(__FUNCTION__, NAMEOF(dwSize), 1)
    ENDIF
    IF dwSize > VfpStringArguments.MaxLength
        THROW VfpStringArguments.Failure(__FUNCTION__, NAMEOF(dwSize), 1, VfpStringError.StringTooLong)
    ENDIF
    RETURN XSharp.Core.Functions.Space(dwSize)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/space/*" />
FUNCTION Space(nSpaces AS INT) AS STRING
    IF nSpaces < 0
        THROW VfpStringArguments.Failure(__FUNCTION__, NAMEOF(nSpaces), 1)
    ENDIF
    RETURN Space((DWORD)nSpaces)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/space/*" />
FUNCTION Space(nSpaces AS USUAL) AS USUAL
    IF nSpaces:IsNull
        RETURN DBNull.Value
    ENDIF
    IF !nSpaces:IsNumeric
        THROW VfpStringArguments.Failure(__FUNCTION__, NAMEOF(nSpaces), 1)
    ENDIF
    RETURN Space((INT)nSpaces)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/stuff/*" />
[FoxProFunction("STUFF", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION Stuff(cTarget AS STRING, dwStart AS DWORD, dwDelete AS DWORD, cInsert AS STRING) AS STRING
    RETURN XSharp.Core.Functions.Stuff(cTarget, dwStart, dwDelete, cInsert)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/substr/*" />
[FoxProFunction("SUBSTR", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION SubStr(cTarget AS USUAL, nStart AS USUAL, nCount := NIL AS USUAL) AS STRING
    IF cTarget:IsString .AND. nStart:IsNumeric .AND. (nCount:IsNil .OR. nCount:IsNumeric) .AND. ;
       ((INT)nStart <= 0 .OR. (!nCount:IsNil .AND. (INT)nCount <= 0))
        RETURN ""
    ENDIF
    RETURN XSharp.RT.Functions.SubStr(cTarget, nStart, nCount)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/max/*" />
[FoxProFunction("MAX", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Max(uValue1 IN USUAL, uValue2 IN USUAL) AS USUAL
    RETURN XSharp.RT.Functions.Max(uValue1, uValue2)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/min/*" />
[FoxProFunction("MIN", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Min(uValue1 IN USUAL, uValue2 IN USUAL) AS USUAL
    RETURN XSharp.RT.Functions.Min(uValue1, uValue2)

INTERNAL STATIC CLASS FoxModulo
    // The conversion from REAL8 to Decimal keeps 15 digits
    INTERNAL CONST MaxExact := 1E15 AS REAL8

    // The remainder in .Net has the sign of the dividend, in VFP it has the sign of the divisor
    INTERNAL STATIC METHOD Remainder(nDividend AS System.Decimal, nDivisor AS System.Decimal) AS System.Decimal
        VAR result := System.Decimal.Remainder(nDividend, nDivisor)
        IF result != 0 .AND. (result < 0) != (nDivisor < 0)
            result += nDivisor
        ENDIF
        RETURN result
    END METHOD

    INTERNAL STATIC METHOD Remainder(nDividend AS INT64, nDivisor AS INT64) AS INT64
        // Int64.MinValue % -1 is an overflow in .Net
        IF nDivisor == -1
            RETURN 0
        ENDIF
        VAR result := nDividend % nDivisor
        IF result != 0 .AND. (result < 0) != (nDivisor < 0)
            result += nDivisor
        ENDIF
        RETURN result
    END METHOD

    INTERNAL STATIC METHOD Remainder(nDividend AS REAL8, nDivisor AS REAL8) AS REAL8
        VAR size := System.Math.Abs(nDivisor)
        IF System.Math.Abs(nDividend) < MaxExact .AND. size < MaxExact .AND. size > 1 / MaxExact
            // With Decimal MOD(0.3, 0.1) is 0, like in VFP. With REAL8 it is almost 0.1
            RETURN (REAL8) Remainder((System.Decimal) nDividend, (System.Decimal) nDivisor)
        ENDIF
        RETURN nDividend - System.Math.Floor(nDividend / nDivisor) * nDivisor
    END METHOD

    INTERNAL STATIC METHOD CheckNumeric(nValue IN USUAL, cName AS STRING, dwPosition AS DWORD) AS VOID
        IF !nValue:IsNumeric .AND. !nValue:IsNull
            THROW Error.ArgumentError("MOD", cName, dwPosition)
        ENDIF
    END METHOD
END CLASS

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/mod/*" />
[FoxProFunction("MOD", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Mod(nDividend IN USUAL, nDivisor IN USUAL) AS USUAL
    FoxModulo.CheckNumeric(nDividend, NAMEOF(nDividend), 1)
    FoxModulo.CheckNumeric(nDivisor, NAMEOF(nDivisor), 2)
    // VFP checks the divisor first: MOD(.NULL., 0) is an error and not .NULL.
    IF !nDivisor:IsNull .AND. (REAL8) nDivisor == 0
        THROW DivideByZeroException{}
    ENDIF
    IF nDividend:IsNull .OR. nDivisor:IsNull
        RETURN DBNull.Value
    ENDIF
    IF nDividend:IsInteger .AND. nDivisor:IsInteger
        VAR result := FoxModulo.Remainder((INT64) nDividend, (INT64) nDivisor)
        IF nDividend:IsLong .AND. nDivisor:IsLong
            RETURN (LONG) result
        ENDIF
        RETURN result
    ENDIF
    // An integer with a Currency divisor returns a Currency, a number with decimals does not
    IF nDividend:IsCurrency .OR. (nDividend:IsLong .AND. nDivisor:IsCurrency)
        RETURN (CURRENCY) FoxModulo.Remainder((System.Decimal) nDividend, (System.Decimal) nDivisor)
    ENDIF
    IF nDividend:IsDecimal .OR. nDivisor:IsDecimal
        RETURN FoxModulo.Remainder((System.Decimal) nDividend, (System.Decimal) nDivisor)
    ENDIF
    // The result has the decimals of the dividend
    VAR dividend := (FLOAT) nDividend
    RETURN FLOAT{FoxModulo.Remainder((REAL8) nDividend, (REAL8) nDivisor), dividend:Digits, dividend:Decimals}

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/rand/*" />
[FoxProFunction("RAND", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION Rand() AS FLOAT
    RETURN XSharp.RT.Functions.Rand()

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/round/*" />
[FoxProFunction("ROUND", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Round(nNumber IN USUAL, siDecimals AS INT) AS USUAL
    RETURN XSharp.RT.Functions.Round(nNumber, siDecimals)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/acos/*" />
[FoxProFunction("ACOS", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION ACos(nExpression IN USUAL) AS FLOAT
    RETURN XSharp.RT.Functions.ACos(nExpression)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/asin/*" />
[FoxProFunction("ASIN", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION ASin(nExpression IN USUAL) AS FLOAT
    RETURN XSharp.RT.Functions.ASin(nExpression)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/atan/*" />
[FoxProFunction("ATAN", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION ATan(nNum IN USUAL) AS FLOAT
    RETURN XSharp.RT.Functions.ATan(nNum)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/atn2/*" />
[FoxProFunction("ATN2", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION Atn2(nRow AS REAL8, nColumn AS REAL8) AS REAL8
    THROW NotImplementedException{}

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/cos/*" />
[FoxProFunction("COS", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION Cos(nNum IN USUAL) AS FLOAT
    RETURN XSharp.RT.Functions.Cos(nNum)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/sin/*" />
[FoxProFunction("SIN", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION Sin(nNum IN USUAL) AS FLOAT
    RETURN XSharp.RT.Functions.Sin(nNum)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/tan/*" />
[FoxProFunction("TAN", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION Tan(nNum IN USUAL) AS FLOAT
    RETURN XSharp.RT.Functions.Tan(nNum)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/dtor/*" />
[FoxProFunction("DTOR", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION DToR(nExpression IN USUAL) AS REAL8
    RETURN XSharp.RT.Functions.DToR(nExpression)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/rtod/*" />
[FoxProFunction("RTOD", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION RToD(nExpression IN USUAL) AS REAL8
    RETURN XSharp.RT.Functions.RToD(nExpression)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/exp/*" />
[FoxProFunction("EXP", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION Exp(nExponent IN USUAL) AS FLOAT
    RETURN XSharp.RT.Functions.Exp(nExponent)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/log/*" />
[FoxProFunction("LOG", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION LOG(nValue IN USUAL) AS FLOAT
    RETURN XSharp.RT.Functions.LOG(nValue)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/log10/*" />
[FoxProFunction("LOG10", FoxFunctionCategory.MathAndNumeric, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION Log10(nValue IN USUAL) AS FLOAT
    RETURN XSharp.RT.Functions.Log10(nValue)

//-----------------------------------------------------------------------*
// DateAndTime
//-----------------------------------------------------------------------*
/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/cdow/*" />
[FoxProFunction("CDOW", FoxFunctionCategory.DateAndTime, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION CDoW(dDate AS DATE) AS STRING
    RETURN XSharp.RT.Functions.CDoW(dDate)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/cmonth/*" />
[FoxProFunction("CMONTH", FoxFunctionCategory.DateAndTime, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION CMonth(dDate AS DATE) AS STRING
    RETURN XSharp.RT.Functions.CMonth(dDate)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/dow/*" />
[FoxProFunction("DOW", FoxFunctionCategory.DateAndTime, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION DoW(dDate AS DATE) AS DWORD
    RETURN XSharp.RT.Functions.DoW(dDate)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/ctod/*" />
[FoxProFunction("CTOD", FoxFunctionCategory.DateAndTime, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION CToD(cDate AS STRING) AS DATE
    RETURN XSharp.RT.Functions.CToD(cDate)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/dtoc/*" />
[FoxProFunction("DTOC", FoxFunctionCategory.DateAndTime, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION DToC(dDate AS DATE) AS STRING
    RETURN XSharp.RT.Functions.DToC(dDate)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/fdate/*" />
[FoxProFunction("FDATE", FoxFunctionCategory.DateAndTime, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION FDate(cFileName AS STRING, nType := 0 AS INT) AS USUAL
    IF XSharp.Core.Functions.File(cFileName)
        VAR cFullPath := XSharp.Core.Functions.FPathName()
        VAR info := System.IO.FileInfo{cFullPath}
        IF nType == 1
            RETURN info:LastWriteTime
        ELSE
            RETURN (DATE) info:LastWriteTime
        ENDIF
    ENDIF

    IF nType == 1
        RETURN System.DateTime.MinValue
    ELSE
        RETURN NULL_DATE
    ENDIF

FUNCTION FDate() AS USUAL
    RETURN (DATE) XSharp.Core.Functions.FDate()

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/ftime/*" />
[FoxProFunction("FTIME", FoxFunctionCategory.DateAndTime, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION FTime(cFileName AS STRING) AS STRING
    IF XSharp.Core.Functions.File(cFileName)
        VAR cFullPath := XSharp.Core.Functions.FPathName()
        VAR info := System.IO.FileInfo{cFullPath}
        RETURN info:LastWriteTime:ToString("HH:mm:ss")
    ENDIF
    RETURN ""

FUNCTION FTime() AS STRING
    RETURN XSharp.Core.Functions.FTime()

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/time/*" />
[FoxProFunction("TIME", FoxFunctionCategory.DateAndTime, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION Time(nExpression := 0 AS INT) AS STRING
    RETURN XSharp.Core.Functions.Time()

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/acopy/*" />
[FoxArrayInputParameter(2)];
[FoxProFunction("ACOPY", FoxFunctionCategory.Array, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION ACopy(aSource AS USUAL, aTarget AS USUAL, nStart := 1 AS USUAL, nCount := -1 AS USUAL, nTargetPos := 1 AS USUAL) AS DWORD
    LOCAL nSourceLen AS LONG
    LOCAL nStartPos AS LONG
    LOCAL nElements AS LONG
    LOCAL nDestPos AS LONG
    LOCAL nReqSize AS LONG
    LOCAL nTargetLen AS LONG

    IF !IsArray(aSource)
        THROW Error.ArgumentError(__FUNCTION__, NAMEOF(aSource), 1, <OBJECT>{ aSource} )
    ENDIF

    IF !IsArray(aTarget)
        aTarget := __FoxArray{}
    ENDIF

    nSourceLen := (LONG) XSharp.RT.Functions.ALen(aSource)
    IF nSourceLen == 0
        RETURN 0
    ENDIF

    nStartPos := 1
    IF !IsNil(nStart) .AND. IsNumeric(nStart)
        nStartPos := (LONG) nStart
    ENDIF

    IF nStartPos < 1
        nStartPos := 1
    ENDIF

    IF !IsNil(nCount) .AND. IsNumeric(nCount) .AND. (LONG)nCount >= 0
        nElements := (LONG) nCount
    ELSE
        nElements := nSourceLen - nStartPos + 1
    ENDIF

    IF nStartPos + nElements - 1 > nSourceLen
        nElements := nSourceLen - nStartPos + 1
    ENDIF

    IF nElements <= 0
        RETURN 0
    ENDIF

    nDestPos := 1
    IF !IsNil(nTargetPos) .AND. IsNumeric(nTargetPos)
        nDestPos := (LONG) nTargetPos
    ENDIF

    IF nDestPos < 1
        nDestPos := 1
    ENDIF

    nTargetLen := (LONG) XSharp.RT.Functions.ALen(aTarget)

    IF nTargetLen == 0 .AND. aSource IS __FoxArray VAR arrSource .AND. aTarget IS __FoxArray VAR arrTarget
        IF arrSource:MultiDimensional
            arrTarget:ReDim((DWORD)arrSource:Rows, (DWORD)arrSource:Columns)
        ENDIF
    ENDIF

    nTargetLen := (LONG) XSharp.RT.Functions.ALen(aTarget)
    nReqSize := nDestPos - 1 + nElements

    IF nTargetLen < nReqSize
        IF aTarget IS __FoxArray VAR arrTarget2
            arrTarget2:Resize(nReqSize)
        ELSEIF aTarget IS ARRAY VAR arrTarget2
            XSharp.RT.Functions.ASize(arrTarget2, (DWORD)nReqSize)
        ENDIF
    ENDIF

    XSharp.RT.Functions.ACopy(aSource, aTarget, (DWORD)nStartPos, (DWORD)nElements, (DWORD)nDestPos)

    RETURN (DWORD) nElements

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/ascan/*" />
[FoxProFunction("ASCAN", FoxFunctionCategory.Array, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION AScan(aTarget AS ARRAY, uSearch IN USUAL) AS DWORD
    RETURN XSharp.RT.Functions.AScan(aTarget, uSearch)

/// <summary>
/// VFP ASCAN( ArrayName, eExpression [, nStartElement [, nElementsSearched [, nSearchColumn [, nFlags ]]]] ).
/// </summary>
/// <remarks>
/// nSearchColumn &gt; 0: only that column of a two-dimensional array is searched, and nStartElement / nElementsSearched
/// count rows. nElementsSearched -1 (or 0, NIL) searches to the end.
/// nFlags: 1 = case-insensitive; 2 = the EXACT setting comes from bit 4 (4 = EXACT ON) instead of SET EXACT;
/// 8 = return the row number instead of the element number. Values that are not of the same type are skipped.
/// </remarks>
FUNCTION AScan(aTarget AS ARRAY, uSearch AS USUAL, nStart AS USUAL, nCount AS USUAL, nSearchColumn AS USUAL, nFlags := 0 AS USUAL) AS DWORD
    LOCAL nFlag   := iif( IsNumeric( nFlags ), (INT) nFlags, 0 ) AS INT
    LOCAL lIgnoreCase := _AND( nFlag, 1 ) != 0 AS LOGIC
    LOCAL lExact  := iif( _AND( nFlag, 2 ) != 0, _AND( nFlag, 4 ) != 0, SetExact() ) AS LOGIC
    LOCAL lReturnRow := _AND( nFlag, 8 ) != 0 AS LOGIC
    LOCAL nCols   := 0 AS INT
    IF aTarget IS __FoxArray VAR aFox .AND. aFox:MultiDimensional
        nCols := aFox:Columns
    ENDIF
    LOCAL nColumn := iif( IsNumeric( nSearchColumn ), (INT) nSearchColumn, 0 ) AS INT
    IF nColumn < 0 .OR. ( nColumn > 0 .AND. nCols > 0 .AND. nColumn > nCols )
        THROW ArgumentOutOfRangeException{ nameof( nSearchColumn ), nColumn, __VfpStr( VFPErrors.VFP_ATTRIBUTE_OUT_OF_RANGE, nameof( nSearchColumn ) ) }
    ENDIF
    IF nCols == 0
        nColumn := 0 // single-dimensional: the column is ignored
    ENDIF
    LOCAL nLen    := (INT) ALen( aTarget ) AS INT
    // with a search column, start and count are rows
    LOCAL nItems  := iif( nColumn > 0, nLen / nCols, nLen ) AS INT
    LOCAL nFirst  := iif( IsNumeric( nStart ) .AND. (INT) nStart > 0, (INT) nStart, 1 ) AS INT
    LOCAL nLast   := nItems AS INT
    IF IsNumeric( nCount ) .AND. (INT) nCount > 0
        nLast := Math.Min( nItems, nFirst + (INT) nCount - 1 )
    ENDIF
    FOR VAR nItem := nFirst TO nLast
        LOCAL nElement := iif( nColumn > 0, ( nItem - 1 ) * nCols + nColumn, nItem ) AS INT
        IF __VfpScanMatch( aTarget[ nElement ], uSearch, lIgnoreCase, lExact )
            IF lReturnRow .AND. nCols > 0
                RETURN (DWORD) ( ( nElement - 1 ) / nCols + 1 )
            ENDIF
            RETURN (DWORD) nElement
        ENDIF
    NEXT
    RETURN 0

/// <summary>Compares an array element with the ASCAN search value, the VFP way.</summary>
INTERNAL FUNCTION __VfpScanMatch( uValue AS USUAL, uSearch AS USUAL, lIgnoreCase AS LOGIC, lExact AS LOGIC ) AS LOGIC
    IF IsString( uValue ) .AND. IsString( uSearch )
        LOCAL cValue  := (STRING) uValue AS STRING
        LOCAL cSearch := (STRING) uSearch AS STRING
        LOCAL comparison := iif( lIgnoreCase, StringComparison.OrdinalIgnoreCase, StringComparison.Ordinal ) AS StringComparison
        IF lExact
            RETURN String.Equals( cValue:TrimEnd(), cSearch:TrimEnd(), comparison )
        ENDIF
        // EXACT OFF: the element begins with the search value
        RETURN cValue:StartsWith( cSearch, comparison )
    ENDIF
    IF UsualType( uValue ) != UsualType( uSearch ) .AND. ! ( IsNumeric( uValue ) .AND. IsNumeric( uSearch ) )
        RETURN FALSE
    ENDIF
    RETURN uValue == uSearch

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/asort/*" />
[FoxProFunction("ASORT", FoxFunctionCategory.Array, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION ASort(aTarget AS ARRAY, nStart := NIL AS USUAL, nCount := NIL AS USUAL, cbOrder := NIL AS USUAL) AS ARRAY
    RETURN XSharp.RT.Functions.ASort(aTarget, nStart, nCount, cbOrder)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/iif/*" />
// [FoxProFunction("IIF", FoxFunctionCategory.General, FoxEngine.LanguageCore, FoxFunctionStatus.Stub, FoxCriticality.High)];
// FUNCTION Iif(cond AS LOGIC, trueExpr AS USUAL, falseExpr AS USUAL) AS USUAL
    // RETURN IIF(cond, trueExpr, falseExpr)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/isalpha/*" />
[FoxProFunction("ISALPHA", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION IsAlpha(pszString AS STRING) AS LOGIC
    RETURN XSharp.Core.Functions.IsAlpha(pszString)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/isdigit/*" />
[FoxProFunction("ISDIGIT", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION IsDigit(pszString AS STRING) AS LOGIC
    RETURN XSharp.Core.Functions.IsDigit(pszString)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/islower/*" />
[FoxProFunction("ISLOWER", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION IsLower(pszString AS STRING) AS LOGIC
     RETURN XSharp.Core.Functions.IsLower(pszString)

/// <include file="VfpDocs.xml" path="Runtimefunctions/isupper/*" />
[FoxProFunction("ISUPPER", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Low)];
FUNCTION IsUpper(pszString AS STRING) AS LOGIC
    RETURN XSharp.Core.Functions.IsUpper(pszString)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/like/*" />
[FoxProFunction("LIKE", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION Like(sWildCard AS STRING, sSource AS STRING) AS LOGIC
    RETURN XSharp.Core.Functions.Like(sWildCard, sSource)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/memlines/*" />
[FoxProFunction("MEMLINES", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION MemLines(cString AS STRING) AS DWORD
    RETURN XSharp.Core.Functions.MemLines(cString)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/mline/*" />
[FoxProFunction("MLINE", FoxFunctionCategory.StringAndCharacter, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION MLine(cString AS STRING, nLine AS DWORD, nOffset := 0 AS DWORD) AS STRING
    RETURN XSharp.Core.Functions.MLine(cString, nLine)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/objnum/*" />
[FoxProFunction("OBJNUM", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.NotSupported, FoxCriticality.Low)];
FUNCTION ObjNum(ObjectName AS STRING) AS INT
    THROW NotImplementedException{}

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/objvar/*" />
[FoxProFunction("OBJVAR", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.NotSupported, FoxCriticality.Low)];
FUNCTION ObjVar(ObjectName AS STRING) AS STRING
    THROW NotImplementedException{}

