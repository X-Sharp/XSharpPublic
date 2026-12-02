//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Text

/// <include file="VFPDocs.xml" path="Runtimefunctions/cpconvert/*" />
[FoxProFunction("CPCONVERT", FoxFunctionCategory.EnvironmentAndSystem, FoxEngine.RuntimeCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION CpConvert(nCurrentCodePage AS USUAL, nNewCodePage AS USUAL, cExpression AS USUAL) AS USUAL
    IF ! IsNumeric(nCurrentCodePage)
        THROW Error.ArgumentError(__FUNCTION__, nameof(nCurrentCodePage), "Expects Numeric", 1)
    ENDIF
    IF ! IsNumeric(nNewCodePage)
        THROW Error.ArgumentError(__FUNCTION__, nameof(nNewCodePage), "Expects Numeric", 2)
    ENDIF
    IF ! IsString(cExpression) .AND. ! IsBinary(cExpression)
        THROW Error.ArgumentError(__FUNCTION__, nameof(cExpression), "Expects String or Binary", 3)
    ENDIF

    // VFP drops the decimals of the code page numbers
    LOCAL nFrom := (LONG) Integer(nCurrentCodePage) AS LONG
    LOCAL nTo   := (LONG) Integer(nNewCodePage) AS LONG

    // When one of the code pages is 0, or both are the same, VFP returns
    // the expression as it is and does not check the numbers
    IF nFrom == 0 .OR. nTo == 0 .OR. nFrom == nTo
        RETURN cExpression
    ENDIF
    IF ! CodePageHelpers.IsSupported(nFrom)
        THROW Error.ArgumentError(__FUNCTION__, nameof(nCurrentCodePage), i"Code page number {nFrom} is invalid", 1)
    ENDIF
    IF ! CodePageHelpers.IsSupported(nTo)
        THROW Error.ArgumentError(__FUNCTION__, nameof(nNewCodePage), i"Code page number {nTo} is invalid", 2)
    ENDIF

    // A binary value comes back as binary, like in VFP
    IF IsBinary(cExpression)
        RETURN (BINARY) CodePageHelpers.Convert(nFrom, nTo, (BYTE[]) (BINARY) cExpression)
    ENDIF
    // The characters of a string are the bytes of the Windows code page
    VAR encWin := RuntimeState.WinEncoding
    RETURN encWin:GetString(CodePageHelpers.Convert(nFrom, nTo, encWin:GetBytes((STRING) cExpression)))
END FUNCTION

INTERNAL STATIC CLASS CodePageHelpers
    // The code pages that CPCONVERT() accepts in VFP.
    // 620 (Mazovia) and 895 (Kamenicky) are commented out because .NET has no encoding for them.
    PRIVATE STATIC INITONLY _codePages := <LONG>{437, /* 620, */ 737, 850, 852, 857, 861, 863, 865, 866, 874, ;
        /* 895, */ 932, 936, 949, 950, 1250, 1251, 1252, 1253, 1254, 1257, 10000, 10006, 10007, 10029} AS LONG[]

    INTERNAL STATIC METHOD IsSupported(nCodePage AS LONG) AS LOGIC
        RETURN System.Array.IndexOf(_codePages, nCodePage) >= 0
    END METHOD

    INTERNAL STATIC METHOD Convert(nFrom AS LONG, nTo AS LONG, aBytes AS BYTE[]) AS BYTE[]
        VAR encFrom := Encoding.GetEncoding(nFrom)
        VAR encTo   := Encoding.GetEncoding(nTo)
        // VFP does not translate the double byte code pages
        IF ! encFrom:IsSingleByte .OR. ! encTo:IsSingleByte
            RETURN aBytes
        ENDIF
        RETURN encTo:GetBytes(encFrom:GetString(aBytes))
    END METHOD
END CLASS
