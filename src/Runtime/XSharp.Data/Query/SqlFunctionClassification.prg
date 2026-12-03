//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Query

/// <summary>
/// Conservative classification of deterministic, side-effect-free VFP scalar
/// functions shared by query optimization and SQL expression analysis.
/// Unrecognized functions, user-defined functions, and state/time/workarea
/// functions remain classified as potentially volatile.
/// </summary>
PUBLIC STATIC CLASS SqlFunctionClassification

    PRIVATE STATIC INITONLY PureFunctions AS HashSet<STRING>

    STATIC CONSTRUCTOR
        PureFunctions := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        // String functions
        AddNames(<STRING>{ ;
            "UPPER", "LOWER", "ALLTRIM", "LTRIM", "RTRIM", "TRIM", ;
            "LEFT", "RIGHT", "SUBSTR", "LEN", "PADR", "PADL", "PADC", ;
            "SPACE", "REPLICATE", "STUFF", "STRTRAN", "CHRTRAN", ;
            "AT", "ATC", "RAT", "OCCURS", "CHR", "ASC", "STR", "VAL", ;
            "TRANSFORM", "PROPER" })
        // Numeric functions
        AddNames(<STRING>{ ;
            "ABS", "INT", "ROUND", "FLOOR", "CEILING", "MOD", "SIGN", ;
            "MIN", "MAX", "SQRT", "EXP", "LOG", "LOG10" })
        // Deterministic date/time extraction & formatting functions
        AddNames(<STRING>{ ;
            "YEAR", "MONTH", "DAY", "DOW", "CDOW", "CMONTH", "GOMONTH", ;
            "DTOC", "DTOS", "TTOD", "DTOT", "HOUR", "MINUTE", "SEC", ;
            "CTOD", "CTOT" })
        // Null, conditional & character-class functions
        AddNames(<STRING>{ ;
            "ISNULL", "NVL", "EVL", "EMPTY", "IIF", "ICASE", "INLIST", "BETWEEN", ;
            "VARTYPE", "ISBLANK", "ISALPHA", "ISDIGIT", "ISLOWER", "ISUPPER" })
        RETURN

    PRIVATE STATIC METHOD AddNames(names AS STRING[]) AS VOID
        FOREACH VAR name IN names
            PureFunctions:Add(name)
        NEXT
        RETURN

    /// <summary>
    /// Returns TRUE when the given function name and argument count identify a
    /// known deterministic, side-effect-free VFP scalar function.
    /// </summary>
    PUBLIC STATIC METHOD IsPureFunction(functionName AS STRING, argCount := -1 AS INT) AS LOGIC
        IF String.IsNullOrWhiteSpace(functionName)
            RETURN FALSE
        ENDIF
        LOCAL normalized := functionName:Trim() AS STRING
        IF PureFunctions:Contains(normalized)
            RETURN TRUE
        ENDIF
        // DATE(y, m, d) and DATETIME(y, m, d, ...) are deterministic constructors;
        // 0-argument DATE() / DATETIME() depend on the system clock and stay volatile.
        IF String.Equals(normalized, "DATE", StringComparison.OrdinalIgnoreCase)
            RETURN argCount == 3
        ENDIF
        IF String.Equals(normalized, "DATETIME", StringComparison.OrdinalIgnoreCase)
            RETURN argCount >= 3
        ENDIF
        RETURN FALSE

    /// <summary>
    /// Returns TRUE when the AST function-call node invokes a known pure VFP function.
    /// Callers still inspect child arguments for volatility.
    /// </summary>
    PUBLIC STATIC METHOD IsPureFunction(call AS SqlFunctionCallExpressionContext) AS LOGIC
        IF call == NULL .OR. call:FunctionToken == NULL
            RETURN FALSE
        ENDIF
        LOCAL argCount := IIF(call:Exprs != NULL, call:Exprs:Count, 0) AS INT
        RETURN IsPureFunction(call:FunctionToken:Text, argCount)

END CLASS

END NAMESPACE
