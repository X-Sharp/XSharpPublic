//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Query

/// <summary>
/// Conservative classification of deterministic, side-effect-free VFP scalar
/// functions shared by query optimization and SQL expression analysis.
/// Unrecognized functions, user-defined functions, and state/time/workarea
/// functions remain classified as potentially volatile.
/// </summary>
PUBLIC STATIC CLASS SqlFunctionClassification

    /// <summary>
    /// Returns TRUE when the given promoted function token type and argument count
    /// identify a known deterministic, side-effect-free VFP scalar function.
    /// </summary>
    PUBLIC STATIC METHOD IsPureFunction(tokenType AS XTokenType, argCount := -1 AS INT) AS LOGIC
        IF tokenType:IsPureFunctionToken() .OR. ;
           tokenType == XTokenType.ISNULL .OR. tokenType == XTokenType.INLIST .OR. ;
           tokenType == XTokenType.BETWEEN .OR. ;
           tokenType == XTokenType.MIN .OR. tokenType == XTokenType.MAX
            RETURN TRUE
        ENDIF
        // DATE(y, m, d) and DATETIME(y, m, d, ...) are deterministic constructors;
        // 0-argument DATE() / DATETIME() depend on the system clock and stay volatile.
        IF tokenType == XTokenType.FN_DATE
            RETURN argCount == 3
        ENDIF
        IF tokenType == XTokenType.FN_DATETIME
            RETURN argCount >= 3
        ENDIF
        RETURN FALSE

    /// <summary>
    /// Returns TRUE when the given function name and argument count identify a
    /// known deterministic, side-effect-free VFP scalar function.
    /// </summary>
    PUBLIC STATIC METHOD IsPureFunction(functionName AS STRING, argCount := -1 AS INT) AS LOGIC
        IF String.IsNullOrWhiteSpace(functionName)
            RETURN FALSE
        ENDIF
        RETURN IsPureFunction(SQLParser.LookupFunction(functionName:Trim()), argCount)

    /// <summary>
    /// Returns TRUE when the AST function-call node invokes a known pure VFP function.
    /// Callers still inspect child arguments for volatility.
    /// </summary>
    PUBLIC STATIC METHOD IsPureFunction(call AS SqlFunctionCallExpressionContext) AS LOGIC
        IF call == NULL .OR. call:FunctionToken == NULL
            RETURN FALSE
        ENDIF
        LOCAL argCount := IIF(call:Exprs != NULL, call:Exprs:Count, 0) AS INT
        RETURN IsPureFunction(call:FunctionToken:Type, argCount)

END CLASS

END NAMESPACE
