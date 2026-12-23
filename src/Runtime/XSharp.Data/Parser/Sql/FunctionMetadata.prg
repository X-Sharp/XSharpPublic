//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

BEGIN NAMESPACE XSharp.Parsers

INTERNAL STATIC CLASS SqlFunctionMetadata
    // A pure function can still require the host macro compiler. Only the SQL
    // evaluator's own functions have an arity here (a minimum for INLIST).
    INTERNAL STATIC METHOD SqlScalarArity(tokenType AS XTokenType) AS INT
        SWITCH tokenType
        CASE XTokenType.ISNULL
        CASE XTokenType.FN_DTOT
        CASE XTokenType.FN_TTOD
            RETURN 1
        CASE XTokenType.INLIST
        CASE XTokenType.FN_ROUND
            RETURN 2
        CASE XTokenType.BETWEEN
            RETURN 3
        END SWITCH
        RETURN 0

    INTERNAL STATIC METHOD IsSqlScalar(call AS SqlFunctionCallExpressionContext) AS LOGIC
        RETURN call:FunctionToken != NULL .AND. SqlScalarArity(call:FunctionToken:Type) != 0

    INTERNAL STATIC METHOD IsPureFunction(tokenType AS XTokenType, argCount AS INT) AS LOGIC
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
END CLASS

END NAMESPACE
