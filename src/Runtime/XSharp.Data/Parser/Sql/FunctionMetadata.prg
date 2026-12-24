//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

BEGIN NAMESPACE XSharp.Parsers

INTERNAL STATIC CLASS SqlFunctionMetadata
    // A pure function can still require the host macro compiler. Only the SQL
    // evaluator's own functions have an argument count range here.
    INTERNAL STATIC METHOD TryGetSqlScalarArity(tokenType AS XTokenType, minimum OUT INT, maximum OUT INT) AS LOGIC
        SWITCH tokenType
        CASE XTokenType.ISNULL
        CASE XTokenType.FN_ISBLANK
        CASE XTokenType.FN_DTOT
        CASE XTokenType.FN_TTOD
            minimum := 1
        CASE XTokenType.FN_NVL
        CASE XTokenType.FN_EVL
        CASE XTokenType.FN_ROUND
            minimum := 2
        CASE XTokenType.FN_MOD
            minimum := 2
            maximum := 2
            RETURN RuntimeState.Dialect == XSharpDialect.FoxPro
        CASE XTokenType.FN_IIF
        CASE XTokenType.BETWEEN
            minimum := 3
        CASE XTokenType.FN_VARTYPE
            minimum := 1
            maximum := 2
            RETURN TRUE
        CASE XTokenType.INLIST
        CASE XTokenType.FN_ICASE
            minimum := 2
            maximum := System.Int32.MaxValue
            RETURN TRUE
        OTHERWISE
            minimum := 0
            maximum := 0
            RETURN FALSE
        END SWITCH
        maximum := minimum
        RETURN TRUE

    INTERNAL STATIC METHOD IsSqlScalar(call AS SqlFunctionCallExpressionContext) AS LOGIC
        RETURN call:FunctionToken != NULL .AND. TryGetSqlScalarArity(call:FunctionToken:Type, OUT VAR _, OUT VAR _)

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
