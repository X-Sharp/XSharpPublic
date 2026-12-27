//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

BEGIN NAMESPACE XSharp.Parsers

INTERNAL STATIC CLASS SqlFunctionMetadata
    INTERNAL STATIC METHOD IsConditional(kind AS XTokenType) AS LOGIC
        RETURN kind == XTokenType.FN_IIF .OR. kind == XTokenType.FN_ICASE

    // IIF and ICASE conditions do not contribute to the result type or nullability.
    INTERNAL STATIC METHOD IsValueArgument(tokenType AS XTokenType, index AS INT, count AS INT) AS LOGIC
        IF tokenType == XTokenType.FN_IIF
            RETURN index > 0
        ENDIF
        RETURN tokenType != XTokenType.FN_ICASE .OR. (index % 2) == 1 .OR. index == count - 1

    INTERNAL STATIC METHOD IsKnownNullPropagatingFunction(tokenType AS XTokenType) AS LOGIC
        SWITCH tokenType
        CASE XTokenType.FN_UPPER
        CASE XTokenType.FN_LOWER
        CASE XTokenType.FN_PROPER
        CASE XTokenType.FN_ALLTRIM
        CASE XTokenType.FN_LTRIM
        CASE XTokenType.FN_RTRIM
        CASE XTokenType.FN_TRIM
        CASE XTokenType.FN_LEFT
        CASE XTokenType.FN_RIGHT
        CASE XTokenType.FN_SUBSTR
        CASE XTokenType.FN_PADR
        CASE XTokenType.FN_PADL
        CASE XTokenType.FN_PADC
        CASE XTokenType.FN_SPACE
        CASE XTokenType.FN_REPLICATE
        CASE XTokenType.FN_CHR
        CASE XTokenType.FN_STR
        CASE XTokenType.FN_DTOS
        CASE XTokenType.FN_DTOC
        CASE XTokenType.FN_CTOD
        CASE XTokenType.FN_STOD
        CASE XTokenType.FN_CTOT
        CASE XTokenType.FN_GOMONTH
        CASE XTokenType.FN_LEN
        CASE XTokenType.FN_VAL
        CASE XTokenType.FN_INT
        CASE XTokenType.FN_ROUND
        CASE XTokenType.FN_ABS
        CASE XTokenType.FN_FLOOR
        CASE XTokenType.FN_CEILING
        CASE XTokenType.FN_MOD
        CASE XTokenType.FN_SIGN
        CASE XTokenType.FN_YEAR
        CASE XTokenType.FN_MONTH
        CASE XTokenType.FN_DAY
        CASE XTokenType.FN_DOW
        CASE XTokenType.FN_WEEK
        CASE XTokenType.FN_HOUR
        CASE XTokenType.FN_MINUTE
        CASE XTokenType.FN_SEC
        CASE XTokenType.FN_ASC
        CASE XTokenType.FN_AT
        CASE XTokenType.FN_ATC
        CASE XTokenType.FN_RAT
        CASE XTokenType.FN_OCCURS
        CASE XTokenType.BETWEEN
        CASE XTokenType.FN_STUFF
        CASE XTokenType.FN_STRTRAN
        CASE XTokenType.FN_SQRT
        CASE XTokenType.FN_EXP
        CASE XTokenType.FN_LOG
        CASE XTokenType.FN_LOG10
        CASE XTokenType.FN_CDOW
        CASE XTokenType.FN_CMONTH
        CASE XTokenType.FN_DATE
        CASE XTokenType.FN_DATETIME
        CASE XTokenType.FN_LIKE
        CASE XTokenType.MIN
        CASE XTokenType.MAX
            RETURN TRUE
        END SWITCH
        RETURN FALSE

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
