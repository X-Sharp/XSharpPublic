//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING System.Linq
USING System.Text
USING XSharp.Data.Query
USING XSharp.Data.Sql
using XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers

PARTIAL CLASS SQLParser
    STATIC specialFunctions AS Dictionary<STRING, XTokenType>
    STATIC aggregateFunctions AS Dictionary<STRING, XTokenType>
    STATIC scalarFunctions AS Dictionary<STRING, XTokenType>
    STATIC promotedWords AS Dictionary<STRING, XTokenType>
    STATIC castTypeTokens AS Dictionary<STRING, XTokenType>
    STATIC CONSTRUCTOR
        specialFunctions := Dictionary<STRING, XTokenType>{StringComparer.OrdinalIgnoreCase}
        FOR VAR i := XTokenType.FIRST_FUNCTION+1 TO XTokenType.LAST_FUNCTION-1
            VAR name := System.Enum.GetName(TYPEOF(XTokenType), i)
            specialFunctions:Add(name, i)
        NEXT
        specialFunctions:Add("BETWEEN", XTokenType.BETWEEN)
        aggregateFunctions := Dictionary<STRING, XTokenType>{StringComparer.OrdinalIgnoreCase}
        FOR VAR i := XTokenType.FIRST_AGGREGATE+1 TO XTokenType.LAST_AGGREGATE-1
            VAR name := System.Enum.GetName(TYPEOF(XTokenType), i)
            aggregateFunctions:Add(name, i)
        NEXT
        scalarFunctions := Dictionary<STRING, XTokenType>{StringComparer.OrdinalIgnoreCase}
        FOR VAR i := XTokenType.FIRST_PURE_FUNCTION+1 TO XTokenType.LAST_PURE_FUNCTION-1
            VAR name := System.Enum.GetName(TYPEOF(XTokenType), i)
            scalarFunctions:Add(name:Substring(3), i)
        NEXT
        FOR VAR i := XTokenType.FIRST_VOLATILE_FUNCTION+1 TO XTokenType.LAST_VOLATILE_FUNCTION-1
            VAR name := System.Enum.GetName(TYPEOF(XTokenType), i)
            scalarFunctions:Add(name:Substring(3), i)
        NEXT
        promotedWords := Dictionary<STRING, XTokenType>{StringComparer.OrdinalIgnoreCase}
        promotedWords:Add("ANY", XTokenType.ANY)
        promotedWords:Add("ESCAPE", XTokenType.ESCAPE)
        promotedWords:Add("ALL", XTokenType.ALL)
        promotedWords:Add("SOME", XTokenType.SOME)
        promotedWords:Add("TRUE", XTokenType.TRUE_CONST)
        promotedWords:Add("FALSE", XTokenType.FALSE_CONST)
        promotedWords:Add("FALS", XTokenType.FALSE_CONST)
        FOR VAR i := XTokenType.FIRST_PROMOTED_WORD+1 TO XTokenType.LAST_PROMOTED_WORD-1
            VAR name := System.Enum.GetName(TYPEOF(XTokenType), i)
            promotedWords:Add(name, i)
        NEXT
        castTypeTokens := Dictionary<STRING, XTokenType>{StringComparer.OrdinalIgnoreCase}
        castTypeTokens:Add("C", XTokenType.TYPE_CHAR)
        castTypeTokens:Add("CHAR", XTokenType.TYPE_CHAR)
        castTypeTokens:Add("CHARACTER", XTokenType.TYPE_CHAR)
        castTypeTokens:Add("V", XTokenType.TYPE_VARCHAR)
        castTypeTokens:Add("VARCHAR", XTokenType.TYPE_VARCHAR)
        castTypeTokens:Add("N", XTokenType.TYPE_NUMERIC)
        castTypeTokens:Add("NUM", XTokenType.TYPE_NUMERIC)
        castTypeTokens:Add("NUMERIC", XTokenType.TYPE_NUMERIC)
        castTypeTokens:Add("I", XTokenType.TYPE_INTEGER)
        castTypeTokens:Add("INT", XTokenType.TYPE_INTEGER)
        castTypeTokens:Add("INTEGER", XTokenType.TYPE_INTEGER)
        castTypeTokens:Add("F", XTokenType.TYPE_FLOAT)
        castTypeTokens:Add("FLOAT", XTokenType.TYPE_FLOAT)
        castTypeTokens:Add("B", XTokenType.TYPE_DOUBLE)
        castTypeTokens:Add("DOUBLE", XTokenType.TYPE_DOUBLE)
        castTypeTokens:Add("Y", XTokenType.TYPE_CURRENCY)
        castTypeTokens:Add("CURRENCY", XTokenType.TYPE_CURRENCY)
        castTypeTokens:Add("D", XTokenType.TYPE_DATE)
        castTypeTokens:Add("DATE", XTokenType.TYPE_DATE)
        castTypeTokens:Add("T", XTokenType.TYPE_DATETIME)
        castTypeTokens:Add("DATETIME", XTokenType.TYPE_DATETIME)
        castTypeTokens:Add("L", XTokenType.TYPE_LOGICAL)
        castTypeTokens:Add("LOGICAL", XTokenType.TYPE_LOGICAL)
        castTypeTokens:Add("M", XTokenType.TYPE_MEMO)
        castTypeTokens:Add("MEMO", XTokenType.TYPE_MEMO)
        RETURN

    // Keep these as identifiers until the source fields and variables are known.
    INTERNAL STATIC METHOD LookupLogicalConstant(name AS STRING) AS XTokenType
        IF name == NULL .OR. (name:Length != 4 .AND. name:Length != 5) .OR. ;
           !promotedWords:TryGetValue(name, OUT VAR kind) .OR. ;
           (kind != XTokenType.TRUE_CONST .AND. kind != XTokenType.FALSE_CONST)
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        // Only dialects with four-letter keyword abbreviations accept FALS.
        IF kind == XTokenType.FALSE_CONST .AND. name:Length == 4 .AND. ;
           RuntimeState.Dialect != XSharpDialect.FoxPro .AND. RuntimeState.Dialect != XSharpDialect.VO .AND. ;
           RuntimeState.Dialect != XSharpDialect.Harbour
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        RETURN kind

    STATIC METHOD LookupSpecialFunction(strValue AS STRING) AS XTokenType
        IF specialFunctions:TryGetValue(strValue, OUT VAR number)
            RETURN number
        ENDIF
        RETURN XTokenType.UNRECOGNIZED

    STATIC METHOD LookupAggregateFunction(strValue AS STRING) AS XTokenType
        IF aggregateFunctions:TryGetValue(strValue, OUT VAR number)
            RETURN number
        ENDIF
        RETURN XTokenType.UNRECOGNIZED

    STATIC METHOD LookupFunction(strValue AS STRING) AS XTokenType
        IF String.IsNullOrEmpty(strValue)
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        IF scalarFunctions:TryGetValue(strValue, OUT VAR fnType)
            RETURN fnType
        ENDIF
        IF specialFunctions:TryGetValue(strValue, OUT fnType)
            RETURN fnType
        ENDIF
        IF aggregateFunctions:TryGetValue(strValue, OUT fnType)
            RETURN fnType
        ENDIF
        RETURN XTokenType.UNRECOGNIZED

    STATIC METHOD PromoteFunctionTokens(tokens AS IList<XToken>) AS VOID
        IF tokens == NULL
            RETURN
        ENDIF
        FOR LOCAL i := 0 AS INT TO tokens:Count - 2
            IF tokens[i + 1]:Type != XTokenType.LPAREN
                LOOP
            ENDIF
            VAR tok := tokens[i]
            IF tok:Type != XTokenType.ID .AND. tok:Type != XTokenType.LIKE .AND. tok:Type != XTokenType.SELECT
                LOOP
            ENDIF
            VAR fnType := LookupFunction(tok:Text)
            IF fnType != XTokenType.UNRECOGNIZED
                tok:Type := fnType
            ENDIF
        NEXT
        RETURN

    PRIVATE METHOD IdentifierTokenType(nToken AS LONG, expectedType AS XTokenType) AS XTokenType
        VAR token := SELF:Lt(nToken)
        IF token == NULL .OR. token:Type != XTokenType.ID
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        IF promotedWords:TryGetValue(token:Text, OUT VAR matched) .AND. matched == expectedType
            RETURN matched
        ENDIF
        RETURN XTokenType.UNRECOGNIZED

    PRIVATE METHOD IdentifierTokenType(nToken AS LONG, types PARAMS XTokenType[]) AS XTokenType
        VAR token := SELF:Lt(nToken)
        IF token == NULL .OR. token:Type != XTokenType.ID
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        IF promotedWords:TryGetValue(token:Text, OUT VAR matched)
            FOREACH VAR candidate IN types
                IF matched == candidate
                    RETURN matched
                ENDIF
            NEXT
        ENDIF
        RETURN XTokenType.UNRECOGNIZED

    PRIVATE METHOD TryPromote(ot OUT XToken, expectedType AS XTokenType) AS LOGIC
        IF SELF:IdentifierTokenType(1, expectedType) != XTokenType.UNRECOGNIZED
            SELF:Promote(expectedType)
            ot := SELF:ConsumeAndGet()
            RETURN TRUE
        ENDIF
        ot := NULL
        RETURN FALSE

    PRIVATE METHOD TryPromote(ot OUT XToken, types PARAMS XTokenType[]) AS LOGIC
        VAR tokenType := SELF:IdentifierTokenType(1, types)
        IF tokenType != XTokenType.UNRECOGNIZED
            SELF:Promote(tokenType)
            ot := SELF:ConsumeAndGet()
            RETURN TRUE
        ENDIF
        ot := NULL
        RETURN FALSE

    PRIVATE METHOD TryConsumeFunction(ot OUT XToken, functions AS Dictionary<STRING, XTokenType>) AS LOGIC
        VAR token := SELF:Lt1
        IF token == NULL
            ot := NULL
            RETURN FALSE
        ENDIF
        IF token:Type != XTokenType.ID .OR. SELF:La2 != XTokenType.LPAREN
            ot := NULL
            RETURN FALSE
        ENDIF
        IF !functions:TryGetValue(token:Text, OUT VAR functionType)
            ot := NULL
            RETURN FALSE
        ENDIF
        SELF:Promote(functionType)
        ot := SELF:ConsumeAndGet()
        RETURN TRUE
END CLASS
END NAMESPACE
