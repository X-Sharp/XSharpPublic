//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Parsers

/// <summary>Parses expressions without expanding macros, resolving names or executing host code.</summary>
PUBLIC PARTIAL CLASS ExpressionParser
    PRIVATE CONST MaxNesting := 128 AS INT
    INTERNAL _list AS XTokenList
    INTERNAL STATIC INITONLY logicalWords AS Dictionary<STRING, XTokenType>

    STATIC CONSTRUCTOR
        logicalWords := Dictionary<STRING, XTokenType>{StringComparer.OrdinalIgnoreCase}
        logicalWords:Add("AND", XTokenType.AND)
        logicalWords:Add("OR", XTokenType.OR)
        logicalWords:Add("NOT", XTokenType.NOT)
        logicalWords:Add("XOR", XTokenType.LOGIC_XOR)
        RETURN

    /// <summary>Reads one complete expression. On invalid input the result is null.</summary>
    PUBLIC STATIC METHOD TryParse(source AS STRING, expression OUT SqlExpressionContext) AS LOGIC
        RETURN TryParseSource(source, FALSE, OUT expression)

    INTERNAL STATIC METHOD TryParseBlock(source AS STRING, expression OUT SqlExpressionContext) AS LOGIC
        RETURN TryParseSource(source, TRUE, OUT expression)

    PRIVATE STATIC METHOD TryParseSource(source AS STRING, block AS LOGIC, expression OUT SqlExpressionContext) AS LOGIC
        expression := NULL
        IF String.IsNullOrWhiteSpace(source)
            RETURN FALSE
        ENDIF
        VAR tokens := XBaseLexer{source, TRUE}:AllTokens()
        VAR previous := XTokenType.EOF
        VAR offset := 0
        FOREACH VAR token IN tokens
            // Do not silently drop host comments or continuations.
            IF token:Start > offset
                IF !IsWhitespace(source, offset, token:Start)
                    RETURN FALSE
                ENDIF
                token:Leadingws := source:Substring(offset, token:Start - offset)
            ENDIF
            offset := token:Start + token:Length
            IF token:Type == XTokenType.ID .AND. previous != XTokenType.ALIAS .AND. previous != XTokenType.DOT .AND. ;
               logicalWords:TryGetValue(token:StrValue, OUT VAR kind)
                token:Type := kind
            ELSE
                token:Type := XLexer.ExpressionOperator(token:Type)
            ENDIF
            previous := token:Type
        NEXT
        IF !IsWhitespace(source, offset, source:Length)
            RETURN FALSE
        ENDIF
        TRY
            VAR parser := ExpressionParser{XTokenList{tokens}}
            IF block .AND. !(parser:Expect(XTokenType.LCURLY) .AND. ;
                (parser:Expect(XTokenType.PIPEPIPE) .OR. (parser:Expect(XTokenType.PIPE) .AND. parser:Expect(XTokenType.PIPE))))
                RETURN FALSE
            ENDIF
            VAR result := parser:ReadExpression()
            IF (block .AND. !parser:Expect(XTokenType.RCURLY)) .OR. !parser:Eoi()
                RETURN FALSE
            ENDIF
            expression := result
            RETURN TRUE
        CATCH AS ArgumentException
            RETURN FALSE
        END TRY

    PRIVATE STATIC METHOD IsWhitespace(source AS STRING, first AS INT, limit AS INT) AS LOGIC
        FOR VAR i := first TO limit - 1
            IF source[i] != c' ' .AND. source[i] != c'\t'
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

#region Properties and Methods that are delegated to the XSharpTokenList type
    INTERNAL PROPERTY La1 AS XTokenType => _list:La1
    INTERNAL PROPERTY La2 AS XTokenType => _list:La2
    INTERNAL PROPERTY La3 AS XTokenType => _list:La3
    INTERNAL PROPERTY Lt1 AS XToken => _list:Lt1
    INTERNAL PROPERTY Lt2 AS XToken => _list:Lt2
    INTERNAL PROPERTY Lt3 AS XToken => _list:Lt3
    INTERNAL PROPERTY LastToken AS XToken => _list:LastReadToken
    INTERNAL METHOD La(nToken AS LONG) AS LONG => _list:La(nToken)
    INTERNAL METHOD Lt(nToken AS LONG) AS XToken => _list:Lt(nToken)
    INTERNAL METHOD Eoi() AS LOGIC => _list:Eoi()
    INTERNAL METHOD Eos() AS LOGIC => _list:Eos()
    INTERNAL METHOD Promote(t AS XTokenType) AS VOID => _list:Promote(1, t)
    INTERNAL METHOD Promote(nToken AS LONG, t AS XTokenType) AS VOID => _list:Promote(nToken, t)
    INTERNAL METHOD Consume() AS VOID =>_list:Consume()
    INTERNAL METHOD ConsumeAndGet() AS XToken => _list:ConsumeAndGet()
    INTERNAL METHOD ConsumeAndGetAny(nTypes PARAMS XTokenType[]) AS XToken => _list:ConsumeAndGetAny(nTypes)
    INTERNAL METHOD ConsumeAndGetText() AS STRING => _list:ConsumeAndGetText()
    INTERNAL METHOD Expect(nType AS XTokenType) AS LOGIC => _list:Expect(nType)
    INTERNAL METHOD ExpectAny(nTypes PARAMS XTokenType[]) AS LOGIC => _list:ExpectAny(nTypes)
    INTERNAL METHOD ExpectAndGet(nType AS XTokenType, t OUT XToken) AS LOGIC => _list:ExpectAndGet(nType, OUT t)
    INTERNAL METHOD Matches(nType AS XTokenType) AS LOGIC => _list:La1 == nType
    INTERNAL METHOD Matches(nTypes PARAMS XTokenType[]) AS LOGIC => _list:Matches(nTypes)
    INTERNAL METHOD PushBack() AS VOID => _list:PushBack()
    INTERNAL METHOD ReadLine() AS VOID => _list:ReadLine()
    INTERNAL METHOD ExpectOnThisLine(nType as XTokenType) AS LOGIC
        return _list:ExpectOnThisLine(nType)

#endregion

    INTERNAL CONSTRUCTOR(tokens as XTokenList)
        // Bound recursion before descending into parentheses, calls or subqueries.
        IF tokens:La(MaxNesting + 1) != XTokenType.EOF
            LOCAL depth := 0 AS INT
            LOCAL prefixes := 0 AS INT
            LOCAL offset := 1 AS INT
            DO WHILE tokens:La(offset) != XTokenType.EOF
                VAR kind := tokens:La(offset)
                IF kind == XTokenType.LPAREN
                    depth++
                ELSEIF kind == XTokenType.RPAREN
                    depth--
                ENDIF
                IF kind == XTokenType.NOT .OR. kind == XTokenType.EXCLAMATIONMARK .OR. ;
                   kind == XTokenType.PLUS .OR. kind == XTokenType.MINUS
                    prefixes++
                ELSE
                    prefixes := 0
                ENDIF
                IF depth > MaxNesting .OR. prefixes > MaxNesting
                    THROW ArgumentException{"SQL nesting is too deep", "SQLParser"}
                ENDIF
                offset++
            ENDDO
        ENDIF
        _list := tokens
        RETURN

END CLASS
END NAMESPACE
