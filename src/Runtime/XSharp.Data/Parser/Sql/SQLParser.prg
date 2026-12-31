//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Linq
USING System.Collections.Generic
USING System.Text
using XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers
/// <include file="XSharp.Data.Docs.xml" path="doc/SQLParser/*" />
PARTIAL CLASS SQLParser
    PRIVATE CONST MaxNesting := 128 AS INT
    PRIVATE _list as XTokenList
    PRIVATE _Error as STRING
    PRIVATE _parsingOrderBy AS LOGIC
    PRIVATE _parsingProjection AS LOGIC
    PRIVATE _xbasePredicate AS LOGIC
    PROPERTY Error as STRING GET _Error

    METHOD SetError(message as STRING) AS VOID
        SELF:SetError(message, Lt1)
    METHOD SetError(message as STRING, token as XToken) AS VOID
        IF token == NULL
            _Error := message+" at end of input"
        ELSE
            _Error := message+", found '" + token:Text+"' at position "+token:Start:ToString()
        ENDIF
        RETURN

#region Properties and Methods that are delegated to the XSharpTokenList type
    PRIVATE PROPERTY La1 AS XTokenType => _list:La1
    PRIVATE PROPERTY La2 AS XTokenType => _list:La2
    PRIVATE PROPERTY La3 AS XTokenType => _list:La3
    PRIVATE PROPERTY Lt1 AS XToken => _list:Lt1
    PRIVATE PROPERTY Lt2 AS XToken => _list:Lt2
    PRIVATE PROPERTY Lt3 AS XToken => _list:Lt3
    PRIVATE PROPERTY LastToken AS XToken => _list:LastReadToken
    PRIVATE METHOD La(nToken AS LONG) AS LONG => _list:La(nToken)
    PRIVATE METHOD Lt(nToken AS LONG) AS XToken => _list:Lt(nToken)
    PRIVATE METHOD Eoi() AS LOGIC => _list:Eoi()
    PRIVATE METHOD Eos() AS LOGIC => _list:Eos()
    PRIVATE METHOD Promote(t AS XTokenType) AS VOID => _list:Promote(1, t)
    PRIVATE METHOD Promote(nToken AS LONG, t AS XTokenType) AS VOID => _list:Promote(nToken, t)
    PRIVATE METHOD Consume() AS VOID =>_list:Consume()
    PRIVATE METHOD ConsumeAndGet() AS XToken => _list:ConsumeAndGet()
    PRIVATE METHOD ConsumeAndGetAny(nTypes PARAMS XTokenType[]) AS XToken => _list:ConsumeAndGetAny(nTypes)
    PRIVATE METHOD ConsumeAndGetText() AS STRING => _list:ConsumeAndGetText()
    PRIVATE METHOD Expect(nType AS XTokenType) AS LOGIC => _list:Expect(nType)
    PRIVATE METHOD ExpectAny(nTypes PARAMS XTokenType[]) AS LOGIC => _list:ExpectAny(nTypes)
    PRIVATE METHOD ExpectAndGet(nType AS XTokenType, t OUT XToken) AS LOGIC => _list:ExpectAndGet(nType, OUT t)
    PRIVATE METHOD Matches(nType AS XTokenType) AS LOGIC => _list:La1 == nType
    PRIVATE METHOD Matches(nTypes PARAMS XTokenType[]) AS LOGIC => _list:Matches(nTypes)
    PRIVATE METHOD PushBack() AS VOID => _list:PushBack()
    PRIVATE METHOD ReadLine() AS VOID => _list:ReadLine()
    PRIVATE METHOD ExpectOnThisLine(nType as XTokenType) AS LOGIC
        return _list:ExpectOnThisLine(nType)

#endregion

    CONSTRUCTOR(tokens as XTokenList)
        // Subqueries can create new parsers. Check the original token stream
        // before descending, including nested SELECTs and function arguments.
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
                IF kind == XTokenType.NOT .OR. kind == XTokenType.PLUS .OR. kind == XTokenType.MINUS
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

    PUBLIC STATIC METHOD FromCommand(command AS STRING) AS SQLParser
        RETURN SQLParser{XTokenList{XSqlLexer{ExpandCommandMacros(command)}:AllTokens()}}

    INTERNAL STATIC METHOD ParseCompleteExpression(tokens AS XTokenList, xbasePredicate := FALSE AS LOGIC) AS SqlExpressionContext
        VAR parser := SQLParser{tokens}
        parser:_xbasePredicate := xbasePredicate
        VAR expression := parser:ParseExpressionContext()
        RETURN IIF(parser:Eoi() .AND. String.IsNullOrEmpty(parser:Error), expression, NULL)

    INTERNAL STATIC METHOD ParseStoredRule(source AS STRING) AS SqlExpressionContext
        TRY
            RETURN ParseCompleteExpression(XTokenList{XSqlLexer{ExpandCommandMacros(source), TRUE}:AllTokens()})
        CATCH AS ArgumentException
            RETURN NULL
        END TRY

    INTERNAL METHOD ParseCommandName(name OUT STRING) AS LOGIC
        // INSERT passes individual field names through the same resolver as tables.
        SELF:TryPromoteIdentifier()
        RETURN SELF:ParseTableName(OUT name) .AND. SELF:Eos()

    PRIVATE STATIC METHOD IsKeywordName(token AS XToken) AS LOGIC
        // Dotted operators and .NULL. share token types with their bare spellings.
        RETURN token != NULL .AND. token:Type:IsSqlKeyword() .AND. ;
            !String.IsNullOrEmpty(token:StrValue) .AND. token:StrValue[0] != c'.'

    PRIVATE METHOD TryPromoteIdentifier(offset := 1 AS INT) AS LOGIC
        VAR token := SELF:Lt(offset)
        IF token != NULL .AND. token:Type == XTokenType.ID
            RETURN TRUE
        ENDIF
        IF !IsKeywordName(token)
            RETURN FALSE
        ENDIF
        SELF:Promote(offset, XTokenType.ID)
        RETURN TRUE

    PRIVATE METHOD ExpectColumnName(name OUT XToken) AS LOGIC
        SELF:TryPromoteIdentifier()
        RETURN SELF:ExpectAndGet(XTokenType.ID, OUT name)

    // VFP reserves these words for clauses in both SET targets and implicit aliases.
    PRIVATE METHOD TryBareColumnName() AS LOGIC
        SWITCH SELF:La1
        CASE XTokenType.ID
            RETURN TRUE
        CASE XTokenType.AS
        CASE XTokenType.DISTINCT
        CASE XTokenType.FROM
        CASE XTokenType.GROUP
        CASE XTokenType.HAVING
        CASE XTokenType.INTO
        CASE XTokenType.JOIN
        CASE XTokenType.ON
        CASE XTokenType.ORDER
        CASE XTokenType.SET
        CASE XTokenType.TO
        CASE XTokenType.UNION
        CASE XTokenType.VALUES
        CASE XTokenType.WHERE
            RETURN FALSE
        END SWITCH
        RETURN SELF:TryPromoteIdentifier()

    PRIVATE METHOD ParseIdentifierName(name OUT STRING, column := FALSE AS LOGIC) AS LOGIC
        IF SELF:Matches(XTokenType.ID) .OR. (column .AND. SELF:TryPromoteIdentifier())
            name := SELF:ConsumeAndGetText()
            RETURN TRUE
        ENDIF
        IF SELF:Matches(XTokenType.LPAREN) .AND. SELF:ParseTableName(OUT name)
            VAR tokens := XSqlLexer{name}:AllTokens()
            IF tokens:Count == 1 .AND. tokens[0]:Text == name .AND. ;
               (tokens[0]:Type == XTokenType.ID .OR. (column .AND. IsKeywordName(tokens[0])))
                RETURN TRUE
            ENDIF
        ELSE
            name := NULL
        ENDIF
        SELF:SetError("Expected a single SQL identifier")
        RETURN FALSE

    PRIVATE METHOD TokensAsString(tokens AS IList<XToken>, lAddTrivia := TRUE AS LOGIC) AS STRING
        LOCAL sb AS StringBuilder
        IF (tokens == NULL .or. tokens:Count == 0)
            RETURN ""
        ENDIF
        sb := StringBuilder{}

        FOREACH t AS XToken IN tokens
            IF t:HasTrivia .AND. lAddTrivia
                sb:Append(t:Leadingws)
            ENDIF
            sb:Append(t:Text)
        NEXT
        RETURN sb:ToString():Trim()

    METHOD ParseTableName( name OUT STRING) AS LOGIC
        name := ""
        IF SELF:ExpectAndGet(XTokenType.ID, out var id)
            name := id:Text
            if (name:StartsWith(e"\"") .and. name:EndsWith(e"\""))
                name := name:Substring(1, name:Length - 2)
            ENDIF
            RETURN TRUE
        ENDIF
        IF SELF:ExpectAndGet(XTokenType.STRING_CONST, out var str)
            name := str:Text
            IF name:Length >= 2 .AND. name:StartsWith("'") .AND. name:EndsWith("'")
                name := name:Substring(1, name:Length - 2):Replace("''", "'")
            ENDIF
            RETURN TRUE
        ENDIF
        IF SELF:ExpectAndGet(XTokenType.LPAREN, OUT VAR opening)
            VAR tokens := List<XToken>{}
            LOCAL depth := 1 AS INT
            DO WHILE !SELF:Eos()
                VAR token := SELF:ConsumeAndGet()
                IF token:Type == XTokenType.LPAREN
                    depth++
                ELSEIF token:Type == XTokenType.RPAREN
                    depth--
                    IF depth == 0
                        IF tokens:Count > 0
                            VAR expression := MCompile(SELF:TokensAsString(tokens, TRUE))
                            IF expression != NULL
                                VAR value := expression:Eval()
                                IF IsString(value) .AND. !String.IsNullOrWhiteSpace((STRING)value)
                                    name := (STRING)value
                                    RETURN TRUE
                                ENDIF
                            ENDIF
                        ENDIF
                        SELF:SetError("SQL name requires a character expression", opening)
                        RETURN FALSE
                    ENDIF
                ENDIF
                tokens:Add(token)
            ENDDO
            SELF:SetError("Expected ')' after SQL name expression", opening)
            RETURN FALSE
        ENDIF
        SELF:SetError("Expected TableName", SELF:Lt1 )
        RETURN FALSE

END CLASS
END NAMESPACE
