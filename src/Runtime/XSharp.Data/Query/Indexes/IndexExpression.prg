//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Sql
USING System.Collections.Generic
USING System.Text
USING XSharp
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL STATIC CLASS SqlIndexExpression
    INTERNAL STATIC PROPERTY Trusted AS LOGIC GET RuntimeState.SqlOptimizeExpressionIndexes .AND. RuntimeState.SqlTrustExpressionIndexes

    INTERNAL STATIC METHOD TokenizeMeaningful(exprText AS STRING) AS List<XToken>
        VAR result := List<XToken>{}
        IF String.IsNullOrWhiteSpace(exprText)
            RETURN result
        ENDIF
        VAR tokens := XSqlLexer{exprText}:AllTokens()
        FOREACH VAR tok IN tokens
            IF tok:Type != XTokenType.EOS .AND. tok:Type != XTokenType.EOF
                result:Add(tok)
            ENDIF
        NEXT
        SQLParser.PromoteFunctionTokens(result)
        RETURN result

    PRIVATE STATIC METHOD UnwrapOuterParens(tokens AS List<XToken>) AS List<XToken>
        LOCAL startIdx := 0 AS INT
        LOCAL endIdx := tokens:Count - 1 AS INT
        DO WHILE startIdx < endIdx .AND. tokens[startIdx]:Type == XTokenType.LPAREN .AND. ;
                 tokens[endIdx]:Type == XTokenType.RPAREN
            LOCAL depth := 0 AS INT
            LOCAL wrapsEntire := TRUE AS LOGIC
            FOR LOCAL i := startIdx AS INT TO endIdx - 1
                IF tokens[i]:Type == XTokenType.LPAREN
                    depth++
                ELSEIF tokens[i]:Type == XTokenType.RPAREN
                    depth--
                    IF depth == 0
                        wrapsEntire := FALSE
                        EXIT
                    ENDIF
                ENDIF
            NEXT
            IF !wrapsEntire
                EXIT
            ENDIF
            startIdx++
            endIdx--
        ENDDO
        IF startIdx == 0 .AND. endIdx == tokens:Count - 1
            RETURN tokens
        ENDIF
        VAR slice := List<XToken>{endIdx - startIdx + 1}
        FOR LOCAL i := startIdx AS INT TO endIdx
            slice:Add(tokens[i])
        NEXT
        RETURN slice

    /// <summary>
    /// Returns TRUE when condition is a canonical !DELETED() / NOT DELETED() / .NOT. DELETED() filter.
    /// </summary>
    INTERNAL STATIC METHOD IsNotDeletedCondition(condition AS STRING) AS LOGIC
        VAR tokens := UnwrapOuterParens(TokenizeMeaningful(condition))
        IF tokens:Count != 4
            RETURN FALSE
        ENDIF
        LOCAL opType := tokens[0]:Type AS XTokenType
        IF opType != XTokenType.NOT .AND. opType != XTokenType.EXCLAMATIONMARK .AND. opType != XTokenType.LOGIC_NOT
            RETURN FALSE
        ENDIF
        RETURN tokens[1]:Type == XTokenType.FN_DELETED .AND. ;
               tokens[2]:Type == XTokenType.LPAREN .AND. ;
               tokens[3]:Type == XTokenType.RPAREN

    INTERNAL STATIC METHOD ExpressionKey(source AS STRING, tableName AS STRING) AS STRING
        RETURN CanonicalizeTokens(TokenizeMeaningful(source), tableName, TRUE)

    INTERNAL STATIC METHOD CanonicalizeTokens(tokens AS List<XToken>, tableName AS STRING, wholeKey := FALSE AS LOGIC) AS STRING
        tokens := UnwrapOuterParens(tokens)
        VAR sb := StringBuilder{}
        LOCAL i := 0 AS INT
        DO WHILE i < tokens:Count
            IF i + 2 < tokens:Count .AND. ;
               (tokens[i + 1]:Type == XTokenType.DOT .OR. tokens[i + 1]:Type == XTokenType.ALIAS)
                LOCAL qualifier := tokens[i]:Text AS STRING
                IF !String.IsNullOrEmpty(tableName) .AND. String.Equals(qualifier, tableName, StringComparison.OrdinalIgnoreCase)
                    i += 2
                    LOOP
                ENDIF
            ENDIF
            VAR token := tokens[i]
            IF wholeKey
                // Keep token boundaries and literal case significant, including in merged ranges.
                VAR text := token:Text
                IF (token:Type == XTokenType.ID .AND. (Char.IsLetter(text[0]) .OR. text[0] == c'_')) .OR. ;
                   token:Type:IsFunctionToken() .OR. token:Type:IsSqlKeyword()
                    text := text:ToUpperInvariant()
                ENDIF
                sb:Append((INT)token:Type):Append(c':'):Append(text:Length):Append(c':'):Append(text)
            ELSE
                sb:Append(token:Text:ToUpperInvariant())
            ENDIF
            i++
        ENDDO
        RETURN sb:ToString()

    INTERNAL STATIC METHOD TryExtractLeadingConcatSegment(tokens AS List<XToken>, leadingTokens OUT List<XToken>) AS LOGIC
        leadingTokens := NULL
        tokens := UnwrapOuterParens(tokens)
        LOCAL depth := 0 AS INT
        FOR LOCAL i := 0 AS INT TO tokens:Count - 1
            VAR tokType := tokens[i]:Type
            IF tokType == XTokenType.LPAREN
                depth++
            ELSEIF tokType == XTokenType.RPAREN
                depth--
                IF depth < 0
                    RETURN FALSE
                ENDIF
            ELSEIF tokType == XTokenType.PLUS .AND. depth == 0 .AND. i > 0 .AND. i < tokens:Count - 1
                leadingTokens := List<XToken>{i}
                FOR LOCAL j := 0 AS INT TO i - 1
                    leadingTokens:Add(tokens[j])
                NEXT
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD CountCallArguments(tokens AS List<XToken>, openParenIndex AS INT) AS INT
        IF openParenIndex + 1 >= tokens:Count
            RETURN -1
        ENDIF
        IF tokens[openParenIndex + 1]:Type == XTokenType.RPAREN
            RETURN 0
        ENDIF
        LOCAL depth := 1 AS INT
        LOCAL commas := 0 AS INT
        FOR LOCAL j := openParenIndex + 1 AS INT TO tokens:Count - 1
            VAR t := tokens[j]:Type
            IF t == XTokenType.LPAREN
                depth++
            ELSEIF t == XTokenType.RPAREN
                depth--
                IF depth == 0
                    RETURN commas + 1
                ENDIF
            ELSEIF t == XTokenType.COMMA .AND. depth == 1
                commas++
            ENDIF
        NEXT
        RETURN -1

    INTERNAL STATIC METHOD AllReferencedFieldsNonNullableNonBinary(tokens AS List<XToken>, wholeKey := FALSE AS LOGIC) AS LOGIC
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL
            RETURN FALSE
        ENDIF
        FOR LOCAL i := 0 AS INT TO tokens:Count - 1
            VAR tok := tokens[i]
            IF wholeKey .AND. tok:Type == XTokenType.ID .AND. tok:Text[0] == c'"'
                LOOP
            ENDIF
            // A whole-key opt-in can trust an application function. Prefixes still require
            // known pure functions throughout the key, including its unmatched suffix.
            IF i + 1 < tokens:Count .AND. tokens[i + 1]:Type == XTokenType.LPAREN .AND. ;
               (tok:Type:IsFunctionToken() .OR. tok:Type == XTokenType.ID .OR. tok:Type:IsSqlKeyword())
                IF tok:Type == XTokenType.NOT .OR. tok:Type == XTokenType.AND .OR. tok:Type == XTokenType.OR
                    LOOP
                ENDIF
                LOCAL argCount := CountCallArguments(tokens, i + 1) AS INT
                IF !(wholeKey .AND. Trusted .AND. tok:Type == XTokenType.ID) .AND. !SqlFunctionClassification.IsPureFunction(tok:Type, argCount)
                    RETURN FALSE
                ENDIF
                LOOP
            ENDIF
            IF tok:Type != XTokenType.ID .AND. !tok:Type:IsSqlKeyword()
                LOOP
            ENDIF
            // Reject memory-variable (m.) or cross-workarea qualifiers; allow only self-table alias qualifiers.
            IF i + 1 < tokens:Count .AND. ;
               (tokens[i + 1]:Type == XTokenType.DOT .OR. tokens[i + 1]:Type == XTokenType.ALIAS)
                IF String.Equals(tok:Text, "M", StringComparison.OrdinalIgnoreCase) .OR. ;
                   !String.Equals(tok:Text, oRdd:Alias, StringComparison.OrdinalIgnoreCase)
                    RETURN FALSE
                ENDIF
                LOOP
            ENDIF
            // Ignore logical operator/literal keywords in expressions.
            IF tok:Type == XTokenType.AND .OR. tok:Type == XTokenType.OR .OR. ;
               tok:Type == XTokenType.NOT .OR. tok:Type == XTokenType.LOGIC_AND .OR. ;
               tok:Type == XTokenType.LOGIC_OR .OR. tok:Type == XTokenType.LOGIC_NOT .OR. ;
               tok:Type == XTokenType.TRUE_CONST .OR. tok:Type == XTokenType.FALSE_CONST .OR. ;
               tok:Type == XTokenType.NULL
                LOOP
            ENDIF
            LOCAL fieldPos := oRdd:FieldIndex(tok:Text) AS LONG
            IF fieldPos <= 0
                // Unknown identifier (e.g. memory variable or external symbol): index key is not local/immutable.
                RETURN FALSE
            ENDIF
            VAR fieldInfo := oRdd:GetField(fieldPos)
            // Integer storage is binary by definition. It still participates in numeric expression tags.
            IF fieldInfo == NULL .OR. fieldInfo:IsNullable .OR. ;
               (fieldInfo:Flags:HasFlag(DBFFieldFlags.Binary) .AND. !(wholeKey .AND. fieldInfo:FieldType == DbFieldType.Integer))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE
END CLASS

END NAMESPACE
