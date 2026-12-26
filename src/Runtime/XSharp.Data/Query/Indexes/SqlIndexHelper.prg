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

PUBLIC ENUM SqlIndexMatchKind
    MEMBER None := 0
    MEMBER SimpleField := 1
    MEMBER Expression := 2
    MEMBER CompositePrefix := 3
END ENUM

PUBLIC CLASS SqlIndexTagMatch
    PUBLIC OrderNumber AS LONG
    PUBLIC MatchKind AS SqlIndexMatchKind
    PUBLIC KeyType AS INT
    PUBLIC KeySize AS INT
    PUBLIC PrefixWidth AS INT
    PUBLIC IsNotDeletedFiltered AS LOGIC
    PUBLIC KeyCodeBlock AS ICodeblock
    INTERNAL ExpressionType AS STRING
    INTERNAL TypedSeek AS LOGIC
END CLASS

/// <summary>
/// Shared index-order inspection and equality duplicate-run seek utilities
/// used by both QueryOptimizer and join index lookup plans.
/// </summary>
PUBLIC PARTIAL STATIC CLASS SqlIndexHelper

    INTERNAL STATIC METHOD GetOrderIntDirect(oRdd AS IRdd, nOrdinal AS DWORD, info := NULL AS DbOrderInfo) AS LONG
        info ??= DbOrderInfo{}
        VAR raw := oRdd:OrderInfo(nOrdinal, info)
        IF raw == NULL .AND. info:Result != NULL
            raw := info:Result
        ENDIF
        IF raw == NULL .OR. raw IS DBNull
            RETURN 0
        ENDIF
        RETURN Convert.ToInt32(raw)

    PRIVATE STATIC METHOD TryValidateOrderBase(orderNumber AS LONG, allowNotDeletedFilter AS LOGIC, ;
        keyExpression OUT STRING, isNotDeletedFiltered OUT LOGIC) AS LOGIC
        keyExpression := NULL
        isNotDeletedFiltered := FALSE
        IF orderNumber <= 0
            RETURN FALSE
        ENDIF
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd IS IDbIndexCapabilities VAR caps
            IF !caps:HasCompleteOrderCoverage((INT)orderNumber, allowNotDeletedFilter, OUT isNotDeletedFiltered)
                RETURN FALSE
            ENDIF
            VAR exprInfo := DbOrderInfo{}
            exprInfo:Order := orderNumber
            VAR rawExprObj := oRdd:OrderInfo(DBOI_EXPRESSION, exprInfo)
            IF rawExprObj == NULL .OR. rawExprObj IS DBNull
                RETURN FALSE
            ENDIF
            VAR exprText := rawExprObj:ToString():Trim()
            IF String.IsNullOrWhiteSpace(exprText)
                RETURN FALSE
            ENDIF
            keyExpression := exprText
            RETURN TRUE
        ENDIF
        VAR isUnique := (USUAL)DbOrderInfo(DBOI_UNIQUE, "", orderNumber)
        IF !IsNil(isUnique) .AND. !isUnique:IsNull .AND. (LOGIC)isUnique
            RETURN FALSE
        ENDIF
        VAR isCustom := (USUAL)DbOrderInfo(DBOI_CUSTOM, "", orderNumber)
        IF !IsNil(isCustom) .AND. !isCustom:IsNull .AND. (LOGIC)isCustom
            RETURN FALSE
        ENDIF
        VAR rawKeyExpression := (USUAL)DbOrderInfo(DBOI_EXPRESSION, "", orderNumber)
        VAR condition := (USUAL)DbOrderInfo(DBOI_CONDITION, "", orderNumber)
        VAR scopeTop := (USUAL)DbOrderInfo(DBOI_SCOPETOP, "", orderNumber, NIL)
        VAR scopeBottom := (USUAL)DbOrderInfo(DBOI_SCOPEBOTTOM, "", orderNumber, NIL)
        IF IsNil(rawKeyExpression) .OR. rawKeyExpression:IsNull .OR. ;
           String.IsNullOrWhiteSpace(rawKeyExpression:ToString()) .OR. ;
           (!IsNil(scopeTop) .AND. !scopeTop:IsNull) .OR. ;
           (!IsNil(scopeBottom) .AND. !scopeBottom:IsNull)
            RETURN FALSE
        ENDIF
        IF !IsNil(condition) .AND. !condition:IsNull .AND. !String.IsNullOrWhiteSpace(condition:ToString())
            IF !allowNotDeletedFilter .OR. !IsNotDeletedCondition(condition:ToString())
                RETURN FALSE
            ENDIF
            isNotDeletedFiltered := TRUE
        ENDIF
        keyExpression := rawKeyExpression:ToString():Trim()
        RETURN TRUE

    /// <summary>
    /// Returns TRUE when the given orderNumber in the currently selected workarea
    /// is a non-unique, unfiltered, unscoped simple-field key matching fieldName.
    /// </summary>
    // Typed seeks use ordinary RDD values. They never authorize CDX byte keys,
    // prefix comparisons, or eliding the SQL residual predicate.
    INTERNAL STATIC METHOD FindTypedOrder(rdd AS IRdd, fieldPos AS INT) AS SqlIndexTagMatch
        IF !SqlRddDrivers.Capabilities(rdd):HasFlag(SqlRddCapabilities.TypedSeek) .OR. ;
            !SqlSourceStability.IsStableFieldSource(rdd) .OR. fieldPos <= 0
            RETURN NULL
        ENDIF
        VAR field := rdd:GetField(fieldPos)
        IF field == NULL .OR. field:IsNullable .OR. field:Flags:HasFlag(DBFFieldFlags.Binary) .OR. ;
            !(field:FieldType == DbFieldType.Date .OR. (field:FieldType == DbFieldType.Number .AND. ;
              field:Decimals == 0 .AND. field:Length <= 9 .AND. RuntimeState.FloatDelta == 0))
            RETURN NULL
        ENDIF
        VAR orders := GetOrderIntDirect(rdd, DBOI_ORDERCOUNT)
        FOR VAR number := 1 TO orders
            IF !IsSimpleFieldOrderNumber(number, field:Name) .OR. (LOGIC)DbOrderInfo(DBOI_ISDESC, "", number)
                LOOP
            ENDIF
            VAR keyType := (INT)DbOrderInfo(DBOI_KEYTYPE, "", number)
            VAR length := (INT)DbOrderInfo(DBOI_KEYSIZE, "", number)
            IF length != field:Length .OR. (INT)DbOrderInfo(DBOI_KEYDEC, "", number) != 0 .OR. ;
               !IIF(field:FieldType == DbFieldType.Date, keyType == (INT)__UsualType.Date, ;
                    keyType == (INT)__UsualType.Long .OR. keyType == (INT)__UsualType.Float)
                LOOP
            ENDIF
            RETURN SqlIndexTagMatch{}{OrderNumber := number, MatchKind := SqlIndexMatchKind.SimpleField, ;
                KeyType := keyType, KeySize := length, TypedSeek := TRUE}
        NEXT
        RETURN NULL

    PRIVATE STATIC METHOD IsSimpleFieldOrderNumber(orderNumber AS LONG, fieldName AS STRING) AS LOGIC
        IF !TryValidateOrderBase(orderNumber, FALSE, OUT VAR keyExpression, OUT VAR _)
            RETURN FALSE
        ENDIF
        RETURN String.Equals(keyExpression, fieldName:Trim(), StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD TokenizeMeaningful(exprText AS STRING) AS List<XToken>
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
    PUBLIC STATIC METHOD IsNotDeletedCondition(condition AS STRING) AS LOGIC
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

    PRIVATE STATIC METHOD CanonicalizeTokens(tokens AS List<XToken>, tableName AS STRING, wholeKey := FALSE AS LOGIC) AS STRING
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

    PRIVATE STATIC METHOD TryExtractLeadingConcatSegment(tokens AS List<XToken>, leadingTokens OUT List<XToken>) AS LOGIC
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

    INTERNAL STATIC METHOD SupportsBinaryKeyOptimization(oRdd AS IRdd) AS LOGIC
        RETURN oRdd IS IDbIndexCapabilities VAR caps .AND. caps:SupportsBinaryKeyOptimization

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

    PRIVATE STATIC METHOD AllReferencedFieldsNonNullableNonBinary(tokens AS List<XToken>, wholeKey := FALSE AS LOGIC) AS LOGIC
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
                IF !(wholeKey .AND. tok:Type == XTokenType.ID) .AND. !SqlFunctionClassification.IsPureFunction(tok:Type, argCount)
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
            IF fieldInfo == NULL .OR. ;
               ((LONG)fieldInfo:Flags & ((LONG)DBFFieldFlags.Nullable | (LONG)DBFFieldFlags.Binary)) != 0
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD CreateTagMatch(orderNumber AS LONG, matchKind AS SqlIndexMatchKind, ;
        keyType AS INT, keySize AS INT, prefixWidth AS INT, isNotDeletedFiltered AS LOGIC) AS SqlIndexTagMatch
        VAR tagMatch := SqlIndexTagMatch{}
        tagMatch:OrderNumber := orderNumber
        tagMatch:MatchKind := matchKind
        tagMatch:KeyType := keyType
        tagMatch:KeySize := keySize
        tagMatch:PrefixWidth := prefixWidth
        tagMatch:IsNotDeletedFiltered := isNotDeletedFiltered
        VAR rawCb := DbOrderInfo(DBOI_SETCODEBLOCK, "", orderNumber)
        IF rawCb IS ICodeblock VAR cb
            tagMatch:KeyCodeBlock := cb
        ENDIF
        RETURN tagMatch

    PRIVATE STATIC METHOD TryMatchOrderCandidate(orderNumber AS LONG, tableName AS STRING, ;
        canonicalExpr AS STRING, isSimpleField AS LOGIC, expectedPrefixWidth AS INT, ;
        isDeletedExpr AS LOGIC, allowNotDeletedFilter AS LOGIC, wholeKey AS LOGIC, ;
        candidate OUT SqlIndexTagMatch, priority OUT INT) AS LOGIC
        candidate := NULL
        priority := 0
        IF !TryValidateOrderBase(orderNumber, allowNotDeletedFilter, OUT VAR rawKeyExpr, OUT VAR isNotDeletedFiltered)
            RETURN FALSE
        ENDIF
        VAR tagTokens := TokenizeMeaningful(rawKeyExpr)
        IF tagTokens:Count == 0
            RETURN FALSE
        ENDIF

        LOCAL keyTypeObj := (USUAL)DbOrderInfo(DBOI_KEYTYPE, "", orderNumber) AS USUAL
        LOCAL keySizeObj := (USUAL)DbOrderInfo(DBOI_KEYSIZE, "", orderNumber) AS USUAL
        LOCAL keyType := IIF(!IsNil(keyTypeObj) .AND. !keyTypeObj:IsNull, (INT)keyTypeObj, 0) AS INT
        LOCAL keySize := IIF(!IsNil(keySizeObj) .AND. !keySizeObj:IsNull, (INT)keySizeObj, 0) AS INT

        LOCAL tagCanonical := CanonicalizeTokens(tagTokens, tableName, wholeKey) AS STRING
        IF String.Equals(tagCanonical, canonicalExpr, IIF(wholeKey, StringComparison.Ordinal, StringComparison.OrdinalIgnoreCase))
            IF isSimpleField
                candidate := CreateTagMatch(orderNumber, SqlIndexMatchKind.SimpleField, ;
                    keyType, keySize, expectedPrefixWidth, isNotDeletedFiltered)
                priority := IIF(isNotDeletedFiltered, 3, 4)
                RETURN TRUE
            ENDIF
            IF isDeletedExpr
                IF keyType != (INT)__UsualType.Logic .OR. keySize != 1
                    RETURN FALSE
                ENDIF
                candidate := CreateTagMatch(orderNumber, SqlIndexMatchKind.Expression, ;
                    keyType, keySize, 1, isNotDeletedFiltered)
                priority := IIF(isNotDeletedFiltered, 3, 4)
                RETURN TRUE
            ENDIF
            // CDX stores numeric expressions in eight bytes, including integer results.
            LOCAL fieldType AS STRING
            DO CASE
            CASE keyType == (INT)__UsualType.String .AND. keySize > 0 .AND. IsMachineTagCollation(orderNumber)
                fieldType := "C"
            CASE wholeKey .AND. (keyType == (INT)__UsualType.Long .OR. keyType == (INT)__UsualType.Float) .AND. keySize == 8
                fieldType := "N"
            CASE wholeKey .AND. keyType == (INT)__UsualType.Date .AND. keySize == 8
                fieldType := "D"
            CASE wholeKey .AND. keyType == (INT)__UsualType.Logic .AND. keySize == 1
                fieldType := "L"
            OTHERWISE
                RETURN FALSE
            ENDCASE
            IF (expectedPrefixWidth > 0 .AND. keySize != expectedPrefixWidth) .OR. ;
               !AllReferencedFieldsNonNullableNonBinary(tagTokens, wholeKey)
                RETURN FALSE
            ENDIF
            candidate := CreateTagMatch(orderNumber, SqlIndexMatchKind.Expression, ;
                keyType, keySize, keySize, isNotDeletedFiltered)
            candidate:ExpressionType := fieldType
            priority := IIF(isNotDeletedFiltered, 3, 4)
            RETURN TRUE
        ENDIF

        // Composite-key leading prefix match (e.g. Dept + Code or UPPER(Dept) + STR(Id, 5))
        IF !isDeletedExpr .AND. expectedPrefixWidth > 0 .AND. ;
           keyType == (INT)__UsualType.String .AND. keySize > expectedPrefixWidth .AND. ;
           IsMachineTagCollation(orderNumber) .AND. ;
           TryExtractLeadingConcatSegment(tagTokens, OUT VAR leadingTokens) .AND. ;
           AllReferencedFieldsNonNullableNonBinary(tagTokens)
            LOCAL leadingCanonical := CanonicalizeTokens(leadingTokens, tableName) AS STRING
            IF String.Equals(leadingCanonical, canonicalExpr, StringComparison.OrdinalIgnoreCase)
                candidate := CreateTagMatch(orderNumber, SqlIndexMatchKind.CompositePrefix, ;
                    keyType, keySize, expectedPrefixWidth, isNotDeletedFiltered)
                priority := IIF(isNotDeletedFiltered, 1, 2)
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    /// <summary>
    /// Rushmore-style tag discovery supporting exact simple-field, expression
    /// (UPPER/LOWER/DTOS/LEFT/PADR/DELETED()), composite leading-prefix (A + B),
    /// and optional FOR !DELETED() tags (when SET DELETED ON).
    /// Prefers exact unfiltered matches over filtered or composite-prefix matches,
    /// and prefers the currently active order on ties.
    /// </summary>
    PUBLIC STATIC METHOD FindMatchingOrder(tableName AS STRING, canonicalExpr AS STRING, ;
        isSimpleField AS LOGIC, expectedPrefixWidth AS INT, isDeletedExpr AS LOGIC, ;
        requireUnfilteredWorkarea := FALSE AS LOGIC, allowNotDeletedFilter := FALSE AS LOGIC) AS SqlIndexTagMatch
        RETURN FindMatchingOrder(tableName, canonicalExpr, isSimpleField, expectedPrefixWidth, isDeletedExpr, ;
            requireUnfilteredWorkarea, allowNotDeletedFilter, FALSE)

    INTERNAL STATIC METHOD FindMatchingOrder(tableName AS STRING, canonicalExpr AS STRING, ;
        isSimpleField AS LOGIC, expectedPrefixWidth AS INT, isDeletedExpr AS LOGIC, ;
        requireUnfilteredWorkarea AS LOGIC, allowNotDeletedFilter AS LOGIC, wholeKey AS LOGIC) AS SqlIndexTagMatch
        IF String.IsNullOrWhiteSpace(canonicalExpr)
            RETURN NULL
        ENDIF
        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR areaScope, OUT VAR oRdd)
            RETURN NULL
        ENDIF
        TRY
            IF !SupportsBinaryKeyOptimization(oRdd)
                RETURN NULL
            ENDIF
            IF requireUnfilteredWorkarea .AND. IsWorkareaFilterActive(oRdd)
                RETURN NULL
            ENDIF
            LOCAL bestMatch := NULL AS SqlIndexTagMatch
            LOCAL bestPriority := 0 AS INT
            LOCAL activeOrder := GetOrderIntDirect(oRdd, DBOI_NUMBER) AS LONG
            IF activeOrder > 0 .AND. ;
               TryMatchOrderCandidate(activeOrder, tableName, canonicalExpr, isSimpleField, ;
                   expectedPrefixWidth, isDeletedExpr, allowNotDeletedFilter, wholeKey, OUT VAR activeCandidate, OUT VAR activePriority)
                bestMatch := activeCandidate
                bestPriority := activePriority
                IF bestPriority == 4
                    RETURN bestMatch
                ENDIF
            ENDIF
            LOCAL orderCount := GetOrderIntDirect(oRdd, DBOI_ORDERCOUNT) AS LONG
            FOR LOCAL orderNumber := 1 AS LONG TO orderCount
                IF orderNumber == activeOrder
                    LOOP
                ENDIF
                IF TryMatchOrderCandidate(orderNumber, tableName, canonicalExpr, isSimpleField, ;
                    expectedPrefixWidth, isDeletedExpr, allowNotDeletedFilter, wholeKey, OUT VAR candidate, OUT VAR priority)
                    IF priority > bestPriority
                        bestMatch := candidate
                        bestPriority := priority
                        IF bestPriority == 4
                            RETURN bestMatch
                        ENDIF
                    ENDIF
                ENDIF
            NEXT
            RETURN bestMatch
        CATCH ex AS Exception
            IF SqlErrors.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            areaScope:Restore()
        END TRY

    // The calling optimizer scope restores the previous order after the seek.
    INTERNAL STATIC METHOD TryActivateCoveredOrder(tagMatch AS SqlIndexTagMatch, savedOrder AS LONG, ;
        recordCount AS LONG) AS LOGIC
        VAR rdd := RuntimeState.DataSession:CurrentWorkarea
        IF tagMatch:OrderNumber == savedOrder
            IF SqlWorkarea.CurrentOrder(rdd) != savedOrder
                RETURN FALSE
            ENDIF
        ELSEIF !SqlWorkarea.TrySetOrder(rdd, tagMatch:OrderNumber, TRUE)
            RETURN FALSE
        ENDIF
        RETURN HasValidKeyCoverage(tagMatch, recordCount)

    /// <summary>
    /// Verifies in O(1) via IDbIndexCapabilities (falling back to metadata checks on non-capability RDDs)
    /// that the active matched tag covers all visible records without scanning index pages.
    /// </summary>
    PUBLIC STATIC METHOD HasValidKeyCoverage(tagMatch AS SqlIndexTagMatch, recordCount AS LONG) AS LOGIC
        IF tagMatch == NULL .OR. tagMatch:OrderNumber <= 0 .OR. recordCount < 0
            RETURN FALSE
        ENDIF
        IF tagMatch:IsNotDeletedFiltered .AND. !SetDeleted()
            RETURN FALSE
        ENDIF
        TRY
            VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
            IF oRdd IS IDbIndexCapabilities VAR caps
                IF !caps:HasCompleteOrderCoverage((INT)tagMatch:OrderNumber, tagMatch:IsNotDeletedFiltered, OUT VAR isNotDeleted)
                    RETURN FALSE
                ENDIF
                RETURN !tagMatch:IsNotDeletedFiltered .OR. isNotDeleted
            ENDIF
            IF !tagMatch:IsNotDeletedFiltered
                RETURN HasCompleteKeyCoverage(tagMatch:OrderNumber, recordCount)
            ENDIF
            IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != tagMatch:OrderNumber
                RETURN FALSE
            ENDIF
            VAR keyCount := (USUAL)DbOrderInfo(DBOI_KEYCOUNT, "", tagMatch:OrderNumber)
            IF IsNil(keyCount) .OR. keyCount:IsNull
                RETURN FALSE
            ENDIF
            LOCAL count := (LONG)keyCount AS LONG
            RETURN count >= 0 .AND. count <= recordCount
        CATCH ex AS Exception
            IF SqlErrors.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN FALSE
        END TRY

    PRIVATE STATIC METHOD IsWorkareaFilterActive(oRdd AS IRdd) AS LOGIC
        RETURN oRdd IS Workarea VAR workarea .AND. workarea:HasActiveFilter

    /// <summary>
    /// Rushmore-style tag discovery: returns the 1-based order number of any open
    /// non-unique, unfiltered, unscoped simple-field index matching fieldName
    /// (preferring the currently active order), or 0 if none is eligible.
    /// </summary>
    PUBLIC STATIC METHOD FindSimpleFieldOrder(tableName AS STRING, fieldName AS STRING, ;
        requireUnfilteredWorkarea := FALSE AS LOGIC) AS LONG
        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR areaScope, OUT VAR oRdd)
            RETURN 0
        ENDIF
        TRY
            IF !SupportsBinaryKeyOptimization(oRdd)
                RETURN 0
            ENDIF
            IF requireUnfilteredWorkarea .AND. IsWorkareaFilterActive(oRdd)
                RETURN 0
            ENDIF
            LOCAL activeOrder := GetOrderIntDirect(oRdd, DBOI_NUMBER) AS LONG
            IF IsSimpleFieldOrderNumber(activeOrder, fieldName)
                RETURN activeOrder
            ENDIF
            LOCAL orderCount := GetOrderIntDirect(oRdd, DBOI_ORDERCOUNT) AS LONG
            FOR LOCAL orderNumber := 1 AS LONG TO orderCount
                IF orderNumber == activeOrder
                    LOOP
                ENDIF
                IF IsSimpleFieldOrderNumber(orderNumber, fieldName)
                    RETURN orderNumber
                ENDIF
            NEXT
            RETURN 0
        CATCH ex AS Exception
            IF SqlErrors.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN 0
        FINALLY
            areaScope:Restore()
        END TRY

    /// <summary>
    /// Returns TRUE when both the active runtime FoxPro collation and the
    /// index tag's stored collation use default MACHINE ordering.
    /// </summary>
    PUBLIC STATIC METHOD IsMachineTagCollation(orderNumber AS LONG) AS LOGIC
        IF !XSharp.Data.Sql.SqlKeySemantics.IsMachineCollation()
            RETURN FALSE
        ENDIF
        VAR tagCollation := (USUAL)DbOrderInfo(DBOI_COLLATION, "", orderNumber)
        IF !IsNil(tagCollation) .AND. !tagCollation:IsNull
            LOCAL collationName := tagCollation:ToString() AS STRING
            IF !String.IsNullOrEmpty(collationName) .AND. ;
               !String.Equals(collationName, "MACHINE", StringComparison.OrdinalIgnoreCase)
                RETURN FALSE
            ENDIF
        ENDIF
        RETURN TRUE

    /// <summary>
    /// Verifies that the active orderNumber in the currently selected, unfiltered
    /// workarea covers every physical record (DBOI_KEYCOUNT == recordCount with
    /// SET DELETED OFF). Restores SET DELETED before returning.
    /// </summary>
    PUBLIC STATIC METHOD HasCompleteKeyCoverage(orderNumber AS LONG, recordCount AS LONG) AS LOGIC
        IF orderNumber <= 0 .OR. recordCount < 0
            RETURN FALSE
        ENDIF
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd IS IDbIndexCapabilities VAR caps
            RETURN caps:HasCompleteOrderCoverage((INT)orderNumber, FALSE, OUT VAR _)
        ENDIF
        // NTX key counting can navigate after an unchecked GoCold. Surface a
        // pending write failure before asking the driver to count the order.
        RuntimeState.LastRddError := NULL
        IF !oRdd:GoCold()
            SqlWorkarea.ThrowRddError("Save index source", oRdd:Alias)
        ENDIF
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        TRY
            SetDeleted(FALSE)
            IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != orderNumber
                RETURN FALSE
            ENDIF
            VAR keyCount := (USUAL)DbOrderInfo(DBOI_KEYCOUNT, "", orderNumber)
            IF IsNil(keyCount) .OR. keyCount:IsNull
                RETURN FALSE
            ENDIF
            RETURN (LONG)keyCount == recordCount
        CATCH ex AS Exception
            IF SqlErrors.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN FALSE
        FINALLY
            SetDeleted(savedDeleted)
        END TRY

END CLASS

END NAMESPACE
