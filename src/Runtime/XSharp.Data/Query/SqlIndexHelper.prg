//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING XSharp
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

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
END CLASS

/// <summary>
/// Shared index-order inspection and equality duplicate-run seek utilities
/// used by both QueryOptimizer and join index lookup plans.
/// </summary>
PUBLIC STATIC CLASS SqlIndexHelper

    PRIVATE STATIC METHOD TryValidateOrderBase(orderNumber AS LONG, allowNotDeletedFilter AS LOGIC, ;
        keyExpression OUT STRING, isNotDeletedFiltered OUT LOGIC) AS LOGIC
        keyExpression := NULL
        isNotDeletedFiltered := FALSE
        IF orderNumber <= 0
            RETURN FALSE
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
    PRIVATE STATIC METHOD IsSimpleFieldOrderNumber(orderNumber AS LONG, fieldName AS STRING) AS LOGIC
        LOCAL keyExpression AS STRING
        IF !TryValidateOrderBase(orderNumber, FALSE, OUT keyExpression, OUT VAR _)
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
        RETURN String.Equals(tokens[1]:Text, "DELETED", StringComparison.OrdinalIgnoreCase) .AND. ;
               tokens[2]:Type == XTokenType.LPAREN .AND. ;
               tokens[3]:Type == XTokenType.RPAREN

    PRIVATE STATIC METHOD CanonicalizeTokens(tokens AS List<XToken>, tableAlias AS STRING, tableName AS STRING) AS STRING
        tokens := UnwrapOuterParens(tokens)
        VAR sb := StringBuilder{}
        LOCAL i := 0 AS INT
        DO WHILE i < tokens:Count
            IF i + 2 < tokens:Count .AND. ;
               (tokens[i + 1]:Type == XTokenType.DOT .OR. tokens[i + 1]:Type == XTokenType.ALIAS)
                LOCAL qualifier := tokens[i]:Text AS STRING
                IF (!String.IsNullOrEmpty(tableAlias) .AND. String.Equals(qualifier, tableAlias, StringComparison.OrdinalIgnoreCase)) .OR. ;
                   (!String.IsNullOrEmpty(tableName) .AND. String.Equals(qualifier, tableName, StringComparison.OrdinalIgnoreCase))
                    i += 2
                    LOOP
                ENDIF
            ENDIF
            sb:Append(tokens[i]:Text:ToUpperInvariant())
            i++
        ENDDO
        RETURN sb:ToString()

    /// <summary>
    /// Normalizes an index or SQL expression into a whitespace-free uppercase token form,
    /// stripping optional single-table qualifiers matching tableAlias or tableName.
    /// </summary>
    PUBLIC STATIC METHOD CanonicalizeExpressionText(exprText AS STRING, ;
        tableAlias := NULL AS STRING, tableName := NULL AS STRING) AS STRING
        VAR tokens := TokenizeMeaningful(exprText)
        IF tokens:Count == 0
            RETURN ""
        ENDIF
        RETURN CanonicalizeTokens(tokens, tableAlias, tableName)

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

    PRIVATE STATIC METHOD AllReferencedFieldsNonNullableNonBinary(tokens AS List<XToken>) AS LOGIC
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL
            RETURN FALSE
        ENDIF
        FOR LOCAL i := 0 AS INT TO tokens:Count - 1
            VAR tok := tokens[i]
            IF tok:Type != XTokenType.ID .AND. ;
               !(tok:Type > XTokenType.FIRST_KEYWORD .AND. tok:Type < XTokenType.LAST_KEYWORD)
                LOOP
            ENDIF
            // Skip function names (immediately followed by '(')
            IF i + 1 < tokens:Count .AND. tokens[i + 1]:Type == XTokenType.LPAREN
                LOOP
            ENDIF
            // Skip table alias qualifiers (immediately followed by '.' or '->')
            IF i + 1 < tokens:Count .AND. ;
               (tokens[i + 1]:Type == XTokenType.DOT .OR. tokens[i + 1]:Type == XTokenType.ALIAS)
                LOOP
            ENDIF
            LOCAL fieldPos := oRdd:FieldIndex(tok:Text) AS LONG
            IF fieldPos > 0
                VAR fieldInfo := oRdd:GetField(fieldPos)
                IF fieldInfo != NULL .AND. ;
                   ((LONG)fieldInfo:Flags & ((LONG)DBFFieldFlags.Nullable | (LONG)DBFFieldFlags.Binary)) != 0
                    RETURN FALSE
                ENDIF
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
        isDeletedExpr AS LOGIC, allowNotDeletedFilter AS LOGIC, ;
        candidate OUT SqlIndexTagMatch, priority OUT INT) AS LOGIC
        candidate := NULL
        priority := 0
        LOCAL rawKeyExpr AS STRING
        LOCAL isNotDeletedFiltered AS LOGIC
        IF !TryValidateOrderBase(orderNumber, allowNotDeletedFilter, OUT rawKeyExpr, OUT isNotDeletedFiltered)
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

        LOCAL tagCanonical := CanonicalizeTokens(tagTokens, NULL, tableName) AS STRING
        IF String.Equals(tagCanonical, canonicalExpr, StringComparison.OrdinalIgnoreCase)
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
            // Fixed-width MACHINE-collated character expression tag (e.g. UPPER(Name), DTOS(DateCol), LEFT(Code, 4))
            IF keyType != (INT)__UsualType.String .OR. keySize <= 0 .OR. ;
               !IsMachineTagCollation(orderNumber) .OR. !AllReferencedFieldsNonNullableNonBinary(tagTokens)
                RETURN FALSE
            ENDIF
            IF expectedPrefixWidth > 0 .AND. keySize != expectedPrefixWidth
                RETURN FALSE
            ENDIF
            candidate := CreateTagMatch(orderNumber, SqlIndexMatchKind.Expression, ;
                keyType, keySize, keySize, isNotDeletedFiltered)
            priority := IIF(isNotDeletedFiltered, 3, 4)
            RETURN TRUE
        ENDIF

        // Composite-key leading prefix match (e.g. Dept + Code or UPPER(Dept) + STR(Id, 5))
        LOCAL leadingTokens AS List<XToken>
        IF !isDeletedExpr .AND. expectedPrefixWidth > 0 .AND. ;
           keyType == (INT)__UsualType.String .AND. keySize > expectedPrefixWidth .AND. ;
           IsMachineTagCollation(orderNumber) .AND. ;
           TryExtractLeadingConcatSegment(tagTokens, OUT leadingTokens) .AND. ;
           AllReferencedFieldsNonNullableNonBinary(tagTokens)
            LOCAL leadingCanonical := CanonicalizeTokens(leadingTokens, NULL, tableName) AS STRING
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
        IF String.IsNullOrWhiteSpace(canonicalExpr)
            RETURN NULL
        ENDIF
        LOCAL areaScope AS SqlWorkAreaScope
        LOCAL oRdd AS IRdd
        IF !SqlWorkAreaScope.TryEnter(tableName, OUT areaScope, OUT oRdd)
            RETURN NULL
        ENDIF
        TRY
            IF requireUnfilteredWorkarea .AND. IsWorkareaFilterActive(oRdd)
                RETURN NULL
            ENDIF
            LOCAL bestMatch := NULL AS SqlIndexTagMatch
            LOCAL bestPriority := 0 AS INT
            LOCAL activeOrder := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) AS LONG
            LOCAL candidate AS SqlIndexTagMatch
            LOCAL priority AS INT
            IF activeOrder > 0 .AND. ;
               TryMatchOrderCandidate(activeOrder, tableName, canonicalExpr, isSimpleField, ;
                   expectedPrefixWidth, isDeletedExpr, allowNotDeletedFilter, OUT candidate, OUT priority)
                bestMatch := candidate
                bestPriority := priority
                IF bestPriority == 4
                    RETURN bestMatch
                ENDIF
            ENDIF
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            FOR LOCAL orderNumber := 1 AS LONG TO orderCount
                IF orderNumber == activeOrder
                    LOOP
                ENDIF
                IF TryMatchOrderCandidate(orderNumber, tableName, canonicalExpr, isSimpleField, ;
                    expectedPrefixWidth, isDeletedExpr, allowNotDeletedFilter, OUT candidate, OUT priority)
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
        CATCH AS Exception
            RETURN NULL
        FINALLY
            areaScope:Restore()
        END TRY

    /// <summary>
    /// Verifies that the active matched tag has valid key coverage for Rushmore
    /// candidate generation (complete physical coverage for unfiltered tags;
    /// active SET DELETED ON and consistent key count for FOR !DELETED() tags).
    /// </summary>
    PUBLIC STATIC METHOD HasValidKeyCoverage(tagMatch AS SqlIndexTagMatch, recordCount AS LONG) AS LOGIC
        IF tagMatch == NULL .OR. tagMatch:OrderNumber <= 0 .OR. recordCount < 0
            RETURN FALSE
        ENDIF
        IF !tagMatch:IsNotDeletedFiltered
            RETURN HasCompleteKeyCoverage(tagMatch:OrderNumber, recordCount)
        ENDIF
        IF !SetDeleted()
            RETURN FALSE
        ENDIF
        TRY
            IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != tagMatch:OrderNumber
                RETURN FALSE
            ENDIF
            VAR keyCount := (USUAL)DbOrderInfo(DBOI_KEYCOUNT, "", tagMatch:OrderNumber)
            IF IsNil(keyCount) .OR. keyCount:IsNull
                RETURN FALSE
            ENDIF
            LOCAL count := (LONG)keyCount AS LONG
            RETURN count >= 0 .AND. count <= recordCount
        CATCH AS Exception
            RETURN FALSE
        END TRY

    PRIVATE STATIC METHOD IsWorkareaFilterActive(oRdd AS IRdd) AS LOGIC
        RETURN oRdd IS Workarea VAR workarea .AND. ;
               workarea:FilterInfo != NULL .AND. workarea:FilterInfo:Active

    /// <summary>
    /// Returns TRUE when the active order of tableName is a non-unique,
    /// unfiltered, unscoped simple-field key matching fieldName.
    /// </summary>
    PUBLIC STATIC METHOD IsActiveSimpleFieldOrder(tableName AS STRING, fieldName AS STRING, ;
        requireUnfilteredWorkarea := FALSE AS LOGIC) AS LOGIC
        LOCAL areaScope AS SqlWorkAreaScope
        LOCAL oRdd AS IRdd
        IF !SqlWorkAreaScope.TryEnter(tableName, OUT areaScope, OUT oRdd)
            RETURN FALSE
        ENDIF
        TRY
            VAR orderNumber := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL)
            IF !IsSimpleFieldOrderNumber(orderNumber, fieldName)
                RETURN FALSE
            ENDIF
            IF requireUnfilteredWorkarea .AND. IsWorkareaFilterActive(oRdd)
                RETURN FALSE
            ENDIF
            RETURN TRUE
        CATCH AS Exception
            RETURN FALSE
        FINALLY
            areaScope:Restore()
        END TRY

    /// <summary>
    /// Rushmore-style tag discovery: returns the 1-based order number of any open
    /// non-unique, unfiltered, unscoped simple-field index matching fieldName
    /// (preferring the currently active order), or 0 if none is eligible.
    /// </summary>
    PUBLIC STATIC METHOD FindSimpleFieldOrder(tableName AS STRING, fieldName AS STRING, ;
        requireUnfilteredWorkarea := FALSE AS LOGIC) AS LONG
        LOCAL areaScope AS SqlWorkAreaScope
        LOCAL oRdd AS IRdd
        IF !SqlWorkAreaScope.TryEnter(tableName, OUT areaScope, OUT oRdd)
            RETURN 0
        ENDIF
        TRY
            IF requireUnfilteredWorkarea .AND. IsWorkareaFilterActive(oRdd)
                RETURN 0
            ENDIF
            LOCAL activeOrder := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) AS LONG
            IF IsSimpleFieldOrderNumber(activeOrder, fieldName)
                RETURN activeOrder
            ENDIF
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            FOR LOCAL orderNumber := 1 AS LONG TO orderCount
                IF orderNumber == activeOrder
                    LOOP
                ENDIF
                IF IsSimpleFieldOrderNumber(orderNumber, fieldName)
                    RETURN orderNumber
                ENDIF
            NEXT
            RETURN 0
        CATCH AS Exception
            RETURN 0
        FINALLY
            areaScope:Restore()
        END TRY

    /// <summary>
    /// Seeks the duplicate run equal to seekValue in the currently selected work
    /// area and invokes onMatch for each physical RecNo. Returns FALSE if index
    /// navigation could not reach the run endpoint (caller should fall back).
    /// </summary>
    PUBLIC STATIC METHOD TryCollectEqualitySeekRecNos(seekValue AS OBJECT, maxTraversal AS LONG, ;
        onMatch AS Action<LONG>, fieldName := "" AS STRING) AS LOGIC
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. !SqlWorkarea.Seek(oRdd, seekValue, FALSE, FALSE)
            RETURN FALSE
        ENDIF
        IF !oRdd:Found
            RETURN TRUE
        ENDIF

        // Fast 1-seek path for non-character keys: every matching entry in the
        // duplicate run has the exact same typed field value as the first match.
        IF !(seekValue IS STRING) .AND. !String.IsNullOrEmpty(fieldName)
            VAR fieldPos := oRdd:FieldIndex(fieldName)
            IF fieldPos > 0
                VAR firstVal := USUAL{oRdd:GetValue(fieldPos)}
                LOCAL traversed := 0 AS LONG
                DO WHILE traversed <= maxTraversal .AND. !oRdd:EoF .AND. !oRdd:BoF
                    VAR currentVal := USUAL{oRdd:GetValue(fieldPos)}
                    IF currentVal:IsNull .OR. !(currentVal == firstVal)
                        RETURN TRUE
                    ENDIF
                    onMatch((LONG)oRdd:RecNo)
                    IF !oRdd:Skip(1)
                        RETURN FALSE
                    ENDIF
                    traversed++
                ENDDO
                RETURN oRdd:EoF .OR. oRdd:BoF
            ENDIF
        ENDIF

        VAR firstRecNo := (LONG)oRdd:RecNo
        IF !SqlWorkarea.Seek(oRdd, seekValue, FALSE, TRUE)
            RETURN FALSE
        ENDIF
        IF !oRdd:Found
            RETURN FALSE
        ENDIF
        VAR lastRecNo := (LONG)oRdd:RecNo
        IF firstRecNo == lastRecNo
            onMatch(firstRecNo)
            RETURN TRUE
        ENDIF

        IF !SqlWorkarea.Seek(oRdd, seekValue, FALSE, FALSE)
            RETURN FALSE
        ENDIF
        IF !oRdd:Found .OR. (LONG)oRdd:RecNo != firstRecNo
            RETURN FALSE
        ENDIF

        // Skip(1) always advances to the next entry in the active order,
        // including when that order is descending.
        LOCAL dupTraversed := 0 AS LONG
        DO WHILE dupTraversed <= maxTraversal .AND. !oRdd:EoF .AND. !oRdd:BoF
            VAR physicalRecNo := (LONG)oRdd:RecNo
            onMatch(physicalRecNo)
            IF physicalRecNo == lastRecNo
                RETURN TRUE
            ENDIF
            IF !oRdd:Skip(1)
                RETURN FALSE
            ENDIF
            dupTraversed++
        ENDDO
        RETURN FALSE

    // The caller has verified that the tag covers the table and that the seek
    // can find every SQL match. Refine keys with the SQL predicate if needed.
    INTERNAL STATIC METHOD TryBuildEqualityBitmap(value AS OBJECT, recordCount AS LONG, ;
        matchesPredicate AS Func<LOGIC>) AS RecordBitmap
        VAR matches := RecordBitmap{}
        matches:Length := recordCount
        LOCAL valid := TRUE AS LOGIC
        LOCAL lastRecord := 0 AS LONG
        IF !TryCollectEqualitySeekRecNos(value, recordCount, { recNo =>
            IF recNo < 1 .OR. recNo > recordCount .OR. recNo == lastRecord
                valid := FALSE
            ELSEIF matchesPredicate == NULL .OR. matchesPredicate()
                matches:SetMatchState(recNo, RecordBitmap.RecordMatchState.Match)
            ENDIF
            lastRecord := recNo
        })
            RETURN NULL
        ENDIF
        RETURN IIF(valid, matches, NULL)

    /// <summary>
    /// Returns TRUE when both the active runtime FoxPro collation and the
    /// index tag's stored collation use default MACHINE ordering.
    /// </summary>
    PUBLIC STATIC METHOD IsMachineTagCollation(orderNumber AS LONG) AS LOGIC
        LOCAL foxCollation := RuntimeState.GetValue<STRING>(Set.CollateFox) AS STRING
        IF !String.IsNullOrEmpty(foxCollation) .AND. ;
           !String.Equals(foxCollation, "MACHINE", StringComparison.OrdinalIgnoreCase)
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
        CATCH AS Exception
            RETURN FALSE
        FINALLY
            SetDeleted(savedDeleted)
        END TRY

    /// <summary>
    /// Positions the currently selected order at the starting entry of a
    /// range operator (&lt;, &lt;=, &gt;, &gt;=) and returns the skip direction.
    /// </summary>
    PRIVATE STATIC METHOD TryPositionRangeStart(oRdd AS IRdd, boundValue AS OBJECT, op AS XTokenType, ;
        descending AS LOGIC, skipDirection OUT LONG) AS LOGIC
        skipDirection := 0
        IF !descending
            SWITCH op
            CASE XTokenType.GTE
                IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
                RETURN TRUE
            CASE XTokenType.GT
                IF !SqlWorkarea.Seek(oRdd, boundValue, FALSE, TRUE)
                    RETURN FALSE
                ENDIF
                IF oRdd:Found
                    IF !oRdd:Skip(1)
                        RETURN FALSE
                    ENDIF
                ELSEIF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
                RETURN TRUE
            CASE XTokenType.LT
                IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                IF oRdd:EoF
                    IF !oRdd:GoBottom()
                        RETURN FALSE
                    ENDIF
                ELSEIF !oRdd:Skip(-1)
                    RETURN FALSE
                ENDIF
                skipDirection := -1
                RETURN TRUE
            CASE XTokenType.LTE
                IF !SqlWorkarea.Seek(oRdd, boundValue, FALSE, TRUE)
                    RETURN FALSE
                ENDIF
                IF !oRdd:Found
                    IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, FALSE)
                        RETURN FALSE
                    ENDIF
                    IF oRdd:EoF
                        IF !oRdd:GoBottom()
                            RETURN FALSE
                        ENDIF
                    ELSEIF !oRdd:Skip(-1)
                        RETURN FALSE
                    ENDIF
                ENDIF
                skipDirection := -1
                RETURN TRUE
            END SWITCH
            RETURN FALSE
        ENDIF

        // Descending index: Top holds largest keys, Bottom holds smallest keys.
        // Seek(val, TRUE, TRUE) maps to internal Last=FALSE in DbfCdx, landing on
        // the smallest key >= val (or EOF if all keys are < val).
        SWITCH op
        CASE XTokenType.GTE
            IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            skipDirection := -1
            RETURN TRUE
        CASE XTokenType.GT
            IF !SqlWorkarea.Seek(oRdd, boundValue, FALSE, FALSE)
                RETURN FALSE
            ENDIF
            IF oRdd:Found
                IF !oRdd:Skip(-1)
                    RETURN FALSE
                ENDIF
            ELSEIF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            skipDirection := -1
            RETURN TRUE
        CASE XTokenType.LT
            IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            IF oRdd:EoF
                IF !oRdd:GoTop()
                    RETURN FALSE
                ENDIF
            ELSEIF !oRdd:Skip(1)
                RETURN FALSE
            ENDIF
            skipDirection := 1
            RETURN TRUE
        CASE XTokenType.LTE
            IF !SqlWorkarea.Seek(oRdd, boundValue, FALSE, FALSE)
                RETURN FALSE
            ENDIF
            IF !oRdd:Found
                IF !SqlWorkarea.Seek(oRdd, boundValue, TRUE, TRUE)
                    RETURN FALSE
                ENDIF
                IF oRdd:EoF
                    IF !oRdd:GoTop()
                        RETURN FALSE
                    ENDIF
                ELSEIF !oRdd:Skip(1)
                    RETURN FALSE
                ENDIF
            ENDIF
            skipDirection := 1
            RETURN TRUE
        END SWITCH
        RETURN FALSE

    /// <summary>
    /// Traverses a one-sided or two-sided bounded range on the currently active
    /// index order, invoking onMatch for each physical RecNo within the range.
    /// For two-sided ranges, always walks forward (Skip(+1)) and terminates
    /// immediately upon crossing the opposite boundary.
    /// </summary>
    PUBLIC STATIC METHOD TryCollectRangeRecNos( ;
        hasLower AS LOGIC, lowerValue AS OBJECT, lowerInclusive AS LOGIC, ;
        hasUpper AS LOGIC, upperValue AS OBJECT, upperInclusive AS LOGIC, ;
        descending AS LOGIC, fieldPos AS INT, maxTraversal AS LONG, ;
        compareToBound AS Func<USUAL, OBJECT, INT>, ;
        onMatch AS Action<LONG>, entriesScanned OUT LONG, ;
        getCurrentKey := NULL AS Func<USUAL>) AS LOGIC
        entriesScanned := 0
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. (!hasLower .AND. !hasUpper)
            RETURN FALSE
        ENDIF

        LOCAL startOp AS XTokenType
        LOCAL startValue AS OBJECT
        LOCAL stopValue := NULL AS OBJECT
        LOCAL stopOnGreater := FALSE AS LOGIC
        LOCAL stopInclusive := FALSE AS LOGIC

        IF hasLower .AND. hasUpper
            IF compareToBound == NULL .OR. (fieldPos <= 0 .AND. getCurrentKey == NULL)
                RETURN FALSE
            ENDIF
            IF !descending
                startOp := IIF(lowerInclusive, XTokenType.GTE, XTokenType.GT)
                startValue := lowerValue
                stopValue := upperValue
                stopOnGreater := TRUE
                stopInclusive := upperInclusive
            ELSE
                startOp := IIF(upperInclusive, XTokenType.LTE, XTokenType.LT)
                startValue := upperValue
                stopValue := lowerValue
                stopOnGreater := FALSE
                stopInclusive := lowerInclusive
            ENDIF
        ELSEIF hasLower
            startOp := IIF(lowerInclusive, XTokenType.GTE, XTokenType.GT)
            startValue := lowerValue
        ELSE
            startOp := IIF(upperInclusive, XTokenType.LTE, XTokenType.LT)
            startValue := upperValue
        ENDIF

        LOCAL skipDirection AS LONG
        IF !TryPositionRangeStart(oRdd, startValue, startOp, descending, OUT skipDirection)
            RETURN FALSE
        ENDIF

        LOCAL movingTowardSmaller := (!descending .AND. skipDirection < 0) .OR. ;
                                     (descending .AND. skipDirection > 0) AS LOGIC

        DO WHILE !oRdd:EoF .AND. !oRdd:BoF
            IF entriesScanned >= maxTraversal
                RETURN FALSE
            ENDIF
            entriesScanned++

            IF getCurrentKey != NULL .OR. fieldPos > 0
                VAR currentVal := IIF(getCurrentKey != NULL, getCurrentKey(), USUAL{oRdd:GetValue(fieldPos)})
                IF IsNil(currentVal) .OR. currentVal:IsNull
                    // NULL keys sort before all non-NULL values in CDX.
                    IF movingTowardSmaller
                        EXIT
                    ENDIF
                    IF !oRdd:Skip(skipDirection)
                        RETURN FALSE
                    ENDIF
                    LOOP
                ENDIF
                IF stopValue != NULL
                    LOCAL cmp := compareToBound(currentVal, stopValue) AS INT
                    IF stopOnGreater
                        IF (stopInclusive .AND. cmp > 0) .OR. (!stopInclusive .AND. cmp >= 0)
                            EXIT
                        ENDIF
                    ELSE
                        IF (stopInclusive .AND. cmp < 0) .OR. (!stopInclusive .AND. cmp <= 0)
                            EXIT
                        ENDIF
                    ENDIF
                ENDIF
            ENDIF

            VAR physicalRecNo := (LONG)oRdd:RecNo
            IF physicalRecNo < 1 .OR. physicalRecNo > maxTraversal
                RETURN FALSE
            ENDIF
            onMatch(physicalRecNo)
            IF !oRdd:Skip(skipDirection)
                RETURN FALSE
            ENDIF
        ENDDO
        RETURN TRUE

    PRIVATE STATIC METHOD BuildNextAsciiPrefix(prefix AS STRING) AS STRING
        LOCAL nextLastChar := (CHAR)((INT)prefix[prefix:Length - 1] + 1) AS CHAR
        RETURN prefix:Substring(0, prefix:Length - 1) + nextLastChar:ToString()

    /// <summary>
    /// Performs a single-seek bounded ASCII prefix scan on a fixed-width
    /// MACHINE-collated Character tag (simple field, expression, or composite key).
    /// Pads the search bounds with NUL (0x00) to full key width so DbfCdx
    /// bypasses partial-key padding and captures every key starting with prefix.
    /// </summary>
    PUBLIC STATIC METHOD TryCollectPrefixRangeRecNos(prefix AS STRING, keyLength AS INT, ;
        descending AS LOGIC, fieldPos AS INT, maxTraversal AS LONG, ;
        onMatch AS Action<LONG>, entriesScanned OUT LONG, ;
        getCurrentKey := NULL AS Func<USUAL>) AS LOGIC
        entriesScanned := 0
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. String.IsNullOrEmpty(prefix) .OR. prefix:Length > keyLength .OR. ;
           (fieldPos <= 0 .AND. getCurrentKey == NULL)
            RETURN FALSE
        ENDIF

        IF !descending
            LOCAL lowerKey := prefix:PadRight(keyLength, c'\0') AS STRING
            IF !SqlWorkarea.Seek(oRdd, lowerKey, TRUE, FALSE)
                RETURN FALSE
            ENDIF
        ELSE
            LOCAL upperPrefix := BuildNextAsciiPrefix(prefix) AS STRING
            LOCAL upperKey := upperPrefix:PadRight(keyLength, c'\0') AS STRING
            IF !SqlWorkarea.Seek(oRdd, upperKey, TRUE, TRUE)
                RETURN FALSE
            ENDIF
            IF oRdd:EoF
                IF !oRdd:GoTop()
                    RETURN FALSE
                ENDIF
            ELSEIF !oRdd:Skip(1)
                RETURN FALSE
            ENDIF
        ENDIF

        DO WHILE !oRdd:EoF .AND. !oRdd:BoF
            IF entriesScanned >= maxTraversal
                RETURN FALSE
            ENDIF
            entriesScanned++

            VAR currentVal := IIF(getCurrentKey != NULL, getCurrentKey(), USUAL{oRdd:GetValue(fieldPos)})
            IF IsNil(currentVal) .OR. currentVal:IsNull
                IF descending
                    EXIT
                ENDIF
                IF !oRdd:Skip(1)
                    RETURN FALSE
                ENDIF
                LOOP
            ENDIF

            LOCAL text := currentVal:ToString() AS STRING
            IF !text:StartsWith(prefix, StringComparison.Ordinal)
                EXIT
            ENDIF

            VAR physicalRecNo := (LONG)oRdd:RecNo
            IF physicalRecNo < 1 .OR. physicalRecNo > maxTraversal
                RETURN FALSE
            ENDIF
            onMatch(physicalRecNo)
            IF !oRdd:Skip(1)
                RETURN FALSE
            ENDIF
        ENDDO
        RETURN TRUE

    /// <summary>
    /// Traverses a one-sided or two-sided range over the fixed-width leading ASCII
    /// prefix segment of a MACHINE-collated composite Character tag, padding every
    /// seek bound to full tag keyLength to bypass partial-key CDX padding.
    /// </summary>
    PUBLIC STATIC METHOD TryCollectCompositePrefixRangeRecNos( ;
        hasLower AS LOGIC, lowerPrefix AS STRING, lowerInclusive AS LOGIC, ;
        hasUpper AS LOGIC, upperPrefix AS STRING, upperInclusive AS LOGIC, ;
        prefixWidth AS INT, keyLength AS INT, descending AS LOGIC, ;
        maxTraversal AS LONG, getCurrentKey AS Func<USUAL>, ;
        onMatch AS Action<LONG>, entriesScanned OUT LONG) AS LOGIC
        entriesScanned := 0
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. (!hasLower .AND. !hasUpper) .OR. prefixWidth <= 0 .OR. ;
           keyLength <= prefixWidth .OR. getCurrentKey == NULL
            RETURN FALSE
        ENDIF

        LOCAL skipDirection := 1 AS LONG
        LOCAL stopPrefix := NULL AS STRING
        LOCAL stopOnGreater := FALSE AS LOGIC
        LOCAL stopInclusive := FALSE AS LOGIC

        IF hasLower .AND. hasUpper
            IF !descending
                LOCAL seekPrefix := IIF(lowerInclusive, lowerPrefix, BuildNextAsciiPrefix(lowerPrefix)) AS STRING
                IF !SqlWorkarea.Seek(oRdd, seekPrefix:PadRight(keyLength, c'\0'), TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
                stopPrefix := upperPrefix
                stopOnGreater := TRUE
                stopInclusive := upperInclusive
            ELSE
                LOCAL seekPrefix := IIF(upperInclusive, BuildNextAsciiPrefix(upperPrefix), upperPrefix) AS STRING
                IF !SqlWorkarea.Seek(oRdd, seekPrefix:PadRight(keyLength, c'\0'), TRUE, TRUE)
                    RETURN FALSE
                ENDIF
                IF oRdd:EoF
                    IF !oRdd:GoTop()
                        RETURN FALSE
                    ENDIF
                ELSEIF !oRdd:Skip(1)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
                stopPrefix := lowerPrefix
                stopOnGreater := FALSE
                stopInclusive := lowerInclusive
            ENDIF
        ELSEIF hasLower
            LOCAL seekPrefix := IIF(lowerInclusive, lowerPrefix, BuildNextAsciiPrefix(lowerPrefix)) AS STRING
            IF !descending
                IF !SqlWorkarea.Seek(oRdd, seekPrefix:PadRight(keyLength, c'\0'), TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
            ELSE
                IF !SqlWorkarea.Seek(oRdd, seekPrefix:PadRight(keyLength, c'\0'), TRUE, TRUE)
                    RETURN FALSE
                ENDIF
                skipDirection := -1
            ENDIF
        ELSE
            LOCAL seekPrefix := IIF(upperInclusive, BuildNextAsciiPrefix(upperPrefix), upperPrefix) AS STRING
            IF !descending
                IF !SqlWorkarea.Seek(oRdd, seekPrefix:PadRight(keyLength, c'\0'), TRUE, FALSE)
                    RETURN FALSE
                ENDIF
                IF oRdd:EoF
                    IF !oRdd:GoBottom()
                        RETURN FALSE
                    ENDIF
                ELSEIF !oRdd:Skip(-1)
                    RETURN FALSE
                ENDIF
                skipDirection := -1
            ELSE
                IF !SqlWorkarea.Seek(oRdd, seekPrefix:PadRight(keyLength, c'\0'), TRUE, TRUE)
                    RETURN FALSE
                ENDIF
                IF oRdd:EoF
                    IF !oRdd:GoTop()
                        RETURN FALSE
                    ENDIF
                ELSEIF !oRdd:Skip(1)
                    RETURN FALSE
                ENDIF
                skipDirection := 1
            ENDIF
        ENDIF

        DO WHILE !oRdd:EoF .AND. !oRdd:BoF
            IF entriesScanned >= maxTraversal
                RETURN FALSE
            ENDIF
            entriesScanned++

            IF stopPrefix != NULL
                VAR currentVal := getCurrentKey()
                IF IsNil(currentVal) .OR. currentVal:IsNull
                    RETURN FALSE
                ENDIF
                LOCAL fullText := currentVal:ToString() AS STRING
                LOCAL currentPrefix := IIF(fullText:Length >= prefixWidth, fullText:Substring(0, prefixWidth), fullText) AS STRING
                LOCAL cmp := String.Compare(currentPrefix, stopPrefix, StringComparison.Ordinal) AS INT
                IF stopOnGreater
                    IF (stopInclusive .AND. cmp > 0) .OR. (!stopInclusive .AND. cmp >= 0)
                        EXIT
                    ENDIF
                ELSE
                    IF (stopInclusive .AND. cmp < 0) .OR. (!stopInclusive .AND. cmp <= 0)
                        EXIT
                    ENDIF
                ENDIF
            ENDIF

            VAR physicalRecNo := (LONG)oRdd:RecNo
            IF physicalRecNo < 1 .OR. physicalRecNo > maxTraversal
                RETURN FALSE
            ENDIF
            onMatch(physicalRecNo)
            IF !oRdd:Skip(skipDirection)
                RETURN FALSE
            ENDIF
        ENDDO
        RETURN TRUE

    /// <summary>
    /// Collects physical RecNos for NULL entries on the currently active nullable
    /// CDX tag in O(K) time. CDX encodes NULL keys with leading marker byte 0x00
    /// (sorting strictly before non-NULL 0x80 keys), so NULLs sit contiguously at
    /// GoTop() on ascending tags and GoBottom() on descending tags.
    /// </summary>
    PUBLIC STATIC METHOD TryCollectNullRecNos(descending AS LOGIC, fieldPos AS INT, ;
        maxTraversal AS LONG, onMatch AS Action<LONG>, entriesScanned OUT LONG) AS LOGIC
        entriesScanned := 0
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. fieldPos <= 0
            RETURN FALSE
        ENDIF
        LOCAL skipDirection := IIF(descending, -1, 1) AS LONG
        IF !descending
            IF !oRdd:GoTop()
                RETURN FALSE
            ENDIF
        ELSE
            IF !oRdd:GoBottom()
                RETURN FALSE
            ENDIF
        ENDIF

        DO WHILE !oRdd:EoF .AND. !oRdd:BoF
            IF entriesScanned >= maxTraversal
                RETURN FALSE
            ENDIF
            entriesScanned++

            VAR currentVal := USUAL{oRdd:GetValue(fieldPos)}
            IF !IsNil(currentVal) .AND. !currentVal:IsNull
                EXIT
            ENDIF

            VAR physicalRecNo := (LONG)oRdd:RecNo
            IF physicalRecNo < 1 .OR. physicalRecNo > maxTraversal
                RETURN FALSE
            ENDIF
            onMatch(physicalRecNo)
            IF !oRdd:Skip(skipDirection)
                RETURN FALSE
            ENDIF
        ENDDO
        RETURN TRUE

END CLASS

END NAMESPACE
