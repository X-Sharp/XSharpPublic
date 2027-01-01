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
        VAR orders := SqlWorkarea.GetOrderIntDirect(rdd, DBOI_ORDERCOUNT)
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

    INTERNAL STATIC METHOD HasEligibleActiveOrder(rdd AS IRdd, trusted OUT LOGIC) AS LOGIC
        trusted := FALSE
        VAR order := SqlWorkarea.GetOrderIntDirect(rdd, DBOI_NUMBER)
        IF order == 0
            RETURN TRUE
        ENDIF
        IF !TryValidateOrderBase(order, FALSE, OUT VAR expression, OUT VAR _)
            RETURN FALSE
        ENDIF
        VAR pos := rdd:FieldIndex(expression)
        IF pos > 0 .AND. String.Equals(rdd:GetField(pos):Name, expression, StringComparison.OrdinalIgnoreCase)
            RETURN TRUE
        ENDIF
        // Tag definitions refer to physical fields even when implicit predicate names are disabled.
        IF !RuntimeState.SqlOptimizeExpressionIndexes .OR. !ExpressionParser.TryParse(expression, OUT VAR parsed) .OR. ;
           !ExpressionIndexKey.TryBind(parsed, rdd, NULL, OUT VAR source, OUT VAR shape, TRUE)
            RETURN FALSE
        ENDIF
        VAR key := SqlIndexExpression.ExpressionKey(source, rdd:Alias)
        trusted := shape:Kind == NULL
        RETURN TryMatchOrderCandidate(order, rdd:Alias, key, FALSE, shape:Width, FALSE, FALSE, TRUE, OUT VAR tag, OUT VAR _) .AND. ;
            tag:MatchKind == SqlIndexMatchKind.Expression .AND. (trusted .OR. shape:Kind == tag:ExpressionType)

    PRIVATE STATIC METHOD IsSimpleFieldOrderNumber(orderNumber AS LONG, fieldName AS STRING) AS LOGIC
        IF !TryValidateOrderBase(orderNumber, FALSE, OUT VAR keyExpression, OUT VAR _)
            RETURN FALSE
        ENDIF
        RETURN String.Equals(keyExpression, fieldName:Trim(), StringComparison.OrdinalIgnoreCase)

    PUBLIC STATIC METHOD IsNotDeletedCondition(condition AS STRING) AS LOGIC
        RETURN SqlIndexExpression.IsNotDeletedCondition(condition)

    INTERNAL STATIC METHOD SupportsBinaryKeyOptimization(oRdd AS IRdd) AS LOGIC
        RETURN oRdd IS IDbIndexCapabilities VAR caps .AND. caps:SupportsBinaryKeyOptimization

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
        VAR tagTokens := SqlIndexExpression.TokenizeMeaningful(rawKeyExpr)
        IF tagTokens:Count == 0
            RETURN FALSE
        ENDIF

        LOCAL keyTypeObj := (USUAL)DbOrderInfo(DBOI_KEYTYPE, "", orderNumber) AS USUAL
        LOCAL keySizeObj := (USUAL)DbOrderInfo(DBOI_KEYSIZE, "", orderNumber) AS USUAL
        LOCAL keyType := IIF(!IsNil(keyTypeObj) .AND. !keyTypeObj:IsNull, (INT)keyTypeObj, 0) AS INT
        LOCAL keySize := IIF(!IsNil(keySizeObj) .AND. !keySizeObj:IsNull, (INT)keySizeObj, 0) AS INT

        LOCAL tagCanonical := SqlIndexExpression.CanonicalizeTokens(tagTokens, tableName, wholeKey) AS STRING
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
               !SqlIndexExpression.AllReferencedFieldsNonNullableNonBinary(tagTokens, wholeKey)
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
           SqlIndexExpression.TryExtractLeadingConcatSegment(tagTokens, OUT VAR leadingTokens) .AND. ;
           SqlIndexExpression.AllReferencedFieldsNonNullableNonBinary(tagTokens)
            LOCAL leadingCanonical := SqlIndexExpression.CanonicalizeTokens(leadingTokens, tableName) AS STRING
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
            LOCAL activeOrder := SqlWorkarea.GetOrderIntDirect(oRdd, DBOI_NUMBER) AS LONG
            IF activeOrder > 0 .AND. ;
               TryMatchOrderCandidate(activeOrder, tableName, canonicalExpr, isSimpleField, ;
                   expectedPrefixWidth, isDeletedExpr, allowNotDeletedFilter, wholeKey, OUT VAR activeCandidate, OUT VAR activePriority)
                bestMatch := activeCandidate
                bestPriority := activePriority
                IF bestPriority == 4
                    RETURN bestMatch
                ENDIF
            ENDIF
            LOCAL orderCount := SqlWorkarea.GetOrderIntDirect(oRdd, DBOI_ORDERCOUNT) AS LONG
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
            LOCAL activeOrder := SqlWorkarea.GetOrderIntDirect(oRdd, DBOI_NUMBER) AS LONG
            IF IsSimpleFieldOrderNumber(activeOrder, fieldName)
                RETURN activeOrder
            ENDIF
            LOCAL orderCount := SqlWorkarea.GetOrderIntDirect(oRdd, DBOI_ORDERCOUNT) AS LONG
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

END CLASS

END NAMESPACE
