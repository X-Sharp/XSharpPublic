//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Parsers
USING XSharp.Data
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL CLASS QueryOptimizer
    INTERNAL STATIC METHOD IsIndexLiteral(expression AS SqlExpressionContext) AS LOGIC
        RETURN IndexLiteral(expression, TRUE) != NULL

    INTERNAL STATIC METHOD IndexLiteral(expression AS SqlExpressionContext, allowSign AS LOGIC) AS SqlLiteralExpressionContext
        expression := UnwrapParentheses(expression)
        IF allowSign .AND. expression IS SqlPrefixExpressionContext VAR prefix .AND. ;
           (prefix:Op:Type == XTokenType.PLUS .OR. prefix:Op:Type == XTokenType.MINUS)
            expression := UnwrapParentheses(prefix:Expr)
        ENDIF
        RETURN expression ASTYPE SqlLiteralExpressionContext

    PRIVATE STATIC METHOD HasExactKey(tag AS SqlIndexTagMatch, fieldType AS STRING, length AS INT, nullable AS LOGIC) AS LOGIC
        IF tag == NULL .OR. tag:MatchKind != SqlIndexMatchKind.SimpleField
            RETURN FALSE
        ENDIF
        RETURN MatchesKeyType(tag:KeyType, tag:KeySize, fieldType, length, nullable)

    // Join discovery has already identified a simple field tag. Avoid parsing all open tags again.
    INTERNAL STATIC METHOD HasExactFieldKey(rdd AS IRdd, order AS LONG, field AS RddFieldInfo) AS LOGIC
        VAR keyType := Convert.ToInt32(rdd:OrderInfo(DBOI_KEYTYPE, DbOrderInfo{}{Order := order}))
        VAR keySize := Convert.ToInt32(rdd:OrderInfo(DBOI_KEYSIZE, DbOrderInfo{}{Order := order}))
        RETURN MatchesKeyType(keyType, keySize, field:FieldTypeStr, field:Length, field:Flags:HasFlag(DBFFieldFlags.Nullable))

    PRIVATE STATIC METHOD MatchesKeyType(keyType AS INT, keySize AS INT, fieldType AS STRING, length AS INT, nullable AS LOGIC) AS LOGIC
        VAR size := keySize - IIF(nullable, 1, 0)
        SWITCH fieldType
        CASE "I"
            RETURN length == 4 .AND. size == 4 .AND. keyType == (INT)__UsualType.Long
        CASE "D"
            RETURN size == 8 .AND. keyType == (INT)__UsualType.Date
        CASE "N"
            RETURN size == 8 .AND. keyType == (INT)__UsualType.Float .AND. RuntimeState.FloatDelta == 0
        END SWITCH
        RETURN FALSE

    PRIVATE STATIC METHOD ExactKeyType(meta AS SqlIndexFieldMetadata, tag AS SqlIndexTagMatch) AS STRING
        RETURN IIF(HasExactKey(tag, meta:FieldType, meta:FieldLength, meta:NullableField), meta:FieldType, NULL)

    PRIVATE STATIC METHOD IsExactLiteral(fieldType AS STRING, expression AS SqlExpressionContext, value AS OBJECT) AS LOGIC
        IF fieldType == NULL
            RETURN FALSE
        ENDIF
        VAR literal := IndexLiteral(expression, fieldType != "D")
        IF literal == NULL
            RETURN FALSE
        ENDIF
        IF fieldType == "D"
            VAR day := ToComparisonDateTime(value)
            RETURN literal:Token:Type == XTokenType.DATE_CONST .AND. day != DateTime.MinValue .AND. day == day:Date
        ENDIF
        IF literal:Token:Type != XTokenType.NUMERIC_CONST
            RETURN FALSE
        ENDIF
        IF fieldType == "I"
            RETURN value IS LONG
        ENDIF
        RETURN (value IS LONG VAR n .AND. n != 0) .OR. ;
            (value IS REAL8 VAR number .AND. IsExactNumber(number))

    // CDX distinguishes signed zero. From 2^53 adjacent integers can map to the same key.
    INTERNAL STATIC METHOD IsExactNumber(number AS REAL8) AS LOGIC
        RETURN number != 0 .AND. Math.Abs(number) < 9007199254740992.0

    PRIVATE STATIC METHOD EvaluateCompareExpression(compareExpr AS SqlCompareExpressionContext, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>, indexOnly AS LOGIC, isExact OUT LOGIC) AS RecordBitmap
        isExact := FALSE
        IF !TryExtractSimpleComparison(compareExpr, tableAliases, OUT VAR comparison)
            RETURN NULL
        ENDIF

        LOCAL tableName := comparison:TableName AS STRING
        IF !SqlOptimizerWorkAreaScope.TryEnter(tableName, OUT VAR scope)
            RETURN NULL
        ENDIF

        TRY
            // Check if any open index tag is eligible for Rushmore optimization.
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount > 0
                TRY
                    VAR bitmap := EvaluateWithIndex(comparison, recordCount, scope:SavedOrder, tableAliases, OUT VAR exact)
                    IF bitmap != NULL
                        isExact := exact
                        RETURN bitmap
                    ENDIF
                CATCH ex AS Exception
                    IF SqlIndexHelper.IsFatalOrStorageException(ex)
                        THROW
                    ENDIF
                END TRY
            ENDIF

            // Single-table callers pass indexOnly=TRUE to avoid performing a
            // redundant full-table DbSetFilter scan when no index tag matches.
            IF indexOnly .OR. comparison:Target == NULL .OR. !comparison:Target:IsSimpleField
                RETURN NULL
            ENDIF

            LOCAL opSymbol := "" AS STRING
            SWITCH comparison:NormalizedOperator
            CASE XTokenType.EQ
                opSymbol := "="
            CASE XTokenType.EEQ
                opSymbol := "=="
            CASE XTokenType.NEQ
            CASE XTokenType.POUND
                opSymbol := "<>"
            CASE XTokenType.LT
                opSymbol := "<"
            CASE XTokenType.GT
                opSymbol := ">"
            CASE XTokenType.LTE
                opSymbol := "<="
            CASE XTokenType.GTE
                opSymbol := ">="
            OTHERWISE
                RETURN NULL
            END SWITCH

            // Format invariant value safely using invariant X#/VFP literal syntax.
            LOCAL macroValue := "" AS STRING
            IF !TryEvaluateIndexInvariant(comparison:InvariantExpression, tableAliases, OUT VAR invVal, OUT VAR invIsNull) .OR. invIsNull
                RETURN NULL
            ENDIF
            VAR sb := System.Text.StringBuilder{}
            SqlExpressionContext.AppendLiteralValue(sb, USUAL{invVal})
            macroValue := sb:ToString()
            IF String.IsNullOrEmpty(macroValue)
                RETURN NULL
            ENDIF

            LOCAL filterExpr := comparison:FieldName + " " + opSymbol + " " + macroValue AS STRING

            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount

            // Apply filter and scan records
            VAR targetRdd := scope:TargetRdd
            DbSetFilter(NULL)
            DbSetFilter(filterExpr)
            SqlWorkarea.GoTopFiltered(targetRdd)

            DO WHILE !targetRdd:EoF
                result:SetMatchState((LONG)targetRdd:RecNo, RecordBitmap.RecordMatchState.Match)
                SqlWorkarea.SkipFiltered(targetRdd, 1)
            ENDDO

            RETURN result
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD RecordTagMatchDiagnostic(tagMatch AS SqlIndexTagMatch) AS VOID
        IF tagMatch == NULL
            RETURN
        ENDIF
        IF tagMatch:MatchKind == SqlIndexMatchKind.Expression
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.ExpressionIndexSeeks)
        ELSEIF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.CompositePrefixSeeks)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD BuildTagKeyReader(tagMatch AS SqlIndexTagMatch) AS Func<USUAL>
        IF tagMatch:MatchKind == SqlIndexMatchKind.SimpleField
            RETURN NULL
        ENDIF
        LOCAL cb := tagMatch:KeyCodeBlock AS ICodeblock
        IF cb != NULL
            RETURN { => (USUAL)cb:EvalBlock() }
        ENDIF
        LOCAL orderNum := tagMatch:OrderNumber AS LONG
        RETURN { => (USUAL)DbOrderInfo(DBOI_KEYVAL, "", orderNum) }

    PRIVATE STATIC METHOD EvaluateDeletedExpression(target AS SqlOptimizableTarget, expectedDeleted AS LOGIC, ;
        recordCount AS LONG) AS RecordBitmap
        IF target == NULL .OR. !target:IsDeletedExpression
            RETURN NULL
        ENDIF
        IF !SqlOptimizerWorkAreaScope.TryEnter(target:TableName, OUT VAR scope)
            RETURN NULL
        ENDIF
        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(target:TableName, "DELETED()", ;
                FALSE, 1, TRUE, FALSE, FALSE) AS SqlIndexTagMatch
            IF tagMatch == NULL
                RETURN NULL
            ENDIF
            IF !SqlIndexHelper.TryActivateCoveredOrder(tagMatch, scope:SavedOrder, recordCount)
                RETURN NULL
            ENDIF
            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            RecordTagMatchDiagnostic(tagMatch)
            IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(expectedDeleted, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) })
                RETURN NULL
            ENDIF
            RETURN result
        CATCH ex AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD EvaluateIsNullExpression(isNullExpr AS SqlIsNullExpressionContext, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>, isExact OUT LOGIC) AS RecordBitmap
        isExact := FALSE
        IF isNullExpr == NULL .OR. isNullExpr:IsNegated .OR. isNullExpr:Expr == NULL
            RETURN NULL
        ENDIF
        IF !TryExtractSingleTableField(isNullExpr:Expr, tableAliases, OUT VAR tableName, OUT VAR fieldName)
            RETURN NULL
        ENDIF
        IF !SqlOptimizerWorkAreaScope.TryEnter(tableName, OUT VAR scope)
            RETURN NULL
        ENDIF
        TRY
            IF !TryGetIndexFieldMetadata(fieldName, OUT VAR meta)
                RETURN NULL
            ENDIF
            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount
            // Non-nullable DBF columns can never contain NULL values.
            IF !meta:NullableField
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.NullIndexScans)
                isExact := TRUE
                RETURN result
            ENDIF
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(tableName, fieldName:ToUpperInvariant(), ;
                TRUE, 0, FALSE, FALSE, SetDeleted()) AS SqlIndexTagMatch
            IF tagMatch == NULL .OR. tagMatch:MatchKind != SqlIndexMatchKind.SimpleField
                RETURN NULL
            ENDIF
            IF !SqlIndexHelper.TryActivateCoveredOrder(tagMatch, scope:SavedOrder, recordCount)
                RETURN NULL
            ENDIF
            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
            IF !SqlIndexHelper.TryCollectNullRecNos(descending, meta:FieldPosition, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                OUT VAR scanned)
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.NullIndexScans)
            System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
            isExact := TRUE
            RETURN result
        CATCH ex AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD EvaluateWithIndex(comparison AS SimpleComparisonInfo, recordCount AS LONG, ;
        savedOrder AS LONG, tableAliases AS IDictionary<STRING, STRING>, isExact OUT LOGIC) AS RecordBitmap
        isExact := FALSE
        LOCAL opText := comparison:NormalizedOperator AS XTokenType
        IF opText != XTokenType.EQ .AND. opText != XTokenType.EEQ .AND. ;
           opText != XTokenType.LT .AND. opText != XTokenType.LTE .AND. ;
           opText != XTokenType.GT .AND. opText != XTokenType.GTE
            RETURN NULL
        ENDIF
        LOCAL target := comparison:Target AS SqlOptimizableTarget
        IF target == NULL
            RETURN NULL
        ENDIF
        IF target:IsDeletedExpression .AND. opText != XTokenType.EQ .AND. opText != XTokenType.EEQ
            RETURN NULL
        ENDIF

        IF !TryEvaluateIndexInvariant(comparison:InvariantExpression, tableAliases, OUT VAR invariantValue, OUT VAR isNullValue) .OR. isNullValue
            RETURN NULL
        ENDIF

        IF !TryBuildTargetMetadata(target, OUT VAR meta)
            RETURN NULL
        ENDIF

        // Rushmore multi-tag discovery: find best eligible simple-field, expression,
        // composite-prefix, or FOR !DELETED() (under SET DELETED ON) index tag.
        LOCAL tableName := comparison:TableName AS STRING
        LOCAL allowNotDeleted := !target:IsDeletedExpression .AND. SetDeleted() AS LOGIC
        LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(tableName, target:CanonicalExpression, ;
            target:IsSimpleField, target:ExpectedPrefixWidth, target:IsDeletedExpression, ;
            FALSE, allowNotDeleted) AS SqlIndexTagMatch
        IF tagMatch == NULL
            RETURN NULL
        ENDIF

        LOCAL effectiveInclusive := (opText == XTokenType.LTE .OR. opText == XTokenType.GTE) AS LOGIC
        VAR keyStatus := TryPrepareSeekValue(meta, invariantValue, opText, tagMatch:OrderNumber, ;
            target:IsDeletedExpression, OUT VAR normalizedKey, REF effectiveInclusive)
        IF keyStatus == SqlSeekValueStatus.Unsupported
            RETURN NULL
        ENDIF

        IF !SqlIndexHelper.TryActivateCoveredOrder(tagMatch, savedOrder, recordCount)
            RETURN NULL
        ENDIF

        VAR keyType := ExactKeyType(meta, tagMatch)
        isExact := IsExactLiteral(keyType, comparison:InvariantExpression, invariantValue)
        LOCAL result := RecordBitmap{} AS RecordBitmap
        result:Length := recordCount

        IF keyStatus == SqlSeekValueStatus.Impossible
            RETURN result
        ENDIF

        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
        RecordTagMatchDiagnostic(tagMatch)

        LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
        VAR keyReader := BuildTagKeyReader(tagMatch)

        IF opText == XTokenType.EQ .OR. opText == XTokenType.EEQ
            IF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
                IF !SqlIndexHelper.TryCollectPrefixRangeRecNos((STRING)normalizedKey, tagMatch:KeySize, ;
                    descending, 0, recordCount, ;
                    { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                    OUT VAR prefixScanned, keyReader)
                    RETURN NULL
                ENDIF
                System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, prefixScanned)
                RETURN result
            ENDIF
            // Collect duplicate run via physical RecNo so bitmaps from different
            // index orders compose cleanly.
            LOCAL eqFieldName := IIF(tagMatch:MatchKind == SqlIndexMatchKind.SimpleField, comparison:FieldName, "") AS STRING
            IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(normalizedKey, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                eqFieldName)
                RETURN NULL
            ENDIF
            RETURN result
        ENDIF

        LOCAL hasLower := (opText == XTokenType.GT .OR. opText == XTokenType.GTE) AS LOGIC
        LOCAL hasUpper := (opText == XTokenType.LT .OR. opText == XTokenType.LTE) AS LOGIC
        IF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
            IF !SqlIndexHelper.TryCollectCompositePrefixRangeRecNos( ;
                hasLower, IIF(hasLower, (STRING)normalizedKey, NULL), IIF(hasLower, effectiveInclusive, FALSE), ;
                hasUpper, IIF(hasUpper, (STRING)normalizedKey, NULL), IIF(hasUpper, effectiveInclusive, FALSE), ;
                tagMatch:PrefixWidth, tagMatch:KeySize, descending, recordCount, keyReader, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                OUT VAR compositeScanned)
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, compositeScanned)
            RETURN result
        ENDIF

        RETURN CollectRangeBitmap(result, descending, IIF(hasLower, normalizedKey, NULL), effectiveInclusive, ;
            IIF(hasUpper, normalizedKey, NULL), effectiveInclusive, meta:FieldType, meta:FieldPosition, ;
            keyType != NULL .AND. !meta:NullableField, keyReader)

    INTERNAL STATIC METHOD CollectRangeBitmap(result AS RecordBitmap, descending AS LOGIC, ;
        lowerKey AS OBJECT, lowerInc AS LOGIC, upperKey AS OBJECT, upperInc AS LOGIC, ;
        fieldType AS STRING, fieldPos AS INT, nonNullableKey AS LOGIC, keyReader := NULL AS Func<USUAL>, ;
        upperPosition := 0 AS LONG) AS RecordBitmap
        LOCAL compare := NULL AS Func<USUAL, OBJECT, INT>
        IF lowerKey != NULL .AND. upperKey != NULL
            compare := BuildFieldToBoundComparer(fieldType)
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
        ELSEIF nonNullableKey
            // A one-sided seek already establishes the boundary. No per-row NULL check remains.
            fieldPos := 0
        ENDIF
        LOCAL onMatch := { recNo => result:SetMatchState(recNo, RecordBitmap.RecordMatchState.Match) } AS Action<LONG>
        LOCAL scanned AS LONG
        IF upperPosition > 0
            IF !SqlIndexHelper.CollectPositionedRange(RuntimeState.DataSession:CurrentWorkarea, IIF(descending, 1, -1), ;
                descending, result:Length, onMatch, OUT scanned) .OR. scanned != upperPosition
                RETURN NULL
            ENDIF
        ELSEIF !SqlIndexHelper.TryCollectRangeRecNos(lowerKey != NULL, lowerKey, lowerInc, upperKey != NULL, upperKey, ;
            upperInc, descending, fieldPos, result:Length, compare, onMatch, OUT scanned, keyReader)
            RETURN NULL
        ENDIF
        System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
        RETURN result

    PRIVATE STATIC METHOD EvaluateBetweenExpression(betweenExpr AS SqlBetweenExpressionContext, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>, isExact OUT LOGIC) AS RecordBitmap
        isExact := FALSE
        IF betweenExpr == NULL .OR. betweenExpr:IsNegated .OR. ;
           betweenExpr:ValueExpression == NULL .OR. ;
           betweenExpr:LowerExpression == NULL .OR. betweenExpr:UpperExpression == NULL
            RETURN NULL
        ENDIF
        IF !TryExtractOptimizableTarget(betweenExpr:ValueExpression, tableAliases, OUT VAR target) .OR. target:IsDeletedExpression
            RETURN NULL
        ENDIF
        IF !TryEvaluateIndexInvariant(betweenExpr:LowerExpression, tableAliases, OUT VAR lowerValue, OUT VAR lowerIsNull) .OR. lowerIsNull .OR. ;
           !TryEvaluateIndexInvariant(betweenExpr:UpperExpression, tableAliases, OUT VAR upperValue, OUT VAR upperIsNull) .OR. upperIsNull
            RETURN NULL
        ENDIF

        // Padded comparisons can use the existing character index rules.
        IF !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) .AND. (lowerValue IS STRING .OR. upperValue IS STRING)
            RETURN NULL
        ENDIF

        VAR bounds := SqlRangeBounds{}
        bounds:TableName := target:TableName
        bounds:FieldName := IIF(target:IsSimpleField, target:FieldName, target:CanonicalExpression)
        bounds:Target := target
        bounds:HasLower := TRUE
        bounds:LowerValue := lowerValue
        bounds:LowerInclusive := TRUE
        bounds:HasUpper := TRUE
        bounds:UpperValue := upperValue
        bounds:UpperInclusive := TRUE
        VAR bitmap := EvaluateRangeBoundsWithIndex(bounds, recordCount, OUT VAR keyType)
        isExact := IsExactLiteral(keyType, betweenExpr:LowerExpression, lowerValue) .AND. ;
            IsExactLiteral(keyType, betweenExpr:UpperExpression, upperValue)
        RETURN bitmap

    PRIVATE STATIC METHOD EvaluateRangeBoundsWithIndex(bounds AS SqlRangeBounds, recordCount AS LONG, ;
        keyType OUT STRING) AS RecordBitmap
        keyType := NULL
        IF bounds == NULL .OR. bounds:Target == NULL .OR. (!bounds:HasLower .AND. !bounds:HasUpper)
            RETURN NULL
        ENDIF

        LOCAL target := bounds:Target AS SqlOptimizableTarget
        IF !SqlOptimizerWorkAreaScope.TryEnter(bounds:TableName, OUT VAR scope)
            RETURN NULL
        ENDIF

        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            IF !TryBuildTargetMetadata(target, OUT VAR meta)
                RETURN NULL
            ENDIF
            LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(bounds:TableName, target:CanonicalExpression, ;
                target:IsSimpleField, target:ExpectedPrefixWidth, FALSE, FALSE, SetDeleted()) AS SqlIndexTagMatch
            IF tagMatch == NULL
                RETURN NULL
            ENDIF

            LOCAL lowerKey := NULL AS OBJECT
            LOCAL lowerInc := bounds:LowerInclusive AS LOGIC
            IF bounds:HasLower
                LOCAL lowerOp := IIF(bounds:LowerInclusive, XTokenType.GTE, XTokenType.GT) AS XTokenType
                VAR lowerStatus := TryPrepareSeekValue(meta, bounds:LowerValue, lowerOp, tagMatch:OrderNumber, ;
                    FALSE, OUT lowerKey, REF lowerInc)
                IF lowerStatus != SqlSeekValueStatus.Valid
                    RETURN NULL
                ENDIF
            ENDIF

            LOCAL upperKey := NULL AS OBJECT
            LOCAL upperInc := bounds:UpperInclusive AS LOGIC
            IF bounds:HasUpper
                LOCAL upperOp := IIF(bounds:UpperInclusive, XTokenType.LTE, XTokenType.LT) AS XTokenType
                VAR upperStatus := TryPrepareSeekValue(meta, bounds:UpperValue, upperOp, tagMatch:OrderNumber, ;
                    FALSE, OUT upperKey, REF upperInc)
                IF upperStatus != SqlSeekValueStatus.Valid
                    RETURN NULL
                ENDIF
            ENDIF

            IF !SqlIndexHelper.TryActivateCoveredOrder(tagMatch, scope:SavedOrder, recordCount)
                RETURN NULL
            ENDIF

            keyType := ExactKeyType(meta, tagMatch)
            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount
            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
            VAR keyReader := BuildTagKeyReader(tagMatch)

            IF bounds:HasLower .AND. bounds:HasUpper
                IF !TryCompareNormalizedKeys(meta:FieldType, lowerKey, upperKey, OUT VAR boundCmp)
                    RETURN NULL
                ENDIF
                IF boundCmp > 0 .OR. (boundCmp == 0 .AND. (!lowerInc .OR. !upperInc))
                    // Contradictory or inverted range (e.g. BETWEEN 50 AND 10): 0 matches.
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
                    RecordTagMatchDiagnostic(tagMatch)
                    RETURN result
                ENDIF
                IF boundCmp == 0 .AND. lowerInc .AND. upperInc
                    // Degenerate point range (e.g. BETWEEN 20 AND 20): direct equality/prefix seek.
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
                    RecordTagMatchDiagnostic(tagMatch)
                    IF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
                        IF !SqlIndexHelper.TryCollectPrefixRangeRecNos((STRING)lowerKey, tagMatch:KeySize, ;
                            descending, 0, recordCount, ;
                            { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                            OUT VAR pointScanned, keyReader)
                            RETURN NULL
                        ENDIF
                        System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, pointScanned)
                        RETURN result
                    ENDIF
                    LOCAL eqField := IIF(tagMatch:MatchKind == SqlIndexMatchKind.SimpleField, bounds:FieldName, "") AS STRING
                    IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(lowerKey, recordCount, ;
                        { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                        eqField)
                        RETURN NULL
                    ENDIF
                    RETURN result
                ENDIF
            ENDIF

            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            RecordTagMatchDiagnostic(tagMatch)
            IF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
                IF bounds:HasLower .AND. bounds:HasUpper
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
                ENDIF
                IF !SqlIndexHelper.TryCollectCompositePrefixRangeRecNos( ;
                    bounds:HasLower, (STRING)lowerKey, lowerInc, ;
                    bounds:HasUpper, (STRING)upperKey, upperInc, ;
                    tagMatch:PrefixWidth, tagMatch:KeySize, descending, recordCount, keyReader, ;
                    { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                    OUT VAR compositeScanned)
                    RETURN NULL
                ENDIF
                System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, compositeScanned)
                RETURN result
            ENDIF

            RETURN CollectRangeBitmap(result, descending, lowerKey, lowerInc, upperKey, upperInc, ;
                meta:FieldType, meta:FieldPosition, keyType != NULL .AND. !meta:NullableField, keyReader)
        CATCH ex AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD EvaluateInListExpression(inExpr AS SqlInListExpressionContext, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>, isExact OUT LOGIC) AS RecordBitmap
        isExact := FALSE
        IF inExpr == NULL .OR. inExpr:IsNegated .OR. ;
           inExpr:ValueExpression == NULL .OR. inExpr:Items == NULL .OR. inExpr:Items:Count == 0
            RETURN NULL
        ENDIF

        IF !TryExtractOptimizableTarget(inExpr:ValueExpression, tableAliases, OUT VAR target) .OR. target:IsDeletedExpression
            RETURN NULL
        ENDIF

        VAR literalsOnly := TRUE
        VAR rawValues := OBJECT[]{inExpr:Items:Count}
        FOR VAR i := 1 TO rawValues:Length
            VAR unwrapped := UnwrapParentheses(inExpr:Items[i - 1])
            IF !TryEvaluateIndexInvariant(unwrapped, tableAliases, OUT VAR evaluated, OUT VAR isNullVal)
                RETURN NULL
            ENDIF
            IF isNullVal
                // In a positive IN, a literal NULL can never contribute a match.
                literalsOnly := literalsOnly .AND. unwrapped IS SqlLiteralExpressionContext
                LOOP
            ENDIF
            rawValues[i] := evaluated
        NEXT

        IF !SqlOptimizerWorkAreaScope.TryEnter(target:TableName, OUT VAR scope)
            RETURN NULL
        ENDIF

        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            IF !TryBuildTargetMetadata(target, OUT VAR meta)
                RETURN NULL
            ENDIF
            LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(target:TableName, target:CanonicalExpression, ;
                target:IsSimpleField, target:ExpectedPrefixWidth, FALSE, FALSE, SetDeleted()) AS SqlIndexTagMatch
            IF tagMatch == NULL
                RETURN NULL
            ENDIF

            VAR keyType := ExactKeyType(meta, tagMatch)
            VAR uniqueSeekKeys := List<OBJECT>{rawValues:Length}
            VAR seenCanonical := HashSet<OBJECT>{}
            FOR VAR i := 1 TO rawValues:Length
                VAR rawVal := rawValues[i]
                IF rawVal == NULL
                    LOOP
                ENDIF
                literalsOnly := literalsOnly .AND. IsExactLiteral(keyType, inExpr:Items[i - 1], rawVal)
                LOCAL unusedInclusive := FALSE AS LOGIC
                VAR status := TryPrepareSeekValue(meta, rawVal, XTokenType.EQ, tagMatch:OrderNumber, ;
                    FALSE, OUT VAR normalizedKey, REF unusedInclusive)
                IF status == SqlSeekValueStatus.Unsupported
                    RETURN NULL
                ELSEIF status == SqlSeekValueStatus.Impossible
                    LOOP
                ENDIF
                VAR canonicalKey := BuildCanonicalDedupeKey(meta:FieldType, normalizedKey)
                IF seenCanonical:Add(canonicalKey)
                    uniqueSeekKeys:Add(normalizedKey)
                ENDIF
            NEXT

            IF !SqlIndexHelper.TryActivateCoveredOrder(tagMatch, scope:SavedOrder, recordCount)
                RETURN NULL
            ENDIF

            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount
            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
            VAR keyReader := BuildTagKeyReader(tagMatch)
            LOCAL eqField := IIF(tagMatch:MatchKind == SqlIndexMatchKind.SimpleField, target:FieldName, "") AS STRING

            FOREACH VAR seekKey IN uniqueSeekKeys
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
                RecordTagMatchDiagnostic(tagMatch)
                IF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
                    IF !SqlIndexHelper.TryCollectPrefixRangeRecNos((STRING)seekKey, tagMatch:KeySize, ;
                        descending, 0, recordCount, ;
                        { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                        OUT VAR prefixScanned, keyReader)
                        RETURN NULL
                    ENDIF
                    System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, prefixScanned)
                ELSEIF !SqlIndexHelper.TryCollectEqualitySeekRecNos(seekKey, recordCount, ;
                    { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                    eqField)
                    RETURN NULL
                ENDIF
            NEXT

            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.InListSeeks)
            isExact := literalsOnly .AND. keyType != NULL
            RETURN result
        CATCH ex AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD EvaluateLikeExpression(likeExpr AS SqlLikeExpressionContext, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>) AS RecordBitmap
        IF likeExpr == NULL .OR. likeExpr:IsNegated .OR. ;
           likeExpr:ValueExpression == NULL .OR. likeExpr:PatternExpression == NULL
            RETURN NULL
        ENDIF

        IF !TryExtractOptimizableTarget(likeExpr:ValueExpression, tableAliases, OUT VAR target) .OR. target:IsDeletedExpression
            RETURN NULL
        ENDIF

        IF !TryEvaluateIndexInvariant(likeExpr:PatternExpression, tableAliases, OUT VAR patternObj, OUT VAR patternIsNull) .OR. ;
           patternIsNull .OR. !(patternObj IS STRING VAR pattern)
            RETURN NULL
        ENDIF
        IF !TryExtractLikePrefix(pattern, OUT VAR prefix) .OR. !IsPrintableAscii(prefix)
            RETURN NULL
        ENDIF

        IF !SqlOptimizerWorkAreaScope.TryEnter(target:TableName, OUT VAR scope)
            RETURN NULL
        ENDIF

        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            IF !TryBuildTargetMetadata(target, OUT VAR meta)
                RETURN NULL
            ENDIF
            IF meta:FieldType != "C" .OR. meta:NullableField .OR. meta:BinaryField
                RETURN NULL
            ENDIF

            LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(target:TableName, target:CanonicalExpression, ;
                target:IsSimpleField, target:ExpectedPrefixWidth, FALSE, FALSE, SetDeleted()) AS SqlIndexTagMatch
            IF tagMatch == NULL .OR. !SqlIndexHelper.IsMachineTagCollation(tagMatch:OrderNumber)
                RETURN NULL
            ENDIF

            IF !SqlIndexHelper.TryActivateCoveredOrder(tagMatch, scope:SavedOrder, recordCount)
                RETURN NULL
            ENDIF

            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount

            IF prefix:Length > meta:FieldLength
                // A fixed-width C(FieldLength) value can never start with a longer prefix.
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.LikePrefixSeeks)
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
                RecordTagMatchDiagnostic(tagMatch)
                RETURN result
            ENDIF

            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.LikePrefixSeeks)
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
            RecordTagMatchDiagnostic(tagMatch)

            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC

            IF tagMatch:MatchKind != SqlIndexMatchKind.CompositePrefix .AND. prefix:Length == meta:FieldLength
                LOCAL eqField := IIF(tagMatch:MatchKind == SqlIndexMatchKind.SimpleField, target:FieldName, "") AS STRING
                IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(prefix, recordCount, ;
                    { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                    eqField)
                    RETURN NULL
                ENDIF
                RETURN result
            ENDIF

            LOCAL keyLen := IIF(tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix, tagMatch:KeySize, meta:FieldLength) AS INT
            IF !SqlIndexHelper.TryCollectPrefixRangeRecNos(prefix, keyLen, ;
                descending, meta:FieldPosition, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                OUT VAR scanned, BuildTagKeyReader(tagMatch))
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
            RETURN result
        CATCH ex AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

END CLASS

END NAMESPACE
