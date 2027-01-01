//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Sql
USING System.Collections.Generic
USING XSharp.Parsers
USING XSharp.Data
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL CLASS QueryOptimizer
    PRIVATE STATIC METHOD EvaluateCompareExpression(comparison AS SimpleComparisonInfo, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>, indexOnly AS LOGIC, isExact OUT LOGIC) AS RecordBitmap
        isExact := FALSE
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
                    IF SqlErrors.IsFatalOrStorageException(ex)
                        THROW
                    ENDIF
                END TRY
            ENDIF

            // Single-table callers pass indexOnly=TRUE to avoid performing a
            // redundant full-table DbSetFilter scan when no index tag matches.
            IF indexOnly .OR. comparison:Target == NULL .OR. !comparison:Target:IsSimpleField
                RETURN NULL
            ENDIF

            RETURN ScanComparisonFilter(comparison, recordCount, tableAliases, scope:TargetRdd)
        CATCH failure AS Exception
            scope:Failure := failure
            THROW
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD ScanComparisonFilter(comparison AS SimpleComparisonInfo, recordCount AS LONG, ;
        tableAliases AS IDictionary<STRING, STRING>, targetRdd AS IRdd) AS RecordBitmap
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
        IF !SqlIndexInvariant.TryEvaluateIndexInvariant(comparison:InvariantExpression, tableAliases, OUT VAR invVal, OUT VAR invIsNull) .OR. invIsNull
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
        DbSetFilter(NULL)
        DbSetFilter(filterExpr)
        SqlWorkarea.GoTopFiltered(targetRdd)
        DO WHILE !targetRdd:EoF
            result:SetMatchState((LONG)targetRdd:RecNo, RecordBitmap.RecordMatchState.Match)
            SqlWorkarea.SkipFiltered(targetRdd, 1)
        ENDDO
        RETURN result

    PRIVATE STATIC METHOD EvaluateWithIndex(comparison AS SimpleComparisonInfo, recordCount AS LONG, ;
        savedOrder AS LONG, tableAliases AS IDictionary<STRING, STRING>, isExact OUT LOGIC) AS RecordBitmap
        isExact := FALSE
        LOCAL opText := comparison:NormalizedOperator AS XTokenType
        VAR negate := ExpressionAnalysis.CanonicalOperator(opText) == XTokenType.NEQ
        IF negate
            opText := XTokenType.EQ
        ENDIF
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

        IF !SqlIndexInvariant.TryEvaluateIndexInvariant(comparison:InvariantExpression, tableAliases, OUT VAR invariantValue, OUT VAR isNullValue) .OR. isNullValue
            RETURN NULL
        ENDIF

        IF !TryBuildTargetMetadata(target, OUT VAR meta)
            RETURN NULL
        ENDIF

        // Rushmore multi-tag discovery: find best eligible simple-field, expression,
        // composite-prefix, or FOR !DELETED() (under SET DELETED ON) index tag.
        VAR tagMatch := FindCandidateOrder(comparison:TableName, target, meta)
        IF tagMatch == NULL
            RETURN NULL
        ENDIF

        LOCAL effectiveInclusive := (opText == XTokenType.LTE .OR. opText == XTokenType.GTE) AS LOGIC
        VAR keyStatus := TryPrepareSeekValue(meta, invariantValue, opText, tagMatch:OrderNumber, ;
            target:IsDeletedExpression .OR. target:ExpressionOrder != NULL, OUT VAR normalizedKey, REF effectiveInclusive, tagMatch:TypedSeek)
        IF keyStatus == SqlSeekValueStatus.Unsupported
            RETURN NULL
        ENDIF

        VAR keyType := ExactKeyType(meta, tagMatch)
        VAR exact := IsExactLiteral(keyType, comparison:InvariantExpression, invariantValue)
        // NULL does not satisfy SQL inequality. Complement only a complete two-valued key.
        IF negate .AND. (!exact .OR. meta:NullableField .OR. !target:IsSimpleField)
            RETURN NULL
        ENDIF
        IF !SqlIndexHelper.TryActivateCoveredOrder(tagMatch, savedOrder, recordCount)
            RETURN NULL
        ENDIF

        isExact := exact
        LOCAL result := RecordBitmap{} AS RecordBitmap
        result:Length := recordCount

        IF keyStatus == SqlSeekValueStatus.Impossible
            RETURN result
        ENDIF

        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
        RecordTagMatchDiagnostic(tagMatch)

        LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
        LOCAL keyReader := NULL AS Func<USUAL>
        IF !target:Verified
            keyReader := BuildTagKeyReader(tagMatch)
        ENDIF

        IF opText == XTokenType.EQ .OR. opText == XTokenType.EEQ
            IF !CollectEquality(normalizedKey, comparison:FieldName, tagMatch, descending, recordCount, ;
                keyReader, BitmapCollector(result))
                RETURN NULL
            ENDIF
            RETURN IIF(negate, SqlPredicateResult{result, exact}:Complement():Bitmap, result)
        ENDIF

        VAR lower := opText == XTokenType.GT .OR. opText == XTokenType.GTE
        RETURN CollectNormalizedRange(result, tagMatch, descending, meta, keyType, keyReader, ;
            IIF(lower, normalizedKey, NULL), effectiveInclusive, IIF(lower, NULL, normalizedKey), effectiveInclusive)

    // Store physical record numbers so bitmaps from different tag orders compose.
END CLASS

END NAMESPACE
