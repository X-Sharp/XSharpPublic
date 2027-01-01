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
        IF !SqlIndexInvariant.TryEvaluateIndexInvariant(betweenExpr:LowerExpression, tableAliases, OUT VAR lowerValue, OUT VAR lowerIsNull) .OR. lowerIsNull .OR. ;
           !SqlIndexInvariant.TryEvaluateIndexInvariant(betweenExpr:UpperExpression, tableAliases, OUT VAR upperValue, OUT VAR upperIsNull) .OR. upperIsNull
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

        IF !SqlOptimizerWorkAreaScope.TryEnter(bounds:TableName, OUT VAR scope)
            RETURN NULL
        ENDIF

        TRY
            RETURN ProbeRange(bounds, recordCount, scope:SavedOrder, OUT keyType)
        CATCH ex AS Exception
            IF !scope:CanDecline(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    INTERNAL STATIC METHOD ProbeRange(bounds AS SqlRangeBounds, recordCount AS LONG, savedOrder AS LONG, ;
        keyType OUT STRING) AS RecordBitmap
        keyType := NULL
        VAR target := bounds:Target
        LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
        IF orderCount <= 0
            RETURN NULL
        ENDIF
        IF !TryBuildTargetMetadata(target, OUT VAR meta)
            RETURN NULL
        ENDIF
        VAR tagMatch := FindCandidateOrder(bounds:TableName, target, meta)
        IF tagMatch == NULL
            RETURN NULL
        ENDIF

        LOCAL lowerKey := NULL AS OBJECT
        LOCAL lowerInc := bounds:LowerInclusive AS LOGIC
        IF bounds:HasLower
            LOCAL lowerOp := IIF(bounds:LowerInclusive, XTokenType.GTE, XTokenType.GT) AS XTokenType
            VAR lowerStatus := TryPrepareSeekValue(meta, bounds:LowerValue, lowerOp, tagMatch:OrderNumber, ;
                FALSE, OUT lowerKey, REF lowerInc, tagMatch:TypedSeek)
            IF lowerStatus != SqlSeekValueStatus.Valid
                RETURN NULL
            ENDIF
        ENDIF

        LOCAL upperKey := NULL AS OBJECT
        LOCAL upperInc := bounds:UpperInclusive AS LOGIC
        IF bounds:HasUpper
            LOCAL upperOp := IIF(bounds:UpperInclusive, XTokenType.LTE, XTokenType.LT) AS XTokenType
            VAR upperStatus := TryPrepareSeekValue(meta, bounds:UpperValue, upperOp, tagMatch:OrderNumber, ;
                FALSE, OUT upperKey, REF upperInc, tagMatch:TypedSeek)
            IF upperStatus != SqlSeekValueStatus.Valid
                RETURN NULL
            ENDIF
        ENDIF

        IF !SqlIndexHelper.TryActivateCoveredOrder(tagMatch, savedOrder, recordCount)
            RETURN NULL
        ENDIF

        keyType := ExactKeyType(meta, tagMatch)
        LOCAL result := RecordBitmap{} AS RecordBitmap
        result:Length := recordCount
        LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
        LOCAL keyReader := NULL AS Func<USUAL>
        IF !target:Verified .OR. (bounds:HasLower .AND. bounds:HasUpper)
            keyReader := BuildTagKeyReader(tagMatch)
        ENDIF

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
                RETURN IIF(CollectEquality(lowerKey, bounds:FieldName, tagMatch, descending, recordCount, ;
                    keyReader, BitmapCollector(result)), result, NULL)
            ENDIF
        ENDIF

        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
        RecordTagMatchDiagnostic(tagMatch)
        RETURN CollectNormalizedRange(result, tagMatch, descending, meta, keyType, keyReader, ;
            lowerKey, lowerInc, upperKey, upperInc)
END CLASS

END NAMESPACE
