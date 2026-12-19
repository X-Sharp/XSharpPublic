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
    PRIVATE STATIC METHOD FlattenLogicalTerms(expression AS SqlExpressionContext, operatorType AS XTokenType, ;
        terms AS List<SqlExpressionContext>) AS VOID
        expression := UnwrapParentheses(expression)
        IF expression IS SqlLogicExpressionContext VAR logicExpr .AND. logicExpr:Op:Type == operatorType
            FlattenLogicalTerms(logicExpr:Left, operatorType, terms)
            FlattenLogicalTerms(logicExpr:Right, operatorType, terms)
            RETURN
        ENDIF
        terms:Add(expression)
        RETURN

    PRIVATE STATIC METHOD TryEvaluateConjunction(conjuncts AS IList<SqlExpressionContext>, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>, indexOnly AS LOGIC, ;
        targetTable AS STRING, isExact OUT LOGIC) AS RecordBitmap
        isExact := FALSE
        IF conjuncts == NULL .OR. conjuncts:Count == 0
            RETURN NULL
        ENDIF
        IF conjuncts:Count == 1
            RETURN TryEvaluateExpression(conjuncts[0], recordCount, tableAliases, indexOnly, targetTable, OUT isExact)
        ENDIF

        // Group same-target range comparisons (<, <=, >, >=) so pairs like
        // (Score >= 1500 AND Score <= 1550) or (UPPER(Name) >= 'A' AND UPPER(Name) <= 'C')
        // execute a single O(log N + K) bounded range scan instead of two full-tail O(N) scans.
        VAR rangeGroups := Dictionary<STRING, List<INT>>{StringComparer.OrdinalIgnoreCase}
        VAR rangeInfos := Dictionary<INT, SimpleComparisonInfo>{}
        VAR rangeValues := Dictionary<INT, OBJECT>{}
        FOR LOCAL i := 0 AS INT TO conjuncts:Count - 1
            LOCAL unwrapped := UnwrapParentheses(conjuncts[i]) AS SqlExpressionContext
            IF unwrapped IS SqlCompareExpressionContext VAR compareExpr
                IF TryExtractSimpleComparison(compareExpr, tableAliases, OUT VAR info) .AND. ;
                   IsRangeOperator(info:NormalizedOperator) .AND. ;
                   info:Target != NULL .AND. !info:Target:IsDeletedExpression .AND. ;
                   (String.IsNullOrEmpty(targetTable) .OR. ;
                    String.Equals(info:TableName, targetTable, StringComparison.OrdinalIgnoreCase))
                    IF TryEvaluateIndexInvariant(info:InvariantExpression, tableAliases, OUT VAR val, OUT VAR isNullVal) .AND. !isNullVal
                        LOCAL key := info:TableName + "|" + info:Target:CanonicalExpression AS STRING
                        IF !rangeGroups:TryGetValue(key, OUT VAR group)
                            group := List<INT>{}
                            rangeGroups[key] := group
                        ENDIF
                        group:Add(i)
                        rangeInfos[i] := info
                        rangeValues[i] := val
                    ENDIF
                ENDIF
            ENDIF
        NEXT

        LOCAL consumed := LOGIC[]{conjuncts:Count} AS LOGIC[]
        LOCAL combinedBitmap := NULL AS RecordBitmap
        LOCAL combinedTable := NULL AS STRING
        VAR allExact := TRUE

        FOREACH VAR groupEntry IN rangeGroups
            VAR indices := groupEntry:Value
            IF indices:Count < 2
                LOOP
            ENDIF
            IF !TryBuildMergedRangeBounds(indices, rangeInfos, rangeValues, OUT VAR bounds)
                LOOP
            ENDIF
            VAR boundedBitmap := EvaluateRangeBoundsWithIndex(bounds, recordCount, OUT VAR rangeExact)
            IF boundedBitmap == NULL
                LOOP
            ENDIF
            IF combinedTable == NULL
                combinedTable := bounds:TableName
            ELSEIF !String.Equals(combinedTable, bounds:TableName, StringComparison.OrdinalIgnoreCase)
                RETURN NULL
            ENDIF
            IF combinedBitmap == NULL
                combinedBitmap := boundedBitmap
            ELSE
                combinedBitmap:And(boundedBitmap)
            ENDIF
            allExact := allExact .AND. rangeExact
            FOREACH VAR idx IN indices
                // Even a redundant bound must be safe to omit from the residual check.
                allExact := allExact .AND. rangeValues[idx] IS LONG .AND. IsIndexLiteral(rangeInfos[idx]:InvariantExpression)
                consumed[idx + 1] := TRUE
            NEXT
        NEXT

        FOR LOCAL i := 0 AS INT TO conjuncts:Count - 1
            IF consumed[i + 1]
                LOOP
            ENDIF
            VAR expr := conjuncts[i]
            IF !TryResolveConjunctTable(expr, tableAliases, OUT VAR exprTable) .OR. ;
               (!String.IsNullOrEmpty(targetTable) .AND. !String.Equals(exprTable, targetTable, StringComparison.OrdinalIgnoreCase))
                allExact := FALSE
                LOOP
            ENDIF
            VAR bitmap := TryEvaluateExpression(expr, recordCount, tableAliases, indexOnly, targetTable, OUT VAR termExact)
            allExact := allExact .AND. bitmap != NULL .AND. termExact
            IF bitmap == NULL
                LOOP
            ENDIF
            IF combinedTable == NULL
                combinedTable := exprTable
            ELSEIF !String.Equals(combinedTable, exprTable, StringComparison.OrdinalIgnoreCase)
                RETURN NULL
            ENDIF
            IF combinedBitmap == NULL
                combinedBitmap := bitmap
            ELSE
                combinedBitmap:And(bitmap)
            ENDIF
        NEXT

        isExact := allExact .AND. combinedBitmap != NULL
        RETURN combinedBitmap

    PRIVATE STATIC METHOD TryResolveConjunctTable(expr AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, tableName OUT STRING) AS LOGIC
        tableName := NULL
        VAR deps := GetEffectiveTableDependencies(expr, tableAliases)
        IF deps:Count == 1
            tableName := deps[0]
            RETURN TRUE
        ENDIF
        IF deps:Count == 0
            LOCAL unwrapped := UnwrapParentheses(expr) AS SqlExpressionContext
            IF TryExtractDeletedTarget(unwrapped, tableAliases, OUT VAR deletedTarget)
                tableName := deletedTarget:TableName
                RETURN TRUE
            ENDIF
            IF unwrapped IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op != NULL .AND. ;
               (prefix:Op:Type == XTokenType.NOT .OR. prefix:Op:Type == XTokenType.EXCLAMATIONMARK .OR. prefix:Op:Type == XTokenType.LOGIC_NOT) .AND. ;
               TryExtractDeletedTarget(prefix:Expr, tableAliases, OUT VAR negatedDeletedTarget)
                tableName := negatedDeletedTarget:TableName
                RETURN TRUE
            ENDIF
            IF unwrapped IS SqlCompareExpressionContext VAR cmp
                IF TryExtractSimpleComparison(cmp, tableAliases, OUT VAR info) .AND. info:Target != NULL .AND. info:Target:IsDeletedExpression
                    tableName := info:TableName
                    RETURN TRUE
                ENDIF
            ENDIF
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD IsRangeOperator(op AS XTokenType) AS LOGIC
        RETURN op == XTokenType.LT .OR. op == XTokenType.LTE .OR. ;
               op == XTokenType.GT .OR. op == XTokenType.GTE

    PRIVATE STATIC METHOD TryBuildMergedRangeBounds(indices AS List<INT>, ;
        rangeInfos AS Dictionary<INT, SimpleComparisonInfo>, ;
        rangeValues AS Dictionary<INT, OBJECT>, bounds OUT SqlRangeBounds) AS LOGIC
        bounds := NULL
        VAR firstInfo := rangeInfos[indices[0]]
        VAR merged := SqlRangeBounds{}
        merged:TableName := firstInfo:TableName
        merged:FieldName := firstInfo:FieldName
        merged:Target := firstInfo:Target

        FOREACH VAR idx IN indices
            VAR info := rangeInfos[idx]
            VAR val := rangeValues[idx]
            LOCAL op := info:NormalizedOperator AS XTokenType
            IF op == XTokenType.GT .OR. op == XTokenType.GTE
                LOCAL isInc := (op == XTokenType.GTE) AS LOGIC
                IF !merged:HasLower
                    merged:HasLower := TRUE
                    merged:LowerValue := val
                    merged:LowerInclusive := isInc
                ELSE
                    IF !TryCompareInvariantValues(merged:LowerValue, val, OUT VAR cmp)
                        RETURN FALSE
                    ENDIF
                    IF cmp < 0
                        merged:LowerValue := val
                        merged:LowerInclusive := isInc
                    ELSEIF cmp == 0
                        merged:LowerInclusive := merged:LowerInclusive .AND. isInc
                    ENDIF
                ENDIF
            ELSEIF op == XTokenType.LT .OR. op == XTokenType.LTE
                LOCAL isInc := (op == XTokenType.LTE) AS LOGIC
                IF !merged:HasUpper
                    merged:HasUpper := TRUE
                    merged:UpperValue := val
                    merged:UpperInclusive := isInc
                ELSE
                    IF !TryCompareInvariantValues(merged:UpperValue, val, OUT VAR cmp)
                        RETURN FALSE
                    ENDIF
                    IF cmp > 0
                        merged:UpperValue := val
                        merged:UpperInclusive := isInc
                    ELSEIF cmp == 0
                        merged:UpperInclusive := merged:UpperInclusive .AND. isInc
                    ENDIF
                ENDIF
            ENDIF
        NEXT

        IF !merged:HasLower .AND. !merged:HasUpper
            RETURN FALSE
        ENDIF
        bounds := merged
        RETURN TRUE

    INTERNAL STATIC METHOD TryExtractSimpleComparison(compareExpr AS SqlCompareExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, info OUT SimpleComparisonInfo) AS LOGIC
        info := NULL
        LOCAL leftInvariant := IsInvariantExpression(compareExpr:Left, tableAliases) AS LOGIC
        LOCAL rightInvariant := IsInvariantExpression(compareExpr:Right, tableAliases) AS LOGIC

        LOCAL fieldExpr := NULL AS SqlExpressionContext
        LOCAL invariantExpr := NULL AS SqlExpressionContext
        LOCAL fieldOnRight := FALSE AS LOGIC

        IF leftInvariant .AND. !rightInvariant
            fieldExpr := compareExpr:Right
            invariantExpr := compareExpr:Left
            fieldOnRight := TRUE
        ELSEIF rightInvariant .AND. !leftInvariant
            fieldExpr := compareExpr:Left
            invariantExpr := compareExpr:Right
        ELSE
            RETURN FALSE
        ENDIF

        LOCAL tableName := NULL AS STRING
        LOCAL fieldName := NULL AS STRING
        IF TryExtractOptimizableTarget(fieldExpr, tableAliases, OUT VAR target)
            tableName := target:TableName
            fieldName := IIF(target:IsSimpleField, target:FieldName, target:CanonicalExpression)
            fieldExpr := UnwrapParentheses(fieldExpr)
        ELSE
            LOCAL fieldDeps := GetEffectiveTableDependencies(fieldExpr, tableAliases) AS IList<STRING>
            IF fieldDeps:Count != 1 .OR. String.IsNullOrEmpty(fieldDeps[0])
                RETURN FALSE
            ENDIF
            tableName := fieldDeps[0]
            fieldName := fieldExpr:ToString()
        ENDIF

        LOCAL normalizedOp := compareExpr:Op:Type AS XTokenType
        IF fieldOnRight
            SWITCH normalizedOp
            CASE XTokenType.LT;  normalizedOp := XTokenType.GT
            CASE XTokenType.GT;  normalizedOp := XTokenType.LT
            CASE XTokenType.LTE; normalizedOp := XTokenType.GTE
            CASE XTokenType.GTE; normalizedOp := XTokenType.LTE
            END SWITCH
        ENDIF

        info := SimpleComparisonInfo{}
        info:TableName := tableName
        info:FieldExpression := fieldExpr
        info:FieldName := fieldName
        info:Target := target
        info:InvariantExpression := invariantExpr
        info:NormalizedOperator := normalizedOp
        info:FieldOnRight := fieldOnRight
        RETURN TRUE

END CLASS

END NAMESPACE
