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
USING XSharp.Data.Sql
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL ENUM SqlTermCoverage AS BYTE
    MEMBER None := 0
    MEMBER Candidate := 1
    MEMBER Exact := 2
END ENUM

// Keep the original conjunction order, including repeated terms sharing a range probe.
INTERNAL STRUCTURE SqlPredicateCoverage
    INTERNAL Terms AS SqlTermCoverage[]
    INTERNAL Conjuncts AS IList<SqlExpressionContext>
    INTERNAL IndexTerms AS List<SqlSelectIndexSlot>

    INTERNAL PROPERTY Count AS INT GET SELF:IndexTerms?:Count ?? SELF:Terms?:Length ?? 0

    INTERNAL METHOD IsExact(slot AS INT) AS LOGIC
        IF SELF:IndexTerms != NULL
            RETURN SELF:IndexTerms[slot]:Probe:Covered
        ENDIF
        RETURN SELF:Terms[slot + 1] == SqlTermCoverage.Exact
END STRUCTURE

// One slot per original AND leaf. The value is only for the merge attempt.
INTERNAL STRUCTURE SqlComparisonTerm
    INTERNAL Info AS SimpleComparisonInfo
    INTERNAL RangeValue AS OBJECT
END STRUCTURE

PUBLIC PARTIAL CLASS QueryOptimizer
    INTERNAL STATIC METHOD FlattenLogicalTerms(expression AS SqlExpressionContext, operatorType AS XTokenType, ;
        terms AS List<SqlExpressionContext>) AS VOID
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLogicExpressionContext VAR logicExpr .AND. logicExpr:Op:Type == operatorType
            FlattenLogicalTerms(logicExpr:Left, operatorType, terms)
            FlattenLogicalTerms(logicExpr:Right, operatorType, terms)
            RETURN
        ENDIF
        terms:Add(expression)
        RETURN

    PRIVATE STATIC METHOD TryEvaluateConjunction(conjuncts AS IList<SqlExpressionContext>, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>, indexOnly AS LOGIC, ;
        targetTable AS STRING, isExact OUT LOGIC, partialTerms OUT SqlTermCoverage[]) AS RecordBitmap
        partialTerms := NULL
        isExact := FALSE
        IF conjuncts == NULL .OR. conjuncts:Count == 0
            RETURN NULL
        ENDIF
        IF conjuncts:Count == 1
            RETURN TryEvaluateExpression(conjuncts[0], recordCount, tableAliases, indexOnly, targetTable, OUT isExact, OUT VAR _)
        ENDIF

        // Group same-target range comparisons (<, <=, >, >=) so pairs like
        // (Score >= 1500 AND Score <= 1550) or (UPPER(Name) >= 'A' AND UPPER(Name) <= 'C')
        // execute a single O(log N + K) bounded range scan instead of two full-tail O(N) scans.
        VAR rangeGroups := Dictionary<STRING, List<INT>>{StringComparer.OrdinalIgnoreCase}
        VAR terms := SqlComparisonTerm[]{conjuncts:Count}
        FOR VAR i := 1 TO conjuncts:Count
            IF !(conjuncts[i - 1] IS SqlCompareExpressionContext VAR compareExpr) .OR. ;
               !TryExtractSimpleComparison(compareExpr, tableAliases, OUT VAR info)
                LOOP
            ENDIF
            terms[i]:Info := info
            IF !IsRangeOperator(info:NormalizedOperator) .OR. info:Target == NULL .OR. info:Target:IsDeletedExpression .OR. ;
               (!String.IsNullOrEmpty(targetTable) .AND. !String.Equals(info:TableName, targetTable, StringComparison.OrdinalIgnoreCase)) .OR. ;
               !TryEvaluateIndexInvariant(info:InvariantExpression, tableAliases, OUT VAR val, OUT VAR isNullVal) .OR. isNullVal
                LOOP
            ENDIF
            VAR key := info:TableName + "|" + info:Target:CanonicalExpression
            IF !rangeGroups:TryGetValue(key, OUT VAR group)
                group := List<INT>{}
                rangeGroups[key] := group
            ENDIF
            group:Add(i)
            terms[i]:RangeValue := val
        NEXT

        VAR coverage := SqlTermCoverage[]{conjuncts:Count}
        LOCAL combinedBitmap := NULL AS RecordBitmap
        LOCAL combinedTable := NULL AS STRING
        VAR exactCount := 0

        FOREACH VAR groupEntry IN rangeGroups
            VAR indices := groupEntry:Value
            IF indices:Count < 2
                LOOP
            ENDIF
            IF !TryBuildMergedRangeBounds(indices, terms, OUT VAR bounds)
                LOOP
            ENDIF
            VAR boundedBitmap := EvaluateRangeBoundsWithIndex(bounds, recordCount, OUT VAR keyType)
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
            // Even a redundant bound must be safe to omit from the residual check.
            VAR rangeExact := keyType != NULL
            FOREACH VAR idx IN indices
                rangeExact := rangeExact .AND. IsExactLiteral(keyType, terms[idx]:Info:InvariantExpression, terms[idx]:RangeValue)
            NEXT
            FOREACH VAR idx IN indices
                coverage[idx] := IIF(rangeExact, SqlTermCoverage.Exact, SqlTermCoverage.Candidate)
            NEXT
            IF rangeExact
                exactCount += indices:Count
            ENDIF
        NEXT

        FOR VAR i := 1 TO conjuncts:Count
            IF coverage[i] != SqlTermCoverage.None
                LOOP
            ENDIF
            VAR expr := conjuncts[i - 1]
            VAR info := terms[i]:Info
            VAR exprTable := info?:TableName
            IF info == NULL .AND. (expr IS SqlCompareExpressionContext .OR. !TryResolveConjunctTable(expr, tableAliases, OUT exprTable))
                LOOP
            ENDIF
            IF !String.IsNullOrEmpty(targetTable) .AND. !String.Equals(exprTable, targetTable, StringComparison.OrdinalIgnoreCase)
                LOOP
            ENDIF
            VAR bitmap := TryEvaluateExpression(expr, recordCount, tableAliases, indexOnly, targetTable, OUT VAR termExact, OUT VAR _, info)
            IF bitmap == NULL
                LOOP
            ENDIF
            IF termExact
                coverage[i] := SqlTermCoverage.Exact
                exactCount++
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

        isExact := exactCount == conjuncts:Count
        // A fully covered prefix can still leave a residual in the original WHERE.
        IF exactCount > 0
            partialTerms := coverage
        ENDIF
        RETURN combinedBitmap

    PRIVATE STATIC METHOD TryResolveConjunctTable(expr AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, tableName OUT STRING) AS LOGIC
        tableName := NULL
        VAR deps := SqlAliasScope.GetEffectiveTableDependencies(expr, tableAliases)
        IF deps:Count == 1
            tableName := deps[0]
            RETURN TRUE
        ENDIF
        IF deps:Count == 0
            LOCAL unwrapped := SqlExpressionContext.Unwrap(expr) AS SqlExpressionContext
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
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD IsRangeOperator(op AS XTokenType) AS LOGIC
        RETURN op == XTokenType.LT .OR. op == XTokenType.LTE .OR. ;
               op == XTokenType.GT .OR. op == XTokenType.GTE

    PRIVATE STATIC METHOD TryBuildMergedRangeBounds(indices AS List<INT>, ;
        terms AS SqlComparisonTerm[], bounds OUT SqlRangeBounds) AS LOGIC
        bounds := NULL
        VAR firstInfo := terms[indices[0]]:Info
        VAR merged := SqlRangeBounds{}
        merged:TableName := firstInfo:TableName
        merged:FieldName := firstInfo:FieldName
        merged:Target := firstInfo:Target

        FOREACH VAR idx IN indices
            IF !MergeRangeBound(merged, terms[idx]:Info:NormalizedOperator, terms[idx]:RangeValue)
                RETURN FALSE
            ENDIF
        NEXT
        bounds := merged
        RETURN TRUE

    PRIVATE STATIC METHOD MergeRangeBound(bounds AS SqlRangeBounds, op AS XTokenType, val AS OBJECT) AS LOGIC
        VAR lower := op == XTokenType.GT .OR. op == XTokenType.GTE
        VAR inclusive := op == XTokenType.GTE .OR. op == XTokenType.LTE
        VAR previous := IIF(lower, bounds:LowerValue, bounds:UpperValue)
        IF previous != NULL
            IF !TryCompareInvariantValues(previous, val, OUT VAR cmp)
                RETURN FALSE
            ENDIF
            IF IIF(lower, cmp > 0, cmp < 0) .OR. (cmp == 0 .AND. inclusive)
                RETURN TRUE
            ENDIF
        ENDIF
        IF lower
            bounds:HasLower := TRUE
            bounds:LowerValue := val
            bounds:LowerInclusive := inclusive
        ELSE
            bounds:HasUpper := TRUE
            bounds:UpperValue := val
            bounds:UpperInclusive := inclusive
        ENDIF
        RETURN TRUE

    // Only a complete literal range may replace WHERE. Another tag can still supply a bounded probe.
    INTERNAL STATIC METHOD SelectRange(expression AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, field AS RddFieldInfo, allowProbe AS LOGIC, ;
        probe OUT SqlRangeBounds) AS SqlRangeBounds
        probe := NULL
        IF field == NULL .AND. predicate:Kind != SqlExpressionPlanKind.BetweenOp .AND. ;
           predicate:Kind != SqlExpressionPlanKind.AndOp .AND. ;
           !(predicate:Kind == SqlExpressionPlanKind.Compare .AND. IsRangeOperator(predicate:Op))
            RETURN NULL
        ENDIF
        VAR bounds := SqlRangeBounds{}{TableName := rdd:Alias, FieldName := IIF(allowProbe, NULL, field?:Name), ;
            RangeField := field}
        IF !AddSelectBounds(bounds, expression, predicate, aliases)
            RETURN NULL
        ENDIF
        VAR different := field != NULL .AND. bounds:RangeField:Ordinal != field:Ordinal
        // Keep point lookups on the existing seek path.
        IF (different .OR. field == NULL) .AND. !HasRangeSpan(bounds)
            RETURN NULL
        ENDIF
        IF !BindSelectRange(bounds)
            RETURN NULL
        ENDIF
        IF different
            // The ordering tag drives the trial. Keep the filter tag for a bitmap retry.
            probe := bounds
            RETURN NULL
        ENDIF
        RETURN bounds

    PRIVATE STATIC METHOD HasRangeSpan(bounds AS SqlRangeBounds) AS LOGIC
        RETURN !bounds:HasLower .OR. !bounds:HasUpper .OR. ;
            (TryCompareInvariantValues(bounds:LowerValue, bounds:UpperValue, OUT VAR cmp) .AND. cmp < 0)

    INTERNAL STATIC METHOD FindExactFieldOrder(tableName AS STRING, fieldName AS STRING, field AS RddFieldInfo) AS LONG
        VAR tag := SqlIndexHelper.FindMatchingOrder(tableName, fieldName, TRUE, 0, FALSE, TRUE)
        RETURN IIF(HasExactKey(tag, field:FieldTypeStr, field:Length, field:Flags:HasFlag(DBFFieldFlags.Nullable)), ;
            tag:OrderNumber, 0)

    INTERNAL STATIC METHOD BindSelectRange(bounds AS SqlRangeBounds) AS LOGIC
        VAR field := bounds:RangeField
        bounds:OrderNumber := FindExactFieldOrder(bounds:TableName, bounds:FieldName, field)
        IF bounds:OrderNumber == 0
            RETURN FALSE
        ENDIF
        IF field:FieldType != DbFieldType.Integer
            bounds:Compare := BuildFieldToBoundComparer(field:FieldTypeStr)
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD MatchesRangeField(bounds AS SqlRangeBounds, tableName AS STRING, fieldName AS STRING) AS LOGIC
        IF !String.Equals(bounds:TableName, tableName, StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF
        IF bounds:FieldName == NULL
            bounds:FieldName := fieldName
            IF !String.Equals(bounds:RangeField?:Name, fieldName, StringComparison.OrdinalIgnoreCase)
                VAR rdd := SqlWorkarea.TryGetRdd(tableName)
                VAR pos := rdd:FieldIndex(fieldName)
                IF pos <= 0
                    RETURN FALSE
                ENDIF
                VAR field := rdd:GetField(pos)
                // Inverting a range would include NULL keys.
                IF bounds:RangeField == NULL .AND. field:Flags:HasFlag(DBFFieldFlags.Nullable)
                    RETURN FALSE
                ENDIF
                bounds:RangeField := field
            ENDIF
        ENDIF
        RETURN String.Equals(bounds:FieldName, fieldName, StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD AddSelectBounds(bounds AS SqlRangeBounds, expression AS SqlExpressionContext, ;
        predicate AS SqlExpressionPlan, aliases AS IDictionary<STRING,STRING>, keys := NULL AS HashSet<OBJECT>) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
            RETURN predicate:Kind == SqlExpressionPlanKind.AndOp .AND. ;
                AddSelectBounds(bounds, pair:Left, predicate:Left, aliases) .AND. ;
                AddSelectBounds(bounds, pair:Right, predicate:Right, aliases)
        ENDIF
        IF expression IS SqlBetweenExpressionContext VAR between .AND. !between:IsNegated
            RETURN (predicate == NULL .OR. predicate:Kind == SqlExpressionPlanKind.BetweenOp) .AND. ;
                TryExtractSingleTableField(between:ValueExpression, aliases, OUT VAR tableName, OUT VAR fieldName) .AND. ;
                MatchesRangeField(bounds, tableName, fieldName) .AND. ;
                AddSelectBound(bounds, XTokenType.GTE, between:LowerExpression, IIF(predicate != NULL, predicate:Items[0], NULL)) .AND. ;
                AddSelectBound(bounds, XTokenType.LTE, between:UpperExpression, IIF(predicate != NULL, predicate:Items[1], NULL))
        ENDIF
        RETURN expression IS SqlCompareExpressionContext VAR cmp .AND. ;
            (predicate == NULL .OR. predicate:Kind == SqlExpressionPlanKind.Compare) .AND. ;
            TryExtractSimpleComparison(cmp, aliases, OUT VAR info) .AND. info:Target != NULL .AND. info:Target:IsSimpleField .AND. ;
            MatchesRangeField(bounds, info:TableName, info:FieldName) .AND. ;
            AddSelectBound(bounds, info:NormalizedOperator, info:InvariantExpression, IIF(info:FieldOnRight, predicate?:Left, predicate?:Right), keys)

    PRIVATE STATIC METHOD AddSelectBound(bounds AS SqlRangeBounds, op AS XTokenType, expression AS SqlExpressionContext, ;
        operand AS SqlExpressionPlan, keys := NULL AS HashSet<OBJECT>) AS LOGIC
        VAR equality := op == XTokenType.EQ .OR. op == XTokenType.EEQ
        IF (!equality .AND. !IsRangeOperator(op)) .OR. !SelectBoundValue(bounds:RangeField, expression, operand, OUT VAR value)
            RETURN FALSE
        ENDIF
        IF equality
            IF keys != NULL
                keys:Add(BuildCanonicalDedupeKey(bounds:RangeField:FieldTypeStr, value))
                RETURN TRUE
            ENDIF
            RETURN MergeRangeBound(bounds, XTokenType.GTE, value) .AND. MergeRangeBound(bounds, XTokenType.LTE, value)
        ENDIF
        RETURN MergeRangeBound(bounds, op, value)

    INTERNAL STATIC METHOD IsBoundLiteral(field AS RddFieldInfo, expression AS SqlExpressionContext) AS LOGIC
        VAR dateField := field:FieldType == DbFieldType.Date
        VAR literal := IndexLiteral(expression, !dateField)
        RETURN literal != NULL .AND. literal:Token:Type == IIF(dateField, XTokenType.DATE_CONST, XTokenType.NUMERIC_CONST)

    PRIVATE STATIC METHOD SelectBoundValue(field AS RddFieldInfo, expression AS SqlExpressionContext, ;
        operand AS SqlExpressionPlan, value OUT OBJECT) AS LOGIC
        value := NULL
        IF !IsBoundLiteral(field, expression)
            RETURN FALSE
        ENDIF
        IF field:FieldType == DbFieldType.Integer
            value := TryEvaluateIndexInvariant(expression)
            RETURN field:Length == 4 .AND. value IS LONG
        ENDIF
        IF field:FieldType != DbFieldType.Date .AND. field:FieldType != DbFieldType.Number
            RETURN FALSE
        ENDIF
        // An early join probe only needs the SQL value of the literal, never a row expression.
        operand ??= SqlExpressionExecutor.CompileValue(expression, SqlExpressionEvaluationContext{NULL})
        RETURN SelectKeyValue(field, operand:Value(), OUT value)

    PRIVATE STATIC METHOD SelectKeyValue(field AS RddFieldInfo, raw AS USUAL, value OUT OBJECT) AS LOGIC
        value := NULL
        SWITCH field:FieldType
        CASE DbFieldType.Integer
            value := (OBJECT)raw
            RETURN field:Length == 4 .AND. value IS LONG
        CASE DbFieldType.Date
            value := (OBJECT)raw
            VAR day := ToComparisonDateTime(value)
            RETURN day != DateTime.MinValue .AND. day == day:Date
        CASE DbFieldType.Number
            IF RuntimeState.FloatDelta != 0 .OR. !raw:IsNumeric
                RETURN FALSE
            ENDIF
            // Use the SQL value without rounding it to the column's decimal count.
            VAR key := (REAL8)raw
            value := key
            RETURN IsExactNumber(key)
        END SWITCH
        RETURN FALSE

    INTERNAL STATIC METHOD TryExtractSimpleComparison(compareExpr AS SqlCompareExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, info OUT SimpleComparisonInfo) AS LOGIC
        info := NULL
        VAR fieldOnRight := IsInvariantExpression(compareExpr:Left, tableAliases)
        IF fieldOnRight == IsInvariantExpression(compareExpr:Right, tableAliases)
            RETURN FALSE
        ENDIF
        VAR fieldExpr := IIF(fieldOnRight, compareExpr:Right, compareExpr:Left)
        VAR invariantExpr := IIF(fieldOnRight, compareExpr:Left, compareExpr:Right)

        LOCAL tableName := NULL AS STRING
        LOCAL fieldName := NULL AS STRING
        IF TryExtractOptimizableTarget(fieldExpr, tableAliases, OUT VAR target)
            tableName := target:TableName
            fieldName := IIF(target:IsSimpleField, target:FieldName, target:CanonicalExpression)
            fieldExpr := SqlExpressionContext.Unwrap(fieldExpr)
        ELSE
            LOCAL fieldDeps := SqlAliasScope.GetEffectiveTableDependencies(fieldExpr, tableAliases) AS IList<STRING>
            IF fieldDeps:Count != 1 .OR. String.IsNullOrEmpty(fieldDeps[0])
                RETURN FALSE
            ENDIF
            tableName := fieldDeps[0]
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
