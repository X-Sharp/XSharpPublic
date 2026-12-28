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

INTERNAL PARTIAL STATIC CLASS SqlSelectIndexTerms
    // Only a complete literal range may replace WHERE. Another tag can still supply a bounded probe.
    INTERNAL STATIC METHOD SelectRange(expression AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, field AS RddFieldInfo, allowProbe AS LOGIC, ;
        probe OUT SqlRangeBounds) AS SqlRangeBounds
        probe := NULL
        IF field == NULL .AND. predicate:Kind != SqlExpressionPlanKind.BetweenOp .AND. ;
           predicate:Kind != SqlExpressionPlanKind.AndOp .AND. ;
           !(predicate:Kind == SqlExpressionPlanKind.Compare .AND. QueryOptimizer.IsRangeOperator(predicate:Op))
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
            (QueryOptimizer.TryCompareInvariantValues(bounds:LowerValue, bounds:UpperValue, OUT VAR cmp) .AND. cmp < 0)

    INTERNAL STATIC METHOD FindExactFieldOrder(tableName AS STRING, fieldName AS STRING, field AS RddFieldInfo) AS LONG
        VAR tag := SqlIndexHelper.FindMatchingOrder(tableName, fieldName, TRUE, 0, FALSE, TRUE)
        RETURN IIF(QueryOptimizer.HasExactKey(tag, field:FieldTypeStr, field:Length, field:Flags:HasFlag(DBFFieldFlags.Nullable)), ;
            tag:OrderNumber, 0)

    INTERNAL STATIC METHOD BindSelectRange(bounds AS SqlRangeBounds) AS LOGIC
        VAR field := bounds:RangeField
        bounds:OrderNumber := FindExactFieldOrder(bounds:TableName, bounds:FieldName, field)
        IF bounds:OrderNumber == 0
            RETURN FALSE
        ENDIF
        IF field:FieldType != DbFieldType.Integer
            bounds:Compare := QueryOptimizer.BuildFieldToBoundComparer(field:FieldTypeStr)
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
                QueryOptimizer.TryExtractSingleTableField(between:ValueExpression, aliases, OUT VAR tableName, OUT VAR fieldName) .AND. ;
                MatchesRangeField(bounds, tableName, fieldName) .AND. ;
                AddSelectBound(bounds, XTokenType.GTE, between:LowerExpression, IIF(predicate != NULL, predicate:Items[0], NULL)) .AND. ;
                AddSelectBound(bounds, XTokenType.LTE, between:UpperExpression, IIF(predicate != NULL, predicate:Items[1], NULL))
        ENDIF
        RETURN expression IS SqlCompareExpressionContext VAR cmp .AND. ;
            (predicate == NULL .OR. predicate:Kind == SqlExpressionPlanKind.Compare) .AND. ;
            QueryOptimizer.TryExtractSimpleComparison(cmp, aliases, OUT VAR info) .AND. info:Target != NULL .AND. info:Target:IsSimpleField .AND. ;
            MatchesRangeField(bounds, info:TableName, info:FieldName) .AND. ;
            AddSelectBound(bounds, info:NormalizedOperator, info:InvariantExpression, IIF(info:FieldOnRight, predicate?:Left, predicate?:Right), keys)

    PRIVATE STATIC METHOD AddSelectBound(bounds AS SqlRangeBounds, op AS XTokenType, expression AS SqlExpressionContext, ;
        operand AS SqlExpressionPlan, keys := NULL AS HashSet<OBJECT>) AS LOGIC
        VAR equality := op == XTokenType.EQ .OR. op == XTokenType.EEQ
        IF (!equality .AND. !QueryOptimizer.IsRangeOperator(op)) .OR. !SelectBoundValue(bounds:RangeField, expression, operand, OUT VAR value)
            RETURN FALSE
        ENDIF
        IF equality
            IF keys != NULL
                keys:Add(QueryOptimizer.BuildCanonicalDedupeKey(bounds:RangeField:FieldTypeStr, value))
                RETURN TRUE
            ENDIF
            RETURN QueryOptimizer.MergeRangeBound(bounds, XTokenType.GTE, value) .AND. QueryOptimizer.MergeRangeBound(bounds, XTokenType.LTE, value)
        ENDIF
        RETURN QueryOptimizer.MergeRangeBound(bounds, op, value)

    PRIVATE STATIC METHOD SelectBoundValue(field AS RddFieldInfo, expression AS SqlExpressionContext, ;
        operand AS SqlExpressionPlan, value OUT OBJECT) AS LOGIC
        value := NULL
        IF !SqlKeySemantics.IsBoundLiteral(field, expression)
            RETURN FALSE
        ENDIF
        IF field:FieldType == DbFieldType.Integer
            value := SqlIndexInvariant.TryEvaluateIndexInvariant(expression)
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
            VAR day := QueryOptimizer.ToComparisonDateTime(value)
            RETURN day != DateTime.MinValue .AND. day == day:Date
        CASE DbFieldType.Number
            IF RuntimeState.FloatDelta != 0 .OR. !raw:IsNumeric
                RETURN FALSE
            ENDIF
            // Use the SQL value without rounding it to the column's decimal count.
            VAR key := (REAL8)raw
            value := key
            RETURN QueryOptimizer.IsExactNumber(key)
        END SWITCH
        RETURN FALSE
END CLASS

END NAMESPACE
