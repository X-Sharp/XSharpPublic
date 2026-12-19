//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING XSharp
USING XSharp.Data.Sql
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Query

// Each AND leaf retains its original slot. Bounds on the same field share one probe.
INTERNAL CLASS SqlSelectIndexTerm
    INTERNAL Lookup AS SqlExpressionContext
    INTERNAL Bounds AS SqlRangeBounds
    INTERNAL Intervals AS List<SqlRangeBounds>
    INTERNAL Covered AS LOGIC

    INTERNAL PROPERTY Priority AS INT GET IIF(SELF:Lookup != NULL, 0, IIF(SELF:Bounds:HasLower .AND. SELF:Bounds:HasUpper, 1, 2))
END CLASS

PUBLIC PARTIAL CLASS QueryOptimizer
    INTERNAL STATIC METHOD SelectTerms(expression AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd) AS List<SqlSelectIndexTerm>
        VAR terms := List<SqlSelectIndexTerm>{}
        VAR ranges := Dictionary<INT,SqlSelectIndexTerm>{}
        IF !AddSelectTerms(expression, predicate, aliases, rdd, terms, ranges)
            RETURN NULL
        ENDIF
        FOREACH VAR term IN ranges:Values
            IF !HasRangeSpan(term:Bounds)
                RETURN NULL
            ENDIF
        NEXT
        RETURN terms

    PRIVATE STATIC METHOD AddSelectTerms(expression AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, terms AS List<SqlSelectIndexTerm>, ;
        ranges AS Dictionary<INT,SqlSelectIndexTerm>) AS LOGIC
        expression := UnwrapParentheses(expression)
        IF expression IS SqlLogicExpressionContext VAR pair
            IF pair:Op:Type == XTokenType.AND
                RETURN predicate:Kind == SqlExpressionPlanKind.AndOp .AND. ;
                    AddSelectTerms(pair:Left, predicate:Left, aliases, rdd, terms, ranges) .AND. ;
                    AddSelectTerms(pair:Right, predicate:Right, aliases, rdd, terms, ranges)
            ENDIF
            VAR intervals := SelectIntervals(expression, predicate, aliases, rdd, OUT VAR merged)
            IF !merged
                RETURN FALSE
            ENDIF
            terms:Add(SqlSelectIndexTerm{}{Bounds := intervals[0], Intervals := intervals})
            RETURN TRUE
        ENDIF

        VAR bounds := SqlRangeBounds{}{TableName := rdd:Alias}
        IF expression IS SqlInListExpressionContext VAR list
            IF list:IsNegated .OR. predicate:Kind != SqlExpressionPlanKind.InOp .OR. ;
               !TryExtractSingleTableField(list:ValueExpression, aliases, OUT VAR tableName, OUT VAR fieldName) .OR. ;
               !MatchesRangeField(bounds, tableName, fieldName)
                RETURN FALSE
            ENDIF
            FOR VAR i := 0 TO list:Items:Count - 1
                VAR item := UnwrapParentheses(list:Items[i])
                IF !(item IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type == XTokenType.NULL) .AND. ;
                   !SelectBoundValue(bounds:RangeField, item, predicate:Items[i], OUT VAR _)
                    RETURN FALSE
                ENDIF
            NEXT
        ELSEIF !AddSelectBounds(bounds, expression, predicate, aliases)
            RETURN FALSE
        ENDIF

        IF predicate:Kind == SqlExpressionPlanKind.InOp .OR. (predicate:Kind == SqlExpressionPlanKind.Compare .AND. ;
           (predicate:Op == XTokenType.EQ .OR. predicate:Op == XTokenType.EEQ))
            terms:Add(SqlSelectIndexTerm{}{Lookup := expression})
            RETURN TRUE
        ENDIF

        VAR ordinal := bounds:RangeField:Ordinal
        IF !ranges:TryGetValue(ordinal, OUT VAR term)
            term := SqlSelectIndexTerm{}{Bounds := bounds}
            ranges:Add(ordinal, term)
        ELSEIF (bounds:HasLower .AND. !MergeRangeBound(term:Bounds, ;
                    IIF(bounds:LowerInclusive, XTokenType.GTE, XTokenType.GT), bounds:LowerValue)) .OR. ;
               (bounds:HasUpper .AND. !MergeRangeBound(term:Bounds, ;
                    IIF(bounds:UpperInclusive, XTokenType.LTE, XTokenType.LT), bounds:UpperValue))
            RETURN FALSE
        ENDIF
        terms:Add(term)
        RETURN TRUE

    PRIVATE STATIC METHOD AddIntervals(expression AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, intervals AS List<SqlRangeBounds>) AS LOGIC
        expression := UnwrapParentheses(expression)
        IF expression IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.OR
            RETURN predicate:Kind == SqlExpressionPlanKind.OrOp .AND. ;
                AddIntervals(pair:Left, predicate:Left, aliases, rdd, intervals) .AND. ;
                AddIntervals(pair:Right, predicate:Right, aliases, rdd, intervals)
        ENDIF
        VAR bounds := SqlRangeBounds{}{TableName := rdd:Alias}
        IF !AddSelectBounds(bounds, expression, predicate, aliases) .OR. !HasRangeSpan(bounds) .OR. ;
           (intervals:Count > 0 .AND. intervals[0]:RangeField:Ordinal != bounds:RangeField:Ordinal)
            RETURN FALSE
        ENDIF
        intervals:Add(bounds)
        RETURN TRUE

    PRIVATE STATIC METHOD CompareLower(left AS SqlRangeBounds, right AS SqlRangeBounds) AS INT
        IF !left:HasLower .OR. !right:HasLower
            RETURN left:HasLower:CompareTo(right:HasLower)
        ENDIF
        TryCompareInvariantValues(left:LowerValue, right:LowerValue, OUT VAR cmp)
        // A closed interval can bridge two intervals open at the same endpoint.
        RETURN IIF(cmp == 0, right:LowerInclusive:CompareTo(left:LowerInclusive), cmp)

    INTERNAL STATIC METHOD SelectIntervals(expression AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, merged OUT LOGIC) AS List<SqlRangeBounds>
        merged := FALSE
        VAR intervals := List<SqlRangeBounds>{}
        IF !AddIntervals(expression, predicate, aliases, rdd, intervals)
            RETURN NULL
        ENDIF
        intervals:Sort({ left, right => CompareLower(left, right) })
        VAR last := 0
        FOR VAR i := 1 TO intervals:Count - 1
            VAR current := intervals[last]
            VAR other := intervals[i]
            IF !current:HasUpper
                EXIT
            ENDIF
            IF other:HasLower .AND. TryCompareInvariantValues(current:UpperValue, other:LowerValue, OUT VAR gap) .AND. ;
               (gap < 0 .OR. (gap == 0 .AND. !current:UpperInclusive .AND. !other:LowerInclusive))
                last++
                intervals[last] := other
            ELSEIF !other:HasUpper .OR. (TryCompareInvariantValues(current:UpperValue, other:UpperValue, OUT VAR cmp) .AND. ;
                   (cmp < 0 .OR. (cmp == 0 .AND. other:UpperInclusive)))
                current:HasUpper := other:HasUpper
                current:UpperValue := other:UpperValue
                current:UpperInclusive := other:UpperInclusive
            ENDIF
        NEXT
        IF last + 1 < intervals:Count
            merged := TRUE
            intervals:RemoveRange(last + 1, intervals:Count - last - 1)
        ENDIF
        RETURN intervals

END CLASS

END NAMESPACE
