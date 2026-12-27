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
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Query

// Each AND leaf retains its own identity, even when several bounds share a probe.
INTERNAL STRUCTURE SqlSelectIndexSlot
    INTERNAL INITONLY Source AS SqlExpressionContext
    INTERNAL INITONLY Probe AS SqlSelectIndexTerm

    INTERNAL CONSTRUCTOR(source AS SqlExpressionContext, probe AS SqlSelectIndexTerm)
        SELF:Source := source
        SELF:Probe := probe
END STRUCTURE

INTERNAL CLASS SqlSelectIndexTerm
    INTERNAL IsPoint AS LOGIC
    INTERNAL Keys AS HashSet<OBJECT>
    INTERNAL Bounds AS SqlRangeBounds
    INTERNAL Intervals AS List<SqlRangeBounds>
    INTERNAL Probed AS LOGIC
    INTERNAL Covered AS LOGIC
    INTERNAL Span AS SqlCdxSpan

    INTERNAL PROPERTY Priority AS INT GET IIF(SELF:IsPoint, 0, IIF(SELF:Bounds:HasLower .AND. SELF:Bounds:HasUpper, 1, 2))

    INTERNAL METHOD Matches(value AS OBJECT) AS LOGIC
        IF SELF:Keys != NULL
            RETURN SELF:Keys:Contains(QueryOptimizer.BuildCanonicalDedupeKey(SELF:Bounds:RangeField:FieldTypeStr, value))
        ENDIF
        RETURN SELF:Bounds:ContainsKey(USUAL{value})
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlSelectIndexTerms
    INTERNAL STATIC METHOD SelectPoints(expression AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, negated := FALSE AS LOGIC) AS SqlSelectIndexTerm
        VAR bounds := SqlRangeBounds{}{TableName := rdd:Alias}
        VAR term := SqlSelectIndexTerm{}{Bounds := bounds, IsPoint := TRUE}
        expression := SqlExpressionContext.Unwrap(expression)
        IF !(expression IS SqlCompareExpressionContext)
            term:Keys := HashSet<OBJECT>{}
        ENDIF
        // Prepared values belong to this execution and are never folded into an OR.
        IF expression IS SqlSubqueryExpressionContext VAR subquery
            IF predicate == NULL .OR. predicate:Kind != SqlExpressionPlanKind.InOp .OR. ;
               subquery:IsNegated != negated .OR. predicate:SubqueryResults == NULL .OR. ;
               !predicate:SubqueryResults:TryGet(subquery, OUT VAR result) .OR. !result:StaticValues .OR. ;
               !result:Execution:IsPrepared .OR. result:Values == NULL .OR. ;
               !QueryOptimizer.TryExtractSingleTableField(subquery:ValueExpression, aliases, OUT VAR tableName, OUT VAR fieldName) .OR. ;
               !MatchesRangeField(bounds, tableName, fieldName) .OR. !BindSelectRange(bounds)
                RETURN NULL
            ENDIF
            FOREACH VAR item IN result:Values
                IF SqlExpressionPlan.IsUnknown(item)
                    IF negated
                        RETURN NULL
                    ENDIF
                    LOOP
                ENDIF
                IF (bounds:RangeField:FieldType == DbFieldType.Number .AND. ;
                   UsualType(item) != __UsualType.Long .AND. UsualType(item) != __UsualType.Float) .OR. ;
                   !SelectKeyValue(bounds:RangeField, item, OUT VAR value)
                    RETURN NULL
                ENDIF
                term:Keys:Add(QueryOptimizer.BuildCanonicalDedupeKey(bounds:RangeField:FieldTypeStr, value))
            NEXT
            RETURN term
        ENDIF
        RETURN IIF(AddPointKeys(term, expression, predicate, aliases, negated), term, NULL)

    // A positive WHERE disjunction can share one set only when every leaf
    // binds to the same field and contributes exact literal keys.
    PRIVATE STATIC METHOD AddPointKeys(term AS SqlSelectIndexTerm, expression AS SqlExpressionContext, ;
        predicate AS SqlExpressionPlan, aliases AS IDictionary<STRING,STRING>, negated := FALSE AS LOGIC) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        VAR bounds := term:Bounds
        IF expression IS SqlLogicExpressionContext VAR pair
            RETURN pair:Op:Type == XTokenType.OR .AND. (predicate == NULL .OR. predicate:Kind == SqlExpressionPlanKind.OrOp) .AND. ;
                AddPointKeys(term, pair:Left, predicate?:Left, aliases) .AND. AddPointKeys(term, pair:Right, predicate?:Right, aliases)
        ELSEIF expression IS SqlCompareExpressionContext VAR cmp
            RETURN (cmp:Op:Type == XTokenType.EQ .OR. cmp:Op:Type == XTokenType.EEQ) .AND. ;
                AddSelectBounds(bounds, cmp, predicate, aliases, term:Keys)
        ENDIF
        IF !(expression IS SqlInListExpressionContext VAR list) .OR. list:IsNegated != negated .OR. ;
           (predicate != NULL .AND. predicate:Kind != SqlExpressionPlanKind.InOp) .OR. ;
           !QueryOptimizer.TryExtractSingleTableField(list:ValueExpression, aliases, OUT VAR tableName, OUT VAR fieldName) .OR. ;
           !MatchesRangeField(bounds, tableName, fieldName)
            RETURN FALSE
        ENDIF
        FOR VAR i := 0 TO list:Items:Count - 1
            VAR item := SqlExpressionContext.Unwrap(list:Items[i])
            IF item IS SqlLiteralExpressionContext VAR literal .AND. literal:Token:Type == XTokenType.NULL
                IF negated
                    RETURN FALSE
                ENDIF
                LOOP
            ENDIF
            IF !SelectBoundValue(bounds:RangeField, item, IIF(predicate != NULL, predicate:Items[i], NULL), OUT VAR value)
                RETURN FALSE
            ENDIF
            term:Keys:Add(QueryOptimizer.BuildCanonicalDedupeKey(bounds:RangeField:FieldTypeStr, value))
        NEXT
        RETURN TRUE

    INTERNAL STATIC METHOD SelectTerms(expression AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, rangeCount OUT INT, ;
        sourceTerms := NULL AS IList<SqlExpressionContext>, allowPrepared := FALSE AS LOGIC) AS List<SqlSelectIndexSlot>
        rangeCount := 0
        VAR terms := List<SqlSelectIndexSlot>{}
        VAR ranges := Dictionary<INT,SqlSelectIndexTerm>{}
        IF predicate != NULL .AND. !AddSelectTerms(expression, predicate, aliases, rdd, terms, ranges, sourceTerms, allowPrepared)
            RETURN NULL
        ENDIF
        // WHERE leaves precede ON leaves. Multi-way joins collect candidates before WHERE is compiled.
        IF sourceTerms != NULL
            FOR VAR i := terms:Count TO sourceTerms:Count - 1
                IF !AddSelectTerms(sourceTerms[i], NULL, aliases, rdd, terms, ranges, sourceTerms)
                    RETURN NULL
                ENDIF
            NEXT
        ENDIF
        FOREACH VAR term IN ranges:Values
            IF !HasRangeSpan(term:Bounds)
                RETURN NULL
            ENDIF
        NEXT
        rangeCount := ranges:Count
        RETURN terms

    PRIVATE STATIC METHOD AddSelectTerms(expression AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, terms AS List<SqlSelectIndexSlot>, ;
        ranges AS Dictionary<INT,SqlSelectIndexTerm>, sourceTerms AS IList<SqlExpressionContext>, ;
        allowPrepared := FALSE AS LOGIC) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        // The compiled operand supplies bound values. Never probe a different syntax node.
        IF predicate != NULL .AND. !Object.ReferenceEquals(predicate:Source, expression)
            RETURN FALSE
        ENDIF
        IF expression IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
            RETURN predicate != NULL .AND. predicate:Kind == SqlExpressionPlanKind.AndOp .AND. ;
                AddSelectTerms(pair:Left, predicate:Left, aliases, rdd, terms, ranges, sourceTerms, allowPrepared) .AND. ;
                AddSelectTerms(pair:Right, predicate:Right, aliases, rdd, terms, ranges, sourceTerms, allowPrepared)
        ENDIF
        // CollectTableConjuncts keeps the original leaves in order, even when aliases interleave.
        IF sourceTerms != NULL .AND. (terms:Count == sourceTerms:Count .OR. ;
           !Object.ReferenceEquals(sourceTerms[terms:Count], expression))
            RETURN TRUE
        ENDIF
        VAR disjunction := expression IS SqlLogicExpressionContext
        IF disjunction .OR. expression IS SqlInListExpressionContext .OR. ;
           (allowPrepared .AND. expression IS SqlSubqueryExpressionContext) .OR. ;
           (expression IS SqlCompareExpressionContext VAR cmp .AND. (cmp:Op:Type == XTokenType.EQ .OR. cmp:Op:Type == XTokenType.EEQ))
            VAR point := SelectPoints(expression, predicate, aliases, rdd)
            IF point != NULL
                terms:Add(SqlSelectIndexSlot{expression, point})
                RETURN TRUE
            ENDIF
            IF !disjunction .OR. sourceTerms != NULL
                RETURN FALSE
            ENDIF
            VAR intervals := SelectIntervals(expression, predicate, aliases, rdd, OUT VAR merged)
            IF !merged
                RETURN FALSE
            ENDIF
            VAR interval := SqlSelectIndexTerm{}{Bounds := intervals[0], Intervals := intervals}
            terms:Add(SqlSelectIndexSlot{expression, interval})
            RETURN TRUE
        ENDIF

        VAR bounds := SqlRangeBounds{}{TableName := rdd:Alias}
        IF !AddSelectBounds(bounds, expression, predicate, aliases)
            RETURN FALSE
        ENDIF

        VAR ordinal := bounds:RangeField:Ordinal
        IF !ranges:TryGetValue(ordinal, OUT VAR term)
            term := SqlSelectIndexTerm{}{Bounds := bounds}
            ranges:Add(ordinal, term)
        ELSEIF (bounds:HasLower .AND. !QueryOptimizer.MergeRangeBound(term:Bounds, ;
                    IIF(bounds:LowerInclusive, XTokenType.GTE, XTokenType.GT), bounds:LowerValue)) .OR. ;
               (bounds:HasUpper .AND. !QueryOptimizer.MergeRangeBound(term:Bounds, ;
                    IIF(bounds:UpperInclusive, XTokenType.LTE, XTokenType.LT), bounds:UpperValue))
            RETURN FALSE
        ENDIF
        terms:Add(SqlSelectIndexSlot{expression, term})
        RETURN TRUE

    PRIVATE STATIC METHOD AddIntervals(expression AS SqlExpressionContext, predicate AS SqlExpressionPlan, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, intervals AS List<SqlRangeBounds>) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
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
        QueryOptimizer.TryCompareInvariantValues(left:LowerValue, right:LowerValue, OUT VAR cmp)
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
            IF other:HasLower .AND. QueryOptimizer.TryCompareInvariantValues(current:UpperValue, other:LowerValue, OUT VAR gap) .AND. ;
               (gap < 0 .OR. (gap == 0 .AND. !current:UpperInclusive .AND. !other:LowerInclusive))
                last++
                intervals[last] := other
            ELSEIF !other:HasUpper .OR. (QueryOptimizer.TryCompareInvariantValues(current:UpperValue, other:UpperValue, OUT VAR cmp) .AND. ;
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
