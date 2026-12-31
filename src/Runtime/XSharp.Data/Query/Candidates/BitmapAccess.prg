//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Sql
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

// Exactness describes the predicate over physical records. The caller owns visibility.
INTERNAL STRUCTURE SqlPredicateResult
    INTERNAL Bitmap AS RecordBitmap
    INTERNAL Exact AS LOGIC
    INTERNAL Coverage AS SqlPredicateCoverage

    INTERNAL CONSTRUCTOR(bitmap AS RecordBitmap, exact AS LOGIC)
        SELF:Bitmap := bitmap
        SELF:Exact := bitmap != NULL .AND. exact
        SELF:Coverage := SqlPredicateCoverage{}

    // Only callers with two-valued operands may request a complement or XOR.
    INTERNAL METHOD Complement() AS SqlPredicateResult
        IF !SELF:Exact
            RETURN SqlPredicateResult{}
        ENDIF
        SELF:Bitmap:Not()
        RETURN SELF

    INTERNAL METHOD Combine(op AS XTokenType, other AS SqlPredicateResult) AS SqlPredicateResult
        IF SELF:Bitmap == NULL .OR. other:Bitmap == NULL
            RETURN SqlPredicateResult{}
        ENDIF
        VAR exact := SELF:Exact .AND. other:Exact
        SWITCH op
        CASE XTokenType.AND
            SELF:Bitmap:And(other:Bitmap)
        CASE XTokenType.OR
            SELF:Bitmap:Or(other:Bitmap)
        CASE XTokenType.LOGIC_XOR WHEN exact
            SELF:Bitmap:Xor(other:Bitmap)
        OTHERWISE
            RETURN SqlPredicateResult{}
        END SWITCH
        RETURN SqlPredicateResult{SELF:Bitmap, exact}
END STRUCTURE


// Simple keys that require a duplicate-run seek instead of a numeric or date span.
INTERNAL SEALED CLASS SqlBoundEquality INHERIT SqlLiteralExpressionContext
    INTERNAL Field AS RddFieldInfo
    INTERNAL Key AS OBJECT
    INTERNAL Refine AS Func<LOGIC>
    INTERNAL Target AS SqlOptimizableTarget

    INTERNAL METHOD Probe(rdd AS IRdd, records AS LONG) AS SqlPredicateResult
        VAR simple := SELF:Target == NULL
        VAR name := IIF(simple, SELF:Field:Name, SELF:Target:CanonicalExpression)
        VAR width := IIF(simple, 0, SELF:Target:ExpectedPrefixWidth)
        VAR tag := SqlIndexHelper.FindMatchingOrder(rdd:Alias, name, simple, width, FALSE, TRUE)
        IF tag == NULL .OR. tag:MatchKind != IIF(simple, SqlIndexMatchKind.SimpleField, SqlIndexMatchKind.Expression) .OR. ;
           tag:KeySize != IIF(simple, SELF:Field:Length, width) .OR. !SqlIndexHelper.IsMachineTagCollation(tag:OrderNumber)
            RETURN SqlPredicateResult{}
        ENDIF
        IF SELF:Key IS STRING
            IF tag:KeyType != (INT)__UsualType.String
                RETURN SqlPredicateResult{}
            ENDIF
        ELSEIF tag:KeyType != (INT)__UsualType.Logic .OR. tag:KeySize != 1
            RETURN SqlPredicateResult{}
        ENDIF
        VAR bitmap := SqlIndexHelper.ProbeEquality(rdd, tag:OrderNumber, SELF:Key, SELF:Refine, SELF:Field)
        RETURN IIF(bitmap != NULL .AND. bitmap:Length == records, SqlPredicateResult{bitmap, simple}, SqlPredicateResult{})
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlBitmapAccess
    INTERNAL STATIC METHOD SingleTableCandidates(candidate AS SqlExpressionContext, predicate AS SqlIndexBinding, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, records AS LONG, table := NULL AS STRING) AS RecordBitmap
        IF candidate == NULL
            RETURN NULL
        ENDIF
        RETURN IIF(predicate:IsBound, AdaptiveCandidates(candidate, predicate, aliases, rdd, records), NULL) ?? ;
            QueryOptimizer.OptimizeQuery(candidate, records, aliases, TRUE, table)

    INTERNAL STATIC METHOD AdaptiveCandidates(query AS SqlExpressionContext, predicate AS SqlIndexBinding, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, records AS LONG, ;
        sourceTerms := NULL AS IList<SqlExpressionContext>) AS RecordBitmap
        IF !CanProbe(rdd, records)
            RETURN NULL
        ENDIF
        RETURN PlanTerms(query, predicate, aliases, rdd, records, sourceTerms):Bitmap

    INTERNAL STATIC METHOD PlanTerms(query AS SqlExpressionContext, predicate AS SqlIndexBinding, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, records AS LONG, ;
        sourceTerms := NULL AS IList<SqlExpressionContext>, allowPrepared := FALSE AS LOGIC) AS SqlPredicateResult
        VAR remaining := SmallCandidateLimit
        RETURN PlanTerms(query, predicate, aliases, rdd, records, sourceTerms, allowPrepared, REF remaining)

    PRIVATE STATIC METHOD PlanTerms(query AS SqlExpressionContext, predicate AS SqlIndexBinding, ;
        aliases AS IDictionary<STRING,STRING>, rdd AS IRdd, records AS LONG, ;
        sourceTerms AS IList<SqlExpressionContext>, allowPrepared AS LOGIC, remaining REF INT) AS SqlPredicateResult
        IF query IS SqlCompareExpressionContext VAR comparison .AND. comparison:Right IS SqlBoundEquality VAR equality
            RETURN equality:Probe(rdd, records)
        ENDIF
        IF query IS SqlCompareExpressionContext VAR cmp .AND. cmp:Right IS XBaseBoundValue VAR bound .AND. bound:Range != NULL
            VAR order := bound:Range:Target:ExpressionOrder:OrderNumber
            LOCAL rows := NULL AS RecordBitmap
            SqlWorkarea.RunIndexProbe(rdd, { =>
                rows := QueryOptimizer.ProbeRange(bound:Range, records, order, OUT VAR _)
                RETURN rows != NULL
            }, order)
            RETURN SqlPredicateResult{rows, FALSE}
        ENDIF
        VAR terms := SqlSelectIndexTerms.SelectTerms(query, predicate, aliases, rdd, OUT VAR rangeCount, sourceTerms, allowPrepared)
        IF terms != NULL
            IF predicate:IsStandalone
                FOREACH VAR slot IN terms
                    IF slot:Probe:Keys != NULL .AND. slot:Probe:Keys:Count > SmallCandidateLimit
                        remaining := 0
                        RETURN SqlPredicateResult{}
                    ENDIF
                NEXT
            ENDIF
            IF !allowPrepared .AND. BindCandidateTerms(terms)
                RETURN SqlPredicateResult{ProbeCandidates(rdd, records, terms, rangeCount), TRUE}
            ENDIF
            // A validated conjunction can keep exact indexed leaves and recheck the remainder.
            IF allowPrepared .OR. (predicate:IsStandalone .AND. terms:Count > 1)
                VAR bitmap := CompoundBitmap(rdd, records, terms, rangeCount, OUT VAR complete, OUT VAR coverage)
                RETURN SqlPredicateResult{bitmap, complete}{Coverage := coverage}
            ENDIF
            RETURN SqlPredicateResult{}
        ENDIF

        // Only a fully validated two-valued expression may use independent probes.
        // Never split a failed physical probe or an oversized set.
        IF !predicate:IsStandalone
            RETURN SqlPredicateResult{}
        ENDIF
        IF query IS SqlPrefixExpressionContext VAR prefix
            RETURN PlanTerms(prefix:Expr, predicate, aliases, rdd, records, NULL, FALSE, REF remaining):Complement()
        ENDIF
        IF !(query IS SqlLogicExpressionContext VAR pair)
            RETURN SqlPredicateResult{}
        ENDIF
        IF remaining <= 1
            remaining := 0
            RETURN SqlPredicateResult{}
        ENDIF
        remaining--
        VAR lhs := PlanTerms(pair:Left, predicate, aliases, rdd, records, NULL, FALSE, REF remaining)
        IF remaining == 0 .OR. (lhs:Bitmap == NULL .AND. pair:Op:Type != XTokenType.AND)
            RETURN SqlPredicateResult{}
        ENDIF
        VAR rhs := PlanTerms(pair:Right, predicate, aliases, rdd, records, NULL, FALSE, REF remaining)
        IF remaining == 0
            RETURN SqlPredicateResult{}
        ENDIF
        IF pair:Op:Type == XTokenType.AND .AND. (lhs:Bitmap == NULL .OR. rhs:Bitmap == NULL)
            RETURN SqlPredicateResult{lhs:Bitmap ?? rhs:Bitmap, FALSE}
        ENDIF
        RETURN lhs:Combine(pair:Op:Type, rhs)

    INTERNAL STATIC METHOD CanProbe(rdd AS IRdd, records AS LONG) AS LOGIC
        RETURN rdd != NULL .AND. SupportsCdxProbes(rdd, records) .AND. !SetDeleted() .AND. ;
            SqlSourceStability.IsStableFieldSource(rdd) .AND. SqlWorkarea.GetOrderIntDirect(rdd, DBOI_NUMBER) == 0

    // Both SQL and xBase supply validated terms for one open work area.
    // NULL declines the probe. An empty bitmap is a successful lookup.
    PRIVATE STATIC METHOD ProbeCandidates(rdd AS IRdd, records AS LONG, terms AS List<SqlSelectIndexSlot>, ;
        rangeCount AS INT) AS RecordBitmap
        IF terms:Count == 1
            VAR term := terms[0]:Probe
            IF term:IsPoint
                RETURN PointBitmap(rdd, term, records, TRUE, OUT VAR _, FALSE, OUT VAR _, TRUE)
            ENDIF
            RETURN RangeBitmap(rdd, term:Bounds, records, FALSE, OUT VAR _)
        ENDIF
        RETURN CompoundBitmap(rdd, records, terms, rangeCount, OUT VAR _, OUT VAR _, TRUE)

    // Consumers that need the full candidate set must be able to finish every term.
    INTERNAL STATIC METHOD BindCandidateTerms(terms AS List<SqlSelectIndexSlot>) AS LOGIC
        IF terms == NULL .OR. terms:Count == 0
            RETURN FALSE
        ENDIF
        FOREACH VAR slot IN terms
            VAR term := slot:Probe
            IF term:Intervals != NULL .OR. (term:Bounds:OrderNumber == 0 .AND. !SqlSelectIndexTerms.BindSelectRange(term:Bounds))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE CONST SmallCandidateLimit := SqlCdxProbe.SmallCandidateLimit AS INT

    PRIVATE STATIC METHOD FilterCandidates(rdd AS IRdd, term AS SqlSelectIndexTerm, bitmap AS RecordBitmap) AS VOID
        VAR field := term:Bounds:RangeField:Ordinal
        VAR rec := bitmap:NextMatch(1)
        DO WHILE rec > 0
            SqlWorkarea.GoToChecked(rdd, (DWORD)rec)
            IF !term:Matches(rdd:GetValue(field))
                bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.NoMatch)
            ENDIF
            rec := bitmap:NextMatch(rec + 1)
        ENDDO
        RETURN

    INTERNAL CONST MinCdxProbeRows := 1024 AS INT

    INTERNAL STATIC METHOD SupportsCdxProbes(rdd AS IRdd, records AS LONG) AS LOGIC
        RETURN records >= MinCdxProbeRows .AND. SqlIndexHelper.SupportsBinaryKeyOptimization(rdd)

    INTERNAL STATIC METHOD FilterRemainingTerms(rdd AS IRdd, terms AS List<SqlSelectIndexSlot>, bitmap AS RecordBitmap) AS RecordBitmap
        IF !SqlWorkarea.RunIndexProbe(rdd, { =>
            FOREACH VAR slot IN terms
                VAR term := slot:Probe
                IF term:Covered
                    LOOP
                ENDIF
                FilterCandidates(rdd, term, bitmap)
                term:Covered := TRUE
            NEXT
            RETURN TRUE
        }) .OR. rdd:RecCount != bitmap:Length
            RETURN NULL
        ENDIF
        RETURN bitmap
END CLASS

END NAMESPACE
