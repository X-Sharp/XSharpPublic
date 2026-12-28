//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL ENUM SqlSelectBitmapKind
    MEMBER None
    MEMBER Candidates
    MEMBER Partial
    MEMBER Exact
    MEMBER DirectCount
END ENUM

// Coverage belongs to the whole WHERE, even when only a prefix was indexable.
INTERNAL STRUCTURE SqlSelectBitmapResult
    INTERNAL Kind AS SqlSelectBitmapKind
    INTERNAL Bitmap AS RecordBitmap
    INTERNAL Residual AS SqlExpressionPlan
    INTERNAL Aggregate AS SqlAggregateAccess

    INTERNAL CONSTRUCTOR(kind AS SqlSelectBitmapKind, residual AS SqlExpressionPlan, bitmap := NULL AS RecordBitmap)
        SELF:Kind := kind
        SELF:Residual := residual
        SELF:Aggregate := SqlAggregateAccess{}
        SELF:Bitmap := bitmap

    INTERNAL PROPERTY IsExact AS LOGIC GET SELF:Kind == SqlSelectBitmapKind.Exact

    INTERNAL STATIC METHOD Resolve(bitmap AS RecordBitmap, predicate AS SqlExpressionPlan, ;
        complete AS LOGIC, coverage AS SqlPredicateCoverage, whereClause AS SqlExpressionContext, ;
        prefix := NULL AS SqlExpressionContext) AS SqlSelectBitmapResult
        IF bitmap == NULL
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.None, predicate}
        ENDIF
        IF complete
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ExactBitmapPlans)
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.Exact, NULL, bitmap}
        ENDIF
        IF coverage:Count > 0 .AND. SqlResidualPredicate.TryReduce(predicate, whereClause, coverage, prefix, OUT VAR residual)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.PartialBitmapPlans)
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.Partial, residual, bitmap}
        ENDIF
        RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.Candidates, predicate, bitmap}
END STRUCTURE

// Validate the full mapping before pruning. A failed check must leave the compiled tree intact.
INTERNAL STATIC CLASS SqlResidualPredicate
    INTERNAL STATIC METHOD TryReduce(plan AS SqlExpressionPlan, expression AS SqlExpressionContext, ;
        coverage AS SqlPredicateCoverage, prefix AS SqlExpressionContext, residual OUT SqlExpressionPlan) AS LOGIC
        residual := plan
        IF coverage:Count == 0 .OR. plan?:Kind != SqlExpressionPlanKind.AndOp .OR. ;
           (coverage:Conjuncts != NULL .AND. coverage:Conjuncts:Count != coverage:Count)
            RETURN FALSE
        ENDIF
        VAR pos := 0
        IF !Matches(plan, expression, coverage, prefix, REF pos) .OR. pos != coverage:Count
            RETURN FALSE
        ENDIF
        pos := 0
        residual := RemoveExactTerms(plan, coverage, REF pos)
        RETURN TRUE

    PRIVATE STATIC METHOD Matches(plan AS SqlExpressionPlan, expression AS SqlExpressionContext, ;
        coverage AS SqlPredicateCoverage, prefix AS SqlExpressionContext, pos REF INT) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF plan == NULL .OR. expression == NULL .OR. !Object.ReferenceEquals(plan:Source, expression)
            RETURN FALSE
        ENDIF
        IF expression IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
            RETURN plan:Kind == SqlExpressionPlanKind.AndOp .AND. ;
                Matches(plan:Left, pair:Left, coverage, prefix, REF pos) .AND. ;
                Matches(plan:Right, pair:Right, coverage, prefix, REF pos)
        ENDIF
        IF plan:Kind == SqlExpressionPlanKind.AndOp
            RETURN FALSE
        ENDIF
        IF pos == coverage:Count
            // CandidatePrefix may have omitted an unsafe tail. It stays in the residual.
            RETURN prefix != NULL
        ENDIF
        LOCAL source AS SqlExpressionContext
        IF coverage:IndexTerms != NULL
            source := coverage:IndexTerms[pos]:Source
        ELSEIF coverage:Conjuncts != NULL
            source := coverage:Conjuncts[pos]
        ELSEIF pos == 0 .AND. prefix != NULL
            source := SqlExpressionContext.Unwrap(prefix)
        ELSE
            RETURN FALSE
        ENDIF
        pos++
        RETURN Object.ReferenceEquals(expression, source)

    PRIVATE STATIC METHOD RemoveExactTerms(plan AS SqlExpressionPlan, coverage AS SqlPredicateCoverage, pos REF INT) AS SqlExpressionPlan
        IF pos >= coverage:Count
            RETURN plan
        ENDIF
        IF plan:Kind != SqlExpressionPlanKind.AndOp
            VAR exact := coverage:IsExact(pos)
            pos++
            RETURN IIF(exact, NULL, plan)
        ENDIF
        VAR left := RemoveExactTerms(plan:Left, coverage, REF pos)
        VAR right := RemoveExactTerms(plan:Right, coverage, REF pos)
        IF left == NULL .OR. right == NULL
            RETURN left ?? right
        ENDIF
        IF Object.ReferenceEquals(left, plan:Left) .AND. Object.ReferenceEquals(right, plan:Right)
            RETURN plan
        ENDIF
        // The compiled tree remains available to other access attempts.
        RETURN SqlExpressionPlan{}{Kind := SqlExpressionPlanKind.AndOp, Source := plan:Source, Left := left, Right := right}
END CLASS

END NAMESPACE
