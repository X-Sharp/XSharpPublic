//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STRUCTURE SqlCorrelationKeys
    INTERNAL KeyPlans AS List<SqlExpressionPlan>
    // IN reads its value first, then the key fields in the same order as the outer plans.
    INTERNAL Positions AS INT[]

    INTERNAL METHOD CreateProbe() AS SqlCorrelatedKeyProbe
        RETURN SqlCorrelatedKeyProbe{SELF:KeyPlans}

    INTERNAL STATIC METHOD SameCorrelationKeys(first AS SqlCorrelationKeys, nextScan AS SqlCorrelationKeys, outer AS IRdd) AS LOGIC
        IF first:KeyPlans != NULL .AND. first:KeyPlans:Count != nextScan:KeyPlans:Count
            RETURN FALSE
        ENDIF
        FOR VAR i := 0 TO nextScan:KeyPlans:Count - 1
            VAR key := nextScan:KeyPlans[i]
            IF key:Kind != SqlExpressionPlanKind.FieldRef .OR. !Object.ReferenceEquals(key:Column:Source:Rdd, outer) .OR. ;
               (first:KeyPlans != NULL .AND. (first:Positions[i + 1] != nextScan:Positions[i + 1] .OR. ;
                first:KeyPlans[i]:Column:Position != key:Column:Position))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE
END STRUCTURE

INTERNAL STRUCTURE SqlCorrelationPlan
    INTERNAL Query AS FoxSelectContext
    INTERNAL Keys AS SqlCorrelationKeys
    INTERNAL Remainder AS SqlExpressionContext
    INTERNAL DirectScope AS SqlAliasScope
    INTERNAL OuterField AS SqlNameExpressionContext
    INTERNAL Scope AS SqlCorrelationScope
    INTERNAL UseOuterFilter AS LOGIC
    INTERNAL ExistsOnly AS LOGIC
    INTERNAL Counts AS SqlHashMap<USUAL>
END STRUCTURE

INTERNAL STATIC CLASS SqlCorrelationPlanner
    INTERNAL STATIC METHOD Prepare(expression AS SqlSubqueryExpressionContext, ;
        outerScope AS SqlCorrelationScope, result AS SqlSubqueryResult) AS VOID
        VAR query := expression:Subquery
        IF result:Strategy:HasDecorrelatedEvaluator .OR. result:Strategy:ScalarMemo != NULL .OR. !SqlOptimizationEligibility.CanOptimize(outerScope) .OR. ;
           !SqlExpressionSafety.HasStableQueryExpressions(query, SqlReuseScope.Correlated, expression:IsExists())
            RETURN
        ENDIF
        // Building all keys (including independent UNION branches) can evaluate
        // expressions no outer row reaches. Publish only a complete evaluator.
        TRY
            IF expression:IsScalar()
                result:Strategy:ScalarEvaluator := SqlCorrelationScalar.TryCreateScalar(query, outerScope)
                IF result:Strategy:ScalarEvaluator == NULL
                    result:Strategy:ScalarMemo := SqlCorrelationMemoization.TryCreateMemo(query, outerScope)
                ENDIF
            ELSEIF expression:IsExists()
                result:Strategy:ExistsEvaluator := SqlCorrelationMembership.TryCreateExists(query, outerScope)
            ELSEIF expression:IsIn() .OR. expression:IsQuantified()
                result:Strategy:BindMembership(SqlCorrelationMembership.TryCreateMembership(expression, outerScope), expression:IsQuantified())
            ENDIF
            SqlOptimizationDiagnostics.RecordCorrelationPlan(result:Strategy)
        CATCH failure AS Exception WHEN SqlSubqueryPreparation.IsSubqueryCalculationError(failure)
            // Ordinary per-row execution reports the error if and when it is reached.
            RETURN
        END TRY
        RETURN
END CLASS

END NAMESPACE
