//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

// Candidate selection and initial record checks remain with the statement.
INTERNAL STRUCTURE SqlBoundWhere
    INTERNAL Predicate AS SqlExpressionPlan
    INTERNAL Qualification AS SqlExpressionPlan
    INTERNAL NeedsRefresh AS LOGIC

    INTERNAL METHOD PrepareSubqueries(expression AS SqlExpressionContext, scope AS SqlCorrelationScope, ;
        results AS SqlSubqueryResultStore, defer := FALSE AS LOGIC) AS LOGIC
        VAR correlated := SqlSubqueryAnalysis.HasCorrelatedInSubquery(expression, scope)
        VAR mode := IIF(correlated .OR. defer, SqlSubqueryPreparationMode.DeferCorrelated, SqlSubqueryPreparationMode.ExecuteImmediately)
        SELF:NeedsRefresh := SqlSubqueryPreparation.PrepareExpression(expression, scope, mode, results)
        RETURN correlated

    INTERNAL METHOD BindQualification(expression AS SqlExpressionContext, facts AS SqlExpressionFacts, scope AS SqlCorrelationScope) AS VOID
        IF SELF:NeedsRefresh
            SELF:Qualification := SqlExpressionSafety.ScalarQualification(expression, REF SELF:Predicate, facts, scope)
        ENDIF
        RETURN

    INTERNAL METHOD Matches(expression AS SqlExpressionContext, scope AS SqlCorrelationScope, results AS SqlSubqueryResultStore) AS LOGIC
        IF !SELF:NeedsRefresh
            RETURN SELF:Predicate:Matches()
        ENDIF
        // UNKNOWN still requires checking scalar cardinality.
        VAR state := IIF(SELF:Qualification == NULL, SqlTriState.True, SELF:Qualification:Evaluate())
        IF state == SqlTriState.False
            RETURN FALSE
        ENDIF
        SqlSubqueryPreparation.PrepareExpression(expression, scope, SqlSubqueryPreparationMode.RefreshCorrelated, results)
        RETURN SELF:Predicate:Matches() .AND. state == SqlTriState.True
END STRUCTURE

END NAMESPACE
