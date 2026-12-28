//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED CLASS SqlJoinPredicate
    INTERNAL INITONLY Plan AS SqlExpressionPlan
    // Only correlated expressions need to be retained for refresh.
    PRIVATE INITONLY RefreshExpression AS SqlExpressionContext

    PRIVATE CONSTRUCTOR(plan AS SqlExpressionPlan, refreshExpression AS SqlExpressionContext)
        SELF:Plan := plan
        SELF:RefreshExpression := refreshExpression

    INTERNAL METHOD Matches(scope AS SqlCorrelationScope, results AS SqlSubqueryResultStore) AS LOGIC
        IF SELF:RefreshExpression != NULL
            SqlSubqueryPreparation.PrepareExpression(SELF:RefreshExpression, scope, ;
                SqlSubqueryPreparationMode.RefreshCorrelated, results)
        ENDIF
        RETURN SELF:Plan:Evaluate() == SqlTriState.True

    INTERNAL STATIC METHOD Bind(expression AS SqlExpressionContext, scope AS SqlCorrelationScope, ;
        context AS SqlExpressionEvaluationContext) AS SqlJoinPredicate
        VAR refresh := SqlSubqueryPreparation.PrepareExpression(expression, scope, ;
            SqlSubqueryPreparationMode.DeferCorrelated, context:SubqueryResults)
        RETURN SqlJoinPredicate{SqlExpressionExecutor.CompilePredicate(expression, context), IIF(refresh, expression, NULL)}
END CLASS

INTERNAL SEALED CLASS SqlJoinPredicateBundle
    INTERNAL Plans AS List<SqlJoinPredicate>
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL ChildScope AS SqlCorrelationScope

    INTERNAL STATIC METHOD Bind(selectCtx AS FoxSelectContext, ;
        state AS SqlOuterJoinRuntimeState, childScope AS SqlCorrelationScope, selectPlan AS LOGIC) AS SqlJoinPredicateBundle
        VAR plans := List<SqlJoinPredicate>{selectCtx:Joins:Count}
        VAR subqueryResults := SqlSubqueryResultStore{}
        VAR nullExtendedTables := state?:NullExtendedTables
        VAR aliasScope := state?:DirectFieldScope ?? childScope:AliasScope
        VAR evaluationContext := SqlExpressionEvaluationContext{aliasScope, subqueryResults, NULL, nullExtendedTables, selectPlan}
        evaluationContext:DirectFieldScope := state?:DirectFieldScope
        FOR LOCAL joinIndex := 0 AS INT TO selectCtx:Joins:Count - 1
            VAR onClause := selectCtx:Joins[joinIndex]:OnClause
            IF onClause == NULL
                plans:Add(NULL)
            ELSE
                plans:Add(SqlJoinPredicate.Bind(onClause, childScope, evaluationContext))
            ENDIF
        NEXT
        RETURN SqlJoinPredicateBundle{}{Plans := plans, SubqueryResults := subqueryResults, ChildScope := childScope}
END CLASS

END NAMESPACE
