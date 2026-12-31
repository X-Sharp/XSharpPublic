//
// Copyright (c) XSharp B.V. All Rights Reserved.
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
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlDmlPredicate
    INTERNAL STATIC METHOD StableDmlTarget(target AS IRdd) AS LOGIC
        RETURN DbTransactionManager.CurrentLevel == 0 .AND. SqlSourceStability.CanBindFields(target) .AND. ;
            target IS IDbTransactableRdd VAR tx .AND. !tx:AutoEnlist .AND. ;
            target IS IDbWriteRules VAR rules .AND. !rules:HasWriteRules

    INTERNAL STATIC METHOD BufferedTarget(target AS IRdd) AS IVfpBufferedDml
        IF !SqlCommandPolicy.IsCommon .AND. target IS IVfpBufferedDml VAR buffer .AND. buffer:BufferMode > 1
            RETURN buffer
        ENDIF
        RETURN NULL

    // Only the target is checked after write callbacks. A secondary alias may have been reopened.
    INTERNAL STATIC METHOD DmlEvaluationContext(plan AS SqlDmlPlan, target AS IRdd) AS SqlExpressionEvaluationContext
        VAR scope := plan:OuterScope
        VAR context := SqlExpressionEvaluationContext{scope:AliasScope, plan:SubqueryResults, NULL, scope:NullExtendedTables}
        IF BufferedTarget(target) != NULL
            plan:BufferedTarget := TRUE
        ELSEIF target != NULL .AND. !plan:WhereFacts:ContainsSubquery .AND. SqlOptimizationEligibility.CanOptimize(scope) .AND. StableDmlTarget(target)
            context:DirectFieldScope := scope:AliasScope
        ENDIF
        RETURN context

    // VFP checks the predicate on the current record before moving to the first
    // candidate. Do not execute user code, object properties or subqueries twice.
    PRIVATE STATIC METHOD CanCheckInitialPredicate(expression AS SqlExpressionContext, scope AS SqlAliasScope) AS LOGIC
        IF expression IS SqlNameExpressionContext VAR name
            RETURN scope:TryResolveField(name, OUT VAR _, OUT VAR _, FALSE)
        ENDIF
        IF expression IS SqlAggregateExpressionContext .OR. expression IS SqlSimpleExpressionContext .OR. ;
           expression IS SqlSubqueryExpressionContext .OR. (expression IS SqlFunctionCallExpressionContext VAR fn .AND. ;
           !SqlFunctionMetadata.IsSqlScalar(fn))
            RETURN FALSE
        ENDIF
        LOCAL safe := TRUE AS LOGIC
        expression:ForEachChild({ child => safe := safe .AND. CanCheckInitialPredicate(child, scope) })
        RETURN safe

    INTERNAL STATIC METHOD CheckInitialPredicate(expression AS SqlExpressionContext, scope AS SqlAliasScope, ;
        predicate := NULL AS SqlExpressionPlan) AS VOID
        IF !SqlExpressionSafety.CanSkipPredicate(expression, scope) .AND. CanCheckInitialPredicate(expression, scope)
            predicate ??= SqlExpressionExecutor.CompilePredicate(expression, SqlExpressionEvaluationContext{scope, NULL, NULL, NULL})
            predicate:Matches()
        ENDIF
        RETURN

    INTERNAL STATIC METHOD PrepareDmlWhere(whereClause AS SqlExpressionContext, plan AS SqlDmlPlan, ;
        evaluationContext AS SqlExpressionEvaluationContext, hasSetSubquery := FALSE AS LOGIC) AS VOID
        IF whereClause == NULL
            RETURN
        ENDIF
        IF plan:WhereFacts:ContainsSubquery
            IF hasSetSubquery
                THROW Error{"VFP UPDATE cannot combine a SET subquery with a WHERE subquery"}
            ENDIF
            SqlColumnValidation.ValidateNestedSubqueries(whereClause, plan:OuterScope)
            plan:HasCorrelatedSubquery := plan:Filter:PrepareSubqueries(whereClause, plan:OuterScope, plan:SubqueryResults, plan IS SqlUpdatePlan)
        ENDIF
        // For a buffered target the last visited candidate determines which write remains pending.
        VAR canProbe := IIF(!plan:BufferedTarget, SqlOptimizationEligibility.CanOptimize(plan:OuterScope), ;
            !plan:OuterScope:HasVolatileExpressions .AND. !plan:WhereFacts:ContainsSubquery)
        IF !hasSetSubquery .AND. !plan:Filter:NeedsRefresh .AND. canProbe
            VAR candidate := SqlExpressionSafety.CandidatePredicate(whereClause, plan:OuterScope:AliasScope, plan:SubqueryResults, ;
                plan:OuterScope:AliasScope:Count == 1)
            IF evaluationContext:NullExtendedTables == NULL .OR. candidate == whereClause
                plan:CandidateClause := candidate
            ENDIF
        ENDIF
        plan:Filter:Predicate := SqlExpressionExecutor.CompilePredicate(whereClause, evaluationContext, plan:WhereFacts)
        IF plan:OuterScope:OwnAliases:Count == 1
            CheckInitialPredicate(whereClause, plan:OuterScope:AliasScope, plan:Filter:Predicate)
        ENDIF
        plan:Filter:BindQualification(whereClause, plan:WhereFacts, plan:OuterScope)
        RETURN

    INTERNAL STATIC METHOD EvaluateDmlWhere(targetRdd AS IRdd, targetRecord AS LONG, ;
        whereClause AS SqlExpressionContext, plan AS SqlDmlPlan) AS LOGIC
        IF whereClause == NULL
            RETURN TRUE
        ENDIF
        SqlWriteTarget.Position(targetRdd, targetRecord)
        VAR matches := plan:Filter:Matches(whereClause, plan:OuterScope, plan:SubqueryResults)
        SqlWriteTarget.Check(targetRdd)
        RETURN matches
END CLASS

END NAMESPACE
