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

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD StableDmlTarget(target AS IRdd) AS LOGIC
        RETURN DbTransactionManager.CurrentLevel == 0 .AND. SqlSourceStability.CanBindFields(target) .AND. ;
            target IS IDbTransactableRdd VAR tx .AND. !tx:AutoEnlist .AND. ;
            target IS IDbWriteRules VAR rules .AND. !rules:HasWriteRules

    // Only the target is checked after write callbacks. A secondary alias may have been reopened.
    PRIVATE STATIC METHOD DmlEvaluationContext(plan AS SqlDmlPlan, target AS IRdd) AS SqlExpressionEvaluationContext
        VAR scope := plan:OuterScope
        VAR context := SqlExpressionEvaluationContext{scope:AliasScope, plan:SubqueryResults, NULL, scope:NullExtendedTables}
        IF target != NULL .AND. !plan:WhereFacts:ContainsSubquery .AND. SqlOptimizationEligibility.CanOptimize(scope) .AND. StableDmlTarget(target)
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

    PRIVATE STATIC METHOD CheckInitialPredicate(expression AS SqlExpressionContext, scope AS SqlAliasScope, ;
        predicate := NULL AS SqlExpressionPlan) AS VOID
        IF !SqlExpressionSafety.CanSkipPredicate(expression, scope) .AND. CanCheckInitialPredicate(expression, scope)
            predicate ??= SqlExpressionExecutor.CompilePredicate(expression, SqlExpressionEvaluationContext{scope, NULL, NULL, NULL})
            SqlRowQualification.MatchesPredicate(predicate)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD PrepareDmlWhere(whereClause AS SqlExpressionContext, plan AS SqlDmlPlan, ;
        evaluationContext AS SqlExpressionEvaluationContext, hasSetSubquery := FALSE AS LOGIC) AS VOID
        IF whereClause == NULL
            RETURN
        ENDIF
        IF plan:WhereFacts:ContainsSubquery
            IF hasSetSubquery
                THROW Error{"VFP UPDATE cannot combine a SET subquery with a WHERE subquery"}
            ENDIF
            SqlColumnValidation.ValidateNestedSubqueries(whereClause, plan:OuterScope)
            plan:HasCorrelatedSubquery := SqlSubqueryAnalysis.HasCorrelatedInSubquery(whereClause, plan:OuterScope)
            VAR mode := IIF(plan:HasCorrelatedSubquery .OR. plan IS SqlUpdatePlan, ;
                SqlSubqueryPreparationMode.DeferCorrelated, SqlSubqueryPreparationMode.ExecuteImmediately)
            plan:WhereNeedsSubqueryRefresh := SqlSubqueryPreparation.PrepareExpression(whereClause, plan:OuterScope, ;
                mode, plan:SubqueryResults)
        ENDIF
        IF !hasSetSubquery .AND. !plan:WhereNeedsSubqueryRefresh .AND. SqlOptimizationEligibility.CanOptimize(plan:OuterScope)
            VAR candidate := SqlExpressionSafety.CandidatePredicate(whereClause, plan:OuterScope:AliasScope, plan:SubqueryResults, ;
                plan:OuterScope:AliasScope:Count == 1)
            IF evaluationContext:NullExtendedTables == NULL .OR. candidate == whereClause
                plan:CandidateClause := candidate
            ENDIF
        ENDIF
        plan:WherePlan := SqlExpressionExecutor.CompilePredicate(whereClause, evaluationContext, plan:WhereFacts)
        IF plan:OuterScope:OwnAliases:Count == 1
            CheckInitialPredicate(whereClause, plan:OuterScope:AliasScope, plan:WherePlan)
        ENDIF
        IF plan:WhereNeedsSubqueryRefresh
            plan:Qualification := SqlExpressionSafety.ScalarQualification(whereClause, REF plan:WherePlan, plan:WhereFacts, plan:OuterScope)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD DmlCandidates(targetRdd AS IRdd, whereClause AS SqlExpressionContext, ;
        recordCount AS LONG, aliases AS Dictionary<STRING,STRING>, plan AS SqlDmlPlan, ;
        joinedTarget := NULL AS SqlDmlTargetInfo, sources := NULL AS SqlDmlSources) AS RecordBitmap
        VAR candidate := plan:CandidateClause
        IF candidate != NULL .AND. !SqlSourceStability.IsMemoryVariableAlias(targetRdd)
            VAR predicate := IIF(whereClause == candidate, plan:WherePlan, NULL)
            VAR wasBof := targetRdd:BoF
            VAR wasEof := targetRdd:EoF
            VAR savedRecord := (LONG)targetRdd:RecNo
            VAR savedDeleted := SetDeleted()
            LOCAL bitmap AS RecordBitmap
            TRY
                // Collect physical candidates. The target matcher applies SET DELETED after positioning.
                SetDeleted(FALSE)
                IF joinedTarget == NULL
                    bitmap := SqlBitmapAccess.SingleTableCandidates(candidate, predicate, aliases, targetRdd, recordCount)
                ELSE
                    VAR counts := Dictionary<STRING, LONG>{StringComparer.OrdinalIgnoreCase}
                    counts[joinedTarget:TargetArea] := recordCount
                    VAR deferred := sources:Rdds:Length == 1 .AND. sources:Records == NULL
                    IF deferred
                        counts[sources:Context:TableList[0]] := (LONG)sources:Rdds[1]:RecCount
                    ENDIF
                    VAR candidates := SqlCandidateBitmaps.Prepare(candidate, aliases, counts, FALSE, predicate)
                    IF deferred
                        sources:SourceBitmap := SqlCandidateBitmaps.ForTable(candidates, sources:Context:TableList[0])
                    ENDIF
                    RETURN SqlCandidateBitmaps.ForTable(candidates, joinedTarget:TargetArea)
                ENDIF
            FINALLY
                SetDeleted(savedDeleted)
                // BOF can point to a different first record while deleted rows are visible.
                IF wasBof != targetRdd:BoF .OR. wasEof != targetRdd:EoF .OR. savedRecord != targetRdd:RecNo
                    VAR wasFound := targetRdd:Found
                    SqlWorkarea.RestoreRecordPosition(targetRdd, savedRecord, wasBof, wasEof)
                    targetRdd:Found := wasFound
                ENDIF
            END TRY
            IF !bitmap:IsAllMatch()
                RETURN bitmap
            ENDIF
            IF SqlTemporaryIndexStore.Enabled .AND. !savedDeleted .AND. candidate == whereClause .AND. ;
               !plan:WhereFacts:ContainsSubquery .AND. StableDmlTarget(targetRdd)
                // Finish all target probes before writing. Retain the last scan position
                // even if the last physical record fails the residual predicate.
                VAR temporary := SqlTemporaryFilter.Prepare(plan:OuterScope, targetRdd, candidate, plan:OuterScope:AliasScope)
                IF temporary != NULL
                    temporary:SetMatchState(recordCount, RecordBitmap.RecordMatchState.Match)
                    RETURN temporary
                ENDIF
            ENDIF
        ENDIF
        RETURN NULL

    INTERNAL STATIC METHOD EvaluateDmlWhere(targetRdd AS IRdd, targetRecord AS LONG, ;
        whereClause AS SqlExpressionContext, plan AS SqlDmlPlan) AS LOGIC
        IF whereClause == NULL
            RETURN TRUE
        ENDIF
        SqlWriteTarget.Position(targetRdd, targetRecord)
        VAR matches := IIF(plan:WhereNeedsSubqueryRefresh, ;
            SqlRowQualification.MatchesCorrelatedWhere(whereClause, plan:OuterScope, plan:SubqueryResults, plan:Qualification, plan:WherePlan), ;
            SqlRowQualification.MatchesPredicate(plan:WherePlan))
        SqlWriteTarget.Check(targetRdd)
        RETURN matches
END CLASS

END NAMESPACE
