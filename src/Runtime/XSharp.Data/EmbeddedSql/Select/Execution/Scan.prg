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

// Bind once per access attempt, including a retry after an abandoned ordered probe.
INTERNAL STRUCTURE SqlRowQualification
    PRIVATE _state AS SqlSelectExecutionState
    PRIVATE _on AS List<SqlJoinPredicate>
    PRIVATE _prefix AS SqlSelectScanRows
    PRIVATE _where AS SqlExpressionPlan
    PRIVATE _having AS SqlExpressionPlan

    INTERNAL CONSTRUCTOR(state AS SqlSelectExecutionState)
        SELF:_state := state
        SELF:_where := IIF(state:AccessPlan:RequiresWhereEvaluation, state:WherePlan:ThreeValueWhere, NULL)
        SELF:_having := IIF(state:HasRowHaving, state:HavingCodeBlock, NULL)
        SELF:_prefix := NULL
        SELF:_on := NULL
        IF state:OuterJoinState?:OuterJoinRows == NULL .AND. state:JoinPlan:OnPredicates:Count > 0
            SELF:_on := state:JoinPlan:OnPredicates
            VAR scope := state:ChildCorrelationScope
            VAR query := state:SelectContext
            IF scope:HasVolatileExpressions .AND. state:TableNames:Count > 2 .AND. ;
               SELF:_on:Count == state:TableNames:Count - 1 .AND. scope:Parent == NULL .AND. ;
               EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. SqlEngine.CanFilterJoinSources(query) .AND. ;
               SqlEngine.StableJoinSources(query) .AND. SqlEngine.HasSafeJoinPredicates(query, scope:AliasScope, TRUE)
                SELF:_prefix := state:AccessPlan:RowSource ASTYPE SqlSelectScanRows
            ENDIF
        ENDIF

    INTERNAL METHOD Matches() AS LOGIC
        VAR state := SELF:_state
        IF SELF:_on != NULL
            FOR VAR i := 0 TO SELF:_on:Count - 1
                IF !SELF:_on[i]:Matches(state:ChildCorrelationScope, state:SubqueryResults)
                    IF SELF:_prefix != NULL .AND. i + 2 < state:TableNames:Count
                        SELF:_prefix:RejectPrefix(i + 2)
                    ENDIF
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        IF SELF:_where != NULL
            IF !IIF(state:WherePlan:NeedsPerRowSubqueryRefresh, ;
                MatchesCorrelatedWhere(state:SelectContext:WhereClause, state:ChildCorrelationScope, ;
                    state:SubqueryResults, state:WherePlan:Qualification, SELF:_where), MatchesPredicate(SELF:_where))
                RETURN FALSE
            ENDIF
        ENDIF
        IF SELF:_having == NULL
            RETURN TRUE
        ENDIF
        IF state:HavingNeedsSubqueryRefresh
            SqlEngine.PrepareSubqueryExpression(state:SelectContext:HavingClause, state:ChildCorrelationScope, ;
                SqlSubqueryPreparationMode.RefreshCorrelated, state:SubqueryResults)
        ENDIF
        RETURN MatchesPredicate(SELF:_having)

    // VFP 9 propagates evaluation failures consistently across WHERE, HAVING, and JOIN ON.
    INTERNAL STATIC METHOD MatchesPredicate(predicate AS SqlExpressionPlan) AS LOGIC
        RETURN predicate:Evaluate() == SqlTriState.True

    INTERNAL STATIC METHOD MatchesCorrelatedWhere(expression AS SqlExpressionContext, scope AS SqlCorrelationScope, ;
        results AS SqlSubqueryResultStore, qualification AS SqlExpressionPlan, predicate AS SqlExpressionPlan) AS LOGIC
        VAR state := IIF(qualification == NULL, SqlTriState.True, qualification:Evaluate())
        IF state == SqlTriState.False
            RETURN FALSE
        ENDIF
        SqlEngine.PrepareSubqueryExpression(expression, scope, SqlSubqueryPreparationMode.RefreshCorrelated, results)
        RETURN MatchesPredicate(predicate) .AND. state == SqlTriState.True
END STRUCTURE

INTERNAL STRUCTURE SqlSelectScan
    PRIVATE _rows AS ISqlSelectRowSource
    PRIVATE _owner AS IDisposable
    PRIVATE _qualification AS SqlRowQualification
    INTERNAL PrimaryArea AS DWORD
    INTERNAL Subquery AS SqlSubqueryCollector

    INTERNAL CONSTRUCTOR(rows AS ISqlSelectRowSource)
        SELF:_rows := rows
        SELF:_owner := rows ASTYPE IDisposable
        SELF:_qualification := SqlRowQualification{}
        SELF:PrimaryArea := 0
        SELF:Subquery := SqlSubqueryCollector{}

    INTERNAL METHOD Bind(state AS SqlSelectExecutionState) AS VOID
        SELF:_qualification := SqlRowQualification{state}
        RETURN

    INTERNAL METHOD SelectPrimary(tables AS IList<STRING>) AS VOID
        VAR primary := IIF(tables:Count > 0, SqlWorkarea.TryGetRdd(tables[0]), NULL)
        SELF:PrimaryArea := IIF(primary != NULL, primary:Area, 0)
        RETURN

    INTERNAL METHOD MoveNext() AS LOGIC
        DO WHILE SELF:_rows:MoveNext()
            SqlWorkarea.SelectAreaFast(SELF:PrimaryArea)
            IF SELF:_qualification:Matches()
                RETURN TRUE
            ENDIF
        ENDDO
        RETURN FALSE

    INTERNAL METHOD Release() AS VOID
        VAR owner := SELF:_owner
        SELF:_owner := NULL
        owner?:Dispose()
        RETURN

    INTERNAL METHOD Close(ordered AS ISqlOrderedAccess, readFailure AS Exception) AS VOID
        LOCAL failures := NULL AS List<Exception>
        TRY
            SELF:Release()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        TRY
            SELF:Subquery:Dispose()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        TRY
            ordered?:Restore(NULL)
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        SqlCleanup.ThrowFailures(failures, readFailure, TRUE)
        RETURN
END STRUCTURE

END NAMESPACE
