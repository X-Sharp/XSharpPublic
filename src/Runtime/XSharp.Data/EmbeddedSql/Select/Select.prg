//
// Copyright (c) XSharp B.V.  All Rights Reserved.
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

/// State shared by SELECT row materialization and result finalization.
INTERNAL CLASS SqlSelectExecutionState
    INTERNAL SelectContext AS FoxSelectContext
    INTERNAL HasOuterJoin AS LOGIC
    INTERNAL HasStarSelection AS LOGIC
    INTERNAL OuterJoinState AS SqlOuterJoinRuntimeState
    INTERNAL ChildCorrelationScope AS SqlCorrelationScope
    INTERNAL SourceSet AS SqlSelectSourceSet
    INTERNAL SourceWorkAreaScope AS SqlSourceWorkAreaScope
    INTERNAL PROPERTY TableNames AS IList<STRING> GET SELF:SourceSet:TableNames
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL SubqueryOutput AS SqlSubqueryCursorExecution
    INTERNAL WherePlan AS SqlSelectWherePlan
    INTERNAL JoinPlan AS SqlSelectJoinPlan
    INTERNAL AccessPlan AS SqlSelectAccessPlan
    INTERNAL OutputPlan AS SqlSelectOutputPlan
    INTERNAL AggregationContext AS SqlSelectAggregationContext
    INTERNAL PROPERTY AggregateMode AS LOGIC GET SELF:AggregationContext != NULL
    INTERNAL GroupScope AS SqlGroupEvaluationScope
    INTERNAL PROPERTY HasRowHaving AS LOGIC GET !SELF:AggregateMode .AND. SELF:HavingCodeBlock != NULL
    INTERNAL HavingNeedsSubqueryRefresh AS LOGIC
    INTERNAL HavingCodeBlock AS SqlExpressionPlan
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    STATIC METHOD ParseSqlSelect(sCommand AS STRING) AS FoxSelectContext
        LOCAL selectCtx := ParseSqlSelectDefinition(sCommand) AS FoxSelectContext
        ExpandDatabaseViews(selectCtx, HashSet<STRING>{StringComparer.OrdinalIgnoreCase})
        RETURN selectCtx

    PRIVATE STATIC METHOD ParseSqlSelectDefinition(sCommand AS STRING) AS FoxSelectContext
        VAR parser := SQLParser.FromCommand(sCommand)
        IF !parser:ParseSelectStatement(OUT VAR selectCtx)
            THROW Error{"Syntax error in SELECT command: " + parser:Error + CRLF + sCommand}
        ENDIF
        RETURN selectCtx

    STATIC METHOD ExecuteSelect(selectCtx AS FoxSelectContext) AS VOID
        // A parsed SELECT without a destination exposes the same cursor as the command.
        IF String.IsNullOrEmpty(selectCtx:TargetCursor) .AND. String.IsNullOrEmpty(selectCtx:TargetArray) .AND. ;
            String.IsNullOrEmpty(selectCtx:TargetTable)
            SelectCursor(selectCtx)
        ELSE
            ExecuteSelect(selectCtx, NULL)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD HasUnorderedTop(selectCtx AS FoxSelectContext) AS LOGIC
        RETURN (selectCtx:TopExpression != NULL .OR. !String.IsNullOrEmpty(selectCtx:TopCount)) .AND. ;
            selectCtx:OrderByClause:Count == 0

    INTERNAL STATIC METHOD ExecuteSelect(selectCtx AS FoxSelectContext, subquery AS SqlSubqueryCursorExecution, ;
        outerScope := NULL AS SqlCorrelationScope, resolvedLongFieldNames := NULL AS List<STRING>, ;
        unionOutput := NULL AS SqlSelectOutputPlan, nested := FALSE AS LOGIC) AS VOID
        VAR areaScope := SqlWorkAreaScope.Capture()
        VAR derivedScope := SqlDerivedTableScope{selectCtx}
        // Unordered TOP is an X# extension that stops on the last returned row.
        VAR sourceWorkAreaScope := SqlSourceWorkAreaScope{selectCtx, !HasUnorderedTop(selectCtx)}
        VAR rootSelect := !DbStatementReads.RequiresReadErrors(RuntimeState.DataSession)
        VAR reads := DbStatementReads.BeginSelect()
        VAR storage := SqlTemporaryStorage.BeginStatement(nested .OR. subquery != NULL)
        LOCAL statementFailure := NULL AS Exception
        TRY
            IF outerScope == NULL
                ValidateSelectSubqueries(selectCtx)
            ENDIF
            VAR state := SqlSelectExecutionState{}{SelectContext := selectCtx, SubqueryOutput := subquery, OutputPlan := unionOutput}
            IF subquery != NULL .AND. !SqlOptimizationEligibility.CanUseSubqueryOutput(selectCtx, subquery:Kind)
                subquery := NULL
            ENDIF
            VAR hasVolatileExpressions := outerScope?:HasVolatileExpressions == TRUE .OR. ;
                !SqlExpressionSafety.HasStableQueryExpressions(selectCtx, SqlReuseScope.Statement, subquery?:Kind == SqlInMemorySubqueryKind.Exists)
            derivedScope:Materialize("DT", TRUE)
            IF selectCtx:UnionBranches == NULL .OR. selectCtx:UnionBranches:Count == 0
                sourceWorkAreaScope:OpenDuplicateSources(outerScope?:CollectAllTableNames(), outerScope == NULL .OR. !outerScope:IsDml)
            ENDIF
            ExecuteSelectCore(state, subquery, sourceWorkAreaScope, outerScope, ;
                resolvedLongFieldNames, hasVolatileExpressions, rootSelect)
        CATCH failure AS Exception
            statementFailure := failure
            areaScope:Restore()
            THROW
        FINALLY
            ReleaseSqlSources(statementFailure, sourceWorkAreaScope, derivedScope, areaScope, FALSE, NULL, reads, storage)
        END TRY
        RETURN

    PRIVATE STATIC METHOD ExecuteSelectCore(state AS SqlSelectExecutionState, subquery AS SqlSubqueryCursorExecution, ;
        sourceWorkAreaScope AS SqlSourceWorkAreaScope, outerScope AS SqlCorrelationScope, ;
        resolvedLongFieldNames AS List<STRING>, hasVolatileExpressions AS LOGIC, rootSelect AS LOGIC) AS VOID
        VAR selectCtx := state:SelectContext
        IF selectCtx:UnionBranches != NULL .AND. selectCtx:UnionBranches:Count > 0
            ExecuteUnionSelect(selectCtx, state:SubqueryOutput, outerScope, resolvedLongFieldNames)
            RETURN
        ENDIF

        LOCAL hasOuterJoin := HasOuterJoin(selectCtx) AS LOGIC
        LOCAL workAreaSnapshot := NULL AS Dictionary<STRING,LONG>
        IF (hasOuterJoin .OR. selectCtx:HasNestedJoinGroups .OR. selectCtx:TableList:Count > 2) .AND. ;
           EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled()
            workAreaSnapshot := CaptureWorkAreaRecordNumbers(selectCtx)
        ENDIF

        IF selectCtx:TableList:Count == 0
            THROW Error{"No tables specified in SELECT statement"}
        ENDIF

        state:HasOuterJoin := hasOuterJoin
        state:HasStarSelection := ContainsWildcardSelection(selectCtx:SelectList)
        state:SourceWorkAreaScope := sourceWorkAreaScope
        state:OutputPlan ??= SqlSelectOutputPlan{}
        VAR sources := SqlSelectSourceSet.OpenAll(selectCtx:TableList)
        state:SourceSet := sources
        LOCAL executionFailure := NULL AS Exception
        TRY
            VAR scope := SqlAliasScope{selectCtx:TableAliases, outerScope?:AliasScope} { Sources := outerScope?:AliasScope:Sources ?? sourceWorkAreaScope }
            ValidateSelectColumns(selectCtx, scope, outerScope != NULL .AND. subquery?:Kind == SqlInMemorySubqueryKind.Exists)
            // Plans built with only the inner aliases cannot resolve fixed work-area fields.
            IF sourceWorkAreaScope:WorkAreaFields != NULL
                hasVolatileExpressions := TRUE
            ENDIF
            BindSelectTarget(state)
            IF hasOuterJoin .OR. selectCtx:HasNestedJoinGroups .OR. ;
               (!hasVolatileExpressions .AND. HasPotentialFlatHashJoin(selectCtx, outerScope))
                ExecuteJoinedSelect(state, workAreaSnapshot, outerScope, resolvedLongFieldNames, subquery, hasVolatileExpressions)
            ELSE
                ExecutePreparedSelect(state, subquery, outerScope, resolvedLongFieldNames, hasVolatileExpressions, rootSelect)
            ENDIF
        CATCH failure AS Exception
            executionFailure := failure
            THROW
        FINALLY
            sources:CloseNewlyOpenedSources(executionFailure)
        END TRY
        RETURN

    PRIVATE STATIC METHOD ExecutePreparedSelect(state AS SqlSelectExecutionState, subquery AS SqlSubqueryCursorExecution, ;
        outerScope AS SqlCorrelationScope, resolvedLongFieldNames AS List<STRING>, ;
        hasVolatileExpressions AS LOGIC, rootSelect AS LOGIC) AS VOID
        VAR outerJoinState := state:OuterJoinState
        TRY
            VAR aliasScope := outerJoinState?:DirectFieldScope ?? SqlAliasScope{state:SelectContext:TableAliases, outerScope?:AliasScope}
            IF outerJoinState == NULL .AND. subquery != NULL .AND. subquery:Kind == SqlInMemorySubqueryKind.Exists
                state:SelectContext := PrepareExistsSelect(state:SelectContext, aliasScope, REF subquery)
            ENDIF
            PrepareSelectExecution(state, aliasScope, REF subquery, outerScope, resolvedLongFieldNames, ;
                hasVolatileExpressions, rootSelect)
            ExecuteSelectPlan(state, aliasScope, subquery)
            IF subquery != NULL
                subquery:Complete()
            ELSE
                FinalizeSelectExecution(state)
            ENDIF
        CATCH failure AS Exception
            state:OutputPlan?:Writer:CloseFailed(failure)
            THROW
        END TRY
        RETURN

    INTERNAL STATIC METHOD HasOuterJoin(selectCtx AS FoxSelectContext) AS LOGIC
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Left .OR. ;
               joinContext:Kind == FoxSelectJoinKind.Right .OR. ;
               joinContext:Kind == FoxSelectJoinKind.Full
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD ContainsWildcardSelection(selectList AS IList<SqlExpressionContext>) AS LOGIC
        FOR LOCAL idx := 0 AS INT TO selectList:Count - 1
            IF selectList[idx] IS SqlWildcardExpressionContext
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD CopySelectBranch(source AS FoxSelectContext, targetCursor AS STRING, ;
        includeOrderBy := FALSE AS LOGIC, includeDerivedTables := TRUE AS LOGIC) AS FoxSelectContext
        LOCAL branch := FoxSelectContext{} AS FoxSelectContext
        branch:TopCount := source:TopCount
        branch:TopExpression := source:TopExpression
        branch:TopPercent := source:TopPercent
        branch:IsDistinct := source:IsDistinct
        branch:IsForce := source:IsForce
        branch:SelectList := source:SelectList
        branch:FieldSelectionList := source:FieldSelectionList
        branch:TableList := source:TableList
        branch:SourceAliases := source:SourceAliases
        branch:SourceBufferingExpressions := source:SourceBufferingExpressions
        branch:TableAliases := source:TableAliases
        IF includeDerivedTables
            branch:DerivedTables := source:DerivedTables
        ENDIF
        branch:JoinList := source:JoinList
        branch:Joins := source:Joins
        branch:FromRoot := source:FromRoot
        branch:HasNestedJoinGroups := source:HasNestedJoinGroups
        branch:TargetCursor := targetCursor
        branch:WhereClause := source:WhereClause
        branch:GroupByClause := source:GroupByClause
        branch:GroupByItems := source:GroupByItems
        branch:HavingClause := source:HavingClause
        IF includeOrderBy
            branch:OrderByClause := source:OrderByClause
        ENDIF
        RETURN branch

END CLASS

END NAMESPACE
