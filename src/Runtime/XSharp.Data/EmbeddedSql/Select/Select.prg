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
        USING VAR statement := SqlCommandPolicy.EnterStatement()
        // A parsed SELECT without a destination exposes the same cursor as the command.
        IF String.IsNullOrEmpty(selectCtx:TargetCursor) .AND. String.IsNullOrEmpty(selectCtx:TargetArray) .AND. ;
            String.IsNullOrEmpty(selectCtx:TargetTable)
            SelectCursor(selectCtx)
        ELSE
            ExecuteSelect(selectCtx, SqlNestedSelectOptions{})
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ExecuteSelect(selectCtx AS FoxSelectContext, options AS SqlNestedSelectOptions) AS VOID
        VAR subquery := options:Subquery
        VAR outerScope := options:OuterScope
        // Unordered TOP stops on the last returned row.
        VAR resources := SqlStatementResources{selectCtx, !SqlQueryFacts.HasUnorderedTop(selectCtx)}
        VAR rootSelect := !DbStatementReads.RequiresReadErrors(RuntimeState.DataSession)
        LOCAL statementFailure := NULL AS Exception
        TRY
            resources:Reads := DbStatementReads.BeginSelect()
            resources:Storage := SqlTemporaryStorage.BeginStatement(options:Nested .OR. subquery != NULL)
            IF outerScope == NULL
                SqlColumnValidation.ValidateSelectSubqueries(selectCtx)
            ENDIF
            IF subquery != NULL .AND. !SqlOptimizationEligibility.CanUseSubqueryOutput(selectCtx, subquery:Kind)
                subquery := NULL
            ENDIF
            VAR hasVolatileExpressions := outerScope?:HasVolatileExpressions == TRUE .OR. ;
                !SqlExpressionReuse.HasStableQueryExpressions(selectCtx, SqlReuseScope.Statement, subquery?:Kind == SqlInMemorySubqueryKind.Exists)
            resources:Derived:Materialize("DT", TRUE)
            IF selectCtx:UnionBranches != NULL .AND. selectCtx:UnionBranches:Count > 0
                SqlUnionExecution.Execute(selectCtx, options:Subquery, outerScope, options:LongNames)
                RETURN
            ENDIF
            resources:Sources:OpenDuplicateSources(outerScope?:CollectAllTableNames(), outerScope == NULL .OR. !outerScope:IsDml)
            VAR branch := SqlSelectExecutionState{selectCtx, options, resources:Sources, hasVolatileExpressions}
            branch:Execute(subquery, rootSelect)
        CATCH failure AS Exception
            statementFailure := failure
            resources:Area:Restore()
            THROW
        FINALLY
            resources:Release(statementFailure, FALSE)
        END TRY
        RETURN

END CLASS

/// Owns the plans, bindings and results of one execution of a SELECT branch.
INTERNAL SEALED PARTIAL CLASS SqlSelectExecutionState
    INTERNAL SelectContext AS FoxSelectContext
    PRIVATE HasOuterJoin AS LOGIC
    PRIVATE HasStarSelection AS LOGIC
    INTERNAL OuterJoinState AS SqlOuterJoinRuntimeState
    INTERNAL ChildCorrelationScope AS SqlCorrelationScope
    PRIVATE SourceSet AS SqlSelectSourceSet
    PRIVATE INITONLY SourceWorkAreaScope AS SqlSourceWorkAreaScope
    INTERNAL PROPERTY TableNames AS IList<STRING> GET SELF:SourceSet:TableNames
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    PRIVATE INITONLY SubqueryOutput AS SqlSubqueryCursorExecution
    INTERNAL QueryFacts AS SqlQueryFacts
    INTERNAL OrderedPlan AS SqlOrderedPlan
    INTERNAL WherePlan AS SqlSelectWherePlan
    INTERNAL JoinPlan AS SqlSelectJoinPlan
    INTERNAL AccessPlan AS SqlSelectAccessPlan
    INTERNAL INITONLY OutputPlan AS SqlSelectOutputPlan
    INTERNAL AggregationContext AS SqlAggregateExecution
    INTERNAL PROPERTY AggregateMode AS LOGIC GET SELF:AggregationContext != NULL
    INTERNAL GroupScope AS SqlGroupEvaluationScope
    INTERNAL PROPERTY HasRowHaving AS LOGIC GET !SELF:AggregateMode .AND. SELF:HavingCodeBlock != NULL
    INTERNAL HavingNeedsSubqueryRefresh AS LOGIC
    INTERNAL HavingCodeBlock AS SqlExpressionPlan

    PRIVATE INITONLY _outerScope AS SqlCorrelationScope
    PRIVATE INITONLY _longNames AS List<STRING>
    PRIVATE _volatile AS LOGIC

    INTERNAL CONSTRUCTOR(query AS FoxSelectContext, options AS SqlNestedSelectOptions, ;
        sources AS SqlSourceWorkAreaScope, volatileExpressions AS LOGIC)
        SELF:SelectContext := query
        SELF:SourceWorkAreaScope := sources
        // Keep the requested output even if direct delivery falls back to a cursor.
        SELF:SubqueryOutput := options:Subquery
        SELF:OutputPlan := options:UnionOutput ?? SqlSelectOutputPlan{}
        SELF:_outerScope := options:OuterScope
        SELF:_longNames := options:LongNames
        SELF:_volatile := volatileExpressions

    INTERNAL METHOD Execute(subquery AS SqlSubqueryCursorExecution, rootSelect AS LOGIC) AS VOID
        VAR selectCtx := SELF:SelectContext
        VAR outerScope := SELF:_outerScope
        LOCAL hasOuterJoin := SqlQueryFacts.HasOuterJoin(selectCtx) AS LOGIC
        LOCAL workAreaSnapshot := NULL AS Dictionary<STRING,LONG>
        IF (hasOuterJoin .OR. selectCtx:HasNestedJoinGroups .OR. selectCtx:TableList:Count > 2) .AND. ;
           EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled()
            workAreaSnapshot := SqlJoinSnapshot.Capture(selectCtx)
        ENDIF

        IF selectCtx:TableList:Count == 0
            THROW Error{"No tables specified in SELECT statement"}
        ENDIF

        SELF:HasOuterJoin := hasOuterJoin
        SELF:HasStarSelection := SqlQueryFacts.ContainsWildcardSelection(selectCtx:SelectList)
        VAR sources := SqlSelectSourceSet.OpenAll(selectCtx:TableList)
        SELF:SourceSet := sources
        LOCAL executionFailure := NULL AS Exception
        TRY
            VAR scope := SqlAliasScope{selectCtx:TableAliases, outerScope?:AliasScope} { Sources := outerScope?:AliasScope:Sources ?? SELF:SourceWorkAreaScope }
            SqlColumnValidation.ValidateSelectColumns(selectCtx, scope, outerScope != NULL .AND. subquery?:Kind == SqlInMemorySubqueryKind.Exists)
            // Plans built with only the inner aliases cannot resolve fixed work-area fields.
            IF SELF:SourceWorkAreaScope:WorkAreaFields != NULL
                SELF:_volatile := TRUE
            ENDIF
            SELF:OutputPlan:BindTarget(SELF:SelectContext, SELF:TableNames)
            IF hasOuterJoin .OR. selectCtx:HasNestedJoinGroups .OR. ;
               (!SELF:_volatile .AND. SqlJoinPlanner.HasPotentialFlatHashJoin(selectCtx, outerScope))
                SELF:ExecuteJoinedSelect(workAreaSnapshot, subquery)
            ELSE
                SELF:ExecutePreparedSelect(subquery, rootSelect)
            ENDIF
        CATCH failure AS Exception
            executionFailure := failure
            THROW
        FINALLY
            sources:CloseNewlyOpenedSources(executionFailure)
        END TRY
        RETURN

    PRIVATE METHOD ExecutePreparedSelect(subquery AS SqlSubqueryCursorExecution, rootSelect AS LOGIC) AS VOID
        VAR outerJoinState := SELF:OuterJoinState
        TRY
            VAR aliasScope := outerJoinState?:DirectFieldScope ?? SqlAliasScope{SELF:SelectContext:TableAliases, SELF:_outerScope?:AliasScope}
            IF outerJoinState == NULL .AND. subquery != NULL .AND. subquery:Kind == SqlInMemorySubqueryKind.Exists
                SELF:SelectContext := SqlSubqueryEligibility.PrepareExistsSelect(SELF:SelectContext, aliasScope, REF subquery)
            ENDIF
            SELF:Prepare(aliasScope, REF subquery, rootSelect)
            SELF:ExecuteSelectPlan(aliasScope, subquery)
            IF subquery != NULL
                subquery:RecordDirectOutput()
            ELSE
                SELF:FinalizeSelectExecution()
            ENDIF
        CATCH failure AS Exception
            SELF:OutputPlan:Writer:Destination:CloseFailed(failure)
            THROW
        END TRY
        RETURN

    PRIVATE METHOD FinalizeSelectExecution() AS VOID
        VAR outputPlan := SELF:OutputPlan
        outputPlan:Collector:Finish(outputPlan, SELF:SelectContext:OrderByClause, SELF:AccessPlan:RowSource IS ISqlOrderedAccess)
        outputPlan:Writer:Destination:ValidateReplacement()
        SELF:SourceSet:CloseNewlyOpenedSources()
        SELF:SourceWorkAreaScope?:Dispose()

        outputPlan:Writer:Publish()
        RETURN
END CLASS

END NAMESPACE
