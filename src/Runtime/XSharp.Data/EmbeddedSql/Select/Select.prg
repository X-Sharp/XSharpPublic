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

/// Prepared WHERE execution state for a single SELECT.
INTERNAL CLASS SqlSelectWherePlan
    INTERNAL PROPERTY HasWhereClause AS LOGIC GET SELF:Facts != NULL
    // Structural facts belong to this SELECT branch and are discarded with its execution plan.
    INTERNAL Facts AS SqlExpressionFacts
    INTERNAL StableExpressions AS Nullable<LOGIC>
    INTERNAL VolatileOutput AS Nullable<LOGIC>
    INTERNAL VolatileTop AS Nullable<LOGIC>
    INTERNAL HasCorrelatedWhere AS LOGIC
    INTERNAL NeedsPerRowSubqueryRefresh AS LOGIC
    INTERNAL CandidateClause AS SqlExpressionContext
    INTERNAL WhereCodeBlock AS CODEBLOCK
    INTERNAL ThreeValueWhere AS SqlExpressionPlan
    INTERNAL IndexRange AS SqlRangeBounds
    INTERNAL OrderedProbe AS SqlOrderedProbe
END CLASS

/// State shared by SELECT row materialization and result finalization.
INTERNAL CLASS SqlSelectExecutionState
    INTERNAL SelectContext AS FoxSelectContext
    INTERNAL OuterJoinState AS SqlOuterJoinRuntimeState
    INTERNAL ChildCorrelationScope AS SqlCorrelationScope
    INTERNAL SourceSet AS SqlSelectSourceSet
    INTERNAL SourceWorkAreaScope AS SqlSourceWorkAreaScope
    INTERNAL PROPERTY TableNames AS IList<STRING> GET SELF:SourceSet:TableNames
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL WherePlan AS SqlSelectWherePlan
    INTERNAL JoinPlan AS SqlSelectJoinPlan
    INTERNAL AccessPlan AS SqlSelectAccessPlan
    INTERNAL OutputPlan AS SqlSelectOutputPlan
    INTERNAL AggregationContext AS SqlSelectAggregationContext
    INTERNAL PROPERTY AggregateMode AS LOGIC GET SELF:AggregationContext != NULL
    INTERNAL HasRowHaving AS LOGIC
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

    INTERNAL STATIC METHOD ExecuteSelect(selectCtx AS FoxSelectContext, ;
        outerJoinState AS SqlOuterJoinRuntimeState, subquery := NULL AS SqlSubqueryCursorExecution, ;
        outerScope := NULL AS SqlCorrelationScope, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        VAR areaScope := SqlWorkAreaScope.Capture()
        VAR derivedScope := SqlDerivedTableScope{selectCtx}
        // Unordered TOP is an X# extension that stops on the last returned row.
        VAR sourceWorkAreaScope := SqlSourceWorkAreaScope{selectCtx, !HasUnorderedTop(selectCtx)}
        VAR rootSelect := !DbStatementReads.RequiresReadErrors(RuntimeState.DataSession)
        VAR reads := DbStatementReads.BeginSelect()
        LOCAL statementFailure := NULL AS Exception
        TRY
            IF outerScope == NULL
                ValidateSelectSubqueries(selectCtx)
            ENDIF
            IF subquery != NULL .AND. !CanUseSubqueryOutput(selectCtx, subquery:Kind)
                subquery := NULL
            ENDIF
            VAR hasVolatileExpressions := outerScope?:HasVolatileExpressions == TRUE .OR. ;
                !HasStableQueryExpressions(selectCtx, SqlReuseScope.Statement, subquery?:Kind == SqlInMemorySubqueryKind.Exists)
            derivedScope:Materialize("DT", TRUE)
            IF selectCtx:UnionBranches == NULL .OR. selectCtx:UnionBranches:Count == 0
                sourceWorkAreaScope:OpenDuplicateSources(outerScope?:CollectAllTableNames(), outerScope == NULL .OR. !outerScope:IsDml)
            ENDIF
            ExecuteSelectCore(selectCtx, outerJoinState, subquery, sourceWorkAreaScope, outerScope, ;
                resolvedLongFieldNames, hasVolatileExpressions, rootSelect)
        CATCH failure AS Exception
            statementFailure := failure
            areaScope:Restore()
            THROW
        FINALLY
            ReleaseSqlSources(statementFailure, sourceWorkAreaScope, derivedScope, areaScope, FALSE, NULL, reads)
        END TRY
        RETURN

    PRIVATE STATIC METHOD IsSourceTableName(tableNames AS IList<STRING>, candidate AS STRING) AS LOGIC
        FOR LOCAL i := 1 AS DWORD TO tableNames:Count
            IF String.Equals(tableNames[(INT)i - 1], candidate, StringComparison.OrdinalIgnoreCase)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD ExecuteSelectCore(selectCtx AS FoxSelectContext, ;
        outerJoinState AS SqlOuterJoinRuntimeState, subquery AS SqlSubqueryCursorExecution, ;
        sourceWorkAreaScope AS SqlSourceWorkAreaScope, outerScope AS SqlCorrelationScope, ;
        resolvedLongFieldNames AS List<STRING>, hasVolatileExpressions AS LOGIC, rootSelect := FALSE AS LOGIC) AS VOID
        IF selectCtx:UnionBranches != NULL .AND. selectCtx:UnionBranches:Count > 0
            ExecuteUnionSelect(selectCtx, outerScope, resolvedLongFieldNames)
            RETURN
        ENDIF

        LOCAL hasOuterJoin := HasOuterJoin(selectCtx) AS LOGIC
        LOCAL workAreaSnapshot := NULL AS Dictionary<STRING,LONG>
        IF outerJoinState?:OuterJoinRows == NULL .AND. ;
           (hasOuterJoin .OR. selectCtx:HasNestedJoinGroups .OR. selectCtx:TableList:Count > 2) .AND. ;
           EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled()
            workAreaSnapshot := CaptureWorkAreaRecordNumbers(selectCtx)
        ENDIF

        IF selectCtx:TableList:Count == 0
            THROW Error{"No tables specified in SELECT statement"}
        ENDIF

        LOCAL hasStarSelection := ContainsWildcardSelection(selectCtx:SelectList) AS LOGIC
        LOCAL sourceSet := SqlSelectSourceSet.OpenAll(selectCtx:TableList) AS SqlSelectSourceSet
        LOCAL tableNames := sourceSet:TableNames AS IList<STRING>

        VAR resultTable := SelectResultAlias(selectCtx)
        VAR originalTarget := SqlWorkarea.TryGetRdd(resultTable)
        LOCAL selfReplacing := IsSourceTableName(tableNames, resultTable) AS LOGIC
        LOCAL writeAlias := IIF(selfReplacing, SqlTemporaryNames.NewAlias("SELF"), resultTable) AS STRING
        LOCAL outputPlan := NULL AS SqlSelectOutputPlan
        LOCAL executionFailure := NULL AS Exception

        TRY
            IF outerJoinState?:OuterJoinRows == NULL .AND. ;
               (hasOuterJoin .OR. selectCtx:HasNestedJoinGroups .OR. ;
                (!hasVolatileExpressions .AND. HasPotentialFlatHashJoin(selectCtx, outerScope)))
                LOCAL inheritedNulls := IIF(outerJoinState != NULL .AND. outerJoinState:NullExtendedTables != NULL, ;
                    outerJoinState:NullExtendedTables, outerScope?:BuildInheritedNullExtendedTables(selectCtx:TableList)) AS Dictionary<STRING,LOGIC>
                ExecuteOuterJoinSelect(selectCtx, workAreaSnapshot, inheritedNulls, sourceWorkAreaScope, ;
                    outerScope, resolvedLongFieldNames, subquery, hasVolatileExpressions, sourceSet)
                RETURN
            ENDIF
            VAR aliasScope := outerJoinState?:DirectFieldScope ?? SqlAliasScope{selectCtx:TableAliases, outerScope?:AliasScope}
            IF outerJoinState == NULL .AND. subquery != NULL .AND. subquery:Kind == SqlInMemorySubqueryKind.Exists
                selectCtx := PrepareExistsSelect(selectCtx, aliasScope, REF subquery)
            ENDIF
            // Prepare uncorrelated projection subqueries once. Correlated values are
            // deferred until their current outer row or group is positioned.
            LOCAL nullExtendedTables := IIF(outerJoinState != NULL .AND. outerJoinState:NullExtendedTables != NULL, ;
                outerJoinState:NullExtendedTables, outerScope?:BuildInheritedNullExtendedTables(selectCtx:TableList)) AS Dictionary<STRING,LOGIC>
            VAR childCorrelationScope := SqlCorrelationScope.Create(selectCtx:TableAliases, nullExtendedTables, outerScope)
            childCorrelationScope:HasVolatileExpressions := hasVolatileExpressions
            childCorrelationScope:OutputQuery := selectCtx
            childCorrelationScope:OuterPredicate := selectCtx:WhereClause
            childCorrelationScope:CanProbeCorrelation := rootSelect .AND. outerScope == NULL .AND. subquery == NULL .AND. ;
                tableNames:Count == 1 .AND. selectCtx:DerivedTables:Count == 0 .AND. selectCtx:GroupByItems:Count == 0 .AND. ;
                selectCtx:TopExpression == NULL .AND. String.IsNullOrEmpty(selectCtx:TopCount)
            VAR subqueryResults := SqlSubqueryResultStore{}{StableSelect := CanOptimizeSubqueries(childCorrelationScope)}
            LOCAL projectionRefresh := NULL AS LOGIC[]
            VAR nextShared := 0
            FOR VAR i := 0 TO selectCtx:SelectList:Count - 1
                IF childCorrelationScope:CanProbeCorrelation .AND. subqueryResults:StableSelect .AND. ;
                   i >= nextShared .AND. i + 1 < selectCtx:SelectList:Count .AND. ;
                   SqlExpressionContext.Unwrap(selectCtx:SelectList[i]) IS SqlSubqueryExpressionContext .AND. ;
                   SqlExpressionContext.Unwrap(selectCtx:SelectList[i + 1]) IS SqlSubqueryExpressionContext .AND. ;
                   TryPrepareSharedAggregates(selectCtx, i, childCorrelationScope, subqueryResults, OUT nextShared)
                    i := nextShared - 1
                    LOOP
                ENDIF
                IF PrepareSubqueryExpression(selectCtx:SelectList[i], childCorrelationScope, ;
                    SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
                    projectionRefresh ??= LOGIC[]{selectCtx:SelectList:Count}
                    projectionRefresh[i + 1] := TRUE
                ENDIF
            NEXT

            LOCAL projections := PrepareSelectProjections(selectCtx, tableNames, OUT VAR fieldList, ;
                subqueryResults, aliasScope, projectionRefresh, nullExtendedTables) AS List<SqlSelectProjection>
            IF resolvedLongFieldNames != NULL
                resolvedLongFieldNames:Clear()
                FOREACH VAR projection IN projections
                    resolvedLongFieldNames:Add(IIF(!String.IsNullOrEmpty(projection:LongOutputName), ;
                        projection:LongOutputName, projection:OutputName))
                NEXT
            ENDIF

            LOCAL havingNeedsRefresh := FALSE AS LOGIC
            IF selectCtx:HavingClause != NULL
                havingNeedsRefresh := PrepareSubqueryExpression(selectCtx:HavingClause, childCorrelationScope, ;
                    SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
            ENDIF
            LOCAL orderNeedsRefresh := LOGIC[]{selectCtx:OrderByClause:Count} AS LOGIC[]
            FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
                orderNeedsRefresh[orderIndex + 1] := PrepareSubqueryExpression(selectCtx:OrderByClause[orderIndex]:Expression, ;
                    childCorrelationScope, SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
            NEXT

            VAR expressionEvaluationContext := SqlExpressionEvaluationContext{aliasScope, NULL, subqueryResults, NULL, nullExtendedTables, TRUE}
            VAR wherePlan := SqlSelectWherePlan{}
            IF selectCtx:WhereClause != NULL
                wherePlan:Facts := SqlExpressionAnalysis.Analyze(selectCtx:WhereClause)
            ENDIF
            IF outerJoinState != NULL
                expressionEvaluationContext:DirectFieldScope := outerJoinState:DirectFieldScope
            ELSEIF outerScope == NULL .AND. subquery == NULL .AND. CanBindSelectFields(selectCtx, tableNames, aliasScope, wherePlan)
                expressionEvaluationContext:DirectFieldScope := aliasScope
            ENDIF
            childCorrelationScope:OutputQuery := NULL
            PrepareSelectWherePlan(selectCtx, expressionEvaluationContext, childCorrelationScope, wherePlan)
            VAR multiTableWhereCandidates := PrepareMultiTableWhereCandidates(selectCtx, tableNames, wherePlan, ;
                hasOuterJoin, outerJoinState, aliasScope)
            // The prepared join source already owns and evaluates its ON predicates.
            VAR joinPlan := IIF(outerJoinState?:OuterJoinRows != NULL, SqlSelectJoinPlan{}, ;
                PrepareSelectJoinPlan(selectCtx, tableNames, expressionEvaluationContext, ;
                    wherePlan, multiTableWhereCandidates, childCorrelationScope, subquery == NULL))
            VAR aggregationContext := PrepareSelectAggregation(selectCtx, expressionEvaluationContext, hasStarSelection)
            LOCAL aggregateMode := aggregationContext != NULL AS LOGIC
            IF aggregateMode
                PrepareGroupCorrelations(aggregationContext, selectCtx, childCorrelationScope)
            ENDIF
            VAR executionState := SqlSelectExecutionState{}
            executionState:SelectContext := selectCtx
            executionState:OuterJoinState := outerJoinState
            executionState:ChildCorrelationScope := childCorrelationScope
            executionState:SourceSet := sourceSet
            executionState:SourceWorkAreaScope := sourceWorkAreaScope
            executionState:SubqueryResults := subqueryResults
            executionState:WherePlan := wherePlan
            executionState:JoinPlan := joinPlan
            executionState:AggregationContext := aggregationContext
            executionState:HavingNeedsSubqueryRefresh := havingNeedsRefresh

            IF wherePlan:HasWhereClause .AND. !hasVolatileExpressions
                PrepareOrderedRange(executionState, aliasScope, projections, originalTarget == NULL .AND. subquery == NULL)
            ENDIF
            executionState:AccessPlan := PrepareSelectAccessPlan(executionState, aliasScope, multiTableWhereCandidates)

            CompileProjectionEvaluators(projections, aggregateMode, expressionEvaluationContext)

            outputPlan := PrepareSelectOutputPlan(selectCtx, resultTable, writeAlias, ;
                selfReplacing, fieldList, projections, ;
                aggregateMode, expressionEvaluationContext, orderNeedsRefresh)
            outputPlan:OriginalTarget := originalTarget
            IF subquery != NULL .AND. subquery:Kind != SqlInMemorySubqueryKind.Exists .AND. ;
               !CanReadJoinedValue(selectCtx, aliasScope, outputPlan)
                subquery := NULL
            ENDIF
            IF subquery == NULL .AND. !outputPlan:HasDynamicProjections
                CreateSelectOutputCursor(outputPlan)
            ENDIF

            executionState:OutputPlan := outputPlan
            executionState:HasRowHaving := selectCtx:HavingClause != NULL .AND. !aggregateMode
            IF executionState:HasRowHaving
                executionState:HavingCodeBlock := SqlExpressionExecutor.CompilePredicate( ;
                    selectCtx:HavingClause, expressionEvaluationContext)
            ENDIF

            ExecuteSelectPlan(executionState, aliasScope, subquery)
            IF subquery != NULL
                subquery:Complete()
            ELSE
                FinalizeSelectExecution(executionState)
            ENDIF
        CATCH failure AS Exception
            executionFailure := failure
            IF outputPlan != NULL .AND. outputPlan:CursorCreated
                // VFP closes the target once replacement has started.
                LOCAL errors := NULL AS List<Exception>
                TRY
                    SqlTableFiles.CloseOwned(outputPlan:WriteRdd)
                CATCH cleanup AS Exception
                    RecordCleanupFailure(REF errors, cleanup)
                END TRY
                IF selfReplacing
                    TRY
                        SqlTableFiles.CloseOwned(outputPlan:OriginalTarget)
                    CATCH cleanup AS Exception
                        RecordCleanupFailure(REF errors, cleanup)
                    END TRY
                ENDIF
                ThrowCleanupFailures(errors, failure)
            ENDIF
            THROW
        FINALLY
            sourceSet:CloseNewlyOpenedSources(executionFailure)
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

    PRIVATE STATIC METHOD PrepareSelectWherePlan(selectCtx AS FoxSelectContext, ;
        expressionContext AS SqlExpressionEvaluationContext, ;
        childCorrelationScope AS SqlCorrelationScope, plan AS SqlSelectWherePlan) AS VOID
        VAR whereFacts := plan:Facts
        IF whereFacts == NULL
            RETURN
        ENDIF

        plan:HasCorrelatedWhere := HasCorrelatedInSubquery(selectCtx:WhereClause, childCorrelationScope)
        LOCAL preparationMode := IIF(plan:HasCorrelatedWhere, ;
            SqlSubqueryPreparationMode.DeferCorrelated, ;
            SqlSubqueryPreparationMode.ExecuteImmediately) AS SqlSubqueryPreparationMode
        plan:NeedsPerRowSubqueryRefresh := PrepareSubqueryExpression(selectCtx:WhereClause, childCorrelationScope, ;
            preparationMode, expressionContext:SubqueryResults)
        IF !childCorrelationScope:HasVolatileExpressions .AND. !plan:NeedsPerRowSubqueryRefresh .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            plan:CandidateClause := CandidatePredicate(selectCtx:WhereClause, childCorrelationScope:AliasScope, ;
                expressionContext:SubqueryResults, selectCtx:TableList:Count == 1 .AND. !whereFacts:ContainsSubquery)
        ENDIF

        IF whereFacts:ContainsNullSensitiveOperation .OR. ;
           whereFacts:ContainsSubquery .OR. ;
           whereFacts:ContainsNegatedMembership .OR. ;
           expressionContext:NullExtendedTables != NULL
            plan:ThreeValueWhere := SqlExpressionExecutor.CompilePredicate( ;
                selectCtx:WhereClause, expressionContext)
        ELSEIF expressionContext:DirectFieldScope != NULL
            plan:ThreeValueWhere := SqlFieldBinding.BindSelectField(selectCtx:WhereClause, expressionContext:DirectFieldScope, TRUE)
        ENDIF
        IF plan:ThreeValueWhere == NULL
            plan:WhereCodeBlock := MCompile(selectCtx:WhereClause:ToResolvedString(expressionContext:TableAliases))
        ENDIF
        RETURN

    // VFP 9 propagates evaluation failures consistently across WHERE, HAVING, and JOIN ON.
    PRIVATE STATIC METHOD MatchesPredicate(predicate AS SqlExpressionPlan) AS LOGIC
        RETURN predicate:Evaluate() == SqlTriState.True

    PRIVATE STATIC METHOD ExecuteSelectPlan(state AS SqlSelectExecutionState, aliasScope AS SqlAliasScope, ;
        subquery AS SqlSubqueryCursorExecution) AS VOID
        VAR outcome := RunOrderedTrial(state, aliasScope)
        IF outcome == SqlOrderedOutcome.TopBuffered
            RETURN
        ENDIF
        VAR outputPlan := state:OutputPlan
        VAR accessPlan := state:AccessPlan
        LOCAL indexedOrder := NULL AS SqlSelectIndexRows
        IF outputPlan:HasOrderBy .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. ;
           !outputPlan:HasDynamicProjections .AND. !(state:AggregateMode .AND. outputPlan:IsDistinct)
            indexedOrder := PrepareOrderedAccess(state, aliasScope)
            IF indexedOrder != NULL .AND. indexedOrder:VisitLimit > 0
                IF subquery == NULL .AND. outputPlan:OriginalTarget == NULL .AND. TryAdaptiveTop(state, indexedOrder)
                    RETURN
                ENDIF
                indexedOrder := NULL
            ENDIF
            IF indexedOrder == NULL .AND. outputPlan:MaxRecords > 0
                outputPlan:TopRows := SqlTopRows{outputPlan, state:SelectContext:OrderByClause}
            ENDIF
        ENDIF
        outputPlan:BufferRows := outputPlan:TopPercent .OR. ;
            (outputPlan:HasOrderBy .AND. (indexedOrder == NULL .OR. outputPlan:MaxRecords > 0))
        IF indexedOrder != NULL
            accessPlan:RowSource := indexedOrder
            IF indexedOrder:Bounds != NULL
                accessPlan:RequiresWhereEvaluation := FALSE
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexRangeOrderPlans)
            ELSEIF indexedOrder:Bitmap != NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.BitmapIndexOrderPlans)
            ENDIF
            IF outputPlan:BufferRows
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexOrderedTopPlans)
            ELSE
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexOrderedPlans)
            ENDIF
        ENDIF
        TRY
            MaterializeSelectRows(state, subquery, outcome == SqlOrderedOutcome.AggregateReady)
        FINALLY
            indexedOrder?:Restore()
        END TRY
        RETURN

    PRIVATE STATIC METHOD MaterializeSelectRows(state AS SqlSelectExecutionState, subquery AS SqlSubqueryCursorExecution, ;
        aggregateReady := FALSE AS LOGIC) AS VOID
        // Hoist hot-path references to locals once outside the candidate scan loop.
        LOCAL selectCtx := state:SelectContext AS FoxSelectContext
        LOCAL tableNames := state:TableNames AS IList<STRING>
        LOCAL outerJoinState := state:OuterJoinState AS SqlOuterJoinRuntimeState
        LOCAL childCorrelationScope := state:ChildCorrelationScope AS SqlCorrelationScope
        LOCAL subqueryResults := state:SubqueryResults AS SqlSubqueryResultStore
        LOCAL wherePlan := state:WherePlan AS SqlSelectWherePlan
        LOCAL outputPlan := state:OutputPlan AS SqlSelectOutputPlan
        LOCAL writeRdd := outputPlan:WriteRdd AS IRdd
        LOCAL projections := outputPlan:Projections AS List<SqlSelectProjection>
        LOCAL whereCodeBlock := wherePlan:WhereCodeBlock AS CODEBLOCK
        LOCAL hasWhereClause := state:AccessPlan:RequiresWhereEvaluation AS LOGIC
        LOCAL needsWhereSubqueryRefresh := wherePlan:NeedsPerRowSubqueryRefresh AS LOGIC
        LOCAL threeValueWhere := wherePlan:ThreeValueWhere AS SqlExpressionPlan
        LOCAL onPredicates := state:JoinPlan:OnPredicates AS List<SqlJoinPredicate>
        LOCAL hasOuterJoinRows := state:OuterJoinState != NULL .AND. state:OuterJoinState:OuterJoinRows != NULL AS LOGIC
        LOCAL checkJoinOn := !hasOuterJoinRows .AND. onPredicates:Count > 0 AS LOGIC
        LOCAL isDistinct := outputPlan:IsDistinct AS LOGIC
        LOCAL maxRecords := outputPlan:MaxRecords AS LONG
        LOCAL hasOrderBy := outputPlan:HasOrderBy AS LOGIC
        LOCAL bufferRows := outputPlan:BufferRows AS LOGIC
        LOCAL orderCodeBlocks := outputPlan:OrderCodeBlocks AS List<SqlExpressionPlan>
        LOCAL orderNeedsRefresh := outputPlan:OrderNeedsSubqueryRefresh AS LOGIC[]
        LOCAL orderProjectionIndices := outputPlan:OrderProjectionIndices AS INT[]
        VAR shareSortValues := bufferRows .AND. hasOrderBy .AND. CanShareSortValues(orderProjectionIndices, projections:Count)
        LOCAL aggregationContext := state:AggregationContext AS SqlSelectAggregationContext
        LOCAL aggregateMode := state:AggregateMode AS LOGIC
        LOCAL hasRowHaving := state:HasRowHaving AS LOGIC
        LOCAL havingNeedsRefresh := state:HavingNeedsSubqueryRefresh AS LOGIC
        LOCAL havingCodeBlock := state:HavingCodeBlock AS SqlExpressionPlan
        LOCAL recordCount := 0 AS DWORD
        LOCAL rowSource := state:AccessPlan:RowSource AS ISqlSelectRowSource
        LOCAL prefixScan := NULL AS SqlSelectScanRows
        IF childCorrelationScope:HasVolatileExpressions .AND. checkJoinOn .AND. tableNames:Count > 2 .AND. ;
           onPredicates:Count == tableNames:Count - 1 .AND. childCorrelationScope:Parent == NULL .AND. ;
           EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. CanFilterJoinSources(selectCtx) .AND. StableJoinSources(selectCtx) .AND. ;
           HasSafeJoinPredicates(selectCtx, childCorrelationScope:AliasScope, TRUE)
            prefixScan := rowSource ASTYPE SqlSelectScanRows
        ENDIF
        // Full sorts retain every projection anyway. Pending dynamic rows also own their arrays.
        LOCAL distinctRows := NULL AS HashSet<USUAL[]>
        LOCAL distinctValues := NULL AS SqlDistinctValues
        IF isDistinct
            IF !aggregateMode .AND. projections:Count == 1 .AND. !outputPlan:HasDynamicProjections .AND. ;
               (!bufferRows .OR. outputPlan:TopRows != NULL)
                distinctValues := SqlDistinctValues{outputPlan:DistinctComparer:ElementComparer}
            ELSE
                distinctRows := HashSet<USUAL[]>{outputPlan:DistinctComparer}
            ENDIF
        ENDIF
        VAR indexedOrder := rowSource ASTYPE SqlSelectIndexRows
        LOCAL primaryRdd := IIF(tableNames:Count >= 1, SqlWorkarea.TryGetRdd(tableNames[0]), NULL) AS IRdd
        LOCAL primarySourceArea := IIF(primaryRdd != NULL, primaryRdd:Area, 0) AS DWORD
        LOCAL continueProcessing := !aggregateReady AS LOGIC
        LOCAL streamingValues := NULL AS USUAL[]
        LOCAL spare := NULL AS SqlSelectResultRow
        VAR existsOnly := subquery != NULL .AND. subquery:Kind == SqlInMemorySubqueryKind.Exists
        LOCAL firstValue := NULL AS USUAL
        LOCAL values := IIF(subquery != NULL .AND. subquery:Kind == SqlInMemorySubqueryKind.ValueList, ;
            List<USUAL>{}, NULL) AS List<USUAL>

        VAR countCursor := IIF(state:JoinPlan:Cursor?:CountOnly == TRUE, state:JoinPlan:Cursor, NULL)
        IF countCursor != NULL
            aggregationContext:Groups[0]:CountRowsOnly := TRUE
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinCountPlans)
        ENDIF
        IF continueProcessing .AND. aggregateMode .AND. aggregationContext:CanReadDirect .AND. ;
           !childCorrelationScope:HasVolatileExpressions
            IF aggregationContext:CountOnly .OR. state:AccessPlan:CandidateStrategy != SqlSelectCandidateStrategy.NegatedBitmap
                aggregationContext:ExactBitmap := state:AccessPlan:ExactBitmap
            ENDIF
            continueProcessing := !TryReadDirectAggregate(selectCtx, aggregationContext, aggregationContext:Groups[0], wherePlan:Facts)
        ENDIF
        IF indexedOrder == NULL .AND. (continueProcessing .OR. state:AccessPlan:ExactBitmap != NULL)
            SqlOptimizationDiagnostics.RecordSelectAccessPlan(state:AccessPlan)
        ENDIF
        DO WHILE continueProcessing .AND. rowSource:MoveNext()
            SqlWorkarea.SelectAreaFast(primarySourceArea)
            LOCAL includeRecord := TRUE AS LOGIC

            // Join predicates run before WHERE, matching row-combination semantics.
            IF checkJoinOn
                FOR LOCAL joinIndex := 0 AS INT TO onPredicates:Count - 1
                    VAR predicate := onPredicates[joinIndex]
                    IF predicate:RefreshExpression != NULL
                        PrepareSubqueryExpression(predicate:RefreshExpression, childCorrelationScope, ;
                            SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                    ENDIF
                    includeRecord := MatchesPredicate(predicate:Plan)
                    IF !includeRecord
                        IF prefixScan != NULL .AND. joinIndex + 2 < tableNames:Count
                            prefixScan:RejectPrefix(joinIndex + 2)
                        ENDIF
                        EXIT
                    ENDIF
                NEXT
            ENDIF

            IF includeRecord .AND. hasWhereClause
                IF needsWhereSubqueryRefresh
                    PrepareSubqueryExpression(selectCtx:WhereClause, childCorrelationScope, ;
                        SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                ENDIF
                IF threeValueWhere != NULL
                    includeRecord := threeValueWhere:Evaluate() == SqlTriState.True
                ELSE
                    includeRecord := whereCodeBlock:Eval()
                ENDIF
            ENDIF

            IF includeRecord .AND. hasRowHaving
                IF havingNeedsRefresh
                    PrepareSubqueryExpression(selectCtx:HavingClause, childCorrelationScope, ;
                        SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                ENDIF
                includeRecord := MatchesPredicate(havingCodeBlock)
            ENDIF

            IF !includeRecord
                LOOP
            ELSEIF existsOnly
                subquery:Result:HasRows := TRUE
                RETURN
            ENDIF

            IF countCursor != NULL
                aggregationContext:Groups[0]:InputCount += countCursor:MatchCount
                LOOP
            ELSEIF aggregateMode
                AccumulateSelectAggregationRow(aggregationContext, tableNames, outerJoinState)
                LOOP
            ENDIF

            LOCAL sourceValues AS USUAL[]
            VAR tieRow := IIF(!bufferRows .AND. indexedOrder != NULL, indexedOrder:PrepareTieRow(), NULL)
            IF tieRow != NULL
                sourceValues := tieRow:Values
            ELSEIF isDistinct .OR. (!bufferRows .AND. (writeRdd != NULL .OR. subquery != NULL))
                streamingValues ??= spare?:Values ?? USUAL[]{projections:Count}
                sourceValues := streamingValues
            ELSE
                sourceValues := spare?:Values ?? USUAL[]{projections:Count}
            ENDIF
            FOR LOCAL i := 1 AS DWORD TO projections:Count
                VAR projection := projections[(INT)i - 1]
                IF projection:HasCorrelatedSubquery
                    PrepareSubqueryExpression(projection:Expression, ;
                        childCorrelationScope, SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                ENDIF
                IF indexedOrder != NULL
                    sourceValues[i] := indexedOrder:ProjectionValue((INT)i)
                ELSEIF projection:Evaluator != NULL
                    sourceValues[i] := projection:Evaluator:Value()
                ELSE
                    sourceValues[i] := &(projection:ResolvedExpression)
                ENDIF
            NEXT

            IF isDistinct
                VAR added := IIF(distinctValues != NULL, distinctValues:Add(sourceValues[1]), distinctRows:Add(sourceValues))
                IF !added
                    LOOP
                ENDIF
                IF bufferRows .OR. distinctRows != NULL
                    streamingValues := NULL
                ENDIF
            ENDIF

            IF subquery != NULL
                IF values != NULL
                    values:Add(NormalizeInMemorySubqueryValue(sourceValues[1]))
                ELSEIF recordCount == 0
                    firstValue := NormalizeInMemorySubqueryValue(sourceValues[1])
                ENDIF
            ELSEIF bufferRows
                LOCAL sortValues := NULL AS USUAL[]
                IF shareSortValues
                    sortValues := sourceValues
                ELSEIF hasOrderBy
                    sortValues := spare?:SortValues ?? USUAL[]{orderCodeBlocks:Count}
                    FOR LOCAL i := 1 AS DWORD TO orderCodeBlocks:Count
                        VAR projIdx := orderProjectionIndices[(INT)i]
                        IF projIdx > 0
                            sortValues[i] := sourceValues[projIdx]
                        ELSEIF indexedOrder != NULL
                            sortValues[i] := indexedOrder:Key()
                        ELSE
                            IF orderNeedsRefresh != NULL .AND. orderNeedsRefresh[(INT)i]
                                PrepareSubqueryExpression(selectCtx:OrderByClause[(INT)i - 1]:Expression, ;
                                    childCorrelationScope, SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                            ENDIF
                            sortValues[i] := orderCodeBlocks[(INT)i - 1]:Value()
                        ENDIF
                    NEXT
                ENDIF
                IF spare == NULL
                    spare := SqlSelectResultRow{sourceValues, sortValues, IIF(indexedOrder != NULL, indexedOrder:Sequence, (LONG)recordCount)}
                ELSE
                    spare:Sequence := (LONG)recordCount
                ENDIF
                spare := outputPlan:Collect(spare)
                // Array keys stay in the set even after TOP evicts the row.
                IF distinctRows != NULL
                    spare := NULL
                ENDIF
            ELSEIF tieRow == NULL
                EmitStreamingSelectRow(outputPlan, sourceValues, primarySourceArea, REF writeRdd)
            ENDIF

            recordCount++
            IF !bufferRows .AND. maxRecords > 0 .AND. recordCount >= maxRecords
                continueProcessing := FALSE
            ENDIF
        ENDDO

        IF indexedOrder != NULL .AND. !bufferRows
            indexedOrder:FlushTies()
        ELSEIF existsOnly
            subquery:Result:HasRows := FALSE
        ELSEIF values != NULL
            subquery:Result:Values := values
        ELSEIF subquery != NULL
            // The cursor path finishes SELECT before checking scalar cardinality.
            IF recordCount > 1
                THROW Error{"Scalar subquery returned more than one record"}
            ENDIF
            subquery:Result:Value := firstValue
            subquery:Result:ResultFieldDefinition := outputPlan:FieldList[1]
        ELSEIF aggregateMode
            VAR aggregateRows := ProjectSelectAggregationRows(state)
            IF bufferRows
                IF outputPlan:TopRows == NULL
                    IF isDistinct
                        // Compact in projection order so the first row retains its sort keys.
                        VAR seen := distinctRows
                        aggregateRows:RemoveAll({ row => !seen:Add(row:Values) })
                    ENDIF
                    outputPlan:OrderedRows := aggregateRows
                ENDIF
                RETURN
            ENDIF
            FOREACH VAR aggregateRow IN aggregateRows
                IF isDistinct .AND. !distinctRows:Add(aggregateRow:Values)
                    LOOP
                ENDIF
                IF maxRecords <= 0 .OR. recordCount < maxRecords
                    EmitStreamingSelectRow(outputPlan, aggregateRow:Values, 0, REF writeRdd)
                ENDIF
                recordCount++
            NEXT
        ENDIF
        RETURN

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
