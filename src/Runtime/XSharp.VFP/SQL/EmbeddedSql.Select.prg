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

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlSelectResultRow
    PUBLIC PROPERTY Values AS USUAL[] AUTO
    PUBLIC PROPERTY SortValues AS USUAL[] AUTO
    PUBLIC PROPERTY Sequence AS LONG AUTO

    INTERNAL CONSTRUCTOR(values AS USUAL[], sortValues AS USUAL[], sequence AS LONG)
        SELF:Values := values
        SELF:SortValues := sortValues
        SELF:Sequence := sequence
        RETURN
END CLASS

INTERNAL CLASS SqlSelectResultRowComparer IMPLEMENTS IComparer<SqlSelectResultRow>
    PRIVATE _orderBy AS IList<FoxOrderByItem>

    INTERNAL CONSTRUCTOR(orderBy AS IList<FoxOrderByItem>)
        SELF:_orderBy := orderBy
        RETURN

    PUBLIC METHOD Compare(left AS SqlSelectResultRow, right AS SqlSelectResultRow) AS INT
        FOR LOCAL i := 0 AS INT UPTO _orderBy:Count - 1
            VAR difference := left:SortValues[i + 1]:CompareTo(right:SortValues[i + 1])
            IF difference != 0
                RETURN IIF(_orderBy[i]:Descending, -difference, difference)
            ENDIF
        NEXT
        RETURN left:Sequence:CompareTo(right:Sequence)
END CLASS

/// Prepared WHERE execution state for a single SELECT.
INTERNAL CLASS SqlSelectWherePlan
    INTERNAL HasWhereClause AS LOGIC
    INTERNAL HasCorrelatedWhere AS LOGIC
    INTERNAL WhereClause AS STRING
    INTERNAL WhereCodeBlock AS CODEBLOCK
    INTERNAL ThreeValueWhere AS SqlExpressionPlan
    INTERNAL CorrelatedInPlan AS SqlCorrelatedInPlan
END CLASS

/// Output configuration and accumulation buffers for SELECT finalization.
INTERNAL CLASS SqlSelectOutputPlan
    INTERNAL ResultTable AS STRING
    INTERNAL FieldList AS ARRAY
    INTERNAL Projections AS List<SqlSelectProjection>
    INTERNAL IsDistinct AS LOGIC
    INTERNAL DistinctValues AS HashSet<USUAL[]>
    INTERNAL MaxRecords AS LONG
    INTERNAL HasOrderBy AS LOGIC
    INTERNAL OrderCodeBlocks AS List<SqlExpressionPlan>
    INTERNAL OrderedRows AS List<SqlSelectResultRow>
END CLASS

/// State shared by SELECT row materialization and result finalization.
INTERNAL CLASS SqlSelectExecutionState
    INTERNAL SelectContext AS FoxSelectContext
    INTERNAL SourceSet AS SqlSelectSourceSet
    INTERNAL TableNames AS ARRAY
    INTERNAL ScalarMemos AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL WherePlan AS SqlSelectWherePlan
    INTERNAL JoinPlan AS SqlSelectJoinPlan
    INTERNAL AccessPlan AS SqlSelectAccessPlan
    INTERNAL OutputPlan AS SqlSelectOutputPlan
    INTERNAL AggregationContext AS SqlSelectAggregationContext
    INTERNAL AggregateMode AS LOGIC
    INTERNAL HasRowHaving AS LOGIC
    INTERNAL HavingCodeBlock AS SqlExpressionPlan
END CLASS

INTERNAL STATIC CLASS SqlOptimizationDiagnostics
    INTERNAL STATIC CorrelatedInPlans AS INT
    INTERNAL STATIC HashJoins AS INT
    INTERNAL STATIC IndexJoins AS INT
    INTERNAL STATIC ExistsExecutions AS INT
    INTERNAL STATIC ScalarExecutions AS INT
    INTERNAL STATIC CorrelatedScalarCachePlans AS INT
    INTERNAL STATIC CorrelatedScalarCacheHits AS INT
    INTERNAL STATIC CorrelatedScalarNullKeys AS INT
    INTERNAL STATIC MembershipBitmaps AS INT
    INTERNAL STATIC MembershipCandidates AS INT
    INTERNAL STATIC MembershipScanned AS INT
    INTERNAL STATIC DerivedTableExecutions AS INT
    INTERNAL STATIC MultiTableCandidatePlans AS INT
    INTERNAL STATIC AccessPlanFallbacks AS INT
    INTERNAL STATIC AccessPlanFallbackOptimizationsDisabled AS INT
    INTERNAL STATIC AccessPlanFallbackNoPredicate AS INT
    INTERNAL STATIC AccessPlanFallbackCorrelatedPredicate AS INT
    INTERNAL STATIC AccessPlanFallbackVolatilePredicate AS INT
    INTERNAL STATIC AccessPlanFallbackAlternativePlan AS INT
    INTERNAL STATIC AccessPlanFallbackNoSelectiveCandidates AS INT

    INTERNAL STATIC METHOD RecordSelectAccessPlan(plan AS SqlSelectAccessPlan) AS VOID
        IF plan:CandidateStrategy == SqlSelectCandidateStrategy.MultiTableCandidates
            System.Threading.Interlocked.Increment(REF MultiTableCandidatePlans)
        ENDIF

        IF plan:FallbackReason == SqlSelectAccessFallbackReason.NoFallback
            RETURN
        ENDIF

        System.Threading.Interlocked.Increment(REF AccessPlanFallbacks)
        SWITCH plan:FallbackReason
        CASE SqlSelectAccessFallbackReason.OptimizationsDisabled
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackOptimizationsDisabled)
        CASE SqlSelectAccessFallbackReason.NoPredicate
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackNoPredicate)
        CASE SqlSelectAccessFallbackReason.CorrelatedPredicate
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackCorrelatedPredicate)
        CASE SqlSelectAccessFallbackReason.VolatilePredicate
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackVolatilePredicate)
        CASE SqlSelectAccessFallbackReason.AlternativePlan
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackAlternativePlan)
        CASE SqlSelectAccessFallbackReason.NoSelectiveCandidates
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackNoSelectiveCandidates)
        END SWITCH
        RETURN
END CLASS

INTERNAL CLASS SqlEqualityKeyComparer IMPLEMENTS IEqualityComparer<USUAL[]>
    PUBLIC METHOD Equals(left AS USUAL[], right AS USUAL[]) AS LOGIC
        IF left == right
            RETURN TRUE
        ENDIF
        IF left == NULL .OR. right == NULL .OR. left:Length != right:Length
            RETURN FALSE
        ENDIF
        VAR elementComparer := SqlEqualityValueComparer.Instance
        FOR LOCAL i := 1 AS INT TO left:Length
            IF !elementComparer:Equals(left[i], right[i])
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PUBLIC METHOD GetHashCode(values AS USUAL[]) AS INT
        IF values == NULL
            RETURN 0
        ENDIF
        VAR elementComparer := SqlEqualityValueComparer.Instance
        LOCAL hash := 17 AS LONG
        FOR LOCAL i := 1 AS INT TO values:Length
            LOCAL componentHash := elementComparer:GetHashCode(values[i]) AS INT
            hash := (hash * 31 + componentHash) % 2147483647
        NEXT
        RETURN (INT)hash
END CLASS

/// Runtime switches used by the embedded SQL implementation.
PUBLIC STATIC CLASS EmbeddedSqlRuntimeOptions
    PUBLIC CONST DisableOptimizationsSwitch := "XSharp.VFP.EmbeddedSql.DisableOptimizations" AS STRING
    PUBLIC CONST DisableOutOfScopeJoinWorkAreaCompatibilitySwitch := ;
        "XSharp.VFP.EmbeddedSql.DisableOutOfScopeJoinWorkAreaCompatibility" AS STRING

    PUBLIC STATIC METHOD OptimizationsEnabled() AS LOGIC
        LOCAL disabled := FALSE AS LOGIC
        AppContext.TryGetSwitch(DisableOptimizationsSwitch, OUT disabled)
        RETURN !disabled

    PUBLIC STATIC METHOD OutOfScopeJoinWorkAreaCompatibilityEnabled() AS LOGIC
        LOCAL disabled := FALSE AS LOGIC
        AppContext.TryGetSwitch(DisableOutOfScopeJoinWorkAreaCompatibilitySwitch, OUT disabled)
        RETURN !disabled
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD SqlOptimizationsEnabled() AS LOGIC
        RETURN EmbeddedSqlRuntimeOptions.OptimizationsEnabled()

    STATIC METHOD ParseSqlSelect(sCommand AS STRING) AS FoxSelectContext
        LOCAL selectCtx := ParseSqlSelectDefinition(sCommand) AS FoxSelectContext
        ExpandDatabaseViews(selectCtx, HashSet<STRING>{StringComparer.OrdinalIgnoreCase})
        RETURN selectCtx

    PRIVATE STATIC METHOD ParseSqlSelectDefinition(sCommand AS STRING) AS FoxSelectContext
        VAR parser := SQLParser.FromCommand(sCommand)
        LOCAL selectCtx AS FoxSelectContext
        IF !parser:ParseSelectStatement(OUT selectCtx)
            THROW Error{"Syntax error in SELECT command: " + parser:Error + CRLF + sCommand}
        ENDIF
        RETURN selectCtx

    PRIVATE STATIC METHOD ExpandDatabaseViews(selectCtx AS FoxSelectContext, viewStack AS HashSet<STRING>) AS VOID
        LOCAL database := XSharp.RDD.DbcManager.ActiveDatabase AS XSharp.RDD.DbcDatabase
        IF database == NULL .OR. selectCtx == NULL
            RETURN
        ENDIF
        FOR LOCAL tableIndex := 0 AS INT TO selectCtx:TableList:Count - 1
            LOCAL sourceName := (STRING)selectCtx:TableList[tableIndex] AS STRING
            LOCAL view := database:FindView(sourceName) AS XSharp.RDD.DbcView
            IF view == NULL
                LOOP
            ENDIF
            LOCAL viewAlias := sourceName AS STRING
            FOREACH VAR aliasEntry IN selectCtx:TableAliases
                IF String.Equals(aliasEntry:Value, sourceName, StringComparison.OrdinalIgnoreCase)
                    viewAlias := aliasEntry:Key
                    EXIT
                ENDIF
            NEXT
            LOCAL viewSql := view:Properties:GetValue<STRING>(XSharp.RDD.DatabasePropertyType.SQL) AS STRING
            IF String.IsNullOrWhiteSpace(viewSql)
                THROW Error{"View has no stored SELECT definition: " + sourceName}
            ENDIF
            IF !viewStack:Add(sourceName)
                THROW Error{"Circular view reference detected: " + sourceName}
            ENDIF
            LOCAL viewContext := ParseSqlSelectDefinition(viewSql) AS FoxSelectContext
            ExpandDatabaseViews(viewContext, viewStack)
            viewStack:Remove(sourceName)
            selectCtx:TableList[tableIndex] := viewAlias
            selectCtx:TableAliases[viewAlias] := viewAlias
            selectCtx:DerivedTables[viewAlias] := viewContext
            IF tableIndex > 0 .AND. tableIndex - 1 < selectCtx:Joins:Count .AND. ;
               !selectCtx:HasNestedJoinGroups
                selectCtx:Joins[tableIndex - 1]:TableName := viewAlias
            ENDIF
        NEXT
        IF selectCtx:UnionBranches != NULL
            FOREACH VAR branch IN selectCtx:UnionBranches
                ExpandDatabaseViews(branch, viewStack)
            NEXT
        ENDIF
        IF selectCtx:DerivedTables != NULL
            FOREACH VAR derived IN selectCtx:DerivedTables:Values
                ExpandDatabaseViews(derived, viewStack)
            NEXT
        ENDIF
        RETURN

    STATIC METHOD ExecuteSelect(selectCtx AS FoxSelectContext) AS VOID
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL target := IIF(String.IsNullOrEmpty(selectCtx:TargetCursor), "QUERYRESULT", AllTrim(selectCtx:TargetCursor)) AS STRING
        LOCAL targetAlreadyOpen := Used(target) AS LOGIC
        VAR derivedScope := SqlDerivedTableScope{selectCtx}
        TRY
            ValidateSelectSubqueries(selectCtx)
            derivedScope:Materialize("DT", TRUE)
            ExecuteSelectCore(selectCtx)
        CATCH
            IF !targetAlreadyOpen .AND. Used(target)
                (target)->DbCloseArea()
            ENDIF
            areaScope:Restore()
            THROW
        FINALLY
            derivedScope:Dispose()
        END TRY
        RETURN

    PRIVATE STATIC METHOD ExecuteSelectCore(selectCtx AS FoxSelectContext) AS VOID
        IF selectCtx:UnionBranches != NULL .AND. selectCtx:UnionBranches:Count > 0
            ExecuteUnionSelect(selectCtx)
            RETURN
        ENDIF

        LOCAL hasOuterJoin := HasOuterJoin(selectCtx) AS LOGIC
        LOCAL hasFlatHashJoin := HasPotentialFlatHashJoin(selectCtx) AS LOGIC
        IF (hasOuterJoin .OR. selectCtx:HasNestedJoinGroups .OR. hasFlatHashJoin) .AND. ;
           selectCtx:OuterJoinRows == NULL
            IF EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled()
                selectCtx:WorkAreaRecordSnapshot := CaptureWorkAreaRecordNumbers(selectCtx)
            ELSE
                selectCtx:WorkAreaRecordSnapshot := NULL
            ENDIF
            ExecuteOuterJoinSelect(selectCtx)
            RETURN
        ENDIF

        IF selectCtx:TableList:Count == 0
            THROW Error{"No tables specified in SELECT statement"}
        ENDIF

        LOCAL hasStarSelection := ContainsWildcardSelection(selectCtx:SelectList) AS LOGIC
        LOCAL sourceSet := PrepareSelectSources(selectCtx:TableList) AS SqlSelectSourceSet
        LOCAL tableNames := sourceSet:TableNames AS ARRAY

        // Prepare uncorrelated projection subqueries once. Correlated values are
        // deferred until their current outer row or group is positioned.
        LOCAL scalarMemos := Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>{} ;
            AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>
        LOCAL subqueryResults := SqlSubqueryResultStore{} AS SqlSubqueryResultStore
        FOREACH VAR projectionExpression IN selectCtx:SelectList
            PrepareSubqueryExpression(projectionExpression, selectCtx:TableAliases, ;
                SqlSubqueryPreparationMode.DeferCorrelated, scalarMemos, subqueryResults)
        NEXT

        LOCAL fieldList AS ARRAY
        LOCAL projections := PrepareSelectProjections(selectCtx, tableNames, OUT fieldList, subqueryResults) ;
            AS List<SqlSelectProjection>

        LOCAL resultTable := "QUERYRESULT" AS STRING
        IF !String.IsNullOrEmpty(AllTrim(selectCtx:TargetCursor))
            resultTable := AllTrim(selectCtx:TargetCursor)
        ENDIF

        // VFP replaces an INTO CURSOR target in its existing work area. Keep
        // that area number so the new result has the same observable identity.
        LOCAL existingResultArea := 0 AS DWORD
        IF Used(resultTable)
            existingResultArea := (DWORD)Select(resultTable)
            (resultTable)->DbCloseArea()
            DbSelectArea(existingResultArea)
        ENDIF

        LOCAL tempPath := SqlTemporaryNames.NewTemporaryPath("", ".dbf") AS STRING
        TRY
            IF !DbCreate(tempPath, fieldList, "DBFVFP", existingResultArea == 0, resultTable)
                THROW Error{"Could not create result table: " + resultTable}
            ENDIF

            VAR expressionEvaluationContext := SqlExpressionEvaluationContext{selectCtx:TableAliases, NULL, subqueryResults}
            VAR wherePlan := PrepareSelectWherePlan(selectCtx, tableNames, expressionEvaluationContext)
            VAR joinPlan := PrepareSelectJoinPlan(selectCtx, tableNames, expressionEvaluationContext)
            VAR accessPlan := PrepareSelectAccessPlan(selectCtx, tableNames, wherePlan:HasCorrelatedWhere, ;
                wherePlan:CorrelatedInPlan != NULL, joinPlan, hasOuterJoin, subqueryResults)

            VAR aggregationContext := PrepareSelectAggregation(selectCtx, expressionEvaluationContext, hasStarSelection)
            LOCAL aggregateMode := aggregationContext != NULL AS LOGIC
            CompileProjectionEvaluators(projections, aggregateMode, expressionEvaluationContext)

            VAR outputPlan := PrepareSelectOutputPlan(selectCtx, resultTable, fieldList, projections, ;
                aggregateMode, expressionEvaluationContext)

            LOCAL havingCodeBlock := NULL AS SqlExpressionPlan
            LOCAL hasRowHaving := selectCtx:HavingClause != NULL .AND. !aggregateMode AS LOGIC
            IF hasRowHaving
                havingCodeBlock := SqlExpressionExecutor.CompileValue( ;
                    selectCtx:HavingClause, expressionEvaluationContext)
            ENDIF

            VAR executionState := SqlSelectExecutionState{}
            executionState:SelectContext := selectCtx
            executionState:SourceSet := sourceSet
            executionState:TableNames := tableNames
            executionState:ScalarMemos := scalarMemos
            executionState:SubqueryResults := subqueryResults
            executionState:WherePlan := wherePlan
            executionState:JoinPlan := joinPlan
            executionState:AccessPlan := accessPlan
            executionState:OutputPlan := outputPlan
            executionState:AggregationContext := aggregationContext
            executionState:AggregateMode := aggregateMode
            executionState:HasRowHaving := hasRowHaving
            executionState:HavingCodeBlock := havingCodeBlock

            MaterializeSelectRows(executionState)
            FinalizeSelectExecution(executionState)
        CATCH AS Exception
            // VFP closes an INTO CURSOR target when execution fails after
            // replacement has started. Also remove the partial result files.
            SqlTableFiles.CloseAndDeleteCursor(resultTable, tempPath)
            THROW
        END TRY
        RETURN

    PRIVATE STATIC METHOD HasOuterJoin(selectCtx AS FoxSelectContext) AS LOGIC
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

    PRIVATE STATIC METHOD PrepareSelectOutputPlan(selectCtx AS FoxSelectContext, resultTable AS STRING, ;
        fieldList AS ARRAY, projections AS List<SqlSelectProjection>, aggregateMode AS LOGIC, ;
        expressionContext AS SqlExpressionEvaluationContext) AS SqlSelectOutputPlan
        VAR plan := SqlSelectOutputPlan{}
        plan:ResultTable := resultTable
        plan:FieldList := fieldList
        plan:Projections := projections
        plan:IsDistinct := selectCtx:IsDistinct
        IF plan:IsDistinct
            plan:DistinctValues := HashSet<USUAL[]>{SqlEqualityKeyComparer{}}
        ENDIF

        LOCAL maxRecords := -1 AS LONG
        IF !String.IsNullOrEmpty(selectCtx:TopCount)
            IF Int32.TryParse(selectCtx:TopCount, OUT maxRecords) .AND. maxRecords <= 0
                maxRecords := 1
            ENDIF
        ENDIF
        plan:MaxRecords := maxRecords

        plan:HasOrderBy := selectCtx:OrderByClause:Count > 0
        plan:OrderCodeBlocks := List<SqlExpressionPlan>{}
        plan:OrderedRows := List<SqlSelectResultRow>{}
        IF plan:HasOrderBy .AND. !aggregateMode
            FOREACH VAR orderItem IN selectCtx:OrderByClause
                plan:OrderCodeBlocks:Add(SqlExpressionExecutor.CompileValue( ;
                    orderItem:Expression, expressionContext))
            NEXT
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD PrepareSelectWherePlan(selectCtx AS FoxSelectContext, ;
        tableNames AS ARRAY, expressionContext AS SqlExpressionEvaluationContext) AS SqlSelectWherePlan
        VAR plan := SqlSelectWherePlan{}
        IF selectCtx:WhereClause == NULL
            RETURN plan
        ENDIF

        plan:HasWhereClause := TRUE
        IF SqlOptimizationsEnabled() .AND. tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
           selectCtx:WhereClause IS SqlSubqueryExpressionContext VAR correlatedInExpression .AND. ;
           correlatedInExpression:IsIn()
            plan:CorrelatedInPlan := TryCreateCorrelatedInPlan( ;
                correlatedInExpression, selectCtx:TableAliases, (STRING)tableNames[1])
        ENDIF

        IF plan:CorrelatedInPlan == NULL
            plan:HasCorrelatedWhere := HasCorrelatedInSubquery(selectCtx:WhereClause, selectCtx:TableAliases)
            LOCAL preparationMode := IIF(plan:HasCorrelatedWhere, ;
                SqlSubqueryPreparationMode.DeferCorrelated, ;
                SqlSubqueryPreparationMode.ExecuteImmediately) AS SqlSubqueryPreparationMode
            PrepareSubqueryExpression(selectCtx:WhereClause, selectCtx:TableAliases, preparationMode, ;
                NULL, expressionContext:SubqueryResults)
            VAR whereFacts := SqlExpressionAnalysis.Analyze(selectCtx:WhereClause)
            IF whereFacts:ContainsNullSensitiveOperation .OR. ;
               whereFacts:ContainsSubquery .OR. ;
               whereFacts:ContainsNegatedMembership
                plan:ThreeValueWhere := SqlExpressionExecutor.CompilePredicate( ;
                    selectCtx:WhereClause, expressionContext)
            ELSE
                plan:WhereClause := selectCtx:WhereClause:ToResolvedString(selectCtx:TableAliases)
                plan:WhereCodeBlock := MCompile(plan:WhereClause)
            ENDIF
        ELSE
            plan:WhereClause := ""
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD MaterializeSelectRows(state AS SqlSelectExecutionState) AS VOID
        // Hoist hot-path references to locals once outside the candidate scan loop.
        LOCAL selectCtx := state:SelectContext AS FoxSelectContext
        LOCAL tableNames := state:TableNames AS ARRAY
        LOCAL scalarMemos := state:ScalarMemos AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>
        LOCAL subqueryResults := state:SubqueryResults AS SqlSubqueryResultStore
        LOCAL wherePlan := state:WherePlan AS SqlSelectWherePlan
        LOCAL outputPlan := state:OutputPlan AS SqlSelectOutputPlan
        LOCAL fieldList := outputPlan:FieldList AS ARRAY
        LOCAL projections := outputPlan:Projections AS List<SqlSelectProjection>
        LOCAL resultTable := outputPlan:ResultTable AS STRING
        LOCAL whereCodeBlock := wherePlan:WhereCodeBlock AS CODEBLOCK
        LOCAL hasWhereClause := wherePlan:HasWhereClause AS LOGIC
        LOCAL hasCorrelatedWhere := wherePlan:HasCorrelatedWhere AS LOGIC
        LOCAL threeValueWhere := wherePlan:ThreeValueWhere AS SqlExpressionPlan
        LOCAL correlatedInPlan := wherePlan:CorrelatedInPlan AS SqlCorrelatedInPlan
        LOCAL onPredicates := state:JoinPlan:OnPredicates AS List<SqlExpressionPlan>
        LOCAL checkJoinOn := selectCtx:OuterJoinRows == NULL .AND. onPredicates:Count > 0 AS LOGIC
        LOCAL predicateBitmap := state:AccessPlan:PredicateBitmap AS RecordBitmap
        LOCAL useSingleTableBitmap := predicateBitmap != NULL .AND. ALen(tableNames) == 1 AS LOGIC
        LOCAL isDistinct := outputPlan:IsDistinct AS LOGIC
        LOCAL distinctValues := outputPlan:DistinctValues AS HashSet<USUAL[]>
        LOCAL maxRecords := outputPlan:MaxRecords AS LONG
        LOCAL hasOrderBy := outputPlan:HasOrderBy AS LOGIC
        LOCAL orderCodeBlocks := outputPlan:OrderCodeBlocks AS List<SqlExpressionPlan>
        LOCAL orderedRows := outputPlan:OrderedRows AS List<SqlSelectResultRow>
        LOCAL aggregationContext := state:AggregationContext AS SqlSelectAggregationContext
        LOCAL aggregateMode := state:AggregateMode AS LOGIC
        LOCAL hasRowHaving := state:HasRowHaving AS LOGIC
        LOCAL havingCodeBlock := state:HavingCodeBlock AS SqlExpressionPlan
        LOCAL recordCount := 0 AS DWORD
        LOCAL rowSource := state:AccessPlan:RowSource AS ISqlSelectRowSource
        LOCAL continueProcessing := TRUE AS LOGIC

        DO WHILE continueProcessing .AND. rowSource:MoveNext()
            LOCAL includeRecord := TRUE AS LOGIC

            // Join predicates run before WHERE, matching row-combination semantics.
            IF checkJoinOn
                FOR LOCAL joinIndex := 0 AS INT TO onPredicates:Count - 1
                    TRY
                        includeRecord := onPredicates[joinIndex]:Evaluate() == SqlTriState.True
                    CATCH AS Exception
                        includeRecord := FALSE
                    END TRY
                    IF !includeRecord
                        EXIT
                    ENDIF
                NEXT
            ENDIF

            IF includeRecord .AND. hasWhereClause
                IF hasCorrelatedWhere .AND. correlatedInPlan == NULL
                    PrepareSubqueryExpression(selectCtx:WhereClause, selectCtx:TableAliases, ;
                        SqlSubqueryPreparationMode.RefreshCorrelated, NULL, subqueryResults)
                ENDIF
                IF correlatedInPlan != NULL
                    includeRecord := correlatedInPlan:Matches()
                ELSEIF threeValueWhere != NULL
                    IF useSingleTableBitmap
                        LOCAL currentRecNo := (LONG)(tableNames[1])->RecNo() AS LONG
                        includeRecord := predicateBitmap:GetMatchState(currentRecNo) == RecordBitmap.RecordMatchState.Match .AND. ;
                            threeValueWhere:Evaluate() == SqlTriState.True
                    ELSE
                        includeRecord := threeValueWhere:Evaluate() == SqlTriState.True
                    ENDIF
                ELSEIF useSingleTableBitmap
                    LOCAL currentRecNo := (LONG)(tableNames[1])->RecNo() AS LONG
                    includeRecord := predicateBitmap:GetMatchState(currentRecNo) == RecordBitmap.RecordMatchState.Match
                ELSE
                    TRY
                        includeRecord := whereCodeBlock:Eval()
                    CATCH AS Exception
                        includeRecord := FALSE
                    END TRY
                ENDIF
            ENDIF

            IF includeRecord .AND. hasRowHaving
                TRY
                    includeRecord := havingCodeBlock:Evaluate() == SqlTriState.True
                CATCH AS Exception
                    includeRecord := FALSE
                END TRY
            ENDIF

            IF !includeRecord
                LOOP
            ENDIF

            IF aggregateMode
                AccumulateSelectAggregationRow(aggregationContext, tableNames)
                LOOP
            ENDIF

            LOCAL sourceValues := USUAL[]{projections:Count} AS USUAL[]
            FOR LOCAL i := 1 AS DWORD TO projections:Count
                VAR projection := projections[(INT)i - 1]
                IF projection:HasCorrelatedSubquery
                    PrepareSubqueryExpression(projection:Expression, ;
                        selectCtx:TableAliases, SqlSubqueryPreparationMode.RefreshCorrelated, ;
                        scalarMemos, subqueryResults)
                ENDIF
                IF projection:Evaluator != NULL
                    sourceValues[i] := projection:Evaluator:Value()
                ELSE
                    sourceValues[i] := &(projection:ResolvedExpression)
                ENDIF
            NEXT

            IF isDistinct .AND. !distinctValues:Add(sourceValues)
                LOOP
            ENDIF

            IF hasOrderBy
                LOCAL sortValues := USUAL[]{orderCodeBlocks:Count} AS USUAL[]
                FOR LOCAL i := 1 AS DWORD TO orderCodeBlocks:Count
                    sortValues[i] := orderCodeBlocks[(INT)i - 1]:Value()
                NEXT
                orderedRows:Add(SqlSelectResultRow{sourceValues, sortValues, (LONG)recordCount})
            ELSE
                AppendSelectResult(resultTable, fieldList, sourceValues)
            ENDIF

            recordCount++
            IF !hasOrderBy .AND. maxRecords > 0 .AND. recordCount >= maxRecords
                continueProcessing := FALSE
            ENDIF
        ENDDO

        IF aggregateMode
            VAR aggregateRows := ProjectSelectAggregationRows(aggregationContext, selectCtx, scalarMemos, subqueryResults)
            FOREACH VAR aggregateRow IN aggregateRows
                IF isDistinct .AND. !distinctValues:Add(aggregateRow:Values)
                    LOOP
                ENDIF
                IF hasOrderBy
                    orderedRows:Add(aggregateRow)
                ELSEIF maxRecords <= 0 .OR. recordCount < maxRecords
                    AppendSelectResult(resultTable, fieldList, aggregateRow:Values)
                ENDIF
                recordCount++
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD FinalizeSelectExecution(state AS SqlSelectExecutionState) AS VOID
        VAR outputPlan := state:OutputPlan
        IF outputPlan:HasOrderBy
            outputPlan:OrderedRows:Sort(SqlSelectResultRowComparer{state:SelectContext:OrderByClause})
            LOCAL rowsToWrite := outputPlan:OrderedRows:Count AS LONG
            IF outputPlan:MaxRecords > 0
                rowsToWrite := Math.Min(rowsToWrite, outputPlan:MaxRecords)
            ENDIF
            FOR LOCAL rowIndex := 0 AS LONG UPTO rowsToWrite - 1
                AppendSelectResult(outputPlan:ResultTable, outputPlan:FieldList, outputPlan:OrderedRows[(INT)rowIndex]:Values)
            NEXT
        ENDIF

        state:SourceSet:CloseNewlyOpenedSources()
        // Set the result table as the current work area.
        DbSelectArea(outputPlan:ResultTable)
        RETURN

    PRIVATE STATIC METHOD CopySelectBranch(source AS FoxSelectContext, targetCursor AS STRING) AS FoxSelectContext
        LOCAL branch := FoxSelectContext{} AS FoxSelectContext
        branch:TopCount := source:TopCount
        branch:IsDistinct := source:IsDistinct
        branch:SelectList := source:SelectList
        branch:FieldSelectionList := source:FieldSelectionList
        branch:TableList := source:TableList
        branch:SourceAliases := source:SourceAliases
        branch:TableAliases := source:TableAliases
        branch:JoinList := source:JoinList
        branch:Joins := source:Joins
        branch:FromRoot := source:FromRoot
        branch:HasNestedJoinGroups := source:HasNestedJoinGroups
        branch:TargetCursor := targetCursor
        branch:WhereClause := source:WhereClause
        branch:GroupByClause := source:GroupByClause
        branch:GroupByItems := source:GroupByItems
        branch:HavingClause := source:HavingClause
        RETURN branch

    STATIC METHOD AppendSelectResult(resultTable AS STRING, fieldList AS ARRAY, sourceValues AS USUAL[]) AS VOID
        (resultTable)->DbAppend()
        FOR LOCAL i := 1 AS DWORD TO sourceValues:Length
            // Explicitly set the null bit; append defaults vary by field type and RDD.
            IF sourceValues[i]:IsNull
                (resultTable)->FieldPut(i, NULL)
            ELSEIF fieldList[i][2] == "C"
                (resultTable)->FieldPut(i, sourceValues[i]:ToString())
            ELSEIF fieldList[i][2] == "N" .AND. UsualType(sourceValues[i]) == __UsualType.String .AND. ;
                   Double.TryParse(sourceValues[i]:ToString():Trim(), OUT VAR numericValue)
                (resultTable)->FieldPut(i, numericValue)
            ELSE
                (resultTable)->FieldPut(i, sourceValues[i])
            ENDIF
        NEXT
        RETURN

    STATIC METHOD CopySelectCursorToArray(cursorName AS STRING, arrayName AS STRING) AS VOID
        DbSelectArea(cursorName)

        LOCAL rowCount := (LONG)RecCount() AS LONG
        LOCAL columnCount := (LONG)FCount() AS LONG
        LOCAL currentValue := NULL AS USUAL
        LOCAL targetExists := XSharp.MemVar.TryGet(arrayName, OUT currentValue) AS LOGIC

        IF targetExists .AND. !IsArray(currentValue)
            THROW Error{__VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, arrayName)}
        ENDIF

        // VFP leaves both undefined targets and existing arrays untouched when
        // the SELECT produces no rows.
        IF rowCount <= 0
            RETURN
        ENDIF

        LOCAL targetArray AS __FoxArray
        IF targetExists
            targetArray := __FoxRedim(currentValue, (DWORD)rowCount, (DWORD)columnCount)
        ELSE
            targetArray := __FoxArray{(DWORD)rowCount, (DWORD)columnCount}
        ENDIF

        DbGoTop()
        FOR LOCAL rowIndex := 1 AS LONG TO rowCount
            FOR LOCAL columnIndex := 1 AS LONG TO columnCount
                targetArray[rowIndex, columnIndex] := FieldGet((DWORD)columnIndex)
            NEXT
            IF rowIndex < rowCount
                DbSkip(1)
            ENDIF
        NEXT

        XSharp.MemVar.Put(arrayName, targetArray)
        RETURN

    STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, targetTable AS STRING) AS VOID
        LOCAL tablePath := SqlTableFiles.ResolveTablePath(targetTable) AS STRING
        LOCAL tableAlias := Path.GetFileNameWithoutExtension(tablePath) AS STRING
        IF Used(tableAlias)
            (tableAlias)->DbCloseArea()
        ENDIF
        IF File.Exists(tablePath)
            IF SetSafety()
                THROW Error{"File exists: " + tablePath}
            ENDIF
            SqlTableFiles.DeleteTableFiles(tablePath)
        ENDIF

        DbSelectArea(cursorName)
        VAR fieldList := DbStruct()
        LOCAL rowCount := (LONG)RecCount() AS LONG
        IF !DbCreate(tablePath, fieldList, "DBFVFP", TRUE, tableAlias)
            THROW Error{"Could not create SELECT INTO TABLE target: " + tablePath}
        ENDIF

        DbSelectArea(cursorName)
        DbGoTop()
        FOR LOCAL rowIndex := 1 AS LONG TO rowCount
            LOCAL rowValues := USUAL[]{fieldList:Length} AS USUAL[]
            FOR LOCAL columnIndex := 1 AS LONG TO fieldList:Length
                rowValues[columnIndex] := FieldGet((DWORD)columnIndex)
            NEXT
            AppendSelectResult(tableAlias, fieldList, rowValues)
            IF rowIndex < rowCount
                DbSkip(1)
            ENDIF
        NEXT

        DbSelectArea(tableAlias)
        RETURN

END CLASS

END NAMESPACE
