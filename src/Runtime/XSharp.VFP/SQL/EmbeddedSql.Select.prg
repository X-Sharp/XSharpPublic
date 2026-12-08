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

    INTERNAL STATIC METHOD CompareKeyValues(leftVal AS USUAL, rightVal AS USUAL) AS INT
        LOCAL leftNull := IsNil(leftVal) .OR. leftVal:IsNull AS LOGIC
        LOCAL rightNull := IsNil(rightVal) .OR. rightVal:IsNull AS LOGIC
        IF leftNull .OR. rightNull
            IF leftNull == rightNull
                RETURN 0
            ENDIF
            RETURN IIF(leftNull, -1, 1)
        ENDIF
        RETURN leftVal:CompareTo(rightVal)

    INTERNAL STATIC METHOD AreSortKeysEqual(left AS SqlSelectResultRow, right AS SqlSelectResultRow) AS LOGIC
        IF left:SortValues == NULL .OR. right:SortValues == NULL .OR. ;
           left:SortValues:Length != right:SortValues:Length
            RETURN FALSE
        ENDIF
        FOR LOCAL i := 1 AS INT TO left:SortValues:Length
            IF CompareKeyValues(left:SortValues[i], right:SortValues[i]) != 0
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PUBLIC METHOD Compare(left AS SqlSelectResultRow, right AS SqlSelectResultRow) AS INT
        FOR LOCAL i := 0 AS INT UPTO left:SortValues:Length - 1
            VAR difference := CompareKeyValues(left:SortValues[i + 1], right:SortValues[i + 1])
            IF difference != 0
                RETURN IIF(_orderBy != NULL .AND. _orderBy[i]:Descending, -difference, difference)
            ENDIF
        NEXT
        RETURN left:Sequence:CompareTo(right:Sequence)
END CLASS

/// Prepared WHERE execution state for a single SELECT.
INTERNAL CLASS SqlSelectWherePlan
    INTERNAL HasWhereClause AS LOGIC
    INTERNAL HasCorrelatedWhere AS LOGIC
    INTERNAL NeedsPerRowSubqueryRefresh AS LOGIC
    INTERNAL HasDecorrelatedSubquery AS LOGIC
    INTERNAL SafeForOuterBitmapPruning AS LOGIC
    INTERNAL WhereClause AS STRING
    INTERNAL WhereCodeBlock AS CODEBLOCK
    INTERNAL ThreeValueWhere AS SqlExpressionPlan
END CLASS

/// Output configuration and accumulation buffers for SELECT finalization.
INTERNAL CLASS SqlSelectOutputPlan
    INTERNAL ResultTable AS STRING
    INTERNAL WriteAlias AS STRING
    INTERNAL WriteRdd AS IRdd
    INTERNAL ColumnFieldTypes AS STRING[]
    INTERNAL TempPath AS STRING
    INTERNAL SelfReplacing AS LOGIC
    INTERNAL ExistingResultArea AS DWORD
    INTERNAL FieldList AS SqlFieldDefinition[]
    INTERNAL Projections AS List<SqlSelectProjection>
    INTERNAL HasDynamicProjections AS LOGIC
    INTERNAL UnresolvedDynamicCount AS INT
    INTERNAL PendingDynamicRows AS List<USUAL[]>
    INTERNAL CursorCreated AS LOGIC
    INTERNAL IsDistinct AS LOGIC
    INTERNAL DistinctValues AS HashSet<USUAL[]>
    INTERNAL MaxRecords AS LONG
    INTERNAL TopPercent AS LOGIC
    INTERNAL TopPercentValue AS REAL8
    INTERNAL HasOrderBy AS LOGIC
    INTERNAL OrderCodeBlocks AS List<SqlExpressionPlan>
    INTERNAL OrderNeedsSubqueryRefresh AS LOGIC[]
    INTERNAL OrderProjectionIndices AS INT[]
    INTERNAL OrderedRows AS List<SqlSelectResultRow>
    INTERNAL WrittenRowCount AS LONG
END CLASS

/// State shared by SELECT row materialization and result finalization.
INTERNAL CLASS SqlSelectExecutionState
    INTERNAL SelectContext AS FoxSelectContext
    INTERNAL OuterJoinState AS SqlOuterJoinRuntimeState
    INTERNAL ChildCorrelationScope AS SqlCorrelationScope
    INTERNAL SourceSet AS SqlSelectSourceSet
    INTERNAL SourceWorkAreaScope AS SqlSourceWorkAreaScope
    INTERNAL TableNames AS IList<STRING>
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL WherePlan AS SqlSelectWherePlan
    INTERNAL JoinPlan AS SqlSelectJoinPlan
    INTERNAL AccessPlan AS SqlSelectAccessPlan
    INTERNAL OutputPlan AS SqlSelectOutputPlan
    INTERNAL AggregationContext AS SqlSelectAggregationContext
    INTERNAL AggregateMode AS LOGIC
    INTERNAL HasRowHaving AS LOGIC
    INTERNAL HavingNeedsSubqueryRefresh AS LOGIC
    INTERNAL HavingCodeBlock AS SqlExpressionPlan
END CLASS

INTERNAL STATIC CLASS SqlOptimizationDiagnostics
    INTERNAL STATIC CorrelatedInPlans AS INT
    INTERNAL STATIC CorrelatedExistsPlans AS INT
    INTERNAL STATIC CorrelatedScalarPlans AS INT
    INTERNAL STATIC HashJoins AS INT
    INTERNAL STATIC LeftBuildHashJoins AS INT
    INTERNAL STATIC IndexJoins AS INT
    INTERNAL STATIC ExistsExecutions AS INT
    INTERNAL STATIC ScalarExecutions AS INT
    INTERNAL STATIC InMemoryExistsExecutions AS INT
    INTERNAL STATIC InMemoryScalarExecutions AS INT
    INTERNAL STATIC InMemoryValueListExecutions AS INT
    INTERNAL STATIC CorrelatedScalarCachePlans AS INT
    INTERNAL STATIC CorrelatedScalarCacheHits AS INT
    INTERNAL STATIC CorrelatedScalarNullKeys AS INT
    INTERNAL STATIC MembershipBitmaps AS INT
    INTERNAL STATIC MembershipCandidates AS INT
    INTERNAL STATIC MembershipScanned AS INT
    INTERNAL STATIC DerivedTableExecutions AS INT
    INTERNAL STATIC MultiTableCandidatePlans AS INT
    INTERNAL STATIC WherePrefilteredJoins AS INT
    INTERNAL STATIC NegatedBitmapPlans AS INT
    INTERNAL STATIC IndexedOrPlans AS INT
    INTERNAL STATIC IndexedOrResidualEvaluations AS INT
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
        ELSEIF plan:CandidateStrategy == SqlSelectCandidateStrategy.IndexedOr
            System.Threading.Interlocked.Increment(REF IndexedOrPlans)
        ELSEIF plan:CandidateStrategy == SqlSelectCandidateStrategy.NegatedBitmap
            System.Threading.Interlocked.Increment(REF NegatedBitmapPlans)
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
        AppContext.TryGetSwitch(DisableOptimizationsSwitch, OUT VAR disabled)
        RETURN !disabled

    PUBLIC STATIC METHOD OutOfScopeJoinWorkAreaCompatibilityEnabled() AS LOGIC
        AppContext.TryGetSwitch(DisableOutOfScopeJoinWorkAreaCompatibilitySwitch, OUT VAR disabled)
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
        IF !parser:ParseSelectStatement(OUT VAR selectCtx)
            THROW Error{"Syntax error in SELECT command: " + parser:Error + CRLF + sCommand}
        ENDIF
        RETURN selectCtx

    INTERNAL STATIC METHOD ExpandDatabaseViews(selectCtx AS FoxSelectContext, viewStack AS HashSet<STRING>) AS VOID
        LOCAL database := XSharp.RDD.DbcManager.ActiveDatabase AS XSharp.RDD.DbcDatabase
        IF database == NULL .OR. selectCtx == NULL
            RETURN
        ENDIF
        // Expand views in pre-existing derived tables before inserting newly expanded views.
        IF selectCtx:DerivedTables != NULL .AND. selectCtx:DerivedTables:Count > 0
            LOCAL existingDerived := List<FoxSelectContext>{selectCtx:DerivedTables:Values} AS List<FoxSelectContext>
            FOREACH VAR derived IN existingDerived
                ExpandDatabaseViews(derived, viewStack)
            NEXT
        ENDIF
        FOR LOCAL tableIndex := 0 AS INT TO selectCtx:TableList:Count - 1
            LOCAL sourceName := (STRING)selectCtx:TableList[tableIndex] AS STRING
            IF selectCtx:DerivedTables:ContainsKey(sourceName)
                LOOP
            ENDIF
            LOCAL view := database:FindView(sourceName) AS XSharp.RDD.DbcView
            IF view == NULL
                LOOP
            ENDIF
            LOCAL viewAlias := sourceName AS STRING
            IF selectCtx:SourceAliases != NULL .AND. tableIndex < selectCtx:SourceAliases:Count .AND. ;
               !String.IsNullOrEmpty(selectCtx:SourceAliases[tableIndex])
                viewAlias := selectCtx:SourceAliases[tableIndex]
            ELSE
                FOREACH VAR aliasEntry IN selectCtx:TableAliases
                    IF String.Equals(aliasEntry:Value, sourceName, StringComparison.OrdinalIgnoreCase)
                        viewAlias := aliasEntry:Key
                        EXIT
                    ENDIF
                NEXT
            ENDIF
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
        FOREACH VAR expression IN selectCtx:SelectList
            ExpandDatabaseViewsInExpression(expression, viewStack)
        NEXT
        ExpandDatabaseViewsInExpression(selectCtx:WhereClause, viewStack)
        ExpandDatabaseViewsInExpression(selectCtx:HavingClause, viewStack)
        FOREACH VAR joinContext IN selectCtx:Joins
            ExpandDatabaseViewsInExpression(joinContext:OnClause, viewStack)
        NEXT
        IF selectCtx:UnionBranches != NULL
            FOREACH VAR branch IN selectCtx:UnionBranches
                ExpandDatabaseViews(branch, viewStack)
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD ExpandDatabaseViewsInExpression(expression AS SqlExpressionContext, ;
        viewStack AS HashSet<STRING>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. ;
           subqueryExpression:Subquery != NULL
            ExpandDatabaseViews(subqueryExpression:Subquery, viewStack)
        ENDIF
        expression:ForEachChild({ child => ExpandDatabaseViewsInExpression(child, viewStack) })
        RETURN

    STATIC METHOD ExecuteSelect(selectCtx AS FoxSelectContext) AS VOID
        ExecuteSelect(selectCtx, NULL)
        RETURN

    INTERNAL STATIC METHOD ExecuteSelect(selectCtx AS FoxSelectContext, ;
        outerJoinState AS SqlOuterJoinRuntimeState, existsOnly := FALSE AS LOGIC, ;
        outerScope := NULL AS SqlCorrelationScope, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL target := IIF(String.IsNullOrEmpty(selectCtx:TargetCursor), "QUERYRESULT", AllTrim(selectCtx:TargetCursor)) AS STRING
        LOCAL targetAlreadyOpen := Used(target) AS LOGIC
        VAR derivedScope := SqlDerivedTableScope{selectCtx}
        VAR sourceWorkAreaScope := SqlSourceWorkAreaScope{selectCtx}
        TRY
            IF outerScope == NULL
                ValidateSelectSubqueries(selectCtx)
            ENDIF
            derivedScope:Materialize("DT", TRUE)
            IF selectCtx:UnionBranches == NULL .OR. selectCtx:UnionBranches:Count == 0
                sourceWorkAreaScope:OpenDuplicateSources(outerScope?:CollectAllTableNames())
            ENDIF
            ExecuteSelectCore(selectCtx, outerJoinState, existsOnly, sourceWorkAreaScope, outerScope, resolvedLongFieldNames)
        CATCH
            IF !targetAlreadyOpen
                VAR targetRdd := SqlWorkarea.TryGetRdd(target)
                IF targetRdd != NULL
                    RuntimeState.Workareas:CloseArea(targetRdd:Area)
                ENDIF
            ENDIF
            areaScope:Restore()
            THROW
        FINALLY
            sourceWorkAreaScope:Dispose()
            derivedScope:Dispose()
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
        outerJoinState AS SqlOuterJoinRuntimeState, existsOnly AS LOGIC, ;
        sourceWorkAreaScope := NULL AS SqlSourceWorkAreaScope, ;
        outerScope := NULL AS SqlCorrelationScope, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        IF selectCtx:UnionBranches != NULL .AND. selectCtx:UnionBranches:Count > 0
            ExecuteUnionSelect(selectCtx, outerScope, resolvedLongFieldNames)
            RETURN
        ENDIF

        LOCAL hasOuterJoin := HasOuterJoin(selectCtx) AS LOGIC
        LOCAL hasFlatHashJoin := HasPotentialFlatHashJoin(selectCtx, outerScope) AS LOGIC
        IF (hasOuterJoin .OR. selectCtx:HasNestedJoinGroups .OR. hasFlatHashJoin) .AND. ;
           (outerJoinState == NULL .OR. outerJoinState:OuterJoinRows == NULL)
            LOCAL workAreaSnapshot := NULL AS Dictionary<STRING,LONG>
            IF EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled()
                workAreaSnapshot := CaptureWorkAreaRecordNumbers(selectCtx)
            ENDIF
            LOCAL inheritedNulls := IIF(outerJoinState != NULL .AND. outerJoinState:NullExtendedTables != NULL, ;
                outerJoinState:NullExtendedTables, outerScope?:BuildInheritedNullExtendedTables(selectCtx:TableList)) AS Dictionary<STRING,LOGIC>
            ExecuteOuterJoinSelect(selectCtx, workAreaSnapshot, inheritedNulls, sourceWorkAreaScope, outerScope, resolvedLongFieldNames)
            RETURN
        ENDIF

        IF selectCtx:TableList:Count == 0
            THROW Error{"No tables specified in SELECT statement"}
        ENDIF

        LOCAL hasStarSelection := ContainsWildcardSelection(selectCtx:SelectList) AS LOGIC
        LOCAL sourceSet := PrepareSelectSources(selectCtx:TableList) AS SqlSelectSourceSet
        LOCAL tableNames := sourceSet:TableNames AS IList<STRING>

        LOCAL resultTable := "QUERYRESULT" AS STRING
        IF !String.IsNullOrEmpty(AllTrim(selectCtx:TargetCursor))
            resultTable := AllTrim(selectCtx:TargetCursor)
        ENDIF

        LOCAL selfReplacing := IsSourceTableName(tableNames, resultTable) AS LOGIC
        LOCAL writeAlias := IIF(selfReplacing, SqlTemporaryNames.NewAlias("SELF"), resultTable) AS STRING
        LOCAL outputPlan := NULL AS SqlSelectOutputPlan

        TRY
            IF existsOnly
                VAR existsAliasScope := SqlAliasScope{selectCtx:TableAliases, outerScope?:AliasScope}
                ValidateExistsProjection(selectCtx, existsAliasScope)
                selectCtx := CopySelectBranch(selectCtx, selectCtx:TargetCursor)
                selectCtx:SelectList := List<SqlExpressionContext>{}
                selectCtx:SelectList:Add(SqlLiteralExpressionContext{} { Token := XSqlLexer{"1"}:AllTokens()[0] })
                selectCtx:FieldSelectionList := NULL
            ENDIF
            // Prepare uncorrelated projection subqueries once. Correlated values are
            // deferred until their current outer row or group is positioned.
            LOCAL subqueryResults := SqlSubqueryResultStore{} AS SqlSubqueryResultStore
            LOCAL nullExtendedTables := IIF(outerJoinState != NULL .AND. outerJoinState:NullExtendedTables != NULL, ;
                outerJoinState:NullExtendedTables, outerScope?:BuildInheritedNullExtendedTables(selectCtx:TableList)) AS Dictionary<STRING,LOGIC>
            VAR aliasScope := SqlAliasScope{selectCtx:TableAliases, outerScope?:AliasScope}
            VAR childCorrelationScope := SqlCorrelationScope.Create(selectCtx:TableAliases, nullExtendedTables, outerScope)
            FOREACH VAR projectionExpression IN selectCtx:SelectList
                PrepareSubqueryExpression(projectionExpression, childCorrelationScope, ;
                    SqlSubqueryPreparationMode.DeferCorrelated, subqueryResults)
            NEXT

            LOCAL projections := PrepareSelectProjections(selectCtx, tableNames, OUT VAR fieldList, ;
                subqueryResults, aliasScope, childCorrelationScope, nullExtendedTables) AS List<SqlSelectProjection>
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

            VAR expressionEvaluationContext := SqlExpressionEvaluationContext{aliasScope, NULL, subqueryResults, NULL, nullExtendedTables}
            VAR wherePlan := PrepareSelectWherePlan(selectCtx, expressionEvaluationContext, childCorrelationScope)
            VAR multiTableWhereCandidates := PrepareMultiTableWhereCandidates(selectCtx, tableNames, wherePlan, ;
                hasOuterJoin, outerJoinState, aliasScope)
            VAR joinPlan := PrepareSelectJoinPlan(selectCtx, tableNames, expressionEvaluationContext, ;
                wherePlan, multiTableWhereCandidates, childCorrelationScope)
            VAR accessPlan := PrepareSelectAccessPlan(selectCtx, tableNames, wherePlan, joinPlan, ;
                hasOuterJoin, subqueryResults, outerJoinState, multiTableWhereCandidates, aliasScope, childCorrelationScope)

            VAR aggregationContext := PrepareSelectAggregation(selectCtx, expressionEvaluationContext, hasStarSelection)
            LOCAL aggregateMode := aggregationContext != NULL AS LOGIC
            CompileProjectionEvaluators(projections, aggregateMode, expressionEvaluationContext)

            outputPlan := PrepareSelectOutputPlan(selectCtx, resultTable, writeAlias, ;
                selfReplacing, fieldList, projections, ;
                aggregateMode, expressionEvaluationContext, orderNeedsRefresh)
            IF !outputPlan:HasDynamicProjections
                CreateSelectOutputCursor(outputPlan)
            ENDIF

            LOCAL havingCodeBlock := NULL AS SqlExpressionPlan
            LOCAL hasRowHaving := selectCtx:HavingClause != NULL .AND. !aggregateMode AS LOGIC
            IF hasRowHaving
                havingCodeBlock := SqlExpressionExecutor.CompilePredicate( ;
                    selectCtx:HavingClause, expressionEvaluationContext)
            ENDIF

            VAR executionState := SqlSelectExecutionState{}
            executionState:SelectContext := selectCtx
            executionState:OuterJoinState := outerJoinState
            executionState:ChildCorrelationScope := childCorrelationScope
            executionState:SourceSet := sourceSet
            executionState:SourceWorkAreaScope := sourceWorkAreaScope
            executionState:TableNames := tableNames
            executionState:SubqueryResults := subqueryResults
            executionState:WherePlan := wherePlan
            executionState:JoinPlan := joinPlan
            executionState:AccessPlan := accessPlan
            executionState:OutputPlan := outputPlan
            executionState:AggregationContext := aggregationContext
            executionState:AggregateMode := aggregateMode
            executionState:HasRowHaving := hasRowHaving
            executionState:HavingNeedsSubqueryRefresh := havingNeedsRefresh
            executionState:HavingCodeBlock := havingCodeBlock

            MaterializeSelectRows(executionState)
            FinalizeSelectExecution(executionState)
        CATCH AS Exception
            IF outputPlan != NULL .AND. outputPlan:CursorCreated
                // VFP closes an INTO CURSOR target when execution fails after
                // replacement has started. Also remove the partial result files.
                SqlTableFiles.CloseAndDeleteCursor(writeAlias, outputPlan:TempPath)
                IF selfReplacing
                    VAR targetRdd := SqlWorkarea.TryGetRdd(resultTable)
                    IF targetRdd != NULL
                        RuntimeState.Workareas:CloseArea(targetRdd:Area)
                    ENDIF
                ENDIF
            ENDIF
            THROW
        FINALLY
            sourceSet:CloseNewlyOpenedSources()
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

    PRIVATE STATIC METHOD ResolveOrderByProjectionIndex(orderExpression AS SqlExpressionContext, ;
        projections AS IList<SqlSelectProjection>) AS INT
        IF orderExpression == NULL .OR. projections == NULL .OR. projections:Count == 0
            RETURN 0
        ENDIF
        IF orderExpression IS SqlLiteralExpressionContext VAR literal .AND. ;
           literal:Token != NULL .AND. literal:Token:Type == XTokenType.NUMERIC_CONST
            IF Int32.TryParse(literal:Token:Text:Trim(), OUT VAR ordinal)
                IF ordinal < 1 .OR. ordinal > projections:Count
                    THROW Error{"ORDER BY ordinal is outside the SELECT list"}
                ENDIF
                RETURN ordinal
            ENDIF
        ENDIF
        IF orderExpression IS SqlNameExpressionContext VAR nameExpression .AND. ;
           String.IsNullOrEmpty(nameExpression:Table)
            FOR LOCAL i := 0 AS INT TO projections:Count - 1
                IF !String.IsNullOrEmpty(projections[i]:Alias) .AND. ;
                   nameExpression:Name:Equals(projections[i]:Alias, StringComparison.OrdinalIgnoreCase)
                    RETURN i + 1
                ENDIF
            NEXT
            FOR LOCAL i := 0 AS INT TO projections:Count - 1
                IF !String.IsNullOrEmpty(projections[i]:LongOutputName) .AND. ;
                   nameExpression:Name:Equals(projections[i]:LongOutputName, StringComparison.OrdinalIgnoreCase)
                    RETURN i + 1
                ENDIF
            NEXT
        ENDIF
        RETURN 0

    PRIVATE STATIC METHOD EvaluateTopSpecification(selectCtx AS FoxSelectContext, ;
        expressionContext AS SqlExpressionEvaluationContext, ;
        maxRecords OUT LONG, topPercent OUT LOGIC, topPercentValue OUT REAL8) AS VOID
        maxRecords := -1
        topPercent := selectCtx:TopPercent
        topPercentValue := 0.0

        IF selectCtx:TopExpression == NULL .AND. String.IsNullOrEmpty(selectCtx:TopCount)
            RETURN
        ENDIF

        LOCAL rawValue AS USUAL
        IF selectCtx:TopExpression != NULL
            VAR topPlan := SqlExpressionExecutor.CompileValue(selectCtx:TopExpression, expressionContext)
            rawValue := topPlan:Value()
        ELSE
            IF !Double.TryParse(selectCtx:TopCount:Trim(), System.Globalization.NumberStyles.Float, ;
                System.Globalization.CultureInfo.InvariantCulture, OUT VAR parsedInt)
                THROW Error{"Invalid TOP expression: " + selectCtx:TopCount}
            ENDIF
            rawValue := parsedInt
        ENDIF

        IF IsNil(rawValue) .OR. rawValue:IsNull .OR. !rawValue:IsNumeric
            THROW Error{"TOP requires a numeric expression"}
        ENDIF

        LOCAL numericValue := Convert.ToDouble(rawValue:Value) AS REAL8
        IF topPercent
            IF numericValue <= 0.0 .OR. numericValue > 100.0
                THROW Error{"TOP PERCENT value must be between 0.01 and 100"}
            ENDIF
            topPercentValue := numericValue
        ELSE
            LOCAL count := (LONG)Math.Truncate(numericValue) AS LONG
            IF count <= 0
                THROW Error{"TOP value must be greater than zero"}
            ENDIF
            maxRecords := count
        ENDIF
        RETURN

    PRIVATE STATIC METHOD CreateSelectOutputCursor(outputPlan AS SqlSelectOutputPlan) AS VOID
        IF outputPlan:CursorCreated
            RETURN
        ENDIF
        // VFP replaces an INTO CURSOR target in its existing work area. Keep
        // that area number so the new result has the same observable identity.
        // When the target cursor is also a FROM source (SELECT ... FROM c INTO CURSOR c),
        // stage into a temporary alias and swap only after reading completes.
        VAR existingRdd := SqlWorkarea.TryGetRdd(outputPlan:ResultTable)
        IF existingRdd != NULL
            outputPlan:ExistingResultArea := existingRdd:Area
            IF !outputPlan:SelfReplacing
                RuntimeState.Workareas:CloseArea(outputPlan:ExistingResultArea)
                SqlWorkarea.SelectAreaFast(outputPlan:ExistingResultArea)
            ENDIF
        ENDIF

        outputPlan:TempPath := SqlTemporaryNames.NewTemporaryPath("", ".dbf")
        LOCAL openInNewArea := outputPlan:SelfReplacing .OR. outputPlan:ExistingResultArea == 0 AS LOGIC
        IF !DbCreate(outputPlan:TempPath, ToLegacySchema(outputPlan:FieldList), "DBFVFP", openInNewArea, outputPlan:WriteAlias)
            THROW Error{"Could not create result table: " + outputPlan:ResultTable}
        ENDIF
        outputPlan:CursorCreated := TRUE
        outputPlan:WriteRdd := SqlWorkarea.GetRddRequired(outputPlan:WriteAlias, "SELECT output cursor")
        outputPlan:ColumnFieldTypes := BuildColumnFieldTypes(outputPlan:FieldList)
        RETURN

    PRIVATE STATIC METHOD TryResolveDynamicProjectionValues(outputPlan AS SqlSelectOutputPlan, ;
        rowValues AS USUAL[]) AS LOGIC
        IF outputPlan:UnresolvedDynamicCount <= 0
            RETURN TRUE
        ENDIF
        VAR projections := outputPlan:Projections
        FOR LOCAL i := 0 AS INT TO projections:Count - 1
            VAR projection := projections[i]
            IF !projection:NeedsDynamicType
                LOOP
            ENDIF
            VAR inferred := InferFieldDefinitionFromRuntimeValue(rowValues[i + 1])
            IF inferred == NULL
                LOOP
            ENDIF
            projection:FieldDefinition := inferred
            projection:NeedsDynamicType := FALSE
            outputPlan:FieldList[i + 1] := BuildProjectionOutputField(projection, inferred, projection:IsNullable)
            outputPlan:UnresolvedDynamicCount--
        NEXT
        RETURN outputPlan:UnresolvedDynamicCount <= 0

    PRIVATE STATIC METHOD FlushPendingDynamicRows(outputPlan AS SqlSelectOutputPlan) AS VOID
        IF !outputPlan:CursorCreated
            CreateSelectOutputCursor(outputPlan)
        ENDIF
        IF outputPlan:PendingDynamicRows != NULL .AND. outputPlan:PendingDynamicRows:Count > 0
            FOREACH VAR pendingRow IN outputPlan:PendingDynamicRows
                AppendSelectResult(outputPlan:WriteRdd, outputPlan:ColumnFieldTypes, pendingRow)
                outputPlan:WrittenRowCount++
            NEXT
            outputPlan:PendingDynamicRows:Clear()
        ENDIF
        RETURN

    PRIVATE STATIC METHOD EmitStreamingSelectRow(outputPlan AS SqlSelectOutputPlan, ;
        rowValues AS USUAL[], restoreArea AS DWORD, ;
        writeRdd REF IRdd, columnFieldTypes REF STRING[]) AS VOID
        IF writeRdd != NULL
            AppendSelectResult(writeRdd, columnFieldTypes, rowValues)
            outputPlan:WrittenRowCount++
            RETURN
        ENDIF
        IF TryResolveDynamicProjectionValues(outputPlan, rowValues)
            FlushPendingDynamicRows(outputPlan)
            writeRdd := outputPlan:WriteRdd
            columnFieldTypes := outputPlan:ColumnFieldTypes
            AppendSelectResult(writeRdd, columnFieldTypes, rowValues)
            outputPlan:WrittenRowCount++
            IF restoreArea > 0
                SqlWorkarea.SelectAreaFast(restoreArea)
            ENDIF
        ELSE
            outputPlan:PendingDynamicRows:Add(rowValues)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD PrepareSelectOutputPlan(selectCtx AS FoxSelectContext, resultTable AS STRING, ;
        writeAlias AS STRING, selfReplacing AS LOGIC, ;
        fieldList AS SqlFieldDefinition[], projections AS List<SqlSelectProjection>, aggregateMode AS LOGIC, ;
        expressionContext AS SqlExpressionEvaluationContext, ;
        orderNeedsRefresh := NULL AS LOGIC[]) AS SqlSelectOutputPlan
        VAR plan := SqlSelectOutputPlan{}
        plan:ResultTable := resultTable
        plan:WriteAlias := writeAlias
        plan:SelfReplacing := selfReplacing
        plan:FieldList := fieldList
        plan:Projections := projections
        LOCAL dynamicCount := 0 AS INT
        FOREACH VAR projection IN projections
            IF projection:NeedsDynamicType
                dynamicCount++
            ENDIF
        NEXT
        plan:UnresolvedDynamicCount := dynamicCount
        plan:HasDynamicProjections := dynamicCount > 0
        IF plan:HasDynamicProjections
            plan:PendingDynamicRows := List<USUAL[]>{}
        ENDIF
        plan:IsDistinct := selectCtx:IsDistinct
        IF plan:IsDistinct
            plan:DistinctValues := HashSet<USUAL[]>{SqlEqualityKeyComparer{}}
        ENDIF

        EvaluateTopSpecification(selectCtx, expressionContext, OUT plan:MaxRecords, OUT plan:TopPercent, OUT plan:TopPercentValue)

        plan:HasOrderBy := selectCtx:OrderByClause:Count > 0
        plan:OrderCodeBlocks := List<SqlExpressionPlan>{}
        plan:OrderNeedsSubqueryRefresh := orderNeedsRefresh
        plan:OrderProjectionIndices := INT[]{selectCtx:OrderByClause:Count}
        plan:OrderedRows := List<SqlSelectResultRow>{}
        IF plan:HasOrderBy .AND. !aggregateMode
            FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
                VAR orderItem := selectCtx:OrderByClause[orderIndex]
                VAR projIdx := ResolveOrderByProjectionIndex(orderItem:Expression, projections)
                plan:OrderProjectionIndices[orderIndex + 1] := projIdx
                IF projIdx > 0
                    plan:OrderCodeBlocks:Add(NULL)
                ELSE
                    plan:OrderCodeBlocks:Add(SqlExpressionExecutor.CompileValue( ;
                        orderItem:Expression, expressionContext))
                ENDIF
            NEXT
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD PrepareSelectWherePlan(selectCtx AS FoxSelectContext, ;
        expressionContext AS SqlExpressionEvaluationContext, ;
        childCorrelationScope AS SqlCorrelationScope) AS SqlSelectWherePlan
        VAR plan := SqlSelectWherePlan{}
        IF selectCtx:WhereClause == NULL
            RETURN plan
        ENDIF

        plan:HasWhereClause := TRUE
        plan:HasCorrelatedWhere := HasCorrelatedInSubquery(selectCtx:WhereClause, childCorrelationScope)
        LOCAL preparationMode := IIF(plan:HasCorrelatedWhere, ;
            SqlSubqueryPreparationMode.DeferCorrelated, ;
            SqlSubqueryPreparationMode.ExecuteImmediately) AS SqlSubqueryPreparationMode
        plan:NeedsPerRowSubqueryRefresh := PrepareSubqueryExpression(selectCtx:WhereClause, childCorrelationScope, ;
            preparationMode, expressionContext:SubqueryResults)
        plan:HasDecorrelatedSubquery := plan:HasCorrelatedWhere .AND. !plan:NeedsPerRowSubqueryRefresh
        plan:SafeForOuterBitmapPruning := IsSafeForOuterBitmapPruning(selectCtx:WhereClause, ;
            childCorrelationScope, expressionContext:SubqueryResults)

        VAR whereFacts := SqlExpressionAnalysis.Analyze(selectCtx:WhereClause)
        IF whereFacts:ContainsNullSensitiveOperation .OR. ;
           whereFacts:ContainsSubquery .OR. ;
           whereFacts:ContainsNegatedMembership .OR. ;
           expressionContext:NullExtendedTables != NULL
            plan:ThreeValueWhere := SqlExpressionExecutor.CompilePredicate( ;
                selectCtx:WhereClause, expressionContext)
        ELSE
            plan:WhereClause := selectCtx:WhereClause:ToResolvedString(expressionContext:TableAliases)
            plan:WhereCodeBlock := MCompile(plan:WhereClause)
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD MaterializeSelectRows(state AS SqlSelectExecutionState) AS VOID
        // Hoist hot-path references to locals once outside the candidate scan loop.
        LOCAL selectCtx := state:SelectContext AS FoxSelectContext
        LOCAL tableNames := state:TableNames AS IList<STRING>
        LOCAL outerJoinState := state:OuterJoinState AS SqlOuterJoinRuntimeState
        LOCAL childCorrelationScope := state:ChildCorrelationScope AS SqlCorrelationScope
        LOCAL subqueryResults := state:SubqueryResults AS SqlSubqueryResultStore
        LOCAL wherePlan := state:WherePlan AS SqlSelectWherePlan
        LOCAL outputPlan := state:OutputPlan AS SqlSelectOutputPlan
        LOCAL writeRdd := outputPlan:WriteRdd AS IRdd
        LOCAL columnFieldTypes := outputPlan:ColumnFieldTypes AS STRING[]
        LOCAL projections := outputPlan:Projections AS List<SqlSelectProjection>
        LOCAL whereCodeBlock := wherePlan:WhereCodeBlock AS CODEBLOCK
        LOCAL hasWhereClause := wherePlan:HasWhereClause .AND. !state:AccessPlan:PredicateBitmapIsExact .AND. ;
            state:AccessPlan:CandidateStrategy != SqlSelectCandidateStrategy.IndexedOr AS LOGIC
        LOCAL needsWhereSubqueryRefresh := wherePlan:NeedsPerRowSubqueryRefresh AS LOGIC
        LOCAL threeValueWhere := wherePlan:ThreeValueWhere AS SqlExpressionPlan
        LOCAL onPredicates := state:JoinPlan:OnPredicates AS List<SqlExpressionPlan>
        LOCAL onNeedsRefresh := state:JoinPlan:OnNeedsSubqueryRefresh AS List<LOGIC>
        LOCAL onExpressions := state:JoinPlan:OnExpressions AS List<SqlExpressionContext>
        LOCAL hasOuterJoinRows := state:OuterJoinState != NULL .AND. state:OuterJoinState:OuterJoinRows != NULL AS LOGIC
        LOCAL checkJoinOn := !hasOuterJoinRows .AND. onPredicates:Count > 0 AS LOGIC
        LOCAL predicateBitmap := state:AccessPlan:PredicateBitmap AS RecordBitmap
        LOCAL useSingleTableBitmap := predicateBitmap != NULL .AND. tableNames:Count == 1 AS LOGIC
        LOCAL isDistinct := outputPlan:IsDistinct AS LOGIC
        LOCAL distinctValues := outputPlan:DistinctValues AS HashSet<USUAL[]>
        LOCAL maxRecords := outputPlan:MaxRecords AS LONG
        LOCAL hasOrderBy := outputPlan:HasOrderBy AS LOGIC
        LOCAL bufferRows := hasOrderBy .OR. outputPlan:TopPercent AS LOGIC
        LOCAL orderCodeBlocks := outputPlan:OrderCodeBlocks AS List<SqlExpressionPlan>
        LOCAL orderNeedsRefresh := outputPlan:OrderNeedsSubqueryRefresh AS LOGIC[]
        LOCAL orderProjectionIndices := outputPlan:OrderProjectionIndices AS INT[]
        LOCAL orderedRows := outputPlan:OrderedRows AS List<SqlSelectResultRow>
        LOCAL aggregationContext := state:AggregationContext AS SqlSelectAggregationContext
        LOCAL aggregateMode := state:AggregateMode AS LOGIC
        LOCAL hasRowHaving := state:HasRowHaving AS LOGIC
        LOCAL havingNeedsRefresh := state:HavingNeedsSubqueryRefresh AS LOGIC
        LOCAL havingCodeBlock := state:HavingCodeBlock AS SqlExpressionPlan
        LOCAL recordCount := 0 AS DWORD
        LOCAL rowSource := state:AccessPlan:RowSource AS ISqlSelectRowSource
        LOCAL primaryRdd := IIF(tableNames:Count >= 1, SqlWorkarea.TryGetRdd(tableNames[0]), NULL) AS IRdd
        LOCAL primarySourceArea := IIF(primaryRdd != NULL, primaryRdd:Area, 0) AS DWORD
        LOCAL continueProcessing := TRUE AS LOGIC
        LOCAL streamingValues := NULL AS USUAL[]

        DO WHILE continueProcessing .AND. rowSource:MoveNext()
            SqlWorkarea.SelectAreaFast(primarySourceArea)
            LOCAL includeRecord := TRUE AS LOGIC

            // Join predicates run before WHERE, matching row-combination semantics.
            IF checkJoinOn
                FOR LOCAL joinIndex := 0 AS INT TO onPredicates:Count - 1
                    IF onNeedsRefresh != NULL .AND. onNeedsRefresh[joinIndex]
                        PrepareSubqueryExpression(onExpressions[joinIndex], childCorrelationScope, ;
                            SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                    ENDIF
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
                IF needsWhereSubqueryRefresh
                    PrepareSubqueryExpression(selectCtx:WhereClause, childCorrelationScope, ;
                        SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                ENDIF
                IF threeValueWhere != NULL
                    IF useSingleTableBitmap
                        LOCAL currentRecNo := (LONG)primaryRdd:RecNo AS LONG
                        includeRecord := predicateBitmap:GetMatchState(currentRecNo) == RecordBitmap.RecordMatchState.Match .AND. ;
                            threeValueWhere:Evaluate() == SqlTriState.True
                    ELSE
                        includeRecord := threeValueWhere:Evaluate() == SqlTriState.True
                    ENDIF
                ELSEIF useSingleTableBitmap
                    LOCAL currentRecNo := (LONG)primaryRdd:RecNo AS LONG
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
                IF havingNeedsRefresh
                    PrepareSubqueryExpression(selectCtx:HavingClause, childCorrelationScope, ;
                        SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                ENDIF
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
                AccumulateSelectAggregationRow(aggregationContext, tableNames, outerJoinState)
                LOOP
            ENDIF

            LOCAL sourceValues AS USUAL[]
            IF !isDistinct .AND. !bufferRows .AND. writeRdd != NULL
                IF streamingValues == NULL
                    streamingValues := USUAL[]{projections:Count}
                ENDIF
                sourceValues := streamingValues
            ELSE
                sourceValues := USUAL[]{projections:Count}
            ENDIF
            FOR LOCAL i := 1 AS DWORD TO projections:Count
                VAR projection := projections[(INT)i - 1]
                IF projection:HasCorrelatedSubquery
                    PrepareSubqueryExpression(projection:Expression, ;
                        childCorrelationScope, SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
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

            IF bufferRows
                LOCAL sortValues := NULL AS USUAL[]
                IF hasOrderBy
                    sortValues := USUAL[]{orderCodeBlocks:Count}
                    FOR LOCAL i := 1 AS DWORD TO orderCodeBlocks:Count
                        VAR projIdx := orderProjectionIndices[(INT)i]
                        IF projIdx > 0
                            sortValues[i] := sourceValues[projIdx]
                        ELSE
                            IF orderNeedsRefresh != NULL .AND. orderNeedsRefresh[(INT)i]
                                PrepareSubqueryExpression(selectCtx:OrderByClause[(INT)i - 1]:Expression, ;
                                    childCorrelationScope, SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                            ENDIF
                            sortValues[i] := orderCodeBlocks[(INT)i - 1]:Value()
                        ENDIF
                    NEXT
                ENDIF
                orderedRows:Add(SqlSelectResultRow{sourceValues, sortValues, (LONG)recordCount})
            ELSEIF writeRdd != NULL
                AppendSelectResult(writeRdd, columnFieldTypes, sourceValues)
                outputPlan:WrittenRowCount++
            ELSE
                EmitStreamingSelectRow(outputPlan, sourceValues, primarySourceArea, REF writeRdd, REF columnFieldTypes)
            ENDIF

            recordCount++
            IF !bufferRows .AND. maxRecords > 0 .AND. recordCount >= maxRecords
                continueProcessing := FALSE
            ENDIF
        ENDDO

        IF aggregateMode
            VAR aggregateRows := ProjectSelectAggregationRows(aggregationContext, selectCtx, subqueryResults, outerJoinState, childCorrelationScope)
            FOREACH VAR aggregateRow IN aggregateRows
                IF isDistinct .AND. !distinctValues:Add(aggregateRow:Values)
                    LOOP
                ENDIF
                IF bufferRows
                    orderedRows:Add(aggregateRow)
                ELSEIF maxRecords <= 0 .OR. recordCount < maxRecords
                    IF writeRdd != NULL
                        AppendSelectResult(writeRdd, columnFieldTypes, aggregateRow:Values)
                        outputPlan:WrittenRowCount++
                    ELSE
                        EmitStreamingSelectRow(outputPlan, aggregateRow:Values, 0, REF writeRdd, REF columnFieldTypes)
                    ENDIF
                ENDIF
                recordCount++
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD FinalizeSelectExecution(state AS SqlSelectExecutionState) AS VOID
        VAR outputPlan := state:OutputPlan
        IF outputPlan:HasOrderBy .OR. outputPlan:TopPercent
            IF !outputPlan:CursorCreated
                FOREACH VAR row IN outputPlan:OrderedRows
                    IF TryResolveDynamicProjectionValues(outputPlan, row:Values)
                        EXIT
                    ENDIF
                NEXT
                CreateSelectOutputCursor(outputPlan)
            ENDIF
            IF outputPlan:HasOrderBy
                outputPlan:OrderedRows:Sort(SqlSelectResultRowComparer{state:SelectContext:OrderByClause})
            ENDIF
            LOCAL totalRows := outputPlan:OrderedRows:Count AS LONG
            LOCAL rowsToWrite := totalRows AS LONG
            IF outputPlan:TopPercent
                rowsToWrite := (LONG)Math.Ceiling(totalRows * outputPlan:TopPercentValue / 100.0)
                rowsToWrite := Math.Min(totalRows, Math.Max(0, rowsToWrite))
            ELSEIF outputPlan:MaxRecords > 0
                rowsToWrite := Math.Min(totalRows, outputPlan:MaxRecords)
            ENDIF
            // VFP 9 TOP with ORDER BY includes all rows tying with the Nth sort key.
            IF outputPlan:HasOrderBy .AND. (outputPlan:MaxRecords > 0 .OR. outputPlan:TopPercent) .AND. ;
               rowsToWrite > 0 .AND. rowsToWrite < totalRows
                VAR boundaryRow := outputPlan:OrderedRows[(INT)rowsToWrite - 1]
                DO WHILE rowsToWrite < totalRows .AND. ;
                         SqlSelectResultRowComparer.AreSortKeysEqual(boundaryRow, outputPlan:OrderedRows[(INT)rowsToWrite])
                    rowsToWrite++
                ENDDO
            ENDIF
            FOR LOCAL rowIndex := 0 AS LONG UPTO rowsToWrite - 1
                AppendSelectResult(outputPlan:WriteRdd, outputPlan:ColumnFieldTypes, outputPlan:OrderedRows[(INT)rowIndex]:Values)
                outputPlan:WrittenRowCount++
            NEXT
        ELSEIF !outputPlan:CursorCreated
            FlushPendingDynamicRows(outputPlan)
        ENDIF

        state:SourceSet:CloseNewlyOpenedSources()
        state:SourceWorkAreaScope?:Dispose()

        IF outputPlan:SelfReplacing
            RuntimeState.Workareas:CloseArea(outputPlan:WriteRdd:Area)
            VAR existingTargetRdd := SqlWorkarea.TryGetRdd(outputPlan:ResultTable)
            IF existingTargetRdd != NULL
                RuntimeState.Workareas:CloseArea(existingTargetRdd:Area)
            ENDIF
            IF outputPlan:ExistingResultArea > 0
                SqlWorkarea.SelectAreaFast(outputPlan:ExistingResultArea)
            ENDIF
            IF !DbUseArea(outputPlan:ExistingResultArea == 0, "DBFVFP", outputPlan:TempPath, ;
                          outputPlan:ResultTable, TRUE, FALSE)
                THROW Error{"Could not reopen self-replaced SELECT cursor: " + outputPlan:ResultTable}
            ENDIF
        ENDIF

        // Set the result table as the current work area, positioned at record 1.
        VAR resultRdd := SqlWorkarea.GetRddRequired(outputPlan:ResultTable, "SELECT result cursor")
        ApplyCursorFieldNames(resultRdd, outputPlan:FieldList)
        SqlWorkarea.SelectAreaFast(resultRdd:Area)
        resultRdd:GoTop()
        SetSqlTally(outputPlan:WrittenRowCount)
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

    INTERNAL STATIC METHOD BuildColumnFieldTypes(fieldList AS SqlFieldDefinition[]) AS STRING[]
        LOCAL count := fieldList:Length AS INT
        VAR types := STRING[]{count}
        FOR LOCAL i := 1 AS INT TO count
            types[i] := fieldList[i]:TypeCode
        NEXT
        RETURN types

    INTERNAL STATIC METHOD AppendSelectResult(resultRdd AS IRdd, columnFieldTypes AS STRING[], sourceValues AS USUAL[]) AS VOID
        SqlWorkarea.AppendChecked(resultRdd, TRUE)
        FOR LOCAL i := 1 AS INT TO sourceValues:Length
            // Explicitly set the null bit; append defaults vary by field type and RDD.
            VAR val := sourceValues[i]
            IF IsNil(val) .OR. val:IsNull
                SqlWorkarea.PutValueChecked(resultRdd, i, NULL)
            ELSEIF columnFieldTypes[i] == "C" .OR. columnFieldTypes[i] == "V" .OR. columnFieldTypes[i] == "M"
                SqlWorkarea.PutValueChecked(resultRdd, i, val:ToString())
            ELSEIF columnFieldTypes[i] == "Y" .AND. UsualType(val) != __UsualType.Currency .AND. val:IsNumeric
                SqlWorkarea.PutValueChecked(resultRdd, i, (CURRENCY)System.Convert.ToDecimal(val:Value, ;
                    System.Globalization.CultureInfo.InvariantCulture))
            ELSEIF columnFieldTypes[i] == "T" .AND. UsualType(val) == __UsualType.Date
                VAR d := (DATE)val
                SqlWorkarea.PutValueChecked(resultRdd, i, IIF(d:IsEmpty, System.DateTime.MinValue, (System.DateTime)d))
            ELSEIF columnFieldTypes[i] == "N" .AND. UsualType(val) == __UsualType.String .AND. ;
                   Double.TryParse(val:ToString():Trim(), System.Globalization.NumberStyles.Float, ;
                       System.Globalization.CultureInfo.InvariantCulture, OUT VAR numericValue)
                SqlWorkarea.PutValueChecked(resultRdd, i, numericValue)
            ELSE
                SqlWorkarea.PutValueChecked(resultRdd, i, (OBJECT)val)
            ENDIF
        NEXT
        RETURN

    STATIC METHOD AppendSelectResult(resultTable AS STRING, fieldList AS ARRAY, sourceValues AS USUAL[]) AS VOID
        VAR resultRdd := SqlWorkarea.GetRddRequired(resultTable, "SELECT result cursor")
        AppendSelectResult(resultRdd, BuildColumnFieldTypes(ReadLegacySchema(fieldList)), sourceValues)
        RETURN

    STATIC METHOD CopySelectCursorToArray(cursorName AS STRING, arrayName AS STRING) AS VOID
        VAR cursorRdd := SqlWorkarea.GetRddRequired(cursorName, "SELECT INTO ARRAY cursor")

        LOCAL rowCount := (LONG)cursorRdd:RecCount AS LONG
        LOCAL columnCount := (LONG)cursorRdd:FieldCount AS LONG
        LOCAL targetExists := XSharp.MemVar.TryGet(arrayName, OUT VAR currentValue) AS LOGIC

        IF targetExists .AND. !IsArray(currentValue)
            THROW Error{__VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, arrayName)}
        ENDIF

        SetSqlTally(rowCount)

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

        cursorRdd:GoTop()
        FOR LOCAL rowIndex := 1 AS LONG TO rowCount
            FOR LOCAL columnIndex := 1 AS LONG TO columnCount
                targetArray[rowIndex, columnIndex] := USUAL{cursorRdd:GetValue(columnIndex)}
            NEXT
            IF rowIndex < rowCount
                cursorRdd:Skip(1)
            ENDIF
        NEXT

        XSharp.MemVar.Put(arrayName, targetArray)
        RETURN

    PRIVATE STATIC METHOD ValidateSelectTableBuffering(query AS FoxSelectContext) AS VOID
        IF query == NULL .OR. query:SourceBufferingExpressions == NULL .OR. query:SourceBufferingExpressions:Count == 0
            RETURN
        ENDIF
        VAR emptyContext := SqlExpressionEvaluationContext{NULL}
        FOREACH VAR bufferingExpr IN query:SourceBufferingExpressions
            IF bufferingExpr == NULL
                LOOP
            ENDIF
            IF SqlExpressionAnalysis.Analyze(bufferingExpr):ContainsSubquery
                THROW Error{"WITH (BUFFERING = ...) expression cannot contain subqueries"}
            ENDIF
            VAR aggregates := List<SqlAggregateExpressionContext>{}
            CollectAggregates(bufferingExpr, aggregates)
            IF aggregates:Count > 0
                THROW Error{"WITH (BUFFERING = ...) expression cannot contain aggregate functions"}
            ENDIF
            VAR plan := SqlExpressionExecutor.CompileValue(bufferingExpr, emptyContext)
            VAR value := plan:Value()
            IF IsNil(value) .OR. value:IsNull .OR. UsualType(value) != __UsualType.Logic
                THROW Error{"WITH (BUFFERING = ...) requires a logical expression"}
            ENDIF
            IF (LOGIC)value
                THROW Error{"WITH (BUFFERING = .T.) is not supported because table and row buffering are not implemented"}
            ENDIF
        NEXT
        RETURN

    PRIVATE STATIC METHOD ResolveSelectTargetDatabase(databaseSpec AS STRING, openedDatabase OUT LOGIC) AS XSharp.RDD.DbcDatabase
        openedDatabase := FALSE
        LOCAL trimmed := AllTrim(databaseSpec) AS STRING
        IF String.IsNullOrEmpty(trimmed)
            THROW Error{"INTO TABLE DATABASE requires a database name"}
        ENDIF
        LOCAL dbAlias := Path.GetFileNameWithoutExtension(trimmed) AS STRING
        LOCAL dbPath := SqlTableFiles.ResolveDatabasePath(trimmed) AS STRING
        LOCAL targetDbc := XSharp.RDD.DbcManager.FindDatabaseByName(dbAlias) AS XSharp.RDD.DbcDatabase
        IF targetDbc == NULL_OBJECT
            targetDbc := XSharp.RDD.DbcManager.FindDatabase(dbPath)
        ENDIF
        IF targetDbc == NULL_OBJECT
            IF !File.Exists(dbPath)
                THROW Error{"Database not found: " + databaseSpec}
            ENDIF
            IF !XSharp.RDD.DbcManager.Open(dbPath, TRUE, FALSE, FALSE)
                THROW Error{"Could not open database: " + databaseSpec}
            ENDIF
            openedDatabase := TRUE
            targetDbc := XSharp.RDD.DbcManager.FindDatabase(dbPath)
            IF targetDbc == NULL_OBJECT
                targetDbc := XSharp.RDD.DbcManager.FindDatabaseByName(dbAlias)
            ENDIF
            IF targetDbc == NULL_OBJECT
                THROW Error{"Could not locate opened database: " + databaseSpec}
            ENDIF
        ENDIF
        RETURN targetDbc

    STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, targetTable AS STRING) AS VOID
        VAR ctx := FoxSelectContext{}
        ctx:TargetTable := targetTable
        CopySelectCursorToTable(cursorName, ctx, NULL)
        RETURN

    STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, selectCtx AS FoxSelectContext, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        LOCAL tablePath := Path.GetFullPath(SqlTableFiles.ResolveTablePath(selectCtx:TargetTable)) AS STRING
        LOCAL hasTargetDatabase := !String.IsNullOrEmpty(selectCtx:TargetDatabase) AS LOGIC
        LOCAL targetDbc := NULL_OBJECT AS XSharp.RDD.DbcDatabase
        LOCAL openedTargetDbc := FALSE AS LOGIC
        LOCAL previousDbc := XSharp.RDD.DbcManager.ActiveDatabase AS XSharp.RDD.DbcDatabase
        LOCAL switchedDbc := FALSE AS LOGIC
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL swap := NULL AS SqlTableFileSwap
        LOCAL stageAlias := "" AS STRING
        LOCAL targetOpening := FALSE AS LOGIC
        LOCAL alternatePath := "" AS STRING
        VAR closedAreas := List<Tuple<DWORD,STRING,STRING,DWORD,LOGIC,LOGIC,STRING>>{}
        LOCAL succeeded := FALSE AS LOGIC
        LOCAL longTableName := Path.GetFileNameWithoutExtension(tablePath) AS STRING
        LOCAL openAlias := longTableName AS STRING

        TRY
            IF hasTargetDatabase
                targetDbc := ResolveSelectTargetDatabase(selectCtx:TargetDatabase, OUT openedTargetDbc)
                IF !String.IsNullOrEmpty(selectCtx:TargetTableLongName)
                    longTableName := AllTrim(selectCtx:TargetTableLongName)
                    openAlias := longTableName
                ENDIF
            ENDIF

            LOCAL existingDbcTable := IIF(targetDbc != NULL_OBJECT, targetDbc:FindTable(longTableName), NULL_OBJECT) AS XSharp.RDD.DbcTable
            IF SetSafety()
                IF File.Exists(tablePath)
                    THROW Error{"File exists: " + tablePath}
                ENDIF
                IF existingDbcTable != NULL_OBJECT
                    THROW Error{"Table '" + longTableName + "' already exists in database " + targetDbc:Name}
                ENDIF
            ENDIF

            IF existingDbcTable != NULL_OBJECT
                VAR registeredPath := Path.GetFullPath(SqlTableFiles.ResolveDbcTablePath(targetDbc, existingDbcTable, longTableName))
                IF !String.Equals(registeredPath, Path.GetFullPath(tablePath), StringComparison.OrdinalIgnoreCase)
                    alternatePath := registeredPath
                ENDIF
            ENDIF
            IF targetDbc != NULL_OBJECT
                FOREACH VAR registered IN targetDbc:Tables
                    IF registered != existingDbcTable
                        VAR registeredPath := SqlTableFiles.ResolveDbcTablePath(targetDbc, registered, registered:ObjectName)
                        IF String.Equals(Path.GetFullPath(registeredPath), Path.GetFullPath(tablePath), StringComparison.OrdinalIgnoreCase)
                            THROW Error{"SELECT destination belongs to another database table: " + registered:ObjectName}
                        ENDIF
                    ENDIF
                NEXT
            ENDIF

            VAR cursorRdd := SqlWorkarea.GetRddRequired(cursorName, "SELECT INTO TABLE cursor")
            SqlWorkarea.SelectAreaFast(cursorRdd:Area)
            VAR fieldList := ReadSqlSchema(cursorRdd)
            LOCAL rowCount := (LONG)cursorRdd:RecCount AS LONG
            LOCAL colCount := fieldList:Length AS INT

            LOCAL longFieldNames := NULL AS List<STRING>
            IF targetDbc != NULL_OBJECT
                IF resolvedLongFieldNames != NULL .AND. resolvedLongFieldNames:Count == colCount
                    longFieldNames := resolvedLongFieldNames
                ELSE
                    longFieldNames := List<STRING>{colCount}
                    FOR LOCAL columnIndex := 1 AS INT TO colCount
                        VAR fieldInfo := cursorRdd:GetField(columnIndex)
                        LOCAL longFieldName := IIF(fieldInfo != NULL .AND. !String.IsNullOrEmpty(fieldInfo:Alias), ;
                            fieldInfo:Alias, cursorRdd:FieldName(columnIndex)) AS STRING
                        longFieldNames:Add(longFieldName)
                    NEXT
                ENDIF
            ENDIF

            VAR token := SqlTemporaryNames.NewToken()
            swap := SqlTableFileSwap{tablePath, ".FPT", token, "_SQLSEL"}
            stageAlias := SqlTemporaryNames.NewAliasWithToken("SQLSEL", token)
            IF !DbCreate(swap:NewFile, ToLegacySchema(fieldList), "DBFVFP", TRUE, stageAlias)
                THROW Error{"Could not stage SELECT INTO TABLE target: " + tablePath}
            ENDIF

            VAR targetRdd := SqlWorkarea.GetRddRequired(stageAlias, "SELECT INTO TABLE stage")
            VAR columnTypes := BuildColumnFieldTypes(fieldList)
            LOCAL rowValues := USUAL[]{colCount} AS USUAL[]
            cursorRdd:GoTop()
            FOR LOCAL rowIndex := 1 AS LONG TO rowCount
                FOR LOCAL columnIndex := 1 AS INT TO colCount
                    rowValues[columnIndex] := USUAL{cursorRdd:GetValue(columnIndex)}
                NEXT
                AppendSelectResult(targetRdd, columnTypes, rowValues)
                IF rowIndex < rowCount
                    cursorRdd:Skip(1)
                ENDIF
            NEXT

            IF !targetRdd:Flush()
                THROW Error{"Could not flush SELECT INTO TABLE stage: " + tablePath}
            ENDIF
            IF !RuntimeState.Workareas:CloseArea(targetRdd:Area)
                THROW Error{"Could not close the staged SELECT destination"}
            ENDIF
            FOR LOCAL area := 1u AS DWORD TO Workareas.MaxWorkareas
                VAR rdd := RuntimeState.Workareas:GetRDD(area)
                IF rdd == NULL
                    LOOP
                ENDIF
                VAR path := (STRING)rdd:Info(DBI_FULLPATH, NULL)
                IF !String.Equals(rdd:Alias, openAlias, StringComparison.OrdinalIgnoreCase) .AND. ;
                    !String.Equals(path, tablePath, StringComparison.OrdinalIgnoreCase) .AND. ;
                    (String.IsNullOrEmpty(alternatePath) .OR. !String.Equals(path, alternatePath, StringComparison.OrdinalIgnoreCase))
                    LOOP
                ENDIF
                closedAreas:Add(Tuple.Create(area, rdd:Alias, path, rdd:RecNo, rdd:Shared, (LOGIC)rdd:Info(DBI_READONLY, NULL), rdd:Driver))
                IF !RuntimeState.Workareas:CloseArea(area)
                    THROW Error{"Could not close a SELECT destination work area: " + rdd:Alias}
                ENDIF
            NEXT
            swap:InstallStagedFiles()
            targetOpening := TRUE
            IF targetDbc != NULL_OBJECT
                XSharp.RDD.DbcManager.Activate(targetDbc)
                switchedDbc := TRUE
                XSharp.RDD.DbcManager.ReplaceTableRegistration(targetDbc, existingDbcTable, tablePath, longTableName, longFieldNames, ;
                    { => OpenSelectTableDestination(tablePath, openAlias, alternatePath) })
            ELSE
                OpenSelectTableDestination(tablePath, openAlias, "")
            ENDIF
            swap:CommitBackups()
            SetSqlTally(rowCount)
            succeeded := TRUE
        CATCH failure AS Exception
            TRY
                IF targetOpening
                    VAR failedRdd := SqlWorkarea.TryGetRdd(openAlias)
                    IF failedRdd != NULL
                        RuntimeState.Workareas:CloseArea(failedRdd:Area)
                    ENDIF
                ENDIF
                swap?:Rollback()
                FOREACH VAR closed IN closedAreas
                    SqlWorkarea.SelectAreaFast(closed:Item1)
                    IF !DbUseArea(FALSE, closed:Item7, closed:Item3, closed:Item2, closed:Item5, closed:Item6)
                        THROW Error{"Could not restore SELECT destination work area: " + closed:Item2}
                    ENDIF
                    SqlWorkarea.GetRddRequired(closed:Item2, "restored SELECT destination"):GoTo(closed:Item4)
                NEXT
            CATCH recovery AS Exception
                THROW AggregateException{"SELECT INTO TABLE recovery failed", failure, recovery}
            FINALLY
                areaScope:Restore()
                IF openedTargetDbc .AND. targetDbc != NULL_OBJECT
                    XSharp.RDD.DbcManager.Close(targetDbc:Name)
                ENDIF
            END TRY
            THROW
        FINALLY
            IF swap != NULL
                SqlTableFiles.CloseAndDeleteCursor(stageAlias, swap:NewFile)
            ENDIF
            IF switchedDbc
                IF !succeeded .OR. previousDbc != NULL_OBJECT .OR. !openedTargetDbc
                    XSharp.RDD.DbcManager.Activate(previousDbc)
                ENDIF
            ELSEIF succeeded .AND. openedTargetDbc .AND. previousDbc == NULL_OBJECT
                XSharp.RDD.DbcManager.Activate(targetDbc)
            ENDIF
        END TRY
        RETURN

    PRIVATE STATIC METHOD OpenSelectTableDestination(tablePath AS STRING, openAlias AS STRING, alternatePath AS STRING) AS VOID
        IF !DbUseArea(TRUE, "DBFVFP", tablePath, openAlias, TRUE, FALSE)
            THROW Error{"Could not reopen SELECT INTO TABLE target: " + openAlias}
        ENDIF
        VAR result := SqlWorkarea.GetRddRequired(openAlias, "SELECT INTO TABLE destination")
        IF !result:GoTop()
            THROW Error{"Could not position SELECT INTO TABLE target: " + openAlias}
        ENDIF
        IF !String.IsNullOrEmpty(alternatePath) .AND. File.Exists(alternatePath)
            VAR alternateAlias := SqlTemporaryNames.NewAlias("SQLOLD")
            VAR scope := SqlWorkAreaScope.Capture()
            TRY
                IF !DbUseArea(TRUE, "DBFVFP", alternatePath, alternateAlias, FALSE, FALSE)
                    THROW Error{"Could not detach the previous SELECT destination: " + alternatePath}
                ENDIF
                VAR alternate := SqlWorkarea.GetRddRequired(alternateAlias, "previous SELECT destination")
                IF !(alternate IS IVfpLinked VAR linked)
                    THROW Error{"Could not detach the previous SELECT destination: " + alternatePath}
                ENDIF
                VAR previousLink := linked:DbcName
                TRY
                    linked:WriteBacklink("")
                    IF !alternate:Flush()
                        THROW Error{"Could not flush the previous SELECT destination: " + alternatePath}
                    ENDIF
                CATCH
                    linked:WriteBacklink(previousLink)
                    alternate:Flush()
                    THROW
                END TRY
            FINALLY
                DbCloseArea(alternateAlias)
                scope:Restore()
            END TRY
        ENDIF
        RETURN

END CLASS

END NAMESPACE
