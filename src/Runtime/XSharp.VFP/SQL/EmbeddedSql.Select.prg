//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using XSharp.Data
using XSharp.Data.Query
using XSharp.Parsers
using XSharp.Internal
using XSharp.RDD
using XSharp.RDD.Support
using XSharp.RDD.Enums
using System.Collections.Generic
using System.IO
using System.Linq
using System.Text
using System.Text.RegularExpressions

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
            VAR difference := left:SortValues[i+1]:CompareTo(right:SortValues[i+1])
            IF difference != 0
                RETURN IIF(_orderBy[i]:Descending, -difference, difference)
            ENDIF
        NEXT
        RETURN left:Sequence:CompareTo(right:Sequence)
END CLASS

/// Prepared WHERE execution state for a single SELECT. Correlated predicate
/// source and code are copied into execution locals so they can be rebuilt per row.
INTERNAL CLASS SqlSelectWherePlan
    INTERNAL HasWhereClause AS LOGIC
    INTERNAL HasCorrelatedWhere AS LOGIC
    INTERNAL WhereClause AS STRING
    INTERNAL WhereCodeBlock AS CODEBLOCK
    INTERNAL ThreeValueWhere AS SqlExpressionPlan
    INTERNAL CorrelatedInPlan AS SqlCorrelatedInPlan
END CLASS

/// State shared by SELECT row materialization and result finalization. The
/// materialization method copies hot-path values to locals before scanning.
INTERNAL CLASS SqlSelectExecutionState
    INTERNAL SelectContext AS FoxSelectContext
    INTERNAL SourceSet AS SqlSelectSourceSet
    INTERNAL TableNames AS ARRAY
    INTERNAL ScalarMemos AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL FieldList AS ARRAY
    INTERNAL Projections AS List<SqlSelectProjection>
    INTERNAL ResultTable AS STRING
    INTERNAL WhereClause AS STRING
    INTERNAL WhereCodeBlock AS CODEBLOCK
    INTERNAL HasWhereClause AS LOGIC
    INTERNAL HasCorrelatedWhere AS LOGIC
    INTERNAL ThreeValueWhere AS SqlExpressionPlan
    INTERNAL CorrelatedInPlan AS SqlCorrelatedInPlan
    INTERNAL JoinPlan AS SqlSelectJoinPlan
    INTERNAL AccessPlan AS SqlSelectAccessPlan
    INTERNAL IsDistinct AS LOGIC
    INTERNAL DistinctValues AS HashSet<USUAL[]>
    INTERNAL MaxRecords AS LONG
    INTERNAL HasOrderBy AS LOGIC
    INTERNAL AggregationContext AS SqlSelectAggregationContext
    INTERNAL AggregateMode AS LOGIC
    INTERNAL HasRowHaving AS LOGIC
    INTERNAL HavingCodeBlock AS SqlExpressionPlan
    INTERNAL OrderCodeBlocks AS List<SqlExpressionPlan>
    INTERNAL OrderedRows AS List<SqlSelectResultRow>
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
        IF plan:FallbackReason == SqlSelectAccessFallbackReason.OptimizationsDisabled
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackOptimizationsDisabled)
        ELSEIF plan:FallbackReason == SqlSelectAccessFallbackReason.NoPredicate
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackNoPredicate)
        ELSEIF plan:FallbackReason == SqlSelectAccessFallbackReason.CorrelatedPredicate
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackCorrelatedPredicate)
        ELSEIF plan:FallbackReason == SqlSelectAccessFallbackReason.VolatilePredicate
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackVolatilePredicate)
        ELSEIF plan:FallbackReason == SqlSelectAccessFallbackReason.AlternativePlan
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackAlternativePlan)
        ELSEIF plan:FallbackReason == SqlSelectAccessFallbackReason.NoSelectiveCandidates
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackNoSelectiveCandidates)
        ENDIF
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
        FOR LOCAL i := 1 AS INT TO left:Length
            IF left[i]:IsNull .OR. right[i]:IsNull
                IF left[i]:IsNull != right[i]:IsNull
                    RETURN FALSE
                ENDIF
            ELSEIF UsualType(left[i]) == __UsualType.String .AND. UsualType(right[i]) == __UsualType.String
                IF !String.Equals(left[i]:ToString(), right[i]:ToString(), StringComparison.Ordinal)
                    RETURN FALSE
                ENDIF
            ELSEIF !EqualityComparer<USUAL>.Default:Equals(left[i], right[i])
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PUBLIC METHOD GetHashCode(values AS USUAL[]) AS INT
        IF values == NULL
            RETURN 0
        ENDIF
        LOCAL hash := 17 AS LONG
        FOR LOCAL i := 1 AS INT TO values:Length
            LOCAL componentHash AS INT
            IF values[i]:IsNull
                componentHash := 0
            ELSEIF UsualType(values[i]) == __UsualType.String
                componentHash := StringComparer.Ordinal:GetHashCode(values[i]:ToString())
            ELSEIF values[i]:IsNumeric
                // Numeric USUAL values can compare equal across CLR numeric
                // types (for example LONG and FLOAT), so hash their common
                // numeric value rather than the backing type's hash code.
                componentHash := Convert.ToDouble(values[i]:Value):GetHashCode()
            ELSE
                componentHash := EqualityComparer<USUAL>.Default:GetHashCode(values[i])
            ENDIF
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

INTERNAL CLASS SqlDerivedTableExecution
    INTERNAL SourceIndex AS INT
    INTERNAL Alias AS STRING
    INTERNAL CursorName AS STRING
    INTERNAL OriginalTableName AS STRING
    INTERNAL OriginalAliasTarget AS STRING
    INTERNAL OriginalJoinTableName AS STRING
END CLASS


PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD SqlOptimizationsEnabled() AS LOGIC
        RETURN EmbeddedSqlRuntimeOptions.OptimizationsEnabled()

    STATIC METHOD ParseSqlSelect(sCommand as STRING) AS FoxSelectContext
        LOCAL selectCtx := ParseSqlSelectDefinition(sCommand) AS FoxSelectContext
        ExpandDatabaseViews(selectCtx, HashSet<STRING>{StringComparer.OrdinalIgnoreCase})
        RETURN selectCtx

    PRIVATE STATIC METHOD ParseSqlSelectDefinition(sCommand AS STRING) AS FoxSelectContext
        VAR lexer := XSqlLexer{sCommand}
        VAR tokens := lexer:AllTokens()
        var parser := SQLParser{XTokenList{tokens}}
        var selectCtx := FoxSelectContext{}
        IF ! parser:ParseSelectStatement(out selectCtx)
            THROW Error{"Syntax error in SELECT command: "+parser:Error+CRLF+sCommand}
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

    // Prepare the subset of SQL predicates currently supported by DELETE.
    // Keeping subquery execution and membership pruning here reuses SELECT's
    // semantics and optimizer rather than adding a second IN implementation.
    STATIC METHOD ExecuteSelect(selectCtx AS FoxSelectContext) AS VOID
        LOCAL savedArea := VoDbGetSelect() AS DWORD
        LOCAL target := IIF(String.IsNullOrEmpty(selectCtx:TargetCursor), "QUERYRESULT", AllTrim(selectCtx:TargetCursor)) AS STRING
        LOCAL targetAlreadyOpen := Used(target) AS LOGIC
        LOCAL derivedExecutions := List<SqlDerivedTableExecution>{} AS List<SqlDerivedTableExecution>
        TRY
            ValidateSelectSubqueries(selectCtx)
            IF selectCtx:DerivedTables:Count > 0
                IF selectCtx:TableList:Count != selectCtx:Joins:Count + 1
                    THROW Error{"Derived tables require a valid ordered FROM source list"}
                ENDIF
                FOR LOCAL tableIndex := 0 AS INT TO selectCtx:TableList:Count - 1
                    VAR sourceAlias := (STRING)selectCtx:TableList[tableIndex]
                    IF selectCtx:DerivedTables:TryGetValue(sourceAlias, OUT VAR derivedQuery)
                        VAR execution := SqlDerivedTableExecution{}
                        execution:SourceIndex := tableIndex
                        execution:Alias := sourceAlias
                        execution:CursorName := SqlTemporaryNames.NewAlias("DT")
                        execution:OriginalTableName := sourceAlias
                        execution:OriginalAliasTarget := selectCtx:TableAliases[sourceAlias]
                        IF tableIndex > 0 .AND. !selectCtx:HasNestedJoinGroups
                            execution:OriginalJoinTableName := selectCtx:Joins[tableIndex - 1]:TableName
                        ENDIF
                        derivedExecutions:Add(execution)

                        VAR previousDerivedTarget := derivedQuery:TargetCursor
                        TRY
                            derivedQuery:TargetCursor := execution:CursorName
                            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.DerivedTableExecutions)
                            ExecuteSelect(derivedQuery)
                        FINALLY
                            derivedQuery:TargetCursor := previousDerivedTarget
                        END TRY
                        IF !Used(execution:CursorName)
                            THROW Error{"Derived table subquery did not produce a result cursor"}
                        ENDIF
                        selectCtx:TableList[tableIndex] := execution:CursorName
                        selectCtx:TableAliases[sourceAlias] := execution:CursorName
                        IF tableIndex > 0 .AND. !selectCtx:HasNestedJoinGroups
                            selectCtx:Joins[tableIndex - 1]:TableName := execution:CursorName
                        ENDIF
                    ENDIF
                NEXT
                IF derivedExecutions:Count != selectCtx:DerivedTables:Count
                    THROW Error{"A derived table alias was not found in the FROM source list"}
                ENDIF
            ENDIF
            ValidateSelectSubqueries(selectCtx)
            ExecuteSelectCore(selectCtx)
        CATCH
            IF !targetAlreadyOpen .AND. Used(target)
                (target)->DbCloseArea()
            ENDIF
            IF savedArea > 0
                DbSelectArea(savedArea)
            ENDIF
            THROW
        FINALLY
            FOR LOCAL executionIndex := derivedExecutions:Count - 1 AS INT DOWNTO 0
                VAR execution := derivedExecutions[executionIndex]
                selectCtx:TableList[execution:SourceIndex] := execution:OriginalTableName
                selectCtx:TableAliases[execution:Alias] := execution:OriginalAliasTarget
                IF execution:SourceIndex > 0 .AND. !selectCtx:HasNestedJoinGroups
                    selectCtx:Joins[execution:SourceIndex - 1]:TableName := execution:OriginalJoinTableName
                ENDIF
                IF Used(execution:CursorName)
                    (execution:CursorName)->DbCloseArea()
                ENDIF
            NEXT
        END TRY
        RETURN

    PRIVATE STATIC METHOD ExecuteSelectCore(selectCtx as FoxSelectContext) AS VOID
        // Implementation of SELECT execution
        // This will handle opening tables, selecting records, and returning results

        ValidateSelectSubqueries(selectCtx)

        IF selectCtx:UnionBranches != NULL .AND. selectCtx:UnionBranches:Count > 0
            ExecuteUnionSelect(selectCtx)
            RETURN
        ENDIF

        LOCAL hasLeftOuterJoin := FALSE AS LOGIC
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Left .OR. ;
               joinContext:Kind == FoxSelectJoinKind.Right .OR. ;
               joinContext:Kind == FoxSelectJoinKind.Full
                hasLeftOuterJoin := TRUE
                EXIT
            ENDIF
        NEXT

        LOCAL hasFlatHashJoin AS LOGIC
        hasFlatHashJoin := HasPotentialFlatHashJoin(selectCtx)
        IF (hasLeftOuterJoin .OR. selectCtx:HasNestedJoinGroups .OR. hasFlatHashJoin) .AND. ;
           selectCtx:OuterJoinRows == NULL
            IF EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled()
                selectCtx:WorkAreaRecordSnapshot := CaptureWorkAreaRecordNumbers(selectCtx)
            ELSE
                selectCtx:WorkAreaRecordSnapshot := NULL
            ENDIF
            ExecuteOuterJoinSelect(selectCtx)
            RETURN
        ENDIF

        // Validate that we have tables to query
        IF selectCtx:TableList:Count == 0
            THROW Error{"No tables specified in SELECT statement"}
        ENDIF

        // Remember whether the list contains a wildcard. Aggregate SELECTs
        // continue to reject wildcard projections below.
        LOCAL hasStarSelection AS LOGIC
        hasStarSelection := FALSE
        FOR LOCAL idx := 0 AS INT TO selectCtx:SelectList:Count - 1
            IF selectCtx:SelectList[idx] IS SqlWildcardExpressionContext
                hasStarSelection := TRUE
                EXIT
            ENDIF
        NEXT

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

        // Determine the result table name - use target cursor if specified
        VAR resultTable := "QUERYRESULT" // Default table name for SELECT results
        IF ! String.IsNullOrEmpty(AllTrim(selectCtx:TargetCursor))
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

        // Create the result table
        LOCAL tempPath AS STRING
        tempPath := SqlTemporaryNames.NewTemporaryPath("", ".dbf")

        TRY
        IF ! DbCreate(tempPath, fieldList, "DBFVFP", existingResultArea == 0, resultTable)
            THROW Error{"Could not create result table: " + resultTable}
        ENDIF

        LOCAL expressionEvaluationContext := SqlExpressionEvaluationContext{selectCtx:TableAliases, NULL, subqueryResults} AS SqlExpressionEvaluationContext
        VAR wherePlan := PrepareSelectWherePlan(selectCtx, tableNames, expressionEvaluationContext)
        LOCAL whereClause := wherePlan:WhereClause AS STRING
        LOCAL whereCodeBlock := wherePlan:WhereCodeBlock AS CODEBLOCK
        LOCAL hasWhereClause := wherePlan:HasWhereClause AS LOGIC
        LOCAL hasCorrelatedWhere := wherePlan:HasCorrelatedWhere AS LOGIC
        LOCAL threeValueWhere := wherePlan:ThreeValueWhere AS SqlExpressionPlan
        LOCAL correlatedInPlan := wherePlan:CorrelatedInPlan AS SqlCorrelatedInPlan

        VAR joinPlan := PrepareSelectJoinPlan(selectCtx, tableNames, expressionEvaluationContext)
        VAR accessPlan := PrepareSelectAccessPlan(selectCtx, tableNames, hasCorrelatedWhere, ;
            correlatedInPlan != NULL, joinPlan, hasLeftOuterJoin, subqueryResults)

        // Check if DISTINCT is specified
        LOCAL isDistinct AS LOGIC
        isDistinct := selectCtx:IsDistinct

        // If TOP is specified, limit the number of records
        LOCAL maxRecords AS LONG
        maxRecords := -1 // -1 means no limit
        IF ! String.IsNullOrEmpty(selectCtx:TopCount)
            IF Int32.TryParse(selectCtx:TopCount, OUT maxRecords) .AND. maxRecords <= 0
                maxRecords := 1 // At least one record if TOP is specified
            ENDIF
        ENDIF

        LOCAL distinctValues := NULL AS HashSet<USUAL[]>
        IF isDistinct
            distinctValues := HashSet<USUAL[]>{SqlEqualityKeyComparer{}}
        ENDIF

        LOCAL hasOrderBy := selectCtx:OrderByClause:Count > 0 AS LOGIC
        LOCAL aggregationContext := PrepareSelectAggregation(selectCtx, expressionEvaluationContext, ;
            hasStarSelection) AS SqlSelectAggregationContext
        LOCAL aggregateMode := aggregationContext != NULL AS LOGIC
        CompileProjectionEvaluators(projections, aggregateMode, expressionEvaluationContext)
        LOCAL havingCodeBlock := NULL AS SqlExpressionPlan
        LOCAL hasRowHaving := selectCtx:HavingClause != NULL .AND. !aggregateMode AS LOGIC
        IF hasRowHaving
            havingCodeBlock := SqlExpressionExecutor.CompileValue( ;
                selectCtx:HavingClause, expressionEvaluationContext)
        ENDIF
        LOCAL orderCodeBlocks := List<SqlExpressionPlan>{} AS List<SqlExpressionPlan>
        LOCAL orderedRows := List<SqlSelectResultRow>{} AS List<SqlSelectResultRow>
        IF hasOrderBy .AND. !aggregateMode
            FOREACH VAR orderItem IN selectCtx:OrderByClause
                VAR orderCodeBlock := SqlExpressionExecutor.CompileValue( ;
                    orderItem:Expression, expressionEvaluationContext)
                orderCodeBlocks:Add(orderCodeBlock)
            NEXT
        ENDIF

        VAR executionState := SqlSelectExecutionState{}
        executionState:SelectContext := selectCtx
        executionState:SourceSet := sourceSet
        executionState:TableNames := tableNames
        executionState:ScalarMemos := scalarMemos
        executionState:SubqueryResults := subqueryResults
        executionState:FieldList := fieldList
        executionState:Projections := projections
        executionState:ResultTable := resultTable
        executionState:WhereClause := whereClause
        executionState:WhereCodeBlock := whereCodeBlock
        executionState:HasWhereClause := hasWhereClause
        executionState:HasCorrelatedWhere := hasCorrelatedWhere
        executionState:ThreeValueWhere := threeValueWhere
        executionState:CorrelatedInPlan := correlatedInPlan
        executionState:JoinPlan := joinPlan
        executionState:AccessPlan := accessPlan
        executionState:IsDistinct := isDistinct
        executionState:DistinctValues := distinctValues
        executionState:MaxRecords := maxRecords
        executionState:HasOrderBy := hasOrderBy
        executionState:AggregationContext := aggregationContext
        executionState:AggregateMode := aggregateMode
        executionState:HasRowHaving := hasRowHaving
        executionState:HavingCodeBlock := havingCodeBlock
        executionState:OrderCodeBlocks := orderCodeBlocks
        executionState:OrderedRows := orderedRows

        MaterializeSelectRows(executionState)
        FinalizeSelectExecution(executionState)
        CATCH AS Exception
            // VFP closes an INTO CURSOR target when execution fails after
            // replacement has started. Also remove the partial result files.
            IF Used(resultTable)
                (resultTable)->DbCloseArea()
            ENDIF
            FOREACH VAR extension IN <STRING>{".DBF", ".FPT", ".CDX"}
                VAR resultFile := System.IO.Path.ChangeExtension(tempPath, extension)
                IF System.IO.File.Exists(resultFile)
                    System.IO.File.Delete(resultFile)
                ENDIF
            NEXT
            THROW
        END TRY

        RETURN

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
            LOCAL preparationMode := SqlSubqueryPreparationMode.ExecuteImmediately AS SqlSubqueryPreparationMode
            IF plan:HasCorrelatedWhere
                preparationMode := SqlSubqueryPreparationMode.DeferCorrelated
            ENDIF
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
            // The semi-join plan evaluates the root predicate directly and
            // does not need a generated INLIST expression.
            plan:WhereClause := ""
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD MaterializeSelectRows(state AS SqlSelectExecutionState) AS VOID
        // Copy state to locals once; the candidate loop stays free of execution
        // state property lookups and per-row helper dispatch.
        LOCAL selectCtx := state:SelectContext AS FoxSelectContext
        LOCAL tableNames := state:TableNames AS ARRAY
        LOCAL scalarMemos := state:ScalarMemos AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>
        LOCAL subqueryResults := state:SubqueryResults AS SqlSubqueryResultStore
        LOCAL fieldList := state:FieldList AS ARRAY
        LOCAL projections := state:Projections AS List<SqlSelectProjection>
        LOCAL resultTable := state:ResultTable AS STRING
        LOCAL whereClause := state:WhereClause AS STRING
        LOCAL whereCodeBlock := state:WhereCodeBlock AS CODEBLOCK
        LOCAL hasWhereClause := state:HasWhereClause AS LOGIC
        LOCAL hasCorrelatedWhere := state:HasCorrelatedWhere AS LOGIC
        LOCAL threeValueWhere := state:ThreeValueWhere AS SqlExpressionPlan
        LOCAL correlatedInPlan := state:CorrelatedInPlan AS SqlCorrelatedInPlan
        LOCAL joinPlan := state:JoinPlan AS SqlSelectJoinPlan
        LOCAL accessPlan := state:AccessPlan AS SqlSelectAccessPlan
        LOCAL isDistinct := state:IsDistinct AS LOGIC
        LOCAL distinctValues := state:DistinctValues AS HashSet<USUAL[]>
        LOCAL maxRecords := state:MaxRecords AS LONG
        LOCAL hasOrderBy := state:HasOrderBy AS LOGIC
        LOCAL aggregationContext := state:AggregationContext AS SqlSelectAggregationContext
        LOCAL aggregateMode := state:AggregateMode AS LOGIC
        LOCAL hasRowHaving := state:HasRowHaving AS LOGIC
        LOCAL havingCodeBlock := state:HavingCodeBlock AS SqlExpressionPlan
        LOCAL orderCodeBlocks := state:OrderCodeBlocks AS List<SqlExpressionPlan>
        LOCAL orderedRows := state:OrderedRows AS List<SqlSelectResultRow>
        LOCAL recordCount := 0 AS DWORD
        LOCAL rowSource := accessPlan:RowSource AS ISqlSelectRowSource
        LOCAL continueProcessing := TRUE AS LOGIC

        DO WHILE continueProcessing .AND. rowSource:MoveNext()
            LOCAL includeRecord := TRUE AS LOGIC

            // Join predicates run before WHERE, matching row-combination semantics.
            IF includeRecord .AND. selectCtx:OuterJoinRows == NULL
                FOR LOCAL joinIndex := 0 AS INT TO joinPlan:OnPredicates:Count - 1
                    IF !includeRecord
                        EXIT
                    ENDIF
                    TRY
                        includeRecord := joinPlan:OnPredicates[joinIndex]:Evaluate() == SqlTriState.True
                    CATCH AS Exception
                        includeRecord := FALSE
                    END TRY
                NEXT
            ENDIF

            IF includeRecord .AND. hasWhereClause .AND. hasCorrelatedWhere .AND. correlatedInPlan == NULL
                // Correlated values depend on the current outer row combination.
                PrepareSubqueryExpression(selectCtx:WhereClause, selectCtx:TableAliases, ;
                    SqlSubqueryPreparationMode.RefreshCorrelated, NULL, subqueryResults)
                IF threeValueWhere == NULL
                    whereClause := selectCtx:WhereClause:ToResolvedString(selectCtx:TableAliases)
                    whereCodeBlock := MCompile(whereClause)
                    IF whereCodeBlock == NULL
                        THROW Error{"Could not compile correlated WHERE expression: " + whereClause}
                    ENDIF
                ENDIF
            ENDIF

            IF includeRecord .AND. hasWhereClause
                IF correlatedInPlan != NULL
                    includeRecord := correlatedInPlan:Matches()
                ELSEIF threeValueWhere != NULL
                    IF accessPlan:PredicateBitmap != NULL .AND. ALen(tableNames) == 1
                        LOCAL currentRecNo := (LONG)(tableNames[1])->RecNo() AS LONG
                        includeRecord := accessPlan:PredicateBitmap:GetMatchState(currentRecNo) == RecordBitmap.RecordMatchState.Match .AND. ;
                            threeValueWhere:Evaluate() == SqlTriState.True
                    ELSE
                        includeRecord := threeValueWhere:Evaluate() == SqlTriState.True
                    ENDIF
                ELSEIF accessPlan:PredicateBitmap != NULL .AND. ALen(tableNames) == 1
                    LOCAL currentRecNo := (LONG)(tableNames[1])->RecNo() AS LONG
                    includeRecord := accessPlan:PredicateBitmap:GetMatchState(currentRecNo) == RecordBitmap.RecordMatchState.Match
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

            IF includeRecord
                IF aggregateMode
                    AccumulateSelectAggregationRow(aggregationContext, tableNames)
                ELSE
                    LOCAL sourceValues := USUAL[]{projections:Count} AS USUAL[]
                    FOR LOCAL i := 1 AS DWORD TO projections:Count
                        VAR projection := projections[(INT)i - 1]
                        IF HasCorrelatedProjectionSubquery(projection:Expression)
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

                    LOCAL recordAdded := TRUE AS LOGIC
                    IF isDistinct
                        recordAdded := distinctValues:Add(sourceValues)
                    ENDIF

                    IF recordAdded
                        IF hasOrderBy
                            LOCAL sortValues := USUAL[]{orderCodeBlocks:Count} AS USUAL[]
                            FOR LOCAL i := 1 AS DWORD TO orderCodeBlocks:Count
                                sortValues[i] := orderCodeBlocks[(INT)i-1]:Value()
                            NEXT
                            orderedRows:Add(SqlSelectResultRow{sourceValues, sortValues, (LONG)recordCount})
                        ELSE
                            AppendSelectResult(resultTable, fieldList, sourceValues)
                        ENDIF

                        recordCount++
                        IF !hasOrderBy .AND. maxRecords > 0 .AND. recordCount >= maxRecords
                            continueProcessing := FALSE
                        ENDIF
                    ENDIF
                ENDIF
            ENDIF
        ENDDO

        IF aggregateMode
            VAR aggregateRows := ProjectSelectAggregationRows(aggregationContext, selectCtx, scalarMemos, subqueryResults)
            FOREACH VAR aggregateRow IN aggregateRows
                LOCAL recordAdded := TRUE AS LOGIC
                IF isDistinct
                    recordAdded := distinctValues:Add(aggregateRow:Values)
                ENDIF
                IF recordAdded
                    IF hasOrderBy
                        orderedRows:Add(aggregateRow)
                    ELSEIF maxRecords <= 0 .OR. recordCount < maxRecords
                        AppendSelectResult(resultTable, fieldList, aggregateRow:Values)
                    ENDIF
                    recordCount++
                ENDIF
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD FinalizeSelectExecution(state AS SqlSelectExecutionState) AS VOID
        IF state:HasOrderBy
            state:OrderedRows:Sort(SqlSelectResultRowComparer{state:SelectContext:OrderByClause})
            LOCAL rowsToWrite := state:OrderedRows:Count AS LONG
            IF state:MaxRecords > 0
                rowsToWrite := Math.Min(rowsToWrite, state:MaxRecords)
            ENDIF
            FOR LOCAL rowIndex := 0 AS LONG UPTO rowsToWrite - 1
                AppendSelectResult(state:ResultTable, state:FieldList, state:OrderedRows[(INT)rowIndex]:Values)
            NEXT
        ENDIF

        state:SourceSet:CloseNewlyOpenedSources()
        // Set the result table as the current work area.
        DbSelectArea(state:ResultTable)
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
        LOCAL tablePath := AllTrim(targetTable) AS STRING
        IF String.IsNullOrEmpty(Path.GetExtension(tablePath))
            tablePath += ".DBF"
        ENDIF
        IF !Path.IsPathRooted(tablePath)
            LOCAL defaultPath := SetDefault() AS STRING
            IF String.IsNullOrEmpty(defaultPath)
                defaultPath := Directory.GetCurrentDirectory()
            ENDIF
            tablePath := Path.Combine(defaultPath, tablePath)
        ENDIF

        LOCAL tableAlias := Path.GetFileNameWithoutExtension(tablePath) AS STRING
        IF Used(tableAlias)
            (tableAlias)->DbCloseArea()
        ENDIF
        IF File.Exists(tablePath)
            IF SetSafety()
                THROW Error{"File exists: " + tablePath}
            ENDIF
            File.Delete(tablePath)
            VAR memoPath := Path.ChangeExtension(tablePath, ".FPT")
            IF File.Exists(memoPath)
                File.Delete(memoPath)
            ENDIF
            VAR indexPath := Path.ChangeExtension(tablePath, ".CDX")
            IF File.Exists(indexPath)
                File.Delete(indexPath)
            ENDIF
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
