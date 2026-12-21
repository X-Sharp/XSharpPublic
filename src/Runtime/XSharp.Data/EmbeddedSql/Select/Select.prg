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
        IF leftVal:IsString .AND. rightVal:IsString
            IF SqlEqualityValueComparer.General
                RETURN StringComparer.InvariantCultureIgnoreCase:Compare((STRING)leftVal, (STRING)rightVal)
            ELSEIF SqlEngine.IsMachineSqlCollation()
                RETURN String.CompareOrdinal((STRING)leftVal, (STRING)rightVal)
            ENDIF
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
    INTERNAL Facts AS SqlExpressionFacts
    INTERNAL HasCorrelatedWhere AS LOGIC
    INTERNAL NeedsPerRowSubqueryRefresh AS LOGIC
    INTERNAL HasDecorrelatedSubquery AS LOGIC
    INTERNAL CandidateClause AS SqlExpressionContext
    INTERNAL WhereClause AS STRING
    INTERNAL WhereCodeBlock AS CODEBLOCK
    INTERNAL ThreeValueWhere AS SqlExpressionPlan
    INTERNAL IndexRange AS SqlRangeBounds
    INTERNAL OrderedProbe AS SqlOrderedProbe
    INTERNAL Probe AS LOGIC
END CLASS

// The root is the worst retained row. Keep ties outside the heap because
// sequence stabilizes the ordering but must not break a VFP cutoff tie.
INTERNAL SEALED CLASS SqlTopRows
    PRIVATE INITONLY _rows AS List<SqlSelectResultRow>
    PRIVATE INITONLY _ties := List<SqlSelectResultRow>{} AS List<SqlSelectResultRow>
    PRIVATE INITONLY _limit AS INT
    PRIVATE INITONLY _order AS SqlSelectResultRowComparer
    PRIVATE _seen AS INT
    PRIVATE _peak AS INT
    [ThreadStatic];
    INTERNAL STATIC LastPeak AS INT
    [ThreadStatic];
    INTERNAL STATIC LastDiscarded AS INT
    [ThreadStatic];
    INTERNAL STATIC LastCandidates AS INT

    INTERNAL CONSTRUCTOR(plan AS SqlSelectOutputPlan, orderBy AS IList<FoxOrderByItem>)
        SELF:_rows := plan:OrderedRows
        SELF:_limit := plan:MaxRecords
        SELF:_order := SqlSelectResultRowComparer{orderBy}
        RETURN

    // Return only a row that is no longer retained by the heap or its cutoff ties.
    INTERNAL METHOD Add(row AS SqlSelectResultRow) AS SqlSelectResultRow
        SELF:_seen++
        VAR rows := SELF:_rows
        IF rows:Count < SELF:_limit
            VAR pos := rows:Count
            rows:Add(row)
            DO WHILE pos > 0
                VAR parent := (pos - 1) >> 1
                IF SELF:_order:Compare(row, rows[parent]) <= 0
                    EXIT
                ENDIF
                rows[pos] := rows[parent]
                pos := parent
            ENDDO
            rows[pos] := row
        ELSEIF SELF:_order:Compare(row, rows[0]) < 0
            VAR old := rows[0]
            LOCAL pos := 0 AS INT
            DO WHILE pos < (rows:Count >> 1)
                VAR child := pos * 2 + 1
                IF child + 1 < rows:Count .AND. SELF:_order:Compare(rows[child + 1], rows[child]) > 0
                    child++
                ENDIF
                IF SELF:_order:Compare(row, rows[child]) >= 0
                    EXIT
                ENDIF
                rows[pos] := rows[child]
                pos := child
            ENDDO
            rows[pos] := row
            IF SqlSelectResultRowComparer.AreSortKeysEqual(old, rows[0])
                SELF:_ties:Add(old)
            ELSE
                SELF:_ties:Clear()
                RETURN old
            ENDIF
        ELSEIF SqlSelectResultRowComparer.AreSortKeysEqual(row, rows[0])
            SELF:_ties:Add(row)
        ELSE
            RETURN row
        ENDIF
        SELF:_peak := Math.Max(SELF:_peak, rows:Count + SELF:_ties:Count)
        RETURN NULL

    INTERNAL METHOD Finish() AS VOID
        SELF:_rows:AddRange(SELF:_ties)
        LastCandidates := SELF:_seen
        LastPeak := SELF:_peak
        LastDiscarded := SELF:_seen - SELF:_rows:Count
        RETURN
END CLASS

/// Output configuration and accumulation buffers for SELECT finalization.
INTERNAL CLASS SqlSelectOutputPlan
    INTERNAL ResultTable AS STRING
    INTERNAL WriteAlias AS STRING
    INTERNAL WriteRdd AS IRdd
    INTERNAL SelfReplacing AS LOGIC
    INTERNAL OriginalTarget AS IRdd
    INTERNAL ExistingResultArea AS DWORD
    INTERNAL FieldList AS SqlFieldDefinition[]
    INTERNAL Projections AS List<SqlSelectProjection>
    INTERNAL HasDynamicProjections AS LOGIC
    INTERNAL UnresolvedDynamicCount AS INT
    INTERNAL PendingDynamicRows AS List<USUAL[]>
    INTERNAL CursorCreated AS LOGIC
    INTERNAL DistinctComparer AS SqlEqualityKeyComparer
    INTERNAL PROPERTY IsDistinct AS LOGIC GET SELF:DistinctComparer != NULL
    INTERNAL MaxRecords AS LONG
    INTERNAL TopPercent AS LOGIC
    INTERNAL TopPercentValue AS REAL8
    INTERNAL HasOrderBy AS LOGIC
    INTERNAL BufferRows AS LOGIC
    INTERNAL OrderCodeBlocks AS List<SqlExpressionPlan>
    INTERNAL OrderNeedsSubqueryRefresh AS LOGIC[]
    INTERNAL OrderProjectionIndices AS INT[]
    INTERNAL OrderedRows AS List<SqlSelectResultRow>
    INTERNAL TopRows AS SqlTopRows
    INTERNAL WrittenRowCount AS LONG

    INTERNAL METHOD PercentLimit(total AS LONG) AS LONG
        VAR count := (LONG)Math.Ceiling(total * SELF:TopPercentValue / 100.0)
        RETURN Math.Min(total, Math.Max(0, count))

    INTERNAL METHOD Collect(row AS SqlSelectResultRow) AS SqlSelectResultRow
        IF SELF:TopRows != NULL
            RETURN SELF:TopRows:Add(row)
        ENDIF
        SELF:OrderedRows:Add(row)
        RETURN NULL

    INTERNAL METHOD WriteOrderedRows(count AS INT) AS VOID
        FOR VAR i := 0 TO count - 1
            SqlEngine.AppendSelectResult(SELF:WriteRdd, SELF:FieldList, SELF:OrderedRows[i]:Values)
            SELF:WrittenRowCount++
        NEXT
        RETURN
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
    INTERNAL STATIC SharedCorrelationScans AS INT
    INTERNAL STATIC CorrelationIndexPlans AS INT
    INTERNAL STATIC CorrelationIndexProbes AS INT
    INTERNAL STATIC CorrelationIndexRows AS INT
    INTERNAL STATIC CorrelationBitmapProbes AS INT
    INTERNAL STATIC JoinCountPlans AS INT
    INTERNAL STATIC JoinSpanCounts AS INT
    INTERNAL STATIC CorrelationIndexFallbacks AS INT
    INTERNAL STATIC CorrelationOuterSelections AS INT
    INTERNAL STATIC CorrelationCandidateReuses AS INT
    INTERNAL STATIC CorrelationIndexReuses AS INT
    INTERNAL STATIC CorrelationFirstHits AS INT
    INTERNAL STATIC CorrelationSpanCounts AS INT
    INTERNAL STATIC CorrelatedQuantifiedPlans AS INT
    INTERNAL STATIC QuantifiedExtrema AS INT
    INTERNAL STATIC DirectFieldBindings AS INT
    INTERNAL STATIC HashJoins AS INT
    INTERNAL STATIC JoinedDmlHashLookups AS INT
    INTERNAL STATIC CompactDmlRows AS INT
    INTERNAL STATIC DeferredDeleteBitmaps AS INT
    INTERNAL STATIC LeftBuildHashJoins AS INT
    INTERNAL STATIC IndexJoins AS INT
    INTERNAL STATIC IndexJoinCacheHits AS INT
    INTERNAL STATIC IndexJoinKeyTrials AS INT
    INTERNAL STATIC IndexJoinKeySwitches AS INT
    INTERNAL STATIC IndexJoinKeyEntries AS INT
    INTERNAL STATIC IndexJoinKeyEarlyStops AS INT
    INTERNAL STATIC AdaptiveHashJoins AS INT
    INTERNAL STATIC AdaptiveHashFallbacks AS INT
    INTERNAL STATIC BufferedJoinRows AS INT
    INTERNAL STATIC JoinHashSwitches AS INT
    INTERNAL STATIC JoinKeyFilters AS INT
    INTERNAL STATIC JoinKeyProbes AS INT
    INTERNAL STATIC JoinKeyCandidates AS INT
    INTERNAL STATIC JoinKeySkips AS INT
    INTERNAL STATIC JoinKeyFallbacks AS INT
    INTERNAL STATIC JoinHashIntersections AS INT
    INTERNAL STATIC JoinFanoutSkips AS INT
    INTERNAL STATIC JoinReorders AS INT
    INTERNAL STATIC JoinDriverChanges AS INT
    INTERNAL STATIC JoinOrderRestores AS INT
    INTERNAL STATIC JoinOrderFallbacks AS INT
    INTERNAL STATIC IndexOrderedPlans AS INT
    [ThreadStatic];
    INTERNAL STATIC LastIndexOrderPeak AS INT
    INTERNAL STATIC IndexOrderedTopPlans AS INT
    INTERNAL STATIC IndexOrderedTopRows AS INT
    INTERNAL STATIC ExistsExecutions AS INT
    INTERNAL STATIC JoinedExistsExecutions AS INT
    INTERNAL STATIC JoinedScalarExecutions AS INT
    INTERNAL STATIC JoinedValueListExecutions AS INT
    INTERNAL STATIC ScalarExecutions AS INT
    INTERNAL STATIC InMemoryExistsExecutions AS INT
    INTERNAL STATIC InMemoryScalarExecutions AS INT
    INTERNAL STATIC InMemoryValueListExecutions AS INT
    INTERNAL STATIC CorrelatedScalarCachePlans AS INT
    INTERNAL STATIC CorrelatedScalarCacheHits AS INT
    INTERNAL STATIC CorrelatedScalarNullKeys AS INT
    INTERNAL STATIC MembershipHashPlans AS INT
    INTERNAL STATIC DerivedTableExecutions AS INT
    INTERNAL STATIC StreamingUnionAll AS INT
    INTERNAL STATIC StreamingOuterJoins AS INT
    INTERNAL STATIC StreamingMultiTableJoins AS INT
    INTERNAL STATIC StreamingGroupedJoins AS INT
    INTERNAL STATIC MultiTableCandidatePlans AS INT
    INTERNAL STATIC WherePrefilteredJoins AS INT
    INTERNAL STATIC ExactBitmapPlans AS INT
    INTERNAL STATIC BroadRangePlans AS INT
    INTERNAL STATIC PointScanPlans AS INT
    INTERNAL STATIC MergedRangePlans AS INT
    INTERNAL STATIC PartialBitmapPlans AS INT
    INTERNAL STATIC NegatedBitmapPlans AS INT
    INTERNAL STATIC RecordCountPlans AS INT
    INTERNAL STATIC RangeCountPlans AS INT
    INTERNAL STATIC SharedAggregateStates AS INT
    INTERNAL STATIC GroupedCountPlans AS INT
    INTERNAL STATIC BitmapCountPlans AS INT
    INTERNAL STATIC IndexMinMaxPlans AS INT
    INTERNAL STATIC IndexRangeOrderPlans AS INT
    INTERNAL STATIC IndexRangeMinMaxPlans AS INT
    INTERNAL STATIC BitmapIndexOrderPlans AS INT
    INTERNAL STATIC BitmapIndexMinMaxPlans AS INT
    INTERNAL STATIC AdaptiveTopPlans AS INT
    INTERNAL STATIC AdaptiveTopFallbacks AS INT
    INTERNAL STATIC AdaptiveTopRows AS INT
    INTERNAL STATIC AdaptiveMinMaxPlans AS INT
    INTERNAL STATIC AdaptiveMinMaxFallbacks AS INT
    INTERNAL STATIC AdaptiveMinMaxRows AS INT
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
        ELSEIF plan:CandidateStrategy == SqlSelectCandidateStrategy.CorrelationCandidates
            System.Threading.Interlocked.Increment(REF CorrelationCandidateReuses)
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
    INTERNAL INITONLY ElementComparer := SqlEqualityValueComparer.Instance AS SqlEqualityValueComparer

    PUBLIC METHOD Equals(left AS USUAL[], right AS USUAL[]) AS LOGIC
        IF left == right
            RETURN TRUE
        ENDIF
        IF left == NULL .OR. right == NULL .OR. left:Length != right:Length
            RETURN FALSE
        ENDIF
        FOR LOCAL i := 1 AS INT TO left:Length
            IF !SELF:ElementComparer:Equals(left[i], right[i])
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
            LOCAL componentHash := SELF:ElementComparer:GetHashCode(values[i]) AS INT
            hash := (hash * 31 + componentHash) % 2147483647
        NEXT
        RETURN (INT)hash
END CLASS

// A scalar set leaves the projection buffer free for the next row or TOP candidate.
INTERNAL SEALED CLASS SqlDistinctValues
    PRIVATE _integers := HashSet<INT>{} AS HashSet<INT>
    PRIVATE INITONLY _values AS HashSet<USUAL>

    INTERNAL CONSTRUCTOR(comparer AS SqlEqualityValueComparer)
        SELF:_values := HashSet<USUAL>{comparer}

    INTERNAL METHOD Add(value AS USUAL) AS LOGIC
        IF SELF:_integers != NULL .AND. !SqlExpressionPlan.IsUnknown(value)
            IF UsualType(value) == __UsualType.Long
                RETURN SELF:_integers:Add((INT)value)
            ENDIF
            // Expressions can change numeric type. Compare all keys in the same set from here on.
            FOREACH VAR key IN SELF:_integers
                SELF:_values:Add(key)
            NEXT
            SELF:_integers := NULL
        ENDIF
        RETURN SELF:_values:Add(value)
END CLASS

/// Runtime switches used by the embedded SQL implementation.
INTERNAL STATIC CLASS EmbeddedSqlRuntimeOptions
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

INTERNAL PARTIAL STATIC CLASS SqlEngine

    INTERNAL STATIC METHOD SqlOptimizationsEnabled() AS LOGIC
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
        IF SqlDatabaseAdapter.OpenSourcesOnly
            RETURN
        ENDIF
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
        LOCAL sourceSet := PrepareSelectSources(selectCtx:TableList) AS SqlSelectSourceSet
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
                   UnwrapParens(selectCtx:SelectList[i]) IS SqlSubqueryExpressionContext .AND. ;
                   UnwrapParens(selectCtx:SelectList[i + 1]) IS SqlSubqueryExpressionContext .AND. ;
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
            VAR whereFacts := SqlExpressionAnalysis.Analyze(selectCtx:WhereClause)
            IF outerJoinState != NULL
                expressionEvaluationContext:DirectFieldScope := outerJoinState:DirectFieldScope
            ELSEIF outerScope == NULL .AND. subquery == NULL .AND. CanBindSelectFields(selectCtx, tableNames, aliasScope, whereFacts)
                expressionEvaluationContext:DirectFieldScope := aliasScope
            ENDIF
            childCorrelationScope:OutputQuery := NULL
            VAR wherePlan := PrepareSelectWherePlan(selectCtx, expressionEvaluationContext, childCorrelationScope, whereFacts)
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
            IF wherePlan:HasWhereClause .AND. !hasVolatileExpressions
                VAR allowProbe := originalTarget == NULL .AND. subquery == NULL
                IF aggregateMode
                    IF !aggregationContext:HasCount .AND. aggregationContext:MinMaxField != NULL
                        wherePlan:IndexRange := TrySelectRange(selectCtx, aliasScope, wherePlan:ThreeValueWhere, ;
                            aggregationContext:SourceRdds[1], aggregationContext:MinMaxField, allowProbe, OUT wherePlan:OrderedProbe)
                        aggregationContext:IndexRange := wherePlan:IndexRange
                        aggregationContext:OrderedProbe := wherePlan:OrderedProbe
                    ENDIF
                ELSE
                    wherePlan:IndexRange := OrderedRange(selectCtx, aliasScope, wherePlan:ThreeValueWhere, ;
                        projections, allowProbe, OUT wherePlan:OrderedProbe)
                ENDIF
                wherePlan:Probe := wherePlan:OrderedProbe?:IsTrial == TRUE
            ENDIF
            VAR accessPlan := PrepareSelectAccessPlan(selectCtx, tableNames, wherePlan, joinPlan, ;
                hasOuterJoin, outerJoinState, multiTableWhereCandidates, aliasScope, hasVolatileExpressions, aggregationContext, childCorrelationScope)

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

            IF wherePlan:Probe .AND. !IIF(aggregateMode, ;
                TryReadIndexMinMax(aggregationContext, aggregationContext:Groups[0], wherePlan:OrderedProbe), ;
                TryAdaptiveTop(executionState, PrepareOrderedAccess(executionState, aliasScope)))
                wherePlan:Probe := FALSE
                executionState:AccessPlan := PrepareSelectAccessPlan(selectCtx, tableNames, wherePlan, joinPlan, ;
                    hasOuterJoin, outerJoinState, multiTableWhereCandidates, aliasScope, hasVolatileExpressions)
            ENDIF
            IF !wherePlan:Probe .OR. aggregateMode
                ExecuteSelectPlan(executionState, aliasScope, subquery)
            ENDIF
            IF subquery != NULL
                subquery:Result:IsPrepared := TRUE
                SWITCH subquery:Kind
                CASE SqlInMemorySubqueryKind.Exists
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinedExistsExecutions)
                CASE SqlInMemorySubqueryKind.Scalar
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinedScalarExecutions)
                CASE SqlInMemorySubqueryKind.ValueList
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinedValueListExecutions)
                END SWITCH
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

    // The sort comparer reads every slot, including when testing the TOP cutoff.
    PRIVATE STATIC METHOD CanShareSortValues(ordinals AS INT[], columnCount AS INT) AS LOGIC
        IF ordinals:Length != columnCount
            RETURN FALSE
        ENDIF
        FOR VAR i := 1 TO columnCount
            IF ordinals[i] != i
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD ResolveOrderByProjectionIndex(orderExpression AS SqlExpressionContext, ;
        projections AS IList<SqlSelectProjection>, validate := TRUE AS LOGIC) AS INT
        IF orderExpression == NULL .OR. projections == NULL .OR. projections:Count == 0
            RETURN 0
        ENDIF
        IF orderExpression IS SqlLiteralExpressionContext VAR literal .AND. ;
           literal:Token != NULL .AND. literal:Token:Type == XTokenType.NUMERIC_CONST
            IF Int32.TryParse(literal:Token:Text:Trim(), OUT VAR ordinal)
                IF ordinal < 1 .OR. ordinal > projections:Count
                    IF !validate
                        RETURN 0
                    ENDIF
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

    PRIVATE STATIC METHOD PrepareSelectWherePlan(selectCtx AS FoxSelectContext, ;
        expressionContext AS SqlExpressionEvaluationContext, ;
        childCorrelationScope AS SqlCorrelationScope, whereFacts AS SqlExpressionFacts) AS SqlSelectWherePlan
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
        IF !childCorrelationScope:HasVolatileExpressions .AND. !plan:NeedsPerRowSubqueryRefresh .AND. SqlOptimizationsEnabled()
            plan:CandidateClause := CandidatePredicate(selectCtx:WhereClause, childCorrelationScope:AliasScope, ;
                expressionContext:SubqueryResults, selectCtx:TableList:Count == 1 .AND. !whereFacts:ContainsSubquery)
        ENDIF

        plan:Facts := whereFacts
        IF whereFacts:ContainsNullSensitiveOperation .OR. ;
           whereFacts:ContainsSubquery .OR. ;
           whereFacts:ContainsNegatedMembership .OR. ;
           expressionContext:NullExtendedTables != NULL
            plan:ThreeValueWhere := SqlExpressionExecutor.CompilePredicate( ;
                selectCtx:WhereClause, expressionContext)
        ELSEIF expressionContext:DirectFieldScope != NULL
            plan:ThreeValueWhere := BindSelectField(selectCtx:WhereClause, expressionContext:DirectFieldScope, TRUE)
        ENDIF
        IF plan:ThreeValueWhere == NULL
            plan:WhereClause := selectCtx:WhereClause:ToResolvedString(expressionContext:TableAliases)
            plan:WhereCodeBlock := MCompile(plan:WhereClause)
        ENDIF
        RETURN plan

    // VFP 9 propagates evaluation failures consistently across WHERE, HAVING, and JOIN ON.
    PRIVATE STATIC METHOD MatchesPredicate(predicate AS SqlExpressionPlan) AS LOGIC
        RETURN predicate:Evaluate() == SqlTriState.True

    // A failed probe must leave the bitmap planner on the original work area and record.
    PRIVATE STATIC METHOD RunIndexProbe(rdd AS IRdd, work AS Func<LOGIC>, order := 0 AS LONG) AS LOGIC
        USING VAR areaScope := SqlWorkAreaScope.CaptureAndSelect(rdd:Area)
        VAR savedRec := (LONG)rdd:RecNo
        VAR wasBof := rdd:BoF
        VAR wasEof := rdd:EoF
        VAR wasFound := rdd:Found
        LOCAL readFailure := NULL AS Exception
        TRY
            IF order != 0
                SqlWorkarea.SetOrderChecked(rdd, order)
            ENDIF
            RETURN work()
        CATCH failure AS Exception
            readFailure := failure
            THROW
        FINALLY
            TRY
                TRY
                    IF order != 0
                        SqlWorkarea.SetOrderChecked(rdd, 0)
                    ENDIF
                FINALLY
                    IF rdd:RecNo != savedRec .OR. rdd:BoF != wasBof .OR. rdd:EoF != wasEof
                        RestoreRecordPosition(rdd, savedRec, wasBof, wasEof)
                    ENDIF
                    rdd:Found := wasFound
                END TRY
            CATCH cleanup AS Exception WHEN readFailure != NULL
                THROW AggregateException{readFailure, cleanup}
            END TRY
        END TRY

    // Fixed TOP buffers rows until finalization. A failed trial can therefore discard them safely.
    PRIVATE STATIC METHOD TryAdaptiveTop(state AS SqlSelectExecutionState, rows AS SqlSelectIndexRows) AS LOGIC
        IF rows == NULL .OR. state:OutputPlan:HasDynamicProjections
            RETURN FALSE
        ENDIF
        VAR scan := state:AccessPlan:RowSource
        state:AccessPlan:RowSource := rows
        state:OutputPlan:BufferRows := TRUE
        VAR rdd := SqlWorkarea.TryGetRdd(state:TableNames[0])
        VAR success := RunIndexProbe(rdd, { =>
            TRY
                MaterializeSelectRows(state, NULL)
                RETURN !rows:Abandoned
            FINALLY
                rows:Restore()
            END TRY
        })
        IF !success
            state:AccessPlan:RowSource := scan
            state:OutputPlan:OrderedRows:Clear()
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveTopFallbacks)
            RETURN FALSE
        ENDIF
        IF rows:Bitmap != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.BitmapIndexOrderPlans)
        ELSE
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveTopPlans)
        ENDIF
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexOrderedTopPlans)
        RETURN TRUE

    PRIVATE STATIC METHOD ExecuteSelectPlan(state AS SqlSelectExecutionState, aliasScope AS SqlAliasScope, ;
        subquery AS SqlSubqueryCursorExecution) AS VOID
        VAR outputPlan := state:OutputPlan
        VAR accessPlan := state:AccessPlan
        LOCAL indexedOrder := NULL AS SqlSelectIndexRows
        IF outputPlan:HasOrderBy .AND. SqlOptimizationsEnabled() .AND. ;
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
            MaterializeSelectRows(state, subquery)
        FINALLY
            indexedOrder?:Restore()
        END TRY
        RETURN

    PRIVATE STATIC METHOD MaterializeSelectRows(state AS SqlSelectExecutionState, subquery AS SqlSubqueryCursorExecution) AS VOID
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
           SqlOptimizationsEnabled() .AND. CanFilterJoinSources(selectCtx) .AND. StableJoinSources(selectCtx) .AND. ;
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
        LOCAL continueProcessing := !(aggregateMode .AND. wherePlan:Probe) AS LOGIC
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
