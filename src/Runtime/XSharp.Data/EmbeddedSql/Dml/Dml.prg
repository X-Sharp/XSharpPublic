// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.

USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlDmlTargetInfo
    INTERNAL TargetAlias AS STRING
    INTERNAL TargetArea AS STRING
    INTERNAL Target AS IRdd
    INTERNAL TargetSourceIndex AS INT
END CLASS

INTERNAL CLASS SqlDmlPlan
    INTERNAL WherePlan AS SqlExpressionPlan
    INTERNAL WhereNeedsSubqueryRefresh AS LOGIC
    INTERNAL HasCorrelatedSubquery AS LOGIC
    INTERNAL CandidateClause AS SqlExpressionContext
    INTERNAL INITONLY SubqueryResults := SqlSubqueryResultStore{} AS SqlSubqueryResultStore
    INTERNAL INITONLY OuterScope AS SqlCorrelationScope
    INTERNAL INITONLY HasWhereSubquery AS LOGIC

    INTERNAL CONSTRUCTOR(aliases AS Dictionary<STRING,STRING>, hasVolatileExpressions AS LOGIC, ;
        whereClause AS SqlExpressionContext, nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>)
        SELF:OuterScope := SqlCorrelationScope.Create(aliases, nullExtendedTables)
        SELF:OuterScope:IsDml := TRUE
        SELF:OuterScope:HasVolatileExpressions := hasVolatileExpressions
        SELF:HasWhereSubquery := whereClause != NULL .AND. SqlExpressionAnalysis.Analyze(whereClause):ContainsSubquery
END CLASS

INTERNAL CLASS SqlDmlSources
    INTERNAL Context AS FoxSelectContext
    INTERNAL TargetIndex AS INT
    INTERNAL Adaptive AS LOGIC
    INTERNAL SourceBitmap AS RecordBitmap
    INTERNAL Records AS List<LONG>
    INTERNAL Rows AS List<LONG[]>
    INTERNAL ByTarget AS Dictionary<LONG, List<LONG[]>>
    INTERNAL Compacted AS LOGIC
    INTERNAL Rdds AS IRdd[]
    INTERNAL Lookup AS SqlJoinHashLookup
    INTERNAL OuterState AS SqlOuterJoinRuntimeState

    INTERNAL PROPERTY Count AS INT GET IIF(SELF:Records != NULL, SELF:Records:Count, ;
        IIF(SELF:ByTarget != NULL, SELF:ByTarget:Count, SELF:Rows?:Count ?? SELF:Lookup:KeyCount))

    INTERNAL METHOD AddRow(row AS LONG[], firstOnly AS LOGIC, keys := NULL AS List<SqlExpressionPlan>) AS VOID
        VAR rows := SELF:Rows
        IF SELF:ByTarget != NULL
            VAR record := row[SELF:TargetIndex + 1]
            IF !SELF:ByTarget:TryGetValue(record, OUT rows)
                rows := List<LONG[]>{1}
                SELF:ByTarget:Add(record, rows)
            ENDIF
        ENDIF
        IF IIF(keys != NULL, SELF:Lookup:AddGroupedRow(keys, rows:Count, TRUE), !firstOnly .OR. rows:Count == 0)
            rows:Add(IIF(SELF:Adaptive, (LONG[])row:Clone(), row))
        ELSE
            SELF:Compacted := TRUE
        ENDIF
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD GetDmlSourceAlias(sourceContext AS FoxSelectContext, sourceIndex AS INT) AS STRING
        IF sourceContext:SourceAliases != NULL .AND. sourceIndex < sourceContext:SourceAliases:Count .AND. ;
           !String.IsNullOrEmpty(sourceContext:SourceAliases[sourceIndex])
            RETURN sourceContext:SourceAliases[sourceIndex]
        ENDIF
        RETURN (STRING)sourceContext:TableList[sourceIndex]

    PRIVATE STATIC METHOD ResolveDmlTarget(targetName AS STRING, sourceContext AS FoxSelectContext, ;
        commandName AS STRING, validateOuterJoinRules AS LOGIC) AS SqlDmlTargetInfo
        VAR info := SqlDmlTargetInfo{}
        info:TargetAlias := AllTrim(targetName)
        info:TargetArea := info:TargetAlias
        info:TargetSourceIndex := -1

        IF sourceContext == NULL
            RETURN info
        ENDIF
        IF String.IsNullOrEmpty(info:TargetAlias)
            IF sourceContext:TableList:Count != 1
                THROW Error{commandName + " without an explicit target requires exactly one source"}
            ENDIF
            VAR singleAlias := GetDmlSourceAlias(sourceContext, 0)
            IF sourceContext:DerivedTables:ContainsKey(singleAlias)
                THROW Error{"VFP " + commandName + " cannot target a derived table result"}
            ENDIF
            info:TargetAlias := singleAlias
            info:TargetArea := (STRING)sourceContext:TableList[0]
            info:TargetSourceIndex := 0
            RETURN info
        ENDIF
        IF !sourceContext:TableAliases:TryGetValue(info:TargetAlias, OUT VAR targetSourceName)
            RETURN info
        ENDIF
        IF sourceContext:DerivedTables:ContainsKey(info:TargetAlias)
            THROW Error{"VFP " + commandName + " cannot target a derived table result"}
        ENDIF

        info:TargetArea := targetSourceName
        FOR LOCAL sourceIndex := 0 AS INT TO sourceContext:TableList:Count - 1
            IF String.Equals(GetDmlSourceAlias(sourceContext, sourceIndex), info:TargetAlias, StringComparison.OrdinalIgnoreCase)
                info:TargetSourceIndex := sourceIndex
                EXIT
            ENDIF
        NEXT
        IF info:TargetSourceIndex < 0
            THROW Error{commandName + " target alias was not found in its FROM source list"}
        ENDIF

        IF validateOuterJoinRules
            ValidateUpdateTargetOuterJoinRules(sourceContext, info:TargetSourceIndex)
        ENDIF
        RETURN info

    PRIVATE STATIC METHOD CanOptimizeDmlSources(query AS FoxSelectContext, target AS IRdd, ;
        aliases AS Dictionary<STRING,STRING>, update AS FoxUpdateContext) AS LOGIC
        IF !RuntimeState.Optimize .OR. !SqlOptimizationsEnabled() .OR. query:HasNestedJoinGroups .OR. HasOuterJoin(query) .OR. ;
           !IsStableDbfSource(target) .OR. IsMemoryVariableAlias(target) .OR. !SqlWorkarea.IsWorkareaUnfilteredUnordered(target) .OR. ;
           !StableJoinSources(query) .OR. (target IS IDbWriteRules VAR rules .AND. rules:HasWriteRules)
            RETURN FALSE
        ENDIF
        IF update != NULL
            FOREACH VAR value IN update:ValueList
                IF SqlExpressionAnalysis.Analyze(value):ContainsSubquery
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        // DELETE has only comma sources. Its parser does not build an ON expression tree.
        RETURN update == NULL .OR. HasSafeJoinPredicates(query, SqlAliasScope{aliases}, query:TableList:Count > 2)

    PRIVATE STATIC METHOD PrepareDmlSources(sourceContext AS FoxSelectContext, ;
        targetInfo AS SqlDmlTargetInfo, commandName AS STRING, derivedPrefix AS STRING, ;
        whereClause AS SqlExpressionContext, derivedScope AS SqlDerivedTableScope, ;
        sourceWorkAreaScope AS SqlSourceWorkAreaScope, aliases OUT Dictionary<STRING,STRING>, ;
        hasVolatileExpressions OUT LOGIC, update := NULL AS FoxUpdateContext) AS SqlDmlSources
        aliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
        hasVolatileExpressions := !HasStableDmlExpressions(sourceContext, whereClause, update)

        targetInfo:Target := OpenWriteTarget(targetInfo:TargetArea, commandName)
        IF targetInfo:Target == NULL
            THROW Error{"Could not open " + commandName + " target table: " + targetInfo:TargetArea}
        ENDIF
        VAR actualTarget := targetInfo:Target:Alias
        targetInfo:TargetArea := actualTarget
        aliases[targetInfo:TargetAlias] := actualTarget

        IF sourceContext == NULL
            RETURN NULL
        ENDIF

        IF targetInfo:TargetSourceIndex >= 0
            sourceContext:TableList[targetInfo:TargetSourceIndex] := actualTarget
            sourceContext:TableAliases[targetInfo:TargetAlias] := actualTarget
        ENDIF
        derivedScope:Materialize(derivedPrefix, FALSE, ;
            { query => SqlEngine.ExpandDatabaseViews(query, HashSet<STRING>{StringComparer.OrdinalIgnoreCase}) }, ;
            commandName + " derived table did not produce a result cursor")

        LOCAL reservedWorkAreas := IIF(targetInfo:TargetSourceIndex < 0, <STRING>{targetInfo:TargetArea}, NULL) AS IEnumerable<STRING>
        VAR updateStorage := IIF(commandName == "UPDATE", SqlDatabaseAdapter.CursorStorage(targetInfo:Target), NULL)
        sourceWorkAreaScope:OpenDuplicateSources(reservedWorkAreas, FALSE, targetInfo:TargetSourceIndex, updateStorage)

        FOR LOCAL sourceIndex := 0 AS INT TO sourceContext:TableList:Count - 1
            VAR sourceName := (STRING)sourceContext:TableList[sourceIndex]
            IF sourceIndex != targetInfo:TargetSourceIndex
                sourceWorkAreaScope:OpenDmlSource(sourceName)
            ENDIF
        NEXT

        FOREACH VAR aliasEntry IN sourceContext:TableAliases
            aliases[aliasEntry:Key] := aliasEntry:Value
        NEXT
        IF targetInfo:TargetSourceIndex >= 0
            targetInfo:TargetArea := sourceContext:TableAliases[targetInfo:TargetAlias]
            aliases[targetInfo:TargetAlias] := targetInfo:TargetArea
        ENDIF

        // Single-table statements (including aliased single-table FROM target t) use the fast single-table path.
        IF sourceContext:TableList:Count == 1 .AND. targetInfo:TargetSourceIndex == 0
            RETURN NULL
        ENDIF

        VAR sources := SqlDmlSources{}
        sources:Context := sourceContext
        sources:TargetIndex := targetInfo:TargetSourceIndex
        sources:Rdds := SqlWorkarea.ResolveRdds(sourceContext:TableList)
        IF HasOuterJoin(sourceContext)
            sources:OuterState := CreateOuterJoinRuntimeState(sourceContext, sources:TargetIndex, NULL)
        ENDIF

        VAR previousWhere := sourceContext:WhereClause
        TRY
            // SET expressions can change the rows that qualify for a later target.
            sourceContext:WhereClause := NULL
            IF !hasVolatileExpressions .AND. whereClause != NULL .AND. !SqlExpressionAnalysis.Analyze(whereClause):ContainsSubquery
                VAR candidate := CandidatePredicate(whereClause, SqlAliasScope{aliases})
                IF sources:OuterState == NULL .OR. candidate == whereClause
                    sourceContext:WhereClause := candidate
                ENDIF
            ENDIF
            sources:Adaptive := !hasVolatileExpressions .AND. sourceContext:WhereClause == whereClause .AND. ;
                CanOptimizeDmlSources(sourceContext, targetInfo:Target, aliases, update)
            IF sourceContext:TableList:Count == 1
                // The target may supply a much smaller set of source keys.
                IF sources:Adaptive .AND. whereClause != NULL
                    RETURN sources
                ENDIF
                VAR table := sourceContext:TableList[0]
                VAR scope := SqlCorrelationScope.Create(sourceContext:TableAliases)
                scope:HasVolatileExpressions := hasVolatileExpressions
                VAR bitmaps := CollectJoinWhereBitmaps(sourceContext, TRUE, scope, OUT VAR _)
                sources:Records := CollectSingleJoinSourceRecords(table, TryGetJoinSourceBitmap(bitmaps, table, TRUE), TRUE)
            ELSEIF sources:TargetIndex >= 0
                // Keep FROM order. A right-only UPDATE target may have to be skipped.
                VAR firstOnly := whereClause == NULL .AND. !HasRightOrFullJoin(sourceContext)
                IF sources:Adaptive .AND. whereClause != NULL
                    // A target-only predicate gives the same answer for every matching source.
                    VAR tables := whereClause:GetTableDependencies(aliases)
                    firstOnly := tables:Count == 1 .AND. String.Equals(tables[0], actualTarget, StringComparison.OrdinalIgnoreCase)
                ENDIF
                sources:ByTarget := Dictionary<LONG, List<LONG[]>>{}
                BuildLeftJoinRows(sourceContext, TRUE, sources:OuterState, NULL, FALSE, ;
                    { row => sources:AddRow(row, firstOnly) }, TRUE, sources:Adaptive, hasVolatileExpressions)
            ELSE
                LOCAL emit := NULL AS System.Action<LONG[]>
                IF sources:Adaptive
                    // Without residuals the first tuple for a key wins for every target sharing it.
                    sources:Lookup := TryBindGroupedJoinKeys(whereClause, aliases, <STRING>{actualTarget}, ;
                        sourceContext:TableList, NULL, OUT VAR keys, TRUE)
                    IF whereClause == NULL .OR. sources:Lookup != NULL
                        sources:Rows := List<LONG[]>{}
                        emit := { row => sources:AddRow(row, TRUE, keys) }
                    ENDIF
                ENDIF
                VAR rows := BuildLeftJoinRows(sourceContext, TRUE, sources:OuterState, NULL, FALSE, emit, ;
                    TRUE, sources:Adaptive, hasVolatileExpressions)
                sources:Rows ??= rows
            ENDIF
            IF sources:Adaptive .AND. sources:Compacted
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.CompactDmlRows)
            ENDIF
        FINALLY
            sourceContext:WhereClause := previousWhere
        END TRY
        RETURN sources

    // Leave the first match positioned for UPDATE assignments. DELETE only
    // needs existence and records its matches before applying deletions.
    PRIVATE STATIC METHOD MatchDmlSource(sources AS SqlDmlSources, targetRdd AS IRdd, ;
        targetRecord AS LONG, whereClause AS SqlExpressionContext, plan AS SqlDmlPlan) AS LOGIC
        VAR matches := sources:Lookup?:FindMatches()
        IF sources:Rdds:Length == 1
            VAR records := matches ?? sources:Records
            IF whereClause == NULL .AND. !(plan IS SqlUpdatePlan)
                RETURN records:Count > 0
            ENDIF
            VAR firstSource := sources:Rdds[1]
            FOREACH VAR sourceRecord IN records
                SqlWorkarea.GoToChecked(firstSource, (DWORD)sourceRecord)
                IF EvaluateDmlWhere(targetRdd, targetRecord, whereClause, plan)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        ENDIF

        VAR rows := sources:Rows
        IF sources:ByTarget != NULL .AND. !sources:ByTarget:TryGetValue(targetRecord, OUT rows)
            RETURN FALSE
        ENDIF
        IF whereClause == NULL .AND. !(plan IS SqlUpdatePlan)
            RETURN rows:Count > 0
        ENDIF
        VAR count := IIF(matches != NULL, matches:Count, rows:Count)
        FOR LOCAL i := 0 AS INT TO count - 1
            VAR row := rows[IIF(matches != NULL, matches[i], i)]
            IF sources:TargetIndex >= 0 .AND. plan IS SqlUpdatePlan .AND. ;
               IsUnmatchedRightJoinTarget(sources:Context, sources:TargetIndex, row)
                LOOP
            ENDIF
            SqlEngine.PositionJoinSources(sources:Context:TableList, sources:Rdds, row, sources:OuterState)
            IF EvaluateDmlWhere(targetRdd, targetRecord, whereClause, plan)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    // Probe the larger input before the first physical join expands either side into tuples.
    PRIVATE STATIC METHOD ProbeDmlJoin(query AS FoxSelectContext, rdds AS IRdd[], scope AS SqlAliasScope, ;
        bitmaps AS Dictionary<STRING, RecordBitmap>, records AS List<LONG>[]) AS VOID
        VAR left := TryGetJoinSourceBitmap(bitmaps, query:TableList[0], TRUE)
        VAR right := TryGetJoinSourceBitmap(bitmaps, query:TableList[1], TRUE)
        VAR leftCount := left?:CountMatches() ?? (LONG)rdds[1]:RecCount
        VAR rightCount := right?:CountMatches() ?? (LONG)rdds[2]:RecCount
        VAR large := IIF(leftCount > rightCount, 1, 2)
        VAR small := IIF(large == 1, 2, 1)
        VAR count := Math.Max(leftCount, rightCount)
        IF !CanProbeJoinKeys(rdds[large], count, Math.Min(leftCount, rightCount))
            RETURN
        ENDIF
        VAR table := query:TableList[small - 1]
        records[small] := CollectSingleJoinSourceRecords(table, IIF(small == 1, left, right), TRUE)
        VAR input := SqlJoinLookupInput{query:Joins[0]:OnClause, query:WhereClause, query:TableAliases, ;
            <STRING>{query:TableList[large - 1]}, table}
        VAR lookup := TryCreateJoinHashLookup(input, records[small])
        IF lookup?:SingleKey != NULL
            records[large] := TryFilterJoinKeys(scope, lookup, rdds[large], rdds[small], count, IIF(large == 1, left, right))
        ENDIF
        RETURN

    // A join can skip unmatched targets, but successful DML stops at the last
    // physical WHERE candidate, even when that record is deleted or unmatched.
    PRIVATE STATIC METHOD LimitDmlTargets(records AS LONG, candidates AS RecordBitmap, matches AS IEnumerable<LONG>) AS RecordBitmap
        VAR last := candidates?:LastMatch() ?? records
        IF last == 0
            RETURN candidates
        ENDIF
        VAR result := RecordBitmap{}{Length := records}
        FOREACH VAR rec IN matches
            IF candidates == NULL .OR. candidates:GetMatchState(rec) == RecordBitmap.RecordMatchState.Match
                result:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
            ENDIF
        NEXT
        result:SetMatchState(last, RecordBitmap.RecordMatchState.Match)
        RETURN result

    PRIVATE STATIC METHOD DmlSourceRecords(sources AS SqlDmlSources, target AS IRdd, scope AS SqlAliasScope, ;
        lookup AS SqlJoinHashLookup, pair AS SqlEqualityKeyFieldPair, sourceCount AS LONG) AS IList<LONG>
        VAR bitmap := sources:SourceBitmap
        IF pair != NULL
            VAR rows := TryFilterJoinKeys(scope, lookup, sources:Rdds[1], target, sourceCount, bitmap, ;
                SqlEqualityKeyFieldPair{pair:InnerField, pair:OuterField})
            IF rows != NULL
                RETURN rows
            ENDIF
        ENDIF
        // Without a selective bitmap the hash builder can scan the source once.
        RETURN IIF(bitmap == NULL, NULL, MaterializeCandidateRecordList(sources:Context:TableList[0], bitmap, 0, TRUE))

    PRIVATE STATIC METHOD JoinedDmlCandidates(sources AS SqlDmlSources, target AS SqlDmlTargetInfo, ;
        whereClause AS SqlExpressionContext, aliases AS Dictionary<STRING,STRING>, plan AS SqlDmlPlan, records AS LONG) AS RecordBitmap
        VAR rdd := target:Target
        IF sources:ByTarget != NULL
            IF sources:Adaptive .AND. sources:ByTarget:Count < (records >> 1)
                RETURN LimitDmlTargets(records, NULL, sources:ByTarget:Keys)
            ENDIF
            RETURN NULL
        ENDIF

        VAR candidates := DmlCandidates(rdd, whereClause, records, aliases, plan, target, sources)
        whereClause := plan:CandidateClause
        IF sources:Rdds:Length == 1 .AND. sources:Records == NULL
            VAR targetCount := candidates?:CountMatches() ?? records
            VAR sourceCount := sources:SourceBitmap?:CountMatches() ?? (LONG)sources:Rdds[1]:RecCount
            VAR table := sources:Context:TableList[0]
            IF targetCount == 0 .OR. sourceCount == 0
                sources:Records := List<LONG>{}
                RETURN candidates
            ENDIF
            IF whereClause != NULL .AND. SparseJoinKeys(sourceCount, targetCount)
                // Finish all reads of the small target key set and source probes before any writes.
                VAR input := SqlJoinLookupInput{NULL, whereClause, aliases, <STRING>{target:TargetArea}, table}
                VAR lookup := TryCreateJoinHashLookup(input, NULL, TRUE, ;
                    { => CollectSingleJoinSourceRecords(target:TargetArea, candidates, TRUE) }, ;
                    { keys, pair => DmlSourceRecords(sources, rdd, plan:OuterScope:AliasScope, keys, pair, sourceCount) })
                IF lookup != NULL
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
                    sources:Lookup := lookup
                    RETURN candidates
                ENDIF
            ENDIF
            sources:Records := CollectSingleJoinSourceRecords(table, sources:SourceBitmap, TRUE)
            IF sources:Records:Count == 0 .OR. targetCount <= MaxNestedLoopPairs / sources:Records:Count
                RETURN candidates
            ENDIF
        ENDIF

        sources:Lookup := TryCreateDmlSourceLookup(sources, target, whereClause, aliases, plan, candidates)
        IF sources:Adaptive .AND. sources:Lookup?:SingleKey != NULL
            VAR matches := TryFilterJoinKeys(plan:OuterScope:AliasScope, sources:Lookup, rdd, sources:Rdds[1], ;
                candidates?:CountMatches() ?? records)
            IF matches != NULL
                RETURN LimitDmlTargets(records, candidates, matches)
            ENDIF
        ENDIF
        RETURN candidates

    PRIVATE STATIC METHOD TryCreateDmlSourceLookup(sources AS SqlDmlSources, target AS SqlDmlTargetInfo, ;
        whereClause AS SqlExpressionContext, aliases AS Dictionary<STRING,STRING>, plan AS SqlDmlPlan, ;
        candidates AS RecordBitmap) AS SqlJoinHashLookup
        IF whereClause == NULL .OR. sources:TargetIndex >= 0 .OR. sources:Count == 0
            RETURN NULL
        ENDIF
        VAR outerTables := List<STRING>{1}
        outerTables:Add(target:TargetArea)
        IF sources:Records != NULL
            IF sources:Rdds[1] == target:Target
                RETURN NULL
            ENDIF
            VAR input := SqlJoinLookupInput{NULL, whereClause, aliases, outerTables, sources:Context:TableList[0]}
            VAR lookup := TryCreateJoinHashLookup(input, sources:Records)
            IF lookup != NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
            ENDIF
            RETURN lookup
        ENDIF

        IF sources:Lookup != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinedDmlHashLookups)
            RETURN sources:Lookup
        ENDIF
        // Index the combinations by ordinal, preserving duplicates and first-match order.
        VAR targetCount := IIF(candidates != NULL, candidates:CountMatches(), (LONG)target:Target:RecCount)
        IF targetCount <= 1 .OR. targetCount <= MaxNestedLoopPairs / sources:Count .OR. ;
           !IsSafeEarlyExitPredicate(whereClause, plan:OuterScope:AliasScope) .OR. ;
           !(target:Target IS Workarea VAR targetArea) .OR. targetArea:HasRelations
            RETURN NULL
        ENDIF
        FOREACH VAR source IN sources:Rdds
            IF source == target:Target .OR. !(source IS Workarea VAR area) .OR. area:HasRelations
                RETURN NULL
            ENDIF
        NEXT
        VAR joined := TryCreateGroupedJoinHashLookup(whereClause, aliases, sources:Context, sources:Rdds, ;
            outerTables, sources:Context:TableList, NULL, sources:Rows, sources:OuterState)
        IF joined != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinedDmlHashLookups)
        ENDIF
        RETURN joined

    // Only the target is checked after write callbacks. A secondary alias may have been reopened.
    PRIVATE STATIC METHOD DmlEvaluationContext(plan AS SqlDmlPlan, target AS IRdd) AS SqlExpressionEvaluationContext
        VAR scope := plan:OuterScope
        VAR context := SqlExpressionEvaluationContext{scope:AliasScope, NULL, plan:SubqueryResults, NULL, scope:NullExtendedTables}
        IF target != NULL .AND. !plan:HasWhereSubquery .AND. CanOptimizeSubqueries(scope) .AND. ;
           DbTransactionManager.CurrentLevel == 0 .AND. CanBindSubquerySource(target) .AND. ;
           target IS IDbTransactableRdd VAR tx .AND. !tx:AutoEnlist .AND. ;
           target IS IDbWriteRules VAR rules .AND. !rules:HasWriteRules
            context:DirectFieldScope := scope:AliasScope
        ENDIF
        RETURN context

    PRIVATE STATIC METHOD PrepareDmlWhere(whereClause AS SqlExpressionContext, plan AS SqlDmlPlan, ;
        evaluationContext AS SqlExpressionEvaluationContext, hasSetSubquery := FALSE AS LOGIC) AS VOID
        IF whereClause == NULL
            RETURN
        ENDIF
        IF plan:HasWhereSubquery
            IF hasSetSubquery
                THROW Error{"VFP UPDATE cannot combine a SET subquery with a WHERE subquery"}
            ENDIF
            SqlEngine.ValidateNestedSubqueries(whereClause, plan:OuterScope)
            plan:HasCorrelatedSubquery := SqlEngine.HasCorrelatedInSubquery(whereClause, plan:OuterScope)
            VAR mode := IIF(plan:HasCorrelatedSubquery .OR. plan IS SqlUpdatePlan, ;
                SqlSubqueryPreparationMode.DeferCorrelated, SqlSubqueryPreparationMode.ExecuteImmediately)
            plan:WhereNeedsSubqueryRefresh := SqlEngine.PrepareSubqueryExpression(whereClause, plan:OuterScope, ;
                mode, plan:SubqueryResults)
        ENDIF
        IF !hasSetSubquery .AND. !plan:WhereNeedsSubqueryRefresh .AND. CanOptimizeSubqueries(plan:OuterScope)
            VAR candidate := CandidatePredicate(whereClause, plan:OuterScope:AliasScope, plan:SubqueryResults, ;
                plan:OuterScope:AliasScope:Count == 1)
            IF evaluationContext:NullExtendedTables == NULL .OR. candidate == whereClause
                plan:CandidateClause := candidate
            ENDIF
        ENDIF
        plan:WherePlan := SqlExpressionExecutor.CompilePredicate(whereClause, evaluationContext)
        RETURN

    PRIVATE STATIC METHOD DmlCandidates(targetRdd AS IRdd, whereClause AS SqlExpressionContext, ;
        recordCount AS LONG, aliases AS Dictionary<STRING,STRING>, plan AS SqlDmlPlan, ;
        joinedTarget := NULL AS SqlDmlTargetInfo, sources := NULL AS SqlDmlSources) AS RecordBitmap
        VAR candidate := plan:CandidateClause
        IF candidate != NULL
            VAR predicate := IIF(whereClause == candidate, plan:WherePlan, NULL)
            VAR wasBof := targetRdd:BoF
            VAR wasEof := targetRdd:EoF
            VAR savedRecord := (LONG)targetRdd:RecNo
            VAR savedDeleted := SetDeleted()
            LOCAL bitmap AS RecordBitmap
            TRY
                // Collect physical candidates. NextVisibleTarget applies SET DELETED after positioning.
                SetDeleted(FALSE)
                IF joinedTarget == NULL
                    bitmap := SingleTableCandidates(candidate, predicate, aliases, targetRdd, recordCount)
                ELSE
                    VAR counts := Dictionary<STRING, LONG>{StringComparer.OrdinalIgnoreCase}
                    counts[joinedTarget:TargetArea] := recordCount
                    VAR deferred := sources:Rdds:Length == 1 .AND. sources:Records == NULL
                    IF deferred
                        counts[sources:Context:TableList[0]] := (LONG)sources:Rdds[1]:RecCount
                    ENDIF
                    VAR candidates := QueryOptimizer.OptimizeMultiTableQuery(candidate, aliases, counts, TRUE, FALSE, predicate)
                    IF deferred
                        sources:SourceBitmap := TryGetJoinSourceBitmap(candidates:CandidateBitmaps, sources:Context:TableList[0], TRUE)
                    ENDIF
                    IF !candidates:CandidateBitmaps:TryGetValue(joinedTarget:TargetArea, OUT bitmap)
                        RETURN NULL
                    ENDIF
                ENDIF
            FINALLY
                SetDeleted(savedDeleted)
                // BOF can point to a different first record while deleted rows are visible.
                IF wasBof != targetRdd:BoF .OR. wasEof != targetRdd:EoF .OR. savedRecord != targetRdd:RecNo
                    VAR wasFound := targetRdd:Found
                    SqlEngine.RestoreRecordPosition(targetRdd, savedRecord, wasBof, wasEof)
                    targetRdd:Found := wasFound
                ENDIF
            END TRY
            IF !bitmap:IsAllMatch()
                RETURN bitmap
            ENDIF
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD NextVisibleTarget(targetRdd AS IRdd, candidates AS RecordBitmap, ;
        recordCount AS LONG, respectDeleted AS LOGIC, recordNumber REF LONG) AS LOGIC
        DO WHILE recordNumber < recordCount
            // Keep the last examined row even when the bitmap is exhausted.
            VAR nextRecord := recordNumber + 1
            IF candidates != NULL
                nextRecord := candidates:NextMatch(nextRecord)
                IF nextRecord <= 0
                    RETURN FALSE
                ENDIF
            ENDIF
            recordNumber := nextRecord
            IF SqlEngine.PositionVisibleSqlRecord(targetRdd, recordNumber, respectDeleted)
                RETURN TRUE
            ENDIF
        ENDDO
        RETURN FALSE

    INTERNAL STATIC METHOD OpenWriteTarget(name AS STRING, commandName AS STRING) AS IRdd
        IF !SqlDatabaseAdapter.OpenTable(name, FALSE, OUT VAR actual)
            IF SqlDatabaseAdapter.OpenSourcesOnly
                THROW Error{"Missing " + commandName + " target"}
            ENDIF
            RETURN NULL
        ENDIF
        VAR target := SqlWorkarea.GetRddRequired(actual, commandName)
        IF SqlDatabaseAdapter.OpenSourcesOnly
            SqlTableDriver.Resolve(target:Driver)
            IF (LOGIC)target:Info(DBI_ISREADONLY, NULL)
                THROW Error{"Read-only SQL target: " + name}
            ENDIF
        ENDIF
        RETURN target

    // SQL acquires only the current row. An exclusive record lock would
    // release other locks that belong to the caller.
    PRIVATE STATIC METHOD WriteDmlRecord(rdd AS IRdd, assignments AS System.Action) AS VOID
        VAR rules := rdd ASTYPE IDbWriteRules
        IF rules == NULL .AND. !SqlDatabaseAdapter.OpenSourcesOnly
            // Preserve FoxPro's procedural callbacks for legacy drivers.
            DbAutoLock()
            TRY
                IF assignments != NULL
                    assignments()
                ELSEIF !DbDelete()
                    SqlWorkarea.ThrowRddError("DELETE", rdd:Alias)
                ENDIF
            FINALLY
                DbAutoUnLock()
            END TRY
            RETURN
        ENDIF
        VAR record := rdd:RecNo
        VAR acquire := rdd:Shared .AND. !(LOGIC)rdd:RecInfo(DBRI_LOCKED, NULL, NULL) .AND. ;
            !(LOGIC)rdd:Info(DBI_ISFLOCK, NULL)
        RuntimeState.LastRddError := NULL
        IF acquire
            VAR info := DbLockInfo{}
            info:Method := DbLockInfo.LockMethod.Multiple
            info:RecId := record
            IF !rdd:Lock(REF info)
                VAR failure := Error{"Record is in use by another user: " + rdd:Alias}
                failure:SubCode := 130u
                failure:Gencode := Gencode.EG_LOCK
                THROW failure
            ENDIF
        ENDIF
        LOCAL writeFailure := NULL AS Exception
        TRY
            IF assignments == NULL
                IF !rdd:Delete() .OR. !rdd:GoCold()
                    SqlWorkarea.ThrowRddError("DELETE", rdd:Alias)
                ENDIF
            ELSEIF rules == NULL
                assignments()
                IF !rdd:GoCold()
                    SqlWorkarea.ThrowRddError("UPDATE", rdd:Alias)
                ENDIF
            ELSEIF !rules:EditRecord(assignments)
                SqlWorkarea.ThrowRddError("UPDATE", rdd:Alias)
            ENDIF
        CATCH failure AS Exception
            writeFailure := failure
            THROW
        FINALLY
            IF acquire
                UnlockWrittenRecord(rdd, record, writeFailure)
            ENDIF
        END TRY
        RETURN

    PRIVATE STATIC METHOD UnlockWrittenRecord(rdd AS IRdd, record AS DWORD, writeFailure AS Exception) AS VOID
        TRY
            IF !rdd:UnLock(record)
                SqlWorkarea.ThrowRddError("Unlock DML target", rdd:Alias)
            ENDIF
        CATCH cleanup AS Exception
            IF writeFailure != NULL
                THROW AggregateException{"DML write and unlock failed", writeFailure, cleanup}
            ENDIF
            THROW
        END TRY
        RETURN

    INTERNAL STATIC METHOD CheckWriteTarget(rdd AS IRdd, expectedRecord := 0 AS LONG) AS VOID
        IF rdd:Area == 0 .OR. !Object.ReferenceEquals(RuntimeState.Workareas:GetRDD(rdd:Area), rdd) .OR. ;
            (expectedRecord > 0 .AND. rdd:RecNo != expectedRecord)
            THROW Error{"SQL write target changed during evaluation"}
        ENDIF
        SqlWorkarea.SelectAreaFast(rdd:Area)
        RETURN

    PRIVATE STATIC METHOD PositionDmlTarget(targetRdd AS IRdd, targetRecord AS LONG) AS VOID
        CheckWriteTarget(targetRdd)
        IF (LONG)targetRdd:RecNo != targetRecord
            SqlWorkarea.GoToChecked(targetRdd, (DWORD)targetRecord)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD EvaluateDmlWhere(targetRdd AS IRdd, targetRecord AS LONG, ;
        whereClause AS SqlExpressionContext, plan AS SqlDmlPlan) AS LOGIC
        IF whereClause == NULL
            RETURN TRUE
        ENDIF
        PositionDmlTarget(targetRdd, targetRecord)
        IF plan:WhereNeedsSubqueryRefresh
            SqlEngine.PrepareSubqueryExpression(whereClause, plan:OuterScope, SqlSubqueryPreparationMode.RefreshCorrelated, ;
                plan:SubqueryResults)
        ENDIF
        VAR matches := plan:WherePlan:Evaluate() == SqlTriState.True
        CheckWriteTarget(targetRdd)
        RETURN matches

END CLASS
END NAMESPACE
