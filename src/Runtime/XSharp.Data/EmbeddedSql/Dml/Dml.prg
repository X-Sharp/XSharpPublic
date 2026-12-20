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
    INTERNAL CanUseBitmap := TRUE AS LOGIC
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL OuterScope AS SqlCorrelationScope

    INTERNAL CONSTRUCTOR(subqueryResults AS SqlSubqueryResultStore, outerScope AS SqlCorrelationScope)
        SELF:SubqueryResults := subqueryResults
        SELF:OuterScope := outerScope
        outerScope:IsDml := TRUE
        RETURN
END CLASS

INTERNAL CLASS SqlDmlSources
    INTERNAL Context AS FoxSelectContext
    INTERNAL TargetIndex AS INT
    INTERNAL Records AS List<LONG>
    INTERNAL Rows AS List<LONG[]>
    INTERNAL ByTarget AS Dictionary<LONG, List<LONG[]>>
    INTERNAL Rdds AS IRdd[]
    INTERNAL Lookup AS SqlJoinHashLookup
    INTERNAL OuterState AS SqlOuterJoinRuntimeState

    INTERNAL PROPERTY Count AS INT GET IIF(SELF:Records != NULL, SELF:Records:Count, ;
        IIF(SELF:ByTarget != NULL, SELF:ByTarget:Count, SELF:Rows:Count))

    INTERNAL METHOD AddTargetRow(row AS LONG[], firstOnly AS LOGIC) AS VOID
        VAR record := row[SELF:TargetIndex + 1]
        IF !SELF:ByTarget:TryGetValue(record, OUT VAR bucket)
            bucket := List<LONG[]>{1}
            SELF:ByTarget:Add(record, bucket)
        ELSEIF firstOnly
            RETURN
        ENDIF
        bucket:Add(row)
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

    PRIVATE STATIC METHOD PrepareDmlSources(sourceContext AS FoxSelectContext, ;
        targetInfo AS SqlDmlTargetInfo, commandName AS STRING, derivedPrefix AS STRING, ;
        whereClause AS SqlExpressionContext, derivedScope AS SqlDerivedTableScope, ;
        sourceWorkAreaScope AS SqlSourceWorkAreaScope, aliases OUT Dictionary<STRING,STRING>) AS SqlDmlSources
        aliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}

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
            IF whereClause != NULL .AND. previousWhere == NULL .AND. ;
               (sources:TargetIndex >= 0 .OR. !SqlExpressionAnalysis.Analyze(whereClause):ContainsSubquery)
                sourceContext:WhereClause := whereClause
            ENDIF
            IF sourceContext:TableList:Count == 1
                // The scan and hash join both consume physical record numbers directly.
                VAR table := sourceContext:TableList[0]
                VAR scope := SqlCorrelationScope.Create(sourceContext:TableAliases)
                VAR bitmaps := CollectJoinWhereBitmaps(sourceContext, TRUE, scope)
                sources:Records := CollectSingleJoinSourceRecords(table, TryGetJoinSourceBitmap(bitmaps, table, TRUE), TRUE)
            ELSEIF sources:TargetIndex >= 0
                // Keep FROM order. A right-only UPDATE target may have to be skipped.
                VAR firstOnly := whereClause == NULL .AND. !HasRightOrFullJoin(sourceContext)
                sources:ByTarget := Dictionary<LONG, List<LONG[]>>{}
                BuildLeftJoinRows(sourceContext, TRUE, sources:OuterState, NULL, FALSE, ;
                    { row => sources:AddTargetRow(row, firstOnly) })
            ELSE
                sources:Rows := BuildLeftJoinRows(sourceContext, TRUE, sources:OuterState)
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
        IF sources:Records != NULL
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

    PRIVATE STATIC METHOD TryCreateDmlSourceLookup(sources AS SqlDmlSources, target AS SqlDmlTargetInfo, ;
        whereClause AS SqlExpressionContext, aliases AS Dictionary<STRING,STRING>, plan AS SqlDmlPlan, ;
        candidates AS RecordBitmap) AS SqlJoinHashLookup
        IF whereClause == NULL .OR. sources:TargetIndex >= 0 .OR. sources:Count == 0 .OR. ;
           !plan:CanUseBitmap .OR. !RuntimeState.Optimize .OR. !SqlOptimizationsEnabled()
            RETURN NULL
        ENDIF
        VAR outerTables := List<STRING>{1}
        outerTables:Add(target:TargetArea)
        IF sources:Records != NULL
            IF sources:Rdds[1] == target:Target
                RETURN NULL
            ENDIF
            VAR lookup := TryCreateJoinHashLookup(NULL, whereClause, TRUE, aliases, outerTables, ;
                sources:Context:TableList[0], sources:Records)
            IF lookup != NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
            ENDIF
            RETURN lookup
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

    PRIVATE STATIC METHOD PrepareDmlWhere(whereClause AS SqlExpressionContext, plan AS SqlDmlPlan, ;
        evaluationContext AS SqlExpressionEvaluationContext, hasSetSubquery := FALSE AS LOGIC) AS VOID
        IF whereClause == NULL
            RETURN
        ENDIF
        IF SqlExpressionAnalysis.Analyze(whereClause):ContainsSubquery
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
        plan:CanUseBitmap := plan:CanUseBitmap .AND. !plan:WhereNeedsSubqueryRefresh .AND. ;
            SqlEngine.IsSafeForOuterBitmapPruning(whereClause, plan:OuterScope, plan:SubqueryResults)
        plan:WherePlan := SqlExpressionExecutor.CompilePredicate(whereClause, evaluationContext)
        RETURN

    PRIVATE STATIC METHOD DmlCandidates(targetRdd AS IRdd, whereClause AS SqlExpressionContext, ;
        recordCount AS LONG, aliases AS Dictionary<STRING,STRING>, plan AS SqlDmlPlan, ;
        joinedTarget := NULL AS SqlDmlTargetInfo) AS RecordBitmap
        IF joinedTarget != NULL .AND. joinedTarget:TargetSourceIndex >= 0
            // Targets in FROM already participate in source planning.
            RETURN NULL
        ENDIF
        IF whereClause != NULL .AND. plan:CanUseBitmap .AND. RuntimeState.Optimize .AND. SqlEngine.SqlOptimizationsEnabled()
            VAR wasBof := targetRdd:BoF
            VAR wasEof := targetRdd:EoF
            VAR savedRecord := (LONG)targetRdd:RecNo
            VAR savedDeleted := SetDeleted()
            LOCAL bitmap AS RecordBitmap
            TRY
                // Collect physical candidates. NextVisibleTarget applies SET DELETED after positioning.
                SetDeleted(FALSE)
                IF joinedTarget == NULL
                    bitmap := AdaptiveCandidates(whereClause, plan:WherePlan, aliases, targetRdd, recordCount) ?? ;
                        QueryOptimizer.OptimizeQuery(whereClause, recordCount, aliases, TRUE)
                ELSE
                    VAR counts := Dictionary<STRING, LONG>{StringComparer.OrdinalIgnoreCase}
                    counts[joinedTarget:TargetArea] := recordCount
                    VAR candidates := QueryOptimizer.OptimizeMultiTableQuery(whereClause, aliases, counts, TRUE, FALSE, plan:WherePlan)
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
