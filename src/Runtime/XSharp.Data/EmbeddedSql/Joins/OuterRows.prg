//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlJoinPredicateBundle
    INTERNAL Plans AS List<SqlJoinPredicate>
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL ChildScope AS SqlCorrelationScope
END CLASS

// The flat join may start streaming after a materialized prefix. Both paths use
// the same source order, bound predicates and null-extension state.
INTERNAL SEALED CLASS SqlFlatJoin
    INTERNAL Query AS FoxSelectContext
    INTERNAL Names AS STRING[]
    INTERNAL Rdds AS IRdd[]
    INTERNAL Predicates AS SqlJoinPredicateBundle
    INTERNAL State AS SqlOuterJoinRuntimeState
    INTERNAL WhereKeys AS SqlExpressionContext
    INTERNAL Bitmaps AS Dictionary<STRING, RecordBitmap>
    INTERNAL FirstRecords AS List<LONG>
    INTERNAL Adaptive AS LOGIC
    PRIVATE _recordedPrefilter AS LOGIC

    INTERNAL METHOD RecordPrefilter(prefiltered AS LOGIC, hasLookup AS LOGIC) AS VOID
        IF !SELF:_recordedPrefilter .AND. prefiltered .AND. hasLookup
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.WherePrefilteredJoins)
            SELF:_recordedPrefilter := TRUE
        ENDIF
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    INTERNAL STATIC METHOD BuildLeftJoinRows(selectCtx AS FoxSelectContext, physicalRecordOrder AS LOGIC, ;
        runtimeState := NULL AS SqlOuterJoinRuntimeState, ;
        outerScope := NULL AS SqlCorrelationScope, allowStreaming := FALSE AS LOGIC, ;
        emit := NULL AS Action<LONG[]>, allowReorder := TRUE AS LOGIC, dmlCandidates := FALSE AS LOGIC, ;
        hasVolatileExpressions := FALSE AS LOGIC) AS SqlTupleRows
        LOCAL rows := SqlTupleRows{} AS SqlTupleRows
        IF selectCtx:TableList:Count == 0
            RETURN rows
        ENDIF
        IF selectCtx:Joins:Count != selectCtx:TableList:Count - 1
            THROW Error{"JOIN execution requires an ordered FROM source list"}
        ENDIF
        VAR childScope := SqlCorrelationScope.Create(selectCtx:TableAliases, runtimeState?:NullExtendedTables, outerScope)
        IF hasVolatileExpressions
            childScope:HasVolatileExpressions := TRUE
        ENDIF
        allowStreaming := allowStreaming .AND. !childScope:HasVolatileExpressions
        IF selectCtx:HasNestedJoinGroups
            RETURN BuildGroupedJoinRows(selectCtx, physicalRecordOrder, runtimeState, childScope, allowStreaming, emit)
        ENDIF

        LOCAL tableCount := selectCtx:TableList:Count AS INT
        LOCAL tableNames := STRING[]{tableCount} AS STRING[]
        LOCAL tableRdds := IRdd[]{tableCount} AS IRdd[]
        FOR LOCAL i := 0 AS INT TO tableCount - 1
            VAR tableName := (STRING)selectCtx:TableList[i]
            tableNames[i + 1] := tableName
            tableRdds[i + 1] := SqlWorkarea.GetRddRequired(tableName, "JOIN source")
        NEXT
        LOCAL hasOuter := HasOuterJoin(selectCtx) AS LOGIC
        VAR joinBundle := CompileJoinPredicatePlans(selectCtx, runtimeState, childScope, !physicalRecordOrder)
        VAR canStream := allowStreaming .AND. CanStreamJoin(selectCtx, tableRdds, joinBundle:ChildScope)
        LOCAL input := NULL AS ISqlSelectRowSource
        VAR adaptive := !physicalRecordOrder .AND. outerScope == NULL .AND. !hasOuter .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. ;
            !childScope:HasVolatileExpressions .AND. CanFilterJoinSources(selectCtx) .AND. StableJoinSources(selectCtx) .AND. ;
            (canStream .OR. (HasStableJoinExpressions(selectCtx) .AND. ;
                HasSafeJoinPredicates(selectCtx, joinBundle:ChildScope:AliasScope, TRUE)))
        VAR whereBitmaps := CollectJoinWhereBitmaps(selectCtx, physicalRecordOrder, joinBundle:ChildScope, ;
            OUT VAR whereKeys, adaptive .OR. dmlCandidates)
        LOCAL indexed := NULL AS LOGIC[]
        VAR firstStream := tableCount
        LOCAL scope := NULL AS SqlAliasScope
        IF canStream
            scope := runtimeState:DirectFieldScope
            IF !adaptive .OR. scope == NULL .OR. !IsSafeEarlyExitPredicate(selectCtx:WhereClause, scope)
                scope := NULL
            ENDIF
            firstStream := FirstStreamingStep(selectCtx, whereKeys, scope, OUT indexed)
        ENDIF
        VAR written := selectCtx
        LOCAL order := NULL AS SqlJoinOrder
        IF allowReorder .AND. firstStream == 0 .AND. scope != NULL .AND. !selectCtx:IsForce
            order := ChooseJoinOrder(selectCtx, tableRdds, whereBitmaps, scope)
            IF order != NULL
                selectCtx := ApplyJoinOrder(written, order, joinBundle)
                // A reversed edge can expose an index that requires a materialized prefix.
                IF FirstStreamingStep(selectCtx, whereKeys, scope, OUT indexed) != 0
                    RETURN BuildLeftJoinRows(written, FALSE, runtimeState, NULL, TRUE, NULL, FALSE)
                ENDIF
                tableNames := selectCtx:TableList:ToArray()
                tableRdds := SqlWorkarea.ResolveRdds(selectCtx:TableList)
            ENDIF
        ENDIF
        LOCAL sourceRecords := List<LONG>[]{tableCount} AS List<LONG>[]
        VAR firstBitmap := TryGetJoinSourceBitmap(whereBitmaps, tableNames[1], TRUE)
        LOCAL hasPrefilteredSource := firstBitmap != NULL AS LOGIC
        IF dmlCandidates
            ProbeDmlJoin(selectCtx, tableRdds, joinBundle:ChildScope:AliasScope, whereBitmaps, sourceRecords)
        ENDIF
        sourceRecords[1] ??= CollectSingleJoinSourceRecords(tableNames[1], firstBitmap, physicalRecordOrder)

        VAR sources := SqlFlatJoin{}{Query := selectCtx, Names := tableNames, Rdds := tableRdds, ;
            Predicates := joinBundle, State := runtimeState, WhereKeys := whereKeys, Bitmaps := whereBitmaps, ;
            FirstRecords := sourceRecords[1], Adaptive := adaptive}
        VAR nullableInputs := FALSE

        IF firstStream > 0
            FOREACH VAR firstRecord IN sourceRecords[1]
                VAR row := LONG[]{tableCount}
                row[1] := firstRecord
                rows:Add(row)
            NEXT
        ENDIF

        FOR LOCAL joinIndex := 0 AS INT TO selectCtx:Joins:Count - 1
            VAR joinContext := selectCtx:Joins[joinIndex]
            LOCAL rightSourceIndex := joinIndex + 1 AS INT
            VAR rightTableName := tableNames[joinIndex + 2]
            VAR isCrossJoin := joinContext:Kind == FoxSelectJoinKind.Cross
            VAR preserveLeft := joinContext:Kind == FoxSelectJoinKind.Left .OR. joinContext:Kind == FoxSelectJoinKind.Full
            VAR preserveRight := joinContext:Kind == FoxSelectJoinKind.Right .OR. joinContext:Kind == FoxSelectJoinKind.Full
            VAR outOfScopeTargets := BuildOutOfScopeJoinSnapshotTargets(selectCtx, joinIndex, runtimeState)
            VAR rightBitmap := TryGetJoinSourceBitmap(whereBitmaps, rightTableName, !hasOuter)
            IF rightBitmap != NULL
                hasPrefilteredSource := TRUE
            ENDIF

            IF joinIndex > firstStream
                input := DeferredJoinStep(input, sources, rightSourceIndex, rightBitmap, ;
                    indexed != NULL .AND. indexed[rightSourceIndex], hasPrefilteredSource)
                LOOP
            ENDIF

            LOCAL rightRecords := NULL AS List<LONG>
            IF physicalRecordOrder .OR. isCrossJoin .OR. preserveRight
                rightRecords := GetOrCollectJoinSourceRecords(sourceRecords, rightSourceIndex, rightTableName, rightBitmap, physicalRecordOrder)
            ENDIF

            VAR rightRdd := tableRdds[joinIndex + 2]
            LOCAL rightEstCount := IIF(rightRecords != NULL, rightRecords:Count, ;
                IIF(rightBitmap != NULL, rightBitmap:CountMatches(), (LONG)rightRdd:RecCount)) AS LONG
            // Only the first join has one physical source for all sampled outer keys.
            LOCAL getOuterRecords := NULL AS Func<IList<LONG>>
            IF adaptive .AND. joinIndex == 0 .AND. runtimeState?:DirectFieldScope != NULL
                getOuterRecords := { => sourceRecords[1] }
            ENDIF
            VAR lookup := TryCreateStepJoinLookup(selectCtx, nullableInputs, joinIndex, physicalRecordOrder, ;
                IIF(outOfScopeTargets == NULL, whereKeys, NULL), IIF(joinIndex == 0, sourceRecords[1]:Count, rows:Count), rightEstCount, ;
                rightRecords, rightBitmap, getOuterRecords, ;
                { => GetOrCollectJoinSourceRecords(sourceRecords, rightSourceIndex, rightTableName, rightBitmap, physicalRecordOrder) }, ;
                runtimeState, joinBundle:ChildScope)
            RegisterJoinLookup(lookup, selectCtx)
            nullableInputs := nullableInputs .OR. preserveLeft .OR. preserveRight
            sources:RecordPrefilter(hasPrefilteredSource, lookup:HasLookup)

            IF !lookup:HasLookup .AND. rightRecords == NULL
                rightRecords := GetOrCollectJoinSourceRecords(sourceRecords, rightSourceIndex, rightTableName, rightBitmap, physicalRecordOrder)
            ENDIF

            IF joinIndex == firstStream
                input := IIF(joinIndex == 0, SqlSelectOuterRows{tableRdds[1], sourceRecords[1]}, ;
                    SqlSelectOuterRows{selectCtx:TableList, runtimeState, rows, rightSourceIndex})
                VAR firstStep := SqlSelectStreamingJoinRows{input, selectCtx, tableRdds, rightSourceIndex, ;
                    joinContext:Kind, joinBundle:Plans[joinIndex]?:Plan, runtimeState}
                firstStep:IndexLookup := lookup:IndexLookup
                firstStep:HashLookup := lookup:HashLookup
                firstStep:Temporary := lookup:Temporary
                firstStep:RightRecords := rightRecords
                input := firstStep
                LOOP
            ENDIF

            VAR output := IIF(rightSourceIndex == tableCount - 1, emit, NULL)
            rows := MaterializeJoinStep(sources, rows, joinIndex, lookup, rightRecords, outOfScopeTargets, ;
                output, dmlCandidates)
        NEXT
        IF input != NULL
            IF order != NULL
                IF order:Restore
                    VAR stream := input ASTYPE IDisposable
                    IF !RestoreJoinOrder(input, written:TableList, rows, tableRdds[1], sourceRecords[1])
                        rows:Dispose()
                        stream?:Dispose()
                        // Nothing was emitted. Retry the original stream once, without speculation.
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinOrderFallbacks)
                        RETURN BuildLeftJoinRows(written, FALSE, runtimeState, NULL, TRUE, NULL, FALSE)
                    ENDIF
                    stream?:Dispose()
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinOrderRestores)
                    input := SqlSelectOuterRows{written:TableList, runtimeState, rows}
                ENDIF
                IF order:Sources[1] != 1
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinDriverChanges)
                ENDIF
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinReorders)
            ENDIF
            runtimeState:OuterJoinRows := input
            IF tableCount == 2
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.StreamingOuterJoins)
            ELSE
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.StreamingMultiTableJoins)
            ENDIF
            RETURN NULL
        ENDIF
        runtimeState?:ResetNullState(selectCtx:TableList)
        RETURN rows

    PRIVATE STATIC METHOD DeferredJoinStep(input AS ISqlSelectRowSource, sources AS SqlFlatJoin, ;
        rightSourceIndex AS INT, rightBitmap AS RecordBitmap, canSeek AS LOGIC, prefiltered AS LOGIC) AS SqlSelectStreamingJoinRows
        VAR selectCtx := sources:Query
        VAR tableRdds := sources:Rdds
        VAR runtimeState := sources:State
        VAR joinContext := selectCtx:Joins[rightSourceIndex - 1]
        VAR predicatePlan := sources:Predicates:Plans[rightSourceIndex - 1]
        VAR rightTableName := sources:Names[rightSourceIndex + 1]
        VAR step := SqlSelectStreamingJoinRows{input, selectCtx, tableRdds, rightSourceIndex, ;
            joinContext:Kind, predicatePlan?:Plan, runtimeState}
        IF !canSeek
            step:RightRecords := CollectSingleJoinSourceRecords(rightTableName, rightBitmap, FALSE)
        ENDIF
        step:PrepareRight := { current, hasLeft =>
            IF hasLeft
                VAR leftTables := selectCtx:TableList:GetRange(0, rightSourceIndex)
                IF canSeek
                    PrepareStreamingIndex(current, selectCtx, joinContext:OnClause, sources:WhereKeys, leftTables, ;
                        sources:FirstRecords, rightTableName, tableRdds[rightSourceIndex + 1], rightBitmap, runtimeState)
                ELSE
                    current:HashLookup := BuildStreamingHash(selectCtx, joinContext:OnClause, sources:WhereKeys, ;
                        leftTables, rightTableName, current:RightRecords, runtimeState)
                ENDIF
                IF current:HashLookup == NULL .AND. current:IndexLookup == NULL .AND. SqlTemporaryIndexStore.Enabled
                    current:Temporary := TemporaryJoin(sources:Predicates:ChildScope, selectCtx, joinContext:OnClause ?? sources:WhereKeys, ;
                        leftTables, <STRING>{rightTableName}, sources:FirstRecords:Count, current:RightRecords, runtimeState:NullExtendedTables)
                ENDIF
                IF sources:Adaptive .AND. !canSeek .AND. current:HashLookup?:SingleKey IS SqlEqualityKeyFieldPair VAR pair
                    VAR outerTable := pair:OuterTable
                    VAR outerRdd := current:FindFilterSource(outerTable, OUT VAR source)
                    IF outerRdd != NULL .AND. !current:TryFilterHash(source, outerTable)
                        VAR estimate := IIF(source IS SqlSelectOuterRows VAR first, first:FilterRecordCount, ;
                            TryGetJoinSourceBitmap(sources:Bitmaps, outerTable, TRUE)?:CountMatches() ?? (LONG)outerRdd:RecCount)
                        VAR matches := TryFilterJoinKeys(sources:Predicates:ChildScope:AliasScope, current:HashLookup, ;
                            outerRdd, tableRdds[rightSourceIndex + 1], estimate)
                        current:FilterSourceRecords(source, matches, rightSourceIndex > 2 .OR. sources:FirstRecords:Count > 1)
                    ENDIF
                ENDIF
                sources:RecordPrefilter(prefiltered, current:HashLookup != NULL .OR. current:IndexLookup != NULL)
            ENDIF
        }
        RETURN step

    PRIVATE STATIC METHOD MaterializeJoinStep(sources AS SqlFlatJoin, rows AS SqlTupleRows, joinIndex AS INT, ;
        lookup AS SqlJoinLookup, rightRecords AS List<LONG>, outOfScopeTargets AS List<KeyValuePair<STRING,LONG>>, ;
        output AS Action<LONG[]>, dmlCandidates AS LOGIC) AS SqlTupleRows
        VAR kind := sources:Query:Joins[joinIndex]:Kind
        VAR preserveLeft := kind == FoxSelectJoinKind.Left .OR. kind == FoxSelectJoinKind.Full
        VAR preserveRight := kind == FoxSelectJoinKind.Right .OR. kind == FoxSelectJoinKind.Full
        VAR predicatePlan := sources:Predicates:Plans[joinIndex]
        VAR rightTableName := sources:Names[joinIndex + 2]
        VAR rightRdd := sources:Rdds[joinIndex + 2]
        VAR joinedRows := SqlTupleRows{}
        USING VAR matchedRightRecords := IIF(preserveRight, SqlMatchedRecords{}, NULL)
        FOREACH VAR leftRow IN rows
            LOCAL foundMatch := FALSE AS LOGIC
            PositionJoinSources(sources:Names, sources:Rdds, leftRow, sources:State, joinIndex + 1)
            ApplyOutOfScopeJoinSnapshotTargets(outOfScopeTargets, sources:State)

            VAR matches := lookup:IndexLookup?:FindMatches() ?? lookup:HashLookup?:FindMatches() ?? lookup:Temporary?:FindMatches() ?? rightRecords
            FOREACH VAR rightRecord IN matches
                sources:State?:SetNullExtended(rightTableName, FALSE)
                SqlWorkarea.GoToChecked(rightRdd, (DWORD)rightRecord)

                IF kind == FoxSelectJoinKind.Cross .OR. MatchesOuterJoin(predicatePlan, sources:Predicates, outOfScopeTargets, sources:State)
                    // The DML consumer copies only rows it retains. Still evaluate every ON condition.
                    VAR joinedRow := IIF(dmlCandidates .AND. output != NULL, leftRow, CloneJoinRow(leftRow))
                    joinedRow[joinIndex + 2] := rightRecord
                    foundMatch := TRUE
                    matchedRightRecords?:Add(rightRecord)
                    AddJoinRow(joinedRows, joinedRow, output)
                ENDIF
            NEXT

            IF !foundMatch .AND. preserveLeft
                AddJoinRow(joinedRows, leftRow, output)
            ENDIF
        NEXT

        IF preserveRight
            AppendUnmatchedRightJoinRows(sources:Names:Length, joinIndex, rightRecords, ;
                matchedRightRecords, joinedRows, output)
        ENDIF
        rows:Dispose()
        lookup:HashLookup?:Dispose()
        RETURN joinedRows

    PRIVATE STATIC METHOD GetOrCollectJoinSourceRecords(sourceRecords AS List<LONG>[], sourceIndex AS INT, ;
        tableName AS STRING, candidateBitmap AS RecordBitmap, physicalRecordOrder AS LOGIC) AS List<LONG>
        IF sourceRecords[sourceIndex + 1] == NULL
            sourceRecords[sourceIndex + 1] := CollectSingleJoinSourceRecords(tableName, candidateBitmap, physicalRecordOrder)
        ENDIF
        RETURN sourceRecords[sourceIndex + 1]

    PRIVATE STATIC METHOD TryGetJoinSourceBitmap(whereBitmaps AS Dictionary<STRING, RecordBitmap>, ;
        tableName AS STRING, allowPrefilter AS LOGIC) AS RecordBitmap
        IF allowPrefilter .AND. whereBitmaps != NULL .AND. whereBitmaps:TryGetValue(tableName, OUT VAR bitmap)
            RETURN bitmap
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD PrepareStreamingIndex(step AS SqlSelectStreamingJoinRows, query AS FoxSelectContext, ;
        onClause AS SqlExpressionContext, whereKeys AS SqlExpressionContext, leftTables AS IList<STRING>, firstRecords AS List<LONG>, ;
        rightTable AS STRING, rightRdd AS IRdd, bitmap AS RecordBitmap, state AS SqlOuterJoinRuntimeState) AS VOID
        VAR count := IIF(bitmap != NULL, bitmap:CountMatches(), (LONG)rightRdd:RecCount)
        IF count == 0
            step:RightRecords := List<LONG>{}
            RETURN
        ENDIF

        VAR prefix := step:BufferLeft(count, firstRecords, OUT VAR estimate)
        LOCAL getRecords := { => IIF(bitmap == NULL, NULL, CollectSingleJoinSourceRecords(rightTable, bitmap, FALSE)) } AS Func<IList<LONG>>
        VAR input := SqlJoinLookupInput{onClause, whereKeys, query:TableAliases, leftTables, rightTable, NULL, state:DirectFieldScope}
        VAR keys := CollectJoinEquiKeys(input, OUT VAR _)
        VAR lookup := TrySelectJoinLookup(input, estimate, count, NULL, bitmap, getRecords, keys, query, NULL, FALSE, prefix)
        RegisterJoinLookup(lookup, query, TRUE)
        step:IndexLookup := lookup:IndexLookup
        step:HashLookup := lookup:HashLookup
        IF !lookup:HasLookup
            step:RightRecords := CollectSingleJoinSourceRecords(rightTable, bitmap, FALSE)
        ELSEIF step:IndexLookup != NULL .AND. prefix:HasContinuation .AND. estimate <= count .AND. !step:IndexLookup:PreferHash
            // A partial prefix can justify switching with the same keys later in this step.
            step:ProbeLimit := count
            step:RemainingCandidates := (INT64)count * 4
            step:BuildHash := { => TryCreateJoinHashLookup(input, getRecords(), FALSE, NULL, NULL, keys) }
        ENDIF
        // MoveNext already obtained the first tuple before calling PrepareRight.
        prefix:MoveNext()
        RETURN

    PRIVATE STATIC METHOD BuildStreamingHash(query AS FoxSelectContext, onClause AS SqlExpressionContext, ;
        whereKeys AS SqlExpressionContext, leftTables AS IList<STRING>, rightTable AS STRING, records AS List<LONG>, ;
        state AS SqlOuterJoinRuntimeState) AS SqlJoinHashLookup
        IF records:Count == 0
            RETURN NULL
        ENDIF
        VAR input := SqlJoinLookupInput{onClause, whereKeys, query:TableAliases, leftTables, rightTable, ;
            state:NullExtendedTables, state:DirectFieldScope}
        VAR lookup := TryCreateJoinHashLookup(input, records)
        IF lookup != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
        ENDIF
        RETURN lookup

    PRIVATE STATIC METHOD TryCreateStepJoinLookup(selectCtx AS FoxSelectContext, nullableInputs AS LOGIC, ;
        joinIndex AS INT, physicalRecordOrder AS LOGIC, whereKeys AS SqlExpressionContext, ;
        leftRowCount AS INT, rightEstCount AS LONG, rightRecords AS IList<LONG>, rightBitmap AS RecordBitmap, ;
        getOuterRecords AS Func<IList<LONG>>, getHashInnerRecords AS Func<IList<LONG>>, ;
        state AS SqlOuterJoinRuntimeState, childScope AS SqlCorrelationScope) AS SqlJoinLookup
        IF leftRowCount <= 0 .OR. rightEstCount <= 0 .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. childScope:HasVolatileExpressions
            RETURN SqlJoinLookup{}
        ENDIF
        IF physicalRecordOrder .AND. !RuntimeState.Optimize
            RETURN SqlJoinLookup{}
        ENDIF
        VAR onKeys := JoinCandidate(selectCtx:Joins[joinIndex]:OnClause, childScope, nullableInputs)
        IF onKeys == NULL .AND. whereKeys == NULL
            RETURN SqlJoinLookup{}
        ENDIF
        VAR outerTables := selectCtx:TableList:GetRange(0, joinIndex + 1)
        VAR rightTableName := selectCtx:TableList[joinIndex + 1]
        IF physicalRecordOrder
            // Preserve exact physical record order in hash buckets for DML statements.
            VAR hashInner := rightRecords ?? getHashInnerRecords?:Invoke()
            VAR physical := SqlJoinLookupInput{onKeys, whereKeys, selectCtx:TableAliases, ;
                outerTables, rightTableName, state?:NullExtendedTables}
            RETURN SqlJoinLookup{TryCreateJoinHashLookup(physical, hashInner)}
        ENDIF

        VAR input := SqlJoinLookupInput{onKeys, whereKeys, childScope:AliasScope, outerTables, rightTableName, ;
            state?:NullExtendedTables, state?:DirectFieldScope}
        VAR selected := TrySelectJoinLookup(input, leftRowCount, rightEstCount, rightRecords, rightBitmap, getHashInnerRecords, ;
            NULL, IIF(getOuterRecords != NULL, selectCtx, NULL), getOuterRecords)
        IF !selected:HasLookup .AND. SqlTemporaryIndexStore.Enabled
            selected:Temporary := TemporaryJoin(childScope, selectCtx, onKeys ?? whereKeys, outerTables, <STRING>{rightTableName}, ;
                leftRowCount, rightRecords ?? IIF(rightBitmap != NULL, getHashInnerRecords(), NULL), state?:NullExtendedTables)
        ENDIF
        RETURN selected

    // Only the final join may send rows directly to the consumer.
    PRIVATE STATIC METHOD AddJoinRow(rows AS SqlTupleRows, row AS LONG[], emit AS Action<LONG[]>) AS VOID
        IF emit == NULL
            rows:Add(row)
        ELSE
            emit(row)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD AppendUnmatchedRightJoinRows(tableCount AS INT, ;
        joinIndex AS INT, rightRecords AS IList<LONG>, matchedRightRecords AS SqlMatchedRecords, ;
        joinedRows AS SqlTupleRows, emit AS Action<LONG[]>) AS VOID
        FOREACH VAR rightRecord IN rightRecords
            IF matchedRightRecords:Contains(rightRecord)
                LOOP
            ENDIF
            VAR unmatchedRightRow := LONG[]{tableCount}
            unmatchedRightRow[joinIndex + 2] := rightRecord
            AddJoinRow(joinedRows, unmatchedRightRow, emit)
        NEXT
        RETURN
END CLASS

END NAMESPACE
