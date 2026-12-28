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

/// SELECT may stream or reorder. DML consumes tuples in physical record order.
INTERNAL STRUCTURE SqlJoinExecution
    INTERNAL PhysicalRecordOrder AS LOGIC
    INTERNAL DmlCandidates AS LOGIC
    INTERNAL Emit AS Action<LONG[]>

    INTERNAL STATIC METHOD ForSelect(query AS FoxSelectContext, state AS SqlOuterJoinRuntimeState, ;
        outerScope AS SqlCorrelationScope, stream AS LOGIC, volatileExpressions AS LOGIC) AS SqlTupleRows
        VAR execution := SqlJoinExecution{}
        RETURN execution:Build(query, state, outerScope, stream, volatileExpressions, TRUE)

    INTERNAL STATIC METHOD ForDml(query AS FoxSelectContext, state AS SqlOuterJoinRuntimeState, ;
        consume AS Action<LONG[]>, adaptive AS LOGIC, volatileExpressions AS LOGIC) AS SqlTupleRows
        VAR execution := SqlJoinExecution{}{PhysicalRecordOrder := TRUE, DmlCandidates := adaptive, Emit := consume}
        RETURN execution:Build(query, state, NULL, FALSE, volatileExpressions, FALSE)

    PRIVATE METHOD Retry(written AS FoxSelectContext, state AS SqlOuterJoinRuntimeState) AS SqlTupleRows
        // No rows have escaped. Rebind the original order once without speculation.
        RETURN SELF:Build(written, state, NULL, TRUE, FALSE, FALSE)

    PRIVATE METHOD Build(selectCtx AS FoxSelectContext, runtimeState AS SqlOuterJoinRuntimeState, ;
        outerScope AS SqlCorrelationScope, allowStreaming AS LOGIC, hasVolatileExpressions AS LOGIC, allowReorder AS LOGIC) AS SqlTupleRows
        VAR physicalRecordOrder := SELF:PhysicalRecordOrder
        VAR dmlCandidates := SELF:DmlCandidates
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
            RETURN SqlGroupedJoin.Build(selectCtx, physicalRecordOrder, runtimeState, childScope, allowStreaming, SELF:Emit)
        ENDIF

        LOCAL tableCount := selectCtx:TableList:Count AS INT
        LOCAL tableNames := STRING[]{tableCount} AS STRING[]
        LOCAL tableRdds := IRdd[]{tableCount} AS IRdd[]
        FOR LOCAL i := 0 AS INT TO tableCount - 1
            VAR tableName := (STRING)selectCtx:TableList[i]
            tableNames[i + 1] := tableName
            tableRdds[i + 1] := SqlWorkarea.GetRddRequired(tableName, "JOIN source")
        NEXT
        LOCAL hasOuter := SqlQueryFacts.HasOuterJoin(selectCtx) AS LOGIC
        VAR joinBundle := SqlJoinPredicateBundle.Bind(selectCtx, runtimeState, childScope, !physicalRecordOrder)
        VAR canStream := allowStreaming .AND. SqlJoinEligibility.CanStreamJoin(selectCtx, tableRdds, joinBundle:ChildScope)
        VAR adaptive := !physicalRecordOrder .AND. outerScope == NULL .AND. !hasOuter .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. ;
            !childScope:HasVolatileExpressions .AND. SqlJoinCandidates.CanFilterStableJoinSources(selectCtx) .AND. ;
            (canStream .OR. (SqlQueryFacts.HasStableJoinExpressions(selectCtx) .AND. ;
                SqlJoinEligibility.HasSafeJoinPredicates(selectCtx, joinBundle:ChildScope:AliasScope, TRUE)))
        VAR whereBitmaps := SqlJoinCandidates.CollectJoinWhereBitmaps(selectCtx, physicalRecordOrder, joinBundle:ChildScope, ;
            OUT VAR whereKeys, adaptive .OR. dmlCandidates)
        LOCAL indexed := NULL AS LOGIC[]
        VAR firstStream := tableCount
        LOCAL scope := NULL AS SqlAliasScope
        IF canStream
            scope := runtimeState:DirectFieldScope
            IF !adaptive .OR. scope == NULL .OR. !SqlExpressionSafety.IsSafeEarlyExitPredicate(selectCtx:WhereClause, scope)
                scope := NULL
            ENDIF
            firstStream := SqlJoinEligibility.FirstStreamingStep(selectCtx, whereKeys, scope, OUT indexed)
        ENDIF
        VAR written := selectCtx
        LOCAL order := NULL AS SqlJoinOrder
        IF allowReorder .AND. firstStream == 0 .AND. scope != NULL .AND. !selectCtx:IsForce
            order := SqlJoinPlanner.ChooseJoinOrder(selectCtx, tableRdds, whereBitmaps, scope)
            IF order != NULL
                selectCtx := SqlJoinPlanner.ApplyJoinOrder(written, order, joinBundle)
                // A reversed edge can expose an index that requires a materialized prefix.
                IF SqlJoinEligibility.FirstStreamingStep(selectCtx, whereKeys, scope, OUT indexed) != 0
                    RETURN SELF:Retry(written, runtimeState)
                ENDIF
                tableNames := selectCtx:TableList:ToArray()
                tableRdds := SqlWorkarea.ResolveRdds(selectCtx:TableList)
            ENDIF
        ENDIF
        LOCAL sourceRecords := List<LONG>[]{tableCount} AS List<LONG>[]
        VAR firstBitmap := SqlCandidateBitmaps.ForTable(whereBitmaps, tableNames[1])
        IF dmlCandidates
            SqlJoinCandidates.ProbePhysicalJoinSources(selectCtx, tableRdds, joinBundle:ChildScope:AliasScope, whereBitmaps, sourceRecords)
        ENDIF
        sourceRecords[1] ??= SqlCandidateRecords.Collect(tableNames[1], firstBitmap, physicalRecordOrder)

        VAR sources := SqlFlatJoin{}{Query := selectCtx, Names := tableNames, Rdds := tableRdds, ;
            Predicates := joinBundle, State := runtimeState, WhereKeys := whereKeys, Bitmaps := whereBitmaps, ;
            FirstRecords := sourceRecords[1], Adaptive := adaptive}
        VAR input := sources:Traverse(REF rows, sourceRecords, firstStream, indexed, hasOuter, firstBitmap != NULL, SELF)
        IF input != NULL
            IF order != NULL
                IF order:Restore
                    VAR stream := input ASTYPE IDisposable
                    IF !SqlJoinPlanner.RestoreJoinOrder(input, written:TableList, rows, tableRdds[1], sourceRecords[1])
                        rows:Dispose()
                        stream?:Dispose()
                        // Nothing was emitted. Retry the original stream once, without speculation.
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinOrderFallbacks)
                        RETURN SELF:Retry(written, runtimeState)
                    ENDIF
                    stream?:Dispose()
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinOrderRestores)
                    input := SqlSelectOuterRows{written:TableList, runtimeState, rows}
                ENDIF
                SqlOptimizationDiagnostics.RecordReorder(order:Sources[1] != 1)
            ENDIF
            runtimeState:OuterJoinRows := input
            SqlOptimizationDiagnostics.RecordStreamingJoin(tableCount)
            RETURN NULL
        ENDIF
        runtimeState?:ResetNullState(selectCtx:TableList)
        RETURN rows
END STRUCTURE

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

    PRIVATE METHOD RecordPrefilter(prefiltered AS LOGIC, hasLookup AS LOGIC) AS VOID
        IF !SELF:_recordedPrefilter .AND. prefiltered .AND. hasLookup
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.WherePrefilteredJoins)
            SELF:_recordedPrefilter := TRUE
        ENDIF
        RETURN

    INTERNAL METHOD Traverse(rows REF SqlTupleRows, sourceRecords AS List<LONG>[], firstStream AS INT, ;
        indexed AS LOGIC[], hasOuter AS LOGIC, hasPrefilteredSource AS LOGIC, execution AS SqlJoinExecution) AS ISqlSelectRowSource
        VAR selectCtx := SELF:Query
        VAR tableNames := SELF:Names
        VAR tableCount := tableNames:Length
        VAR tableRdds := SELF:Rdds
        VAR joinBundle := SELF:Predicates
        VAR runtimeState := SELF:State
        VAR physicalRecordOrder := execution:PhysicalRecordOrder
        LOCAL input := NULL AS ISqlSelectRowSource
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
            VAR step := SqlJoinStep{joinContext:Kind, joinBundle, joinIndex}
            VAR outOfScopeTargets := SqlJoinSnapshot.ForStep(selectCtx, joinIndex, runtimeState)
            VAR rightBitmap := IIF(hasOuter, NULL, SqlCandidateBitmaps.ForTable(SELF:Bitmaps, rightTableName))
            IF rightBitmap != NULL
                hasPrefilteredSource := TRUE
            ENDIF

            IF joinIndex > firstStream
                input := SELF:DeferredJoinStep(input, rightSourceIndex, rightBitmap, ;
                    indexed != NULL .AND. indexed[rightSourceIndex], hasPrefilteredSource)
                LOOP
            ENDIF

            LOCAL rightRecords := NULL AS List<LONG>
            IF physicalRecordOrder .OR. step:Cross .OR. step:PreserveRight
                rightRecords := SqlJoinTuples.SourceRecords(sourceRecords, rightSourceIndex, rightTableName, rightBitmap, physicalRecordOrder)
            ENDIF

            VAR rightRdd := tableRdds[joinIndex + 2]
            LOCAL rightEstCount := IIF(rightRecords != NULL, rightRecords:Count, ;
                IIF(rightBitmap != NULL, rightBitmap:CountMatches(), (LONG)rightRdd:RecCount)) AS LONG
            // Only the first join has one physical source for all sampled outer keys.
            LOCAL getOuterRecords := NULL AS Func<IList<LONG>>
            IF SELF:Adaptive .AND. joinIndex == 0 .AND. runtimeState?:DirectFieldScope != NULL
                getOuterRecords := { => sourceRecords[1] }
            ENDIF
            VAR lookup := SqlJoinPlanner.TryCreateStepJoinLookup(selectCtx, nullableInputs, joinIndex, physicalRecordOrder, ;
                IIF(outOfScopeTargets == NULL, SELF:WhereKeys, NULL), IIF(joinIndex == 0, sourceRecords[1]:Count, rows:Count), rightEstCount, ;
                rightRecords, rightBitmap, getOuterRecords, ;
                { => SqlJoinTuples.SourceRecords(sourceRecords, rightSourceIndex, rightTableName, rightBitmap, physicalRecordOrder) }, ;
                runtimeState, joinBundle:ChildScope)
            SqlJoinPlanner.RegisterJoinLookup(lookup, selectCtx)
            nullableInputs := nullableInputs .OR. step:PreserveLeft .OR. step:PreserveRight
            SELF:RecordPrefilter(hasPrefilteredSource, lookup != NULL)

            IF lookup == NULL .AND. rightRecords == NULL
                rightRecords := SqlJoinTuples.SourceRecords(sourceRecords, rightSourceIndex, rightTableName, rightBitmap, physicalRecordOrder)
            ENDIF

            IF joinIndex == firstStream
                input := IIF(joinIndex == 0, SqlSelectOuterRows{tableRdds[1], sourceRecords[1]}, ;
                    SqlSelectOuterRows{selectCtx:TableList, runtimeState, rows, rightSourceIndex})
                VAR firstStep := SqlSelectStreamingJoinRows{input, selectCtx, tableRdds, rightSourceIndex, ;
                    step, runtimeState}
                firstStep:Lookup := lookup
                firstStep:RightRecords := rightRecords
                input := firstStep
                LOOP
            ENDIF

            VAR output := IIF(rightSourceIndex == tableCount - 1, execution:Emit, NULL)
            rows := SELF:MaterializeJoinStep(rows, joinIndex, step, lookup, rightRecords, outOfScopeTargets, ;
                output, execution:DmlCandidates)
        NEXT
        RETURN input

    PRIVATE METHOD DeferredJoinStep(input AS ISqlSelectRowSource, ;
        rightSourceIndex AS INT, rightBitmap AS RecordBitmap, canSeek AS LOGIC, prefiltered AS LOGIC) AS SqlSelectStreamingJoinRows
        VAR selectCtx := SELF:Query
        VAR tableRdds := SELF:Rdds
        VAR runtimeState := SELF:State
        VAR joinContext := selectCtx:Joins[rightSourceIndex - 1]
        VAR rightTableName := SELF:Names[rightSourceIndex + 1]
        VAR step := SqlSelectStreamingJoinRows{input, selectCtx, tableRdds, rightSourceIndex, ;
            SqlJoinStep{joinContext:Kind, SELF:Predicates, rightSourceIndex - 1}, runtimeState}
        IF !canSeek
            step:RightRecords := SqlCandidateRecords.Collect(rightTableName, rightBitmap)
        ENDIF
        step:PrepareRight := { current, hasLeft =>
            IF hasLeft
                VAR leftTables := selectCtx:TableList:GetRange(0, rightSourceIndex)
                IF canSeek
                    SqlJoinPlanner.PrepareStreamingIndex(current, selectCtx, joinContext:OnClause, SELF:WhereKeys, leftTables, ;
                        SELF:FirstRecords, rightTableName, tableRdds[rightSourceIndex + 1], rightBitmap, runtimeState)
                ELSE
                    current:Lookup := SqlJoinPlanner.BuildStreamingHash(selectCtx, joinContext:OnClause, SELF:WhereKeys, ;
                        leftTables, rightTableName, current:RightRecords, runtimeState)
                ENDIF
                VAR prefilterLookup := current:Lookup != NULL
                IF current:Lookup == NULL .AND. SqlTemporaryIndexStore.Enabled
                    current:Lookup := SqlTemporaryBinding.Records(SELF:Predicates:ChildScope, selectCtx, joinContext:OnClause ?? SELF:WhereKeys, ;
                        leftTables, <STRING>{rightTableName}, SELF:FirstRecords:Count, current:RightRecords, runtimeState:NullExtendedTables)
                ENDIF
                IF SELF:Adaptive .AND. !canSeek .AND. current:Keys?:SingleKey IS SqlEqualityKeyFieldPair VAR pair
                    VAR outerTable := pair:OuterTable
                    VAR outerRdd := current:FindFilterSource(outerTable, OUT VAR source)
                    IF outerRdd != NULL .AND. !current:TryFilterKeys(source, outerTable)
                        VAR estimate := IIF(source IS SqlSelectOuterRows VAR first, first:FilterRecordCount, ;
                            SqlCandidateBitmaps.ForTable(SELF:Bitmaps, outerTable)?:CountMatches() ?? (LONG)outerRdd:RecCount)
                        VAR matches := SqlJoinLookupPlanner.TryFilterJoinKeys(SELF:Predicates:ChildScope:AliasScope, current:Keys, ;
                            outerRdd, tableRdds[rightSourceIndex + 1], estimate)
                        current:FilterSourceRecords(source, matches, rightSourceIndex > 2 .OR. SELF:FirstRecords:Count > 1)
                    ENDIF
                ENDIF
                SELF:RecordPrefilter(prefiltered, prefilterLookup)
            ENDIF
        }
        RETURN step

    PRIVATE METHOD MaterializeJoinStep(rows AS SqlTupleRows, joinIndex AS INT, step AS SqlJoinStep, ;
        lookup AS ISqlCandidateLookup, rightRecords AS List<LONG>, outOfScopeTargets AS List<KeyValuePair<STRING,LONG>>, ;
        output AS Action<LONG[]>, dmlCandidates AS LOGIC) AS SqlTupleRows
        USING VAR owner := lookup ASTYPE IDisposable
        VAR rightTableName := SELF:Names[joinIndex + 2]
        VAR rightRdd := SELF:Rdds[joinIndex + 2]
        VAR joinedRows := SqlTupleRows{}
        USING VAR matchedRightRecords := step:TrackRight()
        FOREACH VAR leftRow IN rows
            SqlRowPosition.Restore(SELF:Names, SELF:Rdds, leftRow, SELF:State, joinIndex + 1)
            SqlJoinSnapshot.Apply(outOfScopeTargets, SELF:State)

            VAR matches := step:BeginLeft(lookup, rightRecords)
            FOR LOCAL i := 0 AS INT TO matches:Count - 1
                VAR rightRecord := matches:At(i)
                SELF:State?:SetNullExtended(rightTableName, FALSE)
                SqlWorkarea.GoToChecked(rightRdd, (DWORD)rightRecord)

                IF step:Matches(rightRecord, outOfScopeTargets, SELF:State)
                    // The DML consumer copies only rows it retains. Still evaluate every ON condition.
                    VAR joinedRow := IIF(dmlCandidates .AND. output != NULL, leftRow, (LONG[])leftRow:Clone())
                    joinedRow[joinIndex + 2] := rightRecord
                    SqlJoinTuples.Emit(joinedRows, joinedRow, output)
                ENDIF
            NEXT

            IF step:UnmatchedLeft
                SqlJoinTuples.Emit(joinedRows, leftRow, output)
            ENDIF
        NEXT

        IF step:PreserveRight
            AppendUnmatchedRightJoinRows(SELF:Names:Length, joinIndex, rightRecords, ;
                matchedRightRecords, joinedRows, output)
        ENDIF
        rows:Dispose()
        RETURN joinedRows

    PRIVATE STATIC METHOD AppendUnmatchedRightJoinRows(tableCount AS INT, ;
        joinIndex AS INT, rightRecords AS IList<LONG>, matchedRightRecords AS SqlMatchedRecords, ;
        joinedRows AS SqlTupleRows, emit AS Action<LONG[]>) AS VOID
        FOREACH VAR rightRecord IN rightRecords
            IF matchedRightRecords:Contains(rightRecord)
                LOOP
            ENDIF
            VAR unmatchedRightRow := LONG[]{tableCount}
            unmatchedRightRow[joinIndex + 2] := rightRecord
            SqlJoinTuples.Emit(joinedRows, unmatchedRightRow, emit)
        NEXT
        RETURN
END CLASS

END NAMESPACE
