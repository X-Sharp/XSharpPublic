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
        outerScope AS SqlCorrelationScope, stream AS LOGIC, volatileExpressions AS LOGIC) AS SqlJoinResult
        VAR execution := SqlJoinExecution{}
        RETURN execution:Build(query, state, outerScope, stream, volatileExpressions, TRUE)

    INTERNAL STATIC METHOD ForDml(query AS FoxSelectContext, state AS SqlOuterJoinRuntimeState, ;
        consume AS Action<LONG[]>, adaptive AS LOGIC, volatileExpressions AS LOGIC) AS SqlTupleRows
        VAR execution := SqlJoinExecution{}{PhysicalRecordOrder := TRUE, DmlCandidates := adaptive, Emit := consume}
        RETURN execution:Build(query, state, NULL, FALSE, volatileExpressions, FALSE):Tuples

    PRIVATE METHOD Retry(written AS FoxSelectContext, state AS SqlOuterJoinRuntimeState) AS SqlJoinResult
        // No rows have escaped. Rebind the original order once without speculation.
        RETURN SELF:Build(written, state, NULL, TRUE, FALSE, FALSE)

    PRIVATE METHOD Build(selectCtx AS FoxSelectContext, runtimeState AS SqlOuterJoinRuntimeState, ;
        outerScope AS SqlCorrelationScope, allowStreaming AS LOGIC, hasVolatileExpressions AS LOGIC, allowReorder AS LOGIC) AS SqlJoinResult
        VAR physicalRecordOrder := SELF:PhysicalRecordOrder
        IF selectCtx:TableList:Count == 0
            RETURN SqlJoinResult{}{Tuples := SqlTupleRows{}}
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

        VAR plan := SqlFlatJoinPlan.Prepare(selectCtx, runtimeState, childScope, allowStreaming, allowReorder, ;
            physicalRecordOrder, SELF:DmlCandidates)
        IF plan == NULL
            RETURN SELF:Retry(selectCtx, runtimeState)
        ENDIF
        RETURN SELF:RunFlat(plan, selectCtx)

    PRIVATE METHOD RunFlat(plan AS SqlFlatJoinPlan, written AS FoxSelectContext) AS SqlJoinResult
        VAR runtimeState := plan:State
        VAR order := plan:Order
        VAR rows := SqlTupleRows{}
        LOCAL input := NULL AS ISqlSelectRowSource
        TRY
            SqlFlatJoin.Traverse(plan, REF rows, SELF, REF input)
            IF input != NULL
                IF order != NULL
                    IF order:Restore
                        IF !SqlJoinPlanner.RestoreJoinOrder(input, written:TableList, rows, plan:Rdds[1], plan:FirstRecords)
                            rows:Dispose()
                            rows := NULL
                            SqlJoinResult.Release(REF input)
                            // Nothing was emitted. Retry the original stream once, without speculation.
                            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinOrderFallbacks)
                            RETURN SELF:Retry(written, runtimeState)
                        ENDIF
                        SqlJoinResult.Release(REF input)
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinOrderRestores)
                        input := SqlSelectOuterRows{written:TableList, runtimeState, rows}
                    ENDIF
                    SqlOptimizationDiagnostics.RecordReorder(order:Sources[1] != 1)
                ENDIF
                SqlOptimizationDiagnostics.RecordStreamingJoin(plan:Names:Length)
                RETURN SqlJoinResult{}{Source := input}
            ENDIF
            runtimeState?:ResetNullState(plan:Query:TableList)
            RETURN SqlJoinResult{}{Tuples := rows}
        CATCH failure AS Exception
            // Streaming after a buffered prefix transfers the rows to the stream.
            IF input == NULL .OR. plan:FirstStream == 0
                rows?:Dispose()
            ENDIF
            SqlJoinResult.Release(REF input, failure)
            THROW
        END TRY
END STRUCTURE

// The flat join may start streaming after a materialized prefix. Both paths use
// the same source order, bound predicates and null-extension state.
INTERNAL STATIC CLASS SqlFlatJoin
    PRIVATE STATIC METHOD RecordPrefilter(plan AS SqlFlatJoinPlan, prefiltered AS LOGIC, hasLookup AS LOGIC) AS VOID
        IF !plan:RecordedPrefilter .AND. prefiltered .AND. hasLookup
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.WherePrefilteredJoins)
            plan:RecordedPrefilter := TRUE
        ENDIF
        RETURN

    INTERNAL STATIC METHOD Traverse(plan AS SqlFlatJoinPlan, rows REF SqlTupleRows, execution AS SqlJoinExecution, ;
        input REF ISqlSelectRowSource) AS VOID
        VAR sourceRecords := plan:Records
        VAR firstStream := plan:FirstStream
        VAR indexed := plan:Indexed
        VAR hasOuter := plan:HasOuter
        VAR hasPrefilteredSource := plan:Filtered
        VAR selectCtx := plan:Query
        VAR tableNames := plan:Names
        VAR tableCount := tableNames:Length
        VAR tableRdds := plan:Rdds
        VAR joinBundle := plan:Predicates
        VAR runtimeState := plan:State
        VAR physicalRecordOrder := execution:PhysicalRecordOrder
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
            VAR rightBitmap := IIF(hasOuter, NULL, SqlCandidateBitmaps.ForTable(plan:Bitmaps, rightTableName))
            IF rightBitmap != NULL
                hasPrefilteredSource := TRUE
            ENDIF

            IF joinIndex > firstStream
                input := DeferredJoinStep(plan, input, rightSourceIndex, rightBitmap, ;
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
            IF plan:Adaptive .AND. joinIndex == 0 .AND. runtimeState?:DirectFieldScope != NULL
                getOuterRecords := { => sourceRecords[1] }
            ENDIF
            VAR lookup := SqlJoinPlanner.TryCreateStepJoinLookup(selectCtx, nullableInputs, joinIndex, physicalRecordOrder, ;
                IIF(outOfScopeTargets == NULL, plan:WhereKeys, NULL), IIF(joinIndex == 0, sourceRecords[1]:Count, rows:Count), rightEstCount, ;
                rightRecords, rightBitmap, getOuterRecords, ;
                { => SqlJoinTuples.SourceRecords(sourceRecords, rightSourceIndex, rightTableName, rightBitmap, physicalRecordOrder) }, ;
                runtimeState, joinBundle:ChildScope)
            SqlJoinPlanner.RegisterJoinLookup(lookup, selectCtx)
            nullableInputs := nullableInputs .OR. step:PreserveLeft .OR. step:PreserveRight
            RecordPrefilter(plan, hasPrefilteredSource, lookup != NULL)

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
            rows := MaterializeJoinStep(plan, rows, joinIndex, step, lookup, rightRecords, outOfScopeTargets, ;
                output, execution:DmlCandidates)
        NEXT
        RETURN

    PRIVATE STATIC METHOD DeferredJoinStep(plan AS SqlFlatJoinPlan, input AS ISqlSelectRowSource, ;
        rightSourceIndex AS INT, rightBitmap AS RecordBitmap, canSeek AS LOGIC, prefiltered AS LOGIC) AS SqlSelectStreamingJoinRows
        VAR selectCtx := plan:Query
        VAR tableRdds := plan:Rdds
        VAR runtimeState := plan:State
        VAR joinContext := selectCtx:Joins[rightSourceIndex - 1]
        VAR rightTableName := plan:Names[rightSourceIndex + 1]
        VAR step := SqlSelectStreamingJoinRows{input, selectCtx, tableRdds, rightSourceIndex, ;
            SqlJoinStep{joinContext:Kind, plan:Predicates, rightSourceIndex - 1}, runtimeState}
        IF !canSeek
            step:RightRecords := SqlCandidateRecords.Collect(rightTableName, rightBitmap)
        ENDIF
        step:PrepareRight := { current, hasLeft =>
            IF hasLeft
                VAR leftTables := selectCtx:TableList:GetRange(0, rightSourceIndex)
                IF canSeek
                    SqlJoinPlanner.PrepareStreamingIndex(current, selectCtx, joinContext:OnClause, plan:WhereKeys, leftTables, ;
                        plan:FirstRecords, rightTableName, tableRdds[rightSourceIndex + 1], rightBitmap, runtimeState)
                ELSE
                    current:Lookup := SqlJoinPlanner.BuildStreamingHash(selectCtx, joinContext:OnClause, plan:WhereKeys, ;
                        leftTables, rightTableName, current:RightRecords, runtimeState)
                ENDIF
                VAR prefilterLookup := current:Lookup != NULL
                IF current:Lookup == NULL .AND. SqlTemporaryIndexStore.Enabled
                    current:Lookup := SqlTemporaryBinding.Records(plan:Predicates:ChildScope, selectCtx, joinContext:OnClause ?? plan:WhereKeys, ;
                        leftTables, <STRING>{rightTableName}, plan:FirstRecords:Count, current:RightRecords, runtimeState:NullExtendedTables)
                ENDIF
                IF plan:Adaptive .AND. !canSeek .AND. current:Keys?:SingleKey IS SqlEqualityKeyFieldPair VAR pair
                    VAR outerTable := pair:OuterTable
                    VAR outerRdd := current:FindFilterSource(outerTable, OUT VAR source)
                    IF outerRdd != NULL .AND. !current:TryFilterKeys(source, outerTable)
                        VAR estimate := IIF(source IS SqlSelectOuterRows VAR first, first:FilterRecordCount, ;
                            SqlCandidateBitmaps.ForTable(plan:Bitmaps, outerTable)?:CountMatches() ?? (LONG)outerRdd:RecCount)
                        VAR matches := SqlJoinLookupPlanner.TryFilterJoinKeys(plan:Predicates:ChildScope:AliasScope, current:Keys, ;
                            outerRdd, tableRdds[rightSourceIndex + 1], estimate)
                        current:FilterSourceRecords(source, matches, rightSourceIndex > 2 .OR. plan:FirstRecords:Count > 1)
                    ENDIF
                ENDIF
                RecordPrefilter(plan, prefiltered, prefilterLookup)
            ENDIF
        }
        RETURN step

    PRIVATE STATIC METHOD MaterializeJoinStep(plan AS SqlFlatJoinPlan, rows AS SqlTupleRows, joinIndex AS INT, step AS SqlJoinStep, ;
        lookup AS ISqlCandidateLookup, rightRecords AS List<LONG>, outOfScopeTargets AS List<KeyValuePair<STRING,LONG>>, ;
        output AS Action<LONG[]>, dmlCandidates AS LOGIC) AS SqlTupleRows
        USING VAR owner := lookup ASTYPE IDisposable
        VAR rightTableName := plan:Names[joinIndex + 2]
        VAR rightRdd := plan:Rdds[joinIndex + 2]
        VAR joinedRows := SqlTupleRows{}
        USING VAR matchedRightRecords := step:TrackRight()
        FOREACH VAR leftRow IN rows
            SqlRowPosition.Restore(plan:Names, plan:Rdds, leftRow, plan:State, joinIndex + 1)
            SqlJoinSnapshot.Apply(outOfScopeTargets, plan:State)

            VAR matches := step:BeginLeft(lookup, rightRecords)
            FOR LOCAL i := 0 AS INT TO matches:Count - 1
                VAR rightRecord := matches:At(i)
                plan:State?:SetNullExtended(rightTableName, FALSE)
                SqlWorkarea.GoToChecked(rightRdd, (DWORD)rightRecord)

                IF step:Matches(rightRecord, outOfScopeTargets, plan:State)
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
            AppendUnmatchedRightJoinRows(plan:Names:Length, joinIndex, rightRecords, ;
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
