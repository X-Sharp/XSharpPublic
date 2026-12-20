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

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD ExecuteOuterJoinSelect(source AS FoxSelectContext, ;
        workAreaSnapshot AS Dictionary<STRING,LONG>, ;
        inheritedNullTables := NULL AS Dictionary<STRING,LOGIC>, ;
        sourceWorkAreaScope := NULL AS SqlSourceWorkAreaScope, ;
        outerScope := NULL AS SqlCorrelationScope, ;
        resolvedLongFieldNames := NULL AS List<STRING>, subquery := NULL AS SqlSubqueryCursorExecution, ;
        hasVolatileExpressions := FALSE AS LOGIC) AS VOID
        LOCAL sourceSet := PrepareSelectSources(source:TableList) AS SqlSelectSourceSet
        VAR resultAlias := SelectResultAlias(source)
        TRY
            VAR stream := outerScope == NULL
            IF subquery != NULL .AND. subquery:Kind == SqlInMemorySubqueryKind.Exists
                VAR aliases := SqlAliasScope{source:TableAliases, outerScope?:AliasScope}
                source := PrepareExistsSelect(source, aliases, REF subquery)
                stream := subquery != NULL
            ENDIF
            VAR runtimeState := CreateOuterJoinRuntimeState(source, -1, workAreaSnapshot, inheritedNullTables)
            IF outerScope == NULL .AND. subquery == NULL .AND. runtimeState:NullExtendedTables == NULL .AND. ;
               !source:HasNestedJoinGroups
                VAR directScope := SqlAliasScope{source:TableAliases}
                IF CanBindSelectFields(source, sourceSet:TableNames, directScope)
                    runtimeState:DirectFieldScope := directScope
                ENDIF
            ENDIF
            VAR rows := BuildLeftJoinRows(source, FALSE, runtimeState, outerScope, stream, ;
                NULL, TRUE, FALSE, hasVolatileExpressions)
            IF rows != NULL
                runtimeState:OuterJoinRows := SqlSelectOuterRows{sourceSet:TableNames, runtimeState, rows}
            ELSE
                runtimeState:ResetNullState(source:TableList)
            ENDIF
            ExecuteSelectCore(source, runtimeState, subquery, sourceWorkAreaScope, outerScope, ;
                resolvedLongFieldNames, hasVolatileExpressions)
            IF subquery == NULL .OR. !subquery:Result:IsPrepared
                DbSelectArea(resultAlias)
            ENDIF
        FINALLY
            sourceSet:CloseNewlyOpenedSources()
        END TRY
        RETURN

    PRIVATE STATIC METHOD IsStableJoinSource(rdd AS IRdd) AS LOGIC
        RETURN rdd IS Workarea VAR area .AND. !area:HasRelations .AND. SqlWorkarea.IsWorkareaUnfilteredUnordered(rdd)

    PRIVATE STATIC METHOD CanStreamJoin(query AS FoxSelectContext, rdds AS IRdd[], scope AS SqlCorrelationScope) AS LOGIC
        // Finish ON checks before replacing an existing target or applying unordered TOP.
        IF rdds:Length < 2 .OR. !SqlOptimizationsEnabled() .OR. HasUnorderedTop(query) .OR. scope == NULL .OR. ;
           SqlWorkarea.TryGetRdd(SelectResultAlias(query)) != NULL .OR. ;
           !HasStableJoinExpressions(query) .OR. ContainsPotentiallyVolatileExpression(query:TopExpression)
            RETURN FALSE
        ENDIF
        FOREACH VAR rdd IN rdds
            IF !IsStableJoinSource(rdd)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN HasSafeJoinPredicates(query, scope:AliasScope, rdds:Length > 2)

    PRIVATE STATIC METHOD HasSafeJoinPredicates(query AS FoxSelectContext, aliases AS SqlAliasScope, ;
        checkOperands AS LOGIC) AS LOGIC
        FOREACH VAR joinContext IN query:Joins
            IF !IsSafeEarlyExitPredicate(joinContext:OnClause, aliases)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN !checkOperands .OR. (query:FromRoot != NULL .AND. ;
            JoinOperandsInScope(query:FromRoot, query, aliases, OUT VAR _, OUT VAR _))

    // A streamed parent must never reposition a different operand to evaluate ON.
    PRIVATE STATIC METHOD JoinOperandsInScope(node AS FoxSelectFromNode, query AS FoxSelectContext, ;
        aliases AS SqlAliasScope, first OUT INT, last OUT INT) AS LOGIC
        IF node:Kind == FoxSelectFromNodeKind.Source
            first := node:LeafIndex
            last := first
            RETURN TRUE
        ENDIF
        VAR leftValid := JoinOperandsInScope(node:LeftNode, query, aliases, OUT first, OUT VAR _)
        IF !JoinOperandsInScope(node:RightNode, query, aliases, OUT VAR _, OUT last) .OR. !leftValid
            RETURN FALSE
        ENDIF
        IF node:OnClause != NULL
            FOREACH VAR dependency IN node:OnClause:GetTableDependencies(aliases)
                LOCAL i := first AS INT
                DO WHILE i <= last .AND. !String.Equals((STRING)query:TableList[i], dependency, StringComparison.OrdinalIgnoreCase)
                    i++
                ENDDO
                IF i > last
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD MayUseJoinIndex(query AS FoxSelectContext, onClause AS SqlExpressionContext, ;
        leftTables AS IList<STRING>, rightTable AS STRING, allowWhereKeys AS LOGIC, ;
        streamable OUT LOGIC, scope := NULL AS SqlAliasScope) AS LOGIC
        streamable := FALSE
        VAR keys := List<SqlEqualityKeyFieldPair>{}
        CollectJoinEquiKeys(onClause, query:WhereClause, allowWhereKeys, query:TableAliases, leftTables, rightTable, keys)
        FOREACH VAR pair IN keys
            VAR order := FindJoinOrder(pair, query:TableAliases, rightTable)
            IF order <= 0
                LOOP
            ENDIF
            // Switching to physical-order buckets is safe only for ascending exact keys.
            VAR rdd := IIF(scope == NULL, NULL, SqlWorkarea.TryGetRdd(rightTable))
            IF rdd == NULL .OR. ;
               JoinProbeField(pair, scope, rdd, rdd:FieldIndex(pair:InnerField:Name), order, NULL) == NULL
                streamable := FALSE
                RETURN TRUE
            ENDIF
            streamable := TRUE
        NEXT
        RETURN streamable

    PRIVATE STATIC METHOD FirstStreamingStep(query AS FoxSelectContext, hasOuter AS LOGIC, ;
        scope AS SqlAliasScope, indexed OUT LOGIC[]) AS INT
        indexed := NULL
        FOR LOCAL i := query:Joins:Count - 1 AS INT DOWNTO 1
            IF MayUseJoinIndex(query, query:Joins[i]:OnClause, query:TableList:GetRange(0, i + 1), ;
                query:TableList[i + 1], !hasOuter, OUT VAR streamable, scope)
                IF !streamable
                    RETURN i
                ENDIF
                indexed ??= LOGIC[]{query:Joins:Count}
                indexed[i + 1] := TRUE
            ENDIF
        NEXT
        RETURN 0

    INTERNAL STATIC METHOD CreateOuterJoinRuntimeState(source AS FoxSelectContext, ;
        preservedSourceIndex AS INT, workAreaSnapshot AS Dictionary<STRING,LONG>, ;
        inheritedNullTables := NULL AS Dictionary<STRING,LOGIC>) AS SqlOuterJoinRuntimeState
        IF source:Joins:Count != source:TableList:Count - 1
            THROW Error{"Outer joins require an ordered FROM source list"}
        ENDIF

        VAR runtimeState := SqlOuterJoinRuntimeState{}
        runtimeState:WorkAreaRecordSnapshot := workAreaSnapshot

        LOCAL nullableSources := ComputeNullableJoinSources(source) AS LOGIC[]
        LOCAL nullTables := NULL AS Dictionary<STRING,LOGIC>
        IF inheritedNullTables != NULL .AND. inheritedNullTables:Count > 0
            nullTables := Dictionary<STRING,LOGIC>{inheritedNullTables, StringComparer.OrdinalIgnoreCase}
        ENDIF
        FOR LOCAL sourceIndex := 0 AS INT TO source:TableList:Count - 1
            IF !nullableSources[sourceIndex + 1] .OR. sourceIndex == preservedSourceIndex
                LOOP
            ENDIF
            IF nullTables == NULL
                nullTables := Dictionary<STRING,LOGIC>{StringComparer.OrdinalIgnoreCase}
            ENDIF
            nullTables[(STRING)source:TableList[sourceIndex]] := FALSE
        NEXT
        runtimeState:NullExtendedTables := nullTables
        RETURN runtimeState

    INTERNAL STATIC METHOD PositionJoinSources(tableNames AS IList<STRING>, row AS LONG[], ;
        outerJoinState AS SqlOuterJoinRuntimeState, count := -1 AS INT) AS VOID
        VAR tableRdds := SqlWorkarea.ResolveRdds(tableNames)
        PositionJoinSources(tableNames, tableRdds, row, outerJoinState, count)
        RETURN

    INTERNAL STATIC METHOD PositionJoinSources(tableNames AS IList<STRING>, tableRdds AS IRdd[], ;
        row AS LONG[], outerJoinState AS SqlOuterJoinRuntimeState, count := -1 AS INT) AS VOID
        LOCAL limit := IIF(count >= 0, count, tableNames:Count) AS INT
        FOR LOCAL sourceIndex := 0 AS INT TO limit - 1
            VAR tableName := tableNames[sourceIndex]
            VAR recNo := row[sourceIndex + 1]
            IF recNo > 0
                outerJoinState?:SetNullExtended(tableName, FALSE)
                SqlWorkarea.GoToChecked(tableRdds[sourceIndex + 1], (DWORD)recNo)
            ELSE
                outerJoinState?:SetNullExtended(tableName, TRUE)
            ENDIF
        NEXT
        RETURN

    INTERNAL STATIC METHOD PositionJoinLeafSources(selectCtx AS FoxSelectContext, tableRdds AS IRdd[], ;
        leafIndices AS IList<INT>, row AS LONG[], outerJoinState AS SqlOuterJoinRuntimeState) AS VOID
        FOR LOCAL i := 0 AS INT TO leafIndices:Count - 1
            VAR leafIndex := leafIndices[i]
            VAR tableName := (STRING)selectCtx:TableList[leafIndex]
            VAR recNo := row[leafIndex + 1]
            IF recNo > 0
                outerJoinState?:SetNullExtended(tableName, FALSE)
                SqlWorkarea.GoToChecked(tableRdds[leafIndex + 1], (DWORD)recNo)
            ELSE
                outerJoinState?:SetNullExtended(tableName, TRUE)
            ENDIF
        NEXT
        RETURN

    INTERNAL STATIC METHOD BuildLeftJoinRows(selectCtx AS FoxSelectContext, physicalRecordOrder AS LOGIC, ;
        runtimeState := NULL AS SqlOuterJoinRuntimeState, ;
        outerScope := NULL AS SqlCorrelationScope, allowStreaming := FALSE AS LOGIC, ;
        emit := NULL AS Action<LONG[]>, allowReorder := TRUE AS LOGIC, dmlCandidates := FALSE AS LOGIC, ;
        hasVolatileExpressions := FALSE AS LOGIC) AS List<LONG[]>
        LOCAL rows := List<LONG[]>{} AS List<LONG[]>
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
        VAR adaptive := !physicalRecordOrder .AND. outerScope == NULL .AND. !hasOuter .AND. SqlOptimizationsEnabled() .AND. ;
            !childScope:HasVolatileExpressions .AND. CanFilterJoinSources(selectCtx) .AND. StableJoinSources(selectCtx) .AND. ;
            (canStream .OR. (HasStableJoinExpressions(selectCtx) .AND. ;
                HasSafeJoinPredicates(selectCtx, joinBundle:ChildScope:AliasScope, TRUE)))
        LOCAL indexed := NULL AS LOGIC[]
        VAR firstStream := tableCount
        LOCAL scope := NULL AS SqlAliasScope
        IF canStream
            scope := runtimeState:DirectFieldScope
            IF !adaptive .OR. scope == NULL .OR. !IsSafeEarlyExitPredicate(selectCtx:WhereClause, scope)
                scope := NULL
            ENDIF
            firstStream := FirstStreamingStep(selectCtx, hasOuter, scope, OUT indexed)
        ENDIF
        VAR whereBitmaps := CollectJoinWhereBitmaps(selectCtx, physicalRecordOrder, joinBundle:ChildScope, adaptive .OR. dmlCandidates)
        VAR written := selectCtx
        LOCAL order := NULL AS SqlJoinOrder
        IF allowReorder .AND. firstStream == 0 .AND. scope != NULL .AND. !selectCtx:IsForce
            order := ChooseJoinOrder(selectCtx, tableRdds, whereBitmaps, scope)
            IF order != NULL
                selectCtx := ApplyJoinOrder(written, order, joinBundle)
                // A reversed edge can expose an index that requires a materialized prefix.
                IF FirstStreamingStep(selectCtx, FALSE, scope, OUT indexed) != 0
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

        VAR joinCodeBlocks := joinBundle:Plans
        LOCAL recordedPrefilteredJoin := FALSE AS LOGIC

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

            VAR predicatePlan := joinCodeBlocks[joinIndex]
            IF joinIndex > firstStream
                VAR step := SqlSelectStreamingJoinRows{input, selectCtx, tableRdds, rightSourceIndex, ;
                    joinContext:Kind, predicatePlan?:Plan, runtimeState}
                VAR canSeek := indexed != NULL .AND. indexed[rightSourceIndex]
                IF !canSeek
                    step:RightRecords := CollectSingleJoinSourceRecords(rightTableName, rightBitmap, FALSE)
                ENDIF
                VAR prefiltered := hasPrefilteredSource
                step:PrepareRight := { current, hasLeft =>
                    IF hasLeft
                        VAR leftTables := selectCtx:TableList:GetRange(0, rightSourceIndex)
                        IF canSeek
                            PrepareStreamingIndex(current, selectCtx, joinContext:OnClause, leftTables, ;
                                sourceRecords[1], rightTableName, tableRdds[rightSourceIndex + 1], rightBitmap, runtimeState)
                        ELSE
                            current:HashLookup := BuildStreamingHash(selectCtx, joinContext:OnClause, !hasOuter, ;
                                leftTables, rightTableName, current:RightRecords, runtimeState)
                        ENDIF
                        IF adaptive .AND. !canSeek .AND. current:HashLookup?:SingleKey IS SqlEqualityKeyFieldPair VAR pair
                            VAR outerTable := ResolveOuterTableFor(pair, selectCtx:TableAliases)
                            VAR outerRdd := current:FindFilterSource(outerTable, OUT VAR source)
                            IF outerRdd != NULL .AND. !current:TryFilterHash(source, outerTable)
                                VAR estimate := IIF(source IS SqlSelectOuterRows VAR first, first:FilterRecordCount, ;
                                    TryGetJoinSourceBitmap(whereBitmaps, outerTable, TRUE)?:CountMatches() ?? (LONG)outerRdd:RecCount)
                                VAR matches := TryFilterJoinKeys(joinBundle:ChildScope:AliasScope, current:HashLookup, ;
                                    outerRdd, tableRdds[rightSourceIndex + 1], estimate)
                                current:FilterSourceRecords(source, matches, rightSourceIndex > 2 .OR. sourceRecords[1]:Count > 1)
                            ENDIF
                        ENDIF
                        IF !recordedPrefilteredJoin .AND. prefiltered .AND. (current:HashLookup != NULL .OR. current:IndexLookup != NULL)
                            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.WherePrefilteredJoins)
                            recordedPrefilteredJoin := TRUE
                        ENDIF
                    ENDIF
                }
                input := step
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
            TryCreateStepJoinLookup(selectCtx, tableNames, joinIndex, physicalRecordOrder, ;
                outOfScopeTargets != NULL, IIF(joinIndex == 0, sourceRecords[1]:Count, rows:Count), rightEstCount, ;
                rightRecords, rightBitmap, getOuterRecords, ;
                { => GetOrCollectJoinSourceRecords(sourceRecords, rightSourceIndex, rightTableName, rightBitmap, physicalRecordOrder) }, ;
                runtimeState, joinBundle:ChildScope, OUT VAR indexLookup, OUT VAR hashLookup)
            IF !recordedPrefilteredJoin .AND. hasPrefilteredSource .AND. (indexLookup != NULL .OR. hashLookup != NULL)
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.WherePrefilteredJoins)
                recordedPrefilteredJoin := TRUE
            ENDIF

            IF indexLookup == NULL .AND. hashLookup == NULL .AND. rightRecords == NULL
                rightRecords := GetOrCollectJoinSourceRecords(sourceRecords, rightSourceIndex, rightTableName, rightBitmap, physicalRecordOrder)
            ENDIF

            IF joinIndex == firstStream
                input := IIF(joinIndex == 0, SqlSelectOuterRows{tableRdds[1], sourceRecords[1]}, ;
                    SqlSelectOuterRows{selectCtx:TableList, runtimeState, rows, rightSourceIndex})
                VAR firstStep := SqlSelectStreamingJoinRows{input, selectCtx, tableRdds, rightSourceIndex, ;
                    joinContext:Kind, predicatePlan?:Plan, runtimeState}
                firstStep:IndexLookup := indexLookup
                firstStep:HashLookup := hashLookup
                firstStep:RightRecords := rightRecords
                input := firstStep
                LOOP
            ENDIF

            VAR joinedRows := List<LONG[]>{}
            VAR output := IIF(rightSourceIndex == tableCount - 1, emit, NULL)
            VAR matchedRightRecords := IIF(preserveRight, HashSet<LONG>{}, NULL)
            FOREACH VAR leftRow IN rows
                LOCAL foundMatch := FALSE AS LOGIC
                PositionJoinSources(tableNames, tableRdds, leftRow, runtimeState, joinIndex + 1)
                ApplyOutOfScopeJoinSnapshotTargets(outOfScopeTargets, runtimeState)

                VAR matches := indexLookup?:FindMatches() ?? hashLookup?:FindMatches() ?? rightRecords
                FOREACH VAR rightRecord IN matches
                    runtimeState?:SetNullExtended(rightTableName, FALSE)
                    SqlWorkarea.GoToChecked(rightRdd, (DWORD)rightRecord)

                    IF isCrossJoin .OR. MatchesOuterJoin(predicatePlan, joinBundle, outOfScopeTargets, runtimeState)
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
                AppendUnmatchedRightJoinRows(tableCount, joinIndex, rightRecords, ;
                    matchedRightRecords, joinedRows, output)
            ENDIF
            rows := joinedRows
        NEXT
        IF input != NULL
            IF order != NULL
                IF order:Restore
                    IF !RestoreJoinOrder(input, written:TableList, rows, tableRdds[1], sourceRecords[1])
                        // Nothing was emitted. Retry the original stream once, without speculation.
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinOrderFallbacks)
                        RETURN BuildLeftJoinRows(written, FALSE, runtimeState, NULL, TRUE, NULL, FALSE)
                    ENDIF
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

    PRIVATE STATIC METHOD GetOrCollectJoinSourceRecords(sourceRecords AS List<LONG>[], sourceIndex AS INT, ;
        tableName AS STRING, candidateBitmap AS RecordBitmap, physicalRecordOrder AS LOGIC) AS List<LONG>
        IF sourceRecords[sourceIndex + 1] == NULL
            sourceRecords[sourceIndex + 1] := CollectSingleJoinSourceRecords(tableName, candidateBitmap, physicalRecordOrder)
        ENDIF
        RETURN sourceRecords[sourceIndex + 1]

    PRIVATE STATIC METHOD TryGetJoinSourceBitmap(whereBitmaps AS Dictionary<STRING, RecordBitmap>, ;
        tableName AS STRING, allowPrefilter AS LOGIC) AS RecordBitmap
        IF !allowPrefilter .OR. whereBitmaps == NULL
            RETURN NULL
        ENDIF
        IF whereBitmaps:TryGetValue(tableName, OUT VAR bitmap) .AND. !bitmap:IsAllMatch()
            RETURN bitmap
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD PrepareStreamingIndex(step AS SqlSelectStreamingJoinRows, query AS FoxSelectContext, ;
        onClause AS SqlExpressionContext, leftTables AS IList<STRING>, firstRecords AS List<LONG>, ;
        rightTable AS STRING, rightRdd AS IRdd, bitmap AS RecordBitmap, state AS SqlOuterJoinRuntimeState) AS VOID
        VAR count := IIF(bitmap != NULL, bitmap:CountMatches(), (LONG)rightRdd:RecCount)
        IF count == 0
            step:RightRecords := List<LONG>{}
            RETURN
        ENDIF

        VAR prefix := step:BufferLeft(count, firstRecords, OUT VAR estimate)
        LOCAL getRecords := { => IIF(bitmap == NULL, NULL, CollectSingleJoinSourceRecords(rightTable, bitmap, FALSE)) } AS Func<IList<LONG>>
        TrySelectJoinLookup(onClause, query:WhereClause, TRUE, query:TableAliases, leftTables, rightTable, ;
            estimate, count, NULL, bitmap, getRecords, OUT VAR indexLookup, OUT VAR hashLookup, ;
            NULL, state:DirectFieldScope, query, NULL, FALSE, prefix)
        IF indexLookup != NULL
            RegisterIndexJoin(indexLookup, query, TRUE)
            step:IndexLookup := indexLookup
            // Only a partial prefix can justify reconsidering the lookup during execution.
            IF prefix:HasContinuation .AND. estimate <= count .AND. !indexLookup:PreferHash
                step:ProbeLimit := count
                step:RemainingCandidates := (INT64)count * 4
                step:BuildHash := { => TryCreateJoinHashLookup(onClause, query:WhereClause, TRUE, ;
                    query:TableAliases, leftTables, rightTable, getRecords(), NULL, state:DirectFieldScope) }
            ENDIF
        ELSEIF hashLookup != NULL
            step:HashLookup := hashLookup
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
        ELSE
            step:RightRecords := CollectSingleJoinSourceRecords(rightTable, bitmap, FALSE)
        ENDIF
        // MoveNext already obtained the first tuple before calling PrepareRight.
        prefix:MoveNext()
        RETURN

    PRIVATE STATIC METHOD BuildStreamingHash(query AS FoxSelectContext, onClause AS SqlExpressionContext, ;
        allowWhereKeys AS LOGIC, leftTables AS IList<STRING>, rightTable AS STRING, records AS List<LONG>, ;
        state AS SqlOuterJoinRuntimeState) AS SqlJoinHashLookup
        IF records:Count == 0
            RETURN NULL
        ENDIF
        VAR lookup := TryCreateJoinHashLookup(onClause, query:WhereClause, allowWhereKeys, ;
            query:TableAliases, leftTables, rightTable, records, state:NullExtendedTables, state:DirectFieldScope)
        IF lookup != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
        ENDIF
        RETURN lookup

    PRIVATE STATIC METHOD TryCreateStepJoinLookup(selectCtx AS FoxSelectContext, tableNames AS STRING[], ;
        joinIndex AS INT, physicalRecordOrder AS LOGIC, hasOutOfScopeTargets AS LOGIC, ;
        leftRowCount AS INT, rightEstCount AS LONG, rightRecords AS IList<LONG>, rightBitmap AS RecordBitmap, ;
        getOuterRecords AS Func<IList<LONG>>, getHashInnerRecords AS Func<IList<LONG>>, ;
        state AS SqlOuterJoinRuntimeState, childScope AS SqlCorrelationScope, ;
        indexLookup OUT SqlJoinIndexLookup, hashLookup OUT SqlJoinHashLookup) AS VOID
        indexLookup := NULL
        hashLookup := NULL
        IF leftRowCount <= 0 .OR. rightEstCount <= 0 .OR. !SqlOptimizationsEnabled() .OR. childScope:HasVolatileExpressions
            RETURN
        ENDIF
        IF physicalRecordOrder .AND. !RuntimeState.Optimize
            RETURN
        ENDIF
        VAR joinContext := selectCtx:Joins[joinIndex]
        VAR outerTables := List<STRING>{joinIndex + 1}
        FOR LOCAL sourceIndex := 1 AS INT TO joinIndex + 1
            outerTables:Add(tableNames[sourceIndex])
        NEXT
        VAR rightTableName := tableNames[joinIndex + 2]
        LOCAL allowWhereEquiKeys := !hasOutOfScopeTargets .AND. !HasOuterJoin(selectCtx) .AND. ;
            selectCtx:WhereClause != NULL .AND. ;
            !HasCorrelatedInSubquery(selectCtx:WhereClause, childScope) .AND. ;
            !ContainsPotentiallyVolatileExpression(selectCtx:WhereClause) AS LOGIC

        IF physicalRecordOrder
            // Preserve exact physical record order in hash buckets for DML statements.
            LOCAL hashInner := IIF(rightRecords != NULL, rightRecords, ;
                IIF(getHashInnerRecords != NULL, getHashInnerRecords(), NULL)) AS IList<LONG>
            hashLookup := TryCreateJoinHashLookup(joinContext:OnClause, selectCtx:WhereClause, allowWhereEquiKeys, ;
                selectCtx:TableAliases, outerTables, rightTableName, hashInner, state?:NullExtendedTables)
            IF hashLookup != NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
            ENDIF
            RETURN
        ENDIF

        TrySelectJoinLookup(joinContext:OnClause, selectCtx:WhereClause, allowWhereEquiKeys, ;
            selectCtx:TableAliases, outerTables, rightTableName, leftRowCount, rightEstCount, ;
            rightRecords, rightBitmap, getHashInnerRecords, OUT indexLookup, OUT hashLookup, ;
            state?:NullExtendedTables, state?:DirectFieldScope, IIF(getOuterRecords != NULL, selectCtx, NULL), getOuterRecords)
        IF indexLookup != NULL
            RegisterIndexJoin(indexLookup, selectCtx)
        ELSEIF hashLookup != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
        ENDIF
        RETURN

    // Only the final join may send rows directly to the consumer.
    PRIVATE STATIC METHOD AddJoinRow(rows AS List<LONG[]>, row AS LONG[], emit AS Action<LONG[]>) AS VOID
        IF emit == NULL
            rows:Add(row)
        ELSE
            emit(row)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD AppendUnmatchedRightJoinRows(tableCount AS INT, ;
        joinIndex AS INT, rightRecords AS IList<LONG>, matchedRightRecords AS HashSet<LONG>, ;
        joinedRows AS List<LONG[]>, emit AS Action<LONG[]>) AS VOID
        FOREACH VAR rightRecord IN rightRecords
            IF matchedRightRecords:Contains(rightRecord)
                LOOP
            ENDIF
            VAR unmatchedRightRow := LONG[]{tableCount}
            unmatchedRightRow[joinIndex + 2] := rightRecord
            AddJoinRow(joinedRows, unmatchedRightRow, emit)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ComputeNullableJoinSources(source AS FoxSelectContext) AS LOGIC[]
        LOCAL nullableSources := LOGIC[]{source:TableList:Count} AS LOGIC[]
        IF source:HasNestedJoinGroups
            MarkNullableJoinSources(source:FromRoot, FALSE, nullableSources)
        ELSE
            FOR LOCAL joinIndex := 0 AS INT TO source:Joins:Count - 1
                VAR joinKind := source:Joins[joinIndex]:Kind
                IF joinKind == FoxSelectJoinKind.Left
                    nullableSources[joinIndex + 2] := TRUE
                ELSEIF joinKind == FoxSelectJoinKind.Right
                    FOR LOCAL sourceIndex := 0 AS INT TO joinIndex
                        nullableSources[sourceIndex + 1] := TRUE
                    NEXT
                ELSEIF joinKind == FoxSelectJoinKind.Full
                    FOR LOCAL sourceIndex := 0 AS INT TO joinIndex + 1
                        nullableSources[sourceIndex + 1] := TRUE
                    NEXT
                ENDIF
            NEXT
        ENDIF
        RETURN nullableSources

    PRIVATE STATIC METHOD MarkNullableJoinSources(node AS FoxSelectFromNode, inheritedNullable AS LOGIC, ;
        nullableSources AS LOGIC[]) AS VOID
        IF node == NULL
            RETURN
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            IF inheritedNullable
                nullableSources[node:LeafIndex + 1] := TRUE
            ENDIF
            RETURN
        ENDIF
        LOCAL leftNullable := inheritedNullable AS LOGIC
        LOCAL rightNullable := inheritedNullable AS LOGIC
        IF node:JoinKind == FoxSelectJoinKind.Left
            rightNullable := TRUE
        ELSEIF node:JoinKind == FoxSelectJoinKind.Right
            leftNullable := TRUE
        ELSEIF node:JoinKind == FoxSelectJoinKind.Full
            leftNullable := TRUE
            rightNullable := TRUE
        ENDIF
        MarkNullableJoinSources(node:LeftNode, leftNullable, nullableSources)
        MarkNullableJoinSources(node:RightNode, rightNullable, nullableSources)
        RETURN

    PRIVATE STATIC METHOD BuildGroupedJoinRows(selectCtx AS FoxSelectContext, physicalRecordOrder AS LOGIC, ;
        runtimeState AS SqlOuterJoinRuntimeState, childScope AS SqlCorrelationScope, allowStreaming AS LOGIC, ;
        emit AS Action<LONG[]>) AS List<LONG[]>
        LOCAL sourceRecords := List<LONG>[]{selectCtx:TableList:Count} AS List<LONG>[]
        VAR tableRdds := SqlWorkarea.ResolveRdds(selectCtx:TableList)
        VAR joinBundle := CompileJoinPredicatePlans(selectCtx, runtimeState, childScope, !physicalRecordOrder)
        IF allowStreaming .AND. CanStreamJoin(selectCtx, tableRdds, joinBundle:ChildScope)
            runtimeState:OuterJoinRows := StreamGroupedJoin(selectCtx:FromRoot, selectCtx, tableRdds, sourceRecords, ;
                joinBundle, runtimeState)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.StreamingGroupedJoins)
            RETURN NULL
        ENDIF
        VAR rows := BuildGroupedJoinNodeRows(selectCtx:FromRoot, selectCtx, tableRdds, sourceRecords, ;
            joinBundle, physicalRecordOrder, runtimeState, emit)
        runtimeState?:ResetNullState(selectCtx:TableList)
        RETURN rows

    PRIVATE STATIC METHOD StreamGroupedJoin(node AS FoxSelectFromNode, query AS FoxSelectContext, ;
        rdds AS IRdd[], records AS List<LONG>[], bundle AS SqlJoinPredicateBundle, ;
        state AS SqlOuterJoinRuntimeState) AS ISqlSelectRowSource
        VAR rightLeaves := List<INT>{}
        VAR rightTables := List<STRING>{}
        CollectJoinNodeLeaves(node:RightNode, query, rightLeaves, rightTables)
        VAR rightIndex := rightLeaves[0]
        VAR leftTables := query:TableList:GetRange(0, rightIndex)
        VAR rightTable := rightTables[0]
        VAR canSeek := node:RightNode:Kind == FoxSelectFromNodeKind.Source .AND. ;
            (node:JoinKind == FoxSelectJoinKind.Inner .OR. node:JoinKind == FoxSelectJoinKind.Left)
        LOCAL left AS ISqlSelectRowSource
        LOCAL leftCount := -1 AS INT
        IF node:LeftNode:Kind == FoxSelectFromNodeKind.Source
            VAR first := GetOrCollectJoinSourceRecords(records, 0, leftTables[0], NULL, FALSE)
            left := SqlSelectOuterRows{rdds[1], first}
            leftCount := first:Count
        ELSEIF canSeek .AND. MayUseJoinIndex(query, node:OnClause, leftTables, rightTable, FALSE, OUT VAR _)
            VAR rows := BuildGroupedJoinNodeRows(node:LeftNode, query, rdds, records, bundle, FALSE, state)
            left := SqlSelectOuterRows{query:TableList, state, rows, rightIndex}
            leftCount := rows:Count
        ELSE
            left := StreamGroupedJoin(node:LeftNode, query, rdds, records, bundle, state)
        ENDIF

        VAR step := SqlSelectStreamingJoinRows{left, query, rdds, rightIndex, node:JoinKind, ;
            bundle:Plans[node:JoinIndex]?:Plan, state, IIF(rightLeaves:Count > 1, rightLeaves, NULL)}
        // As in the eager tree, skip the right operand for an empty left input
        // unless this join must return unmatched right rows.
        IF node:RightNode:Kind == FoxSelectFromNodeKind.Source
            step:PrepareRight := { current, hasLeft =>
                IF canSeek .AND. leftCount > 0 .AND. leftCount <= (LONG)rdds[rightIndex + 1]:RecCount
                    current:IndexLookup := TryCreateJoinIndexLookup(node:OnClause, NULL, FALSE, query:TableAliases, ;
                        leftTables, rightTable, NULL, NULL, state:NullExtendedTables)
                ENDIF
                IF current:IndexLookup != NULL
                    RegisterIndexJoin(current:IndexLookup, query)
                ELSE
                    current:RightRecords := GetOrCollectJoinSourceRecords(records, rightIndex, rightTable, NULL, FALSE)
                    IF hasLeft .AND. node:OnClause != NULL
                        current:HashLookup := BuildStreamingHash(query, node:OnClause, FALSE, leftTables, ;
                            rightTable, current:RightRecords, state)
                    ENDIF
                ENDIF
            }
        ELSE
            step:PrepareRight := { current, hasLeft =>
                current:RightRows := BuildGroupedJoinNodeRows(node:RightNode, query, rdds, records, bundle, FALSE, state)
                IF hasLeft .AND. current:RightRows:Count > 0 .AND. node:OnClause != NULL
                    current:HashLookup := TryCreateGroupedJoinHashLookup(node:OnClause, query:TableAliases, query, ;
                        rdds, leftTables, rightTables, rightLeaves, current:RightRows, state)
                ENDIF
            }
        ENDIF
        RETURN step

    PRIVATE STATIC METHOD HasRightOrFullJoin(selectCtx AS FoxSelectContext) AS LOGIC
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Right .OR. joinContext:Kind == FoxSelectJoinKind.Full
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD CollectJoinWhereBitmaps(selectCtx AS FoxSelectContext, ;
        physicalRecordOrder AS LOGIC, childScope AS SqlCorrelationScope, adaptive := FALSE AS LOGIC) AS Dictionary<STRING, RecordBitmap>
        LOCAL hasOuter := HasOuterJoin(selectCtx) AS LOGIC
        LOCAL hasRightOrFull := HasRightOrFullJoin(selectCtx) AS LOGIC
        IF !SqlOptimizationsEnabled() .OR. childScope?:HasVolatileExpressions == TRUE .OR. ;
           (physicalRecordOrder .AND. !RuntimeState.Optimize) .OR. ;
           (selectCtx:WhereClause == NULL .AND. !(adaptive .AND. QueryOptimizer.HasJoinRestriction(selectCtx))) .OR. ;
           selectCtx:HasNestedJoinGroups .OR. ;
           (hasOuter .AND. hasRightOrFull) .OR. ;
           HasCorrelatedInSubquery(selectCtx:WhereClause, childScope) .OR. ;
           ContainsPotentiallyVolatileExpression(selectCtx:WhereClause)
            RETURN NULL
        ENDIF
        VAR tableRecordCounts := SqlWorkarea.CollectTableRecordCounts(selectCtx:TableList, TRUE)
        IF tableRecordCounts == NULL
            RETURN NULL
        ENDIF
        LOCAL effectiveAliases := IIF(childScope != NULL, ;
            (IDictionary<STRING,STRING>)childScope:AliasScope, ;
            (IDictionary<STRING,STRING>)selectCtx:TableAliases) AS IDictionary<STRING,STRING>
        VAR hideDeleted := physicalRecordOrder .AND. adaptive .AND. SetDeleted()
        LOCAL plan AS QueryOptimizationPlan
        TRY
            IF hideDeleted
                SetDeleted(FALSE)
            ENDIF
            plan := QueryOptimizer.OptimizeMultiTableQuery( ;
                selectCtx:WhereClause, effectiveAliases, tableRecordCounts, TRUE, ;
                !physicalRecordOrder .AND. CanPruneCrossTableOr(selectCtx), NULL, IIF(adaptive, selectCtx, NULL))
        FINALLY
            IF hideDeleted
                SetDeleted(TRUE)
            ENDIF
        END TRY
        IF plan != NULL .AND. plan:CandidateBitmaps:Count > 0
            RETURN plan:CandidateBitmaps
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD CollectSingleJoinSourceRecords(tableName AS STRING, ;
        candidateBitmap AS RecordBitmap, physicalRecordOrder AS LOGIC) AS List<LONG>
        IF candidateBitmap != NULL .AND. !candidateBitmap:IsAllMatch()
            RETURN MaterializeCandidateRecordList(tableName, candidateBitmap, 0, physicalRecordOrder)
        ENDIF
        IF physicalRecordOrder
            RETURN CollectPhysicalSqlRecords(tableName, 0)
        ENDIF
        VAR tableRdd := SqlWorkarea.GetRddRequired(tableName, "JOIN source")
        VAR tableRecords := List<LONG>{}
        SqlWorkarea.GoTopChecked(tableRdd)
        DO WHILE !tableRdd:EoF
            tableRecords:Add((LONG)tableRdd:RecNo)
            SqlWorkarea.SkipChecked(tableRdd, 1)
        ENDDO
        RETURN tableRecords

    PRIVATE STATIC METHOD MatchesOuterJoin(predicate AS SqlJoinPredicate, bundle AS SqlJoinPredicateBundle, ;
        targets := NULL AS List<KeyValuePair<STRING,LONG>>, runtimeState := NULL AS SqlOuterJoinRuntimeState) AS LOGIC
        IF targets != NULL
            ApplyOutOfScopeJoinSnapshotTargets(targets, runtimeState)
        ENDIF
        IF predicate:RefreshExpression != NULL
            PrepareSubqueryExpression(predicate:RefreshExpression, bundle:ChildScope, ;
                SqlSubqueryPreparationMode.RefreshCorrelated, bundle:SubqueryResults)
        ENDIF
        RETURN MatchesPredicate(predicate:Plan)

    PRIVATE STATIC METHOD CompileJoinPredicatePlans(selectCtx AS FoxSelectContext, ;
        state AS SqlOuterJoinRuntimeState, childScope AS SqlCorrelationScope, selectPlan AS LOGIC) AS SqlJoinPredicateBundle
        VAR plans := List<SqlJoinPredicate>{selectCtx:Joins:Count}
        VAR subqueryResults := SqlSubqueryResultStore{}
        VAR nullExtendedTables := state?:NullExtendedTables
        VAR aliasScope := state?:DirectFieldScope ?? childScope:AliasScope
        VAR evaluationContext := SqlExpressionEvaluationContext{aliasScope, NULL, subqueryResults, NULL, nullExtendedTables, selectPlan}
        evaluationContext:DirectFieldScope := state?:DirectFieldScope
        FOR LOCAL joinIndex := 0 AS INT TO selectCtx:Joins:Count - 1
            VAR onClause := selectCtx:Joins[joinIndex]:OnClause
            IF onClause == NULL
                plans:Add(NULL)
            ELSE
                plans:Add(CompileJoinPredicate(onClause, childScope, evaluationContext))
            ENDIF
        NEXT
        VAR bundle := SqlJoinPredicateBundle{}
        bundle:Plans := plans
        bundle:SubqueryResults := subqueryResults
        bundle:ChildScope := childScope
        RETURN bundle

    PRIVATE STATIC METHOD CollectJoinNodeLeaves(node AS FoxSelectFromNode, selectCtx AS FoxSelectContext, ;
        leafIndices AS List<INT>, tableNames AS List<STRING>) AS VOID
        IF node == NULL
            RETURN
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            leafIndices:Add(node:LeafIndex)
            tableNames:Add((STRING)selectCtx:TableList[node:LeafIndex])
            RETURN
        ENDIF
        CollectJoinNodeLeaves(node:LeftNode, selectCtx, leafIndices, tableNames)
        CollectJoinNodeLeaves(node:RightNode, selectCtx, leafIndices, tableNames)
        RETURN

    // Collect all usable keys even if a residual prevents first-match compaction.
    PRIVATE STATIC METHOD CollectGroupedJoinEquiKeys(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, leftTables AS HashSet<STRING>, ;
        rightTables AS HashSet<STRING>, keys AS IList<SqlEqualityKeyFieldPair>) AS LOGIC
        expression := UnwrapParens(expression)
        IF expression IS SqlLogicExpressionContext VAR logicExpr .AND. logicExpr:Op:Type == XTokenType.AND
            VAR leftOnly := CollectGroupedJoinEquiKeys(logicExpr:Left, tableAliases, leftTables, rightTables, keys)
            RETURN CollectGroupedJoinEquiKeys(logicExpr:Right, tableAliases, leftTables, rightTables, keys) .AND. leftOnly
        ENDIF
        IF expression IS SqlCompareExpressionContext VAR compareExpr .AND. compareExpr:Op:Type == XTokenType.EQ .AND. ;
           compareExpr:Left IS SqlNameExpressionContext VAR leftField .AND. ;
           compareExpr:Right IS SqlNameExpressionContext VAR rightField .AND. ;
           !String.IsNullOrEmpty(leftField:Table) .AND. !String.IsNullOrEmpty(rightField:Table)
            VAR leftDeps := leftField:GetTableDependencies(tableAliases)
            VAR rightDeps := rightField:GetTableDependencies(tableAliases)
            IF leftDeps:Count != 1 .OR. rightDeps:Count != 1
                RETURN FALSE
            ENDIF
            IF leftTables:Contains(leftDeps[0]) .AND. rightTables:Contains(rightDeps[0])
                keys:Add(SqlEqualityKeyFieldPair{leftField, rightField})
                RETURN TRUE
            ELSEIF rightTables:Contains(leftDeps[0]) .AND. leftTables:Contains(rightDeps[0])
                keys:Add(SqlEqualityKeyFieldPair{rightField, leftField})
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD TryBindGroupedJoinKeys(predicate AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        leftTables AS IList<STRING>, rightTables AS IList<STRING>, runtimeState AS SqlOuterJoinRuntimeState, ;
        compiledRight OUT List<SqlExpressionPlan>, requireComplete := FALSE AS LOGIC) AS SqlJoinHashLookup
        compiledRight := NULL
        VAR leftSet := HashSet<STRING>{leftTables, StringComparer.OrdinalIgnoreCase}
        VAR rightSet := HashSet<STRING>{rightTables, StringComparer.OrdinalIgnoreCase}
        VAR keyPairs := List<SqlEqualityKeyFieldPair>{}
        VAR complete := CollectGroupedJoinEquiKeys(predicate, aliases, leftSet, rightSet, keyPairs)
        IF keyPairs:Count == 0 .OR. (requireComplete .AND. !complete)
            RETURN NULL
        ENDIF

        VAR evalContext := SqlExpressionEvaluationContext{aliases, NULL, NULL, NULL, runtimeState?:NullExtendedTables}
        VAR compiledLeft := List<SqlExpressionPlan>{keyPairs:Count}
        compiledRight := List<SqlExpressionPlan>{keyPairs:Count}
        FOREACH VAR pair IN keyPairs
            VAR leftTable := ResolveSourceTable(pair:OuterField:Table, aliases)
            VAR rightTable := ResolveSourceTable(pair:InnerField:Table, aliases)
            IF !SqlEqualityKeyFieldsCompatible(leftTable, pair:OuterField:Name, rightTable, pair:InnerField:Name)
                RETURN NULL
            ENDIF
            LOCAL lp AS SqlExpressionPlan
            LOCAL rp AS SqlExpressionPlan
            TRY
                lp := SqlExpressionExecutor.CompileValue(pair:OuterField, evalContext)
                rp := SqlExpressionExecutor.CompileValue(pair:InnerField, evalContext)
            CATCH failure AS Exception
                IF SqlIndexHelper.IsFatalOrStorageException(failure)
                    THROW
                ENDIF
                RETURN NULL
            END TRY
            IF lp == NULL .OR. rp == NULL
                RETURN NULL
            ENDIF
            compiledLeft:Add(lp)
            compiledRight:Add(rp)
        NEXT

        RETURN SqlJoinHashLookup{compiledLeft}

    PRIVATE STATIC METHOD TryCreateGroupedJoinHashLookup(predicate AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        selectCtx AS FoxSelectContext, tableRdds AS IRdd[], leftTables AS IList<STRING>, rightTables AS IList<STRING>, rightLeaves AS IList<INT>, ;
        rightRows AS List<LONG[]>, runtimeState AS SqlOuterJoinRuntimeState) AS SqlJoinHashLookup
        VAR lookup := TryBindGroupedJoinKeys(predicate, aliases, leftTables, rightTables, runtimeState, OUT VAR compiledRight)
        IF lookup == NULL
            RETURN NULL
        ENDIF
        FOR LOCAL rightIndex := 0 AS INT TO rightRows:Count - 1
            IF rightLeaves == NULL
                PositionJoinSources(selectCtx:TableList, tableRdds, rightRows[rightIndex], runtimeState)
            ELSE
                PositionJoinLeafSources(selectCtx, tableRdds, rightLeaves, rightRows[rightIndex], runtimeState)
            ENDIF
            lookup:AddGroupedRow(compiledRight, rightIndex)
        NEXT
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
        RETURN lookup

    PRIVATE STATIC METHOD BuildGroupedJoinNodeRows(node AS FoxSelectFromNode, selectCtx AS FoxSelectContext, ;
        tableRdds AS IRdd[], sourceRecords AS List<LONG>[], joinBundle AS SqlJoinPredicateBundle, physicalRecordOrder AS LOGIC, ;
        runtimeState AS SqlOuterJoinRuntimeState, emit := NULL AS Action<LONG[]>) AS List<LONG[]>
        VAR rows := List<LONG[]>{}
        IF node == NULL
            RETURN rows
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            VAR tableName := (STRING)selectCtx:TableList[node:LeafIndex]
            VAR leafRecords := GetOrCollectJoinSourceRecords(sourceRecords, node:LeafIndex, tableName, NULL, physicalRecordOrder)
            FOREACH VAR recordNumber IN leafRecords
                VAR row := LONG[]{selectCtx:TableList:Count}
                row[node:LeafIndex + 1] := recordNumber
                rows:Add(row)
            NEXT
            RETURN rows
        ENDIF

        // Rows are immutable and already contain zero for all sources outside their subtree.
        VAR preserveLeft := node:JoinKind == FoxSelectJoinKind.Left .OR. node:JoinKind == FoxSelectJoinKind.Full
        VAR preserveRight := node:JoinKind == FoxSelectJoinKind.Right .OR. node:JoinKind == FoxSelectJoinKind.Full
        VAR leftRows := BuildGroupedJoinNodeRows(node:LeftNode, selectCtx, tableRdds, sourceRecords, joinBundle, physicalRecordOrder, runtimeState)
        IF leftRows:Count == 0 .AND. !preserveRight
            RETURN rows
        ENDIF

        VAR leftLeaves := List<INT>{}
        VAR leftTables := List<STRING>{}
        CollectJoinNodeLeaves(node:LeftNode, selectCtx, leftLeaves, leftTables)
        VAR rightLeaves := List<INT>{}
        VAR rightTables := List<STRING>{}
        CollectJoinNodeLeaves(node:RightNode, selectCtx, rightLeaves, rightTables)
        VAR outOfScopeTargets := BuildOutOfScopeJoinSnapshotTargetsForNode(node, selectCtx, leftLeaves, rightLeaves, runtimeState)
        LOCAL canOptimize := !physicalRecordOrder .AND. SqlOptimizationsEnabled() .AND. ;
            !joinBundle:ChildScope:HasVolatileExpressions .AND. ;
            node:JoinKind != FoxSelectJoinKind.Cross .AND. outOfScopeTargets == NULL .AND. ;
            node:OnClause != NULL .AND. !ContainsPotentiallyVolatileExpression(node:OnClause) AS LOGIC

        // Zero-prescan IndexJoin for an indexed leaf right operand on Inner/Left joins.
        IF canOptimize .AND. node:RightNode:Kind == FoxSelectFromNodeKind.Source .AND. ;
           (node:JoinKind == FoxSelectJoinKind.Inner .OR. node:JoinKind == FoxSelectJoinKind.Left)
            LOCAL rightLeafIndex := node:RightNode:LeafIndex AS INT
            VAR rightTableName := (STRING)selectCtx:TableList[rightLeafIndex]
            VAR rightRdd := tableRdds[rightLeafIndex + 1]
            LOCAL rightEstCount := (LONG)rightRdd:RecCount AS LONG
            IF leftRows:Count <= rightEstCount
                VAR indexLookup := TryCreateJoinIndexLookup(node:OnClause, NULL, FALSE, selectCtx:TableAliases, ;
                    leftTables, rightTableName, NULL, NULL, runtimeState?:NullExtendedTables)
                IF indexLookup != NULL
                    RegisterIndexJoin(indexLookup, selectCtx)
                    VAR predicatePlan := joinBundle:Plans[node:JoinIndex]
                    FOREACH VAR leftRow IN leftRows
                        PositionJoinLeafSources(selectCtx, tableRdds, leftLeaves, leftRow, runtimeState)
                        LOCAL foundMatch := FALSE AS LOGIC
                        FOREACH VAR rightRecNo IN indexLookup:FindMatches()
                            runtimeState?:SetNullExtended(rightTableName, FALSE)
                            SqlWorkarea.GoToChecked(rightRdd, (DWORD)rightRecNo)
                            IF MatchesOuterJoin(predicatePlan, joinBundle)
                                VAR joinedRow := CloneJoinRow(leftRow)
                                joinedRow[rightLeafIndex + 1] := rightRecNo
                                foundMatch := TRUE
                                AddJoinRow(rows, joinedRow, emit)
                            ENDIF
                        NEXT
                        IF !foundMatch .AND. preserveLeft
                            AddJoinRow(rows, leftRow, emit)
                        ENDIF
                    NEXT
                    RETURN rows
                ENDIF
            ENDIF
        ENDIF

        VAR rightRows := BuildGroupedJoinNodeRows(node:RightNode, selectCtx, tableRdds, sourceRecords, joinBundle, physicalRecordOrder, runtimeState)
        IF rightRows:Count == 0 .OR. leftRows:Count == 0
            VAR preserved := IIF(rightRows:Count != 0, rightRows, IIF(preserveLeft, leftRows, rows))
            IF emit == NULL
                RETURN preserved
            ENDIF
            preserved:ForEach(emit)
            RETURN rows
        ENDIF

        VAR lookup := IIF(canOptimize, TryCreateGroupedJoinHashLookup(node:OnClause, selectCtx:TableAliases, ;
            selectCtx, tableRdds, leftTables, rightTables, rightLeaves, rightRows, runtimeState), NULL)
        VAR matchedRightRows := IIF(preserveRight, LOGIC[]{rightRows:Count}, NULL)
        VAR predicate := joinBundle:Plans[node:JoinIndex]
        FOREACH VAR leftRow IN leftRows
            LOCAL foundMatch := FALSE AS LOGIC
            LOCAL candidates := NULL AS List<LONG>
            IF lookup != NULL
                PositionJoinLeafSources(selectCtx, tableRdds, leftLeaves, leftRow, runtimeState)
                candidates := lookup:FindMatches()
            ENDIF
            VAR count := IIF(candidates != NULL, candidates:Count, rightRows:Count)
            FOR LOCAL i := 0 AS INT TO count - 1
                VAR rightIndex := IIF(candidates != NULL, candidates[i], i)
                IF candidates == NULL
                    PositionJoinLeafSources(selectCtx, tableRdds, leftLeaves, leftRow, runtimeState)
                ENDIF
                VAR rightRow := rightRows[rightIndex]
                PositionJoinLeafSources(selectCtx, tableRdds, rightLeaves, rightRow, runtimeState)
                IF node:JoinKind == FoxSelectJoinKind.Cross .OR. MatchesOuterJoin(predicate, joinBundle, outOfScopeTargets, runtimeState)
                    foundMatch := TRUE
                    IF preserveRight
                        matchedRightRows[rightIndex + 1] := TRUE
                    ENDIF
                    AddJoinRow(rows, CombineJoinRows(leftRow, rightRow), emit)
                ENDIF
            NEXT

            IF !foundMatch .AND. preserveLeft
                AddJoinRow(rows, leftRow, emit)
            ENDIF
        NEXT

        IF preserveRight
            FOR LOCAL rightIndex := 0 AS INT TO rightRows:Count - 1
                IF !matchedRightRows[rightIndex + 1]
                    AddJoinRow(rows, rightRows[rightIndex], emit)
                ENDIF
            NEXT
        ENDIF
        RETURN rows

    PRIVATE STATIC METHOD CombineJoinRows(leftRow AS LONG[], rightRow AS LONG[]) AS LONG[]
        VAR result := LONG[]{leftRow:Length}
        FOR LOCAL sourceIndex := 1 AS INT TO leftRow:Length
            IF leftRow[sourceIndex] != 0
                result[sourceIndex] := leftRow[sourceIndex]
            ENDIF
            IF rightRow[sourceIndex] != 0
                result[sourceIndex] := rightRow[sourceIndex]
            ENDIF
        NEXT
        RETURN result

    PRIVATE STATIC METHOD CloneJoinRow(sourceRow AS LONG[]) AS LONG[]
        VAR result := LONG[]{sourceRow:Length}
        FOR LOCAL sourceIndex := 1 AS INT TO sourceRow:Length
            result[sourceIndex] := sourceRow[sourceIndex]
        NEXT
        RETURN result

    PRIVATE STATIC METHOD CaptureWorkAreaRecordNumbers(selectCtx AS FoxSelectContext) AS Dictionary<STRING,LONG>
        VAR result := Dictionary<STRING,LONG>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR sourceName IN selectCtx:TableList
            IF !result:ContainsKey(sourceName)
                VAR rdd := SqlWorkarea.TryGetRdd(sourceName)
                IF rdd != NULL
                    result[sourceName] := (LONG)rdd:RecNo
                ENDIF
            ENDIF
        NEXT
        RETURN result

    PRIVATE STATIC METHOD BuildOutOfScopeJoinSnapshotTargetsForNode(node AS FoxSelectFromNode, ;
        selectCtx AS FoxSelectContext, leftLeaves AS IList<INT>, rightLeaves AS IList<INT>, ;
        runtimeState AS SqlOuterJoinRuntimeState) AS List<KeyValuePair<STRING,LONG>>
        IF !EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled() .OR. ;
           runtimeState == NULL .OR. runtimeState:WorkAreaRecordSnapshot == NULL .OR. ;
           node == NULL .OR. node:OnClause == NULL
            RETURN NULL
        ENDIF
        VAR inScopeLeaves := HashSet<INT>{leftLeaves}
        FOREACH VAR leaf IN rightLeaves
            inScopeLeaves:Add(leaf)
        NEXT
        LOCAL targets := NULL AS List<KeyValuePair<STRING,LONG>>
        VAR dependencies := node:OnClause:GetTableDependencies(selectCtx:TableAliases)
        FOREACH VAR dependency IN dependencies
            LOCAL sourceIndex := -1 AS INT
            FOR LOCAL candidateIndex := 0 AS INT TO selectCtx:TableList:Count - 1
                IF String.Equals((STRING)selectCtx:TableList[candidateIndex], dependency, StringComparison.OrdinalIgnoreCase)
                    sourceIndex := candidateIndex
                    EXIT
                ENDIF
            NEXT
            IF sourceIndex >= 0 .AND. !inScopeLeaves:Contains(sourceIndex)
                IF runtimeState:WorkAreaRecordSnapshot:TryGetValue(dependency, OUT VAR recordNumber) .AND. recordNumber > 0
                    IF targets == NULL
                        targets := List<KeyValuePair<STRING,LONG>>{}
                    ENDIF
                    targets:Add(KeyValuePair<STRING,LONG>{dependency, recordNumber})
                ENDIF
            ENDIF
        NEXT
        RETURN targets

    /// Precomputes out-of-scope comma-group sources and their snapshot record
    /// numbers once per join step so inner row loops avoid repeated AST walks.
    PRIVATE STATIC METHOD BuildOutOfScopeJoinSnapshotTargets(selectCtx AS FoxSelectContext, ;
        joinIndex AS INT, runtimeState AS SqlOuterJoinRuntimeState) AS List<KeyValuePair<STRING,LONG>>
        IF !EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled() .OR. ;
           runtimeState == NULL .OR. runtimeState:WorkAreaRecordSnapshot == NULL .OR. ;
           joinIndex < 0 .OR. joinIndex >= selectCtx:Joins:Count .OR. ;
           selectCtx:Joins[joinIndex]:OnClause == NULL
            RETURN NULL
        ENDIF

        // A comma starts a new table expression. Earlier comma groups are outside
        // the operands of joins in the current group and VFP reads their current row.
        LOCAL scopeStart := 0 AS INT
        FOR LOCAL previousJoin := joinIndex - 1 AS INT DOWNTO 0
            IF selectCtx:Joins[previousJoin]:IsCommaSource
                scopeStart := previousJoin + 1
                EXIT
            ENDIF
        NEXT
        IF scopeStart == 0
            RETURN NULL
        ENDIF

        LOCAL targets := NULL AS List<KeyValuePair<STRING,LONG>>
        VAR dependencies := selectCtx:Joins[joinIndex]:OnClause:GetTableDependencies(selectCtx:TableAliases)
        FOREACH VAR dependency IN dependencies
            LOCAL sourceIndex := -1 AS INT
            FOR LOCAL candidateIndex := 0 AS INT TO selectCtx:TableList:Count - 1
                IF String.Equals((STRING)selectCtx:TableList[candidateIndex], dependency, StringComparison.OrdinalIgnoreCase)
                    sourceIndex := candidateIndex
                    EXIT
                ENDIF
            NEXT
            IF sourceIndex >= 0 .AND. sourceIndex < scopeStart
                IF runtimeState:WorkAreaRecordSnapshot:TryGetValue(dependency, OUT VAR recordNumber) .AND. recordNumber > 0
                    IF targets == NULL
                        targets := List<KeyValuePair<STRING,LONG>>{}
                    ENDIF
                    targets:Add(KeyValuePair<STRING,LONG>{dependency, recordNumber})
                ENDIF
            ENDIF
        NEXT
        RETURN targets

    PRIVATE STATIC METHOD ApplyOutOfScopeJoinSnapshotTargets(targets AS List<KeyValuePair<STRING,LONG>>, ;
        runtimeState := NULL AS SqlOuterJoinRuntimeState) AS VOID
        IF targets == NULL
            RETURN
        ENDIF
        FOREACH VAR target IN targets
            runtimeState?:SetNullExtended(target:Key, FALSE)
            VAR rdd := SqlWorkarea.TryGetRdd(target:Key)
            IF rdd != NULL
                SqlWorkarea.GoToChecked(rdd, (DWORD)target:Value)
            ENDIF
        NEXT
        RETURN

END CLASS

END NAMESPACE
