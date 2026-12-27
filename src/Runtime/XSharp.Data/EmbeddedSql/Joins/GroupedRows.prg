//
// Copyright (c) XSharp B.V. All Rights Reserved.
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

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD BuildGroupedJoinRows(selectCtx AS FoxSelectContext, physicalRecordOrder AS LOGIC, ;
        runtimeState AS SqlOuterJoinRuntimeState, childScope AS SqlCorrelationScope, allowStreaming AS LOGIC, ;
        emit AS Action<LONG[]>) AS SqlTupleRows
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
        ELSEIF canSeek .AND. MayUseJoinIndex(query, node:OnClause, leftTables, rightTable, NULL, OUT VAR _)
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
                    VAR input := SqlJoinLookupInput{node:OnClause, NULL, query:TableAliases, ;
                        leftTables, rightTable, state:NullExtendedTables}
                    current:Lookup := TryCreateJoinIndexLookup(input, NULL, NULL)
                ENDIF
                IF current:Lookup != NULL
                    RegisterJoinLookup(current:Lookup, query)
                ELSE
                    current:RightRecords := GetOrCollectJoinSourceRecords(records, rightIndex, rightTable, NULL, FALSE)
                    IF hasLeft .AND. node:OnClause != NULL
                        current:Lookup := BuildStreamingHash(query, node:OnClause, NULL, leftTables, ;
                            rightTable, current:RightRecords, state)
                        IF current:Lookup == NULL .AND. SqlTemporaryIndexStore.Enabled
                            current:Lookup := TemporaryJoin(bundle:ChildScope, query, node:OnClause, leftTables, rightTables, ;
                                leftCount, current:RightRecords, state:NullExtendedTables)
                        ENDIF
                    ENDIF
                ENDIF
            }
        ELSE
            step:PrepareRight := { current, hasLeft =>
                current:RightRows := BuildGroupedJoinNodeRows(node:RightNode, query, rdds, records, bundle, FALSE, state)
                IF hasLeft .AND. current:RightRows:Count > 0 .AND. node:OnClause != NULL
                    current:Lookup := TryCreateGroupedJoinHashLookup(node:OnClause, query:TableAliases, query, ;
                        rdds, leftTables, rightTables, rightLeaves, current:RightRows, state)
                    IF current:Lookup == NULL .AND. SqlTemporaryIndexStore.Enabled
                        current:Lookup := TemporaryJoin(bundle:ChildScope, query, node:OnClause, leftTables, rightTables, ;
                            leftCount, NULL, state:NullExtendedTables, current:RightRows, ;
                            { slot => SqlRowPosition.RestoreLeaves(query:TableList, rdds, rightLeaves, current:RightRows[slot - 1], state) })
                    ENDIF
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
        physicalRecordOrder AS LOGIC, childScope AS SqlCorrelationScope, whereKeys OUT SqlExpressionContext, ;
        adaptive := FALSE AS LOGIC) AS Dictionary<STRING, RecordBitmap>
        whereKeys := NULL
        IF !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. childScope:HasVolatileExpressions .OR. ;
           (physicalRecordOrder .AND. !RuntimeState.Optimize) .OR. ;
           (selectCtx:WhereClause == NULL .AND. !(adaptive .AND. QueryOptimizer.HasJoinRestriction(selectCtx))) .OR. ;
           selectCtx:HasNestedJoinGroups .OR. HasRightOrFullJoin(selectCtx) .OR. ;
           !HasSafeJoinPredicates(selectCtx, childScope:AliasScope, FALSE, SqlPredicateUse.Candidate)
            RETURN NULL
        ENDIF
        VAR hasOuter := HasOuterJoin(selectCtx)
        VAR candidate := IIF(physicalRecordOrder, selectCtx:WhereClause, ;
            JoinCandidate(selectCtx:WhereClause, childScope, hasOuter))
        IF !hasOuter
            whereKeys := candidate
        ENDIF
        IF candidate == NULL .AND. !adaptive
            RETURN NULL
        ENDIF
        VAR tableRecordCounts := SqlWorkarea.CollectTableRecordCounts(selectCtx:TableList, TRUE)
        IF tableRecordCounts == NULL
            RETURN NULL
        ENDIF
        VAR hideDeleted := physicalRecordOrder .AND. adaptive .AND. SetDeleted()
        LOCAL bitmaps AS Dictionary<STRING, RecordBitmap>
        TRY
            IF hideDeleted
                SetDeleted(FALSE)
            ENDIF
            bitmaps := JoinBitmaps(candidate, childScope:AliasScope, tableRecordCounts, ;
                !physicalRecordOrder .AND. CanPruneCrossTableOr(selectCtx), NULL, IIF(adaptive, selectCtx, NULL))
        FINALLY
            IF hideDeleted
                SetDeleted(TRUE)
            ENDIF
        END TRY
        RETURN IIF(bitmaps:Count > 0, bitmaps, NULL)

    PRIVATE STATIC METHOD CollectSingleJoinSourceRecords(tableName AS STRING, ;
        candidateBitmap AS RecordBitmap, physicalRecordOrder AS LOGIC) AS List<LONG>
        IF candidateBitmap != NULL
            RETURN MaterializeCandidateRecordList(tableName, candidateBitmap, 0, physicalRecordOrder)
        ENDIF
        IF physicalRecordOrder
            RETURN SqlWorkarea.CollectPhysicalRecords(tableName, 0)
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
        VAR evaluationContext := SqlExpressionEvaluationContext{aliasScope, subqueryResults, NULL, nullExtendedTables, selectPlan}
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

    // Report null extension inside this operand, excluding the join that consumes it.
    PRIVATE STATIC METHOD CollectJoinNodeLeaves(node AS FoxSelectFromNode, selectCtx AS FoxSelectContext, ;
        leafIndices AS List<INT>, tableNames AS List<STRING>) AS LOGIC
        IF node == NULL
            RETURN FALSE
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            leafIndices:Add(node:LeafIndex)
            tableNames:Add((STRING)selectCtx:TableList[node:LeafIndex])
            RETURN FALSE
        ENDIF
        VAR leftNullable := CollectJoinNodeLeaves(node:LeftNode, selectCtx, leafIndices, tableNames)
        VAR rightNullable := CollectJoinNodeLeaves(node:RightNode, selectCtx, leafIndices, tableNames)
        RETURN leftNullable .OR. rightNullable .OR. ;
            (node:JoinKind != FoxSelectJoinKind.Inner .AND. node:JoinKind != FoxSelectJoinKind.Cross)

    PRIVATE STATIC METHOD TryBindGroupedJoinKeys(predicate AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        leftTables AS IList<STRING>, rightTables AS IList<STRING>, runtimeState AS SqlOuterJoinRuntimeState, ;
        compiledRight OUT List<SqlExpressionPlan>, requireComplete := FALSE AS LOGIC) AS SqlJoinHashLookup
        compiledRight := NULL
        VAR keyPairs := List<SqlEqualityKeyFieldPair>{}
        VAR scope := IIF(aliases IS SqlAliasScope VAR scoped, scoped, SqlAliasScope{aliases})
        VAR complete := FindHashJoinKeys(predicate, scope, leftTables, rightTables, keyPairs)
        IF (requireComplete .AND. !complete) .OR. !PrepareHashJoinKeys(REF keyPairs, requireComplete)
            RETURN NULL
        ENDIF

        VAR evalContext := SqlExpressionEvaluationContext{aliases, NULL, NULL, runtimeState?:NullExtendedTables}
        VAR compiledLeft := List<SqlExpressionPlan>{keyPairs:Count}
        compiledRight := List<SqlExpressionPlan>{keyPairs:Count}
        FOREACH VAR pair IN keyPairs
            IF !SqlExpressionExecutor.TryCompileValue(pair:OuterField, evalContext, OUT VAR lp) .OR. ;
               !SqlExpressionExecutor.TryCompileValue(pair:InnerField, evalContext, OUT VAR rp)
                RETURN NULL
            ENDIF
            compiledLeft:Add(lp)
            compiledRight:Add(rp)
        NEXT

        RETURN SqlJoinHashLookup{compiledLeft}

    PRIVATE STATIC METHOD TryCreateGroupedJoinHashLookup(predicate AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        selectCtx AS FoxSelectContext, tableRdds AS IRdd[], leftTables AS IList<STRING>, rightTables AS IList<STRING>, rightLeaves AS IList<INT>, ;
        rightRows AS SqlTupleRows, runtimeState AS SqlOuterJoinRuntimeState) AS SqlJoinHashLookup
        VAR lookup := TryBindGroupedJoinKeys(predicate, aliases, leftTables, rightTables, runtimeState, OUT VAR compiledRight)
        IF lookup == NULL
            RETURN NULL
        ENDIF
        FOR LOCAL rightIndex := 0 AS INT TO rightRows:Count - 1
            IF rightLeaves == NULL
                SqlRowPosition.Restore(selectCtx:TableList, tableRdds, rightRows[rightIndex], runtimeState)
            ELSE
                SqlRowPosition.RestoreLeaves(selectCtx:TableList, tableRdds, rightLeaves, rightRows[rightIndex], runtimeState)
            ENDIF
            TRY
                lookup:AddGroupedRow(compiledRight, rightIndex)
            CATCH AS SqlSpillException
                lookup:Discard()
                RETURN NULL
            END TRY
        NEXT
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
        RETURN lookup

    PRIVATE STATIC METHOD BuildGroupedJoinNodeRows(node AS FoxSelectFromNode, selectCtx AS FoxSelectContext, ;
        tableRdds AS IRdd[], sourceRecords AS List<LONG>[], joinBundle AS SqlJoinPredicateBundle, physicalRecordOrder AS LOGIC, ;
        runtimeState AS SqlOuterJoinRuntimeState, emit := NULL AS Action<LONG[]>) AS SqlTupleRows
        VAR rows := SqlTupleRows{}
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
        VAR leftNullable := CollectJoinNodeLeaves(node:LeftNode, selectCtx, leftLeaves, leftTables)
        VAR rightLeaves := List<INT>{}
        VAR rightTables := List<STRING>{}
        VAR rightNullable := CollectJoinNodeLeaves(node:RightNode, selectCtx, rightLeaves, rightTables)
        VAR outOfScopeTargets := BuildOutOfScopeJoinSnapshotTargetsForNode(node, selectCtx, leftLeaves, rightLeaves, runtimeState)
        LOCAL onKeys := NULL AS SqlExpressionContext
        IF !physicalRecordOrder .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. !joinBundle:ChildScope:HasVolatileExpressions .AND. ;
           node:JoinKind != FoxSelectJoinKind.Cross .AND. outOfScopeTargets == NULL
            onKeys := JoinCandidate(node:OnClause, joinBundle:ChildScope, leftNullable .OR. rightNullable)
        ENDIF

        // Zero-prescan IndexJoin for an indexed leaf right operand on Inner/Left joins.
        IF onKeys != NULL .AND. node:RightNode:Kind == FoxSelectFromNodeKind.Source .AND. ;
           (node:JoinKind == FoxSelectJoinKind.Inner .OR. node:JoinKind == FoxSelectJoinKind.Left)
            LOCAL rightLeafIndex := node:RightNode:LeafIndex AS INT
            VAR rightTableName := (STRING)selectCtx:TableList[rightLeafIndex]
            VAR rightRdd := tableRdds[rightLeafIndex + 1]
            LOCAL rightEstCount := (LONG)rightRdd:RecCount AS LONG
            IF leftRows:Count <= rightEstCount
                VAR input := SqlJoinLookupInput{onKeys, NULL, joinBundle:ChildScope:AliasScope, ;
                    leftTables, rightTableName, runtimeState?:NullExtendedTables}
                VAR indexLookup := TryCreateJoinIndexLookup(input, NULL, NULL)
                IF indexLookup != NULL
                    RegisterIndexJoin(indexLookup, selectCtx)
                    VAR predicatePlan := joinBundle:Plans[node:JoinIndex]
                    FOREACH VAR leftRow IN leftRows
                        SqlRowPosition.RestoreLeaves(selectCtx:TableList, tableRdds, leftLeaves, leftRow, runtimeState)
                        LOCAL foundMatch := FALSE AS LOGIC
                        VAR matches := SqlCandidates{indexLookup}
                        FOR LOCAL i := 0 AS INT TO matches:Count - 1
                            VAR rightRecNo := matches:At(i)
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
                    leftRows:Dispose()
                    RETURN rows
                ENDIF
            ENDIF
        ENDIF

        VAR rightRows := BuildGroupedJoinNodeRows(node:RightNode, selectCtx, tableRdds, sourceRecords, joinBundle, physicalRecordOrder, runtimeState)
        IF rightRows:Count == 0 .OR. leftRows:Count == 0
            VAR preserved := IIF(rightRows:Count != 0, rightRows, IIF(preserveLeft, leftRows, rows))
            IF preserved != leftRows
                leftRows:Dispose()
            ENDIF
            IF preserved != rightRows
                rightRows:Dispose()
            ENDIF
            IF emit == NULL
                RETURN preserved
            ENDIF
            FOREACH VAR row IN preserved
                emit(row)
            NEXT
            preserved:Dispose()
            RETURN rows
        ENDIF

        USING VAR hash := IIF(onKeys != NULL, TryCreateGroupedJoinHashLookup(onKeys, joinBundle:ChildScope:AliasScope, ;
            selectCtx, tableRdds, leftTables, rightTables, rightLeaves, rightRows, runtimeState), NULL)
        LOCAL lookup := hash AS ISqlCandidateLookup
        IF lookup == NULL .AND. onKeys != NULL .AND. SqlTemporaryIndexStore.Enabled
            lookup := TemporaryJoin(joinBundle:ChildScope, selectCtx, onKeys, leftTables, rightTables, ;
                leftRows:Count, NULL, runtimeState:NullExtendedTables, rightRows, ;
                { slot => SqlRowPosition.RestoreLeaves(selectCtx:TableList, tableRdds, rightLeaves, rightRows[slot - 1], runtimeState) })
        ENDIF
        USING VAR matchedRightRows := IIF(preserveRight, SqlMatchedRecords{rightRows:Count}, NULL)
        VAR predicate := joinBundle:Plans[node:JoinIndex]
        FOREACH VAR leftRow IN leftRows
            LOCAL foundMatch := FALSE AS LOGIC
            IF lookup != NULL
                SqlRowPosition.RestoreLeaves(selectCtx:TableList, tableRdds, leftLeaves, leftRow, runtimeState)
            ENDIF
            VAR candidates := SqlCandidates{lookup, NULL, rightRows:Count}
            FOR LOCAL i := 0 AS INT TO candidates:Count - 1
                VAR rightIndex := candidates:At(i)
                // A declined probe follows the same positioning rules as an unindexed scan.
                IF !candidates:Probed
                    SqlRowPosition.RestoreLeaves(selectCtx:TableList, tableRdds, leftLeaves, leftRow, runtimeState)
                ENDIF
                VAR rightRow := rightRows[rightIndex]
                SqlRowPosition.RestoreLeaves(selectCtx:TableList, tableRdds, rightLeaves, rightRow, runtimeState)
                IF node:JoinKind == FoxSelectJoinKind.Cross .OR. MatchesOuterJoin(predicate, joinBundle, outOfScopeTargets, runtimeState)
                    foundMatch := TRUE
                    IF preserveRight
                        matchedRightRows:Add(rightIndex)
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
                IF !matchedRightRows:Contains(rightIndex)
                    AddJoinRow(rows, rightRows[rightIndex], emit)
                ENDIF
            NEXT
        ENDIF
        leftRows:Dispose()
        rightRows:Dispose()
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
        inScopeLeaves:UnionWith(rightLeaves)
        RETURN JoinSnapshotTargets(selectCtx, node:OnClause, runtimeState, selectCtx:TableList:Count, inScopeLeaves)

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

        RETURN JoinSnapshotTargets(selectCtx, selectCtx:Joins[joinIndex]:OnClause, runtimeState, scopeStart)

    PRIVATE STATIC METHOD JoinSnapshotTargets(selectCtx AS FoxSelectContext, onClause AS SqlExpressionContext, ;
        runtimeState AS SqlOuterJoinRuntimeState, limit AS INT, inScopeLeaves := NULL AS HashSet<INT>) AS List<KeyValuePair<STRING,LONG>>
        LOCAL targets := NULL AS List<KeyValuePair<STRING,LONG>>
        FOREACH VAR dependency IN onClause:GetTableDependencies(selectCtx:TableAliases)
            FOR VAR sourceIndex := 0 TO limit - 1
                IF !String.Equals(selectCtx:TableList[sourceIndex], dependency, StringComparison.OrdinalIgnoreCase)
                    LOOP
                ENDIF
                IF (inScopeLeaves == NULL .OR. !inScopeLeaves:Contains(sourceIndex)) .AND. ;
                   runtimeState:WorkAreaRecordSnapshot:TryGetValue(dependency, OUT VAR recordNumber) .AND. recordNumber > 0
                    targets ??= List<KeyValuePair<STRING,LONG>>{}
                    targets:Add(KeyValuePair<STRING,LONG>{dependency, recordNumber})
                ENDIF
                EXIT
            NEXT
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
