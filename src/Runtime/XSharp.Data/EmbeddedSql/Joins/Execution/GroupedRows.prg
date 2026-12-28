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

INTERNAL STATIC CLASS SqlGroupedJoin
    INTERNAL STATIC METHOD Build(selectCtx AS FoxSelectContext, physicalRecordOrder AS LOGIC, ;
        runtimeState AS SqlOuterJoinRuntimeState, childScope AS SqlCorrelationScope, allowStreaming AS LOGIC, ;
        emit AS Action<LONG[]>) AS SqlJoinResult
        LOCAL sourceRecords := List<LONG>[]{selectCtx:TableList:Count} AS List<LONG>[]
        VAR tableRdds := SqlWorkarea.ResolveRdds(selectCtx:TableList)
        VAR joinBundle := SqlJoinPredicateBundle.Bind(selectCtx, runtimeState, childScope, !physicalRecordOrder)
        IF allowStreaming .AND. SqlJoinEligibility.CanStreamJoin(selectCtx, tableRdds, joinBundle:ChildScope)
            VAR source := StreamGroupedJoin(selectCtx:FromRoot, selectCtx, tableRdds, sourceRecords, ;
                joinBundle, runtimeState)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.StreamingGroupedJoins)
            RETURN SqlJoinResult{}{Source := source}
        ENDIF
        VAR rows := BuildGroupedJoinNodeRows(selectCtx:FromRoot, selectCtx, tableRdds, sourceRecords, ;
            joinBundle, physicalRecordOrder, runtimeState, emit)
        runtimeState?:ResetNullState(selectCtx:TableList)
        RETURN SqlJoinResult{}{Tuples := rows}

    PRIVATE STATIC METHOD StreamGroupedJoin(node AS FoxSelectFromNode, query AS FoxSelectContext, ;
        rdds AS IRdd[], records AS List<LONG>[], bundle AS SqlJoinPredicateBundle, ;
        state AS SqlOuterJoinRuntimeState) AS ISqlSelectRowSource
        VAR rightLeaves := List<INT>{}
        VAR rightTables := List<STRING>{}
        SqlJoinTreeAnalysis.CollectLeaves(node:RightNode, query, rightLeaves, rightTables)
        VAR rightIndex := rightLeaves[0]
        VAR leftTables := query:TableList:GetRange(0, rightIndex)
        VAR rightTable := rightTables[0]
        VAR canSeek := node:RightNode:Kind == FoxSelectFromNodeKind.Source .AND. ;
            (node:JoinKind == FoxSelectJoinKind.Inner .OR. node:JoinKind == FoxSelectJoinKind.Left)
        LOCAL left AS ISqlSelectRowSource
        LOCAL leftCount := -1 AS INT
        IF node:LeftNode:Kind == FoxSelectFromNodeKind.Source
            VAR first := SqlJoinTuples.SourceRecords(records, 0, leftTables[0], NULL, FALSE)
            left := SqlSelectOuterRows{rdds[1], first}
            leftCount := first:Count
        ELSEIF canSeek .AND. SqlJoinEligibility.MayUseJoinIndex(query, node:OnClause, leftTables, rightTable, NULL, OUT VAR _)
            VAR rows := BuildGroupedJoinNodeRows(node:LeftNode, query, rdds, records, bundle, FALSE, state)
            left := SqlSelectOuterRows{query:TableList, state, rows, rightIndex}
            leftCount := rows:Count
        ELSE
            left := StreamGroupedJoin(node:LeftNode, query, rdds, records, bundle, state)
        ENDIF

        VAR step := SqlSelectStreamingJoinRows{left, query, rdds, rightIndex, ;
            SqlJoinStep{node:JoinKind, bundle, node:JoinIndex}, state, IIF(rightLeaves:Count > 1, rightLeaves, NULL)}
        // As in the eager tree, skip the right operand for an empty left input
        // unless this join must return unmatched right rows.
        IF node:RightNode:Kind == FoxSelectFromNodeKind.Source
            step:PrepareRight := { current, hasLeft =>
                IF canSeek .AND. leftCount > 0 .AND. leftCount <= (LONG)rdds[rightIndex + 1]:RecCount
                    VAR input := SqlJoinLookupInput{node:OnClause, NULL, query:TableAliases, ;
                        leftTables, rightTable, state:NullExtendedTables}
                    current:Lookup := SqlJoinLookupPlanner.TryCreateJoinIndexLookup(input, NULL, NULL)
                ENDIF
                IF current:Lookup != NULL
                    SqlJoinPlanner.RegisterJoinLookup(current:Lookup, query)
                ELSE
                    current:RightRecords := SqlJoinTuples.SourceRecords(records, rightIndex, rightTable, NULL, FALSE)
                    IF hasLeft .AND. node:OnClause != NULL
                        current:Lookup := SqlJoinPlanner.BuildStreamingHash(query, node:OnClause, NULL, leftTables, ;
                            rightTable, current:RightRecords, state)
                        IF current:Lookup == NULL .AND. SqlTemporaryIndexStore.Enabled
                            current:Lookup := SqlTemporaryBinding.Records(bundle:ChildScope, query, node:OnClause, leftTables, rightTables, ;
                                leftCount, current:RightRecords, state:NullExtendedTables)
                        ENDIF
                    ENDIF
                ENDIF
            }
        ELSE
            step:PrepareRight := { current, hasLeft =>
                current:RightRows := BuildGroupedJoinNodeRows(node:RightNode, query, rdds, records, bundle, FALSE, state)
                IF hasLeft .AND. current:RightRows:Count > 0 .AND. node:OnClause != NULL
                    current:Lookup := SqlJoinLookupPlanner.TryCreateGroupedJoinHashLookup(node:OnClause, query:TableAliases, query, ;
                        rdds, leftTables, rightTables, rightLeaves, current:RightRows, state)
                    IF current:Lookup == NULL .AND. SqlTemporaryIndexStore.Enabled
                        current:Lookup := SqlTemporaryBinding.Tuples(bundle:ChildScope, query, node:OnClause, leftTables, rightTables, ;
                            leftCount, current:RightRows, state:NullExtendedTables, ;
                            { slot => SqlRowPosition.RestoreLeaves(query:TableList, rdds, rightLeaves, current:RightRows[slot - 1], state) })
                    ENDIF
                ENDIF
            }
        ENDIF
        RETURN step

    PRIVATE STATIC METHOD BuildGroupedJoinNodeRows(node AS FoxSelectFromNode, selectCtx AS FoxSelectContext, ;
        tableRdds AS IRdd[], sourceRecords AS List<LONG>[], joinBundle AS SqlJoinPredicateBundle, physicalRecordOrder AS LOGIC, ;
        runtimeState AS SqlOuterJoinRuntimeState, emit := NULL AS Action<LONG[]>) AS SqlTupleRows
        VAR rows := SqlTupleRows{}
        IF node == NULL
            RETURN rows
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            VAR tableName := (STRING)selectCtx:TableList[node:LeafIndex]
            VAR leafRecords := SqlJoinTuples.SourceRecords(sourceRecords, node:LeafIndex, tableName, NULL, physicalRecordOrder)
            FOREACH VAR recordNumber IN leafRecords
                VAR row := LONG[]{selectCtx:TableList:Count}
                row[node:LeafIndex + 1] := recordNumber
                rows:Add(row)
            NEXT
            RETURN rows
        ENDIF

        // Rows are immutable and already contain zero for all sources outside their subtree.
        VAR step := SqlJoinStep{node:JoinKind, joinBundle, node:JoinIndex}
        VAR leftRows := BuildGroupedJoinNodeRows(node:LeftNode, selectCtx, tableRdds, sourceRecords, joinBundle, physicalRecordOrder, runtimeState)
        IF leftRows:Count == 0 .AND. !step:PreserveRight
            RETURN rows
        ENDIF

        VAR leftLeaves := List<INT>{}
        VAR leftTables := List<STRING>{}
        VAR leftNullable := SqlJoinTreeAnalysis.CollectLeaves(node:LeftNode, selectCtx, leftLeaves, leftTables)
        VAR rightLeaves := List<INT>{}
        VAR rightTables := List<STRING>{}
        VAR rightNullable := SqlJoinTreeAnalysis.CollectLeaves(node:RightNode, selectCtx, rightLeaves, rightTables)
        VAR outOfScopeTargets := SqlJoinSnapshot.ForNode(node, selectCtx, leftLeaves, rightLeaves, runtimeState)
        LOCAL onKeys := NULL AS SqlExpressionContext
        IF !physicalRecordOrder .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. !joinBundle:ChildScope:HasVolatileExpressions .AND. ;
           node:JoinKind != FoxSelectJoinKind.Cross .AND. outOfScopeTargets == NULL
            onKeys := SqlJoinCandidates.JoinCandidate(node:OnClause, joinBundle:ChildScope, leftNullable .OR. rightNullable)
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
                VAR indexLookup := SqlJoinLookupPlanner.TryCreateJoinIndexLookup(input, NULL, NULL)
                IF indexLookup != NULL
                    SqlJoinPlanner.RegisterIndexJoin(indexLookup, selectCtx)
                    FOREACH VAR leftRow IN leftRows
                        SqlRowPosition.RestoreLeaves(selectCtx:TableList, tableRdds, leftLeaves, leftRow, runtimeState)
                        VAR matches := step:BeginLeft(indexLookup)
                        FOR LOCAL i := 0 AS INT TO matches:Count - 1
                            VAR rightRecNo := matches:At(i)
                            runtimeState?:SetNullExtended(rightTableName, FALSE)
                            SqlWorkarea.GoToChecked(rightRdd, (DWORD)rightRecNo)
                            IF step:Matches(rightRecNo)
                                VAR joinedRow := (LONG[])leftRow:Clone()
                                joinedRow[rightLeafIndex + 1] := rightRecNo
                                SqlJoinTuples.Emit(rows, joinedRow, emit)
                            ENDIF
                        NEXT
                        IF step:UnmatchedLeft
                            SqlJoinTuples.Emit(rows, leftRow, emit)
                        ENDIF
                    NEXT
                    leftRows:Dispose()
                    RETURN rows
                ENDIF
            ENDIF
        ENDIF

        VAR rightRows := BuildGroupedJoinNodeRows(node:RightNode, selectCtx, tableRdds, sourceRecords, joinBundle, physicalRecordOrder, runtimeState)
        IF rightRows:Count == 0 .OR. leftRows:Count == 0
            VAR preserved := IIF(rightRows:Count != 0, rightRows, IIF(step:PreserveLeft, leftRows, rows))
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

        USING VAR hash := IIF(onKeys != NULL, SqlJoinLookupPlanner.TryCreateGroupedJoinHashLookup(onKeys, joinBundle:ChildScope:AliasScope, ;
            selectCtx, tableRdds, leftTables, rightTables, rightLeaves, rightRows, runtimeState), NULL)
        LOCAL lookup := hash AS ISqlCandidateLookup
        IF lookup == NULL .AND. onKeys != NULL .AND. SqlTemporaryIndexStore.Enabled
            lookup := SqlTemporaryBinding.Tuples(joinBundle:ChildScope, selectCtx, onKeys, leftTables, rightTables, ;
                leftRows:Count, rightRows, runtimeState:NullExtendedTables, ;
                { slot => SqlRowPosition.RestoreLeaves(selectCtx:TableList, tableRdds, rightLeaves, rightRows[slot - 1], runtimeState) })
        ENDIF
        USING VAR matchedRightRows := step:TrackRight(rightRows:Count)
        FOREACH VAR leftRow IN leftRows
            IF lookup != NULL
                SqlRowPosition.RestoreLeaves(selectCtx:TableList, tableRdds, leftLeaves, leftRow, runtimeState)
            ENDIF
            VAR candidates := step:BeginLeft(lookup, NULL, rightRows:Count)
            FOR LOCAL i := 0 AS INT TO candidates:Count - 1
                VAR rightIndex := candidates:At(i)
                // A declined probe follows the same positioning rules as an unindexed scan.
                IF !candidates:Probed
                    SqlRowPosition.RestoreLeaves(selectCtx:TableList, tableRdds, leftLeaves, leftRow, runtimeState)
                ENDIF
                VAR rightRow := rightRows[rightIndex]
                SqlRowPosition.RestoreLeaves(selectCtx:TableList, tableRdds, rightLeaves, rightRow, runtimeState)
                IF step:Matches(rightIndex, outOfScopeTargets, runtimeState)
                    SqlJoinTuples.Emit(rows, SqlJoinTuples.Combine(leftRow, rightRow), emit)
                ENDIF
            NEXT

            IF step:UnmatchedLeft
                SqlJoinTuples.Emit(rows, leftRow, emit)
            ENDIF
        NEXT

        IF step:PreserveRight
            FOR LOCAL rightIndex := 0 AS INT TO rightRows:Count - 1
                IF !matchedRightRows:Contains(rightIndex)
                    SqlJoinTuples.Emit(rows, rightRows[rightIndex], emit)
                ENDIF
            NEXT
        ENDIF
        leftRows:Dispose()
        rightRows:Dispose()
        RETURN rows
END CLASS

END NAMESPACE
