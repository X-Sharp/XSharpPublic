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

INTERNAL SEALED PARTIAL CLASS SqlGroupedJoin
    INTERNAL STATIC METHOD Build(selectCtx AS FoxSelectContext, physicalRecordOrder AS LOGIC, ;
        runtimeState AS SqlOuterJoinRuntimeState, childScope AS SqlCorrelationScope, allowStreaming AS LOGIC, ;
        emit AS Action<LONG[]>) AS SqlJoinResult
        LOCAL sourceRecords := List<LONG>[]{selectCtx:TableList:Count} AS List<LONG>[]
        VAR tableRdds := SqlWorkarea.ResolveRdds(selectCtx:TableList)
        VAR joinBundle := SqlJoinPredicateBundle.Bind(selectCtx, runtimeState, childScope, !physicalRecordOrder)
        VAR tree := SqlGroupedJoin{}{Query := selectCtx, State := runtimeState, Rdds := tableRdds, ;
            Records := sourceRecords, Bundle := joinBundle, Physical := physicalRecordOrder}
        IF allowStreaming .AND. SqlJoinEligibility.CanStreamJoin(selectCtx, tableRdds, joinBundle:ChildScope)
            VAR source := tree:Stream(selectCtx:FromRoot)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.StreamingGroupedJoins)
            RETURN SqlJoinResult{}{Source := source}
        ENDIF
        VAR rows := tree:Materialize(selectCtx:FromRoot, emit)
        runtimeState?:ResetNullState(selectCtx:TableList)
        RETURN SqlJoinResult{}{Tuples := rows}

    PRIVATE METHOD Stream(node AS FoxSelectFromNode) AS ISqlSelectRowSource
        VAR rightLeaves := List<INT>{}
        VAR rightTables := List<STRING>{}
        SqlJoinTreeAnalysis.CollectLeaves(node:RightNode, SELF:Query, rightLeaves, rightTables)
        VAR rightIndex := rightLeaves[0]
        VAR leftTables := SELF:Query:TableList:GetRange(0, rightIndex)
        VAR rightTable := rightTables[0]
        VAR canSeek := CanSeekLeaf(node)
        LOCAL left AS ISqlSelectRowSource
        LOCAL leftCount := -1 AS INT
        IF node:LeftNode:Kind == FoxSelectFromNodeKind.Source
            VAR first := SqlJoinTuples.SourceRecords(SELF:Records, 0, leftTables[0], NULL, FALSE)
            left := SqlSelectOuterRows{SELF:Rdds[1], first}
            leftCount := first:Count
        ELSEIF canSeek .AND. SqlJoinEligibility.MayUseJoinIndex(SELF:Query, node:OnClause, leftTables, rightTable, NULL, OUT VAR _)
            VAR rows := SELF:Materialize(node:LeftNode)
            left := SqlSelectOuterRows{SELF:Query:TableList, SELF:State, rows, rightIndex}
            leftCount := rows:Count
        ELSE
            left := SELF:Stream(node:LeftNode)
        ENDIF

        VAR step := SqlSelectStreamingJoinRows{left, SELF:Query, SELF:Rdds, rightIndex, ;
            SqlJoinStep{node:JoinKind, SELF:Bundle, node:JoinIndex}, SELF:State, IIF(rightLeaves:Count > 1, rightLeaves, NULL)}
        // As in the eager tree, skip the right operand for an empty left input
        // unless this join must return unmatched right rows.
        IF node:RightNode:Kind == FoxSelectFromNodeKind.Source
            step:PrepareRight := { current, hasLeft =>
                IF canSeek .AND. leftCount > 0
                    current:Lookup := SELF:LeafIndex(node:OnClause, SELF:Query:TableAliases, leftTables, rightIndex, leftCount)
                ENDIF
                IF current:Lookup != NULL
                    SqlJoinPlanner.RegisterJoinLookup(current:Lookup, SELF:Query)
                ELSE
                    current:RightRecords := SqlJoinTuples.SourceRecords(SELF:Records, rightIndex, rightTable, NULL, FALSE)
                    IF hasLeft .AND. node:OnClause != NULL
                        current:Lookup := SqlJoinPlanner.BuildStreamingHash(SELF:Query, node:OnClause, NULL, leftTables, ;
                            rightTable, current:RightRecords, SELF:State)
                        IF current:Lookup == NULL .AND. SqlTemporaryIndexStore.Enabled
                            current:Lookup := SqlTemporaryBinding.Records(SELF:Bundle:ChildScope, SELF:Query, node:OnClause, leftTables, rightTables, ;
                                leftCount, current:RightRecords, SELF:State:NullExtendedTables)
                        ENDIF
                    ENDIF
                ENDIF
            }
        ELSE
            step:PrepareRight := { current, hasLeft =>
                current:RightRows := SELF:Materialize(node:RightNode)
                IF hasLeft .AND. current:RightRows:Count > 0 .AND. node:OnClause != NULL
                    current:Lookup := SELF:TupleLookup(node:OnClause, SELF:Query:TableAliases, leftTables, rightTables, ;
                        rightLeaves, leftCount, current:RightRows)
                ENDIF
            }
        ENDIF
        RETURN step

    PRIVATE METHOD Materialize(node AS FoxSelectFromNode, emit := NULL AS Action<LONG[]>) AS SqlTupleRows
        VAR rows := SqlTupleRows{}
        LOCAL leftRows := NULL AS SqlTupleRows
        LOCAL rightRows := NULL AS SqlTupleRows
        TRY
            IF node == NULL
                RETURN rows
            ENDIF
            IF node:Kind == FoxSelectFromNodeKind.Source
                SELF:ReadLeaf(node, rows)
                RETURN rows
            ENDIF

            VAR step := SqlJoinStep{node:JoinKind, SELF:Bundle, node:JoinIndex}
            leftRows := SELF:Materialize(node:LeftNode)
            IF leftRows:Count == 0 .AND. !step:PreserveRight
                RETURN rows
            ENDIF
            VAR leftLeaves := List<INT>{}
            VAR leftTables := List<STRING>{}
            VAR leftNullable := SqlJoinTreeAnalysis.CollectLeaves(node:LeftNode, SELF:Query, leftLeaves, leftTables)
            VAR rightLeaves := List<INT>{}
            VAR rightTables := List<STRING>{}
            VAR rightNullable := SqlJoinTreeAnalysis.CollectLeaves(node:RightNode, SELF:Query, rightLeaves, rightTables)
            VAR outOfScopeTargets := SqlJoinSnapshot.ForNode(node, SELF:Query, leftLeaves, rightLeaves, SELF:State)
            LOCAL onKeys := NULL AS SqlExpressionContext
            IF !SELF:Physical .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. !SELF:Bundle:ChildScope:HasVolatileExpressions .AND. ;
               node:JoinKind != FoxSelectJoinKind.Cross .AND. outOfScopeTargets == NULL
                onKeys := SqlJoinCandidates.JoinCandidate(node:OnClause, SELF:Bundle:ChildScope, leftNullable .OR. rightNullable)
            ENDIF

            IF onKeys != NULL .AND. CanSeekLeaf(node)
                VAR index := SELF:LeafIndex(onKeys, SELF:Bundle:ChildScope:AliasScope, leftTables, ;
                    node:RightNode:LeafIndex, leftRows:Count)
                IF index != NULL
                    SqlJoinPlanner.RegisterIndexJoin(index, SELF:Query)
                    SELF:JoinIndexed(step, index, leftLeaves, node:RightNode:LeafIndex, leftRows, rows, emit)
                    RETURN rows
                ENDIF
            ENDIF

            rightRows := SELF:Materialize(node:RightNode)
            IF rightRows:Count == 0 .OR. leftRows:Count == 0
                VAR preserved := IIF(rightRows:Count != 0, rightRows, IIF(step:PreserveLeft, leftRows, rows))
                IF emit == NULL
                    IF preserved == leftRows
                        leftRows := NULL
                    ELSEIF preserved == rightRows
                        rightRows := NULL
                    ENDIF
                    IF preserved != rows
                        rows:Dispose()
                    ENDIF
                    RETURN preserved
                ENDIF
                FOREACH VAR row IN preserved
                    emit(row)
                NEXT
                RETURN rows
            ENDIF

            VAR lookup := SELF:TupleLookup(onKeys, SELF:Bundle:ChildScope:AliasScope, leftTables, rightTables, ;
                rightLeaves, leftRows:Count, rightRows)
            USING VAR owner := lookup ASTYPE IDisposable
            SELF:JoinTuples(step, lookup, leftLeaves, rightLeaves, outOfScopeTargets, leftRows, rightRows, rows, emit)
            RETURN rows
        CATCH
            rows:Dispose()
            THROW
        FINALLY
            leftRows?:Dispose()
            rightRows?:Dispose()
        END TRY

    PRIVATE METHOD ReadLeaf(node AS FoxSelectFromNode, rows AS SqlTupleRows) AS VOID
        VAR tableName := (STRING)SELF:Query:TableList[node:LeafIndex]
        VAR leafRecords := SqlJoinTuples.SourceRecords(SELF:Records, node:LeafIndex, tableName, NULL, SELF:Physical)
        FOREACH VAR recordNumber IN leafRecords
            VAR row := LONG[]{SELF:Query:TableList:Count}
            row[node:LeafIndex + 1] := recordNumber
            rows:Add(row)
        NEXT
        RETURN

    PRIVATE METHOD JoinIndexed(step AS SqlJoinStep, indexLookup AS SqlIndexLookup, leftLeaves AS List<INT>, ;
        rightLeafIndex AS INT, leftRows AS SqlTupleRows, rows AS SqlTupleRows, emit AS Action<LONG[]>) AS VOID
        VAR rightTableName := SELF:Query:TableList[rightLeafIndex]
        VAR rightRdd := SELF:Rdds[rightLeafIndex + 1]
        FOREACH VAR leftRow IN leftRows
            SqlRowPosition.RestoreLeaves(SELF:Query:TableList, SELF:Rdds, leftLeaves, leftRow, SELF:State)
            VAR matches := step:BeginLeft(indexLookup)
            FOR LOCAL i := 0 AS INT TO matches:Count - 1
                VAR rightRecNo := matches:At(i)
                SELF:State?:SetNullExtended(rightTableName, FALSE)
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
        RETURN

    PRIVATE METHOD JoinTuples(step AS SqlJoinStep, lookup AS ISqlCandidateLookup, ;
        leftLeaves AS List<INT>, rightLeaves AS List<INT>, outOfScopeTargets AS List<KeyValuePair<STRING,LONG>>, ;
        leftRows AS SqlTupleRows, rightRows AS SqlTupleRows, rows AS SqlTupleRows, emit AS Action<LONG[]>) AS VOID
        USING VAR matchedRightRows := step:TrackRight(rightRows:Count)
        FOREACH VAR leftRow IN leftRows
            IF lookup != NULL
                SqlRowPosition.RestoreLeaves(SELF:Query:TableList, SELF:Rdds, leftLeaves, leftRow, SELF:State)
            ENDIF
            VAR candidates := step:BeginLeft(lookup, NULL, rightRows:Count)
            FOR LOCAL i := 0 AS INT TO candidates:Count - 1
                VAR rightIndex := candidates:At(i)
                // A declined probe follows the same positioning rules as an unindexed scan.
                IF !candidates:Probed
                    SqlRowPosition.RestoreLeaves(SELF:Query:TableList, SELF:Rdds, leftLeaves, leftRow, SELF:State)
                ENDIF
                VAR rightRow := rightRows[rightIndex]
                SqlRowPosition.RestoreLeaves(SELF:Query:TableList, SELF:Rdds, rightLeaves, rightRow, SELF:State)
                IF step:Matches(rightIndex, outOfScopeTargets, SELF:State)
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
        RETURN
END CLASS

END NAMESPACE
