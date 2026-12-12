//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.VFP

// A successful MoveNext leaves every source positioned on one row combination.
INTERNAL INTERFACE ISqlSelectRowSource
    METHOD MoveNext() AS LOGIC
END INTERFACE

INTERNAL CLASS SqlSelectOrRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _source AS ISqlSelectRowSource
    PRIVATE _tableRdd AS IRdd
    PRIVATE _trueRows AS RecordBitmap
    PRIVATE _residual AS SqlExpressionPlan

    INTERNAL CONSTRUCTOR(source AS ISqlSelectRowSource, tableName AS STRING, trueRows AS RecordBitmap, residual AS SqlExpressionPlan)
        SELF:_source := source
        SELF:_tableRdd := SqlWorkarea.GetRddRequired(tableName, "OR row source")
        SELF:_trueRows := trueRows
        SELF:_residual := residual

    PUBLIC METHOD MoveNext() AS LOGIC
        DO WHILE SELF:_source:MoveNext()
            IF SELF:_trueRows:GetMatchState((LONG)SELF:_tableRdd:RecNo) == RecordBitmap.RecordMatchState.Match
                RETURN TRUE
            ENDIF
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexedOrResidualEvaluations)
            IF SELF:_residual:Evaluate() == SqlTriState.True
                RETURN TRUE
            ENDIF
        ENDDO
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlSelectScanRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tableRdds AS IRdd[]
    PRIVATE _tableCandidates AS List<LONG>[]
    PRIVATE _positions AS INT[]
    PRIVATE _membership AS LOGIC
    PRIVATE _predicateBitmap AS RecordBitmap
    PRIVATE _useDirectBitmapSkip AS LOGIC
    PRIVATE _nextBitmapRecNo AS LONG
    PRIVATE _respectDeleted AS LOGIC
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(tables AS IList<STRING>, candidates AS Dictionary<STRING,List<LONG>>, ;
        membership AS LOGIC, predicateBitmap AS RecordBitmap)
        LOCAL tableCount := tables:Count AS INT
        SELF:_tableRdds := IRdd[]{tableCount}
        SELF:_tableCandidates := List<LONG>[]{tableCount}
        SELF:_positions := INT[]{tableCount}
        FOR LOCAL i := 1 AS INT TO tableCount
            VAR tableName := tables[(INT)i - 1]
            SELF:_tableRdds[i] := SqlWorkarea.GetRddRequired(tableName, "SELECT scan source")
            IF candidates != NULL .AND. candidates:TryGetValue(tableName, OUT VAR tableCandidateList)
                SELF:_tableCandidates[i] := tableCandidateList
            ENDIF
        NEXT
        SELF:_membership := membership
        SELF:_predicateBitmap := predicateBitmap
        SELF:_nextBitmapRecNo := 1
        SELF:_respectDeleted := SetDeleted()
        RETURN

    PRIVATE METHOD AdvanceDirectBitmap(tableRdd AS IRdd) AS LOGIC
        DO WHILE TRUE
            LOCAL recNo := SELF:_predicateBitmap:NextMatch(SELF:_nextBitmapRecNo) AS LONG
            IF recNo <= 0
                tableRdd:GoTop()
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
            SELF:_nextBitmapRecNo := recNo + 1
            tableRdd:GoTo((DWORD)recNo)
            IF tableRdd:EoF
                LOOP
            ENDIF
            IF SELF:_respectDeleted .AND. tableRdd:Deleted
                LOOP
            ENDIF
            RETURN TRUE
        ENDDO

    // Ordered and filtered scans must follow the RDD's logical sequence.
    PRIVATE METHOD SeekBitmapMatch(tableRdd AS IRdd) AS LOGIC
        DO WHILE !tableRdd:EoF
            IF SELF:_predicateBitmap:GetMatchState((LONG)tableRdd:RecNo) == RecordBitmap.RecordMatchState.Match
                RETURN TRUE
            ENDIF
            tableRdd:Skip(1)
        ENDDO
        tableRdd:GoTop()
        SELF:_finished := TRUE
        RETURN FALSE

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_finished
            RETURN FALSE
        ENDIF
        LOCAL tableCount := SELF:_tableRdds:Length AS INT
        IF !SELF:_started
            SELF:_started := TRUE
            IF SELF:_predicateBitmap != NULL .AND. tableCount == 1
                VAR firstRdd := SELF:_tableRdds[1]
                // Fast O(1) short-circuit when the index bitmap has zero matches.
                IF SELF:_predicateBitmap:NextMatch(1) == 0
                    firstRdd:GoTop()
                    SELF:_finished := TRUE
                    RETURN FALSE
                ENDIF
                // When the workarea has no active index order and no active filter,
                // jump directly between matching physical RecNos via GoTo.
                // When an active order or filter is set, preserve its traversal order.
                IF SqlWorkarea.IsWorkareaUnfilteredUnordered(firstRdd)
                    SELF:_useDirectBitmapSkip := TRUE
                    SELF:_nextBitmapRecNo := 1
                    RETURN SELF:AdvanceDirectBitmap(firstRdd)
                ENDIF
                firstRdd:GoTop()
                RETURN SELF:SeekBitmapMatch(firstRdd)
            ENDIF

            FOR LOCAL i := 1 AS INT TO tableCount
                SELF:_positions[i] := 1
                VAR candidates := SELF:_tableCandidates[i]
                VAR tableRdd := SELF:_tableRdds[i]
                IF candidates != NULL
                    IF candidates:Count > 0
                        tableRdd:GoTo((DWORD)candidates[0])
                    ELSEIF SELF:_membership
                        tableRdd:GoTop()
                    ENDIF
                ELSE
                    tableRdd:GoTop()
                ENDIF
            NEXT
            LOCAL available := TRUE AS LOGIC
            FOR LOCAL i := 1 AS INT TO tableCount
                VAR candidates := SELF:_tableCandidates[i]
                IF candidates != NULL
                    IF candidates:Count == 0
                        available := FALSE
                        EXIT
                    ENDIF
                ELSEIF SELF:_tableRdds[i]:EoF
                    available := FALSE
                    EXIT
                ENDIF
            NEXT
            SELF:_finished := !available
            RETURN available
        ENDIF

        IF SELF:_predicateBitmap != NULL .AND. tableCount == 1
            VAR firstRdd := SELF:_tableRdds[1]
            IF SELF:_useDirectBitmapSkip
                RETURN SELF:AdvanceDirectBitmap(firstRdd)
            ENDIF
            firstRdd:Skip(1)
            RETURN SELF:SeekBitmapMatch(firstRdd)
        ENDIF

        LOCAL position := tableCount AS INT
        DO WHILE position >= 1
            VAR tableRdd := SELF:_tableRdds[position]
            VAR candidates := SELF:_tableCandidates[position]
            IF candidates != NULL
                SELF:_positions[position]++
                IF SELF:_positions[position] <= candidates:Count
                    tableRdd:GoTo((DWORD)candidates[SELF:_positions[position] - 1])
                ELSE
                    tableRdd:GoBottom()
                    tableRdd:Skip(1)
                ENDIF
            ELSE
                tableRdd:Skip(1)
                SELF:_positions[position]++
            ENDIF
            IF !tableRdd:EoF
                RETURN TRUE
            ENDIF
            SELF:_positions[position] := 1
            IF candidates != NULL
                IF SELF:_membership .AND. tableCount == 1
                    tableRdd:GoTop()
                ELSE
                    tableRdd:GoTo((DWORD)candidates[0])
                ENDIF
            ELSE
                tableRdd:GoTop()
            ENDIF
            position--
        ENDDO
        SELF:_finished := TRUE
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlSelectIndependentOrRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE INITONLY _left AS IRdd
    PRIVATE INITONLY _right AS IRdd
    PRIVATE INITONLY _leftCandidates AS RecordBitmap
    PRIVATE INITONLY _rightCandidates AS List<LONG>
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC
    PRIVATE _scanRight AS LOGIC
    PRIVATE _rightPosition AS INT

    INTERNAL CONSTRUCTOR(leftRdd AS IRdd, rightRdd AS IRdd, leftCandidates AS RecordBitmap, rightCandidates AS List<LONG>)
        SELF:_left := leftRdd
        SELF:_right := rightRdd
        SELF:_leftCandidates := leftCandidates
        SELF:_rightCandidates := rightCandidates
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_finished
            RETURN FALSE
        ENDIF
        IF !SELF:_started
            SELF:_started := TRUE
            SELF:_left:GoTop()
            SELF:_right:GoTop()
            IF SELF:_right:EoF
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
        ELSE
            IF SELF:_scanRight
                SELF:_right:Skip(1)
                IF !SELF:_right:EoF
                    RETURN TRUE
                ENDIF
            ELSEIF SELF:_rightPosition < SELF:_rightCandidates:Count
                SELF:_right:GoTo((DWORD)SELF:_rightCandidates[SELF:_rightPosition])
                SELF:_rightPosition++
                RETURN TRUE
            ENDIF
            SELF:_left:Skip(1)
        ENDIF

        DO WHILE !SELF:_left:EoF
            SELF:_scanRight := SELF:_leftCandidates:GetMatchState((LONG)SELF:_left:RecNo) == RecordBitmap.RecordMatchState.Match
            IF SELF:_scanRight
                SELF:_right:GoTop()
                RETURN TRUE
            ENDIF
            IF SELF:_rightCandidates:Count > 0
                SELF:_right:GoTo((DWORD)SELF:_rightCandidates[0])
                SELF:_rightPosition := 1
                RETURN TRUE
            ENDIF
            SELF:_left:Skip(1)
        ENDDO
        SELF:_left:GoTop()
        SELF:_right:GoTop()
        SELF:_finished := TRUE
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlMultiTableWhereCandidates
    INTERNAL CandidateBitmaps AS Dictionary<STRING, RecordBitmap>
    INTERNAL HasVolatilePredicate AS LOGIC
    PRIVATE _materializedRows AS Dictionary<STRING, List<LONG>>

    INTERNAL CONSTRUCTOR()
        SELF:CandidateBitmaps := Dictionary<STRING, RecordBitmap>{StringComparer.OrdinalIgnoreCase}
        SELF:_materializedRows := Dictionary<STRING, List<LONG>>{StringComparer.OrdinalIgnoreCase}
        RETURN

    INTERNAL METHOD HasSelectiveBitmap(tableName AS STRING) AS LOGIC
        RETURN SELF:CandidateBitmaps:ContainsKey(tableName)

    INTERNAL METHOD TryGetBitmap(tableName AS STRING, bitmap OUT RecordBitmap) AS LOGIC
        RETURN SELF:CandidateBitmaps:TryGetValue(tableName, OUT bitmap)

    INTERNAL METHOD GetEstimatedRowCount(tableName AS STRING) AS LONG
        IF SELF:CandidateBitmaps:TryGetValue(tableName, OUT VAR bitmap)
            RETURN bitmap:CountMatches()
        ENDIF
        VAR rdd := SqlWorkarea.TryGetRdd(tableName)
        RETURN IIF(rdd != NULL, (LONG)rdd:RecCount, 0)

    INTERNAL METHOD GetOrMaterializeRows(tableName AS STRING) AS List<LONG>
        IF SELF:_materializedRows:TryGetValue(tableName, OUT VAR cached)
            RETURN cached
        ENDIF
        IF !SELF:CandidateBitmaps:TryGetValue(tableName, OUT VAR bitmap)
            RETURN NULL
        ENDIF
        VAR rows := FoxEmbeddedSQL.MaterializeCandidateRecordList(tableName, bitmap, 0)
        SELF:_materializedRows[tableName] := rows
        RETURN rows

    INTERNAL METHOD MaterializeAllRows(tableNames AS IList<STRING>) AS Dictionary<STRING, List<LONG>>
        VAR result := Dictionary<STRING, List<LONG>>{StringComparer.OrdinalIgnoreCase}
        FOR LOCAL tableIdx := 1 AS DWORD TO tableNames:Count
            VAR tableName := tableNames[(INT)tableIdx - 1]
            VAR rows := SELF:GetOrMaterializeRows(tableName)
            IF rows != NULL
                result[tableName] := rows
            ENDIF
        NEXT
        RETURN result
END CLASS

INTERNAL INTERFACE ISqlTwoTableJoinCursor
    METHOD MoveNext(outerRecNo OUT LONG, innerRecNo OUT LONG) AS LOGIC
END INTERFACE

INTERNAL CLASS SqlHashJoinCursor IMPLEMENTS ISqlTwoTableJoinCursor
    PRIVATE _outerRdd AS IRdd
    PRIVATE _lookup AS SqlJoinHashLookup
    PRIVATE _outerCandidates AS IList<LONG>
    PRIVATE _outerCandidateIndex AS INT
    PRIVATE _currentBucket AS List<LONG>
    PRIVATE _bucketIndex AS INT
    PRIVATE _currentOuterRecNo AS LONG
    PRIVATE _started AS LOGIC

    INTERNAL CONSTRUCTOR(outerTable AS STRING, lookup AS SqlJoinHashLookup, ;
         outerCandidates := NULL AS IList<LONG>)
        SELF:_outerRdd := SqlWorkarea.GetRddRequired(outerTable, "hash join outer table")
        SELF:_lookup := lookup
        SELF:_outerCandidates := outerCandidates
        SELF:_outerCandidateIndex := 0
        SELF:_currentBucket := NULL
        SELF:_bucketIndex := 0
        SELF:_currentOuterRecNo := 0
        SELF:_started := FALSE
        RETURN

    PUBLIC METHOD MoveNext(outerRecNo OUT LONG, innerRecNo OUT LONG) AS LOGIC
        outerRecNo := 0
        innerRecNo := 0
        DO WHILE TRUE
            IF SELF:_currentBucket != NULL .AND. SELF:_bucketIndex < SELF:_currentBucket:Count
                outerRecNo := SELF:_currentOuterRecNo
                innerRecNo := SELF:_currentBucket[SELF:_bucketIndex]
                SELF:_bucketIndex++
                RETURN TRUE
            ENDIF

            IF SELF:_outerCandidates != NULL
                IF SELF:_outerCandidateIndex >= SELF:_outerCandidates:Count
                    RETURN FALSE
                ENDIF
                SELF:_currentOuterRecNo := SELF:_outerCandidates[SELF:_outerCandidateIndex]
                SELF:_outerCandidateIndex++
                SELF:_outerRdd:GoTo((DWORD)SELF:_currentOuterRecNo)
            ELSE
                IF SELF:_started
                    SELF:_outerRdd:Skip(1)
                ELSE
                    SELF:_outerRdd:GoTop()
                    SELF:_started := TRUE
                ENDIF
                IF SELF:_outerRdd:EoF
                    RETURN FALSE
                ENDIF
                SELF:_currentOuterRecNo := (LONG)SELF:_outerRdd:RecNo
            ENDIF

            SELF:_currentBucket := SELF:_lookup:FindMatches()
            SELF:_bucketIndex := 0
        ENDDO
END CLASS

INTERNAL CLASS SqlIndexJoinCursor IMPLEMENTS ISqlTwoTableJoinCursor
    PRIVATE _outerRdd AS IRdd
    PRIVATE _indexLookup AS SqlJoinIndexLookup
    PRIVATE _outerCandidates AS IList<LONG>
    PRIVATE _outerCandidateIndex AS INT
    PRIVATE _currentMatches AS IList<LONG>
    PRIVATE _matchIndex AS INT
    PRIVATE _currentOuterRecNo AS LONG
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(outerTable AS STRING, outerCandidates AS IList<LONG>, ;
        indexLookup AS SqlJoinIndexLookup)
        SELF:_outerRdd := SqlWorkarea.GetRddRequired(outerTable, "index join outer table")
        SELF:_indexLookup := indexLookup
        SELF:_outerCandidates := outerCandidates
        SELF:_outerCandidateIndex := 0
        SELF:_currentMatches := NULL
        SELF:_matchIndex := 0
        SELF:_currentOuterRecNo := 0
        SELF:_started := FALSE
        SELF:_finished := FALSE
        RETURN

    PUBLIC METHOD MoveNext(outerRecNo OUT LONG, innerRecNo OUT LONG) AS LOGIC
        outerRecNo := 0
        innerRecNo := 0
        IF SELF:_finished .OR. !SELF:_indexLookup:HasInnerRecords
            SELF:_finished := TRUE
            RETURN FALSE
        ENDIF
        DO WHILE TRUE
            IF SELF:_currentMatches != NULL .AND. SELF:_matchIndex < SELF:_currentMatches:Count
                outerRecNo := SELF:_currentOuterRecNo
                innerRecNo := SELF:_currentMatches[SELF:_matchIndex]
                SELF:_matchIndex++
                RETURN TRUE
            ENDIF

            IF SELF:_outerCandidates != NULL
                IF SELF:_outerCandidateIndex >= SELF:_outerCandidates:Count
                    SELF:_finished := TRUE
                    RETURN FALSE
                ENDIF
                SELF:_currentOuterRecNo := SELF:_outerCandidates[SELF:_outerCandidateIndex]
                SELF:_outerCandidateIndex++
                SELF:_outerRdd:GoTo((DWORD)SELF:_currentOuterRecNo)
            ELSE
                IF SELF:_started
                    SELF:_outerRdd:Skip(1)
                ELSE
                    SELF:_outerRdd:GoTop()
                    SELF:_started := TRUE
                ENDIF
                IF SELF:_outerRdd:EoF
                    SELF:_finished := TRUE
                    RETURN FALSE
                ENDIF
                SELF:_currentOuterRecNo := (LONG)SELF:_outerRdd:RecNo
            ENDIF

            SELF:_currentMatches := SELF:_indexLookup:FindMatches()
            SELF:_matchIndex := 0
        ENDDO
END CLASS

INTERNAL CLASS SqlSelectTwoTableJoinRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _outerRdd AS IRdd
    PRIVATE _innerRdd AS IRdd
    PRIVATE _initialScan AS SqlSelectScanRows
    PRIVATE _cursor AS ISqlTwoTableJoinCursor
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(tables AS IList<STRING>, candidates AS Dictionary<STRING,List<LONG>>, ;
        membership AS LOGIC, cursor AS ISqlTwoTableJoinCursor)
        SELF:_outerRdd := SqlWorkarea.GetRddRequired(tables[0], "two-table join outer source")
        SELF:_innerRdd := SqlWorkarea.GetRddRequired(tables[1], "two-table join inner source")
        SELF:_initialScan := SqlSelectScanRows{tables, candidates, membership, NULL}
        SELF:_cursor := cursor
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_finished
            RETURN FALSE
        ENDIF
        LOCAL first := !SELF:_started AS LOGIC
        IF first
            SELF:_started := TRUE
            IF !SELF:_initialScan:MoveNext()
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
        ENDIF
        IF SELF:_cursor:MoveNext(OUT VAR outerRecNo, OUT VAR innerRecNo)
            IF (LONG)SELF:_outerRdd:RecNo != outerRecNo
                SELF:_outerRdd:GoTo((DWORD)outerRecNo)
            ENDIF
            SELF:_innerRdd:GoTo((DWORD)innerRecNo)
            RETURN TRUE
        ENDIF
        IF !first
            SELF:_outerRdd:GoTop()
            SELF:_innerRdd:GoTop()
        ENDIF
        SELF:_finished := TRUE
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlSelectOuterRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tables AS STRING[]
    PRIVATE _tableRdds AS IRdd[]
    PRIVATE _rows AS List<LONG[]>
    PRIVATE _outerJoinState AS SqlOuterJoinRuntimeState
    PRIVATE _index := 0 AS INT

    INTERNAL CONSTRUCTOR(tables AS IList<STRING>, outerJoinState AS SqlOuterJoinRuntimeState)
        LOCAL tableCount := tables:Count AS INT
        SELF:_tables := STRING[]{tableCount}
        SELF:_tableRdds := IRdd[]{tableCount}
        FOR LOCAL i := 1 AS INT TO tableCount
            VAR tableName := tables[(INT)i - 1]
            SELF:_tables[i] := tableName
            SELF:_tableRdds[i] := SqlWorkarea.TryGetRdd(tableName)
        NEXT
        SELF:_rows := outerJoinState:OuterJoinRows
        SELF:_outerJoinState := outerJoinState
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_index >= SELF:_rows:Count
            RETURN FALSE
        ENDIF
        FoxEmbeddedSQL.PositionJoinSources(SELF:_tables, SELF:_tableRdds, SELF:_rows[SELF:_index], SELF:_outerJoinState)
        SELF:_index++
        RETURN TRUE
END CLASS

INTERNAL CLASS SqlSelectSourceSet
    INTERNAL TableNames AS IList<STRING>
    PRIVATE _openedAreas AS List<IRdd>

    INTERNAL CONSTRUCTOR()
        SELF:TableNames := List<STRING>{}
        SELF:_openedAreas := List<IRdd>{}
        RETURN

    INTERNAL METHOD OpenSource(tableName AS STRING) AS VOID
        IF Used(tableName)
            DbSelectArea(tableName)
            SELF:TableNames:Add(tableName)
            RETURN
        ENDIF
        LOCAL openedAlias := tableName AS STRING
        TRY
            IF !SqlDatabaseAdapter.OpenTable(tableName, TRUE, OUT openedAlias)
                THROW Error{"Could not open table: " + tableName}
            ENDIF
        FINALLY
            VAR rdd := SqlWorkarea.TryGetRdd(openedAlias)
            IF rdd != NULL
                SELF:_openedAreas:Add(rdd)
            ENDIF
        END TRY
        SELF:TableNames:Add(openedAlias)
        RETURN

    INTERNAL METHOD CloseNewlyOpenedSources() AS VOID
        FOR LOCAL i := SELF:_openedAreas:Count - 1 AS INT DOWNTO 0
            VAR rdd := SELF:_openedAreas[i]
            IF rdd:Area > 0 .AND. Object.ReferenceEquals(RuntimeState.Workareas:GetRDD(rdd:Area), rdd)
                RuntimeState.Workareas:CloseArea(rdd:Area)
            ENDIF
        NEXT
        SELF:_openedAreas:Clear()
        RETURN
END CLASS

END NAMESPACE
