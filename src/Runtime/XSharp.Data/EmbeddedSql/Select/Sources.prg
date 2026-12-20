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
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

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

INTERNAL SEALED CLASS SqlSelectIndexRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _rdd AS IRdd
    PRIVATE _output AS SqlSelectOutputPlan
    PRIVATE _keyPosition AS INT
    PRIVATE _positions AS INT[]
    PRIVATE _key AS USUAL
    PRIVATE _hasKey AS LOGIC
    PRIVATE _temporaryOrder AS LONG
    INTERNAL Bounds AS SqlRangeBounds
    INTERNAL Bitmap AS RecordBitmap
    INTERNAL Probe AS SqlOrderedProbe
    INTERNAL VisitLimit AS INT
    INTERNAL Abandoned AS LOGIC
    PRIVATE _descending AS LOGIC
    PRIVATE _step AS INT
    PRIVATE _visited AS INT
    PRIVATE _reverseTies AS LOGIC
    PRIVATE _pending AS INT
    PRIVATE _comparer AS SqlSelectResultRowComparer

    INTERNAL CONSTRUCTOR(rdd AS IRdd, output AS SqlSelectOutputPlan, keyPosition AS INT, positions AS INT[], ;
        temporaryOrder AS LONG, descending AS LOGIC, orderBy AS IList<FoxOrderByItem>)
        SELF:_rdd := rdd
        SELF:_output := output
        SELF:_keyPosition := keyPosition
        SELF:_positions := positions
        SELF:_temporaryOrder := temporaryOrder
        SELF:_descending := descending
        SELF:_step := IIF(descending == orderBy[0]:Descending, 1, -1)
        SELF:_reverseTies := IIF(temporaryOrder != 0, orderBy[0]:Descending, SELF:_step < 0)
        SELF:_comparer := SqlSelectResultRowComparer{orderBy}

    // WHERE can reject a row before its key is needed. Reuse the boundary check's read for ties.
    INTERNAL METHOD Key() AS USUAL
        IF !SELF:_hasKey
            SELF:_key := SqlValue.FromField(SELF:_rdd:GetValue(SELF:_keyPosition))
            SELF:_hasKey := TRUE
        ENDIF
        RETURN SELF:_key

    INTERNAL METHOD ProjectionValue(index AS INT) AS USUAL
        VAR pos := SELF:_positions[index]
        RETURN IIF(pos == SELF:_keyPosition, SELF:Key(), SqlValue.FromField(SELF:_rdd:GetValue(pos)))

    // The final sort must break ties in the original scan order, even when walking backwards.
    INTERNAL PROPERTY Sequence AS LONG GET IIF(SELF:_temporaryOrder != 0, (LONG)SELF:_rdd:RecNo, SELF:_visited * SELF:_step)

    INTERNAL METHOD SortIfNeeded(count AS INT) AS VOID
        VAR rows := SELF:_output:OrderedRows
        FOR VAR i := 1 TO count - 1
            IF SELF:_comparer:Compare(rows[i - 1], rows[i]) > 0
                rows:Sort(0, count, SELF:_comparer)
                EXIT
            ENDIF
        NEXT
        RETURN

    // CDX encodes an empty date and 00010101 alike. SQL orders them separately.
    INTERNAL STATIC METHOD IsMinimumDate(key AS USUAL) AS LOGIC
        RETURN key:IsDate .AND. ((DATE)key):Value == DateTime.MinValue

    PRIVATE STATIC METHOD SameKeyGroup(left AS USUAL, right AS USUAL) AS LOGIC
        RETURN SqlSelectResultRowComparer.CompareKeyValues(left, right) == 0 .OR. ;
            (IsMinimumDate(left) .AND. IsMinimumDate(right))

    // Reuse the same row slots across groups. A null result streams directly.
    INTERNAL METHOD PrepareTieRow() AS SqlSelectResultRow
        VAR key := SELF:Key()
        VAR rows := SELF:_output:OrderedRows
        IF SELF:_pending > 0 .AND. !SameKeyGroup(rows[0]:SortValues[1], key)
            SELF:FlushTies()
        ENDIF
        // With no original order, CDX need not preserve RecNo order for NULLs or signed zeros.
        IF !SELF:_reverseTies .AND. !IsMinimumDate(key) .AND. ;
           (SELF:_temporaryOrder == 0 .OR. (!key:IsNull .AND. !(key:IsFloat .AND. (REAL8)key == 0)))
            RETURN NULL
        ENDIF
        IF SELF:_pending == rows:Count
            rows:Add(SqlSelectResultRow{USUAL[]{SELF:_output:Projections:Count}, USUAL[]{1}, 0})
        ENDIF
        VAR row := rows[SELF:_pending]
        row:SortValues[1] := key
        row:Sequence := SELF:Sequence
        SELF:_pending++
        RETURN row

    INTERNAL METHOD FlushTies() AS VOID
        SELF:SortIfNeeded(SELF:_pending)
        SELF:_output:WriteOrderedRows(SELF:_pending)
        SELF:_pending := 0
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_visited == 0 .AND. SELF:_temporaryOrder != 0
            SqlWorkarea.SetOrderChecked(SELF:_rdd, SELF:_temporaryOrder)
        ENDIF
        DO WHILE TRUE
            // Always finish the cutoff group. Give up early if the first half of a trial misses entirely.
            IF SELF:VisitLimit > 0
                VAR buffered := SELF:_output:OrderedRows:Count
                IF buffered < SELF:_output:MaxRecords .AND. (SELF:_visited >= SELF:VisitLimit .OR. ;
                   (buffered == 0 .AND. SELF:_visited >= Math.Max(16, SELF:VisitLimit >> 1)))
                    SELF:Abandoned := TRUE
                    RETURN FALSE
                ENDIF
            ELSEIF SELF:Probe != NULL
                // Without a bitmap require one match per pair after the first 64 visits.
                VAR buffered := SELF:_output:OrderedRows:Count
                IF buffered < SELF:_output:MaxRecords .AND. ((SELF:_visited >= 16 .AND. buffered == 0) .OR. ;
                   (SELF:_visited >= 64 .AND. buffered < (SELF:_visited >> 1)))
                    SELF:Abandoned := TRUE
                    RETURN FALSE
                ENDIF
            ENDIF
            IF SELF:_visited == 0
                SqlIndexHelper.PositionIndex(SELF:_rdd, SELF:_step > 0, SELF:_descending, SELF:Bounds)
            ELSE
                SqlWorkarea.SkipChecked(SELF:_rdd, SELF:_step)
            ENDIF
            IF SELF:_rdd:EoF .OR. SELF:_rdd:BoF
                RETURN FALSE
            ENDIF
            SELF:_visited++
            SELF:_hasKey := FALSE
            // A nonmatching key can still end the cutoff tie group.
            VAR rows := SELF:_output:OrderedRows
            IF SELF:_output:MaxRecords > 0 .AND. rows:Count >= SELF:_output:MaxRecords .AND. ;
               !SameKeyGroup(rows[SELF:_output:MaxRecords - 1]:SortValues[1], SELF:Key())
                RETURN FALSE
            ENDIF
            IF SELF:Probe != NULL
                IF !SELF:Probe:Matches(SELF:_rdd)
                    LOOP
                ENDIF
                RETURN TRUE
            ENDIF
            IF SELF:Bounds != NULL
                VAR key := SELF:Key()
                IF key:IsNull
                    LOOP
                ENDIF
                RETURN SELF:Bounds:ContainsKey(key)
            ENDIF
            IF SELF:Bitmap == NULL .OR. SELF:Bitmap:GetMatchState((LONG)SELF:_rdd:RecNo) == RecordBitmap.RecordMatchState.Match
                RETURN TRUE
            ENDIF
        ENDDO

    INTERNAL METHOD Restore() AS VOID
        IF SELF:Probe != NULL
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.AdaptiveTopRows, SELF:_visited)
        ENDIF
        IF SELF:_output:MaxRecords > 0
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.IndexOrderedTopRows, SELF:_visited)
        ELSE
            SqlOptimizationDiagnostics.LastIndexOrderPeak := SELF:_output:OrderedRows:Count
        ENDIF
        IF SELF:_temporaryOrder != 0
            SqlWorkarea.SetOrderChecked(SELF:_rdd, 0)
        ENDIF
        RETURN
END CLASS

INTERNAL CLASS SqlSelectScanRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tableRdds AS IRdd[]
    PRIVATE _tableCandidates AS List<LONG>[]
    PRIVATE _positions AS INT[]
    PRIVATE _advanceFrom AS INT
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
        SELF:_advanceFrom := tableCount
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

    // A failed inner ON cannot match any suffix of this prefix. Only skip
    // untouched sources, already at the start of their next scan.
    INTERNAL METHOD RejectPrefix(count AS INT) AS VOID
        FOR LOCAL i := count + 1 AS INT TO SELF:_tableRdds:Length
            IF SELF:_positions[i] != 1 .OR. !(SELF:_tableRdds[i] IS Workarea VAR area) .OR. ;
               area:HasActiveFilter .OR. area:HasRelations
                RETURN
            ENDIF
        NEXT
        SELF:_advanceFrom := count
        RETURN

    PRIVATE METHOD AdvanceDirectBitmap(tableRdd AS IRdd) AS LOGIC
        DO WHILE TRUE
            LOCAL recNo := SELF:_predicateBitmap:NextMatch(SELF:_nextBitmapRecNo) AS LONG
            IF recNo <= 0
                SqlWorkarea.GoTopChecked(tableRdd)
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
            SELF:_nextBitmapRecNo := recNo + 1
            IF SqlEngine.PositionVisibleSqlRecord(tableRdd, recNo, SELF:_respectDeleted)
                RETURN TRUE
            ENDIF
        ENDDO

    // Ordered and filtered scans must follow the RDD's logical sequence.
    PRIVATE METHOD SeekBitmapMatch(tableRdd AS IRdd) AS LOGIC
        DO WHILE !tableRdd:EoF
            IF SELF:_predicateBitmap:GetMatchState((LONG)tableRdd:RecNo) == RecordBitmap.RecordMatchState.Match
                RETURN TRUE
            ENDIF
            SqlWorkarea.SkipChecked(tableRdd, 1)
        ENDDO
        SqlWorkarea.GoTopChecked(tableRdd)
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
                IF SqlWorkarea.IsWorkareaUnfilteredUnordered(firstRdd)
                    SELF:_useDirectBitmapSkip := TRUE
                    RETURN SELF:AdvanceDirectBitmap(firstRdd)
                ENDIF
                SqlWorkarea.GoTopChecked(firstRdd)
                IF SELF:_predicateBitmap:NextMatch(1) == 0
                    SELF:_finished := TRUE
                    RETURN FALSE
                ENDIF
                RETURN SELF:SeekBitmapMatch(firstRdd)
            ENDIF

            FOR LOCAL i := 1 AS INT TO tableCount
                SELF:_positions[i] := 1
                VAR candidates := SELF:_tableCandidates[i]
                VAR tableRdd := SELF:_tableRdds[i]
                IF candidates != NULL
                    IF candidates:Count > 0
                        SqlWorkarea.GoToChecked(tableRdd, (DWORD)candidates[0])
                    ELSEIF SELF:_membership
                        SqlWorkarea.GoTopChecked(tableRdd)
                    ENDIF
                ELSE
                    SqlWorkarea.GoTopChecked(tableRdd)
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
            SqlWorkarea.SkipChecked(firstRdd, 1)
            RETURN SELF:SeekBitmapMatch(firstRdd)
        ENDIF

        LOCAL position := SELF:_advanceFrom AS INT
        SELF:_advanceFrom := tableCount
        DO WHILE position >= 1
            VAR tableRdd := SELF:_tableRdds[position]
            VAR candidates := SELF:_tableCandidates[position]
            IF candidates != NULL
                SELF:_positions[position]++
                IF SELF:_positions[position] <= candidates:Count
                    SqlWorkarea.GoToChecked(tableRdd, (DWORD)candidates[SELF:_positions[position] - 1])
                ELSE
                    SqlWorkarea.GoBottomChecked(tableRdd)
                    SqlWorkarea.SkipChecked(tableRdd, 1)
                ENDIF
            ELSE
                SqlWorkarea.SkipChecked(tableRdd, 1)
                SELF:_positions[position]++
            ENDIF
            IF !tableRdd:EoF
                RETURN TRUE
            ENDIF
            SELF:_positions[position] := 1
            IF candidates != NULL
                IF SELF:_membership .AND. tableCount == 1
                    SqlWorkarea.GoTopChecked(tableRdd)
                ELSE
                    SqlWorkarea.GoToChecked(tableRdd, (DWORD)candidates[0])
                ENDIF
            ELSE
                SqlWorkarea.GoTopChecked(tableRdd)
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
    PRIVATE INITONLY _leftRows AS List<LONG>
    PRIVATE INITONLY _rightRows AS List<LONG>
    PRIVATE _currentRight AS List<LONG>
    PRIVATE _finished AS LOGIC
    PRIVATE _leftPosition AS INT
    PRIVATE _rightPosition AS INT

    INTERNAL CONSTRUCTOR(leftRdd AS IRdd, rightRdd AS IRdd, leftCandidates AS RecordBitmap, rightCandidates AS List<LONG>, ;
        leftRows AS List<LONG>, rightRows AS List<LONG>)
        SELF:_left := leftRdd
        SELF:_right := rightRdd
        SELF:_leftCandidates := leftCandidates
        SELF:_rightCandidates := rightCandidates
        SELF:_leftRows := leftRows
        SELF:_rightRows := rightRows
        RETURN

    PRIVATE STATIC METHOD Advance(rdd AS IRdd, rows AS List<LONG>, position REF INT) AS LOGIC
        IF rows != NULL
            IF position >= rows:Count
                RETURN FALSE
            ENDIF
            SqlWorkarea.GoToChecked(rdd, (DWORD)rows[position])
            position++
            RETURN TRUE
        ENDIF
        IF position == 0
            SqlWorkarea.GoTopChecked(rdd)
            position := 1
        ELSE
            SqlWorkarea.SkipChecked(rdd, 1)
        ENDIF
        RETURN !rdd:EoF

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_finished
            RETURN FALSE
        ENDIF
        IF SELF:_leftPosition == 0 .AND. SELF:_rightRows == NULL
            SqlWorkarea.GoTopChecked(SELF:_right)
            IF SELF:_right:EoF
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
        ELSEIF SELF:_leftPosition > 0 .AND. Advance(SELF:_right, SELF:_currentRight, REF SELF:_rightPosition)
            RETURN TRUE
        ENDIF

        DO WHILE Advance(SELF:_left, SELF:_leftRows, REF SELF:_leftPosition)
            VAR matched := SELF:_leftCandidates:GetMatchState((LONG)SELF:_left:RecNo) == RecordBitmap.RecordMatchState.Match
            SELF:_currentRight := IIF(matched, SELF:_rightRows, SELF:_rightCandidates)
            SELF:_rightPosition := 0
            IF Advance(SELF:_right, SELF:_currentRight, REF SELF:_rightPosition)
                RETURN TRUE
            ENDIF
        ENDDO
        SqlWorkarea.GoTopChecked(SELF:_left)
        SqlWorkarea.GoTopChecked(SELF:_right)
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
        VAR rows := SqlEngine.MaterializeCandidateRecordList(tableName, bitmap, 0)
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
                SqlWorkarea.GoToChecked(SELF:_outerRdd, (DWORD)SELF:_currentOuterRecNo)
            ELSE
                IF SELF:_started
                    SqlWorkarea.SkipChecked(SELF:_outerRdd, 1)
                ELSE
                    SqlWorkarea.GoTopChecked(SELF:_outerRdd)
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
                SqlWorkarea.GoToChecked(SELF:_outerRdd, (DWORD)SELF:_currentOuterRecNo)
            ELSE
                IF SELF:_started
                    SqlWorkarea.SkipChecked(SELF:_outerRdd, 1)
                ELSE
                    SqlWorkarea.GoTopChecked(SELF:_outerRdd)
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
                SqlWorkarea.GoToChecked(SELF:_outerRdd, (DWORD)outerRecNo)
            ENDIF
            SqlWorkarea.GoToChecked(SELF:_innerRdd, (DWORD)innerRecNo)
            RETURN TRUE
        ENDIF
        IF !first
            SqlWorkarea.GoTopChecked(SELF:_outerRdd)
            SqlWorkarea.GoTopChecked(SELF:_innerRdd)
        ENDIF
        SELF:_finished := TRUE
        RETURN FALSE
END CLASS

// Each step owns the position of its right operand. The left input stays
// positioned until all its matches have been consumed.
INTERNAL SEALED CLASS SqlSelectStreamingJoinRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE CONST BufferLimit := 256 AS INT
    PRIVATE _left AS ISqlSelectRowSource
    PRIVATE _query AS FoxSelectContext
    PRIVATE _rdds AS IRdd[]
    PRIVATE _rightIndex AS INT
    PRIVATE _rightTable AS STRING
    PRIVATE _right AS IRdd
    PRIVATE _preserveLeft AS LOGIC
    PRIVATE _preserveRight AS LOGIC
    PRIVATE _matchedRight AS HashSet<LONG>
    PRIVATE _matchedRows AS LOGIC[]
    PRIVATE _predicate AS SqlExpressionPlan
    PRIVATE _state AS SqlOuterJoinRuntimeState
    PRIVATE _candidates AS List<LONG>
    PRIVATE _candidateIndex AS INT
    PRIVATE _unmatchedIndex AS INT
    PRIVATE _matched AS LOGIC
    PRIVATE _finishedLeft AS LOGIC
    PRIVATE _keyFilter AS RecordBitmap
    PRIVATE _skipState AS RecordBitmap.RecordMatchState
    PRIVATE _missSource AS ISqlSelectRowSource
    PRIVATE _fanoutSkips AS INT64
    PRIVATE _probes AS LONG
    PRIVATE _cacheHits AS INT64
    PRIVATE _consecutiveMisses AS LONG

    INTERNAL PrepareRight AS Action<SqlSelectStreamingJoinRows, LOGIC>
    INTERNAL BuildHash AS Func<SqlJoinHashLookup>
    INTERNAL ProbeLimit AS LONG
    INTERNAL RemainingCandidates AS INT64
    INTERNAL IndexLookup AS SqlJoinIndexLookup
    INTERNAL HashLookup AS SqlJoinHashLookup
    INTERNAL RightRecords AS List<LONG>
    // A composite operand is replayed by row ordinal, including duplicate records.
    INTERNAL RightRows AS List<LONG[]>
    PRIVATE _rightLeaves AS List<INT>

    INTERNAL CONSTRUCTOR(left AS ISqlSelectRowSource, query AS FoxSelectContext, rdds AS IRdd[], ;
        rightIndex AS INT, kind AS FoxSelectJoinKind, predicate AS SqlExpressionPlan, state AS SqlOuterJoinRuntimeState, ;
        rightLeaves := NULL AS List<INT>)
        SELF:_left := left
        SELF:_query := query
        SELF:_rdds := rdds
        SELF:_rightIndex := rightIndex
        SELF:_rightLeaves := rightLeaves
        SELF:_rightTable := (STRING)query:TableList[rightIndex]
        SELF:_right := rdds[rightIndex + 1]
        SELF:_preserveLeft := kind == FoxSelectJoinKind.Left .OR. kind == FoxSelectJoinKind.Full
        SELF:_preserveRight := kind == FoxSelectJoinKind.Right .OR. kind == FoxSelectJoinKind.Full
        IF SELF:_preserveRight .AND. rightLeaves == NULL
            SELF:_matchedRight := HashSet<LONG>{}
        ENDIF
        SELF:_predicate := predicate
        SELF:_state := state
        SELF:_candidateIndex := -1
        RETURN

    // PrepareRight starts on the first tuple. Replaying the last tuple also restores
    // the work areas of the suspended stream before it advances again.
    INTERNAL METHOD BufferLeft(rightCount AS LONG, firstRecords AS List<LONG>, estimate OUT INT) AS SqlSelectOuterRows
        VAR limit := IIF(rightCount < BufferLimit, (INT)rightCount + 1, BufferLimit)
        VAR rows := List<LONG[]>{}
        REPEAT
            VAR row := LONG[]{SELF:_rightIndex}
            FOR LOCAL i := 1 AS INT TO SELF:_rightIndex
                row[i] := (LONG)SELF:_rdds[i]:RecNo
            NEXT
            rows:Add(row)
        UNTIL rows:Count == limit .OR. !SELF:_left:MoveNext()
        System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.BufferedJoinRows, rows:Count)
        estimate := rows:Count
        IF estimate == BufferLimit
            // Extrapolate at most one more buffer. A single driving row can still
            // have a long run of candidates left in the preceding step.
            VAR consumed := firstRecords:BinarySearch(rows[estimate - 1][1]) + 1
            IF SELF:_left IS SqlSelectStreamingJoinRows VAR previous .AND. previous:_candidateIndex >= estimate .AND. ;
               previous:_candidateIndex <= (previous:_candidates:Count >> 1)
                estimate *= 2
            ELSEIF consumed > 0
                estimate := (INT)Math.Min((REAL8)estimate * 2, (REAL8)estimate * firstRecords:Count / consumed)
            ENDIF
        ENDIF
        VAR prefix := SqlSelectOuterRows{SELF:_query:TableList, SELF:_state, rows, SELF:_rightIndex, ;
            IIF(rows:Count == limit, SELF:_left, NULL)}
        SELF:_left := prefix
        RETURN prefix

    INTERNAL METHOD FindFilterSource(tableName AS STRING, source OUT ISqlSelectRowSource) AS IRdd
        source := SELF:_left
        DO WHILE source IS SqlSelectStreamingJoinRows VAR step
            IF String.Equals(step:_rightTable, tableName, StringComparison.OrdinalIgnoreCase)
                // A miss cache reserves the filter before its first miss allocates the bitmap.
                IF step:_keyFilter != NULL .OR. step:_skipState == RecordBitmap.RecordMatchState.Match
                    RETURN NULL
                ENDIF
                RETURN step:_right
            ENDIF
            source := step:_left
        ENDDO
        // Never follow a buffered prefix into its suspended continuation.
        IF source IS SqlSelectOuterRows VAR first .AND. first:IsDriver .AND. ;
           String.Equals(SELF:_query:TableList[0], tableName, StringComparison.OrdinalIgnoreCase)
            RETURN SELF:_rdds[1]
        ENDIF
        RETURN NULL

    INTERNAL METHOD TryFilterHash(source AS ISqlSelectRowSource, tableName AS STRING) AS LOGIC
        IF source == SELF:_left
            RETURN FALSE
        ENDIF
        SELF:_missSource := source
        VAR count := SELF:HashLookup:KeyCount
        IF count > 64 .OR. (source IS SqlSelectOuterRows VAR first .AND. first:FilterRecordCount == 0)
            RETURN FALSE
        ENDIF
        // Prefer the earliest matching hash so misses avoid all subsequent joins.
        VAR key := SELF:HashLookup:SingleKey
        LOCAL target := NULL AS SqlJoinHashLookup
        VAR input := SELF:_left
        DO WHILE input != source
            VAR step := (SqlSelectStreamingJoinRows)input
            VAR lookup := step:HashLookup
            IF lookup?:SingleKey IS SqlEqualityKeyFieldPair VAR pair .AND. count <= (lookup:KeyCount >> 1) .AND. ;
               String.Equals(pair:OuterField:Name, key:OuterField:Name, StringComparison.OrdinalIgnoreCase) .AND. ;
               pair:OuterField:TryResolveQualifier(SELF:_query:TableAliases, OUT VAR owner) .AND. ;
               String.Equals(owner, tableName, StringComparison.OrdinalIgnoreCase) .AND. ;
               SqlEngine.SqlEqualityKeyFieldsCompatible(step:_rightTable, pair:InnerField:Name, SELF:_rightTable, key:InnerField:Name)
                target := lookup
            ENDIF
            input := step:_left
        ENDDO
        target?:IntersectKeys(SELF:HashLookup)
        RETURN target != NULL

    INTERNAL METHOD FilterSourceRecords(source AS ISqlSelectRowSource, matches AS List<LONG>, repeated AS LOGIC) AS VOID
        IF source IS SqlSelectOuterRows VAR first
            IF matches != NULL
                first:FilterRecords(matches)
            ENDIF
            RETURN
        ENDIF
        VAR middle := (SqlSelectStreamingJoinRows)source
        IF matches == NULL
            IF repeated .AND. middle == SELF:_left
                SELF:_missSource := middle
                middle:_skipState := RecordBitmap.RecordMatchState.Match
            ENDIF
            RETURN
        ENDIF
        // The probe returns sorted record numbers. Records past the last match are excluded too.
        middle:_keyFilter := RecordBitmap{}{Length := IIF(matches:Count == 0, 0, matches[matches:Count - 1])}
        middle:_skipState := RecordBitmap.RecordMatchState.NoMatch
        FOREACH VAR rec IN matches
            middle:_keyFilter:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
        NEXT
        RETURN

    PRIVATE METHOD SkipMissingKey() AS VOID
        IF SELF:_missSource == SELF:_left
            VAR middle := (SqlSelectStreamingJoinRows)SELF:_left
            middle:_keyFilter ??= RecordBitmap{}{Length := (LONG)middle:_right:RecCount}
            middle:_keyFilter:SetMatchState((LONG)middle:_right:RecNo, RecordBitmap.RecordMatchState.Match)
            RETURN
        ENDIF
        // The key stays missing until its source advances. Exhaust only the
        // intervening candidate lists and leave the source's siblings intact.
        VAR input := SELF:_left
        DO WHILE input != SELF:_missSource
            VAR step := (SqlSelectStreamingJoinRows)input
            SELF:_fanoutSkips += step:_candidates:Count - step:_candidateIndex
            step:_candidateIndex := step:_candidates:Count
            input := step:_left
        ENDDO
        RETURN

    PRIVATE METHOD PositionRight(record AS LONG) AS VOID
        IF SELF:RightRows == NULL
            SqlWorkarea.GoToChecked(SELF:_right, (DWORD)record)
        ELSE
            SqlEngine.PositionJoinLeafSources(SELF:_query, SELF:_rdds, SELF:_rightLeaves, SELF:RightRows[record], SELF:_state)
        ENDIF
        RETURN

    PRIVATE METHOD FindAdaptiveMatches() AS List<LONG>
        // Even a cached seek can repeatedly return a large run for just one part of a composite key.
        IF SELF:_candidates != NULL .AND. SELF:IndexLookup:HasOtherKeys
            SELF:RemainingCandidates -= SELF:_candidates:Count
            IF SELF:RemainingCandidates <= 0
                RETURN SELF:TryHashMatches() ?? SELF:IndexLookup:FindMatches()
            ENDIF
        ENDIF
        VAR matches := SELF:IndexLookup:PrepareLookup(OUT VAR outerKey, OUT VAR normalizedKey, OUT VAR key)
        IF matches != NULL
            // Cached empty results also have a key. NULL and impossible keys cost no lookup.
            IF normalizedKey != NULL
                SELF:_cacheHits++
                SELF:_consecutiveMisses := 0
            ENDIF
            RETURN matches
        ENDIF

        // After a full budget of lookups, two cache capacities of consecutive misses
        // justify switching if at least half the probe budget has been spent.
        IF SELF:_probes == SELF:ProbeLimit .OR. ;
           (SELF:_consecutiveMisses >= 2 * SqlJoinIndexLookup.MaxCachedKeys .AND. ;
            SELF:_probes + SELF:_cacheHits >= SELF:ProbeLimit .AND. (INT64)SELF:_probes * 2 >= SELF:ProbeLimit)
            matches := SELF:TryHashMatches()
        ELSE
            SELF:_probes++
            SELF:_consecutiveMisses++
        ENDIF
        RETURN matches ?? SELF:IndexLookup:ReadMatches(outerKey, normalizedKey, key)

    PRIVATE METHOD TryHashMatches() AS List<LONG>
        SELF:HashLookup := SELF:BuildHash()
        SELF:BuildHash := NULL
        IF SELF:HashLookup != NULL
            SELF:IndexLookup := NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinHashSwitches)
        ELSE
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveHashFallbacks)
        ENDIF
        RETURN SELF:HashLookup?:FindMatches()

    PUBLIC METHOD MoveNext() AS LOGIC
        DO WHILE !SELF:_finishedLeft
            IF SELF:_candidateIndex < 0
                SELF:_finishedLeft := !SELF:_left:MoveNext()
                IF SELF:PrepareRight != NULL .AND. (!SELF:_finishedLeft .OR. SELF:_preserveRight)
                    SELF:PrepareRight(SELF, !SELF:_finishedLeft)
                    SELF:PrepareRight := NULL
                    IF SELF:_preserveRight .AND. SELF:RightRows != NULL
                        SELF:_matchedRows := LOGIC[]{SELF:RightRows:Count}
                    ELSEIF !SELF:_preserveRight .AND. SELF:HashLookup != NULL
                        // Only the unmatched pass still needs the complete record list.
                        SELF:RightRecords := NULL
                    ENDIF
                ENDIF
                IF SELF:_finishedLeft
                    EXIT
                ENDIF
                SELF:_state:SetNullExtended(SELF:_rightTable, FALSE)
                SELF:_candidates := IIF(SELF:BuildHash != NULL, SELF:FindAdaptiveMatches(), ;
                    SELF:IndexLookup?:FindMatches() ?? SELF:HashLookup?:FindMatches() ?? SELF:RightRecords)
                // A failed residual can depend on earlier sources. Only cache a missing hash key.
                IF SELF:_missSource != NULL .AND. SELF:_candidates:Count == 0
                    SELF:SkipMissingKey()
                ENDIF
                SELF:_candidateIndex := 0
                SELF:_matched := FALSE
            ENDIF
            VAR count := IIF(SELF:_candidates != NULL, SELF:_candidates:Count, SELF:RightRows:Count)
            DO WHILE SELF:_candidateIndex < count
                VAR i := SELF:_candidateIndex++
                VAR record := IIF(SELF:_candidates != NULL, SELF:_candidates[i], i)
                IF SELF:_keyFilter != NULL .AND. SELF:_keyFilter:GetMatchState(record) == SELF:_skipState
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinKeySkips)
                    LOOP
                ENDIF
                SELF:PositionRight(record)
                IF SELF:_predicate == NULL .OR. SELF:_predicate:Evaluate() == SqlTriState.True
                    // A later WHERE rejection must not produce an unmatched row.
                    SELF:_matched := TRUE
                    IF SELF:_matchedRows != NULL
                        SELF:_matchedRows[record + 1] := TRUE
                    ELSE
                        SELF:_matchedRight?:Add(record)
                    ENDIF
                    RETURN TRUE
                ENDIF
            ENDDO
            SELF:_candidateIndex := -1
            IF !SELF:_matched .AND. SELF:_preserveLeft
                IF SELF:_rightLeaves == NULL
                    SELF:_state:SetNullExtended(SELF:_rightTable, TRUE)
                ELSE
                    FOREACH VAR leaf IN SELF:_rightLeaves
                        SELF:_state:SetNullExtended((STRING)SELF:_query:TableList[leaf], TRUE)
                    NEXT
                ENDIF
                RETURN TRUE
            ENDIF
        ENDDO
        IF SELF:_fanoutSkips > 0
            VAR skipped := (INT)Math.Min(SELF:_fanoutSkips, (INT64)Int32.MaxValue)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.JoinFanoutSkips, skipped)
            SELF:_fanoutSkips := 0
        ENDIF
        RETURN SELF:NextUnmatchedRight()

    // RIGHT and FULL append right-only rows in the original source order.
    PRIVATE METHOD NextUnmatchedRight() AS LOGIC
        IF !SELF:_preserveRight
            RETURN FALSE
        ENDIF
        VAR count := IIF(SELF:RightRows != NULL, SELF:RightRows:Count, SELF:RightRecords:Count)
        DO WHILE SELF:_unmatchedIndex < count
            VAR i := SELF:_unmatchedIndex++
            VAR record := IIF(SELF:RightRows != NULL, i, SELF:RightRecords[i])
            VAR matched := IIF(SELF:_matchedRows != NULL, SELF:_matchedRows[i + 1], SELF:_matchedRight:Contains(record))
            IF !matched
                FOR LOCAL leaf := 0 AS INT TO SELF:_rightIndex - 1
                    SELF:_state:SetNullExtended((STRING)SELF:_query:TableList[leaf], TRUE)
                NEXT
                SELF:_state:SetNullExtended(SELF:_rightTable, FALSE)
                SELF:PositionRight(record)
                RETURN TRUE
            ENDIF
        ENDDO
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlSelectOuterRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tables AS IList<STRING>
    PRIVATE _tableRdds AS IRdd[]
    PRIVATE _rows AS List<LONG[]>
    PRIVATE _outerJoinState AS SqlOuterJoinRuntimeState
    PRIVATE _index := 0 AS INT
    PRIVATE _records AS List<LONG>
    PRIVATE _count AS INT
    PRIVATE _continuation AS ISqlSelectRowSource
    INTERNAL PROPERTY BufferedCount AS INT GET SELF:_rows:Count
    INTERNAL PROPERTY HasContinuation AS LOGIC GET SELF:_continuation != NULL
    INTERNAL PROPERTY IsDriver AS LOGIC GET SELF:_records != NULL
    INTERNAL PROPERTY FilterRecordCount AS INT GET IIF(SELF:IsDriver .AND. SELF:_index < SELF:_records:Count, SELF:_records:Count, 0)

    INTERNAL CONSTRUCTOR(first AS IRdd, records AS List<LONG>)
        SELF:_tableRdds := <IRdd>{first}
        SELF:_records := records
        RETURN

    INTERNAL CONSTRUCTOR(tables AS IList<STRING>, outerJoinState AS SqlOuterJoinRuntimeState, rows AS List<LONG[]>, ;
        count := -1 AS INT, continuation := NULL AS ISqlSelectRowSource)
        SELF:_tables := tables
        SELF:_tableRdds := SqlWorkarea.ResolveRdds(tables)
        SELF:_rows := rows
        SELF:_outerJoinState := outerJoinState
        SELF:_count := count
        SELF:_continuation := continuation
        RETURN

    INTERNAL METHOD FilterRecords(matches AS List<LONG>) AS VOID
        // Keep only unseen candidates. BufferLeft still needs the original driving list for estimates.
        matches:RemoveAll({ rec => SELF:_records:BinarySearch(rec) < SELF:_index })
        System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.JoinKeySkips, SELF:_records:Count - SELF:_index - matches:Count)
        SELF:_records := matches
        SELF:_index := 0
        RETURN

    INTERNAL METHOD PositionRow(index AS INT) AS VOID
        SqlEngine.PositionJoinSources(SELF:_tables, SELF:_tableRdds, SELF:_rows[index], SELF:_outerJoinState, SELF:_count)
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_records != NULL
            IF SELF:_index >= SELF:_records:Count
                RETURN FALSE
            ENDIF
            SqlWorkarea.GoToChecked(SELF:_tableRdds[1], (DWORD)SELF:_records[SELF:_index++])
            RETURN TRUE
        ENDIF
        IF SELF:_rows == NULL .OR. SELF:_index >= SELF:_rows:Count
            SELF:_rows := NULL
            RETURN SELF:_continuation != NULL .AND. SELF:_continuation:MoveNext()
        ENDIF
        SELF:PositionRow(SELF:_index++)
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
        IF !SqlDatabaseAdapter.OpenTable(tableName, TRUE, OUT VAR openedAlias, OUT VAR owned)
            THROW Error{"Could not open table: " + tableName}
        ENDIF
        IF owned
            SELF:_openedAreas:Add(SqlWorkarea.GetRddRequired(openedAlias, "SELECT source"))
        ENDIF
        SELF:TableNames:Add(openedAlias)
        RETURN

    INTERNAL METHOD CloseNewlyOpenedSources(statementFailure := NULL AS Exception) AS VOID
        SqlTableFiles.CloseSources(SELF:_openedAreas, statementFailure)
        RETURN
END CLASS

END NAMESPACE
