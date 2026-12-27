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

// Optional capability of a positioned source that provides final SQL order.
INTERNAL INTERFACE ISqlOrderedAccess
    METHOD Key() AS USUAL
    METHOD ProjectionValue(index AS INT) AS USUAL
    PROPERTY Sequence AS LONG GET
    METHOD PrepareTieRow() AS SqlSelectResultRow
    METHOD FlushTies() AS VOID
    METHOD SortIfNeeded(count AS INT) AS VOID
    METHOD Restore(readFailure AS Exception) AS VOID
END INTERFACE

INTERNAL SEALED CLASS SqlSelectIndexRows IMPLEMENTS ISqlSelectRowSource, ISqlOrderedAccess
    PRIVATE _rdd AS IRdd
    PRIVATE _output AS SqlSelectOutputPlan
    PRIVATE _keyPosition AS INT
    PRIVATE _positions AS INT[]
    PRIVATE _key AS USUAL
    PRIVATE _hasKey AS LOGIC
    PRIVATE _temporaryOrder AS LONG
    PRIVATE _focus AS SqlOrderScope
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
    PUBLIC METHOD Key() AS USUAL
        IF !SELF:_hasKey
            SELF:_key := SqlValue.FromField(SELF:_rdd:GetValue(SELF:_keyPosition))
            SELF:_hasKey := TRUE
        ENDIF
        RETURN SELF:_key

    PUBLIC METHOD ProjectionValue(index AS INT) AS USUAL
        VAR pos := SELF:_positions[index]
        RETURN IIF(pos == SELF:_keyPosition, SELF:Key(), SqlValue.FromField(SELF:_rdd:GetValue(pos)))

    // The final sort must break ties in the original scan order, even when walking backwards.
    PUBLIC PROPERTY Sequence AS LONG GET IIF(SELF:_temporaryOrder != 0, (LONG)SELF:_rdd:RecNo, SELF:_visited * SELF:_step)

    PUBLIC METHOD SortIfNeeded(count AS INT) AS VOID
        VAR rows := SELF:_output:Collector:OrderedRows
        FOR VAR i := 1 TO count - 1
            IF SELF:_comparer:Compare(rows[i - 1], rows[i]) > 0
                rows:Order(SELF:_comparer, count)
                EXIT
            ENDIF
        NEXT
        RETURN

    PRIVATE STATIC METHOD SameKeyGroup(left AS USUAL, right AS USUAL) AS LOGIC
        RETURN SqlSelectResultRowComparer.CompareKeyValues(left, right) == 0 .OR. ;
            (SqlKeySemantics.IsMinimumDate(left) .AND. SqlKeySemantics.IsMinimumDate(right))

    // Reuse the same row slots across groups. A null result streams directly.
    PUBLIC METHOD PrepareTieRow() AS SqlSelectResultRow
        VAR key := SELF:Key()
        VAR rows := SELF:_output:Collector:OrderedRows
        IF SELF:_pending > 0 .AND. !SameKeyGroup(rows[0]:SortValues[1], key)
            SELF:FlushTies()
        ENDIF
        // With no original order, CDX need not preserve RecNo order for NULLs or signed zeros.
        IF !SELF:_reverseTies .AND. !SqlKeySemantics.IsMinimumDate(key) .AND. ;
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

    PUBLIC METHOD FlushTies() AS VOID
        SELF:SortIfNeeded(SELF:_pending)
        SELF:_output:WriteOrderedRows(SELF:_pending)
        SELF:_pending := 0
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_visited == 0 .AND. SELF:_temporaryOrder != 0
            SELF:_focus:Activate(SELF:_rdd, SELF:_temporaryOrder, FALSE)
        ENDIF
        DO WHILE TRUE
            // Always finish the cutoff group. Give up early if the first half of a trial misses entirely.
            IF SELF:VisitLimit > 0
                VAR buffered := SELF:_output:Collector:OrderedRows:Count
                IF buffered < SELF:_output:MaxRecords .AND. (SELF:_visited >= SELF:VisitLimit .OR. ;
                   (buffered == 0 .AND. SELF:_visited >= Math.Max(16, SELF:VisitLimit >> 1)))
                    SELF:Abandoned := TRUE
                    RETURN FALSE
                ENDIF
            ELSEIF SELF:Probe != NULL
                // Without a bitmap require one match per pair after the first 64 visits.
                VAR buffered := SELF:_output:Collector:OrderedRows:Count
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
            VAR rows := SELF:_output:Collector:OrderedRows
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

    PUBLIC METHOD Restore(readFailure AS Exception) AS VOID
        IF SELF:Probe != NULL
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.AdaptiveTopRows, SELF:_visited)
        ENDIF
        IF SELF:_output:MaxRecords > 0
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.IndexOrderedTopRows, SELF:_visited)
        ELSE
            SqlOptimizationDiagnostics.LastIndexOrderPeak := SELF:_output:Collector:OrderedRows:Count
        ENDIF
        SELF:_focus:Restore(readFailure)
        RETURN
END CLASS

INTERNAL CLASS SqlSelectScanRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tableRdds AS IRdd[]
    PRIVATE _tableCandidates AS IReadOnlyList<LONG>[]
    PRIVATE _positions AS INT[]
    PRIVATE _advanceFrom AS INT
    PRIVATE _predicateBitmap AS RecordBitmap
    PRIVATE _useDirectBitmapSkip AS LOGIC
    PRIVATE _nextBitmapRecNo AS LONG
    PRIVATE _respectDeleted AS LOGIC
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(tables AS IList<STRING>, candidates AS Dictionary<STRING,List<LONG>>, ;
        predicateBitmap AS RecordBitmap, singleSource := NULL AS IReadOnlyList<LONG>)
        LOCAL tableCount := tables:Count AS INT
        SELF:_tableRdds := IRdd[]{tableCount}
        SELF:_tableCandidates := IReadOnlyList<LONG>[]{tableCount}
        SELF:_positions := INT[]{tableCount}
        SELF:_advanceFrom := tableCount
        FOR LOCAL i := 1 AS INT TO tableCount
            VAR tableName := tables[(INT)i - 1]
            SELF:_tableRdds[i] := SqlWorkarea.GetRddRequired(tableName, "SELECT scan source")
            IF candidates != NULL .AND. candidates:TryGetValue(tableName, OUT VAR tableCandidateList)
                SELF:_tableCandidates[i] := tableCandidateList
            ENDIF
        NEXT
        IF singleSource != NULL
            SELF:_tableCandidates[1] := singleSource
        ENDIF
        SELF:_predicateBitmap := predicateBitmap
        SELF:_nextBitmapRecNo := 1
        SELF:_respectDeleted := SetDeleted()
        RETURN

    INTERNAL STATIC METHOD PositionFirst(rdd AS IRdd, candidates AS IReadOnlyList<LONG>) AS VOID
        IF candidates == NULL
            SqlWorkarea.GoTopChecked(rdd)
        ELSEIF candidates:Count > 0
            SqlWorkarea.GoToChecked(rdd, (DWORD)candidates[0])
        ENDIF
        RETURN

    INTERNAL STATIC METHOD HasRows(rdd AS IRdd, candidates AS IReadOnlyList<LONG>) AS LOGIC
        RETURN IIF(candidates == NULL, !rdd:EoF, candidates:Count > 0)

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
            IF SqlWorkarea.PositionVisibleRecord(tableRdd, recNo, SELF:_respectDeleted)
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
                PositionFirst(SELF:_tableRdds[i], SELF:_tableCandidates[i])
            NEXT
            FOR LOCAL i := 1 AS INT TO tableCount
                IF !HasRows(SELF:_tableRdds[i], SELF:_tableCandidates[i])
                    SELF:_finished := TRUE
                    RETURN FALSE
                ENDIF
            NEXT
            RETURN TRUE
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
            PositionFirst(tableRdd, candidates)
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
    PRIVATE INITONLY _bitmaps AS Dictionary<STRING, RecordBitmap>
    PRIVATE _materializedRows AS Dictionary<STRING, List<LONG>>

    INTERNAL CONSTRUCTOR(bitmaps AS Dictionary<STRING, RecordBitmap>)
        SELF:_bitmaps := bitmaps
        RETURN

    INTERNAL PROPERTY HasCandidates AS LOGIC GET SELF:_bitmaps:Count > 0

    INTERNAL METHOD GetBitmap(tableName AS STRING) AS RecordBitmap
        RETURN IIF(SELF:_bitmaps:TryGetValue(tableName, OUT VAR bitmap), bitmap, NULL)

    INTERNAL METHOD GetOrMaterializeRows(tableName AS STRING) AS List<LONG>
        IF SELF:_materializedRows != NULL .AND. SELF:_materializedRows:TryGetValue(tableName, OUT VAR cached)
            RETURN cached
        ENDIF
        VAR bitmap := SELF:GetBitmap(tableName)
        IF bitmap == NULL
            RETURN NULL
        ENDIF
        VAR rows := SqlEngine.MaterializeCandidateRecordList(tableName, bitmap, 0)
        SELF:_materializedRows ??= Dictionary<STRING, List<LONG>>{StringComparer.OrdinalIgnoreCase}
        SELF:_materializedRows[tableName] := rows
        RETURN rows

    INTERNAL METHOD MaterializeAllRows(tableNames AS IList<STRING>) AS Dictionary<STRING, List<LONG>>
        FOR VAR i := 0 TO tableNames:Count - 1
            SELF:GetOrMaterializeRows(tableNames[i])
        NEXT
        RETURN SELF:_materializedRows
END CLASS

END NAMESPACE
