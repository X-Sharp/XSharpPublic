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

INTERNAL SEALED CLASS SqlTwoTableJoinCursor
    PRIVATE _outerRdd AS IRdd
    PRIVATE INITONLY _lookup AS ISqlCandidateLookup
    PRIVATE INITONLY _counter AS ISqlCountLookup
    PRIVATE INITONLY _empty AS LOGIC
    INTERNAL INITONLY OuterCandidates AS List<LONG>
    PRIVATE _outerCandidateIndex AS INT
    PRIVATE _candidates AS SqlCandidates
    INTERNAL PROPERTY CountOnly AS LOGIC GET SELF:_counter != NULL
    INTERNAL MatchCount AS LONG
    PRIVATE _matchIndex AS INT
    PRIVATE _currentOuterRecNo AS LONG
    PRIVATE _started AS LOGIC

    INTERNAL CONSTRUCTOR(outerTable AS STRING, outerCandidates AS List<LONG>, lookup AS ISqlCandidateLookup, ;
        countOnly AS LOGIC, emptyInput AS LOGIC)
        SELF:_outerRdd := SqlWorkarea.GetRddRequired(outerTable, "join outer table")
        SELF:_lookup := lookup
        IF countOnly
            SELF:_counter := lookup ASTYPE ISqlCountLookup
        ENDIF
        SELF:_empty := emptyInput
        SELF:OuterCandidates := outerCandidates
        RETURN

    INTERNAL METHOD ReleaseLookup() AS VOID
        (SELF:_lookup ASTYPE IDisposable)?:Dispose()
        RETURN

    INTERNAL METHOD MoveNext(outerRecNo OUT LONG, innerRecNo OUT LONG) AS LOGIC
        outerRecNo := 0
        innerRecNo := 0
        IF SELF:_empty
            RETURN FALSE
        ENDIF
        DO WHILE TRUE
            IF SELF:_matchIndex < SELF:_candidates:Count
                outerRecNo := SELF:_currentOuterRecNo
                innerRecNo := SELF:_candidates:At(SELF:_matchIndex)
                SELF:_matchIndex++
                RETURN TRUE
            ENDIF
            IF SELF:OuterCandidates != NULL
                IF SELF:_outerCandidateIndex >= SELF:OuterCandidates:Count
                    RETURN FALSE
                ENDIF
                SELF:_currentOuterRecNo := SELF:OuterCandidates[SELF:_outerCandidateIndex]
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

            IF SELF:_counter != NULL
                VAR count := SELF:_counter:FindCount()
                IF count == NULL .OR. count:Matches == 0
                    LOOP
                ENDIF
                outerRecNo := SELF:_currentOuterRecNo
                innerRecNo := count:First
                SELF:MatchCount := count:Matches
                RETURN TRUE
            ENDIF
            SELF:_candidates := SqlCandidates{SELF:_lookup}
            SELF:_matchIndex := 0
        ENDDO
END CLASS

INTERNAL CLASS SqlSelectTwoTableJoinRows IMPLEMENTS ISqlSelectRowSource, IDisposable
    PRIVATE _outerRdd AS IRdd
    PRIVATE _innerRdd AS IRdd
    PRIVATE _cursor AS SqlTwoTableJoinCursor
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(tables AS IList<STRING>, cursor AS SqlTwoTableJoinCursor)
        SELF:_outerRdd := SqlWorkarea.GetRddRequired(tables[0], "two-table join outer source")
        SELF:_innerRdd := SqlWorkarea.GetRddRequired(tables[1], "two-table join inner source")
        SELF:_cursor := cursor
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        SELF:_cursor:ReleaseLookup()
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_finished
            RETURN FALSE
        ENDIF
        LOCAL first := !SELF:_started AS LOGIC
        IF first
            SELF:_started := TRUE
            // Match scan startup, including positioning the inner source for an empty outer input.
            VAR candidates := SELF:_cursor:OuterCandidates
            SqlSelectScanRows.PositionFirst(SELF:_outerRdd, candidates)
            SqlWorkarea.GoTopChecked(SELF:_innerRdd)
            IF !SqlSelectScanRows.HasRows(SELF:_outerRdd, candidates) .OR. SELF:_innerRdd:EoF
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
INTERNAL SEALED CLASS SqlSelectStreamingJoinRows IMPLEMENTS ISqlSelectRowSource, IDisposable
    PRIVATE CONST BufferLimit := 256 AS INT
    PRIVATE _left AS ISqlSelectRowSource
    PRIVATE _query AS FoxSelectContext
    PRIVATE _rdds AS IRdd[]
    PRIVATE _rightIndex AS INT
    PRIVATE _rightTable AS STRING
    PRIVATE _right AS IRdd
    PRIVATE _preserveLeft AS LOGIC
    PRIVATE _preserveRight AS LOGIC
    PRIVATE _matchedRight AS SqlMatchedRecords
    PRIVATE _predicate AS SqlExpressionPlan
    PRIVATE _state AS SqlOuterJoinRuntimeState
    PRIVATE _candidates AS SqlCandidates
    PRIVATE _candidateIndex AS INT
    PRIVATE _unmatchedIndex AS INT
    PRIVATE _matched AS LOGIC
    PRIVATE _finishedLeft AS LOGIC
    PRIVATE _keyFilter AS RecordBitmap
    PRIVATE _skipState AS RecordBitmap.RecordMatchState
    PRIVATE _missSource AS ISqlSelectRowSource
    PRIVATE _fanoutSkips AS INT64

    INTERNAL PrepareRight AS Action<SqlSelectStreamingJoinRows, LOGIC>
    INTERNAL Lookup AS ISqlCandidateLookup
    INTERNAL PROPERTY Keys AS ISqlKeySource GET SELF:Lookup ASTYPE ISqlKeySource
    INTERNAL RightRecords AS List<LONG>
    // A composite operand is replayed by row ordinal, including duplicate records.
    INTERNAL RightRows AS SqlTupleRows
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
            SELF:_matchedRight := SqlMatchedRecords{}
        ENDIF
        SELF:_predicate := predicate
        SELF:_state := state
        SELF:_candidateIndex := -1
        RETURN

    // PrepareRight starts on the first tuple. Replaying the last tuple also restores
    // the work areas of the suspended stream before it advances again.
    INTERNAL METHOD BufferLeft(rightCount AS LONG, firstRecords AS List<LONG>, estimate OUT INT) AS SqlSelectOuterRows
        VAR limit := IIF(rightCount < BufferLimit, (INT)rightCount + 1, BufferLimit)
        VAR rows := SqlTupleRows{}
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

    INTERNAL METHOD TryFilterKeys(source AS ISqlSelectRowSource, tableName AS STRING) AS LOGIC
        IF source == SELF:_left
            RETURN FALSE
        ENDIF
        SELF:_missSource := source
        VAR keys := SELF:Keys
        VAR count := keys:KeyCount
        IF !keys:CanIntersect .OR. count > 64 .OR. (source IS SqlSelectOuterRows VAR first .AND. first:FilterRecordCount == 0)
            RETURN FALSE
        ENDIF
        // Prefer the earliest matching hash so misses avoid all subsequent joins.
        VAR key := keys:SingleKey
        LOCAL target := NULL AS ISqlKeySource
        VAR input := SELF:_left
        DO WHILE input != source
            VAR step := (SqlSelectStreamingJoinRows)input
            VAR lookup := step:Keys
            IF lookup?:SingleKey IS SqlEqualityKeyFieldPair VAR pair .AND. count <= (lookup:KeyCount >> 1) .AND. ;
               String.Equals(pair:OuterField:Name, key:OuterField:Name, StringComparison.OrdinalIgnoreCase) .AND. ;
               String.Equals(pair:OuterTable, tableName, StringComparison.OrdinalIgnoreCase) .AND. ;
               SqlKeySemantics.FieldsCompatible(step:_rightTable, pair:InnerField:Name, SELF:_rightTable, key:InnerField:Name)
                target := lookup
            ENDIF
            input := step:_left
        ENDDO
        RETURN target != NULL .AND. target:TryIntersectKeys(keys)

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

    PUBLIC METHOD Dispose() AS VOID
        (SELF:Lookup ASTYPE IDisposable)?:Dispose()
        SELF:_matchedRight?:Dispose()
        SELF:RightRows?:Dispose()
        (SELF:_left ASTYPE IDisposable)?:Dispose()
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        DO WHILE !SELF:_finishedLeft
            IF SELF:_candidateIndex < 0
                SELF:_finishedLeft := !SELF:_left:MoveNext()
                IF SELF:PrepareRight != NULL .AND. (!SELF:_finishedLeft .OR. SELF:_preserveRight)
                    SELF:PrepareRight(SELF, !SELF:_finishedLeft)
                    SELF:PrepareRight := NULL
                    IF SELF:_preserveRight .AND. SELF:RightRows != NULL
                        SELF:_matchedRight?:Dispose()
                        SELF:_matchedRight := SqlMatchedRecords{SELF:RightRows:Count}
                    ELSEIF !SELF:_preserveRight .AND. SELF:Lookup != NULL
                        // Only the unmatched pass still needs the complete record list.
                        SELF:RightRecords := NULL
                    ENDIF
                ENDIF
                IF SELF:_finishedLeft
                    EXIT
                ENDIF
                SELF:_state:SetNullExtended(SELF:_rightTable, FALSE)
                SELF:_candidates := SqlCandidates{SELF:Lookup, SELF:RightRecords, SELF:RightRows?:Count ?? 0}
                // A failed residual can depend on earlier sources. Only cache a missing hash key.
                IF SELF:_missSource != NULL .AND. SELF:_candidates:Count == 0
                    SELF:SkipMissingKey()
                ENDIF
                SELF:_candidateIndex := 0
                SELF:_matched := FALSE
            ENDIF
            DO WHILE SELF:_candidateIndex < SELF:_candidates:Count
                VAR record := SELF:_candidates:At(SELF:_candidateIndex++)
                IF SELF:_keyFilter != NULL .AND. SELF:_keyFilter:GetMatchState(record) == SELF:_skipState
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinKeySkips)
                    LOOP
                ENDIF
                SELF:PositionRight(record)
                IF SELF:_predicate == NULL .OR. SELF:_predicate:Evaluate() == SqlTriState.True
                    // A later WHERE rejection must not produce an unmatched row.
                    SELF:_matched := TRUE
                    SELF:_matchedRight?:Add(record)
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
            IF !SELF:_matchedRight:Contains(record)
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

INTERNAL CLASS SqlSelectOuterRows IMPLEMENTS ISqlSelectRowSource, IDisposable
    PRIVATE _tables AS IList<STRING>
    PRIVATE _tableRdds AS IRdd[]
    PRIVATE _rows AS SqlTupleRows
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

    INTERNAL CONSTRUCTOR(tables AS IList<STRING>, outerJoinState AS SqlOuterJoinRuntimeState, rows AS SqlTupleRows, ;
        count := -1 AS INT, continuation := NULL AS ISqlSelectRowSource)
        SELF:_tables := tables
        SELF:_tableRdds := SqlWorkarea.ResolveRdds(tables)
        SELF:_rows := rows
        SELF:_outerJoinState := outerJoinState
        SELF:_count := count
        SELF:_continuation := continuation
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        SELF:_rows?:Dispose()
        (SELF:_continuation ASTYPE IDisposable)?:Dispose()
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
            SELF:_rows?:Dispose()
            SELF:_rows := NULL
            RETURN SELF:_continuation != NULL .AND. SELF:_continuation:MoveNext()
        ENDIF
        SELF:PositionRow(SELF:_index++)
        RETURN TRUE
END CLASS

END NAMESPACE
