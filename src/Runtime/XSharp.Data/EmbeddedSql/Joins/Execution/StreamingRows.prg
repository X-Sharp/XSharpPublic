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
    PRIVATE _step AS SqlJoinStep
    PRIVATE _state AS SqlOuterJoinRuntimeState
    PRIVATE _candidates AS SqlCandidates
    PRIVATE _candidateIndex AS INT
    PRIVATE _unmatchedIndex AS INT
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
        rightIndex AS INT, step AS SqlJoinStep, state AS SqlOuterJoinRuntimeState, ;
        rightLeaves := NULL AS List<INT>)
        SELF:_left := left
        SELF:_query := query
        SELF:_rdds := rdds
        SELF:_rightIndex := rightIndex
        SELF:_rightLeaves := rightLeaves
        SELF:_rightTable := (STRING)query:TableList[rightIndex]
        SELF:_right := rdds[rightIndex + 1]
        SELF:_step := step
        IF rightLeaves == NULL
            SELF:_step:TrackRight()
        ENDIF
        SELF:_state := state
        SELF:_candidateIndex := -1
        RETURN

    // PrepareRight starts on the first tuple. Replaying the last tuple also restores
    // the work areas of the suspended stream before it advances again.
    INTERNAL METHOD BufferLeft(rightCount AS LONG, firstRecords AS List<LONG>, estimate OUT INT) AS SqlSelectOuterRows
        VAR limit := IIF(rightCount < BufferLimit, (INT)rightCount + 1, BufferLimit)
        VAR rows := SqlTupleRows{}
        REPEAT
            rows:Add(SqlRowPosition.Capture(SELF:_rdds, SELF:_rightIndex))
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
        IF rows:Count < limit
            SqlJoinResult.Release(REF SELF:_left)
        ENDIF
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
            SqlRowPosition.RestoreLeaves(SELF:_query:TableList, SELF:_rdds, SELF:_rightLeaves, SELF:RightRows[record], SELF:_state)
        ENDIF
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        (SELF:Lookup ASTYPE IDisposable)?:Dispose()
        SELF:_step:MatchedRight?:Dispose()
        SELF:RightRows?:Dispose()
        (SELF:_left ASTYPE IDisposable)?:Dispose()
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        DO WHILE !SELF:_finishedLeft
            IF SELF:_candidateIndex < 0
                SELF:_finishedLeft := !SELF:_left:MoveNext()
                IF SELF:PrepareRight != NULL .AND. (!SELF:_finishedLeft .OR. SELF:_step:PreserveRight)
                    SELF:PrepareRight(SELF, !SELF:_finishedLeft)
                    SELF:PrepareRight := NULL
                    IF SELF:_step:PreserveRight .AND. SELF:RightRows != NULL
                        SELF:_step:MatchedRight?:Dispose()
                        SELF:_step:TrackRight(SELF:RightRows:Count)
                    ELSEIF !SELF:_step:PreserveRight .AND. SELF:Lookup != NULL
                        // Only the unmatched pass still needs the complete record list.
                        SELF:RightRecords := NULL
                    ENDIF
                ENDIF
                IF SELF:_finishedLeft
                    EXIT
                ENDIF
                SELF:_state:SetNullExtended(SELF:_rightTable, FALSE)
                SELF:_candidates := SELF:_step:BeginLeft(SELF:Lookup, SELF:RightRecords, SELF:RightRows?:Count ?? 0)
                // A failed residual can depend on earlier sources. Only cache a missing hash key.
                IF SELF:_missSource != NULL .AND. SELF:_candidates:Count == 0
                    SELF:SkipMissingKey()
                ENDIF
                SELF:_candidateIndex := 0
            ENDIF
            DO WHILE SELF:_candidateIndex < SELF:_candidates:Count
                VAR record := SELF:_candidates:At(SELF:_candidateIndex++)
                IF SELF:_keyFilter != NULL .AND. SELF:_keyFilter:GetMatchState(record) == SELF:_skipState
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinKeySkips)
                    LOOP
                ENDIF
                SELF:PositionRight(record)
                IF SELF:_step:MatchesStream(record)
                    RETURN TRUE
                ENDIF
            ENDDO
            SELF:_candidateIndex := -1
            IF SELF:_step:UnmatchedLeft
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
        IF !SELF:_step:PreserveRight
            RETURN FALSE
        ENDIF
        VAR count := IIF(SELF:RightRows != NULL, SELF:RightRows:Count, SELF:RightRecords:Count)
        DO WHILE SELF:_unmatchedIndex < count
            VAR i := SELF:_unmatchedIndex++
            VAR record := IIF(SELF:RightRows != NULL, i, SELF:RightRecords[i])
            IF !SELF:_step:MatchedRight:Contains(record)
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

END NAMESPACE
