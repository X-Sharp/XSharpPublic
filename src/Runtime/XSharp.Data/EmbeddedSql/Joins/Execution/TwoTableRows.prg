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

END NAMESPACE
