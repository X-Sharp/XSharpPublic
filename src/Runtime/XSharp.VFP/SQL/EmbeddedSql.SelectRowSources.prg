//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.VFP

// A successful MoveNext leaves every source positioned on one row combination.
INTERNAL INTERFACE ISqlSelectRowSource
    METHOD MoveNext() AS LOGIC
END INTERFACE

INTERNAL CLASS SqlSelectScanRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tables AS ARRAY
    PRIVATE _candidates AS Dictionary<STRING,List<LONG>>
    PRIVATE _membership AS LOGIC
    PRIVATE _bitmap AS LOGIC
    PRIVATE _positions AS ARRAY
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(tables AS ARRAY, candidates AS Dictionary<STRING,List<LONG>>, ;
        membership AS LOGIC, bitmap AS LOGIC)
        SELF:_tables := tables
        SELF:_candidates := candidates
        SELF:_membership := membership
        SELF:_bitmap := bitmap
        SELF:_positions := ArrayNew(ALen(tables))
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_finished
            RETURN FALSE
        ENDIF
        IF !SELF:_started
            SELF:_started := TRUE
            FOR LOCAL i := 1 AS DWORD TO ALen(SELF:_tables)
                SELF:_positions[i] := 1
                LOCAL candidates AS List<LONG>
                IF SELF:_candidates != NULL .AND. ;
                   SELF:_candidates:TryGetValue((STRING)SELF:_tables[i], OUT candidates)
                    IF candidates:Count > 0
                        DbGoto(candidates[0], SELF:_tables[i])
                    ELSEIF SELF:_membership
                        (SELF:_tables[i])->DbGoTop()
                    ENDIF
                ELSE
                    (SELF:_tables[i])->DbGoTop()
                ENDIF
            NEXT
            LOCAL available := TRUE AS LOGIC
            FOR LOCAL i := 1 AS DWORD TO ALen(SELF:_tables)
                LOCAL candidates AS List<LONG>
                IF SELF:_candidates != NULL .AND. ;
                   SELF:_candidates:TryGetValue((STRING)SELF:_tables[i], OUT candidates)
                    IF candidates:Count == 0
                        available := FALSE
                        EXIT
                    ENDIF
                ELSEIF (SELF:_tables[i])->Eof()
                    available := FALSE
                    EXIT
                ENDIF
            NEXT
            IF SELF:_bitmap .AND. ALen(SELF:_tables) == 1
                (SELF:_tables[1])->DbGoTop()
            ENDIF
            SELF:_finished := !available
            RETURN available
        ENDIF

        IF SELF:_bitmap .AND. ALen(SELF:_tables) == 1
            (SELF:_tables[1])->DbSkip(1)
            IF (SELF:_tables[1])->Eof()
                (SELF:_tables[1])->DbGoTop()
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
            RETURN TRUE
        ENDIF

        LOCAL position := ALen(SELF:_tables) AS DWORD
        DO WHILE position >= 1
            LOCAL candidates AS List<LONG>
            IF SELF:_candidates != NULL .AND. ;
               SELF:_candidates:TryGetValue((STRING)SELF:_tables[position], OUT candidates)
                SELF:_positions[position]++
                IF SELF:_positions[position] <= candidates:Count
                    DbGoto(candidates[(INT)SELF:_positions[position]-1], SELF:_tables[position])
                ELSE
                    (SELF:_tables[position])->DbGoBottom()
                    (SELF:_tables[position])->DbSkip(1)
                ENDIF
            ELSE
                (SELF:_tables[position])->DbSkip(1)
                SELF:_positions[position]++
            ENDIF
            IF !(SELF:_tables[position])->Eof()
                RETURN TRUE
            ENDIF
            SELF:_positions[position] := 1
            IF SELF:_candidates != NULL .AND. ;
               SELF:_candidates:TryGetValue((STRING)SELF:_tables[position], OUT candidates)
                IF SELF:_membership .AND. ALen(SELF:_tables) == 1
                    (SELF:_tables[position])->DbGoTop()
                ELSE
                    DbGoto(candidates[0], SELF:_tables[position])
                ENDIF
            ELSE
                (SELF:_tables[position])->DbGoTop()
            ENDIF
            position--
        ENDDO
        SELF:_finished := TRUE
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlSelectHashRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tables AS ARRAY
    PRIVATE _initialScan AS SqlSelectScanRows
    PRIVATE _cursor AS SqlHashJoinCursor
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(tables AS ARRAY, candidates AS Dictionary<STRING,List<LONG>>, ;
        membership AS LOGIC, cursor AS SqlHashJoinCursor)
        SELF:_tables := tables
        SELF:_initialScan := SqlSelectScanRows{tables, candidates, membership, FALSE}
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
        LOCAL outerRecNo AS LONG
        LOCAL innerRecNo AS LONG
        IF SELF:_cursor:MoveNext(OUT outerRecNo, OUT innerRecNo)
            DbGoto(outerRecNo, SELF:_tables[1])
            DbGoto(innerRecNo, SELF:_tables[2])
            RETURN TRUE
        ENDIF
        IF !first
            (SELF:_tables[1])->DbGoTop()
            (SELF:_tables[2])->DbGoTop()
        ENDIF
        SELF:_finished := TRUE
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlSelectOuterRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tables AS ARRAY
    PRIVATE _rows AS List<LONG[]>
    PRIVATE _index := 0 AS INT

    INTERNAL CONSTRUCTOR(tables AS ARRAY, rows AS List<LONG[]>)
        SELF:_tables := tables
        SELF:_rows := rows
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_index >= SELF:_rows:Count
            RETURN FALSE
        ENDIF
        FOR LOCAL i := 1 AS DWORD TO ALen(SELF:_tables)
            DbGoto(SELF:_rows[SELF:_index][i], SELF:_tables[i])
        NEXT
        SELF:_index++
        RETURN TRUE
END CLASS

END NAMESPACE
