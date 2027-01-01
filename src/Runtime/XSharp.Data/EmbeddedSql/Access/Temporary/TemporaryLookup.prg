//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections
USING System.Collections.Generic
USING System.Threading
USING XSharp.Data.Query
USING XSharp.Internal

BEGIN NAMESPACE XSharp.Data.Sql

// Bounds belong to the consumer. Different probes can share the immutable index.
INTERNAL SEALED CLASS SqlTemporaryLookup IMPLEMENTS ISqlCandidateLookup, ISqlCandidateSource
    PRIVATE INITONLY _index AS SqlTemporaryIndex
    PRIVATE INITONLY _bounds AS List<SqlTemporaryBound>
    PRIVATE INITONLY _matches AS SqlTemporaryMatches

    INTERNAL CONSTRUCTOR(index AS SqlTemporaryIndex, bounds AS List<SqlTemporaryBound>)
        SELF:_index := index
        SELF:_matches := SqlTemporaryMatches{index}
        SELF:_bounds := bounds
        RETURN

    PUBLIC METHOD ScanCount() AS INT
        RETURN SELF:_index:Count

    PUBLIC METHOD ScanAt(position AS INT) AS LONG
        RETURN SELF:_index:SourceRow(position + 1)

    PUBLIC METHOD TryFindMatches(matches OUT IReadOnlyList<LONG>) AS LOGIC
        SqlOptimizationDiagnostics.RecordProbe()
        VAR lo := 1
        VAR hi := SELF:_index:Count + 1
        FOREACH VAR bound IN SELF:_bounds
            VAR val := bound:Outer:Value()
            IF SqlExpressionPlan.IsUnknown(val)
                hi := lo
                EXIT
            ENDIF
            SELF:_index:Narrow(bound:Column, bound:Op, val, val, REF lo, REF hi)
            IF hi == lo .OR. (bound:Equal .AND. val:IsString .AND. !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi))
                // A shorter text probe can cover several distinct prefixes. A subsequent
                // key component is sorted only within each individual prefix.
                EXIT
            ENDIF
        NEXT
        IF !SELF:_matches:Collect(lo, hi)
            matches := NULL
            RETURN FALSE
        ENDIF
        matches := SELF:_matches
        RETURN TRUE
END CLASS

// A lookup owns its borrowed result. Small spans sort the input slots directly.
// Larger spans visit a bit per original slot, including distinct duplicate tuples.
INTERNAL SEALED CLASS SqlTemporaryMatches IMPLEMENTS IReadOnlyList<LONG>
    PRIVATE INITONLY _index AS SqlTemporaryIndex
    PRIVATE _slots := List<INT>{} AS List<INT>
    PRIVATE _words AS INT[]
    PRIVATE _file AS SqlSpillFile
    PRIVATE _broad AS LOGIC
    PRIVATE _position AS INT
    PRIVATE _slot AS INT
    PRIVATE _word AS INT
    PRIVATE _count AS INT
    PUBLIC PROPERTY Count AS INT GET SELF:_count

    INTERNAL CONSTRUCTOR(index AS SqlTemporaryIndex)
        SELF:_index := index
        RETURN

    PRIVATE METHOD ReadWord(number AS INT) AS INT
        IF SELF:_words != NULL
            RETURN SELF:_words[number + 1]
        ENDIF
        RETURN SELF:_file:Reader(1L + 4L * number, 4):ReadInt32()

    PRIVATE METHOD WriteWord(number AS INT, bits AS INT) AS VOID
        IF SELF:_words != NULL
            SELF:_words[number + 1] := bits
        ELSE
            SELF:_file:Writer(1L + 4L * number, 4):Write(bits)
        ENDIF
        RETURN

    PRIVATE METHOD Prepare(size AS INT) AS LOGIC
        VAR owner := SELF:_index:Sorted:Resource
        VAR words := ((SELF:_index:Count - 1) >> 5) + 1
        SELF:_slots:Clear()
        SELF:_broad := size > Math.Max(32, words)
        IF !SELF:_broad
            IF size <= SELF:_slots:Capacity
                RETURN TRUE
            ENDIF
            IF owner:Reserve(4L * (size - SELF:_slots:Capacity))
                SELF:_slots:Capacity := size
                RETURN TRUE
            ENDIF
            SELF:_broad := TRUE
        ENDIF
        IF SELF:_words != NULL
            System.Array.Clear(SELF:_words, 0, words)
        ELSEIF SELF:_file != NULL
            FOR VAR i := 0 TO words - 1
                SELF:WriteWord(i, 0)
            NEXT
        ELSEIF owner:Reserve(4L * words)
            SELF:_words := INT[]{words}
        ELSEIF SqlTemporaryStorage.SpillEnabled .AND. owner:Storage:Disk >= 1L + 4L * words
            TRY
                SELF:_file := SqlSpillFile{owner}
                SELF:_file:Allocate(4L * words)
            CATCH failure AS Exception WHEN SqlExternalSorter.CanDiscard(failure)
                SELF:_file?:Dispose()
                SELF:_file := NULL
                RETURN FALSE
            END TRY
        ELSE
            RETURN FALSE
        ENDIF
        Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryBroadProbes)
        RETURN TRUE

    INTERNAL METHOD Collect(lo AS INT, hi AS INT, bitmap := NULL AS RecordBitmap) AS LOGIC
        IF !SELF:Prepare(hi - lo)
            RETURN FALSE
        ENDIF
        SELF:_position := -1
        SELF:_slot := 0
        SELF:_count := 0
        FOR VAR i := lo TO hi - 1
            VAR slot := SELF:_index:SlotAt(i)
            IF bitmap != NULL .AND. bitmap:GetMatchState(slot) != RecordBitmap.RecordMatchState.Match
                LOOP
            ENDIF
            IF SELF:_broad
                VAR number := (slot - 1) >> 5
                SELF:WriteWord(number, SELF:ReadWord(number) | (1 << ((slot - 1) & 31)))
            ELSE
                SELF:_slots:Add(slot)
            ENDIF
            SELF:_count++
        NEXT
        SELF:_slots:Sort()
        RETURN TRUE

    PUBLIC PROPERTY SELF[index AS INT] AS LONG
        GET
            IF index < 0 .OR. index >= SELF:_count
                THROW ArgumentOutOfRangeException{}
            ENDIF
            IF SELF:_broad
                IF index < SELF:_position
                    SELF:_position := -1
                    SELF:_slot := 0
                ENDIF
                DO WHILE SELF:_position < index
                    IF (SELF:_slot & 31) == 0
                        SELF:_word := SELF:ReadWord(SELF:_slot >> 5)
                        IF SELF:_word == 0
                            SELF:_slot += 32
                            LOOP
                        ENDIF
                    ENDIF
                    IF (SELF:_word & (1 << (SELF:_slot & 31))) != 0
                        SELF:_position++
                    ENDIF
                    SELF:_slot++
                ENDDO
            ELSE
                SELF:_slot := SELF:_slots[index]
            ENDIF
            RETURN SELF:_index:SourceRow(SELF:_slot)
        END GET
    END PROPERTY

    PUBLIC METHOD GetEnumerator() AS IEnumerator<LONG>
        FOR VAR i := 0 TO SELF:Count - 1
            YIELD RETURN SELF[i]
        NEXT
        YIELD BREAK

    METHOD IEnumerable.GetEnumerator() AS IEnumerator
        RETURN SELF:GetEnumerator()
END CLASS

END NAMESPACE
