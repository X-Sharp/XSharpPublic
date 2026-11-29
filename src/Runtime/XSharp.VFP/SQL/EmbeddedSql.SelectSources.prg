//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING XSharp.Internal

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

INTERNAL CLASS SqlHashJoinCursor
    PRIVATE _outerTable AS STRING
    PRIVATE _outerKeyCodeBlocks AS IList<CODEBLOCK>
    PRIVATE _keyBuckets AS Dictionary<USUAL[],List<LONG>>
    PRIVATE _currentBucket AS List<LONG>
    PRIVATE _bucketIndex AS INT
    PRIVATE _currentOuterRecNo AS LONG
    PRIVATE _started AS LOGIC

    INTERNAL CONSTRUCTOR(outerTable AS STRING, outerKeyCodeBlocks AS IList<CODEBLOCK>, ;
        keyBuckets AS Dictionary<USUAL[],List<LONG>>)
        SELF:_outerTable := outerTable
        SELF:_outerKeyCodeBlocks := outerKeyCodeBlocks
        SELF:_keyBuckets := keyBuckets
        SELF:_currentBucket := NULL
        SELF:_bucketIndex := 0
        SELF:_currentOuterRecNo := 0
        SELF:_started := FALSE
        RETURN

    INTERNAL METHOD MoveNext(outerRecNo OUT LONG, innerRecNo OUT LONG) AS LOGIC
        outerRecNo := 0
        innerRecNo := 0
        DO WHILE TRUE
            IF SELF:_currentBucket != NULL .AND. SELF:_bucketIndex < SELF:_currentBucket:Count
                outerRecNo := SELF:_currentOuterRecNo
                innerRecNo := SELF:_currentBucket[SELF:_bucketIndex]
                SELF:_bucketIndex++
                RETURN TRUE
            ENDIF

            IF SELF:_started
                (SELF:_outerTable)->DbSkip(1)
            ELSE
                (SELF:_outerTable)->DbGoTop()
                SELF:_started := TRUE
            ENDIF
            IF (SELF:_outerTable)->Eof()
                RETURN FALSE
            ENDIF

            SELF:_currentOuterRecNo := (LONG)(SELF:_outerTable)->RecNo()
            VAR keyValue := USUAL[]{SELF:_outerKeyCodeBlocks:Count}
            SELF:_currentBucket := NULL
            SELF:_bucketIndex := 0
            LOCAL hasNullKey := FALSE AS LOGIC
            FOR LOCAL keyIndex := 1 AS INT TO SELF:_outerKeyCodeBlocks:Count
                keyValue[keyIndex] := (USUAL)SELF:_outerKeyCodeBlocks[keyIndex-1]:Eval()
                IF keyValue[keyIndex]:IsNull
                    hasNullKey := TRUE
                    EXIT
                ENDIF
            NEXT
            IF !hasNullKey
                SELF:_keyBuckets:TryGetValue(keyValue, OUT SELF:_currentBucket)
            ENDIF
        ENDDO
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

INTERNAL CLASS SqlSelectSourceSet
    INTERNAL TableNames AS ARRAY
    PRIVATE _originalAreas AS ARRAY

    INTERNAL CONSTRUCTOR(tableNames AS ARRAY, originalAreas AS ARRAY)
        SELF:TableNames := tableNames
        SELF:_originalAreas := originalAreas
        RETURN

    // This method is deliberately called only after successful execution.
    // SELECT currently keeps newly opened sources open when execution fails.
    INTERNAL METHOD CloseNewlyOpenedSources() AS VOID
        FOR LOCAL i := 1 AS DWORD TO ALen(SELF:TableNames)
            IF !SELF:_originalAreas[i]
                (SELF:TableNames[i])->DbCloseArea()
            ENDIF
        NEXT
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD PrepareSelectSources(tableList AS IList<STRING>) AS SqlSelectSourceSet
        LOCAL tableNames AS ARRAY
        LOCAL originalAreas AS ARRAY
        tableNames := {}
        originalAreas := {}

        FOREACH VAR tableName IN tableList
            // Selecting an already open source is observable. Keep the same
            // source order and selection side effects as the original loop.
            LOCAL wasAlreadyOpen := DbSelectArea(tableName) AS LOGIC
            AAdd(originalAreas, wasAlreadyOpen)

            IF !wasAlreadyOpen .AND. !OpenArea(tableName)
                THROW Error{"Could not open table: " + tableName}
            ENDIF

            AAdd(tableNames, tableName)
        NEXT

        RETURN SqlSelectSourceSet{tableNames, originalAreas}
END CLASS

END NAMESPACE
