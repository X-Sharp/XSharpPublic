//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

// Optional capability of a positioned source that provides final SQL order.
INTERNAL INTERFACE ISqlOrderedAccess
    METHOD Key() AS USUAL
    METHOD ProjectionValue(index AS INT) AS USUAL
    PROPERTY Sequence AS LONG GET
    PROPERTY ReverseTies AS LOGIC GET
    PROPERTY TemporaryOrder AS LOGIC GET
    METHOD Buffered(count AS INT, key AS USUAL) AS VOID
    METHOD Restore(readFailure AS Exception) AS VOID
END INTERFACE

// Every visited key consumes trial budget, even when the bitmap or WHERE rejects it.
INTERNAL STRUCTURE SqlOrderedProgress
    INTERNAL MaxRecords AS LONG
    INTERNAL Visited AS INT
    INTERNAL Buffered AS INT
    INTERNAL Cutoff AS USUAL

    INTERNAL PROPERTY AtCutoff AS LOGIC GET SELF:MaxRecords > 0 .AND. SELF:Buffered >= SELF:MaxRecords

    INTERNAL METHOD ShouldAbandon(visitLimit AS INT, probing AS LOGIC) AS LOGIC
        // Once TOP is full, always finish the cutoff group.
        IF SELF:Buffered >= SELF:MaxRecords
            RETURN FALSE
        ENDIF
        IF visitLimit > 0
            RETURN SELF:Visited >= visitLimit .OR. ;
                (SELF:Buffered == 0 .AND. SELF:Visited >= Math.Max(16, visitLimit >> 1))
        ENDIF
        // Without a bitmap require one match per pair after the first 64 visits.
        RETURN probing .AND. ((SELF:Visited >= 16 .AND. SELF:Buffered == 0) .OR. ;
            (SELF:Visited >= 64 .AND. SELF:Buffered < (SELF:Visited >> 1)))
END STRUCTURE

INTERNAL SEALED CLASS SqlSelectIndexRows IMPLEMENTS ISqlSelectRowSource, ISqlOrderedAccess
    PRIVATE _rdd AS IRdd
    PRIVATE _progress AS SqlOrderedProgress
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
    PRIVATE _reverseTies AS LOGIC

    PUBLIC PROPERTY ReverseTies AS LOGIC GET SELF:_reverseTies
    PUBLIC PROPERTY TemporaryOrder AS LOGIC GET SELF:_temporaryOrder != 0

    INTERNAL CONSTRUCTOR(rdd AS IRdd, maxRecords AS LONG, keyPosition AS INT, positions AS INT[], ;
        temporaryOrder AS LONG, descending AS LOGIC, requestedDescending AS LOGIC)
        SELF:_rdd := rdd
        SELF:_progress:MaxRecords := maxRecords
        SELF:_keyPosition := keyPosition
        SELF:_positions := positions
        SELF:_temporaryOrder := temporaryOrder
        SELF:_descending := descending
        SELF:_step := IIF(descending == requestedDescending, 1, -1)
        SELF:_reverseTies := IIF(temporaryOrder != 0, requestedDescending, SELF:_step < 0)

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
    PUBLIC PROPERTY Sequence AS LONG GET IIF(SELF:_temporaryOrder != 0, (LONG)SELF:_rdd:RecNo, SELF:_progress:Visited * SELF:_step)

    // Only accepted rows can set the cutoff. Streaming reports the peak slot count.
    PUBLIC METHOD Buffered(count AS INT, key AS USUAL) AS VOID
        SELF:_progress:Buffered := count
        IF count == SELF:_progress:MaxRecords
            SELF:_progress:Cutoff := key
        ENDIF
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_progress:Visited == 0 .AND. SELF:_temporaryOrder != 0
            SELF:_focus:Activate(SELF:_rdd, SELF:_temporaryOrder, FALSE)
        ENDIF
        DO WHILE TRUE
            IF SELF:_progress:ShouldAbandon(SELF:VisitLimit, SELF:Probe != NULL)
                SELF:Abandoned := TRUE
                RETURN FALSE
            ENDIF
            IF SELF:_progress:Visited == 0
                SqlIndexHelper.PositionIndex(SELF:_rdd, SELF:_step > 0, SELF:_descending, SELF:Bounds)
            ELSE
                SqlWorkarea.SkipChecked(SELF:_rdd, SELF:_step)
            ENDIF
            IF SELF:_rdd:EoF .OR. SELF:_rdd:BoF
                RETURN FALSE
            ENDIF
            SELF:_progress:Visited++
            SELF:_hasKey := FALSE
            // A nonmatching key can still end the cutoff tie group.
            IF SELF:_progress:AtCutoff .AND. ;
               !SqlKeySemantics.SameIndexGroup(SELF:_progress:Cutoff, SELF:Key())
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
        SqlOptimizationDiagnostics.RecordOrderedRows(SELF:_progress:Visited, SELF:Probe != NULL, SELF:_progress:MaxRecords > 0, SELF:_progress:Buffered)
        SELF:_focus:Restore(readFailure)
        RETURN
END CLASS

END NAMESPACE
