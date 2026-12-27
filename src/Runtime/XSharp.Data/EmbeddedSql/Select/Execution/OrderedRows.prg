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

INTERNAL SEALED CLASS SqlSelectIndexRows IMPLEMENTS ISqlSelectRowSource, ISqlOrderedAccess
    PRIVATE _rdd AS IRdd
    PRIVATE INITONLY _maxRecords AS LONG
    PRIVATE _buffered AS INT
    PRIVATE _cutoff AS USUAL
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

    PUBLIC PROPERTY ReverseTies AS LOGIC GET SELF:_reverseTies
    PUBLIC PROPERTY TemporaryOrder AS LOGIC GET SELF:_temporaryOrder != 0

    INTERNAL CONSTRUCTOR(rdd AS IRdd, maxRecords AS LONG, keyPosition AS INT, positions AS INT[], ;
        temporaryOrder AS LONG, descending AS LOGIC, requestedDescending AS LOGIC)
        SELF:_rdd := rdd
        SELF:_maxRecords := maxRecords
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
    PUBLIC PROPERTY Sequence AS LONG GET IIF(SELF:_temporaryOrder != 0, (LONG)SELF:_rdd:RecNo, SELF:_visited * SELF:_step)

    // Only accepted rows can set the cutoff. Streaming reports the peak slot count.
    PUBLIC METHOD Buffered(count AS INT, key AS USUAL) AS VOID
        SELF:_buffered := count
        IF count == SELF:_maxRecords
            SELF:_cutoff := key
        ENDIF
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_visited == 0 .AND. SELF:_temporaryOrder != 0
            SELF:_focus:Activate(SELF:_rdd, SELF:_temporaryOrder, FALSE)
        ENDIF
        DO WHILE TRUE
            // Always finish the cutoff group. Give up early if the first half of a trial misses entirely.
            IF SELF:VisitLimit > 0
                IF SELF:_buffered < SELF:_maxRecords .AND. (SELF:_visited >= SELF:VisitLimit .OR. ;
                   (SELF:_buffered == 0 .AND. SELF:_visited >= Math.Max(16, SELF:VisitLimit >> 1)))
                    SELF:Abandoned := TRUE
                    RETURN FALSE
                ENDIF
            ELSEIF SELF:Probe != NULL
                // Without a bitmap require one match per pair after the first 64 visits.
                IF SELF:_buffered < SELF:_maxRecords .AND. ((SELF:_visited >= 16 .AND. SELF:_buffered == 0) .OR. ;
                   (SELF:_visited >= 64 .AND. SELF:_buffered < (SELF:_visited >> 1)))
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
            IF SELF:_maxRecords > 0 .AND. SELF:_buffered >= SELF:_maxRecords .AND. ;
               !SqlKeySemantics.SameIndexGroup(SELF:_cutoff, SELF:Key())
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
        SqlOptimizationDiagnostics.RecordOrderedRows(SELF:_visited, SELF:Probe != NULL, SELF:_maxRecords > 0, SELF:_buffered)
        SELF:_focus:Restore(readFailure)
        RETURN
END CLASS

END NAMESPACE
