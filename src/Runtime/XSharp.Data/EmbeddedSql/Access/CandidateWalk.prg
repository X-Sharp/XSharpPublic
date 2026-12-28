//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

// The caller owns the work area, predicate and final position.
INTERNAL STRUCTURE SqlCandidateWalk
    PRIVATE _rdd AS IRdd
    PRIVATE _rows AS IReadOnlyList<LONG>
    PRIVATE _bitmap AS RecordBitmap
    PRIVATE _direct AS LOGIC
    PRIVATE _deleted AS LOGIC
    PRIVATE _position AS INT

    INTERNAL CONSTRUCTOR(rdd AS IRdd, rows AS IReadOnlyList<LONG>, bitmap AS RecordBitmap, direct AS LOGIC, deleted AS LOGIC)
        SELF:_rdd := rdd
        SELF:_rows := rows
        SELF:_bitmap := bitmap
        SELF:_direct := direct
        SELF:_deleted := deleted
        SELF:_position := 0

    INTERNAL METHOD MoveNext() AS LOGIC
        VAR rdd := SELF:_rdd
        VAR bitmap := SELF:_bitmap
        IF SELF:_rows != NULL
            DO WHILE SELF:_position < SELF:_rows:Count
                VAR rec := SELF:_rows[SELF:_position]
                SELF:_position++
                // Sibling probes can have different residual restrictions.
                IF (bitmap == NULL .OR. bitmap:GetMatchState(rec) == RecordBitmap.RecordMatchState.Match) .AND. ;
                   SqlWorkarea.PositionVisibleRecord(rdd, rec, SELF:_deleted)
                    RETURN TRUE
                ENDIF
            ENDDO
        ELSEIF SELF:_direct
            DO WHILE TRUE
                SELF:_position := bitmap:NextMatch(SELF:_position + 1)
                IF SELF:_position <= 0
                    RETURN FALSE
                ENDIF
                IF SqlWorkarea.PositionVisibleRecord(rdd, SELF:_position, SELF:_deleted)
                    RETURN TRUE
                ENDIF
            ENDDO
        ELSE
            IF SELF:_position == 0
                SqlWorkarea.GoTopChecked(rdd)
                SELF:_position := 1
            ELSE
                SqlWorkarea.SkipChecked(rdd, 1)
            ENDIF
            DO WHILE !rdd:EoF
                IF bitmap == NULL .OR. bitmap:GetMatchState((LONG)rdd:RecNo) == RecordBitmap.RecordMatchState.Match
                    RETURN TRUE
                ENDIF
                SqlWorkarea.SkipChecked(rdd, 1)
            ENDDO
        ENDIF
        RETURN FALSE
END STRUCTURE

END NAMESPACE
