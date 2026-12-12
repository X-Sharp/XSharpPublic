//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections
USING System.Collections.Generic
USING System.Text

BEGIN NAMESPACE XSharp.Data

PUBLIC CLASS RecordBitmap
    PUBLIC ENUM RecordMatchState
        MEMBER NoMatch := 0  // Record does not match the condition
        MEMBER Match := 1    // Record matches the condition
    END ENUM

    PRIVATE CONST ALLOC_QUANTUM := 4096 AS LONG

    PRIVATE _bits AS BitArray
    PRIVATE _length AS LONG

    PUBLIC PROPERTY Items[recNo AS LONG] AS RecordMatchState GET SELF:GetMatchState(recNo) SET SELF:SetMatchState(recNo, VALUE)
    PUBLIC PROPERTY Length AS LONG GET SELF:_length SET SELF:SetLength(VALUE)

    PUBLIC CONSTRUCTOR()
        SELF:_bits := BitArray{0}
        SELF:_length := 0

    PUBLIC CONSTRUCTOR(o AS RecordBitmap)
        SELF:_bits := BitArray{o:_bits}
        SELF:_length := o:_length

    PUBLIC METHOD GetMatchState(recNo AS LONG) AS RecordMatchState
        IF recNo < 1 .OR. recNo > SELF:_length
            RETURN RecordMatchState.NoMatch
        END IF
        RETURN IIF(_bits[recNo-1], RecordMatchState.Match, RecordMatchState.NoMatch)

    PUBLIC METHOD SetMatchState(recNo AS LONG, state AS RecordMatchState) AS VOID
        IF recNo < 1
            RETURN
        END IF
        IF recNo > SELF:_length
            SELF:_length := recNo
        ENDIF
        IF recNo > _bits:Length
            _bits:Length := (recNo + ALLOC_QUANTUM - 1) & ~(ALLOC_QUANTUM - 1)
        END IF
        _bits[recNo-1] := (state == RecordMatchState.Match)
        RETURN

    PUBLIC METHOD SetLength(length AS LONG) AS VOID
        IF length < 0
            length := 0
        ENDIF
        SELF:_length := length
        _bits:Length := length
        RETURN

    PUBLIC METHOD Clear() AS VOID
        _bits:SetAll(FALSE)
        RETURN

    PUBLIC METHOD Fill() AS VOID
        _bits:SetAll(TRUE)
        IF _bits:Length > SELF:_length
            FOR LOCAL i := SELF:_length AS LONG TO _bits:Length - 1
                _bits[i] := FALSE
            NEXT
        ENDIF
        RETURN

    PUBLIC METHOD And(o AS RecordBitmap) AS VOID
        SELF:AlignAndApply(o, TRUE)
    END METHOD

    PUBLIC METHOD Or(o AS RecordBitmap) AS VOID
        SELF:AlignAndApply(o, FALSE)
    END METHOD

    PRIVATE METHOD AlignAndApply(o AS RecordBitmap, isAnd AS LOGIC) AS VOID
        IF o == NULL
            RETURN
        ENDIF

        LOCAL maxLogical := Math.Max(SELF:_length, o:_length) AS LONG
        SELF:_length := maxLogical

        // BitArray.And/Or mutate only SELF:_bits, so avoid cloning o:_bits in
        // the common case where both backing arrays already share the same length.
        LOCAL otherBits := o:_bits AS BitArray
        IF _bits:Length != otherBits:Length
            LOCAL maxBacking := Math.Max(_bits:Length, otherBits:Length) AS LONG
            IF _bits:Length < maxBacking
                _bits:Length := maxBacking
            ENDIF
            IF otherBits:Length < maxBacking
                otherBits := BitArray{otherBits}
                otherBits:Length := maxBacking
            ENDIF
        ENDIF

        IF isAnd
            _bits:And(otherBits)
        ELSE
            _bits:Or(otherBits)
        ENDIF
        IF _bits:Length > SELF:_length
            FOR LOCAL i := SELF:_length AS LONG TO _bits:Length - 1
                _bits[i] := FALSE
            NEXT
        ENDIF
        RETURN
    END METHOD

    PUBLIC METHOD Not() AS VOID
        // Perform the NOT operation over logical length only so capacity padding
        // bits beyond _length never become phantom matches.
        _bits:Not()
        IF _bits:Length > SELF:_length
            FOR LOCAL i := SELF:_length AS LONG TO _bits:Length - 1
                _bits[i] := FALSE
            NEXT
        ENDIF
    END METHOD

    PUBLIC METHOD Clone() AS RecordBitmap
        RETURN RecordBitmap{SELF}
    END METHOD

    PUBLIC METHOD NextMatch(startRecNo AS LONG) AS LONG
        LOCAL idx := Math.Max(1, startRecNo) - 1 AS LONG
        DO WHILE idx < SELF:_length
            IF _bits[idx]
                RETURN idx + 1
            ENDIF
            idx++
        ENDDO
        RETURN 0

    PUBLIC METHOD IsAllMatch() AS LOGIC
        FOR LOCAL i := 0 AS LONG TO SELF:_length - 1
            IF !_bits[i]
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PUBLIC METHOD CountMatches() AS LONG
        LOCAL count := 0 AS LONG
        FOR LOCAL i := 0 AS LONG TO SELF:_length - 1
            IF _bits[i]
                count++
            ENDIF
        NEXT
        RETURN count

END CLASS

END NAMESPACE // XSharp.Data
