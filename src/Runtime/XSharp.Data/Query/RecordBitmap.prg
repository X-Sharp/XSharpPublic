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

    PUBLIC PROPERTY Items[recNo AS LONG] AS RecordMatchState GET SELF:GetMatchState(recNo) SET SELF:SetMatchState(recNo, VALUE)
    PUBLIC PROPERTY Length AS LONG GET _bits:Length SET SELF:SetLength(VALUE)

    PUBLIC CONSTRUCTOR()
        SELF:_bits := BitArray{0}

    PUBLIC CONSTRUCTOR(o AS RecordBitmap)
        SELF:_bits := BitArray{o:_bits}
        SELF:Length := o:Length

    PUBLIC METHOD GetMatchState(recNo AS LONG) AS RecordMatchState
        IF recNo < 1 .OR. recNo > Length
            RETURN RecordMatchState.NoMatch
        END IF
        RETURN IIF(_bits[recNo-1], RecordMatchState.Match, RecordMatchState.NoMatch)

    PUBLIC METHOD SetMatchState(recNo AS LONG, state AS RecordMatchState) AS VOID
        IF recNo < 1
            RETURN
        END IF
        IF recNo > Length
            Length := (recNo + ALLOC_QUANTUM - 1) & ~(ALLOC_QUANTUM - 1)
        END IF
        _bits[recNo-1] := (state == RecordMatchState.Match)
        RETURN

    PUBLIC METHOD SetLength(length AS LONG) AS VOID
        _bits:Length := length
        RETURN

    PUBLIC METHOD Clear() AS VOID
        _bits:SetAll(FALSE)
        RETURN

    PUBLIC METHOD Fill() AS VOID
        _bits:SetAll(TRUE)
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

        // BitArray.And/Or mutate only SELF:_bits, so avoid cloning o:_bits in
        // the common case where both bitmaps already share the same length.
        LOCAL otherBits := o:_bits AS BitArray
        IF _bits:Length != otherBits:Length
            LOCAL maxLength := Math.Max(_bits:Length, otherBits:Length) AS LONG
            IF _bits:Length < maxLength
                _bits:Length := maxLength
            ENDIF
            IF otherBits:Length < maxLength
                otherBits := BitArray{otherBits}
                otherBits:Length := maxLength
            ENDIF
        ENDIF

        IF isAnd
            _bits:And(otherBits)
        ELSE
            _bits:Or(otherBits)
        ENDIF
        RETURN
    END METHOD

    PUBLIC METHOD Not() AS VOID
        // Perform the NOT operation (modifies this instance's bits in place)
        _bits:Not()
    END METHOD

PUBLIC METHOD Clone() AS RecordBitmap
        RETURN RecordBitmap{SELF}
    END METHOD

    PUBLIC METHOD IsAllMatch() AS LOGIC
        LOCAL allSet := TRUE AS LOGIC
        FOR LOCAL i := 0 AS LONG TO _bits:Length - 1
            IF !_bits[i]
                allSet := FALSE
                EXIT
            ENDIF
        NEXT
        RETURN allSet

    PUBLIC METHOD CountMatches() AS LONG
        LOCAL count := 0 AS LONG
        FOR LOCAL i := 0 AS LONG TO _bits:Length - 1
            IF _bits[i]
                count++
            ENDIF
        NEXT
        RETURN count

END CLASS

END NAMESPACE // XSharp.Data
