//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System

BEGIN NAMESPACE XSharp.Data

PUBLIC CLASS RecordBitmap
    PUBLIC ENUM RecordMatchState
        MEMBER NoMatch := 0  // Record does not match the condition
        MEMBER Match := 1    // Record matches the condition
    END ENUM

    PRIVATE CONST ALLOC_WORDS := 128 AS INT // 4096 records per block

    PRIVATE _words AS DWORD[]
    PRIVATE _length AS LONG

    // Keep every bit beyond Length clear, including the unused bits in the last word.
    PRIVATE PROPERTY WordCount AS INT GET ((SELF:_length - 1) >> 5) + 1
    // Invert the bits above the last record. A full word needs no shift by 32.
    PRIVATE PROPERTY LastMask AS DWORD GET (DWORD)~(0xFFFFFFFEu << ((SELF:_length - 1) & 31))

    PUBLIC PROPERTY Items[recNo AS LONG] AS RecordMatchState GET SELF:GetMatchState(recNo) SET SELF:SetMatchState(recNo, VALUE)
    PUBLIC PROPERTY Length AS LONG GET SELF:_length SET SELF:SetLength(VALUE)

    PUBLIC CONSTRUCTOR()
        SELF:_words := System.Array.Empty<DWORD>()

    PUBLIC CONSTRUCTOR(o AS RecordBitmap)
        SELF:_words := (DWORD[])o:_words:Clone()
        SELF:_length := o:_length

    PUBLIC METHOD GetMatchState(recNo AS LONG) AS RecordMatchState
        IF recNo < 1 .OR. recNo > SELF:_length
            RETURN RecordMatchState.NoMatch
        ENDIF
        VAR idx := recNo - 1
        RETURN IIF((SELF:_words[(idx >> 5) + 1] & (1u << (idx & 31))) != 0, RecordMatchState.Match, RecordMatchState.NoMatch)

    PUBLIC METHOD SetMatchState(recNo AS LONG, state AS RecordMatchState) AS VOID
        IF recNo < 1
            RETURN
        ENDIF
        VAR idx := recNo - 1
        VAR slot := (idx >> 5) + 1
        IF recNo > SELF:_length
            IF slot > SELF:_words:Length
                System.Array.Resize(REF SELF:_words, (slot + ALLOC_WORDS - 1) & ~(ALLOC_WORDS - 1))
            ENDIF
            SELF:_length := recNo
        ENDIF
        VAR mask := (DWORD)(1u << (idx & 31))
        IF state == RecordMatchState.Match
            SELF:_words[slot] |= mask
        ELSE
            SELF:_words[slot] &= ~mask
        ENDIF
        RETURN

    PUBLIC METHOD SetLength(length AS LONG) AS VOID
        SELF:_length := Math.Max(0, length)
        System.Array.Resize(REF SELF:_words, SELF:WordCount)
        SELF:MaskTail()
        RETURN

    PRIVATE METHOD MaskTail() AS VOID
        IF (SELF:_length & 31) != 0
            SELF:_words[SELF:WordCount] &= SELF:LastMask
        ENDIF
        RETURN

    PUBLIC METHOD Clear() AS VOID
        System.Array.Clear(SELF:_words, 0, SELF:WordCount)
        RETURN

    PUBLIC METHOD Fill() AS VOID
        FOR VAR i := 1 TO SELF:WordCount
            SELF:_words[i] := UInt32.MaxValue
        NEXT
        SELF:MaskTail()
        RETURN

    PUBLIC METHOD And(o AS RecordBitmap) AS VOID
        SELF:AlignAndApply(o, TRUE)
        RETURN

    PUBLIC METHOD Or(o AS RecordBitmap) AS VOID
        SELF:AlignAndApply(o, FALSE)
        RETURN

    PRIVATE METHOD AlignAndApply(o AS RecordBitmap, isAnd AS LOGIC) AS VOID
        IF o == NULL
            RETURN
        ENDIF
        IF o:_length > SELF:_length
            SELF:SetLength(o:_length)
        ENDIF
        VAR count := o:WordCount
        IF isAnd
            FOR VAR i := 1 TO count
                SELF:_words[i] &= o:_words[i]
            NEXT
            IF count < SELF:WordCount
                System.Array.Clear(SELF:_words, count, SELF:WordCount - count)
            ENDIF
        ELSE
            FOR VAR i := 1 TO count
                SELF:_words[i] |= o:_words[i]
            NEXT
        ENDIF
        RETURN

    // Both operands cover the same physical records and have clear tail bits.
    INTERNAL METHOD Xor(other AS RecordBitmap) AS VOID
        FOR VAR i := 1 TO SELF:WordCount
            SELF:_words[i] ~= other:_words[i]
        NEXT
        RETURN

    PUBLIC METHOD Not() AS VOID
        FOR VAR i := 1 TO SELF:WordCount
            SELF:_words[i] := ~SELF:_words[i]
        NEXT
        SELF:MaskTail()
        RETURN

    PUBLIC METHOD Clone() AS RecordBitmap
        RETURN RecordBitmap{SELF}

    PUBLIC METHOD NextMatch(startRecNo AS LONG) AS LONG
        IF SELF:GetMatchState(startRecNo) == RecordMatchState.Match
            RETURN startRecNo
        ENDIF
        RETURN SELF:FindNextMatch(startRecNo)

    PRIVATE METHOD FindNextMatch(startRecNo AS LONG) AS LONG
        VAR idx := Math.Max(0, startRecNo)
        IF idx >= SELF:_length
            RETURN 0
        ENDIF
        VAR slot := (idx >> 5) + 1
        VAR bits := SELF:_words[slot] & (UInt32.MaxValue << (idx & 31))
        DO WHILE bits == 0
            IF slot == SELF:WordCount
                RETURN 0
            ENDIF
            slot++
            bits := SELF:_words[slot]
        ENDDO
#ifdef NET8_0_OR_GREATER
        VAR offset := System.Numerics.BitOperations.TrailingZeroCount(bits)
#else
        // Subtracting one sets exactly the bits below the lowest set bit.
        VAR offset := PopCount((bits - 1u) & ~bits)
#endif
        RETURN ((slot - 1) << 5) + offset + 1

    INTERNAL METHOD LastMatch() AS LONG
        FOR VAR slot := SELF:WordCount DOWNTO 1
            VAR bits := SELF:_words[slot]
            IF bits != 0
                VAR rec := (slot - 1) << 5
                DO WHILE bits != 0
                    rec++
                    bits := bits >> 1
                ENDDO
                RETURN rec
            ENDIF
        NEXT
        RETURN 0

    PUBLIC METHOD IsAllMatch() AS LOGIC
        VAR count := SELF:WordCount
        FOR VAR i := 1 TO count - 1
            IF SELF:_words[i] != UInt32.MaxValue
                RETURN FALSE
            ENDIF
        NEXT
        RETURN count == 0 .OR. SELF:_words[count] == SELF:LastMask

    PUBLIC METHOD CountMatches() AS LONG
        VAR count := 0
        FOR VAR i := 1 TO SELF:WordCount
            count += PopCount(SELF:_words[i])
        NEXT
        RETURN count

    PRIVATE STATIC METHOD PopCount(bits AS DWORD) AS INT
#ifdef NET8_0_OR_GREATER
        RETURN System.Numerics.BitOperations.PopCount(bits)
#else
        // Sum adjacent pairs, then nibbles, bytes and half words.
        bits -= (bits >> 1) & 0x55555555u
        bits := (bits & 0x33333333u) + ((bits >> 2) & 0x33333333u)
        bits := (bits + (bits >> 4)) & 0x0F0F0F0Fu
        bits += bits >> 8
        bits += bits >> 16
        RETURN (INT)(bits & 63u)
#endif

END CLASS

END NAMESPACE // XSharp.Data
