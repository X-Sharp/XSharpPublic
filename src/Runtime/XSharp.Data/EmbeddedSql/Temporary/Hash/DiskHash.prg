//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections
USING System.Collections.Generic
USING System.IO
USING System.Linq

BEGIN NAMESPACE XSharp.Data.Sql

// Each directory page holds 256 collision chains. Split a long chain once
// by the next eight hash bits. Even identical hashes require just one key
// and one link in memory during the search.
INTERNAL SEALED CLASS SqlDiskHash
    INTERNAL INITONLY File AS SqlSpillFile
    PRIVATE INITONLY _comparer AS SqlEqualityKeyComparer
    PRIVATE CONST PageBytes := 2048 AS INT

    INTERNAL CONSTRUCTOR(storage AS SqlTemporaryResource, comparer AS SqlEqualityKeyComparer)
        SELF:File := SqlSpillFile{storage}
        SELF:_comparer := comparer
        TRY
            SELF:File:Allocate(PageBytes)
        CATCH
            SELF:File:Dispose()
            THROW
        END TRY
        RETURN

    // Only traverse directory entries and key chains. A consumer can retain each key
    // and probe another bucket between reads without disturbing this traversal.
    INTERNAL METHOD Keys(page := 1L AS INT64) AS IEnumerable<USUAL[]>
        FOR VAR slot := page TO page + PageBytes - 8 STEP 8
            VAR link := SELF:File:Reader(slot, 8):ReadInt64()
            IF link < 0
                FOREACH VAR key IN SELF:Keys(-link)
                    YIELD RETURN key
                NEXT
            ELSE
                DO WHILE link > 0
                    VAR input := SELF:File:Reader(link, 12)
                    VAR offset := link
                    link := input:ReadInt64()
                    input:ReadInt32()
                    VAR values := SqlTemporaryRecordCodec.ReadRow(input)
                    SqlOptimizationDiagnostics.RecordRead(input:BaseStream:Position - offset - 12)
                    YIELD RETURN values
                ENDDO
            ENDIF
        NEXT
        YIELD BREAK

    PRIVATE METHOD Head(hash AS INT, link OUT INT64) AS INT64
        VAR slot := (INT64)1 + ((hash >> 3) & 255) * 8
        link := SELF:File:Reader(slot, 8):ReadInt64()
        IF link < 0
            slot := -link + ((hash >> 11) & 255) * 8
            link := SELF:File:Reader(slot, 8):ReadInt64()
        ENDIF
        RETURN slot

    PRIVATE METHOD Split(slot AS INT64, link AS INT64) AS VOID
        VAR page := SELF:File:Allocate(PageBytes)
        DO WHILE link != 0
            VAR input := SELF:File:Reader(link, 12)
            VAR following := input:ReadInt64()
            VAR dest := page + ((input:ReadInt32() >> 11) & 255) * 8
            VAR previous := SELF:File:Reader(dest, 8):ReadInt64()
            SELF:File:Writer(link, 8):Write(previous)
            SELF:File:Writer(dest, 8):Write(link)
            link := following
        ENDDO
        SELF:File:Writer(slot, 8):Write(-page)
        RETURN

    INTERNAL METHOD Find(key AS USUAL[], hash AS INT, create AS LOGIC, added OUT LOGIC) AS SqlHashEntry
        added := FALSE
        VAR slot := SELF:Head(hash, OUT VAR head)
        VAR link := head
        VAR depth := 0
        LOCAL scratch := NULL AS USUAL[]
        DO WHILE link != 0
            VAR input := SELF:File:Reader(link, 12)
            VAR following := input:ReadInt64()
            IF input:ReadInt32() == hash
                scratch ??= USUAL[]{key:Length}
                SqlTemporaryRecordCodec.Read(input, scratch)
                SqlOptimizationDiagnostics.RecordRead(input:BaseStream:Position - link - 12)
                IF SELF:_comparer:Equals(key, scratch)
                    SqlOptimizationDiagnostics.RecordRead(24)
                    VAR entry := SqlDiskHashEntry{SELF:File, input:BaseStream:Position}
                    entry:First := input:ReadInt32()
                    entry:Matches := input:ReadInt32()
                    entry:NextRow := input:ReadInt64()
                    entry:Tail := input:ReadInt64()
                    RETURN entry
                ENDIF
            ENDIF
            link := following
            depth++
        ENDDO
        IF !create
            RETURN NULL
        ENDIF
        IF depth >= 16 .AND. slot <= PageBytes
            SELF:Split(slot, head)
            slot := SELF:Head(hash, OUT head)
        ENDIF
        VAR bytes := 36L + SqlTemporaryRecordCodec.Size(key)
        VAR offset := SELF:File:Allocate(bytes)
        VAR output := SELF:File:Writer(offset, bytes)
        output:Write(head)
        output:Write(hash)
        SqlTemporaryRecordCodec.Write(output, key, key:Length)
        SELF:File:Writer(slot, 8):Write(offset)
        added := TRUE
        RETURN SqlDiskHashEntry{SELF:File, offset + bytes - 24}
END CLASS

// The first row is inline. Additional rows form a forward chain with a tail
// pointer, so a hot key needs neither a growing buffer nor a rescan on append.
INTERNAL SEALED CLASS SqlDiskHashEntry INHERIT SqlHashEntry IMPLEMENTS IReadOnlyList<LONG>
    PRIVATE INITONLY _file AS SqlSpillFile
    PRIVATE INITONLY _offset AS INT64
    INTERNAL NextRow AS INT64
    INTERNAL Tail AS INT64
    PRIVATE _position AS INT
    PRIVATE _link AS INT64
    PRIVATE _row AS LONG

    INTERNAL CONSTRUCTOR(file AS SqlSpillFile, offset AS INT64)
        SELF:_file := file
        SELF:_offset := offset
        RETURN

    INTERNAL METHOD Store() AS VOID
        VAR output := SELF:_file:Writer(SELF:_offset, 24)
        output:Write(SELF:First)
        output:Write(SELF:Matches)
        output:Write(SELF:NextRow)
        output:Write(SELF:Tail)
        RETURN

    INTERNAL OVERRIDE METHOD GetRows(single AS List<LONG>) AS IReadOnlyList<LONG>
        SqlTemporaryStorage.Fault?:Invoke("hash-probe")
        SELF:_position := 0
        RETURN SELF

    INTERNAL OVERRIDE METHOD Append(row AS LONG, countOnly AS LOGIC) AS VOID
        TRY
            SELF:AppendRow(row, countOnly)
        CATCH failure AS Exception WHEN failure IS IOException .OR. failure IS UnauthorizedAccessException
            THROW SqlSpillException{"SQL hash append failed", failure}
        END TRY
        RETURN

    PRIVATE METHOD AppendRow(row AS LONG, countOnly AS LOGIC) AS VOID
        IF SELF:Matches > 0 .AND. !countOnly
            VAR offset := SELF:_file:Allocate(12)
            SELF:_file:Writer(offset, 4):Write(row)
            IF SELF:Tail == 0
                SELF:NextRow := offset
            ELSE
                SELF:_file:Writer(SELF:Tail + 4, 8):Write(offset)
            ENDIF
            SELF:Tail := offset
        ENDIF
        SELF:Add(row)
        SELF:Store()
        RETURN

    PUBLIC PROPERTY Count AS INT GET SELF:Matches
    PUBLIC PROPERTY SELF[index AS INT] AS LONG
        GET
            IF index < 0 .OR. index >= SELF:Matches
                THROW ArgumentOutOfRangeException{}
            ENDIF
            IF index == 0
                RETURN SELF:First
            ENDIF
            IF SELF:_position == 0 .OR. index < SELF:_position
                SELF:_position := 0
                SELF:_link := SELF:NextRow
            ENDIF
            DO WHILE SELF:_position < index
                VAR input := SELF:_file:Reader(SELF:_link, 12)
                SELF:_row := input:ReadInt32()
                SELF:_link := input:ReadInt64()
                SELF:_position++
            ENDDO
            RETURN SELF:_row
        END GET
    END PROPERTY

    PUBLIC METHOD GetEnumerator() AS IEnumerator<LONG>
        RETURN Enumerable.Range(0, SELF:Count):Select({ i => SELF[i] }):GetEnumerator()

    METHOD IEnumerable.GetEnumerator() AS IEnumerator
        RETURN SELF:GetEnumerator()
END CLASS
END NAMESPACE
