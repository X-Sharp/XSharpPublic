//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Threading

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED CLASS SqlMemorySortedIndex INHERIT SqlSortedIndex IMPLEMENTS IComparer<INT>
    PRIVATE Order AS INT[]
    PRIVATE _values AS USUAL[][]

    INTERNAL CONSTRUCTOR(rules AS SqlSortKeys, count AS INT)
        SUPER(rules, count)
        SELF:Order := INT[]{count}
        SELF:_values := USUAL[][]{rules:Width}
        FOR VAR i := 1 TO rules:Width
            SELF:_values[i] := USUAL[]{count}
        NEXT
        RETURN

    INTERNAL OVERRIDE METHOD SlotAt(ordinal AS INT) AS INT
        RETURN SELF:Order[ordinal]

    PRIVATE METHOD TakeKeys(ordinal AS INT, keys AS USUAL[]) AS INT
        VAR slot := SELF:Order[ordinal]
        FOR VAR i := 1 TO keys:Length
            keys[i] := SELF:_values[i][slot]
            SELF:_values[i][slot] := NIL
        NEXT
        RETURN slot

    // Only measure serialized bytes for runs that actually leave memory.
    PRIVATE METHOD RunBytes(used AS INT) AS INT64
        LOCAL bytes := 4L * used AS INT64
        FOREACH VAR column IN SELF:_values
            bytes += SqlTemporaryRecordCodec.Size(column, used) - 4
        NEXT
        RETURN bytes

    INTERNAL METHOD Build(evaluate AS Func<INT, USUAL[], INT64>, total AS INT, ;
        budget AS INT64, sorter AS SqlExternalSorter) AS SqlSortedIndex
        VAR row := USUAL[]{SELF:Rules:Width}
        LOCAL take := NULL AS Func<INT, USUAL[], INT>
        IF sorter != NULL
            take := { n, keys => SELF:TakeKeys(n, keys) }
        ENDIF
        VAR used := 0
        LOCAL largest := 0 AS INT64
        VAR fixedBytes := SELF:Bytes
        FOR VAR slot := 1 TO total
            VAR extra := evaluate(slot, row)
            IF extra < 0
                RETURN NULL
            ENDIF
            IF used == SELF:Count .OR. SELF:Bytes + extra > budget
                IF sorter == NULL .OR. used == 0 .OR. fixedBytes + extra > budget
                    RETURN NULL
                ENDIF
                System.Array.Sort<INT>(SELF:Order, 0, used, SELF)
                IF !sorter:AddRun(take, used, slot - used - 1, SELF:RunBytes(used), largest)
                    RETURN NULL
                ENDIF
                used := 0
                SELF:Resource:Resize(fixedBytes + sorter:Workspace)
                SELF:Bytes := fixedBytes
            ENDIF
            IF extra > 0 .AND. !SELF:Resource:Reserve(extra)
                RETURN NULL
            ENDIF
            used++
            SELF:Order[used] := used
            FOR VAR i := 1 TO SELF:Rules:Width
                SELF:_values[i][used] := row[i]
            NEXT
            SELF:Bytes += extra
            IF sorter != NULL
                largest := Math.Max(largest, 64 + 40 * SELF:Rules:Width + extra)
            ENDIF
        NEXT
        System.Array.Sort<INT>(SELF:Order, 0, used, SELF)
        IF used == total
            RETURN SELF
        ENDIF
        IF !sorter:AddRun(take, used, total - used, SELF:RunBytes(used), largest)
            RETURN NULL
        ENDIF
        VAR disk := SqlDiskSortedIndex{SELF:Rules, total}
        IF !SELF:Resource:Resize(budget + sorter:Workspace) .OR. !disk:TryMaterialize(SELF:Resource, sorter, largest, budget - fixedBytes)
            RETURN NULL
        ENDIF
        Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskBuilds)
        RETURN disk

    PUBLIC METHOD Compare(a AS INT, b AS INT) AS INT
        VAR difference := SELF:CompareKeys(a, b)
        RETURN IIF(difference != 0, difference, a:CompareTo(b))

    PRIVATE METHOD CompareKeys(a AS INT, b AS INT) AS INT
        FOR VAR i := 1 TO SELF:_values:Length
            VAR column := SELF:_values[i]
            VAR cmp := SELF:Rules:CompareColumn(column[a], column[b], i)
            IF cmp != 0
                RETURN cmp
            ENDIF
        NEXT
        RETURN 0

    INTERNAL OVERRIDE METHOD TopWithTies(limit AS INT) AS INT
        DO WHILE limit > 0 .AND. limit < SELF:Count .AND. SELF:CompareKeys(SELF:Order[limit], SELF:Order[limit + 1]) == 0
            limit++
        ENDDO
        RETURN limit

    // Half-open interval. Successive columns may narrow a complete equality prefix.
    INTERNAL OVERRIDE METHOD Boundary(column AS INT, val AS USUAL, after AS LOGIC, lo AS INT, hi AS INT) AS INT
        VAR values := SELF:_values[column]
        DO WHILE lo < hi
            VAR mid := lo + ((hi - lo) >> 1)
            VAR cmp := SELF:Rules:CompareValue(values[SELF:Order[mid]], val)
            IF cmp < 0 .OR. (after .AND. cmp == 0)
                lo := mid + 1
            ELSE
                hi := mid
            ENDIF
        ENDDO
        RETURN lo
END CLASS
END NAMESPACE
