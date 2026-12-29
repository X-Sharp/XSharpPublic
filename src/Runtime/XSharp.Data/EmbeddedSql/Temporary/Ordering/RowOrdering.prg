//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL ABSTRACT PARTIAL CLASS SqlStoredRows<T>
    INTERNAL METHOD VisitOrdered(compare AS Comparison<T>, consume AS Action<T>) AS VOID
        IF SELF:_rows == NULL
            SELF:Sort(compare)
            FOREACH VAR row IN SELF
                consume(row)
            NEXT
            RETURN
        ENDIF
        VAR orderedRows := List<INT>{SELF:Count}
        FOR LOCAL rowIndex := 0 AS INT TO SELF:Count - 1
            orderedRows:Add(rowIndex)
        NEXT
        orderedRows:Sort({ left, right =>
            VAR difference := compare(SELF[left], SELF[right])
            RETURN IIF(difference != 0, difference, left:CompareTo(right))
        })
        FOREACH VAR orderedRow IN orderedRows
            consume(SELF[orderedRow])
        NEXT
        RETURN

    INTERNAL METHOD Order(comparer AS IComparer<T>, count := -1 AS INT) AS VOID
        IF SELF:_rows == NULL
            SELF:Sort({ a, b => comparer:Compare(a, b) }, count)
        ELSE
            SELF:_rows:Sort(0, IIF(count < 0, SELF:Count, count), comparer)
        ENDIF
        RETURN

    // Stable merge of directory entries. Payloads never move or need to fit
    // in a sort run. Only two decoded rows are live during each comparison.
    INTERNAL METHOD Sort(compare AS Comparison<T>, count := -1 AS INT) AS VOID
        IF SELF:_rows != NULL
            SELF:_rows:Sort(compare)
            RETURN
        ENDIF
        IF count < 0
            count := SELF:_count
        ENDIF
        VAR target := SqlSpillFile{SELF:_storage}
        target:Allocate((INT64)SELF:_capacity * 16)
        LOCAL width := 1 AS INT64
        DO WHILE width < count
            VAR start := 0
            DO WHILE start < count
                VAR middle := (INT)Math.Min(start + width, (INT64)count)
                VAR finish := (INT)Math.Min(middle + width, (INT64)count)
                VAR left := start
                VAR right := middle
                IF right < finish
                    VAR a := SELF[left]
                    VAR b := SELF[right]
                    DO WHILE TRUE
                        IF compare(a, b) <= 0
                            SELF:CopySlot(target, left++, start++)
                            IF left == middle
                                EXIT
                            ENDIF
                            a := SELF[left]
                        ELSE
                            SELF:CopySlot(target, right++, start++)
                            IF right == finish
                                EXIT
                            ENDIF
                            b := SELF[right]
                        ENDIF
                    ENDDO
                ENDIF
                DO WHILE left < middle
                    SELF:CopySlot(target, left++, start++)
                ENDDO
                DO WHILE right < finish
                    SELF:CopySlot(target, right++, start++)
                ENDDO
            ENDDO
            DO WHILE start < SELF:_count
                SELF:CopySlot(target, start, start)
                start++
            ENDDO
            VAR previous := SELF:_directory
            SELF:_directory := target
            target := previous
            width *= 2
        ENDDO
        target:Dispose()
        RETURN

    PRIVATE METHOD CopySlot(target AS SqlSpillFile, index AS INT, dest AS INT) AS VOID
        VAR input := SELF:_directory:Reader(1 + (INT64)index * 16, 16)
        VAR output := target:Writer(1 + (INT64)dest * 16, 16)
        output:Write(input:ReadInt64())
        output:Write(input:ReadInt64())
        RETURN
END CLASS
END NAMESPACE
