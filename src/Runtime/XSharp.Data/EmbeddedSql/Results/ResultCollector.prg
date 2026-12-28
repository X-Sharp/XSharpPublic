//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

/// Per-execution buffers. Only a rejected or evicted row can return to the producer.
INTERNAL SEALED PARTIAL CLASS SqlResultCollector
    PRIVATE _bufferRows AS LOGIC
    INTERNAL PROPERTY BufferRows AS LOGIC GET SELF:_bufferRows
    INTERNAL PROPERTY HasTopRows AS LOGIC GET SELF:TopRows != NULL
    PRIVATE OrderedRows AS SqlResultRows
    PRIVATE TopRows AS SqlTopRows

    PRIVATE RowKeys AS SqlKeySet
    PRIVATE ScalarKeys AS SqlDistinctValues
    PRIVATE _streamingValues AS USUAL[]
    PRIVATE _spare AS SqlSelectResultRow

    INTERNAL METHOD Initialize(spill AS LOGIC) AS VOID
        SELF:OrderedRows := SqlResultRows{spill}
        RETURN

    INTERNAL METHOD Reserve(count AS INT) AS VOID
        SELF:OrderedRows:Capacity := count
        RETURN

    INTERNAL METHOD Configure(plan AS SqlSelectOutputPlan, orderBy AS IList<FoxOrderByItem>, indexed AS LOGIC, bounded AS LOGIC) AS VOID
        SELF:_bufferRows := plan:TopPercent .OR. (plan:HasOrderBy .AND. (!indexed .OR. plan:MaxRecords > 0))
        IF bounded
            SELF:TopRows := SqlTopRows{SELF:OrderedRows, plan:MaxRecords, plan:IsDistinct, orderBy}
        ENDIF
        RETURN

    INTERNAL METHOD BeginTrial() AS VOID
        SELF:_bufferRows := TRUE
        RETURN

    INTERNAL METHOD DiscardTrial() AS VOID
        SELF:OrderedRows:Clear()
        SELF:_bufferRows := FALSE
        RETURN

    INTERNAL METHOD PrepareDistinct(plan AS SqlSelectOutputPlan, aggregateMode AS LOGIC) AS IDisposable
        SELF:_streamingValues := NULL
        SELF:_spare := NULL
        SELF:RowKeys := NULL
        SELF:ScalarKeys := NULL
        IF plan:IsDistinct
            IF !aggregateMode .AND. plan:Projections:Count == 1 .AND. !plan:HasDynamicProjections .AND. ;
               (!SELF:BufferRows .OR. SELF:TopRows != NULL)
                SELF:ScalarKeys := SqlDistinctValues{plan:DistinctComparer:ElementComparer}
                RETURN SELF:ScalarKeys
            ELSE
                SELF:RowKeys := SqlKeySet{plan:DistinctComparer}
            ENDIF
        ENDIF
        RETURN SELF:RowKeys

    // Streaming borrows a reusable array. Pending dynamic rows, row keys and buffers take ownership.
    INTERNAL METHOD TryProject(state AS SqlSelectExecutionState, indexedOrder AS ISqlOrderedAccess, canStream AS LOGIC, ;
        sourceValues OUT USUAL[], tieRow OUT SqlSelectResultRow) AS LOGIC
        VAR outputPlan := state:OutputPlan
        tieRow := IIF(!SELF:BufferRows .AND. indexedOrder != NULL, SELF:PrepareTieRow(state, indexedOrder), NULL)
        IF tieRow != NULL
            sourceValues := tieRow:Values
        ELSEIF outputPlan:IsDistinct .OR. (!SELF:BufferRows .AND. canStream)
            SELF:_streamingValues ??= SELF:_spare?:Values ?? USUAL[]{outputPlan:Projections:Count}
            sourceValues := SELF:_streamingValues
        ELSE
            sourceValues := SELF:_spare?:Values ?? USUAL[]{outputPlan:Projections:Count}
        ENDIF
        outputPlan:Project(state, indexedOrder, sourceValues)

        IF outputPlan:IsDistinct
            VAR added := IIF(SELF:ScalarKeys != NULL, SELF:ScalarKeys:Add(sourceValues[1]), SELF:RowKeys:Add(sourceValues))
            IF !added
                RETURN FALSE
            ENDIF
            IF SELF:BufferRows .OR. SELF:RowKeys != NULL
                SELF:_streamingValues := NULL
            ENDIF
        ENDIF
        RETURN TRUE

    INTERNAL METHOD Buffer(state AS SqlSelectExecutionState, indexedOrder AS ISqlOrderedAccess, ;
        sourceValues AS USUAL[], recordCount AS DWORD) AS VOID
        VAR outputPlan := state:OutputPlan
        VAR sortValues := outputPlan:SortKeys(state, indexedOrder, sourceValues, SELF:_spare)
        IF SELF:_spare == NULL
            SELF:_spare := SqlSelectResultRow{sourceValues, sortValues, IIF(indexedOrder != NULL, indexedOrder:Sequence, (LONG)recordCount)}
        ELSE
            SELF:_spare:Sequence := (LONG)recordCount
        ENDIF
        SELF:_spare := SELF:Collect(SELF:_spare, SELF:RowKeys != NULL)
        IF indexedOrder != NULL
            indexedOrder:Buffered(SELF:OrderedRows:Count, sortValues[1])
        ENDIF
        RETURN

    // A row retained as a DISTINCT key cannot be recycled after TOP evicts it.
    INTERNAL METHOD Collect(row AS SqlSelectResultRow, retained := FALSE AS LOGIC) AS SqlSelectResultRow
        IF SELF:TopRows != NULL
            VAR spare := SELF:TopRows:Add(row)
            RETURN IIF(retained, NULL, spare)
        ENDIF
        SELF:OrderedRows:Add(row)
        RETURN NULL

    INTERNAL METHOD EmitGroups(outputPlan AS SqlSelectOutputPlan, aggregateRows AS SqlResultRows) AS VOID
        VAR writeRdd := outputPlan:Writer:WriteRdd
        LOCAL recordCount := 0 AS DWORD
        IF SELF:BufferRows
            IF SELF:TopRows == NULL
                IF SELF:RowKeys != NULL
                    // Compact in projection order so the first row retains its sort keys.
                    SELF:RowKeys:Deduplicate(aggregateRows, { row => row:Values })
                ENDIF
                SELF:OrderedRows := aggregateRows
            ENDIF
            RETURN
        ENDIF
        USING VAR projected := aggregateRows
        FOREACH VAR aggregateRow IN projected
            IF SELF:RowKeys != NULL .AND. !SELF:RowKeys:Add(aggregateRow:Values)
                LOOP
            ENDIF
            IF outputPlan:MaxRecords <= 0 .OR. recordCount < outputPlan:MaxRecords
                outputPlan:Writer:Emit(aggregateRow:Values, 0, REF writeRdd)
            ENDIF
            recordCount++
        NEXT
        RETURN

    PRIVATE METHOD RowsToWrite(plan AS SqlSelectOutputPlan) AS LONG
        LOCAL totalRows := SELF:OrderedRows:Count AS LONG
        LOCAL rowsToWrite := totalRows AS LONG
        IF plan:TopPercent
            rowsToWrite := plan:PercentLimit(totalRows)
        ELSEIF plan:MaxRecords > 0
            rowsToWrite := Math.Min(totalRows, plan:MaxRecords)
        ENDIF
        // Keep all rows tied on the cutoff sort key.
        IF plan:HasOrderBy .AND. (plan:MaxRecords > 0 .OR. plan:TopPercent) .AND. ;
           rowsToWrite > 0 .AND. rowsToWrite < totalRows
            VAR boundaryRow := SELF:OrderedRows[(INT)rowsToWrite - 1]
            DO WHILE rowsToWrite < totalRows .AND. ;
                     SqlSelectResultRowComparer.AreSortKeysEqual(boundaryRow, SELF:OrderedRows[(INT)rowsToWrite])
                rowsToWrite++
            ENDDO
        ENDIF
        RETURN rowsToWrite

    INTERNAL METHOD Finish(outputPlan AS SqlSelectOutputPlan, orderBy AS IList<FoxOrderByItem>, indexed AS LOGIC) AS VOID
        VAR writer := outputPlan:Writer
        SELF:TopRows?:Finish()
        SELF:TopRows := NULL
        IF SELF:BufferRows
            IF !writer:CursorCreated
                FOREACH VAR row IN SELF:OrderedRows
                    IF writer:Schema:Resolve(row:Values)
                        EXIT
                    ENDIF
                NEXT
                writer:Create()
            ENDIF
            IF indexed
                SELF:SortIfNeeded(orderBy, SELF:OrderedRows:Count)
            ELSEIF outputPlan:HasOrderBy
                SELF:OrderedRows:Order(SqlSelectResultRowComparer{orderBy})
            ENDIF
            SELF:WriteOrderedRows(writer, SELF:RowsToWrite(outputPlan))
            SELF:OrderedRows:Dispose()
        ELSEIF !writer:CursorCreated
            writer:FlushPending()
        ENDIF
        RETURN

    PRIVATE METHOD WriteOrderedRows(writer AS SqlResultWriter, count AS INT) AS VOID
        FOR VAR i := 0 TO count - 1
            writer:AppendRow(writer:WriteRdd, SELF:OrderedRows[i]:Values)
        NEXT
        RETURN
END CLASS

END NAMESPACE
