//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlSelectOuterRows IMPLEMENTS ISqlSelectRowSource, IDisposable
    PRIVATE _tables AS IList<STRING>
    PRIVATE _tableRdds AS IRdd[]
    PRIVATE _rows AS SqlTupleRows
    PRIVATE _outerJoinState AS SqlOuterJoinRuntimeState
    PRIVATE _index := 0 AS INT
    PRIVATE _records AS List<LONG>
    PRIVATE _count AS INT
    PRIVATE _continuation AS ISqlSelectRowSource
    INTERNAL PROPERTY BufferedCount AS INT GET SELF:_rows:Count
    INTERNAL PROPERTY HasContinuation AS LOGIC GET SELF:_continuation != NULL
    INTERNAL PROPERTY IsDriver AS LOGIC GET SELF:_records != NULL
    INTERNAL PROPERTY FilterRecordCount AS INT GET IIF(SELF:IsDriver .AND. SELF:_index < SELF:_records:Count, SELF:_records:Count, 0)

    INTERNAL CONSTRUCTOR(first AS IRdd, records AS List<LONG>)
        SELF:_tableRdds := <IRdd>{first}
        SELF:_records := records
        RETURN

    INTERNAL CONSTRUCTOR(tables AS IList<STRING>, outerJoinState AS SqlOuterJoinRuntimeState, rows AS SqlTupleRows, ;
        count := -1 AS INT, continuation := NULL AS ISqlSelectRowSource)
        SELF:_tables := tables
        SELF:_tableRdds := SqlWorkarea.ResolveRdds(tables)
        SELF:_rows := rows
        SELF:_outerJoinState := outerJoinState
        SELF:_count := count
        SELF:_continuation := continuation
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        SELF:_rows?:Dispose()
        (SELF:_continuation ASTYPE IDisposable)?:Dispose()
        RETURN

    INTERNAL METHOD FilterRecords(matches AS List<LONG>) AS VOID
        // Keep only unseen candidates. BufferLeft still needs the original driving list for estimates.
        matches:RemoveAll({ rec => SELF:_records:BinarySearch(rec) < SELF:_index })
        System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.JoinKeySkips, SELF:_records:Count - SELF:_index - matches:Count)
        SELF:_records := matches
        SELF:_index := 0
        RETURN

    INTERNAL METHOD PositionRow(index AS INT) AS VOID
        SqlRowPosition.Restore(SELF:_tables, SELF:_tableRdds, SELF:_rows[index], SELF:_outerJoinState, SELF:_count)
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_records != NULL
            IF SELF:_index >= SELF:_records:Count
                RETURN FALSE
            ENDIF
            SqlWorkarea.GoToChecked(SELF:_tableRdds[1], (DWORD)SELF:_records[SELF:_index++])
            RETURN TRUE
        ENDIF
        IF SELF:_rows == NULL .OR. SELF:_index >= SELF:_rows:Count
            SELF:_rows?:Dispose()
            SELF:_rows := NULL
            RETURN SELF:_continuation != NULL .AND. SELF:_continuation:MoveNext()
        ENDIF
        SELF:PositionRow(SELF:_index++)
        RETURN TRUE
END CLASS

END NAMESPACE
