//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlSourceSnapshot
    INTERNAL STATIC METHOD CopyRow(source AS IRdd, target AS IRdd) AS VOID
        SqlWorkarea.AppendChecked(target, TRUE)
        FOR LOCAL col := 1 AS INT TO source:FieldCount
            VAR val := source:GetValue(col)
            SqlWorkarea.PutValueChecked(target, col, IIF(val == NULL .OR. val == DBNull.Value, NULL, val))
        NEXT
        RETURN

    // These sources expose an exact row count and can restart, but cannot GoTo.
    // Avoid skipping beyond the last row. Some text RDDs cannot clear EOF.
    INTERNAL STATIC METHOD CopySequentialRows(source AS IRdd, target AS IRdd) AS VOID
        VAR saved := source:RecNo
        VAR count := source:RecCount
        IF count == 0
            RETURN
        ENDIF
        IF source:EoF .OR. saved < 1 .OR. saved > count
            THROW Error{"Cannot restore sequential SQL source: " + source:Alias}
        ENDIF
        TRY
            SqlWorkarea.GoTopChecked(source)
            FOR VAR row := 1u TO count
                IF row > 1
                    SqlWorkarea.SkipChecked(source, 1)
                ENDIF
                IF source:EoF .OR. source:RecNo != row
                    SqlWorkarea.ThrowRddError("Read sequential SQL source", source:Alias)
                ENDIF
                CopyRow(source, target)
            NEXT
            SqlWorkarea.GoTopChecked(target)
        FINALLY
            SqlWorkarea.GoTopChecked(source)
            FOR VAR row := 2u TO saved
                // A lazy reader consumes the current record on its first field read.
                source:GetValue(1)
                SqlWorkarea.SkipChecked(source, 1)
            NEXT
        END TRY
        RETURN

    INTERNAL STATIC METHOD CopySnapshotRows(baseRdd AS IRdd, cloneRdd AS IRdd, physical AS LOGIC) AS VOID
        VAR saved := SqlRecordPosition{baseRdd}
        TRY
            IF physical
                // UPDATE FROM needs the original physical record numbers and deletion flags.
                SqlWorkarea.GoToChecked(baseRdd, 1)
            ELSE
                SqlWorkarea.GoTopChecked(baseRdd)
            ENDIF
            DO WHILE !baseRdd:EoF
                CopyRow(baseRdd, cloneRdd)
                IF physical
                    IF baseRdd:Deleted .AND. !cloneRdd:Delete()
                        SqlWorkarea.ThrowRddError("Copy deleted row", cloneRdd:Alias)
                    ENDIF
                    SqlWorkarea.GoToChecked(baseRdd, baseRdd:RecNo + 1u)
                ELSE
                    SqlWorkarea.SkipChecked(baseRdd, 1)
                ENDIF
            ENDDO
            SqlWorkarea.GoTopChecked(cloneRdd)
        FINALLY
            saved:Restore()
            baseRdd:Found := saved:Found
        END TRY
        RETURN
END CLASS

END NAMESPACE
