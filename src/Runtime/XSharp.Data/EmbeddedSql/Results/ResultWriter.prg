//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED CLASS SqlResultWriter
    INTERNAL Destination AS SqlResultDestination
    INTERNAL Schema AS SqlResultSchema
    INTERNAL Capture AS SqlSubqueryValueCapture
    INTERNAL PROPERTY WriteRdd AS IRdd GET SELF:Destination:WriteRdd
    INTERNAL PROPERTY CursorCreated AS LOGIC GET SELF:WriteRdd != NULL
    INTERNAL PROPERTY WrittenRowCount AS LONG AUTO GET PRIVATE SET

    INTERNAL METHOD Create() AS VOID
        SELF:Destination:Create(SELF:Schema:FieldList)
        RETURN

    INTERNAL METHOD Publish() AS VOID
        SELF:Destination:Publish(SELF:Schema:FieldList, SELF:WrittenRowCount)
        RETURN

    INTERNAL METHOD AppendRow(rdd AS IRdd, values AS USUAL[]) AS VOID
        IF SELF:Capture:RawValues == NULL
            SqlCursor.AppendResult(rdd, SELF:Schema:FieldList, values)
        ELSE
            SELF:Capture:Append(rdd, SELF:Schema:FieldList, values, SELF:WrittenRowCount)
        ENDIF
        SELF:WrittenRowCount++
        RETURN

    INTERNAL METHOD FlushPending() AS VOID
        IF !SELF:CursorCreated
            SELF:Create()
        ENDIF
        IF SELF:Schema:PendingDynamicRows != NULL .AND. SELF:Schema:PendingDynamicRows:Count > 0
            FOREACH VAR pendingRow IN SELF:Schema:PendingDynamicRows
                SELF:AppendRow(SELF:WriteRdd, pendingRow)
            NEXT
            SELF:Schema:PendingDynamicRows:Clear()
        ENDIF
        RETURN

    INTERNAL METHOD Emit(rowValues AS USUAL[], restoreArea AS DWORD, ;
        writeRdd REF IRdd) AS VOID
        IF writeRdd != NULL
            SELF:AppendRow(writeRdd, rowValues)
            RETURN
        ENDIF
        IF SELF:Schema:Resolve(rowValues)
            SELF:FlushPending()
            writeRdd := SELF:WriteRdd
            SELF:AppendRow(writeRdd, rowValues)
            IF restoreArea > 0
                SqlWorkarea.SelectAreaFast(restoreArea)
            ENDIF
        ELSE
            SELF:Schema:PendingDynamicRows:Add(rowValues)
        ENDIF
        RETURN
END CLASS

END NAMESPACE
