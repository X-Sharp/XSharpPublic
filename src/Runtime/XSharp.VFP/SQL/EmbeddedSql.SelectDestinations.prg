//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data.Sql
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

BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL
    STATIC METHOD CopySelectCursorToArray(cursorName AS STRING, arrayName AS STRING) AS VOID
        VAR cursorRdd := SqlWorkarea.GetRddRequired(cursorName, "SELECT INTO ARRAY cursor")

        LOCAL rowCount := (LONG)cursorRdd:RecCount AS LONG
        LOCAL columnCount := (LONG)cursorRdd:FieldCount AS LONG
        LOCAL targetExists := XSharp.MemVar.TryGet(arrayName, OUT VAR currentValue) AS LOGIC

        IF targetExists .AND. !IsArray(currentValue)
            THROW Error{__VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, arrayName)}
        ENDIF

        IF rowCount <= 0
            SetSqlTally(0)
            RETURN
        ENDIF
        IF (INT64)rowCount * columnCount > Int32.MaxValue
            THROW Error{"SELECT result exceeds array capacity"}
        ENDIF
        VAR targetArray := __FoxArray{(DWORD)rowCount, (DWORD)columnCount}
        SqlWorkarea.GoTopChecked(cursorRdd)
        FOR LOCAL rowIndex := 1 AS LONG TO rowCount
            FOR LOCAL columnIndex := 1 AS LONG TO columnCount
                targetArray[rowIndex, columnIndex] := USUAL{cursorRdd:GetValue(columnIndex)}
            NEXT
            IF rowIndex < rowCount
                SqlWorkarea.SkipChecked(cursorRdd, 1)
            ENDIF
        NEXT

        // Preserve references to a Fox array only after every source read succeeded.
        IF targetExists .AND. currentValue IS __FoxArray VAR existing
            existing:ReDim((DWORD)rowCount, (DWORD)columnCount)
            FOR LOCAL row := 1 AS LONG TO rowCount
                FOR LOCAL col := 1 AS LONG TO columnCount
                    existing[row, col] := targetArray[row, col]
                NEXT
            NEXT
        ELSE
            XSharp.MemVar.Put(arrayName, targetArray)
        ENDIF
        SetSqlTally(rowCount)
        RETURN

    STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, targetTable AS STRING) AS VOID
        VAR ctx := FoxSelectContext{}
        ctx:TargetTable := targetTable
        CopySelectCursorToTable(cursorName, ctx, NULL)
        RETURN

    STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, selectCtx AS FoxSelectContext, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        SqlEngine.CopySelectCursorToTable(cursorName, selectCtx, resolvedLongFieldNames)
        _TALLY := RuntimeState.Tally
        RETURN
END CLASS

END NAMESPACE
