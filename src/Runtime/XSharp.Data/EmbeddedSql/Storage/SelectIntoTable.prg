//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, selectCtx AS FoxSelectContext, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        CopySelectCursorToTable(cursorName, selectCtx, resolvedLongFieldNames, SqlTableDriver.Vfp)
        RETURN

    PRIVATE STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, selectCtx AS FoxSelectContext, ;
        resolvedLongFieldNames AS List<STRING>, driver AS SqlTableDriver) AS VOID
        IF driver:Factory != NULL
            VAR source := SqlWorkarea.GetRddRequired(cursorName, "SELECT INTO TABLE cursor")
            SqlTableStage.PublishCustomTable(driver, selectCtx:TargetTable, SqlSchemaReader.Read(source), source)
            SetSqlTally((LONG)source:RecCount)
            RETURN
        ENDIF
        VAR destination := SqlSelectTableDestination{selectCtx:TargetTable, driver}
        destination:Publish(cursorName, selectCtx, resolvedLongFieldNames)
        RETURN
END CLASS

END NAMESPACE
