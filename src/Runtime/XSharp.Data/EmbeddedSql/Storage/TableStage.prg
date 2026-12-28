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

INTERNAL STATIC CLASS SqlTableStage
    INTERNAL STATIC METHOD CreateFile(publication AS SqlTablePublication, columns AS RddFieldInfo[], ;
        driver AS SqlTableDriver, context AS STRING, codePage := -1 AS INT) AS IRdd
        VAR path := publication:Swap:NewFile
        VAR stageAlias := publication:StageAlias
        IF !SqlTableFiles.CreateTableFile(path, columns, driver, TRUE, stageAlias, TRUE, codePage)
            RETURN NULL
        ENDIF
        VAR staged := SqlWorkarea.GetRddRequired(stageAlias, context)
        driver:CheckStagedMemo(staged, path)
        RETURN staged

    INTERNAL STATIC METHOD PublishCustomTable(driver AS SqlTableDriver, name AS STRING, fields AS SqlFieldDefinition[], source AS IRdd) AS VOID
        VAR aliasName := Path.GetFileNameWithoutExtension(name)
        IF String.IsNullOrEmpty(aliasName) .OR. Used(aliasName) .OR. name:Contains("!") .OR. DbSchemaChange.Enabled
            THROW Error{"Invalid or unavailable SQL destination: " + name}
        ENDIF
        VAR area := SqlWorkAreaScope.Capture()
        TRY
            USING VAR stage := driver:Factory:Invoke(name, aliasName, SqlFieldDefinition.ToRddFields(fields))
            VAR target := stage:Target
            IF target == NULL .OR. target:GetType() != RegisteredRDD.Find(driver:Name):RddType .OR. ;
                !Object.ReferenceEquals(target, SqlWorkarea.TryGetRdd(aliasName)) .OR. ;
                target:FieldCount != fields:Length .OR. target:RecCount != 0
                THROW Error{"Invalid SQL table stage: " + name}
            ENDIF
            SqlWorkarea.SelectAreaFast(target:Area)
            CopyTableRows(source, target, fields)
            SqlWorkarea.GoTopChecked(target)
            stage:Publish()
        CATCH
            area:Restore()
            THROW
        END TRY
        RETURN

    INTERNAL STATIC METHOD CopyTableRows(cursorRdd AS IRdd, targetRdd AS IRdd, fieldList AS SqlFieldDefinition[]) AS VOID
        IF cursorRdd != NULL
            VAR colCount := fieldList:Length
            VAR rowCount := (LONG)cursorRdd:RecCount
            LOCAL rowValues := USUAL[]{colCount} AS USUAL[]
            SqlWorkarea.GoTopChecked(cursorRdd)
            FOR LOCAL rowIndex := 1 AS LONG TO rowCount
                FOR LOCAL columnIndex := 1 AS INT TO colCount
                    rowValues[columnIndex] := SqlValue.FromField(cursorRdd:GetValue(columnIndex))
                NEXT
                SqlCursor.AppendResult(targetRdd, fieldList, rowValues)
                IF rowIndex < rowCount
                    SqlWorkarea.SkipChecked(cursorRdd, 1)
                ENDIF
            NEXT
        ENDIF
        RuntimeState.LastRddError := NULL
        IF !targetRdd:Flush()
            SqlWorkarea.ThrowRddError("Flush SQL table stage", targetRdd:Alias)
        ENDIF
        RETURN
END CLASS

END NAMESPACE
