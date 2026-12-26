//
// Copyright (c) XSharp B.V.  All Rights Reserved.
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

INTERNAL PARTIAL STATIC CLASS SqlEngine

    INTERNAL STATIC METHOD SelectDestination(command AS STRING, area AS SqlWorkAreaScope, ;
        copyArray AS Action<STRING, STRING>) AS VOID
        USING VAR statement := SqlCommandPolicy.EnterStatement()
        VAR defaultDriver := SqlCommandPolicy.OutputDriver
        VAR context := ParseSqlSelect(command)
        IF !String.IsNullOrEmpty(context:TargetArray)
            ExecuteSelectIntoTemporaryCursor(context, "SQLARRAY", ;
                "SELECT INTO ARRAY did not produce a result cursor", TRUE, area, ;
                { cursorAlias => copyArray(cursorAlias, context:TargetArray) })
        ELSEIF !String.IsNullOrEmpty(context:TargetTable)
            IF SqlCommandPolicy.RequiresFreeTables .AND. (!String.IsNullOrEmpty(context:TargetDatabase) .OR. ;
                !String.IsNullOrEmpty(context:TargetTableLongName))
                THROW Error{"SELECT INTO TABLE requires a free table"}
            ENDIF
            VAR driver := SqlTableDriver.Resolve(defaultDriver)
            LOCAL longNames := IIF(!String.IsNullOrEmpty(context:TargetDatabase), List<STRING>{}, NULL) AS List<STRING>
            ExecuteSelectIntoTemporaryCursor(context, "SQLTABLE", ;
                "SELECT INTO TABLE did not produce a result cursor", FALSE, area, ;
                { cursorAlias => CopySelectCursorToTable(cursorAlias, context, longNames, driver) }, longNames)
        ELSE
            SelectCursor(context)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ExecuteSelectIntoTemporaryCursor(selectCtx AS FoxSelectContext, ;
        aliasPrefix AS STRING, missingCursorError AS STRING, restoreWorkArea AS LOGIC, ;
        areaScope AS SqlWorkAreaScope, consumer AS Action<STRING>, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        LOCAL originalTargetCursor := selectCtx:TargetCursor AS STRING
        LOCAL tempCursor := SqlTemporaryNames.NewAlias(aliasPrefix) AS STRING
        VAR sourceCursor := SqlOwnedCursor{}
        LOCAL statementFailure := NULL AS Exception
        TRY
            selectCtx:TargetCursor := tempCursor
            SqlEngine.ExecuteSelect(selectCtx, NULL, NULL, resolvedLongFieldNames)
            VAR cursorRdd := SqlWorkarea.TryGetRdd(tempCursor)
            IF cursorRdd == NULL
                THROW Error{missingCursorError}
            ENDIF
            sourceCursor := SqlOwnedCursor{cursorRdd}
            USING VAR checkedReads := DbStatementReads.BeginCheckedReads()
            consumer(tempCursor)
        CATCH failure AS Exception
            statementFailure := failure
            THROW
        FINALLY
            selectCtx:TargetCursor := originalTargetCursor
            TRY
                sourceCursor:Close(statementFailure)
            FINALLY
                IF restoreWorkArea
                    areaScope:Restore()
                ENDIF
            END TRY
        END TRY
        RETURN

    INTERNAL STATIC METHOD CopySelectCursorToArray(cursorName AS STRING, arrayName AS STRING) AS VOID
        VAR rdd := SqlWorkarea.GetRddRequired(cursorName, "SELECT INTO ARRAY cursor")
        VAR count := (INT)rdd:RecCount
        VAR columns := rdd:FieldCount
        VAR found := XSharp.MemVar.TryGet(arrayName, OUT VAR current)
        IF found .AND. !IsArray(current) .AND. !IsNil(current)
            THROW Error{"Expected an array: " + arrayName}
        ENDIF
        IF count == 0
            SetSqlTally(0)
            RETURN
        ENDIF
        IF (INT64)count * columns > Int32.MaxValue
            THROW Error{"SELECT result exceeds array capacity"}
        ENDIF
        VAR result := ARRAY{(DWORD)count, TRUE}
        SqlWorkarea.GoTopChecked(rdd)
        FOR LOCAL row := 1 AS INT TO count
            IF columns == 1
                result[row] := SqlValue.FromField(rdd:GetValue(1))
            ELSE
                VAR values := ARRAY{(DWORD)columns, TRUE}
                FOR LOCAL col := 1 AS INT TO columns
                    values[col] := SqlValue.FromField(rdd:GetValue(col))
                NEXT
                result[row] := values
            ENDIF
            IF row < count
                SqlWorkarea.SkipChecked(rdd, 1)
            ENDIF
        NEXT

        // Publish only after all reads succeeded. Keep references to existing arrays valid.
        IF found .AND. current IS ARRAY VAR existing
            existing:CheckLock()
            existing:_internalList := result:_internalList
        ELSE
            XSharp.MemVar.Put(arrayName, result)
        ENDIF
        SetSqlTally(count)
        RETURN
END CLASS

END NAMESPACE
