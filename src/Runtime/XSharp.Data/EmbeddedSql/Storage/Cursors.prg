//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

// A callback can switch data sessions or reuse the same alias or area.
// Remember the exact work area at acquisition, including automatically opened tables.
INTERNAL STRUCTURE SqlOwnedCursor
    PRIVATE _session AS DataSession
    INTERNAL INITONLY Rdd AS IRdd

    INTERNAL CONSTRUCTOR(rdd AS IRdd)
        SELF:_session := RuntimeState.DataSession
        SELF:Rdd := rdd

    INTERNAL PROPERTY InCurrentSession AS LOGIC GET Object.ReferenceEquals(SELF:_session, RuntimeState.DataSession)

    INTERNAL METHOD GetRddRequired() AS IRdd
        IF !SELF:InCurrentSession .OR. SELF:Rdd == NULL .OR. ;
           SELF:Rdd:Area == 0 .OR. !Object.ReferenceEquals(SELF:Rdd, RuntimeState.Workareas:GetRDD(SELF:Rdd:Area))
            THROW Error{"SQL temporary cursor changed during execution"}
        ENDIF
        RETURN SELF:Rdd

    INTERNAL METHOD TryClose(failures REF List<Exception>) AS VOID
        TRY
            SELF:Close()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        RETURN

    INTERNAL METHOD Close(statementFailure AS Exception) AS VOID
        LOCAL failures := NULL AS List<Exception>
        SELF:TryClose(REF failures)
        SqlCleanup.ThrowFailures(failures, statementFailure, TRUE)
        RETURN

    INTERNAL METHOD Close() AS VOID
        IF SELF:Rdd == NULL
            RETURN
        ENDIF
        VAR previous := RuntimeState.DataSession
        TRY
            IF !Object.ReferenceEquals(previous, SELF:_session)
                RuntimeState.SetDataSession(SELF:_session)
            ENDIF
            SqlTableFiles.CloseOwned(SELF:Rdd)
        FINALLY
            IF !Object.ReferenceEquals(previous, RuntimeState.DataSession)
                RuntimeState.SetDataSession(previous)
            ENDIF
        END TRY
        RETURN
END STRUCTURE

INTERNAL STATIC CLASS SqlCursor
    INTERNAL STATIC METHOD CreateTemporaryCursor(fields AS IEnumerable<SqlFieldDefinition>, ;
        openInNewArea AS LOGIC, aliasName AS STRING, codePage := -1 AS INT) AS IRdd
        VAR tempPath := SqlTemporaryNames.NewTemporaryPath("", ".dbf")
        IF !SqlTableFiles.CreateTableFile(tempPath, fields, openInNewArea, aliasName, TRUE, codePage, TRUE)
            THROW Error{"Could not create result cursor: " + aliasName}
        ENDIF
        VAR created := SqlDatabaseAdapter.MatchingArea(aliasName, tempPath)
        IF created == NULL
            THROW Error{"SELECT destination changed during creation: " + aliasName}
        ENDIF
        RETURN created

    INTERNAL STATIC METHOD AppendResult(resultRdd AS IRdd, fieldList AS SqlFieldDefinition[], sourceValues AS USUAL[]) AS VOID
        SqlWorkarea.AppendChecked(resultRdd, TRUE)
        FOR LOCAL i := 1 AS INT TO sourceValues:Length
            // Explicitly set the null bit; append defaults vary by field type and RDD.
            VAR fieldType := fieldList[i]:FieldType
            VAR val := sourceValues[i]
            IF IsNil(val) .OR. val:IsNull
                SqlWorkarea.PutValueChecked(resultRdd, i, NULL)
            ELSEIF fieldType == DbFieldType.Blob .OR. (fieldType == DbFieldType.Memo .AND. fieldList[i]:Flags:HasFlag(DBFFieldFlags.Binary))
                SqlWorkarea.PutValueChecked(resultRdd, i, SqlAssignmentConversion.BatchValue(resultRdd:GetField(i), val))
            ELSEIF fieldType == DbFieldType.Character .OR. fieldType == DbFieldType.VarChar .OR. fieldType == DbFieldType.Memo
                SqlWorkarea.PutValueChecked(resultRdd, i, val:ToString())
            ELSEIF fieldType == DbFieldType.Currency .AND. UsualType(val) != __UsualType.Currency .AND. val:IsNumeric
                SqlWorkarea.PutValueChecked(resultRdd, i, SqlCurrency.FromNumber(val))
            ELSEIF fieldType == DbFieldType.DateTime .AND. UsualType(val) == __UsualType.Date
                VAR d := (DATE)val
                SqlWorkarea.PutValueChecked(resultRdd, i, IIF(d:IsEmpty, System.DateTime.MinValue, (System.DateTime)d))
            ELSEIF fieldType == DbFieldType.Number .AND. UsualType(val) == __UsualType.String .AND. ;
                   Double.TryParse(val:ToString():Trim(), System.Globalization.NumberStyles.Float, ;
                       System.Globalization.CultureInfo.InvariantCulture, OUT VAR numericValue)
                SqlWorkarea.PutValueChecked(resultRdd, i, numericValue)
            ELSE
                SqlWorkarea.PutValueChecked(resultRdd, i, (OBJECT)val)
            ENDIF
        NEXT
        RETURN

    INTERNAL STATIC METHOD GetStorage(rdd AS IRdd) AS OBJECT
        RETURN IIF(rdd IS Workarea, rdd:Info(DBI_CURSORSTORAGE, NULL), NULL)

    INTERNAL STATIC METHOD TryOpenCursorReader(source AS Workarea, aliasName AS STRING) AS LOGIC
        // A snapshot preserves the reduced row set of a scoped or partial order.
        VAR order := SqlWorkarea.CurrentOrder(source)
        IF order > 0 .AND. !(source IS IDbIndexCapabilities VAR caps .AND. caps:HasCompleteOrderCoverage(order, FALSE, OUT VAR _))
            RETURN FALSE
        ENDIF
        VAR descending := order > 0 .AND. (LOGIC)source:OrderInfo(DBOI_ISDESC, DbOrderInfo{})
        IF !CoreDb.UseCursorAgain(TRUE, source, aliasName)
            SqlWorkarea.ThrowRddError("Open SQL source", source:Alias)
        ENDIF
        IF order > 0
            VAR reader := SqlWorkarea.GetRddRequired(aliasName, "SQL source clone")
            VAR owned := SqlOwnedCursor{reader}
            TRY
                SqlWorkarea.SetOrderChecked(reader, order)
                reader:OrderInfo(DBOI_ISDESC, DbOrderInfo{}{Result := descending})
                SqlWorkarea.GoTopChecked(reader)
            CATCH failure AS Exception
                owned:Close(failure)
                THROW
            END TRY
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD PrepareCursor(rdd AS IRdd) AS VOID
        RuntimeState.LastRddError := NULL
        IF !rdd:Flush()
            SqlWorkarea.ThrowRddError("Flush", rdd:Alias)
        ENDIF
        // Preserve the uppercase field names previously supplied by reopening the DBF.
        FOR LOCAL index := 1 AS INT TO rdd:FieldCount
            VAR field := rdd:GetField(index)
            field:Alias := field:Alias?:ToUpperInvariant()
        NEXT
        RETURN

    INTERNAL STATIC METHOD MakeCursorReadOnly(rdd AS IRdd) AS VOID
        PrepareCursor(rdd)
        VAR area := (Workarea)rdd
        area:SetReadOnly(TRUE)
        area:OpenInfo:ReadOnly := TRUE
        RETURN

    INTERNAL STATIC METHOD ReplaceCursor(rdd AS IRdd, aliasName AS STRING, cursorArea AS DWORD, ;
        originalTarget AS IRdd) AS VOID
        PrepareCursor(rdd)
        SqlTableFiles.CloseOwned(originalTarget)
        IF !RuntimeState.Workareas:MoveArea(rdd, cursorArea, aliasName)
            THROW Error{"Could not replace SELECT cursor: " + aliasName}
        ENDIF
        RETURN
END CLASS

END NAMESPACE
