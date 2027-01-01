//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlInsertWriter
    INTERNAL STATIC METHOD AppendSingleRow(rdd AS IRdd, values AS Dictionary<INT,USUAL>) AS VOID
        SqlWriteTarget.Check(rdd)
        LOCAL supplied := { pos => values:ContainsKey(pos) } AS Predicate<INT>
        IF rdd IS IVfpValidatedAppend VAR staged
            RuntimeState.LastRddError := NULL
            VAR ok := (!(rdd IS IVfpAutoIncrement VAR generated) .OR. generated:CheckAutoIncrement(supplied)) .AND. ;
                staged:AppendValidatedValues(supplied, { pos => SqlAssignmentConversion.SingleValue(rdd:GetField(pos), values[pos]) })
            FinishInsert(rdd, ok, TRUE)
            RETURN
        ENDIF

        // Drivers without staged validation must reject bad values before appending.
        VAR converted := OBJECT[]{rdd:FieldCount}
        TRY
            FOR LOCAL pos := 1 AS INT TO converted:Length
                IF values:TryGetValue(pos, OUT VAR raw)
                    VAR field := rdd:GetField(pos)
                    converted[pos] := SqlAssignmentConversion.SingleValue(field, raw)
                    SqlAssignmentConversion.CheckMemo(rdd, field, converted[pos])
                ENDIF
            NEXT
        CATCH ex AS Error WHEN IsInsertValueError((SqlErrorCode)ex:SubCode)
            PositionRejectedInsert(rdd, ex)
            THROW
        END TRY
        AppendInsertRow(rdd, supplied, { =>
            FOREACH VAR pos IN values:Keys
                SqlWorkarea.PutValueChecked(rdd, pos, converted[pos])
            NEXT
        }, TRUE)
        RETURN

    INTERNAL STATIC METHOD PositionRejectedInsert(rdd AS IRdd, failure AS Exception, position := 0 AS DWORD) AS VOID
        TRY
            SqlWriteTarget.Check(rdd)
            SqlWorkarea.GoToChecked(rdd, position)
        CATCH cleanup AS Exception
            THROW AggregateException{"INSERT rejection and positioning failed", failure, cleanup}
        END TRY
        RETURN

    PRIVATE STATIC METHOD IsInsertValueError(code AS SqlErrorCode) AS LOGIC
        RETURN code == SqlErrorCode.DataTypeMismatch .OR. code == SqlErrorCode.FieldDoesNotAcceptNull .OR. code == SqlErrorCode.FieldReadOnly

    PRIVATE STATIC METHOD IsConstraintError(code AS SqlErrorCode) AS LOGIC
        RETURN code == SqlErrorCode.IndexUniquenessViolation .OR. code == SqlErrorCode.FieldRuleViolation .OR. ;
            code == SqlErrorCode.RecordRuleViolation

    INTERNAL STATIC METHOD FinishBatchRow(rdd AS IRdd, fromSelect AS LOGIC) AS VOID
        TRY
            SqlWriteTarget.PrepareBuffer(rdd)
        CATCH failure AS Error WHEN IsConstraintError((SqlErrorCode)failure:SubCode)
            // Discard only the rejected append. FROM ARRAY positions at EOF in its caller.
            SqlWriteTarget.Check(rdd)
            IF rdd IS IVfpBufferedDml VAR buffer .AND. buffer:FieldState(0, 0) >= 3
                buffer:RevertRows(FALSE)
                IF fromSelect .AND. rdd:RecCount > 0
                    PositionRejectedInsert(rdd, failure, rdd:RecCount)
                ENDIF
                RuntimeState.LastRddError := failure
            ENDIF
            THROW
        END TRY
        RETURN

    PRIVATE STATIC METHOD FinishInsert(rdd AS IRdd, ok AS LOGIC, singleRow AS LOGIC) AS VOID
        IF !ok
            VAR failure := RuntimeState.LastRddError
            // A sibling can fail after this INSERT has been accepted and unlocked.
            IF singleRow .AND. failure IS Error VAR err .AND. !failure:Data:Contains("DBFVFP.AppendedRecord")
                VAR code := (SqlErrorCode)err:SubCode
                IF IsInsertValueError(code) .OR. IsConstraintError(code)
                    PositionRejectedInsert(rdd, failure)
                    RuntimeState.LastRddError := failure
                ENDIF
            ENDIF
            SqlWorkarea.ThrowRddError("DbAppend", rdd:Alias)
        ENDIF
        IF rdd:Shared .AND. !(rdd IS IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1) .AND. !rdd:UnLock(rdd:RecNo)
            SqlWorkarea.ThrowRddError("Unlock INSERT", rdd:Alias)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD AppendInsertRow(rdd AS IRdd, supplied AS System.Predicate<INT>, assignments AS System.Action, ;
            singleRow := FALSE AS LOGIC) AS VOID
        SqlWriteTarget.Check(rdd)
        IF rdd IS IDbWriteRules VAR rules
            RuntimeState.LastRddError := NULL
            FinishInsert(rdd, rules:AppendValues(assignments), singleRow)
            RETURN
        ENDIF
        SqlWorkarea.AppendChecked(rdd, FALSE, supplied)
        VAR appended := rdd:RecNo
        LOCAL writeFailure := NULL AS Exception
        TRY
            assignments()
            IF SqlCommandPolicy.GuardWrites .AND. !rdd:GoCold()
                SqlWorkarea.ThrowRddError("INSERT", rdd:Alias)
            ENDIF
        CATCH failure AS Exception
            writeFailure := failure
            THROW
        FINALLY
            IF rdd:Shared
                SqlWriteTarget.Unlock(rdd, appended, writeFailure)
            ENDIF
        END TRY
        RETURN

    INTERNAL STATIC METHOD AppendArrayRow(rdd AS IRdd, values AS OBJECT[], count AS INT) AS VOID
        SqlWriteTarget.Check(rdd)
        LOCAL supplied := { pos => pos <= count } AS Predicate<INT>
        IF rdd IS IVfpValidatedAppend VAR staged
            // FROM ARRAY checks NULL after AUTOINC reservation, in field order.
            RuntimeState.LastRddError := NULL
            VAR ok := staged:AppendValidatedValues(supplied, { pos => SqlAssignmentConversion.CheckNull(rdd:GetField(pos), values[pos]) })
            FinishInsert(rdd, ok, FALSE)
            RETURN
        ENDIF
        FOR LOCAL pos := 1 AS INT TO count
            VAR field := rdd:GetField(pos)
            SqlAssignmentConversion.CheckNull(field, values[pos])
            SqlAssignmentConversion.CheckMemo(rdd, field, values[pos])
        NEXT
        AppendInsertRow(rdd, supplied, { =>
            FOR LOCAL pos := 1 AS INT TO count
                SqlWorkarea.PutValueChecked(rdd, pos, values[pos])
            NEXT
        })
        RETURN

    INTERNAL STATIC METHOD AppendSelect(targetRdd AS IRdd, columns AS SqlInsertColumn[], resultRdd AS IRdd, ;
        rowCount AS LONG, tally REF LONG) AS VOID
        VAR resultColumnCount := columns:Length
        VAR suppliedPredicate := SqlInsertColumn.Supplied(targetRdd:FieldCount, columns)
        // VFP starts at the physical end even if no row is selected or the first append fails.
        VAR lastRecord := targetRdd:RecCount
        IF lastRecord > 0 .AND. (targetRdd:RecNo != lastRecord .OR. targetRdd:BoF .OR. targetRdd:EoF)
            VAR wasFound := targetRdd:Found
            SqlWorkarea.GoToChecked(targetRdd, lastRecord)
            targetRdd:Found := wasFound
        ENDIF
        IF targetRdd IS IVfpAutoIncrement VAR generated .AND. !generated:CheckAutoIncrement(suppliedPredicate)
            tally := rowCount
            SqlWorkarea.ThrowRddError("INSERT SELECT", targetRdd:Alias)
        ENDIF
        tally := 0
        IF rowCount > 0
            VAR values := OBJECT[]{resultColumnCount}
            // Memo and binary columns can also arrive as strings. Keep the projected type for batch conversions.
            VAR sourceFields := RddFieldInfo[]{resultColumnCount}
            FOR LOCAL col := 1 AS INT TO resultColumnCount
                sourceFields[col] := resultRdd:GetField(col)
            NEXT
            SqlWorkarea.GoTopChecked(resultRdd)
            FOR LOCAL rowIndex := 1 AS LONG TO rowCount
                FOR LOCAL columnIndex := 1 AS LONG TO resultColumnCount
                    // INSERT SELECT rejects NULL before the append reserves AUTOINC values.
                    VAR fieldInfo := columns[columnIndex]:Field
                    IF SqlAssignmentConversion.Generated(targetRdd, fieldInfo)
                        LOOP
                    ENDIF
                    VAR value := SqlAssignmentConversion.BatchValue(fieldInfo, SqlValue.FromField(resultRdd:GetValue(columnIndex)), sourceFields[columnIndex])
                    values[columnIndex] := SqlAssignmentConversion.CheckNull(fieldInfo, value)
                    SqlAssignmentConversion.CheckMemo(targetRdd, fieldInfo, value)
                NEXT

                AppendInsertRow(targetRdd, suppliedPredicate, { =>
                    FOR LOCAL columnIndex := 1 AS LONG TO resultColumnCount
                        SqlWorkarea.PutValueChecked(targetRdd, columns[columnIndex]:Position, values[columnIndex])
                    NEXT
                })
                // Each SELECT row is validated, and submitted in row buffering.
                FinishBatchRow(targetRdd, TRUE)
                tally++

                IF rowIndex < rowCount
                    SqlWorkarea.SkipChecked(resultRdd, 1)
                ENDIF
            NEXT
        ENDIF
        RETURN
END CLASS

END NAMESPACE
