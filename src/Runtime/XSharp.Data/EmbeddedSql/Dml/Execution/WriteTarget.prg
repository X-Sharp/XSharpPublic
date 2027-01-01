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
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlWriteTarget
    INTERNAL STATIC METHOD Open(name AS STRING, commandName AS STRING) AS IRdd
        VAR operation := IIF(commandName == "INSERT", SqlRddCapabilities.Insert, ;
            IIF(commandName == "UPDATE", SqlRddCapabilities.Update, SqlRddCapabilities.Delete))
        IF !SqlDatabaseAdapter.OpenTable(name, FALSE, OUT VAR actual, OUT VAR _, FALSE, operation)
            IF SqlCommandPolicy.IsCommon
                THROW Error{"Missing " + commandName + " target"}
            ENDIF
            RETURN NULL
        ENDIF
        VAR target := SqlWorkarea.GetRddRequired(actual, commandName)
        IF SqlCommandPolicy.GuardWrites
            IF !SqlRddDrivers.Capabilities(target):HasFlag(operation)
                THROW Error{"Unsupported SQL " + commandName + " target: " + name}
            ENDIF
            IF (LOGIC)target:Info(DBI_ISREADONLY, NULL)
                THROW Error{"Read-only SQL target: " + name}
            ENDIF
        ELSEIF target IS Workarea VAR area .AND. area:ReadOnly .AND. area:Driver == SqlDatabaseAdapter.VfpDriver
            VAR failure := SqlErrors.Create(SqlErrorCode.TableReadOnly, "Cannot update the cursor " + target:Alias + ", since it is read-only.")
            failure:Gencode := Gencode.EG_READONLY
            THROW failure
        ENDIF
        // VFP checks the preceding edit before binding columns or reading sources.
        // Its failure must not trigger cleanup for a rejected INSERT.
        PrepareBuffer(target)
        RETURN target

    INTERNAL STATIC METHOD PrepareBuffer(target AS IRdd) AS VOID
        VAR buffer := SqlDmlPredicate.BufferedTarget(target)
        IF buffer != NULL
            RuntimeState.LastRddError := NULL
            IF !buffer:PrepareBufferedWrite()
                SqlWorkarea.ThrowRddError("Prepare buffered SQL target", target:Alias)
            ENDIF
            Check(target)
        ENDIF
        RETURN

    // SQL acquires only the current row. An exclusive record lock would
    // release other locks that belong to the caller.
    INTERNAL STATIC METHOD WriteRecord(rdd AS IRdd, assignments AS System.Action) AS VOID
        VAR rules := rdd ASTYPE IDbWriteRules
        VAR legacy := rules == NULL .AND. !SqlCommandPolicy.GuardWrites
        // The stock FoxPro callbacks release caller locks on shared DBFs.
        // Leave custom callbacks and drivers in control of their own locking.
        IF legacy .AND. (!SqlCommandPolicy.StockLocks .OR. SqlTableDriver.TryResolve(rdd:Driver) == NULL)
            DbAutoLock()
            TRY
                WriteLegacy(rdd, assignments)
            FINALLY
                DbAutoUnLock()
            END TRY
            RETURN
        ENDIF
        VAR record := rdd:RecNo
        VAR acquire := rdd:Shared .AND. !(rdd IS IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1) .AND. ;
            !(LOGIC)rdd:RecInfo(DBRI_LOCKED, NULL, NULL) .AND. ;
            !(LOGIC)rdd:Info(DBI_ISFLOCK, NULL)
        RuntimeState.LastRddError := NULL
        IF acquire
            VAR info := DbLockInfo{}
            info:Method := DbLockInfo.LockMethod.Multiple
            info:RecId := record
            IF !rdd:Lock(REF info)
                VAR failure := SqlErrors.Create(SqlErrorCode.RecordInUse, "Record is in use by another user: " + rdd:Alias)
                failure:Gencode := Gencode.EG_LOCK
                THROW failure
            ENDIF
        ENDIF
        LOCAL writeFailure := NULL AS Exception
        TRY
            IF legacy
                WriteLegacy(rdd, assignments)
            ELSEIF assignments == NULL
                IF !rdd:Delete() .OR. !rdd:GoCold()
                    SqlWorkarea.ThrowRddError("DELETE", rdd:Alias)
                ENDIF
            ELSEIF rules == NULL
                assignments()
                IF !rdd:GoCold()
                    SqlWorkarea.ThrowRddError("UPDATE", rdd:Alias)
                ENDIF
            ELSEIF !rules:EditRecord(assignments)
                SqlWorkarea.ThrowRddError("UPDATE", rdd:Alias)
            ENDIF
        CATCH failure AS Exception
            writeFailure := failure
            THROW
        FINALLY
            IF acquire
                Unlock(rdd, record, writeFailure)
            ENDIF
        END TRY
        RETURN

    PRIVATE STATIC METHOD WriteLegacy(rdd AS IRdd, assignments AS System.Action) AS VOID
        IF assignments != NULL
            assignments()
        ELSEIF !DbDelete()
            SqlWorkarea.ThrowRddError("DELETE", rdd:Alias)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD Unlock(rdd AS IRdd, record AS DWORD, writeFailure AS Exception) AS VOID
        TRY
            IF !rdd:UnLock(record)
                SqlWorkarea.ThrowRddError("Unlock DML target", rdd:Alias)
            ENDIF
        CATCH cleanup AS Exception
            IF writeFailure != NULL
                THROW AggregateException{"DML write and unlock failed", writeFailure, cleanup}
            ENDIF
            THROW
        END TRY
        RETURN

    INTERNAL STATIC METHOD Check(rdd AS IRdd, expectedRecord := 0 AS LONG) AS VOID
        IF rdd:Area == 0 .OR. !Object.ReferenceEquals(RuntimeState.Workareas:GetRDD(rdd:Area), rdd) .OR. ;
            (expectedRecord > 0 .AND. rdd:RecNo != expectedRecord)
            THROW Error{"SQL write target changed during evaluation"}
        ENDIF
        SqlWorkarea.SelectAreaFast(rdd:Area)
        RETURN

    INTERNAL STATIC METHOD Position(targetRdd AS IRdd, targetRecord AS LONG) AS VOID
        Check(targetRdd)
        IF (LONG)targetRdd:RecNo != targetRecord
            SqlWorkarea.GoToChecked(targetRdd, (DWORD)targetRecord)
        ENDIF
        RETURN
END CLASS

END NAMESPACE
