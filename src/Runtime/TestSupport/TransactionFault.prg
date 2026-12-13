USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert

#include "..\..\Common\FoxProSql.xh"

BEGIN NAMESPACE XSharp.TestSupport


    INTERNAL SEALED CLASS TransactionFault IMPLEMENTS IDisposable
        PRIVATE INITONLY _operation AS STRING
        PRIVATE INITONLY _path AS STRING
        PRIVATE _remaining AS INT
        PRIVATE _skip AS INT

        INTERNAL CONSTRUCTOR(operation AS STRING, path := "" AS STRING, times := 1 AS INT, skip := 0 AS INT)
            SELF:_operation := operation
            SELF:_path := path
            SELF:_remaining := times
            SELF:_skip := skip
            Install({op, fileName => SELF:Check(op, fileName)})

        INTERNAL STATIC METHOD Install(callback AS Action<STRING, STRING>) AS VOID
            VAR journal := TYPEOF(DBFVFP):Assembly:GetType("XSharp.RDD.DbCommitJournal", TRUE)
            VAR hook := journal:GetMethod("SetStorageFault", System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static)
            hook:Invoke(NULL, <OBJECT>{callback})
            RETURN

        PRIVATE METHOD Check(op AS STRING, fileName AS STRING) AS VOID
            IF op == SELF:_operation .AND. fileName:IndexOf(SELF:_path, StringComparison.OrdinalIgnoreCase) >= 0
                IF SELF:_skip > 0
                    SELF:_skip -= 1
                ELSEIF SELF:_remaining > 0
                    SELF:_remaining -= 1
                    THROW IOException{"Injected " + op + " failure for " + fileName}
                ENDIF
            ENDIF
            RETURN

        PUBLIC METHOD Dispose() AS VOID
            Install(NULL)
            RETURN
        INTERNAL STATIC METHOD Probe(callback AS Action<STRING>) AS VOID
            VAR durable := TYPEOF(DbTransactionManager):Assembly:GetType("XSharp.RDD.DurableUndo", TRUE)
            VAR methodInfo := durable:GetMethod("SetProbe", System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static)
            methodInfo:Invoke(NULL, <OBJECT>{callback})
            RETURN

    END CLASS

END NAMESPACE
