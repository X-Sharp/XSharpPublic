USING XSharp.TestSupport
USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests


    [Xunit.Trait("Suite", "EmbeddedSQL")];
    [Xunit.Trait("Verification", "Durability")];
    PUBLIC CLASS TransactionStressTests
        PRIVATE STATIC PROPERTY Extended AS LOGIC GET Environment.GetEnvironmentVariable("XSHARP_TXN_STRESS") == "1"

        // A negative value represents a deleted row. Record numbers never change.
        PRIVATE STATIC METHOD VerifyRows(rows AS List<INT>) AS VOID
            XunitAssert.Equal(rows:Count, (INT)RecCount())
            FOR VAR index := 0 TO rows:Count - 1
                VAR expected := rows[index]
                XunitAssert.True(Seek(index + 1, "model_rows", "id"))
                XunitAssert.Equal(index + 1, (INT)RecNo())
                XunitAssert.Equal(expected < 0, Deleted())
                XunitAssert.Equal(Math.Abs(expected):ToString(), (STRING)FieldGet(2))
            NEXT
            XunitAssert.False(Seek(rows:Count + 1, "model_rows", "id"))
            RETURN

        [Fact];
        PUBLIC METHOD NestedChangesMatchReferenceModel() AS VOID
            RunInEmbeddedSqlScope({ =>
                SetDeleted(FALSE)
                CREATE TABLE model_rows FREE (id I, note M)
                INDEX ON id TAG id CANDIDATE
                VAR tablePath := (STRING)DbInfo(DBI_FULLPATH)
                FOR VAR seed := 1 TO IIF(Extended, 100, 10)
                    IF seed > 1
                        DbZap()
                    ENDIF
                    XunitAssert.True(MakeTransactable())
                    VAR randomizer := Random{seed}
                    VAR rows := List<INT>{}
                    VAR levels := Stack<List<INT>>{}
                    FOR VAR stepNumber := 1 TO IIF(Extended, 5000, 500)
                        VAR op := randomizer:Next(10)
                        IF levels:Count == 0 .OR. (op == 0 .AND. levels:Count < 5)
                            BEGIN TRANSACTION
                            levels:Push(List<INT>{rows})
                        ELSEIF op == 1
                            END TRANSACTION
                            levels:Pop()
                        ELSEIF op == 2
                            ROLLBACK
                            rows := levels:Pop()
                        ELSEIF rows:Count == 0 .OR. op == 3
                            DbAppend()
                            FieldPut(1, rows:Count + 1)
                            FieldPut(2, stepNumber:ToString())
                            DbCommit()
                            rows:Add(stepNumber)
                        ELSE
                            VAR index := randomizer:Next(rows:Count)
                            DbGoTo(index + 1)
                            IF op == 4
                                DbDelete()
                                rows[index] := -Math.Abs(rows[index])
                            ELSEIF op == 5
                                DbRecall()
                                rows[index] := Math.Abs(rows[index])
                            ELSE
                                FieldPut(2, stepNumber:ToString())
                                rows[index] := Math.Sign(rows[index]) * stepNumber
                            ENDIF
                            DbCommit()
                        ENDIF
                        XunitAssert.Equal(levels:Count, TxnLevel())
                        IF stepNumber % 100 == 0
                            VerifyRows(rows)
                        ENDIF
                    NEXT
                    DO WHILE TxnLevel() > 0
                        END TRANSACTION
                    ENDDO
                    DbCloseArea()
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "model_rows", FALSE, FALSE))
                    VerifyRows(rows)
                NEXT
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RepeatedTransactionsAndLargeAppendBatch() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE batch_rows FREE (id I)
                VAR tablePath := (STRING)DbInfo(DBI_FULLPATH)
                XunitAssert.True(MakeTransactable())
                VAR count := IIF(Extended, 100000, 1000)
                BEGIN TRANSACTION
                FOR VAR row := 1 TO count
                    DbAppend()
                    FieldPut(1, row)
                NEXT
                END TRANSACTION
                DbGoTo(1)
                FOR VAR cycle := 1 TO IIF(Extended, 10000, 100)
                    BEGIN TRANSACTION
                        FieldPut(1, -cycle)
                    IF cycle % 2 == 0
                        ROLLBACK
                    ELSE
                        END TRANSACTION
                    ENDIF
                    XunitAssert.False(DbTransactionManager.CleanupPending)
                NEXT
                DbCloseArea()
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "batch_rows", FALSE, FALSE))
                XunitAssert.Equal(count, (INT)RecCount())
                DbGoTo(1)
                XunitAssert.Equal(IIF(Extended, -9999, -99), (INT)FieldGet(1))
                FOR VAR row := 2 TO count
                    DbGoTo(row)
                    XunitAssert.Equal(row, (INT)FieldGet(1))
                NEXT
            }, FALSE)
            RETURN
    END CLASS

END NAMESPACE
