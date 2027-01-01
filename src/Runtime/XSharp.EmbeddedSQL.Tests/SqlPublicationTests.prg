USING XSharp.TestSupport
USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING System.Diagnostics
USING System.Threading
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests


    [Xunit.Trait("Verification", "Durability")];
    PUBLIC CLASS SqlPublicationTests

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NestedSelectRetainsProtectionAfterClosingSource(baseline AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE read_rows FREE (id I)
                INSERT INTO read_rows VALUES (1)
                CLOSE TABLES
                VAR path := System.IO.Path.Combine(SetDefault(), "read_rows.dbf")
                VAR length := FileInfo{path}:Length
                USING VAR probe := FileStream{path, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                LOCAL offset := 281474976710656L AS INT64
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "read_rows", TRUE, TRUE))
                BEGIN USING VAR scope := DbStatementReads.BeginSelect()
                    SELECT id FROM read_rows WHERE id IN (SELECT id FROM read_rows) ;
                        UNION ALL SELECT id FROM read_rows INTO CURSOR nested_reads
                    XunitAssert.Equal(2, (INT)RecCount())
                    CLOSE TABLES
                    CheckLockByte(probe, offset, TRUE)
                END USING
                CheckLockByte(probe, offset, FALSE)
                XunitAssert.Equal(length, probe:Length)
            }, baseline)
            RETURN

        [Fact];
        PUBLIC METHOD PublisherWaitsForActiveSelect() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE first_rows FREE (id I, note M)
                INSERT INTO first_rows VALUES (1, "original")
                CREATE TABLE second_rows FREE (id I)
                INSERT INTO second_rows VALUES (1)
                CLOSE TABLES
                VAR signal := "XSharp" + Guid.NewGuid():ToString("N")
                USING VAR resume := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "second_rows.dbf"), "second_rows", TRUE, TRUE))
                USING VAR probe := FileStream{Path.Combine(SetDefault(), "second_rows.dbf"), FileMode.Open, FileAccess.Read, FileShare.ReadWrite}
                LOCAL writer := NULL AS TransactionWorker
                TRY
                    BEGIN USING VAR scope := DbStatementReads.BeginSelect()
                        SELECT id FROM second_rows INTO CURSOR old_rows
                        XunitAssert.Equal(1, (INT)FieldGet(1))
                        writer := TransactionWorker{"wait", signal}
                        writer:WaitReady()
                        // The publisher signals its intent while the original SELECT still owns the data byte.
                        VAR timer := Stopwatch.StartNew()
                        // No EXIT inside the CATCH: in the FoxPro dialect EXIT there leaves the TRY, not the loop (as in VFP).
                        LOCAL blocked := FALSE AS LOGIC
                        DO WHILE ! blocked
                            TRY
                                probe:Lock(281474976710657L, 1)
                                probe:Unlock(281474976710657L, 1)
                            CATCH failure AS IOException
                                XunitAssert.Equal(33, _AND(failure:HResult, 65535))
                                blocked := TRUE
                            END TRY
                            IF ! blocked
                                XunitAssert.True(timer:ElapsedMilliseconds < 10000)
                                Thread.Sleep(10)
                            ENDIF
                        ENDDO
                        VAR observer := DataSession{"waiting publisher"}
                        VAR previous := RuntimeState.SetDataSession(observer)
                        TRY
                            XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "second_rows.dbf"), "second_rows", TRUE, TRUE))
                            VAR conflict := XunitAssert.ThrowsAny<Error>({ =>
                                SELECT id FROM second_rows INTO CURSOR new_reader
                            })
                            XunitAssert.Equal((DWORD)Gencode.EG_LOCK_ERROR, conflict:GenCode)
                            XunitAssert.False(Used("new_reader"))
                        FINALLY
                            observer:CloseAll()
                            RuntimeState.SetDataSession(previous)
                        END TRY
                        SELECT id FROM second_rows INTO CURSOR still_old
                        XunitAssert.Equal(1, (INT)FieldGet(1))
                    END USING
                    XunitAssert.Equal(0, writer:Finish())
                    CheckLockByte(probe, 281474976710657L, FALSE)
                    SELECT id FROM second_rows INTO CURSOR committed_rows
                    XunitAssert.Equal(2, (INT)FieldGet(1))
                FINALLY
                    resume:Set()
                    writer?:Dispose()
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData("publish"), InlineData("restore"), InlineData("recover")];
        PUBLIC METHOD SharedReadsDuringPublication(role AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE first_rows FREE (id I, note M)
                INDEX ON id TAG byid CANDIDATE
                INSERT INTO first_rows VALUES (1, "original")
                CREATE TABLE second_rows FREE (id I)
                INSERT INTO second_rows VALUES (1)
                CLOSE TABLES
                FOREACH VAR name IN <STRING>{"second_rows", "first_rows"}
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), name + ".dbf"), name, TRUE, TRUE))
                NEXT
                DbGoTo(1)
                XunitAssert.Equal("original", (STRING)FieldGet(2))
                VAR signal := "XSharp" + Guid.NewGuid():ToString("N")
                USING VAR resume := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
                USING VAR writer := TransactionWorker{role, signal}
                writer:WaitReady()
                VAR rdd := RuntimeState.DataSession:CurrentWorkarea
                TRY
                    XunitAssert.Null(rdd:GetValue(2))
                    XunitAssert.NotNull(RuntimeState.LastRddError)
                    XunitAssert.Null(rdd:GetRec())
                    XunitAssert.False(rdd:GoTop())
                    XunitAssert.Equal(0u, rdd:RecCount)
                    DbSelectArea("second_rows")
                    XunitAssert.Null(RuntimeState.DataSession:CurrentWorkarea:GetValue(1))
                    VAR denied := XunitAssert.ThrowsAny<Error>({ => Seek(1, "first_rows", "byid") })
                    XunitAssert.Equal((DWORD)Gencode.EG_LOCK_ERROR, denied:GenCode)
                    XunitAssert.Equal("SECOND_ROWS", Alias():ToUpperInvariant())
                    LOCAL blocked := FALSE AS LOGIC
                    TRY
                        SELECT a.id, a.note FROM first_rows a JOIN second_rows b ON a.id = b.id INTO CURSOR busy_result
                    CATCH
                        blocked := TRUE
                    END TRY
                    XunitAssert.True(blocked)
                    XunitAssert.False(Used("busy_result"))
                FINALLY
                    resume:Set()
                END TRY
                XunitAssert.Equal(0, writer:Finish())
                DbSelectArea("first_rows")
                VAR expected := IIF(role == "publish", 2, 1)
                XunitAssert.Equal(expected, (INT)FieldGet(1))
                XunitAssert.Equal(IIF(role == "publish", "replacement", "original"), (STRING)FieldGet(2))
                XunitAssert.True(Seek(expected, "first_rows", "byid"))
                XunitAssert.False(Seek(3 - expected, "first_rows", "byid"))
                SELECT a.id, a.note FROM first_rows a JOIN second_rows b ON a.id = b.id INTO CURSOR good_result
                XunitAssert.Equal(1, (INT)RecCount())
                XunitAssert.Equal(expected, (INT)FieldGet(1))
            }, FALSE)
            RETURN

    END CLASS
END NAMESPACE
