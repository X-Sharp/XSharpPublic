USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Data.Sql
USING XSharp.RDD
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    // The typed driver needs no memory variables. Debug captures a stack trace per scope on every read.
    #pragma options("memvar", off)
    PUBLIC CLASS ReadFaultRdd INHERIT DBFVFP
        INTERNAL Fault AS STRING
        INTERNAL FieldFaultRecord := 2u AS DWORD
        INTERNAL NextFault := "" AS STRING
        INTERNAL Hits AS INT
        INTERNAL QtyReads AS INT
        INTERNAL PositionReads AS INT
        INTERNAL ForwardSkips AS INT
        INTERNAL SeekKeys AS List<INT>
        INTERNAL FieldLookupsAfterSeek AS INT
        INTERNAL OnSkip AS Action
        INTERNAL FailWhen AS Func<LOGIC>

        PUBLIC CONSTRUCTOR()
            SUPER()

        PRIVATE METHOD FailOnce(operation AS STRING) AS LOGIC
            IF SELF:Fault != operation .OR. (SELF:FailWhen != NULL .AND. !SELF:FailWhen())
                RETURN FALSE
            ENDIF
            SELF:Fault := SELF:NextFault
            SELF:NextFault := ""
            SELF:Hits++
            RETURN TRUE

        PUBLIC OVERRIDE PROPERTY RecNo AS DWORD
            GET
                IF SELF:FailOnce("record")
                    THROW IOException{"Record position failed"}
                ENDIF
                RETURN SUPER:RecNo
            END GET
        END PROPERTY

        PUBLIC OVERRIDE METHOD GoTo(number AS DWORD) AS LOGIC
            IF number == 3 .AND. SELF:FailOnce("last")
                RETURN FALSE
            ENDIF
            IF number == 2 .AND. SELF:FailOnce("goto")
                RETURN FALSE
            ENDIF
            RETURN SUPER:GoTo(number)

        PUBLIC OVERRIDE METHOD Seek(info AS XSharp.RDD.Support.DbSeekInfo) AS LOGIC
            SELF:SeekKeys?:Add((INT)info:Value)
            IF SELF:FailOnce("seek")
                RETURN FALSE
            ENDIF
            RETURN SUPER:Seek(info)

        PUBLIC OVERRIDE METHOD OrderListFocus(info AS XSharp.RDD.Support.DbOrderInfo) AS LOGIC
            IF SELF:FailOnce("reject")
                RETURN FALSE
            ELSEIF SELF:FailOnce("ignore")
                RETURN TRUE
            ELSEIF SELF:FailOnce("storagefocus")
                RuntimeState.LastRddError := RddError{"Index focus failed"}
                RETURN FALSE
            ELSEIF SELF:FailOnce("before")
                THROW IOException{"Index focus failed"}
            ENDIF
            VAR changed := SUPER:OrderListFocus(info)
            IF SELF:FailOnce("after")
                THROW IOException{"Index focus changed before failure"}
            ENDIF
            RETURN changed

        PUBLIC OVERRIDE METHOD OrderInfo(nOrdinal AS DWORD, info AS XSharp.RDD.Support.DbOrderInfo) AS OBJECT
            IF nOrdinal == DBOI_NUMBER .AND. SELF:FailOnce("order")
                THROW IOException{"Index order failed"}
            ENDIF
            IF nOrdinal == DBOI_POSITION
                SELF:PositionReads++
                IF SELF:FailOnce("position")
                    THROW IOException{"Index position failed"}
                ELSEIF SELF:FailOnce("storage")
                    RuntimeState.LastRddError := RddError{"Index position failed"}
                    RETURN 0u
                ELSEIF SELF:FailOnce("missing")
                    RETURN 0u
                ELSEIF SELF:FailOnce("invalid")
                    RETURN SELF:RecCount + 1u
                ELSEIF SELF:FailOnce("short")
                    RETURN 65u
                ENDIF
            ENDIF
            RETURN SUPER:OrderInfo(nOrdinal, info)

        PUBLIC OVERRIDE METHOD GoBottom() AS LOGIC
            IF SELF:FailOnce("bottom")
                RETURN FALSE
            ENDIF
            RETURN SUPER:GoBottom()

        PUBLIC OVERRIDE METHOD Skip(count AS INT) AS LOGIC
            IF count == 1
                SELF:ForwardSkips++
            ENDIF
            VAR callback := SELF:OnSkip
            SELF:OnSkip := NULL
            callback?:Invoke()
            IF SELF:FailOnce("skipread")
                THROW IOException{"Index scan failed"}
            ENDIF
            IF SELF:FailOnce("incomplete")
                THROW InvalidOperationException{"Incomplete duplicate run"}
            ENDIF
            IF SELF:FailOnce("skip")
                RETURN FALSE
            ENDIF
            RETURN SUPER:Skip(count)

        PUBLIC OVERRIDE METHOD GoTop() AS LOGIC
            IF SELF:FailOnce("top")
                RETURN FALSE
            ENDIF
            RETURN SUPER:GoTop()

        PUBLIC OVERRIDE METHOD FieldIndex(fieldName AS STRING) AS INT
            IF SELF:SeekKeys != NULL .AND. SELF:SeekKeys:Count > 0
                SELF:FieldLookupsAfterSeek++
            ENDIF
            RETURN SUPER:FieldIndex(fieldName)

        PUBLIC OVERRIDE METHOD GetValue(position AS LONG) AS OBJECT
            IF position == 2
                SELF:QtyReads++
            ENDIF
            IF SELF:RecNo == SELF:FieldFaultRecord
                IF SELF:FailOnce("field") .OR. (position == 1 .AND. SELF:FailOnce("id"))
                    THROW IOException{"Field read failed"}
                ELSEIF SELF:FailOnce("key")
                    THROW InvalidOperationException{"Incomplete hash key"}
                ENDIF
            ENDIF
            RETURN SUPER:GetValue(position)
    END CLASS
    #pragma options("memvar", default)

    PUBLIC CLASS StableReadFaultRdd INHERIT ReadFaultRdd
    END CLASS

    PUBLIC CLASS RddReadFailureTests
        PRIVATE STATIC METHOD Prepare(driver AS Type, shared := TRUE AS LOGIC) AS IRdd
            CREATE TABLE faultrows FREE (id I, qty I NULL)
            INSERT INTO faultrows VALUES (1, 10)
            INSERT INTO faultrows VALUES (2, 20)
            INSERT INTO faultrows VALUES (3, .NULL.)
            RETURN OpenFaultRows(driver, shared)

        PRIVATE STATIC METHOD OpenFaultRows(driver AS Type, shared AS LOGIC) AS IRdd
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbCloseArea()
            Check.True(CoreDb.UseArea(TRUE, driver, path, "faultrows", shared, FALSE))
            RETURN RuntimeState.DataSession:CurrentWorkarea

        #pragma options("fox3", on)
        [Fact];
        PUBLIC METHOD FoxFieldReadFailure() AS VOID
            RunInEmbeddedSqlScope({ =>
                LOCAL qty := 99 AS INT
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                DbGoTo(2)
                driver:Fault := "field"
                Check.Throws<IOException>((Action){ => Check.Equal(20, qty) })
                Check.Equal(1, driver:Hits)
                Check.Equal(99, m.qty)
                Check.Equal(20, qty)
                Check.Equal(2, (INT)RecNo())
                SELECT qty, m.qty AS saved FROM faultrows WHERE id = 2 INTO CURSOR checkedrow
                VerifyTable(1, "Field read and caller local after a read failure", TRUE, {{20, 99}})
            }, FALSE)
            RETURN
        #pragma options("fox3", default)

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD FilterDuringJoin(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                CREATE CURSOR feed (id I)
                FOR VAR n := 1 TO 6
                    INSERT INTO feed VALUES (n)
                NEXT
                INDEX ON id TAG byid
                OrdSetFocus(0)
                driver:OnSkip := { =>
                    VAR saved := Select()
                    TRY
                        DbSelectArea("feed")
                        DbSetFilter("id = 6")
                    FINALLY
                        DbSelectArea(saved)
                    END TRY
                }
                VAR before := SqlOptimizationCount("IndexJoins")
                SELECT f.id FROM faultrows f JOIN feed j ON f.id = j.id INTO CURSOR matches
                VerifyTable(3, "Filter changed between probes", TRUE, {{1}, {2}, {3}})
                VerifySqlOptimization("IndexJoins", before)
                DbSelectArea("feed")
                Check.Equal("id = 6", DbFilter())
                DbGoTop()
                Check.Equal(6, (INT)RecNo())
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD JoinLookupStartup(indexed AS LOGIC, emptyOuter AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                FOR VAR n := 4 TO 20
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                IF indexed
                    INDEX ON id TAG byid
                    OrdSetFocus(0)
                ENDIF
                DbGoTo(3)
                CREATE CURSOR feed (id I)
                INSERT INTO feed VALUES (20)
                INSERT INTO feed VALUES (1)
                INSERT INTO feed VALUES (21)
                INDEX ON id TAG byid
                OrdSetFocus(0)
                IF emptyOuter
                    FOR VAR n := 1 TO 3
                        DbGoTo(n)
                        DbDelete()
                    NEXT
                ENDIF
                SetDeleted(emptyOuter)
                DbGoTo(3)
                VAR outerRdd := RuntimeState.DataSession:CurrentWorkarea
                VAR sql := "SELECT j.id FROM feed j JOIN faultrows f ON j.id = f.id" + ;
                    IIF(emptyOuter, "", " WHERE j.id = 1") + " INTO CURSOR joined"
                VAR hashes := SqlOptimizationCount("HashJoins")
                VAR indexes := SqlOptimizationCount("IndexJoins")
                // Even with no visible rows the inner source must be positioned after the outer one.
                driver:FailWhen := { => Used("joined") .AND. IIF(emptyOuter, outerRdd:EoF, outerRdd:RecNo == 2) }
                driver:Fault := "top"
                _TALLY := 77
                Check.ThrowsAny<RddError>({ => __SqlSelect(sql) })
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("joined"))
                Check.Equal("FEED", Alias())
                Check.Equal(3, (INT)RecNo())
                Check.Equal(3, (INT)driver:RecNo)

                __SqlSelect(sql)
                IF emptyOuter
                    VerifyTable(0, sql, TRUE)
                ELSE
                    VerifyTable(1, sql, TRUE, {{1}})
                ENDIF
                Check.Equal(IIF(indexed, 0, 2), SqlOptimizationCount("HashJoins") - hashes)
                Check.Equal(IIF(indexed, 2, 0), SqlOptimizationCount("IndexJoins") - indexes)
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD JoinCountReadFailure(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                UPDATE faultrows SET id = 1
                DbGoTo(3)
                CREATE CURSOR feed (id I)
                FOR VAR n := 1 TO 6
                    INSERT INTO feed VALUES (1)
                NEXT
                VAR plans := SqlOptimizationCount("JoinCountPlans")
                LOCAL execute := { =>
                    SELECT COUNT(*) AS hits FROM feed j JOIN faultrows f ON j.id = f.id INTO CURSOR counts
                } AS Action
                // A custom driver can fail on the second member of a duplicate bucket.
                driver:Fault := "goto"
                _TALLY := 77
                Check.ThrowsAny<RddError>(execute)
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.Equal("FEED", Alias())
                Check.Equal(3, (INT)driver:RecNo)
                Check.False(Used("counts"))
                execute()
                VerifyTable(1, "Retry after a duplicate read failure", TRUE, {{18}})
                Check.Equal(plans, SqlOptimizationCount("JoinCountPlans"))
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD RunWithShortJoinSource(execute AS Action) AS VOID
            // Twin = 1 occupies records 1..949. The lower rank probe also reads
            // the first key in the tag, Twin = 0, in the last ten records.
            VAR stream := (FileStream)DbInfo(DBI_FILESTREAM)
            VAR tail := BYTE[]{11 * RecSize()}
            VAR offset := stream:Length - tail:Length
            Check.True(stream:SafeReadAt(offset, tail, tail:Length))
            TRY
                stream:SetLength(offset)
                execute()
            FINALLY
                Check.True(stream:SafeWriteAt(offset, tail, tail:Length))
            END TRY
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TemporaryIndexReadFailure(spill AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
                VAR disk := RuntimeState.SqlOptimizeTemporaryDiskIndexes
                VAR memoryLimit := RuntimeState.SqlTemporaryIndexMemoryLimit
                TRY
                    RuntimeState.SqlOptimizeTemporaryIndexes := TRUE
                    RuntimeState.SqlOptimizeTemporaryDiskIndexes := spill
                    RuntimeState.SqlTemporaryIndexMemoryLimit := 65536
                    SET DELETED OFF
                    SET OPTIMIZE ON
                    SqlRddDrivers.Register(TYPEOF(StableReadFaultRdd), SqlRddCapabilities.StableFields)
                    CREATE TABLE faultrows FREE (id I)
                    FOR VAR i := 1 TO IIF(spill, 2048, 128)
                        INSERT INTO faultrows VALUES (i)
                    NEXT
                    VAR driver := (ReadFaultRdd)OpenFaultRows(TYPEOF(StableReadFaultRdd), FALSE)
                    CREATE CURSOR feed (id I)
                    FOR VAR i := 1 TO 32
                        INSERT INTO feed VALUES (1)
                    NEXT
                    DbSelectArea("faultrows")
                    DbGoTo(64)
                    VAR sql := "SELECT COUNT(*) FROM feed f JOIN faultrows b ON b.Id >= f.Id AND b.Id <= f.Id"
                    VAR before := SqlOptimizationCount("TemporaryIndexBuilds")
                    VAR runs := SqlOptimizationCount("TemporarySortedRuns")
                    IF spill
                        driver:FieldFaultRecord := 1024u
                    ENDIF
                    driver:Fault := "id"
                    Check.ThrowsAny<IOException>({ => __SqlSelect(sql + " INTO CURSOR broad_out") })
                    Check.Equal(spill, SqlOptimizationCount("TemporarySortedRuns") > runs)
                    Check.False(Used("broad_out"))
                    Check.Equal("FAULTROWS", Alias())
                    Check.Equal(64, (INT)RecNo())
                    Check.Equal(0, (INT)IndexOrd())
                    Check.Equal(before, SqlOptimizationCount("TemporaryIndexBuilds"))
                    __SqlSelect(sql + " INTO CURSOR broad_out")
                    VerifyTable(1, sql, TRUE, {{32}})
                    Check.Equal(before + 1, SqlOptimizationCount("TemporaryIndexBuilds"))
                FINALLY
                    RuntimeState.SqlTemporaryIndexMemoryLimit := memoryLimit
                    RuntimeState.SqlOptimizeTemporaryDiskIndexes := disk
                    RuntimeState.SqlOptimizeTemporaryIndexes := saved
                END TRY
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD JoinSpanReadFailure() AS VOID
            BroadRangeTests.WithPointRows(FALSE, { =>
                CREATE CURSOR feed (id I)
                INSERT INTO feed VALUES (1)
                DbSelectArea("broad_rows")
                VAR sql := "SELECT COUNT(*) FROM feed f JOIN broad_rows b ON f.id = b.twin"
                VAR spans := SqlOptimizationCount("JoinSpanCounts")
                _TALLY := 77
                RunWithShortJoinSource({ =>
                    VAR failure := Check.ThrowsAny<RddError>({ => __SqlSelect(sql + " INTO CURSOR broad_out") })
                    Check.Equal((DWORD)Gencode.EG_READ, failure:GenCode)
                })
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("broad_out"))
                Check.Equal("BROAD_ROWS", Alias())
                Check.Equal(512, (INT)RecNo())
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(spans, SqlOptimizationCount("JoinSpanCounts"))
                BroadRangeTests.VerifyRows(sql, {{949}})
                Check.Equal(spans + 1, SqlOptimizationCount("JoinSpanCounts"))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD InsertSelectTargetPosition(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                DbGoTo(1)
                CREATE CURSOR feed (id I, qty I)
                INSERT INTO feed VALUES (7,27)
                VAR areas := RuntimeState.DataSession:OpenAliases:Count
                FOR VAR attempt := 1 TO 2
                    driver:Fault := "last"
                    _TALLY := 5
                    RuntimeState.Tally := 9
                    Check.ThrowsAny<RddError>({ =>
                        IF attempt == 1
                            INSERT INTO faultrows SELECT * FROM feed WHERE id < 0
                        ELSE
                            INSERT INTO faultrows SELECT * FROM feed
                        ENDIF
                    })
                    Check.Equal(attempt, driver:Hits)
                    Check.Equal(1, (INT)driver:RecNo)
                    Check.Equal(3, (INT)driver:RecCount)
                    Check.Equal(5, (INT)_TALLY)
                    Check.Equal(9, (INT)RuntimeState.Tally)
                    Check.Equal("FEED", Alias())
                    Check.Equal(areas, RuntimeState.DataSession:OpenAliases:Count)
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TargetRead(disabled AS LOGIC) AS VOID
            FOREACH VAR deleting IN <LOGIC>{TRUE, FALSE}
                RunInEmbeddedSqlScope({ =>
                    VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                    driver:Fault := "goto"
                    _TALLY := 77
                    Check.ThrowsAny<Error>({ =>
                        IF deleting
                            DELETE FROM faultrows
                        ELSE
                            UPDATE faultrows SET qty = qty + 1
                        ENDIF
                    })
                    Check.Equal(1, driver:Hits)
                    Check.Equal(77, (INT)_TALLY)
                    DbCloseArea()
                    Check.True(DbUseArea(TRUE, "DBFVFP", "faultrows", "faultrows", TRUE, FALSE))
                    SetDeleted(FALSE)
                    FOR VAR n := 1 TO 3
                        DbGoTo(n)
                        Check.Equal(deleting .AND. n == 1, Deleted())
                        IF n == 3
                            Check.True(IsNull(FieldGet(2)))
                        ELSE
                            Check.Equal(10*n + IIF(!deleting .AND. n == 1, 1, 0), (INT)FieldGet(2))
                        ENDIF
                    NEXT
                }, disabled)
            NEXT
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ScanRead(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                FOREACH VAR operation IN <STRING>{"skip", "top", "field"}
                    driver:Fault := operation
                    VAR hits := driver:Hits
                    VAR failure := Check.ThrowsAny<Exception>({ =>
                        SELECT id, qty FROM faultrows INTO CURSOR failedresult
                    })
                    Check.Equal(hits+1, driver:Hits)
                    IF operation == "field"
                        Check.IsType<IOException>(failure)
                    ELSE
                        Check.IsAssignableFrom<Error>(failure)
                    ENDIF
                    Check.False(Used("failedresult"))
                    Check.Equal("FAULTROWS", Alias():ToUpperInvariant())
                NEXT
                SELECT id FROM faultrows WHERE qty IS NULL INTO CURSOR goodresult
                Check.Equal(3, (INT)FieldGet(1))
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SourceRead(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                CREATE CURSOR otherrows (id I, qty I)
                INSERT INTO otherrows VALUES (2, 100)
                VAR areas := RuntimeState.DataSession:OpenAliases:Count
                FOREACH VAR command IN <STRING>{ ;
                    "SELECT f.id FROM otherrows o JOIN faultrows f ON f.id=o.id INTO CURSOR failedresult", ;
                    "SELECT f.id FROM otherrows o LEFT JOIN faultrows f ON f.id=o.id INTO CURSOR failedresult", ;
                    "SELECT id FROM otherrows WHERE id IN (SELECT id FROM faultrows) INTO CURSOR failedresult", ;
                    "SELECT id FROM otherrows o WHERE EXISTS (SELECT id FROM faultrows f WHERE f.id=o.id) INTO CURSOR failedresult", ;
                    "SELECT id FROM otherrows UNION ALL SELECT id FROM faultrows INTO CURSOR failedresult"}
                    driver:Fault := "field"
                    Check.ThrowsAny<IOException>({ => __SqlSelect(command) })
                    Check.Equal("", driver:Fault)
                    Check.False(Used("failedresult"))
                    Check.Equal(areas, RuntimeState.DataSession:OpenAliases:Count)
                NEXT
                driver:Fault := "field"
                _TALLY := 77
                Check.ThrowsAny<IOException>({ =>
                    INSERT INTO otherrows SELECT id, qty FROM faultrows
                })
                Check.Equal(77, (INT)_TALLY)
                FOREACH VAR deleting IN <LOGIC>{TRUE, FALSE}
                    driver:Fault := "goto"
                    Check.ThrowsAny<RddError>({ =>
                        IF deleting
                            DELETE otherrows FROM faultrows WHERE otherrows.id = faultrows.id
                        ELSE
                            UPDATE otherrows SET qty = faultrows.qty FROM faultrows WHERE otherrows.id = faultrows.id
                        ENDIF
                    })
                    Check.Equal("", driver:Fault)
                    Check.Equal(77, (INT)_TALLY)
                    Check.Equal(1, (INT)RecCount())
                    Check.False(Deleted())
                    Check.Equal(100, (INT)FieldGet(2))
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData("goto", "left"), InlineData("field", "left"), InlineData("goto", "right"), InlineData("field", "right")];
        [InlineData("id", "flat"), InlineData("id", "grouped")];
        PUBLIC METHOD StreamingOuterJoinFailure(operation AS STRING, shape AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                DbGoTo(3)
                CREATE CURSOR feed (id I)
                INSERT INTO feed VALUES (1)
                VAR multi := shape == "flat" .OR. shape == "grouped"
                VAR diagnostic := "StreamingOuterJoins"
                IF multi
                    diagnostic := IIF(shape == "flat", "StreamingMultiTableJoins", "StreamingGroupedJoins")
                    CREATE CURSOR extra (id I)
                    INSERT INTO extra VALUES (9)
                    INSERT INTO extra VALUES (1)
                    DbGoTo(1)
                ENDIF
                VAR areas := RuntimeState.Workareas
                VAR caller := areas:CurrentWorkarea
                VAR plans := SqlOptimizationCount(diagnostic)
                LOCAL execute := { =>
                    // Only the first ON reads f.id in the three-table queries.
                    IF shape == "flat"
                        SELECT f.qty, x.id AS matched FROM faultrows f LEFT JOIN feed j ON f.id <= j.id ;
                            LEFT JOIN extra x ON j.id = x.id INTO CURSOR joined
                    ELSEIF shape == "grouped"
                        SELECT f.qty, x.id AS matched FROM (faultrows f LEFT JOIN feed j ON f.id <= j.id) ;
                            LEFT JOIN extra x ON j.id = x.id INTO CURSOR joined
                    ELSEIF shape == "right"
                        SELECT f.id, j.id AS matched FROM feed j RIGHT JOIN faultrows f ON j.id = f.id INTO CURSOR joined
                    ELSE
                        SELECT f.id, j.id AS matched FROM faultrows f LEFT JOIN feed j ON f.id = j.id INTO CURSOR joined
                    ENDIF
                } AS Action
                // Skip can also call GoTo during the initial record-number scan.
                driver:FailWhen := { => Used("joined") .AND. areas:GetRDD(areas:FindAlias("joined")):RecCount == 1 }
                driver:Fault := operation
                _TALLY := 77
                IF operation == "field" .OR. operation == "id"
                    Check.ThrowsAny<IOException>(execute)
                ELSE
                    Check.ThrowsAny<RddError>(execute)
                ENDIF
                Check.Equal(plans + 1, SqlOptimizationCount(diagnostic))
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("joined"))
                Check.Same(caller, areas:CurrentWorkarea)
                Check.Equal(1, (INT)caller:RecNo)
                Check.Equal(3, (INT)driver:RecNo)
                Check.Equal(IIF(multi, 3, 2), areas:OpenAliases:Count)

                driver:FailWhen := NULL
                execute()
                Check.Equal(plans + 2, SqlOptimizationCount(diagnostic))
                VAR original := areas:CurrentWorkarea
                // An existing target must survive a failed ON evaluation.
                driver:Fault := IIF(multi, "id", "field")
                Check.ThrowsAny<IOException>(execute)
                Check.Equal(plans + 2, SqlOptimizationCount(diagnostic))
                Check.Same(original, areas:CurrentWorkarea)
                IF multi
                    VerifyTable(3, "Preserve the successful retry", TRUE, {{10,1}, {20,NULL}, {NULL,NULL}})
                ELSE
                    VerifyTable(3, "Preserve the successful retry", TRUE, {{1,1}, {2,NULL}, {3,NULL}})
                ENDIF
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE, FALSE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE), InlineData(FALSE, TRUE)];
        PUBLIC METHOD JoinedExistsRead(disabled AS LOGIC, grouped AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                DbGoTo(3)
                CREATE CURSOR joinfeed (id I)
                INSERT INTO joinfeed VALUES (1)
                INSERT INTO joinfeed VALUES (2)
                DbGoTo(2)
                VAR feed := RuntimeState.Workareas:CurrentWorkarea
                CREATE CURSOR caller (qty I)
                INSERT INTO caller VALUES (10)
                VAR original := RuntimeState.Workareas:CurrentWorkarea
                VAR optimize := RuntimeState.Optimize
                LOCAL execute := { =>
                    TRY
                        SET OPTIMIZE ON
                        IF grouped
                            SELECT c.qty FROM caller c WHERE EXISTS ;
                                (SELECT 1 FROM (faultrows f LEFT JOIN joinfeed j ON f.id <= j.id) WHERE f.qty=c.qty) INTO CURSOR probe_rows
                        ELSE
                            SELECT c.qty FROM caller c WHERE EXISTS ;
                                (SELECT 1 FROM joinfeed j JOIN faultrows f ON j.id=f.id WHERE f.qty=c.qty) INTO CURSOR probe_rows
                        ENDIF
                    FINALLY
                        RuntimeState.Optimize := optimize
                    END TRY
                } AS Action

                // The first pair qualifies. Only the full scan reads the faulty second record.
                driver:Fault := "field"
                IF disabled
                    Check.ThrowsAny<IOException>(execute)
                ENDIF
                VAR created := 0
                LOCAL observe := { sender, args =>
                    IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileCreate
                        created++
                    ENDIF
                } AS XSharp.DbNotifyEventHandler
                CoreDb.Notify += observe
                TRY
                    execute()
                FINALLY
                    CoreDb.Notify -= observe
                END TRY
                Check.Equal(IIF(disabled, 2, 1), created)
                Check.Equal(1, (INT)_TALLY)
                Check.Equal(10, (INT)FieldGet(1))
                Check.Equal(3, (INT)driver:RecNo)
                Check.Equal(2, (INT)feed:RecNo)
                USE IN probe_rows

                // The first pair now fails WHERE, so both modes must reach the fault.
                SELECT caller
                FieldPut(1, 20)
                driver:Fault := "field"
                _TALLY := 77
                Check.ThrowsAny<IOException>(execute)
                Check.Equal(IIF(disabled, 2, 1), driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.Same(original, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(3, (INT)driver:RecNo)
                Check.Equal(2, (INT)feed:RecNo)
                Check.Equal(3, RuntimeState.Workareas:OpenAliases:Count)
                Check.False(Used("probe_rows"))
                IF !grouped
                    TRY
                        SET OPTIMIZE ON
                        // A late read error takes precedence over the first row's two scalar matches.
                        driver:Fault := "field"
                        Check.ThrowsAny<IOException>({ =>
                            SELECT (SELECT f.qty FROM faultrows f CROSS JOIN joinfeed j) AS Hit FROM caller INTO CURSOR probe_rows
                        })
                        Check.Equal(77, (INT)_TALLY)
                        Check.Same(original, RuntimeState.Workareas:CurrentWorkarea)
                        Check.Equal(3, (INT)driver:RecNo)
                        Check.Equal(2, (INT)feed:RecNo)
                        Check.False(Used("probe_rows"))

                        created := 0
                        CoreDb.Notify += observe
                        SELECT c.qty, (SELECT f.qty FROM faultrows f JOIN joinfeed j ON f.id=j.id WHERE j.id=1) AS Hit ;
                            FROM caller c WHERE c.qty IN (SELECT f.qty FROM faultrows f JOIN joinfeed j ON f.id=j.id) INTO CURSOR probe_rows
                        Check.Equal(IIF(disabled, 3, 1), created)
                        VerifyTable(1, "Joined scalar and IN recover after failed read", TRUE, {{20, 10}})
                    FINALLY
                        CoreDb.Notify -= observe
                        RuntimeState.Optimize := optimize
                    END TRY
                ENDIF
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SelfReplacingReadFailure(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                CREATE CURSOR caller (id I)
                VAR selected := RuntimeState.Workareas:CurrentWorkarea
                _TALLY := 5
                RuntimeState.Tally := 9
                Check.ThrowsAny<Error>({ =>
                    SELECT missingcolumn FROM faultrows INTO CURSOR faultrows
                })
                Check.Same(driver, RuntimeState.Workareas:GetRDD(driver:Area))
                driver:Fault := "field"
                Check.ThrowsAny<IOException>({ =>
                    SELECT id FROM faultrows INTO CURSOR faultrows
                })
                Check.Equal(1, driver:Hits)
                Check.False(Used("faultrows"))
                Check.Same(selected, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(1, RuntimeState.Workareas:OpenAliases:Count)
                Check.Equal(5, (INT)_TALLY)
                Check.Equal(9, (INT)RuntimeState.Tally)
                Check.True(DbUseArea(TRUE, "DBFVFP", path, "faultrows", FALSE, TRUE))
                Check.Equal(3, (INT)RecCount())
            }, disabled)
            RETURN

        [Fact];
        PUBLIC METHOD SelfReplacingTargetReused() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                VAR areas := RuntimeState.Workareas
                VAR target := driver:Area
                CREATE CURSOR unrelated (id I)
                INSERT INTO unrelated VALUES (42)
                VAR bystander := areas:CurrentWorkarea
                driver:OnSkip := { =>
                    Check.True(areas:MoveArea(driver, areas:FindEmptyArea(TRUE), "moved"))
                    Check.True(areas:MoveArea(bystander, target, "faultrows"))
                }
                Check.ThrowsAny<Error>({ =>
                    SELECT id FROM faultrows INTO CURSOR faultrows READWRITE
                })
                Check.Same(bystander, areas:GetRDD(target))
                Check.Equal(target, areas:FindAlias("faultrows"))
                Check.Equal(42, (INT)bystander:GetValue(1))
                Check.Equal(1, areas:OpenAliases:Count)
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE, FALSE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE), InlineData(FALSE, TRUE)];
        PUBLIC METHOD JoinedDmlRestoreFailure(disabled AS LOGIC, joined AS LOGIC) AS VOID
            FOREACH VAR deleting IN <LOGIC>{TRUE, FALSE}
                RunInEmbeddedSqlScope({ =>
                    VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                    DbGoTo(0)
                    IF joined
                        CREATE CURSOR feed (id I)
                        INSERT INTO feed VALUES (1)
                        INSERT INTO feed VALUES (2)
                        INSERT INTO feed VALUES (3)
                        DbSetFilter("id = 3")
                        DbGoTo(1)
                    ENDIF
                    CREATE CURSOR destrows (id I, qty I)
                    INSERT INTO destrows VALUES (2, 100)
                    IF joined
                        INSERT INTO destrows VALUES (2, 100)
                    ENDIF
                    LOCAL execute AS Action
                    execute := { =>
                        IF joined .AND. deleting
                            DELETE destrows FROM faultrows, feed WHERE destrows.id = faultrows.id
                        ELSEIF joined
                            UPDATE destrows SET qty = faultrows.qty FROM faultrows, feed WHERE destrows.id = faultrows.id
                        ELSEIF deleting
                            DELETE destrows FROM faultrows WHERE destrows.id = faultrows.id
                        ELSE
                            UPDATE destrows SET qty = faultrows.qty FROM faultrows WHERE destrows.id = faultrows.id
                        ENDIF
                    }
                    driver:Fault := "field"
                    driver:NextFault := "bottom"
                    _TALLY := 77
                    VAR failure := Check.ThrowsAny<AggregateException>(execute)
                    Check.IsType<IOException>(failure:InnerExceptions[0])
                    Check.IsType<RddError>(failure:InnerExceptions[1])
                    Check.Equal(2, driver:Hits)
                    Check.Equal(77, (INT)_TALLY)
                    Check.Equal("DESTROWS", Alias():ToUpperInvariant())
                    Check.False(Deleted())
                    Check.Equal(100, (INT)FieldGet(2))

                    DbSelectArea("faultrows")
                    DbGoTo(0)
                    DbSelectArea("destrows")
                    driver:Fault := "bottom"
                    VAR cleanup := Check.ThrowsAny<AggregateException>(execute)
                    Check.Single(cleanup:InnerExceptions)
                    Check.IsType<RddError>(cleanup:InnerExceptions[0])
                    Check.Equal(3, driver:Hits)
                    Check.Equal("DESTROWS", Alias():ToUpperInvariant())
                    Check.Equal(deleting, Deleted())
                    Check.Equal(IIF(deleting, 100, 20), (INT)FieldGet(2))
                    IF joined
                        DbSelectArea("feed")
                        Check.Equal(1, (INT)RecNo())
                        Check.Equal("id = 3", DbFilter())
                    ENDIF
                }, disabled)
            NEXT
            RETURN

        [Fact];
        PUBLIC METHOD AlterSourceFailure() AS VOID
            RunInEmbeddedSqlScope({ =>
                Prepare(TYPEOF(DBFVFP))
                VAR injected := IOException{"ALTER source unavailable"}
                LOCAL deny := { sender, args =>
                    IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileOpen .AND. ;
                       sender:Alias:StartsWith("SQLSRC", StringComparison.OrdinalIgnoreCase)
                        THROW injected
                    ENDIF
                } AS XSharp.DbNotifyEventHandler
                CoreDb.Notify += deny
                TRY
                    VAR failure := Check.ThrowsAny<Error>({ =>
                        ALTER TABLE faultrows ADD COLUMN extra I
                    })
                    Check.Equal(injected:Message, failure:Message)
                FINALLY
                    CoreDb.Notify -= deny
                END TRY
                Check.Equal(0, (INT)FieldPos("extra"))
                Check.Equal(3, (INT)RecCount())
                ALTER TABLE faultrows ADD COLUMN extra I
                Check.Equal(3, (INT)FieldPos("extra"))
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ResultCopyFailure(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                PRIVATE savedRows := __FoxArray{1,2}
                savedRows[1,1] := 40
                savedRows[1,2] := 50
                driver:Fault := "field"
                Check.ThrowsAny<IOException>({ =>
                    XSharp.VFP.FoxEmbeddedSQL.CopySelectCursorToArray("faultrows", "savedRows")
                })
                Check.Equal(1, (INT)ALen(savedRows, 1))
                Check.Equal(40, (INT)savedRows[1,1])
                Check.Equal(50, (INT)savedRows[1,2])
                driver:Fault := "skip"
                Check.ThrowsAny<Exception>({ =>
                    XSharp.VFP.FoxEmbeddedSQL.CopySelectCursorToTable("faultrows", "failedcopy")
                })
                Check.False(File.Exists(Path.Combine(SetDefault(), "failedcopy.dbf")))
                Check.True(Used("faultrows"))
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DestinationFailure(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                INDEX ON id TAG byid
                DbSetFilter("id > 1")
                driver:Fault := "skip"
                Check.ThrowsAny<RddError>({ =>
                    SELECT id FROM faultrows INTO TABLE failedtable
                })
                Check.False(File.Exists(Path.Combine(SetDefault(), "failedtable.dbf")))
                Check.Equal("BYID", ((STRING)OrdName()):ToUpperInvariant())
                Check.False(String.IsNullOrEmpty(driver:FilterText))
                driver:Fault := "field"
                PRIVATE savedResult := 42
                // The projection reads the field directly, outside filter evaluation.
                VAR failure := Check.ThrowsAny<IOException>({ =>
                    SELECT id FROM faultrows INTO ARRAY savedResult
                })
                Check.Equal("Field read failed", failure:Message)
                Check.Equal(42, (INT)savedResult)
                Check.Equal(1, RuntimeState.DataSession:OpenAliases:Count)
                DbGoTop()
                Check.Equal(2, (INT)RecNo())
            }, disabled)
            RETURN

        [Fact];
        PUBLIC METHOD IndexRead() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                INDEX ON id TAG byid
                OrdSetFocus(0)
                SET OPTIMIZE ON
                driver:Fault := "seek"
                Check.ThrowsAny<RddError>({ =>
                    SELECT id FROM faultrows WHERE id = 2 INTO CURSOR failedresult
                })
                Check.Equal(1, driver:Hits)
                Check.False(Used("failedresult"))
                SELECT id FROM faultrows WHERE id = 9 INTO CURSOR emptyresult
                Check.Equal(0, (INT)RecCount())
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD PartialBitmapEvaluation(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                INDEX ON qty TAG byqty
                OrdSetFocus(0)
                DbGoTo(1)
                driver:Fault := "id"
                SELECT qty FROM faultrows WHERE qty + 0 > 100 AND qty = 20 AND id > 0 INTO CURSOR nohits
                Check.Equal(0, driver:Hits)
                Check.Equal(0, (INT)_TALLY)
                SELECT faultrows
                LOCAL execute := { =>
                    SELECT qty FROM faultrows WHERE qty = .NULL. AND qty = 20 AND id > 0 INTO CURSOR failedresult
                } AS Action
                Check.ThrowsAny<IOException>(execute)
                Check.Equal(1, driver:Hits)
                Check.False(Used("failedresult"))
                Check.Equal(1, (INT)RecNo())
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD WithOptimization(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR savedOptimize := RuntimeState.Optimize
                TRY
                    SET OPTIMIZE ON
                    work()
                FINALLY
                    RuntimeState.Optimize := savedOptimize
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD OptimizeFaultRows() AS INT
            VAR aliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
            aliases["faultrows"] := "faultrows"
            VAR candidates := QueryOptimizer.OptimizeQuery(ParseSqlExpressionForTest("faultrows.id = 1"), 3, aliases, TRUE)
            Check.True(candidates:GetMatchState(1) == RecordBitmap.RecordMatchState.Match)
            RETURN (INT)candidates:CountMatches()

        [Theory, InlineData("record"), InlineData("order"), InlineData("skipread")];
        PUBLIC METHOD OptimizerScopeFailure(operation AS STRING) AS VOID
            WithOptimization(FALSE, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                INDEX ON id TAG byid
                OrdSetFocus(0)
                DbSetFilter("id > 1")
                DbGoTo(2)
                driver:Found := TRUE
                CREATE CURSOR feed (id I)
                VAR caller := RuntimeState.DataSession:CurrentWorkarea
                driver:FailWhen := { => RuntimeState.DataSession:CurrentWorkarea == driver }
                driver:Fault := operation
                IF operation == "skipread"
                    // The initial read and failed position restoration must both be observable.
                    driver:NextFault := "goto"
                    VAR failure := Check.ThrowsAny<AggregateException>({ => OptimizeFaultRows() })
                    Check.IsType<IOException>(failure:InnerExceptions[0])
                    Check.IsType<RddError>(failure:InnerExceptions[1])
                    Check.Equal(2, driver:Hits)
                ELSE
                    Check.ThrowsAny<IOException>({ => OptimizeFaultRows() })
                    Check.Equal(1, driver:Hits)
                    Check.Equal(2, (INT)driver:RecNo)
                ENDIF
                Check.Same(caller, RuntimeState.DataSession:CurrentWorkarea)
                Check.True(driver:Found)
                SELECT faultrows
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal("id > 1", DbFilter())
                SELECT feed
                Check.Equal(1, OptimizeFaultRows())
                Check.Same(caller, RuntimeState.DataSession:CurrentWorkarea)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD OptimizerBoundaryPosition(atEnd AS LOGIC) AS VOID
            WithOptimization(FALSE, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                INDEX ON id TAG byid
                OrdSetFocus(0)
                IF atEnd
                    DbGoTo(0)
                ELSE
                    DbGoTop()
                    DbSkip(-1)
                ENDIF
                VAR number := driver:RecNo
                driver:Found := TRUE
                CREATE CURSOR feed (id I)
                Check.Equal(1, OptimizeFaultRows())
                Check.Equal("FEED", Alias())
                Check.Equal(number, driver:RecNo)
                Check.Equal(!atEnd, driver:BoF)
                Check.Equal(atEnd, driver:EoF)
                Check.True(driver:Found)
            })
            RETURN

        [Fact];
        PUBLIC METHOD OptimizerBorrowedSessionFailure() AS VOID
            WithOptimization(FALSE, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                INDEX ON id TAG byid
                OrdSetFocus(0)
                DbGoTo(3)
                CREATE CURSOR feed (id I)
                VAR observer := DataSession{"optimizer filter"}
                VAR owner := RuntimeState.SetDataSession(observer)
                TRY
                    CREATE CURSOR otherrows (id I)
                    DbSetFilter("id = 4")
                    RuntimeState.SetDataSession(owner)
                    driver:OnSkip := { =>
                        RuntimeState.SetDataSession(observer)
                        THROW IOException{"Session changed during scan"}
                    }
                    Check.ThrowsAny<IOException>({ => OptimizeFaultRows() })
                    Check.Same(owner, RuntimeState.DataSession)
                    Check.Equal("FEED", Alias())
                    SELECT faultrows
                    Check.Equal(3, (INT)RecNo())
                    Check.Equal(0, (INT)IndexOrd())
                    Check.Equal(1, OptimizeFaultRows())
                    RuntimeState.SetDataSession(observer)
                    Check.Equal("OTHERROWS", Alias())
                    Check.Equal("id = 4", DbFilter())
                FINALLY
                    DataSession.Close(observer)
                    RuntimeState.SetDataSession(owner)
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD OptimizerReplacedReader() AS VOID
            WithOptimization(FALSE, { =>
                Prepare(TYPEOF(ReadFaultRdd), FALSE)
                INDEX ON id TAG byid
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                DbCloseArea()
                CREATE CURSOR feed (id I)
                VAR owner := RuntimeState.DataSession
                LOCAL replacement := NULL AS IRdd
                LOCAL replacing := FALSE AS LOGIC
                LOCAL replaceReader := { sender, args =>
                    IF !replacing .AND. args:Type == XSharp.RDD.Enums.DbNotificationType.FileOpen
                        replacing := TRUE
                        VAR reader := owner:CurrentWorkarea
                        VAR slot := reader:Area
                        Check.True(owner:MoveArea(reader, slot + 1, "moved_reader"))
                        DbSelectArea(slot)
                        Check.True(DbUseArea(FALSE, "DBFVFP", path, "faultrows", TRUE, TRUE))
                        replacement := owner:CurrentWorkarea
                    ENDIF
                } AS XSharp.DbNotifyEventHandler
                CoreDb.Notify += replaceReader
                TRY
                    Check.Equal(3, OptimizeFaultRows())
                FINALLY
                    CoreDb.Notify -= replaceReader
                END TRY
                Check.NotNull(replacement)
                Check.Equal("FEED", Alias())
                Check.False(Used("moved_reader"))
                Check.Same(replacement, owner:GetRDD(owner:FindAlias("faultrows")))
                Check.Equal(1, OptimizeFaultRows())
            })
            RETURN

        [Fact];
        PUBLIC METHOD OptimizerOpensOwnSource() AS VOID
            WithOptimization(FALSE, { =>
                Prepare(TYPEOF(ReadFaultRdd), FALSE)
                INDEX ON id TAG byid
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                DbCloseArea()
                CREATE CURSOR feed (id I)
                VAR areas := RuntimeState.DataSession:OpenAliases:Count
                VAR observer := DataSession{"optimizer observer"}
                VAR owner := RuntimeState.SetDataSession(observer)
                TRY
                    Check.True(DbUseArea(TRUE, "DBFVFP", path, "faultrows", TRUE, FALSE))
                    VAR observerRdd := observer:CurrentWorkarea
                    RuntimeState.SetDataSession(owner)
                    VAR opens := 0
                    LOCAL switchSession := { sender, args =>
                        IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileOpen
                            opens++
                            RuntimeState.SetDataSession(observer)
                        ENDIF
                    } AS XSharp.DbNotifyEventHandler
                    CoreDb.Notify += switchSession
                    TRY
                        FOR VAR attempt := 1 TO 2
                            Check.Equal(1, OptimizeFaultRows())
                            Check.Equal(attempt, opens)
                            Check.Same(owner, RuntimeState.DataSession)
                            Check.Equal("FEED", Alias())
                            Check.False(Used("faultrows"))
                            Check.Equal(areas, owner:OpenAliases:Count)
                            Check.Same(observerRdd, observer:CurrentWorkarea)
                        NEXT
                    FINALLY
                        CoreDb.Notify -= switchSession
                    END TRY
                FINALLY
                    DataSession.Close(observer)
                    RuntimeState.SetDataSession(owner)
                END TRY
            })
            RETURN

        [Theory, InlineData("reject"), InlineData("ignore"), InlineData("before"), InlineData("after")];
        [InlineData("storagefocus"), InlineData("restore")];
        PUBLIC METHOD OptimizerFocusFailure(operation AS STRING) AS VOID
            WithOptimization(FALSE, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                INDEX ON id TAG byid
                INDEX ON qty TAG byqty
                OrdSetFocus(2)
                DbSetFilter("id > 1")
                DbGoTo(3)
                CREATE CURSOR feed (id I)
                driver:SeekKeys := List<INT>{}
                driver:Fault := operation
                IF operation == "restore"
                    driver:FailWhen := { => driver:SeekKeys:Count > 0 }
                    driver:Fault := "ignore"
                    Check.ThrowsAny<RddError>({ => OptimizeFaultRows() })
                ELSEIF operation == "reject" .OR. operation == "ignore"
                    // A declined index-only candidate must leave every row for verification.
                    Check.Equal(3, OptimizeFaultRows())
                ELSEIF operation == "storagefocus"
                    Check.ThrowsAny<RddError>({ => OptimizeFaultRows() })
                ELSE
                    Check.ThrowsAny<IOException>({ => OptimizeFaultRows() })
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(IIF(operation == "restore", 1, 0), driver:SeekKeys:Count)
                Check.Equal("FEED", Alias())
                SELECT faultrows
                Check.Equal(3, (INT)RecNo())
                Check.Equal("id > 1", DbFilter())
                IF operation == "restore"
                    // Recovery failed explicitly. Restore the caller's tag before retrying.
                    OrdSetFocus(2)
                ENDIF
                Check.Equal(2, (INT)IndexOrd())
                SELECT feed
                VAR changes := List<INT>{}
                LOCAL observe := { sender, args =>
                    IF sender == driver .AND. args:Type == XSharp.RDD.Enums.DbNotificationType.OrderChanged
                        changes:Add((INT)IndexOrd())
                    ENDIF
                } AS XSharp.DbNotifyEventHandler
                CoreDb.Notify += observe
                TRY
                    Check.Equal(1, OptimizeFaultRows())
                FINALLY
                    CoreDb.Notify -= observe
                END TRY
                Check.Equal("1,2", String.Join(",", changes))
                Check.Equal("FEED", Alias())
            })
            RETURN

        [Theory, InlineData(FALSE, "after"), InlineData(TRUE, "after")];
        [InlineData(FALSE, "order"), InlineData(TRUE, "order")];
        PUBLIC METHOD OrderedReadAndRestoreFailure(aggregate AS LOGIC, restoreFault AS STRING) AS VOID
            WithOptimization(FALSE, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                INDEX ON id TAG byid
                OrdSetFocus(0)
                DbGoTo(2)
                LOCAL execute := { =>
                    IF aggregate
                        SELECT MAX(id) AS largest FROM faultrows INTO CURSOR orderedresult
                    ELSE
                        SELECT id FROM faultrows ORDER BY id DESC INTO CURSOR orderedresult
                    ENDIF
                } AS Action
                driver:Fault := "bottom"
                driver:NextFault := restoreFault
                _TALLY := 77
                VAR failure := Check.ThrowsAny<AggregateException>(execute)
                Check.Equal(2, failure:InnerExceptions:Count)
                Check.IsType<RddError>(failure:InnerExceptions[0])
                Check.IsType<IOException>(failure:InnerExceptions[1])
                Check.Equal(2, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("orderedresult"))
                Check.Same(driver, RuntimeState.DataSession:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(2, (INT)RecNo())
                execute()
                IF aggregate
                    VerifyTable(1, "Retry MAX after combined failure", TRUE, {{3}})
                ELSE
                    VerifyTable(3, "Retry ORDER BY after combined failure", TRUE, {{3},{2},{1}})
                ENDIF
            })
            RETURN

        [Theory, InlineData("reject"), InlineData("ignore"), InlineData("after")];
        PUBLIC METHOD OrderedReadFocusFailure(operation AS STRING) AS VOID
            WithOptimization(FALSE, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                INDEX ON id TAG byid
                OrdSetFocus(0)
                DbGoTo(2)
                VAR changes := 0
                LOCAL observe := { sender, args =>
                    IF sender == driver .AND. args:Type == XSharp.RDD.Enums.DbNotificationType.OrderChanged
                        changes++
                    ENDIF
                } AS XSharp.DbNotifyEventHandler
                LOCAL execute := { =>
                    SELECT id FROM faultrows ORDER BY id DESC INTO CURSOR orderedresult
                } AS Action
                driver:Fault := operation
                _TALLY := 77
                CoreDb.Notify += observe
                TRY
                    IF operation == "after"
                        Check.ThrowsAny<IOException>(execute)
                    ELSE
                        Check.ThrowsAny<RddError>(execute)
                    ENDIF
                    Check.Equal(1, driver:Hits)
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("orderedresult"))
                    Check.Same(driver, RuntimeState.DataSession:CurrentWorkarea)
                    Check.Equal(0, (INT)IndexOrd())
                    Check.Equal(2, (INT)RecNo())
                    execute()
                FINALLY
                    CoreDb.Notify -= observe
                END TRY
                Check.Equal(0, changes)
                VerifyTable(3, "Retry after ORDER BY focus failure", TRUE, {{3},{2},{1}})
            })
            RETURN

        [Theory, InlineData("reject"), InlineData("ignore"), InlineData("after")];
        PUBLIC METHOD JoinTagFocusFailure(operation AS STRING) AS VOID
            WithOptimization(FALSE, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                FOR VAR n := 4 TO 20
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                INDEX ON id TAG byid
                OrdSetFocus(0)
                DbGoTo(3)
                CREATE CURSOR feed (id I)
                INSERT INTO feed VALUES (20)
                INSERT INTO feed VALUES (1)
                INSERT INTO feed VALUES (21)
                VAR prior := SqlOptimizationCount("IndexJoins")
                VAR sql := "SELECT j.id FROM feed j JOIN faultrows f ON j.id = f.id WHERE j.id = 1 INTO CURSOR matches"
                driver:Fault := operation
                IF operation == "after"
                    Check.ThrowsAny<IOException>({ => __SqlSelect(sql) })
                    Check.False(Used("matches"))
                    Check.Equal("FEED", Alias())
                ELSE
                    __SqlSelect(sql)
                    VerifyTable(1, "Rejected join order must leave a viable fallback", TRUE, {{1}})
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(prior, SqlOptimizationCount("IndexJoins"))
                SELECT faultrows
                Check.Equal(0, (INT)IndexOrd())
                SELECT feed
                __SqlSelect(sql)
                VerifyTable(1, "Retry after join focus failure", TRUE, {{1}})
                Check.Equal(prior + 1, SqlOptimizationCount("IndexJoins"))
            })
            RETURN

        [Theory, InlineData("field"), InlineData("record"), InlineData("last")];
        PUBLIC METHOD CorrelatedSetupFailure(operation AS STRING) AS VOID
            WithOptimization(FALSE, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                DbGoTo(3)
                CREATE CURSOR feed (id I)
                INSERT INTO feed VALUES (1)
                VAR area := RuntimeState.Workareas:CurrentWorkarea
                _TALLY := 77
                // Key 2 is never probed. Only its arithmetic error is recoverable.
                driver:Fault := operation
                IF operation == "record"
                    driver:FailWhen := { => RuntimeState.Workareas:CurrentWorkarea == driver }
                ENDIF
                LOCAL execute := { =>
                    SELECT j.id FROM feed j WHERE 0 < (SELECT CAST(f.id + 2147483646 AS I) ;
                        FROM faultrows f WHERE f.id = j.id) INTO CURSOR failedresult
                } AS Action
                IF operation == "last"
                    Check.ThrowsAny<RddError>(execute)
                ELSE
                    Check.ThrowsAny<IOException>(execute)
                    Check.Equal(3, (INT)driver:RecNo)
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
                Check.False(Used("failedresult"))
            })
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE)];
        PUBLIC METHOD AggregateInputReads(disabled AS LOGIC, shared AS LOGIC) AS VOID
            WithOptimization(disabled, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), shared)
                INSERT INTO faultrows VALUES (1, 10)
                INSERT INTO faultrows VALUES (1, 12)
                INSERT INTO faultrows VALUES (4, 5)
                driver:QtyReads := 0
                SELECT f.id, SUM(f.qty), COUNT(*), MAX(f.id), AVG(qty), COUNT(DISTINCT qty), SUM(DISTINCT qty) ;
                    FROM faultrows f GROUP BY f.id HAVING SUM(qty) >= 20 OR COUNT(qty) = 0 ;
                    ORDER BY SUM(qty) DESC INTO CURSOR totals
                // Seven uses of qty per row, including HAVING and ORDER BY.
                Check.Equal(IIF(disabled .OR. shared, 42, 6), driver:QtyReads)
                VerifyTable(3, "Repeated field values with different aggregates", TRUE, ;
                    {{1,32,3,1,10,2,22}, {2,20,1,2,20,1,20}, {3,NULL,1,3,NULL,0,NULL}})
            })
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE)];
        PUBLIC METHOD JoinedAggregateInputReads(disabled AS LOGIC, shared AS LOGIC) AS VOID
            WithOptimization(disabled, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), shared)
                CREATE CURSOR feed (id I, qty I)
                INSERT INTO feed VALUES (1, 1)
                INSERT INTO feed VALUES (2, 2)
                INSERT INTO feed VALUES (2, 3)
                INSERT INTO feed VALUES (3, 4)
                CREATE CURSOR extra (id I)
                FOR VAR n := 1 TO 3
                    INSERT INTO extra VALUES (n)
                NEXT
                driver:QtyReads := 0
                SELECT SUM(f.qty), COUNT(f.qty), MAX(f.qty), SUM(j.qty), COUNT(*) ;
                    FROM feed j JOIN faultrows f ON j.id = f.id JOIN extra x ON f.id = x.id INTO CURSOR totals
                // Each joined row needs its own value, including the duplicate and the NULL.
                Check.Equal(IIF(disabled .OR. shared, 12, 4), driver:QtyReads)
                VerifyTable(1, "Share only the same exclusive aggregate input", TRUE, {{50, 3, 20, 10, 4}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD AggregateInputFailure(disabled AS LOGIC) AS VOID
            WithOptimization(disabled, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                DbGoTo(3)
                driver:Fault := "field"
                _TALLY := 77
                LOCAL execute := { =>
                    SELECT SUM(qty), MAX(qty), COUNT(qty) FROM faultrows INTO CURSOR totals
                } AS Action
                Check.ThrowsAny<IOException>(execute)
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("totals"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(3, (INT)RecNo())
                driver:QtyReads := 0
                execute()
                Check.Equal(IIF(disabled, 9, 3), driver:QtyReads)
                VerifyTable(1, "Fresh input after a failed aggregate", TRUE, {{30,20,2}})
                driver:QtyReads := 0
                SELECT SUM(qty), MAX(id + 1), COUNT(qty) FROM faultrows INTO CURSOR totals
                Check.Equal(6, driver:QtyReads)
                VerifyTable(1, "Mixed aggregate arguments", TRUE, {{30,4,2}})
                driver:QtyReads := 0
                SELECT SUM(qty), MAX(qty), COUNT(1) FROM faultrows INTO CURSOR totals
                Check.Equal(6, driver:QtyReads)
                VerifyTable(1, "Custom RDD literal count", TRUE, {{30,20,3}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD GroupedCountFieldReads(disabled AS LOGIC) AS VOID
            WithOptimization(disabled, { =>
                SET DELETED OFF
                CREATE TABLE faultrows FREE (id I, qty I)
                INSERT INTO faultrows VALUES (1, 0)
                INSERT INTO faultrows VALUES (1, 10)
                INSERT INTO faultrows VALUES (2, 20)
                VAR driver := (ReadFaultRdd)OpenFaultRows(TYPEOF(ReadFaultRdd), FALSE)
                DbGoTo(3)
                driver:QtyReads := 0
                driver:Fault := "field"
                driver:FailWhen := { => driver:QtyReads == 2 }
                VAR grouped := SqlOptimizationCount("GroupedCountPlans")
                _TALLY := 77
                LOCAL execute := { =>
                    SELECT id, COUNT(qty), CNT(1) FROM faultrows GROUP BY id INTO CURSOR totals
                } AS Action
                Check.ThrowsAny<IOException>(execute)
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("totals"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(3, (INT)RecNo())
                driver:QtyReads := 0
                execute()
                Check.Equal(3, driver:QtyReads)
                Check.Equal(grouped, SqlOptimizationCount("GroupedCountPlans"))
                VerifyTable(2, "Custom RDD grouped field counts", TRUE, {{1,2,2}, {2,1,1}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD VolatileAggregateInputs(disabled AS LOGIC) AS VOID
            WithOptimization(disabled, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                DifferentialTests.Calls := List<INT>{}
                TRY
                    SELECT SUM(qty), SUM(SqlParityProbe(id)), MAX(qty), SUM(SqlParityProbe(id + 10)) ;
                        FROM faultrows INTO CURSOR totals
                    Check.Equal("1,11,2,12,3,13", String.Join(",", DifferentialTests.Calls))
                    Check.Equal(6, driver:QtyReads)
                    VerifyTable(1, "Read qty again after a volatile expression", TRUE, {{30,6,20,36}})
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD AggregateErrorOrder(disabled AS LOGIC) AS VOID
            WithOptimization(disabled, { =>
                CREATE TABLE faultrows FREE (id I, amt Y)
                FOR VAR i := 1 TO 2
                    DbAppend()
                    FieldPut(2, (CURRENCY)600000000000000m)
                NEXT
                VAR driver := (ReadFaultRdd)OpenFaultRows(TYPEOF(ReadFaultRdd), FALSE)
                // Reading id on row two must fail before SUM(amt) can overflow.
                driver:Fault := "id"
                Check.ThrowsAny<IOException>({ =>
                    SELECT COUNT(amt), SUM(id), SUM(amt), AVG(amt) FROM faultrows INTO CURSOR totals
                })
                Check.Equal(1, driver:Hits)
                Check.False(Used("totals"))
                driver:Fault := "id"
                VAR failure := Check.ThrowsAny<Exception>({ =>
                    SELECT COUNT(amt), AVG(amt), SUM(amt), SUM(id) FROM faultrows INTO CURSOR totals
                })
                Check.Contains("Currency value is out of range.", failure:ToString())
                Check.Equal(1, driver:Hits)
                Check.False(Used("totals"))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CurrencyInputOverflow(disabled AS LOGIC) AS VOID
            WithOptimization(disabled, { =>
                CREATE CURSOR amounts (amt Y)
                FOR VAR i := 1 TO 2
                    DbAppend()
                    FieldPut(1, (CURRENCY)600000000000000m)
                NEXT
                // The DISTINCT sum fits, the ordinary sum must still overflow.
                VAR failure := Check.ThrowsAny<Exception>({ =>
                    SELECT SUM(DISTINCT amt), SUM(amt) FROM amounts INTO CURSOR totals
                })
                Check.Contains("Currency value is out of range.", failure:ToString())
                Check.False(Used("totals"))
            })
            RETURN

        [Theory, InlineData("top", FALSE), InlineData("seek", FALSE), InlineData("bottom", FALSE)];
        [InlineData("field", FALSE), InlineData("skip", FALSE)];
        [InlineData("seek", TRUE), InlineData("field", TRUE), InlineData("bottom", TRUE)];
        PUBLIC METHOD AggregateReadFailure(operation AS STRING, filtered AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                IF filtered
                    INSERT INTO faultrows VALUES (4, 30)
                ENDIF
                INDEX ON id TAG byid
                INDEX ON qty TAG byqty
                OrdSetFocus(0)
                DbGoTo(2)
                VAR savedOptimize := RuntimeState.Optimize
                VAR savedDeleted := SetDeleted()
                LOCAL execute := { =>
                    IF filtered .AND. operation == "bottom"
                        SELECT MAX(qty) FROM faultrows WHERE id <= 3 INTO CURSOR failedresult
                    ELSEIF filtered
                        SELECT MAX(id) FROM faultrows WHERE id <= 2 INTO CURSOR failedresult
                    ELSEIF operation == "top"
                        SELECT COUNT(*) FROM faultrows INTO CURSOR failedresult
                    ELSEIF operation == "seek"
                        SELECT COUNT(*) FROM faultrows WHERE id = 2 INTO CURSOR failedresult
                    ELSEIF operation == "skip"
                        SELECT MIN(qty) FROM faultrows INTO CURSOR failedresult
                    ELSE
                        SELECT MAX(qty) FROM faultrows INTO CURSOR failedresult
                    ENDIF
                } AS Action
                TRY
                    SET OPTIMIZE ON
                    SET DELETED OFF
                    _TALLY := 77
                    driver:Fault := operation
                    IF operation == "field"
                        Check.ThrowsAny<IOException>(execute)
                    ELSE
                        Check.ThrowsAny<RddError>(execute)
                    ENDIF
                FINALLY
                    RuntimeState.Optimize := savedOptimize
                    SetDeleted(savedDeleted)
                END TRY
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("failedresult"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(2, (INT)RecNo())
            }, FALSE)
            RETURN

        [Theory, InlineData("bottom", TRUE), InlineData("skip", TRUE), InlineData("field", TRUE)];
        [InlineData("skip", FALSE), InlineData("id", FALSE), InlineData("seek", TRUE)];
        PUBLIC METHOD IndexOrderedReadFailure(operation AS STRING, withTop AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                INDEX ON id TAG byid
                OrdSetFocus(0)
                DbGoTo(2)
                SET OPTIMIZE ON
                VAR plans := SqlOptimizationCount("IndexOrderedPlans")
                LOCAL written := -1 AS INT
                IF !withTop
                    driver:OnSkip := { =>
                        VAR areas := RuntimeState.Workareas
                        written := (INT)areas:GetRDD(areas:FindAlias("failedresult")):RecCount
                    }
                ENDIF
                _TALLY := 77
                driver:Fault := operation
                LOCAL execute := { =>
                    IF operation == "seek"
                        SELECT TOP 1 id FROM faultrows WHERE id >= 2 ORDER BY id INTO CURSOR failedresult
                    ELSEIF withTop
                        SELECT TOP 1 id FROM faultrows ORDER BY id DESC INTO CURSOR failedresult
                    ELSE
                        SELECT qty FROM faultrows ORDER BY id INTO CURSOR failedresult
                    ENDIF
                } AS Action
                IF operation == "field" .OR. operation == "id"
                    Check.ThrowsAny<IOException>(execute)
                ELSE
                    Check.ThrowsAny<RddError>(execute)
                ENDIF
                IF !withTop
                    Check.Equal(1, written)
                    Check.Equal(plans + 1, SqlOptimizationCount("IndexOrderedPlans"))
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("failedresult"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(2, (INT)RecNo())
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RangeFieldReads() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                INDEX ON id TAG byid
                INDEX ON qty TAG byqty
                OrdSetFocus(0)
                DbGoTop()
                SET OPTIMIZE ON
                SET DELETED OFF
                driver:QtyReads := 0
                SELECT COUNT(*) FROM faultrows WHERE qty <= 20 INTO CURSOR hits
                VerifyTable(1, "Nullable keys need a NULL check", TRUE, {{2}})
                Check.True(driver:QtyReads > 0)
                SELECT faultrows
                // CDX itself can read the key it seeks to. Fail on the interior record only.
                driver:Fault := "id"
                SELECT COUNT(*) FROM faultrows WHERE id >= 1 INTO CURSOR hits
                VerifyTable(1, "Lower bound uses the index alone", TRUE, {{3}})
                SELECT COUNT(*) FROM faultrows WHERE id <= 3 AND id < 4 INTO CURSOR hits
                VerifyTable(1, "Merged upper bounds use the index alone", TRUE, {{3}})
                Check.Equal(0, driver:Hits)
                Check.ThrowsAny<IOException>({ =>
                    SELECT COUNT(*) FROM faultrows WHERE id BETWEEN 1 AND 3 INTO CURSOR failedresult
                })
                Check.Equal(1, driver:Hits)
                Check.False(Used("failedresult"))
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD PrepareRangeRows(duplicates := 1 AS INT) AS ReadFaultRdd
            CREATE TABLE faultrows FREE (id I, qty I, bucket I)
            VAR driver := (ReadFaultRdd)OpenFaultRows(TYPEOF(ReadFaultRdd), FALSE)
            FOR VAR n := 1 TO 1024
                DbAppend()
                FieldPut(1, n)
                FieldPut(2, IIF(n <= duplicates, 10, n * 10))
                FieldPut(3, (n - 1) % 32)
            NEXT
            INDEX ON id TAG byid
            INDEX ON qty TAG byqty
            INDEX ON bucket TAG mod32
            OrdSetFocus(0)
            DbGoTo(512)
            driver:PositionReads := 0
            SET OPTIMIZE ON
            SET DELETED OFF
            RETURN driver

        [Fact];
        PUBLIC METHOD DirectAggregateReads() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                driver:QtyReads := 0
                driver:Fault := "id"
                SELECT COUNT(id), MIN(id), MAX(id), MAX(qty) FROM faultrows INTO CURSOR hits
                VerifyTable(1, "Counts and endpoints avoid interior records", TRUE, {{1024, 1, 1024, 10240}})
                Check.Equal(0, driver:Hits)
                Check.Equal(1, driver:QtyReads)

                SELECT faultrows
                VAR counts := SqlOptimizationCount("RecordCountPlans")
                VAR extrema := SqlOptimizationCount("IndexMinMaxPlans")
                driver:Fault := "bottom"
                _TALLY := 77
                Check.ThrowsAny<RddError>({ =>
                    SELECT COUNT(*), MIN(id), MAX(qty) FROM faultrows INTO CURSOR failedresult
                })
                Check.Equal(1, driver:Hits)
                Check.Equal(counts, SqlOptimizationCount("RecordCountPlans"))
                Check.Equal(extrema, SqlOptimizationCount("IndexMinMaxPlans"))
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("failedresult"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ResidualCountReads(disabled AS LOGIC) AS VOID
            WithOptimization(disabled, { =>
                VAR driver := PrepareRangeRows()
                driver:QtyReads := 0
                SELECT COUNT(qty), CNT(*) FROM faultrows WHERE bucket + 1 <= 16 INTO CURSOR hits
                VerifyTable(1, "Count rows passing the scan predicate", TRUE, {{512, 512}})
                Check.Equal(IIF(disabled, 512, 0), driver:QtyReads)

                CREATE CURSOR feed (x I)
                INSERT INTO feed VALUES (1)
                driver:QtyReads := 0
                SELECT (SELECT CNT(qty) FROM faultrows WHERE id <= 64 AND bucket + 1 <= 16) AS total ;
                    FROM feed INTO CURSOR hits
                VerifyTable(1, "Count only matching bitmap candidates", TRUE, {{32}})
                Check.Equal(IIF(disabled, 32, 0), driver:QtyReads)

                SELECT faultrows
                driver:QtyReads := 0
                SELECT COUNT(qty) FROM faultrows WHERE CountSqlExpression(id) <= 3 INTO CURSOR hits
                VerifyTable(1, "Volatile predicates retain field reads", TRUE, {{3}})
                Check.Equal(3, driver:QtyReads)

                SELECT faultrows
                DbSetFilter("id <= 3")
                driver:QtyReads := 0
                SELECT COUNT(qty) FROM faultrows WHERE bucket + 1 <= 16 INTO CURSOR hits
                VerifyTable(1, "An active filter retains field reads for all SQL matches", TRUE, {{512}})
                Check.Equal(512, driver:QtyReads)

                SELECT faultrows
                DbClearFilter()
                OrdSetFocus("byid")
                driver:QtyReads := 0
                SELECT COUNT(qty) FROM faultrows WHERE bucket + 1 <= 16 INTO CURSOR hits
                VerifyTable(1, "Ordered scans retain field reads", TRUE, {{512}})
                Check.Equal(512, driver:QtyReads)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ResidualCountFailure(disabled AS LOGIC) AS VOID
            WithOptimization(disabled, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                SET DELETED OFF
                DbGoTo(3)
                driver:Fault := "id"
                _TALLY := 77
                Check.ThrowsAny<IOException>({ =>
                    SELECT COUNT(id) FROM faultrows WHERE id > 0 INTO CURSOR failedresult
                })
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("failedresult"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(3, (INT)RecNo())
            })
            RETURN

        [Theory, InlineData("invalid"), InlineData("missing")];
        PUBLIC METHOD IncompleteRangeCounts(fault AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                VAR counts := SqlOptimizationCount("RangeCountPlans")
                driver:Fault := fault
                driver:FailWhen := { => driver:RecNo > 900 }
                SELECT COUNT(id), COUNT(*) FROM faultrows WHERE id <= 100 OR id >= 901 INTO CURSOR hits
                VerifyTable(1, "A failed second range discards the first count", TRUE, {{224, 224}})
                Check.Equal(1, driver:Hits)
                SELECT faultrows
                driver:FailWhen := NULL
                driver:Fault := fault
                SELECT COUNT(id), MIN(id), MAX(id) FROM faultrows WHERE id BETWEEN 17 AND 900 INTO CURSOR hits
                VerifyTable(1, "A mixed aggregate can retry the original WHERE", TRUE, {{884, 17, 900}})
                Check.Equal(2, driver:Hits)
                Check.Equal(counts, SqlOptimizationCount("RangeCountPlans"))
                SELECT faultrows
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UpperRangeSeek(descending AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                OrdDescend("byid",, descending)
                OrdSetFocus(0)
                driver:SeekKeys := List<INT>{}
                SELECT SUM(id) FROM faultrows WHERE id <= 32 INTO CURSOR hits
                VerifyTable(1, "Resume at the validated upper endpoint", TRUE, {{528}})
                Check.Equal(1, driver:SeekKeys:Count)
                SELECT faultrows
                driver:SeekKeys:Clear()
                driver:Fault := "invalid"
                SELECT SUM(id) FROM faultrows WHERE id <= 32 INTO CURSOR hits
                VerifyTable(1, "Reposition after an invalid rank", TRUE, {{528}})
                Check.Equal(2, driver:SeekKeys:Count)
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD BoundedPointLookups() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows(512)
                driver:SeekKeys := List<INT>{}
                // Only the last key in this long list of misses contributes a row.
                VAR keys := ""
                FOR VAR n := 11 TO 90
                    keys += n:ToString() + ","
                NEXT
                __SqlSelect("SELECT COUNT(*) FROM faultrows WHERE qty IN (" + keys + "10) AND id = 511 INTO CURSOR hits")
                VerifyTable(1, "Limit unsuccessful IN seeks without dropping the last key", TRUE, {{1}})
                Check.True(driver:SeekKeys:Count <= 65 .AND. driver:SeekKeys:Contains(511))

                // Allow at most 65 duplicate visits across the whole term and one for the ID.
                FOREACH VAR predicate IN <STRING>{"qty = 10", "bucket IN (0,1,2,3)"}
                    SELECT faultrows
                    driver:ForwardSkips := 0
                    __SqlSelect("SELECT COUNT(*) FROM faultrows WHERE " + predicate + " AND id = 484 INTO CURSOR hits")
                    VerifyTable(1, "The candidate lies beyond the bounded probe", TRUE, {{1}})
                    Check.True(driver:ForwardSkips <= 66)
                NEXT
                Check.Equal(0, driver:PositionReads)
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD EqualityCountFallback() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows(512)
                VAR counts := SqlOptimizationCount("RangeCountPlans")
                // Position 65 is in range but the next record still has the same key.
                FOREACH VAR fault IN <STRING>{"missing", "invalid", "short"}
                    driver:Fault := fault
                    SELECT COUNT(*) FROM faultrows WHERE qty = 10 INTO CURSOR hits
                    VerifyTable(1, "An unreliable endpoint requires a complete lookup", TRUE, {{512}})
                    Check.Equal(counts, SqlOptimizationCount("RangeCountPlans"))
                    SELECT faultrows
                    Check.Equal(0, (INT)IndexOrd())
                    Check.Equal(512, (INT)RecNo())
                NEXT
                Check.Equal(3, driver:Hits)
                driver:ForwardSkips := 0
                SELECT COUNT(*) FROM faultrows WHERE qty = 10 INTO CURSOR hits
                VerifyTable(1, "Retry counts the entire run from its endpoints", TRUE, {{512}})
                Check.Equal(counts + 1, SqlOptimizationCount("RangeCountPlans"))
                Check.True(driver:ForwardSkips <= 65)
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD OverlappingPointRanks() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows(64)
                UPDATE faultrows SET qty = 9000 WHERE id BETWEEN 100 AND 900
                VAR counts := SqlOptimizationCount("RangeCountPlans")
                // Position 65 after one lookahead puts the second run inside the first 64 matches.
                driver:Fault := "short"
                FOR VAR attempt := 0 TO 1
                    SELECT faultrows
                    SELECT COUNT(*) FROM faultrows WHERE qty IN (10, 9000) INTO CURSOR hits
                    VerifyTable(1, "Discard overlapping positions and retry with valid ranks", TRUE, {{865}})
                    Check.Equal(1, driver:Hits)
                    Check.Equal(counts + attempt, SqlOptimizationCount("RangeCountPlans"))
                NEXT
            }, FALSE)
            RETURN

        [Theory, InlineData("missing", TRUE), InlineData("position", TRUE)];
        [InlineData("invalid", FALSE), InlineData("storage", FALSE)];
        [InlineData("incomplete", TRUE), InlineData("incomplete", FALSE)];
        PUBLIC METHOD LatePointSetFailure(fault AS STRING, countOnly AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows(512)
                // Both runs touch an end of the tag. Interrupt the second walk or fail its rank.
                UPDATE faultrows SET qty = 10240 WHERE id > 600
                DbGoTo(512)
                driver:PositionReads := 0
                driver:FailWhen := { => IIF(fault == "incomplete", driver:RecNo > 600, driver:PositionReads == 2) }
                driver:Fault := fault
                VAR counts := SqlOptimizationCount("RangeCountPlans")
                LOCAL execute := { =>
                    IF countOnly
                        SELECT COUNT(*), CNT(id) FROM faultrows WHERE qty IN (10, 10240, 10, .NULL.) INTO CURSOR hits
                    ELSE
                        SELECT id FROM faultrows WHERE qty = 10 OR 10240 == qty INTO CURSOR hits
                    ENDIF
                } AS Action
                LOCAL verify := { =>
                    IF countOnly
                        VerifyTable(1, "Count both duplicate runs once", TRUE, {{936, 936}})
                    ELSE
                        VerifyTable(936, "Keep both runs in physical order")
                        DbGoTo(512)
                        Check.Equal(512, (INT)FieldGet(1))
                        DbSkip()
                        Check.Equal(601, (INT)FieldGet(1))
                        DbCloseArea()
                    ENDIF
                } AS Action
                _TALLY := 77
                IF fault == "position" .OR. fault == "storage"
                    IF fault == "position"
                        Check.ThrowsAny<IOException>(execute)
                    ELSE
                        Check.ThrowsAny<RddError>(execute)
                    ENDIF
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("hits"))
                ELSE
                    execute()
                    verify()
                    SELECT faultrows
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(counts, SqlOptimizationCount("RangeCountPlans"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
                driver:ForwardSkips := 0
                execute()
                verify()
                IF countOnly
                    Check.Equal(counts + 1, SqlOptimizationCount("RangeCountPlans"))
                    Check.True(driver:ForwardSkips < 256)
                ENDIF
            }, FALSE)
            RETURN

        [Theory, InlineData("seek"), InlineData("skip"), InlineData("field"), InlineData("incomplete")];
        [InlineData("position"), InlineData("storage")];
        PUBLIC METHOD PointProbeFailure(fault AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows(512)
                VAR counts := SqlOptimizationCount("RangeCountPlans")
                VAR rank := fault == "position" .OR. fault == "storage"
                LOCAL execute := { =>
                    IF rank
                        SELECT COUNT(*) FROM faultrows WHERE qty = 10 INTO CURSOR hits
                    ELSE
                        SELECT COUNT(*) FROM faultrows WHERE qty = 10 AND id BETWEEN 510 AND 512 INTO CURSOR hits
                    ENDIF
                } AS Action
                driver:Fault := fault
                _TALLY := 77
                IF fault == "incomplete"
                    execute()
                    VerifyTable(1, "An interrupted probe cannot exclude later duplicates", TRUE, {{3}})
                    SELECT faultrows
                ELSE
                    IF fault == "position" .OR. fault == "field"
                        Check.ThrowsAny<IOException>(execute)
                    ELSE
                        Check.ThrowsAny<RddError>(execute)
                    ENDIF
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("hits"))
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(counts, SqlOptimizationCount("RangeCountPlans"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
                execute()
                VerifyTable(1, "Retry after a point probe failure", TRUE, {{IIF(rank, 512, 3)}})
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD SelectiveLookupSkipsRangePositions() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                driver:Fault := "position"
                SELECT COUNT(*) FROM faultrows WHERE id = 42 AND qty >= 401 INTO CURSOR hits
                VerifyTable(1, "A point lookup leaves one record to check", TRUE, {{1}})
                SELECT faultrows
                SELECT COUNT(*) FROM faultrows WHERE qty >= 401 AND bucket <= 15 AND id = 42 INTO CURSOR hits
                VerifyTable(1, "A final lookup precedes both ranges", TRUE, {{1}})
                SELECT faultrows
                SELECT COUNT(*) FROM faultrows WHERE qty >= 401 AND id = 1025 INTO CURSOR hits
                VerifyTable(1, "An empty lookup needs no range", TRUE, {{0}})
                FOREACH VAR predicate IN <STRING>{"id IN (42, 7, .NULL., 42)", "id = 42 OR 7 == id OR id = 42"}
                    SELECT faultrows
                    driver:SeekKeys := List<INT>{}
                    __SqlSelect("SELECT id FROM faultrows WHERE " + predicate + " INTO CURSOR hits")
                    VerifyTable(2, "Seek each distinct key once", TRUE, {{7}, {42}})
                    Check.Equal(2, driver:SeekKeys:Count)
                NEXT
                Check.Equal(0, driver:PositionReads)
            }, FALSE)
            RETURN

        [Theory, InlineData(2), InlineData(3)];
        PUBLIC METHOD DeferredRangePositions(probes AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                IF probes == 2
                    SELECT COUNT(*) FROM faultrows WHERE qty <= 640 AND id <= 300 INTO CURSOR hits
                    VerifyTable(1, "A sparse first range skips the second probe", TRUE, {{64}})
                    Check.Equal(1, driver:PositionReads)
                ELSE
                    VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
                    SELECT COUNT(*) FROM faultrows WHERE qty <= 8000 AND id > 200 AND bucket <= 1 INTO CURSOR hits
                    VerifyTable(1, "Only the third range needs traversal", TRUE, {{36}})
                    Check.Equal(3, driver:PositionReads)
                    Check.Equal(64, QueryOptimizerDiagnostic("IndexRangeEntriesScanned") - scanned)
                ENDIF
                SELECT faultrows
                driver:FailWhen := { => driver:PositionReads == probes }
                FOREACH VAR fault IN <STRING>{"", "missing", "invalid"}
                    driver:PositionReads := 0
                    driver:Fault := fault
                    VAR before := driver:Hits
                    IF probes == 2
                        SELECT COUNT(*) FROM faultrows WHERE id <= 300 AND qty >= 2010 INTO CURSOR hits
                        VerifyTable(1, "Resume the first range without repeating its position probe", TRUE, {{100}})
                    ELSE
                        // Every pair leaves more than 64 rows, so both saved spans must be consumed.
                        SELECT COUNT(*) FROM faultrows WHERE id <= 320 AND qty >= 1930 AND bucket <= 15 INTO CURSOR hits
                        VerifyTable(1, "Resume both deferred ranges after the third probe", TRUE, {{64}})
                    ENDIF
                    Check.Equal(probes, driver:PositionReads)
                    Check.Equal(IIF(fault == "", 0, 1), driver:Hits - before)
                    SELECT faultrows
                    Check.Equal(0, (INT)IndexOrd())
                    Check.Equal(512, (INT)RecNo())
                NEXT
            }, FALSE)
            RETURN

        [Theory, InlineData("position", 2), InlineData("storage", 2), InlineData("skip", 2)];
        [InlineData("position", 3), InlineData("storage", 3), InlineData("skip", 3)];
        PUBLIC METHOD DeferredRangeReadFailure(fault AS STRING, probes AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                driver:Fault := fault
                // Fail on the final rank, or during collection of the resumed first range.
                driver:FailWhen := { => driver:PositionReads == probes .AND. (fault != "skip" .OR. IndexOrd() == 1) }
                _TALLY := 77
                LOCAL execute := { =>
                    IF probes == 2
                        SELECT COUNT(*) FROM faultrows WHERE id <= 300 AND qty >= 2010 INTO CURSOR failedresult
                    ELSE
                        SELECT COUNT(*) FROM faultrows WHERE id <= 320 AND qty >= 1930 AND bucket <= 15 INTO CURSOR failedresult
                    ENDIF
                } AS Action
                IF fault == "position"
                    Check.ThrowsAny<IOException>(execute)
                ELSE
                    Check.ThrowsAny<RddError>(execute)
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("failedresult"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
            }, FALSE)
            RETURN

        [Theory, InlineData(2), InlineData(3)];
        PUBLIC METHOD DeferredJoinReadFailure(probes AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                CREATE CURSOR join_keys (id I)
                INSERT INTO join_keys VALUES (1)
                SELECT faultrows
                driver:Fault := "id"
                driver:FailWhen := { => driver:PositionReads == probes .AND. IndexOrd() == 0 }
                _TALLY := 77
                Check.ThrowsAny<IOException>({ =>
                    IF probes == 2
                        SELECT COUNT(*) FROM faultrows r INNER JOIN join_keys j ON r.id = j.id ;
                            WHERE r.id > 200 AND r.qty <= 640 INTO CURSOR failedresult
                    ELSE
                        // Record 2 passes the first deferred predicate, then fails during the second read.
                        SELECT COUNT(*) FROM faultrows r INNER JOIN join_keys j ON r.id = j.id ;
                            WHERE r.qty <= 8000 AND r.id > 200 AND r.bucket <= 1 INTO CURSOR failedresult
                    ENDIF
                })
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("failedresult"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
            }, FALSE)
            RETURN

        [Theory, InlineData("update"), InlineData("delete"), InlineData("join"), InlineData("exists")];
        PUBLIC METHOD BroadCandidateFailure(operation AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                VAR reading := operation == "join" .OR. operation == "exists"
                IF reading
                    CREATE CURSOR join_keys (id I)
                    INSERT INTO join_keys VALUES (1)
                    INSERT INTO join_keys VALUES (958)
                    INSERT INTO join_keys VALUES (959)
                    SELECT faultrows
                ELSE
                    SET DELETED ON
                ENDIF
                LOCAL execute := { =>
                    IF operation == "exists"
                        SELECT SUM(j.id) FROM join_keys j WHERE EXISTS ;
                            (SELECT * FROM faultrows r WHERE r.id = j.id AND r.id <= 958) INTO CURSOR hits
                    ELSEIF reading
                        SELECT SUM(r.id) FROM faultrows r JOIN join_keys j ON r.id = j.id ;
                            WHERE r.id <= 958 INTO CURSOR hits
                    ELSEIF operation == "delete"
                        DELETE FROM faultrows WHERE id <= 958
                    ELSE
                        UPDATE faultrows SET qty = qty + 1 WHERE id <= 958
                    ENDIF
                } AS Action
                VAR broad := SqlOptimizationCount("BroadRangePlans")
                driver:Fault := IIF(reading, "position", "storage")
                driver:NextFault := "invalid"
                _TALLY := 77
                IF reading
                    Check.ThrowsAny<IOException>(execute)
                ELSE
                    Check.ThrowsAny<RddError>(execute)
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("hits"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
                Check.Equal(!reading, SetDeleted())
                DbGoTo(1)
                Check.False(Deleted())
                Check.Equal(10, (INT)FieldGet(2))

                // An invalid rank without a storage error must retry the full range.
                execute()
                Check.Equal(2, driver:Hits)
                Check.Equal(broad, SqlOptimizationCount("BroadRangePlans"))
                IF reading
                    VerifyTable(1, "Both ends of the range are included", TRUE, {{959}})
                ELSE
                    Check.Equal(958, (INT)_TALLY)
                    Check.Equal(958, (INT)RecNo())
                    Check.True(SetDeleted())
                    Check.Equal(operation == "delete", Deleted())
                    Check.Equal(IIF(operation == "delete", 9580, 9581), (INT)FieldGet(2))
                    DbGoTo(959)
                    Check.False(Deleted())
                    Check.Equal(9590, (INT)FieldGet(2))
                ENDIF
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RangePositionFallback() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                VAR counts := SqlOptimizationCount("RangeCountPlans")
                VAR ranges := SqlOptimizationCount("BroadRangePlans")
                VAR bitmaps := SqlOptimizationCount("BitmapCountPlans")
                driver:Fault := "missing"
                SELECT COUNT(*) FROM faultrows WHERE id > 65 INTO CURSOR hits
                VerifyTable(1, "Missing key position falls back to a bitmap", TRUE, {{959}})
                Check.Equal(bitmaps + 1, SqlOptimizationCount("BitmapCountPlans"))
                SELECT faultrows
                driver:Fault := "invalid"
                SELECT SUM(id) FROM faultrows WHERE id > 65 INTO CURSOR hits
                VerifyTable(1, "Invalid key position falls back to scanning matches", TRUE, {{522655}})
                Check.Equal(2, driver:Hits)
                Check.Equal(counts, SqlOptimizationCount("RangeCountPlans"))
                Check.Equal(ranges, SqlOptimizationCount("BroadRangePlans"))
                SELECT faultrows
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
            }, FALSE)
            RETURN

        [Theory, InlineData("skip", FALSE), InlineData("id", FALSE), InlineData("bottom", FALSE), InlineData("seek", FALSE)];
        [InlineData("top", TRUE), InlineData("bottom", TRUE), InlineData("skip", TRUE), InlineData("id", TRUE)];
        [InlineData("position", TRUE), InlineData("storage", TRUE)];
        PUBLIC METHOD AdaptiveReadFailure(operation AS STRING, broad AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                VAR fallbacks := SqlOptimizationCount("AdaptiveTopFallbacks")
                VAR endpoints := SqlOptimizationCount("AdaptiveMinMaxFallbacks")
                VAR ranges := SqlOptimizationCount("BroadRangePlans")
                VAR counts := SqlOptimizationCount("RangeCountPlans")
                _TALLY := 77
                driver:Fault := operation
                LOCAL execute := { =>
                    IF operation == "position" .OR. operation == "storage"
                        SELECT COUNT(*) FROM faultrows WHERE id > 65 INTO CURSOR failedresult
                    ELSEIF broad
                        SELECT SUM(id) FROM faultrows WHERE id BETWEEN 2 AND 1022 INTO CURSOR failedresult
                    ELSEIF operation == "bottom"
                        SELECT MIN(qty), MAX(qty) FROM faultrows WHERE id > 0 INTO CURSOR failedresult
                    ELSEIF operation == "seek"
                        // Miss the first 16 keys and fail in the ordinary bitmap plan.
                        SELECT TOP 1 id FROM faultrows WHERE id >= 900 ORDER BY qty INTO CURSOR failedresult
                    ELSE
                        SELECT TOP 5 id FROM faultrows WHERE id > 0 ORDER BY qty INTO CURSOR failedresult
                    ENDIF
                } AS Action
                IF operation == "id" .OR. operation == "position"
                    Check.ThrowsAny<IOException>(execute)
                ELSE
                    Check.ThrowsAny<RddError>(execute)
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(fallbacks + IIF(operation == "seek", 1, 0), SqlOptimizationCount("AdaptiveTopFallbacks"))
                Check.Equal(endpoints, SqlOptimizationCount("AdaptiveMinMaxFallbacks"))
                Check.Equal(ranges, SqlOptimizationCount("BroadRangePlans"))
                Check.Equal(counts, SqlOptimizationCount("RangeCountPlans"))
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("failedresult"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
            }, FALSE)
            RETURN

        [Theory, InlineData("skip", FALSE), InlineData("id", FALSE), InlineData("bottom", FALSE), ;
            InlineData("goto", FALSE), InlineData("id", TRUE)];
        PUBLIC METHOD BitmapOrderReadFailure(operation AS STRING, usePercent AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                VAR endpoints := operation == "bottom"
                VAR fallback := operation == "goto"
                IF fallback
                    // One matching key precedes a long gap. Fail on the second candidate of the retry.
                    DbGoTo(1)
                    FieldPut(2, 12000)
                    DbGoTo(512)
                ELSE
                    RuntimeState.DataSession:CurrentWorkarea:Found := TRUE
                ENDIF
                VAR position := i"{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}"
                VAR plan := IIF(endpoints, "BitmapIndexMinMaxPlans", "BitmapIndexOrderPlans")
                VAR plans := SqlOptimizationCount(plan)
                VAR counts := SqlOptimizationCount("BitmapCountPlans")
                VAR retries := SqlOptimizationCount("AdaptiveTopFallbacks")
                driver:QtyReads := 0
                driver:Fault := operation
                // The two WHERE tags never read qty. Wait for the first output row or MIN.
                driver:FailWhen := { => driver:QtyReads > 0 }
                LOCAL execute := { =>
                    IF endpoints
                        SELECT COUNT(*), MIN(qty), MAX(qty) FROM faultrows ;
                            WHERE id <= 1022 AND bucket <= 19 INTO CURSOR hits
                    ELSEIF fallback
                        SELECT TOP 3 id FROM faultrows WHERE id <= 704 AND bucket <= 23 ORDER BY qty DESC INTO CURSOR hits
                    ELSEIF usePercent
                        SELECT TOP 0.4 PERCENT id FROM faultrows WHERE id <= 1022 AND bucket <= 19 ORDER BY qty INTO CURSOR hits
                    ELSE
                        SELECT TOP 3 id FROM faultrows WHERE id <= 1022 AND bucket <= 19 ORDER BY qty INTO CURSOR hits
                    ENDIF
                } AS Action
                _TALLY := 77
                IF operation == "id"
                    Check.ThrowsAny<IOException>(execute)
                ELSE
                    Check.ThrowsAny<RddError>(execute)
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(plans, SqlOptimizationCount(plan))
                Check.Equal(counts, SqlOptimizationCount("BitmapCountPlans"))
                Check.Equal(retries + IIF(fallback, 1, 0), SqlOptimizationCount("AdaptiveTopFallbacks"))
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("hits"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(position, i"{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}")
                execute()
                IF endpoints
                    VerifyTable(1, "Publish the count only with both endpoints", TRUE, {{640, 10, 10120}})
                    Check.Equal(counts + 1, SqlOptimizationCount("BitmapCountPlans"))
                ELSEIF fallback
                    VerifyTable(3, "Discard the first buffered match before retrying", TRUE, {{1}, {696}, {695}})
                    Check.Equal(retries + 2, SqlOptimizationCount("AdaptiveTopFallbacks"))
                ELSE
                    VerifyTable(3, "Retry the ordered bitmap from its first match", TRUE, {{1}, {2}, {3}})
                ENDIF
                Check.Equal(plans + IIF(fallback, 0, 1), SqlOptimizationCount(plan))
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CompoundReadFailure(unionRange AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                _TALLY := 77
                IF unionRange
                    // Fail in the last interval after the first two have been merged and read.
                    driver:Fault := "position"
                    driver:FailWhen := { => driver:RecNo > 900 }
                    Check.ThrowsAny<IOException>({ =>
                        SELECT COUNT(*) FROM faultrows WHERE id BETWEEN 10 AND 100 OR id < 20 OR id >= 901 INTO CURSOR failedresult
                    })
                ELSE
                    driver:Fault := "id"
                    Check.ThrowsAny<IOException>({ =>
                        SELECT COUNT(*) FROM faultrows WHERE id > 0 AND id = 2 INTO CURSOR failedresult
                    })
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("failedresult"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE, "goto"), InlineData(FALSE, "last"), InlineData(TRUE, "skip")];
        PUBLIC METHOD IndependentOrNavigation(disabled AS LOGIC, fault AS STRING) AS VOID
            WithOptimization(disabled, { =>
                VAR driver := PrepareRangeRows()
                CREATE CURSOR feed (id I)
                FOR VAR n := 1 TO 6
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                INDEX ON id TAG byid
                OrdSetFocus(0)
                DbGoTo(6)
                VAR sql := "SELECT j.id AS jid, f.id AS fid FROM feed j, faultrows f WHERE j.id <= 5 " + ;
                    "AND (j.id = 2 OR f.id = 2 OR f.id = 7) AND f.id <= 5"
                VAR plans := QueryOptimizerDiagnostic("IndependentCrossTableOrPlans")
                // Arm only after materialization. Row 2 is the sparse right match, row 3 needs the full restricted list.
                driver:FailWhen := { => Used("joined") }
                driver:Fault := fault
                _TALLY := 77
                Check.ThrowsAny<RddError>({ => __SqlSelect(sql + " INTO CURSOR joined") })
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("joined"))
                Check.Equal("FEED", Alias())
                Check.Equal(6, (INT)RecNo())
                Check.Equal(512, (INT)driver:RecNo)
                __SqlSelect(sql + " INTO CURSOR joined")
                VerifyTable(9, "Retry preserves pair order and emits the overlap once", TRUE, ;
                    {{1,2}, {2,1}, {2,2}, {2,3}, {2,4}, {2,5}, {3,2}, {4,2}, {5,2}})
                Check.Equal(IIF(disabled, 0, 2), QueryOptimizerDiagnostic("IndependentCrossTableOrPlans") - plans)

                // Five candidates per side exceed the small nested-loop limit.
                VAR indexes := SqlOptimizationCount("IndexJoins")
                plans := QueryOptimizerDiagnostic("IndependentCrossTableOrPlans")
                __SqlSelect(sql + " AND j.id = f.id INTO CURSOR joined")
                VerifyTable(1, "The equality join retains the full OR predicate", TRUE, {{2,2}})
                VerifySqlOptimization("IndexJoins", indexes)
                Check.Equal(plans, QueryOptimizerDiagnostic("IndependentCrossTableOrPlans"))
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD LazyStreamingJoinKeys(indexed AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                DbGoTo(3)
                SET OPTIMIZE ON
                SET DELETED OFF
                CREATE CURSOR prefix_rows (id I, qty I)
                INSERT INTO prefix_rows VALUES (1, 20)
                CREATE CURSOR links (id I, qty I)
                IF indexed
                    FOR VAR n := 1 TO 8
                        INSERT INTO links VALUES (1, n)
                    NEXT
                    INDEX ON id TAG byid
                    INDEX ON qty TAG byqty
                    OrdSetFocus(0)
                ELSE
                    INSERT INTO links VALUES (2, 20)
                ENDIF
                VAR streams := SqlOptimizationCount("StreamingMultiTableJoins")
                VAR switches := SqlOptimizationCount("IndexJoinKeySwitches")
                driver:QtyReads := 0
                driver:Fault := "field"
                VAR sql := "SELECT p.id FROM prefix_rows p JOIN links b ON p.id = b.id" + ;
                    IIF(indexed, " AND p.qty = b.qty", "") + " JOIN faultrows f ON b.qty = f.qty INTO CURSOR joined"
                LOCAL execute := { => __SqlSelect(sql) } AS Action
                execute()
                VerifyTable(0, "An empty prefix never reads the final hash keys", TRUE)
                Check.Equal(0, driver:QtyReads)
                Check.Equal(streams + 1, SqlOptimizationCount("StreamingMultiTableJoins"))
                Check.Equal(switches + IIF(indexed, 1, 0), SqlOptimizationCount("IndexJoinKeySwitches"))

                SELECT links
                INSERT INTO links VALUES (1, 20)
                DbGoTo(1)
                _TALLY := 77
                Check.ThrowsAny<IOException>(execute)
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("joined"))
                Check.Equal("LINKS", Alias())
                Check.Equal(1, (INT)RecNo())
                Check.Equal(3, (INT)driver:RecNo)
                execute()
                VerifyTable(1, "Retry after a failed final key read", TRUE, {{1}})
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BufferedJoinPositionFailure(replay AS LOGIC) AS VOID
            WithOptimization(FALSE, { =>
                SET DELETED OFF
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                DbGoTo(3)
                CREATE CURSOR tail_rows (id I)
                FOR VAR n := 1 TO 3
                    INSERT INTO tail_rows VALUES (n)
                NEXT
                INDEX ON id TAG byid
                OrdSetFocus(0)
                CREATE CURSOR prefix_rows (id I)
                INSERT INTO prefix_rows VALUES (1)
                LOCAL execute := { =>
                    SELECT b.id FROM prefix_rows p JOIN faultrows b ON p.id <= b.id ;
                        JOIN tail_rows t ON b.id = t.id INTO CURSOR joined
                } AS Action
                VAR buffered := SqlOptimizationCount("BufferedJoinRows")
                // Position record two while collecting the prefix or while replaying the complete buffer.
                driver:FailWhen := { => (SqlOptimizationCount("BufferedJoinRows") - buffered == 3) == replay }
                driver:Fault := "goto"
                _TALLY := 77
                Check.ThrowsAny<RddError>(execute)
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("joined"))
                Check.Equal("PREFIX_ROWS", Alias())
                Check.Equal(3, (INT)driver:RecNo)
                buffered := SqlOptimizationCount("BufferedJoinRows")
                execute()
                VerifyTable(3, "Retry replays the prefix in source order", TRUE, {{1}, {2}, {3}})
                Check.Equal(3, SqlOptimizationCount("BufferedJoinRows") - buffered)
            })
            RETURN

        PRIVATE STATIC METHOD VerifyBufferedJoinCache(keyAt AS Func<INT, INT>, seeks AS INT, cached AS INT, ;
            switched AS LOGIC, expected := 1024 AS INT, firstKey := -1 AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                CREATE CURSOR prefix_rows (id I)
                INSERT INTO prefix_rows VALUES (1)
                CREATE CURSOR links (seed I, id I NULL)
                FOR VAR n := 0 TO 1023
                    DbAppend()
                    FieldPut(1, 1)
                    VAR key := keyAt(n)
                    IF key < 0
                        FieldPut(2, NULL)
                    ELSE
                        FieldPut(2, key)
                    ENDIF
                NEXT
                VAR hits := SqlOptimizationCount("IndexJoinCacheHits")
                VAR switches := SqlOptimizationCount("JoinHashSwitches")
                VAR filtered := SqlOptimizationCount("WherePrefilteredJoins")
                driver:SeekKeys := List<INT>{}
                SELECT COUNT(*) AS matches FROM prefix_rows p JOIN links b ON p.id = b.seed ;
                    JOIN faultrows f ON b.id = f.id WHERE f.qty <= 5120 INTO CURSOR joined
                VerifyTable(1, "Preserve all matches across cached probes and hash transitions", TRUE, {{expected}})
                VerifySqlOptimization("WherePrefilteredJoins", filtered)
                // Exclude the Qty range boundary from the Id seeks.
                driver:SeekKeys:RemoveAll({ key => key == 5120 })
                Check.Equal(seeks, driver:SeekKeys:Count)
                IF firstKey >= 0
                    FOR VAR i := 0 TO seeks - 1
                        Check.Equal(firstKey + i, driver:SeekKeys[i])
                    NEXT
                ENDIF
                Check.Equal(cached, SqlOptimizationCount("IndexJoinCacheHits") - hits)
                Check.Equal(IIF(switched, 1, 0), SqlOptimizationCount("JoinHashSwitches") - switches)
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BufferedJoinCacheBudget(mixed AS LOGIC) AS VOID
            // Zero is a cacheable miss. The mixed stream uses NULL instead, then distinct keys 16..527.
            IF mixed
                VerifyBufferedJoinCache({ n => IIF(n >= 512, 16 + n - 512, IIF(n % 16 == 0, -1, n % 16)) }, ;
                    256, 465, TRUE, 977, 1)
            ELSE
                VerifyBufferedJoinCache({ n => n % 16 }, 16, 1008, FALSE, 960, 0)
            ENDIF
            RETURN

        [Theory, InlineData(64), InlineData(65), InlineData(300)];
        PUBLIC METHOD BufferedJoinCacheChurn(keys AS INT) AS VOID
            // Start the capacity tests at key 1. The benchmark's 300-key cycle resumes at key 257.
            VAR offset := IIF(keys == 300, 0, 256)
            VerifyBufferedJoinCache({ n => IIF(n < 256, 1, 1 + (n - offset) % keys) }, ;
                IIF(keys == 64, 64, 256), IIF(keys == 64, 960, 256), keys > 64)
            RETURN

        [Theory, InlineData(128), InlineData(129)];
        PUBLIC METHOD BufferedJoinCacheBurst(burst AS INT) AS VOID
            // Repeat key 128 through tuple 512. After 128 cold probes only a new key warrants switching.
            VerifyBufferedJoinCache({ n => IIF(n < 512, Math.Min(n + 1, 128), 128 + Math.Min(n - 511, burst)) }, ;
                256, IIF(burst == 128, 768, 384), burst > 128, 1024, 1)
            RETURN

        [Theory, InlineData("seek", FALSE), InlineData("id", FALSE), InlineData("key", FALSE)];
        [InlineData("id", TRUE), InlineData("key", TRUE)];
        PUBLIC METHOD BufferedJoinTailFailure(fault AS STRING, early AS LOGIC) AS VOID
            WithOptimization(FALSE, { =>
                SET DELETED OFF
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                VAR rightRows := IIF(early, 512, 257)
                VAR leftRows := IIF(early, 1024, 260)
                VAR probes := IIF(early, 256, 257)
                FOR VAR n := 4 TO rightRows
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                INDEX ON id TAG byid
                OrdSetFocus(0)
                DbGoTo(3)
                CREATE CURSOR links (id I)
                FOR VAR i := 0 TO leftRows - 1
                    DbAppend()
                    FieldPut(1, IIF(early, IIF(i < 256, 1, 1 + i % 300), 1 + i % 257))
                NEXT
                CREATE CURSOR prefix_rows (id I)
                INSERT INTO prefix_rows VALUES (rightRows + 1)
                LOCAL execute := { =>
                    SELECT COUNT(*) AS hits FROM prefix_rows p JOIN links b ON p.id <= b.id ;
                        JOIN faultrows f ON b.id = f.id INTO CURSOR joined
                } AS Action
                VAR switches := SqlOptimizationCount("JoinHashSwitches")
                VAR fallbacks := SqlOptimizationCount("AdaptiveHashFallbacks")
                VAR buffered := SqlOptimizationCount("BufferedJoinRows")
                driver:SeekKeys := List<INT>{}
                driver:Fault := "top"
                execute()
                VerifyTable(1, "An empty prefix never scans or probes the indexed tail", TRUE, {{0}})
                Check.Equal(0, driver:Hits)
                Check.Empty(driver:SeekKeys)
                Check.Equal(buffered, SqlOptimizationCount("BufferedJoinRows"))

                SELECT prefix_rows
                INSERT INTO prefix_rows VALUES (1)
                DbGoTo(1)
                driver:Fault := fault
                // Fail on the second indexed lookup or reading the second key in the hash build.
                driver:FailWhen := { => driver:SeekKeys:Count == IIF(fault == "seek", 2, probes) }
                _TALLY := 77
                IF fault == "key"
                    execute()
                    VerifyTable(1, "An incomplete hash keeps the index for the remaining rows", TRUE, {{leftRows}})
                    Check.Equal(IIF(early, 768, 260), driver:SeekKeys:Count)
                ELSE
                    IF fault == "seek"
                        Check.ThrowsAny<RddError>(execute)
                    ELSE
                        Check.ThrowsAny<IOException>(execute)
                    ENDIF
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("joined"))
                    Check.Equal("PREFIX_ROWS", Alias())
                    Check.Equal(1, (INT)RecNo())
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(switches, SqlOptimizationCount("JoinHashSwitches"))
                Check.Equal(fallbacks + IIF(fault == "key", 1, 0), SqlOptimizationCount("AdaptiveHashFallbacks"))
                SELECT faultrows
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(3, (INT)RecNo())
                driver:SeekKeys:Clear()
                buffered := SqlOptimizationCount("BufferedJoinRows")
                execute()
                VerifyTable(1, "Retry switches once without losing or repeating a row", TRUE, {{leftRows}})
                Check.Equal(256, SqlOptimizationCount("BufferedJoinRows") - buffered)
                Check.Equal(probes, driver:SeekKeys:Count)
                Check.Equal(switches + 1, SqlOptimizationCount("JoinHashSwitches"))
            })
            RETURN

        [Theory, InlineData("seek", FALSE), InlineData("skip", FALSE)];
        [InlineData("seek", TRUE), InlineData("skip", TRUE)];
        PUBLIC METHOD StreamingJoinKeyProbeFailure(fault AS STRING, driving AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                CREATE CURSOR prefix_rows (id I)
                INSERT INTO prefix_rows VALUES (1)
                CREATE CURSOR probe_keys (id I)
                INSERT INTO probe_keys VALUES (2)
                INSERT INTO probe_keys VALUES (1)
                SELECT faultrows
                VAR filters := SqlOptimizationCount("JoinKeyFilters")
                driver:SeekKeys := List<INT>{}
                driver:Fault := fault
                driver:FailWhen := { => driver:SeekKeys:Count == 2 }
                LOCAL execute := { =>
                    IF driving
                        SELECT b.id FROM faultrows b JOIN prefix_rows p ON p.id <= b.id ;
                            JOIN probe_keys k ON b.id = k.id INTO CURSOR joined
                    ELSE
                        SELECT b.id FROM prefix_rows p JOIN faultrows b ON p.id <= b.id ;
                            JOIN probe_keys k ON b.id = k.id INTO CURSOR joined
                    ENDIF
                } AS Action
                _TALLY := 77
                Check.ThrowsAny<RddError>(execute)
                Check.Equal(1, driver:Hits)
                Check.Equal(filters, SqlOptimizationCount("JoinKeyFilters"))
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("joined"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
                execute()
                VerifyTable(2, "Retry includes the already positioned first match exactly once", TRUE, {{1}, {2}})
                Check.Equal(filters + 1, SqlOptimizationCount("JoinKeyFilters"))
            }, FALSE)
            RETURN

        [Theory, InlineData("seek"), InlineData("skip"), InlineData("id"), InlineData("goto")];
        PUBLIC METHOD ReorderedJoinFailure(fault AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                CREATE CURSOR feed (n I)
                FOR VAR n := 0 TO 127
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                CREATE CURSOR picks (id I)
                INSERT INTO picks VALUES (2)
                INSERT INTO picks VALUES (1)
                SELECT faultrows
                VAR restored := SqlOptimizationCount("JoinOrderRestores")
                LOCAL execute := { =>
                    SELECT p.n, b.id FROM feed p JOIN faultrows b ON p.n = b.bucket ;
                        JOIN picks k ON k.id = b.id INTO CURSOR joined
                } AS Action
                // Exercise both the speculative index walk and replay after output starts.
                driver:Fault := fault
                driver:FailWhen := { => fault != "goto" .OR. Used("joined") }
                _TALLY := 77
                IF fault == "id"
                    Check.ThrowsAny<IOException>(execute)
                ELSE
                    Check.ThrowsAny<RddError>(execute)
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("joined"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
                execute()
                VerifyTable(2, "Retry a reordered join in the original row order", TRUE, {{0, 1}, {1, 2}})
                Check.Equal(restored + IIF(fault == "goto", 2, 1), SqlOptimizationCount("JoinOrderRestores"))
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD PrepareJoinKeys(runKey AS INT, hits AS INT) AS ReadFaultRdd
            VAR driver := PrepareRangeRows()
            // The first key contributes one match. The existing runKey contributes another.
            FOR VAR n := runKey - hits + 2 TO runKey - 1
                DbGoTo(n)
                FieldPut(1, runKey)
            NEXT
            DbGoTo(512)
            CREATE CURSOR feed (id I)
            INSERT INTO feed VALUES (1)
            INSERT INTO feed VALUES (runKey)
            INSERT INTO feed VALUES (runKey)
            DbGoTo(1)
            driver:SeekKeys := List<INT>{}
            RETURN driver

        [Theory, InlineData(127, 1024, FALSE), InlineData(128, 1024, FALSE), InlineData(129, 1024, FALSE)];
        [InlineData(129, 500, FALSE), InlineData(8, 1024, TRUE)];
        PUBLIC METHOD JoinKeyTraversalLimit(hits AS INT, runKey AS INT, interrupt AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareJoinKeys(runKey, hits)
                IF interrupt
                    driver:Fault := "incomplete"
                    driver:FailWhen := { => driver:SeekKeys:Count == 2 }
                ENDIF
                VAR filters := SqlOptimizationCount("JoinKeyFilters")
                VAR probes := SqlOptimizationCount("JoinKeyProbes")
                VAR candidates := SqlOptimizationCount("JoinKeyCandidates")
                VAR fallbacks := SqlOptimizationCount("JoinKeyFallbacks")
                // At 1024 rows the budget is 128 across both keys, even when the last skip reaches EOF.
                VAR fallback := interrupt .OR. hits > 128
                SELECT COUNT(*) AS matches FROM faultrows f JOIN feed j ON f.id = j.id INTO CURSOR joined
                Check.Equal(2 * hits - 1, (INT)FieldGet(1))
                Check.Equal(IIF(interrupt, 1, 0), driver:Hits)
                Check.Equal(2, driver:SeekKeys:Count)
                Check.Equal(2, SqlOptimizationCount("JoinKeyProbes") - probes)
                Check.Equal(IIF(fallback, 0, 1), SqlOptimizationCount("JoinKeyFilters") - filters)
                Check.Equal(IIF(fallback, 0, hits), SqlOptimizationCount("JoinKeyCandidates") - candidates)
                Check.Equal(IIF(fallback, 1, 0), SqlOptimizationCount("JoinKeyFallbacks") - fallbacks)
                SELECT faultrows
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CorrelationIndexProbe(interrupt AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareJoinKeys(1024, 8)
                INSERT INTO feed VALUES (2048)
                INSERT INTO feed VALUES (2048)
                driver:Found := TRUE
                IF interrupt
                    // Interrupt the duplicate run after the first key succeeded.
                    driver:Fault := "incomplete"
                    driver:FailWhen := { => driver:SeekKeys:Count == 2 }
                ENDIF
                VAR plans := SqlOptimizationCount("CorrelationIndexPlans")
                VAR fallbacks := SqlOptimizationCount("CorrelationIndexFallbacks")
                SELECT (SELECT COUNT(*) FROM faultrows f WHERE f.id = j.id) AS hits FROM feed j INTO CURSOR counted
                VerifyTable(5, "Count each key once even after an incomplete probe", TRUE, {{1}, {7}, {7}, {0}, {0}})
                Check.Equal(IIF(interrupt, 1, 0), driver:Hits)
                Check.Equal(IIF(interrupt, 2, 3), driver:SeekKeys:Count)
                IF !interrupt
                    Check.True(driver:SeekKeys:Contains(2048))
                ENDIF
                Check.Equal(IIF(interrupt, 0, 1), SqlOptimizationCount("CorrelationIndexPlans") - plans)
                Check.Equal(IIF(interrupt, 1, 0), SqlOptimizationCount("CorrelationIndexFallbacks") - fallbacks)
                SELECT faultrows
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
                Check.True(Found())
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD CorrelationFirstMatch() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareJoinKeys(1024, 513)
                driver:ForwardSkips := 0
                VAR firstHits := SqlOptimizationCount("CorrelationFirstHits")
                SELECT j.id FROM feed j WHERE EXISTS (SELECT f.id FROM faultrows f WHERE f.id = j.id) INTO CURSOR hits
                VerifyTable(3, "A single hit suffices even for a long duplicate run", TRUE, {{1}, {1024}, {1024}})
                Check.Equal(2, driver:SeekKeys:Count)
                Check.Equal(2, SqlOptimizationCount("CorrelationFirstHits") - firstHits)
                Check.Equal(0, driver:ForwardSkips)
                Check.Equal(0, driver:PositionReads)
            }, FALSE)
            RETURN

        [Theory, InlineData("seek"), InlineData("id"), InlineData("incomplete")];
        PUBLIC METHOD CorrelationBitmapFailure(fault AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                INSERT INTO faultrows VALUES (1025, 10250, 0)
                DbGoTo(512)
                CREATE CURSOR feed (id I)
                INSERT INTO feed VALUES (1)
                INSERT INTO feed VALUES (2)
                INSERT INTO feed VALUES (1025)
                SELECT faultrows
                VAR plans := SqlOptimizationCount("CorrelationBitmapProbes")
                VAR fallbacks := SqlOptimizationCount("CorrelationIndexFallbacks")
                driver:Found := TRUE
                driver:Fault := fault
                // Fail only on the correlation index, after building the Qty bitmap.
                driver:FailWhen := { => IndexOrd() == 1 .AND. (fault == "seek" .OR. driver:RecNo == 2) }
                LOCAL execute := { =>
                    SELECT (SELECT COUNT(f.id) FROM faultrows f WHERE f.id = j.id AND f.qty <= 10240) AS n ;
                        FROM feed j INTO CURSOR hits
                } AS Action
                _TALLY := 77
                IF fault == "incomplete"
                    execute()
                    VerifyTable(3, "The original bitmap survives a partial probe", TRUE, {{1}, {1}, {0}})
                    SELECT faultrows
                ELSE
                    IF fault == "id"
                        Check.ThrowsAny<IOException>(execute)
                    ELSE
                        Check.ThrowsAny<RddError>(execute)
                    ENDIF
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("hits"))
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(plans, SqlOptimizationCount("CorrelationBitmapProbes"))
                Check.Equal(IIF(fault == "incomplete", 1, 0), SqlOptimizationCount("CorrelationIndexFallbacks") - fallbacks)
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
                Check.True(Found())
                execute()
                VerifyTable(3, "Retry after a residual probe failure", TRUE, {{1}, {1}, {0}})
                Check.Equal(plans + 1, SqlOptimizationCount("CorrelationBitmapProbes"))
            }, FALSE)
            RETURN

        [Theory, InlineData("short", FALSE), InlineData("missing", FALSE), InlineData("invalid", FALSE)];
        [InlineData("incomplete", FALSE), InlineData("position", FALSE), InlineData("storage", FALSE)];
        [InlineData("incomplete", TRUE), InlineData("position", TRUE), InlineData("storage", TRUE)];
        PUBLIC METHOD CorrelationSpanFailure(fault AS STRING, fieldCount AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows(512)
                CREATE CURSOR feed (qty I)
                INSERT INTO feed VALUES (10)
                INSERT INTO feed VALUES (10240)
                INSERT INTO feed VALUES (10)
                SELECT faultrows
                VAR spans := SqlOptimizationCount("CorrelationSpanCounts")
                driver:Found := TRUE
                driver:Fault := fault
                IF fault == "incomplete"
                    // Interrupt the second run after the first count was obtained by position.
                    driver:FailWhen := { => driver:PositionReads > 0 .AND. driver:RecNo == 1024 }
                ENDIF
                VAR count := IIF(fieldCount, "COUNT(f.id)", "COUNT(*)")
                LOCAL execute := { => __SqlSelect("SELECT (SELECT " + count + ;
                    " FROM faultrows f WHERE f.qty = j.qty) AS n FROM feed j INTO CURSOR hits") } AS Action
                _TALLY := 77
                IF fault == "position" .OR. fault == "storage"
                    IF fault == "position"
                        Check.ThrowsAny<IOException>(execute)
                    ELSE
                        Check.ThrowsAny<RddError>(execute)
                    ENDIF
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("hits"))
                ELSE
                    execute()
                    VerifyTable(3, "Discard partial counts and scan each key once", TRUE, {{512}, {1}, {512}})
                    SELECT faultrows
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(spans, SqlOptimizationCount("CorrelationSpanCounts"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
                Check.True(Found())
                driver:ForwardSkips := 0
                execute()
                VerifyTable(3, "Retry with reliable positions", TRUE, {{512}, {1}, {512}})
                Check.Equal(spans + 1, SqlOptimizationCount("CorrelationSpanCounts"))
                Check.True(driver:ForwardSkips <= 66)
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD CorrelationLiteralOuterReads() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CREATE TABLE faultrows FREE (id I, qty I)
                INSERT INTO faultrows VALUES (1, 10)
                INSERT INTO faultrows VALUES (2, 20)
                VAR driver := (ReadFaultRdd)OpenFaultRows(TYPEOF(ReadFaultRdd), FALSE)
                driver:QtyReads := 0
                driver:Fault := "field"
                driver:FailWhen := { => driver:QtyReads == 2 }
                VAR plans := SqlOptimizationCount("CorrelationIndexPlans")
                SELECT (SELECT COUNT(1) FROM broad_rows i WHERE i.id = f.qty) AS n ;
                    FROM faultrows f WHERE f.id = 1 INTO CURSOR hits
                Check.Equal(0, driver:Hits)
                Check.Equal(1, driver:QtyReads)
                Check.Equal(plans, SqlOptimizationCount("CorrelationIndexPlans"))
                VerifyTable(1, "Only the included outer row supplies a key", TRUE, {{1}})
            }, 1024)
            RETURN

        [Theory, InlineData("seek", FALSE), InlineData("skip", FALSE), InlineData("incomplete", FALSE)];
        [InlineData("seek", TRUE), InlineData("skip", TRUE), InlineData("incomplete", TRUE)];
        PUBLIC METHOD CorrelationOuterFailure(fault AS STRING, useRange AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareRangeRows()
                SELECT id FROM faultrows INTO CURSOR lookup_rows READWRITE
                INDEX ON id TAG byid
                OrdSetFocus(0)
                SELECT faultrows
                VAR selections := SqlOptimizationCount("CorrelationOuterSelections")
                VAR reused := SqlOptimizationCount("CorrelationCandidateReuses")
                VAR seeks := IIF(useRange, 1, 2)
                VAR predicate := IIF(useRange, "f.id BETWEEN 1 AND 10 AND f.id <= 2", "f.id IN (1, 2)")
                driver:SeekKeys := List<INT>{}
                driver:ForwardSkips := 0
                driver:Fault := fault
                // Fail the range lookahead after the first seven single steps.
                driver:FailWhen := { => driver:SeekKeys:Count == seeks .AND. ;
                    (!useRange .OR. fault == "seek" .OR. driver:ForwardSkips == 7) }
                LOCAL execute := { => __SqlSelect("SELECT f.id FROM faultrows f WHERE " + predicate + ;
                    " AND EXISTS (SELECT l.id FROM lookup_rows l WHERE l.id = f.id) INTO CURSOR hits") } AS Action
                _TALLY := 77
                IF fault == "incomplete"
                    execute()
                    VerifyTable(2, "An incomplete outer probe cannot narrow the inner lookup", TRUE, {{1}, {2}})
                    SELECT faultrows
                ELSE
                    Check.ThrowsAny<RddError>(execute)
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("hits"))
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(selections, SqlOptimizationCount("CorrelationOuterSelections"))
                Check.Equal(reused, SqlOptimizationCount("CorrelationCandidateReuses"))
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(512, (INT)RecNo())
                driver:SeekKeys:Clear()
                execute()
                VerifyTable(2, "Retry after an outer probe failure", TRUE, {{1}, {2}})
                Check.Equal(selections + 1, SqlOptimizationCount("CorrelationOuterSelections"))
                Check.Equal(reused + 1, SqlOptimizationCount("CorrelationCandidateReuses"))
                Check.Equal(seeks, driver:SeekKeys:Count)
            }, FALSE)
            RETURN

        [Theory, InlineData("seek", FALSE), InlineData("skip", FALSE), InlineData("id", FALSE), InlineData("goto", FALSE)];
        [InlineData("seek", TRUE), InlineData("skip", TRUE), InlineData("id", TRUE), InlineData("goto", TRUE)];
        PUBLIC METHOD JoinKeyReadFailure(fault AS STRING, correlated AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                // Seek past record 2 to exercise restoration even when EXISTS stops on its first match.
                VAR driver := PrepareJoinKeys(IIF(fault == "goto", 3, 2), 2)
                driver:Fault := fault
                IF fault == "goto"
                    // Fail while restoring the saved position after both probes.
                    driver:FailWhen := { => IndexOrd() == 0 .AND. driver:SeekKeys:Count == 2 }
                    Check.True(driver:GoTo(2))
                ELSE
                    driver:FailWhen := { => IndexOrd() == 1 .AND. (fault == "id" .OR. driver:SeekKeys:Count == 2) }
                ENDIF
                VAR plan := IIF(correlated, "CorrelationIndexPlans", "JoinKeyFilters")
                VAR fallback := IIF(correlated, "CorrelationIndexFallbacks", "JoinKeyFallbacks")
                VAR filters := SqlOptimizationCount(plan)
                VAR fallbacks := SqlOptimizationCount(fallback)
                _TALLY := 77
                LOCAL execute := { =>
                    IF correlated .AND. fault == "skip"
                        SELECT j.id FROM feed j WHERE (SELECT COUNT(*) FROM faultrows f WHERE f.id = j.id) > 0 INTO CURSOR failedresult
                    ELSEIF correlated
                        SELECT j.id FROM feed j WHERE EXISTS (SELECT f.id FROM faultrows f WHERE f.id = j.id) INTO CURSOR failedresult
                    ELSE
                        SELECT COUNT(*) FROM faultrows f JOIN feed j ON f.id = j.id INTO CURSOR failedresult
                    ENDIF
                } AS Action
                IF fault == "id"
                    Check.ThrowsAny<IOException>(execute)
                ELSE
                    Check.ThrowsAny<RddError>(execute)
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(filters, SqlOptimizationCount(plan))
                Check.Equal(fallbacks, SqlOptimizationCount(fallback))
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("failedresult"))
                Check.Equal("FEED", Alias())
                Check.Equal(1, (INT)RecNo())
                SELECT faultrows
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(IIF(fault == "goto", 2, 512), (INT)RecNo())
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE, "seek"), InlineData(TRUE, "skip"), InlineData(TRUE, "id")];
        [InlineData(FALSE, "seek"), InlineData(FALSE, "skip")];
        PUBLIC METHOD JoinedDmlProbeFailure(probeTarget AS LOGIC, fault AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := PrepareJoinKeys(2, 2)
                SET DELETED ON
                VAR failRestore := fault == "id"
                IF failRestore
                    SELECT faultrows
                    DbGoTo(0)
                    SELECT feed
                    driver:NextFault := "bottom"
                ENDIF
                driver:Fault := fault
                driver:FailWhen := { => driver:SeekKeys:Count == 2 }
                LOCAL execute := { =>
                    IF probeTarget
                        UPDATE faultrows SET qty = qty + 1 FROM feed f WHERE faultrows.id = f.id
                    ELSE
                        UPDATE feed SET id = r.qty FROM faultrows r WHERE feed.id = r.id
                    ENDIF
                } AS Action
                VAR filters := SqlOptimizationCount("JoinKeyFilters")
                VAR fallbacks := SqlOptimizationCount("JoinKeyFallbacks")
                _TALLY := 77
                IF failRestore
                    VAR failure := Check.ThrowsAny<AggregateException>(execute)
                    Check.IsType<IOException>(failure:InnerExceptions[0])
                    Check.IsType<RddError>(failure:InnerExceptions[1])
                ELSE
                    Check.ThrowsAny<RddError>(execute)
                ENDIF
                Check.Equal(IIF(failRestore, 2, 1), driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.Equal(filters, SqlOptimizationCount("JoinKeyFilters"))
                Check.Equal(fallbacks, SqlOptimizationCount("JoinKeyFallbacks"))
                Check.True(SetDeleted())
                Check.Equal("FEED", Alias())
                Check.Equal(1, (INT)RecNo())
                Check.Equal(1, (INT)FieldGet(1))
                SELECT faultrows
                Check.Equal(0, (INT)IndexOrd())
                IF !failRestore
                    Check.Equal(512, (INT)RecNo())
                ENDIF
                DbGoTo(1)
                Check.Equal(10, (INT)FieldGet(2))
                execute()
                Check.Equal(IIF(probeTarget, 2, 3), (INT)_TALLY)
                Check.Equal(filters + 1, SqlOptimizationCount("JoinKeyFilters"))
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinedDmlTargetKeyFailure(failRestore AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                SET OPTIMIZE ON
                CREATE CURSOR feed (sid I)
                FOR VAR n := 1 TO 1024
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                INDEX ON sid TAG bysid
                OrdSetFocus(0)
                DbGoTo(512)
                SELECT faultrows
                DbGoTo(IIF(failRestore, 0, 3))
                // Reading the second target key must fail before the first assignment.
                driver:Fault := "id"
                _TALLY := 77
                LOCAL execute := { =>
                    UPDATE faultrows SET qty = f.sid FROM feed f WHERE faultrows.id = f.sid
                } AS Action
                IF failRestore
                    driver:NextFault := "bottom"
                    VAR failure := Check.ThrowsAny<AggregateException>(execute)
                    Check.IsType<IOException>(failure:InnerExceptions[0])
                    Check.IsType<RddError>(failure:InnerExceptions[1])
                ELSE
                    Check.ThrowsAny<IOException>(execute)
                    Check.Equal(3, (INT)RecNo())
                ENDIF
                Check.Equal(IIF(failRestore, 2, 1), driver:Hits)
                Check.Equal(77, (INT)_TALLY)
                Check.Same(driver, RuntimeState.Workareas:CurrentWorkarea)
                DbGoTo(1)
                Check.Equal(10, (INT)FieldGet(2))
                VAR filters := SqlOptimizationCount("JoinKeyFilters")
                execute()
                Check.Equal(3, (INT)_TALLY)
                Check.Equal(filters + 1, SqlOptimizationCount("JoinKeyFilters"))
            }, FALSE)
            RETURN

        [Theory, InlineData(16, "seek"), InlineData(17, "skip"), InlineData(18, "id")];
        [InlineData(18, "goto"), InlineData(18, "incomplete")];
        PUBLIC METHOD IndexJoinKeyProbe(runLength AS INT, fault AS STRING) AS VOID
            WithOptimization(FALSE, { =>
                SET DELETED OFF
                CREATE TABLE faultrows FREE (id I, qty I)
                VAR driver := (ReadFaultRdd)OpenFaultRows(TYPEOF(ReadFaultRdd), FALSE)
                FOR VAR n := 1 TO runLength
                    INSERT INTO faultrows VALUES (1, n)
                NEXT
                INDEX ON id TAG byid
                INDEX ON qty TAG byqty
                OrdSetFocus(0)
                DbGoTo(2)
                CREATE CURSOR feed (id I, qty I)
                FOR VAR i := 1 TO 4
                    INSERT INTO feed VALUES (1, runLength)
                NEXT
                DbGoTo(3)
                LOCAL execute := { =>
                    SELECT COUNT(*) AS matches FROM feed j JOIN faultrows f ;
                        ON j.id = f.id AND j.qty = f.qty INTO CURSOR joined
                } AS Action
                VAR switches := SqlOptimizationCount("IndexJoinKeySwitches")
                driver:SeekKeys := List<INT>{}
                driver:Fault := fault
                IF fault == "goto"
                    driver:FailWhen := { => IndexOrd() == 0 .AND. driver:SeekKeys:Count > 0 }
                ELSE
                    driver:FailWhen := { => IndexOrd() == 1 .AND. driver:SeekKeys:Count == 2 }
                ENDIF
                _TALLY := 77
                IF fault == "incomplete"
                    execute()
                    VerifyTable(1, "An incomplete trial keeps the original lookup and reaches the last match", TRUE, {{4}})
                ELSE
                    IF fault == "id"
                        Check.ThrowsAny<IOException>(execute)
                    ELSE
                        Check.ThrowsAny<RddError>(execute)
                    ENDIF
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("joined"))
                    Check.Equal("FEED", Alias())
                    Check.Equal(3, (INT)RecNo())
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(switches, SqlOptimizationCount("IndexJoinKeySwitches"))
                SELECT faultrows
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(2, (INT)RecNo())

                // The seventeenth duplicate exceeds the limit even when its skip lands at EOF.
                driver:SeekKeys:Clear()
                driver:PositionReads := 0
                VAR entries := SqlOptimizationCount("IndexJoinKeyEntries")
                VAR hits := SqlOptimizationCount("IndexJoinCacheHits")
                execute()
                VerifyTable(1, "Retry samples three rows, then caches only the selected execution key", TRUE, {{4}})
                Check.Equal(3 * (Math.Min(17, runLength) + 1), SqlOptimizationCount("IndexJoinKeyEntries") - entries)
                Check.Equal(switches + 1, SqlOptimizationCount("IndexJoinKeySwitches"))
                Check.Equal(0, driver:PositionReads)
                Check.Equal(7, driver:SeekKeys:Count)
                Check.Equal(runLength, driver:SeekKeys[6])
                Check.Equal(3, SqlOptimizationCount("IndexJoinCacheHits") - hits)
            })
            RETURN

        [Theory, InlineData("incomplete", FALSE), InlineData("id", FALSE), InlineData("skip", FALSE), InlineData("goto", FALSE)];
        [InlineData("incomplete", TRUE), InlineData("id", TRUE), InlineData("seek", TRUE), InlineData("goto", TRUE)];
        PUBLIC METHOD AdaptiveJoinReadFailure(fault AS STRING, multi AS LOGIC) AS VOID
            WithOptimization(FALSE, { =>
                SET DELETED OFF
                CREATE TABLE faultrows FREE (id I, qty I)
                VAR driver := (ReadFaultRdd)OpenFaultRows(TYPEOF(ReadFaultRdd), FALSE)
                CREATE CURSOR feed (id I, qty I)
                IF multi
                    CREATE CURSOR tail_rows (id I)
                    FOR VAR i := 1 TO 8
                        INSERT INTO tail_rows VALUES (i)
                    NEXT
                    DbGoTo(4)
                ENDIF
                // Skip fails while building the outer keys. The other failures target the inner table.
                VAR lhs := IIF(fault == "skip", "faultrows", "feed")
                VAR rhs := IIF(fault == "skip", "feed", "faultrows")
                LOCAL populate := { groups =>
                    FOR VAR groupId := 1 TO groups
                        FOR VAR n := 0 TO 15
                            DbAppend()
                            FieldPut(1, groupId)
                            FieldPut(2, (n + groupId) % 16 + 1)
                        NEXT
                    NEXT
                } AS Action<INT>
                DbSelectArea(rhs)
                populate(16)
                INDEX ON id TAG byid
                INDEX ON qty TAG byqty
                OrdSetFocus(0)
                DbGoTo(31)
                DbSelectArea(lhs)
                populate(8)
                DbGoTo(17)
                VAR sql := "SELECT COUNT(*) AS matches FROM " + lhs + " j JOIN " + rhs + ;
                    " f ON j.id = f.id AND j.qty = f.qty" + IIF(multi, " JOIN tail_rows t ON j.id = t.id", "") + ;
                    IIF(fault == "goto", " WHERE f.id <= 12", "") + ;
                    " INTO CURSOR joined"
                LOCAL execute := { => __SqlSelect(sql) } AS Action
                VAR entries := SqlOptimizationCount("IndexJoinKeyEntries")
                VAR joins := SqlOptimizationCount("AdaptiveHashJoins")
                VAR fallbacks := SqlOptimizationCount("AdaptiveHashFallbacks")
                VAR indexes := SqlOptimizationCount("IndexJoins")
                IF fault == "seek"
                    driver:FailWhen := { => IndexOrd() == 1 }
                ELSE
                    driver:FailWhen := { => IndexOrd() == 0 .AND. SqlOptimizationCount("IndexJoinKeyEntries") > entries }
                ENDIF
                // Multi-table plans collect record numbers before building the hash. Fail inside the key read.
                driver:Fault := IIF(multi .AND. fault == "incomplete", "key", fault)
                _TALLY := 77
                IF fault == "incomplete"
                    execute()
                    VerifyTable(1, "The retained index replaces an incomplete hash", TRUE, {{128}})
                ELSE
                    IF fault == "id"
                        Check.ThrowsAny<IOException>(execute)
                    ELSE
                        Check.ThrowsAny<RddError>(execute)
                    ENDIF
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("joined"))
                    Check.Equal(Select(lhs), Select())
                ENDIF
                Check.Equal(1, driver:Hits)
                Check.Equal(joins, SqlOptimizationCount("AdaptiveHashJoins"))
                VAR fallback := IIF(fault == "incomplete", 1, 0)
                Check.Equal(fallbacks + fallback, SqlOptimizationCount("AdaptiveHashFallbacks"))
                Check.Equal(indexes + fallback, SqlOptimizationCount("IndexJoins"))
                IF multi
                    Check.Equal(4, (INT)XSharp.RT.Functions.RecNo("tail_rows"))
                ENDIF
                DbSelectArea(rhs)
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(31, (INT)RecNo())
                DbSelectArea(lhs)
                Check.Equal(17, (INT)RecNo())
                execute()
                VerifyTable(1, "Retry builds the complete composite hash", TRUE, {{128}})
                Check.Equal(joins + 1, SqlOptimizationCount("AdaptiveHashJoins"))
            })
            RETURN

        [Fact];
        PUBLIC METHOD IndexJoinIncompleteProbe() AS VOID
            WithOptimization(FALSE, { =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                INSERT INTO faultrows VALUES (1, 40)
                INSERT INTO faultrows VALUES (1, 50)
                INDEX ON id TAG byid
                OrdSetFocus(0)
                DbGoTo(3)
                CREATE CURSOR feed (id I)
                FOR VAR n := 1 TO 4
                    INSERT INTO feed VALUES (1)
                NEXT
                DbGoTo(2)
                LOCAL execute := { =>
                    SELECT COUNT(*) AS matches FROM feed j JOIN faultrows f ON j.id=f.id INTO CURSOR joined
                } AS Action
                // Interrupt the duplicate run, then fail while reading a key in the fallback scan.
                driver:SeekKeys := List<INT>{}
                driver:Fault := "incomplete"
                driver:NextFault := "id"
                _TALLY := 77
                Check.ThrowsAny<IOException>(execute)
                Check.Equal(2, driver:Hits)
                Check.Equal(1, driver:SeekKeys:Count)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("joined"))
                Check.Equal("FEED", Alias())
                Check.Equal(2, (INT)RecNo())
                SELECT faultrows
                Check.Equal(0, (INT)IndexOrd())
                Check.Equal(3, (INT)RecNo())

                // On retry only the second, complete seek can supply the cache.
                SELECT feed
                driver:SeekKeys:Clear()
                driver:FieldLookupsAfterSeek := 0
                driver:Fault := "incomplete"
                execute()
                Check.Equal(2, driver:SeekKeys:Count)
                Check.Equal(0, driver:FieldLookupsAfterSeek)
                VerifyTable(1, "Retry after a failed fallback scan", TRUE, {{12}})
            })
            RETURN

        [Fact];
        PUBLIC METHOD IndexJoinRecordLimit() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), FALSE)
                // Keys 1 and 2 exactly fill the cache. Key 4 is too large on its own.
                FOR VAR n := 1 TO 4094 + 4097
                    DbAppend()
                    FieldPut(1, IIF(n <= 4094, 2, 4))
                NEXT
                INDEX ON id TAG byid
                driver:SeekKeys := List<INT>{}
                CREATE CURSOR feed (id I)
                FOREACH VAR key IN <INT>{1,2,1,3,1,3,4,4,1,3}
                    INSERT INTO feed VALUES (key)
                NEXT
                SELECT COUNT(*) AS matches FROM feed j JOIN faultrows f ON j.id=f.id INTO CURSOR joined
                Check.Equal(4 + 4095 + 3 + 2 * 4097, (INT)FieldGet(1))
                Check.Equal("1,2,3,1,4,4", String.Join(",", driver:SeekKeys))
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IndexJoinKeyLimit(shared AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd), shared)
                FOR VAR n := 4 TO 70
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                INDEX ON id TAG byid
                driver:SeekKeys := List<INT>{}
                CREATE CURSOR feed (id I)
                FOR VAR n := 1 TO 64
                    INSERT INTO feed VALUES (n)
                NEXT
                // Hitting key 1 does not refresh its FIFO position. Key 65 evicts it.
                FOREACH VAR key IN <INT>{1,65,1,65,65,64}
                    INSERT INTO feed VALUES (key)
                NEXT
                LOCAL execute := { =>
                    SELECT COUNT(*) AS matches FROM feed j JOIN faultrows f ON j.id=f.id INTO CURSOR joined
                } AS Action
                execute()
                Check.Equal(70, (INT)FieldGet(1))
                Check.Equal(IIF(shared, 70, 66), driver:SeekKeys:Count)
                USE IN joined

                // A new execution must probe again and propagate the failure.
                driver:Fault := "seek"
                Check.ThrowsAny<RddError>(execute)
                Check.Equal(1, driver:Hits)
                Check.False(Used("joined"))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD ConcurrentReadErrors() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                VAR unrelated := RddError{"Other session"}
                LOCAL interfere AS Action
                interfere := { =>
                    VAR worker := System.Threading.Tasks.Task.Run({ =>
                        RuntimeState.LastRddError := unrelated
                        RETURN TRUE
                    })
                    Check.True(worker:Result)
                }
                driver:OnSkip := interfere
                SELECT id FROM faultrows INTO CURSOR goodresult
                Check.Equal(3, (INT)RecCount())
                driver:OnSkip := interfere
                driver:Fault := "skip"
                VAR failure := Check.ThrowsAny<RddError>({ =>
                    SELECT id FROM faultrows INTO CURSOR failedresult
                })
                Check.NotSame(unrelated, failure)
                Check.Contains("Skip", failure:Message)
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD CombinedFailure() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                DbGoTo(0)
                driver:Fault := "bottom"
                driver:OnSkip := { =>
                    THROW IOException{"Scan failed"}
                }
                VAR failure := Check.ThrowsAny<AggregateException>({ =>
                    SELECT id FROM faultrows INTO CURSOR failedresult
                })
                Check.IsType<IOException>(failure:InnerExceptions[0])
                Check.IsType<RddError>(failure:InnerExceptions[1])
                Check.False(Used("failedresult"))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RestoreFailure() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := (ReadFaultRdd)Prepare(TYPEOF(ReadFaultRdd))
                DbGoTo(0)
                driver:Fault := "bottom"
                Check.ThrowsAny<Error>({ =>
                    SELECT id FROM faultrows INTO CURSOR failedresult
                })
                Check.Equal(1, driver:Hits)
                Check.False(Used("failedresult"))
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DeniedCount(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR driver := Prepare(TYPEOF(DBFVFP))
                USING VAR probe := FileStream{(STRING)DbInfo(DBI_FULLPATH), FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                LOCAL offset := 281474976710656L AS INT64
                probe:Lock(offset, 1)
                TRY
                    Check.Equal(0u, driver:RecCount)
                    Check.IsType<RddError>(RuntimeState.LastRddError)
                    _TALLY := 77
                    VAR failure := Check.ThrowsAny<Error>({ =>
                        UPDATE faultrows SET qty = 99
                    })
                    Check.Equal((DWORD)Gencode.EG_LOCK_ERROR, failure:GenCode)
                    Check.Equal(77, (INT)_TALLY)
                FINALLY
                    probe:Unlock(offset, 1)
                END TRY
                UPDATE faultrows SET qty = 99
                Check.Equal(3, (INT)_TALLY)
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
