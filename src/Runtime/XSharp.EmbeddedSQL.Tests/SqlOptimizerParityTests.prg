USING System
USING XSharp.TestSupport
USING XSharp.Parsers
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlOptimizerParityTests
        PRIVATE STATIC METHOD VerifyRows(sql AS STRING, expected AS INT) AS VOID
            __SqlSelect(sql + " INTO CURSOR op_out")
            VerifyTable((DWORD)expected, sql, TRUE)
            RETURN

        PRIVATE STATIC METHOD WithOptimizer(disabled AS LOGIC, optimize AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR saved := RuntimeState.Optimize
                TRY
                    SET DELETED OFF
                    RuntimeState.Optimize := optimize
                    work()
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD TemporarySources() AS VOID
            CREATE CURSOR ti_left (Id I, Hi I, Code C(4), Stamp D, Opt I NULL)
            CREATE CURSOR ti_right (Id I, Seq I, Code C(4), Stamp D, Opt I NULL)
            FOR VAR i := 1 TO 64
                VAR code := i:ToString("D4")
                VAR stamp := {^2025-01-01} + i
                INSERT INTO ti_left VALUES (i, i + 1, code, stamp, IIF(i == 1, NULL, i))
                INSERT INTO ti_right VALUES (i, i, code, stamp, IIF(i == 1, NULL, i))
                INSERT INTO ti_right VALUES (i, i + 64, code, stamp, IIF(i == 1, NULL, i))
            NEXT
            RETURN

        PRIVATE STATIC METHOD VerifyTemporary(sql AS STRING, expected AS INT, builds := TRUE AS LOGIC) AS VOID
            VAR before := SqlOptimizationCount("TemporaryIndexBuilds")
            __SqlSelect("SELECT COUNT(*) " + sql + " INTO CURSOR ti_out")
            Check.Equal(expected, (INT)FieldGet(1))
            USE IN ti_out
            Check.True(builds == (SqlOptimizationCount("TemporaryIndexBuilds") > before), sql)
            RETURN

        [Theory, InlineData(FALSE, TRUE, TRUE), InlineData(FALSE, TRUE, FALSE), ;
            InlineData(TRUE, TRUE, TRUE), InlineData(FALSE, FALSE, TRUE)];
        PUBLIC METHOD TemporaryIndexes(disabled AS LOGIC, optimize AS LOGIC, enabled AS LOGIC) AS VOID
            WithOptimizer(disabled, optimize, { =>
                VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
                TRY
                    TemporarySources()
                    RuntimeState.SqlOptimizeTemporaryIndexes := enabled
                    VAR build := enabled .AND. optimize .AND. !disabled
                    VAR join := "FROM ti_left a JOIN ti_right b ON "
                    VerifyTemporary(join + "a.Id <= b.Id AND b.Id < a.Hi", 128, build)
                    VerifyTemporary(join + "b.Id > a.Id AND a.Hi >= b.Id", 126, build)
                    VerifyTemporary(join + "b.Id > a.Hi AND b.Id < a.Id", 0, build)
                    VerifyTemporary(join + "a.Opt <= b.Opt AND b.Opt <= a.Opt", 126, build)
                    VerifyTemporary(join + "a.Stamp <= b.Stamp AND b.Stamp <= a.Stamp", 128, build)
                    VerifyTemporary(join + "a.Code <= b.Code AND b.Code <= a.Code", 128, build)
                    VerifyTemporary(join + "a.Id = b.Id", 128, FALSE)
                    VerifyTemporary("FROM ti_left a JOIN (SELECT Id FROM ti_right) b ON b.Id >= a.Id AND b.Id < a.Hi", 128, build)
                    VerifyTemporary("FROM ti_left a LEFT JOIN ti_right b ON b.Id > a.Id AND b.Id <= a.Hi", 127, build)
                    VerifyTemporary("FROM ti_left a, ti_right b WHERE b.Id >= a.Id AND b.Id < a.Hi", 128, build)
                FINALLY
                    RuntimeState.SqlOptimizeTemporaryIndexes := saved
                END TRY
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TemporaryIndexFilteredRecords(enabled AS LOGIC) AS VOID
            WithOptimizer(FALSE, TRUE, { =>
                VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
                TRY
                    TemporarySources()
                    RuntimeState.SqlOptimizeTemporaryIndexes := enabled
                    INDEX ON Seq TAG byseq
                    OrdSetFocus(0)
                    DbGoTo(77)
                    // The surviving input slots map to even physical records.
                    VAR before := SqlOptimizationCount("TemporaryIndexBuilds")
                    __SqlSelect("SELECT a.Id, b.Seq FROM ti_left a JOIN ti_right b " + ;
                        "ON b.Id >= a.Id AND b.Id < a.Hi WHERE b.Seq > 64 ORDER BY a.Id INTO CURSOR ti_out")
                    Check.Equal(enabled, SqlOptimizationCount("TemporaryIndexBuilds") > before)
                    Check.Equal(64, (INT)_TALLY)
                    FOR VAR i := 1 TO 64
                        DbGoTo(i)
                        Check.Equal(i, (INT)FieldGet(1))
                        Check.Equal(i + 64, (INT)FieldGet(2))
                    NEXT
                    DbSelectArea("ti_right")
                    Check.Equal(77, (INT)RecNo())
                    Check.Equal(0, (INT)OrdNumber())
                FINALLY
                    RuntimeState.SqlOptimizeTemporaryIndexes := saved
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD OrdinaryHashJoinBuckets() AS VOID
            WithOptimizer(FALSE, TRUE, { =>
                TemporarySources()
                INSERT INTO ti_left (Id) VALUES (99)
                INSERT INTO ti_left (Id) VALUES (1)
                INSERT INTO ti_right (Id, Seq) VALUES (99, 900)
                VAR hashes := SqlOptimizationCount("HashJoins")
                VAR counts := SqlOptimizationCount("JoinCountPlans")
                __SqlSelect("SELECT a.Id, b.Seq FROM ti_left a JOIN ti_right b ON a.Id = b.Id INTO CURSOR hj_out")
                Check.True(SqlOptimizationCount("HashJoins") > hashes)
                Check.Equal(counts, SqlOptimizationCount("JoinCountPlans"))
                Check.Equal(131, (INT)RecCount())
                FOR VAR i := 1 TO 131
                    VAR id := IIF(i <= 128, ((i - 1) >> 1) + 1, IIF(i == 129, 99, 1))
                    Check.Equal(id, (INT)FieldGet(1))
                    Check.Equal(IIF(i == 129, 900, id + IIF((i <= 128 .AND. i % 2 == 0) .OR. i == 131, 64, 0)), (INT)FieldGet(2))
                    DbSkip()
                NEXT
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryIndexDefaults() AS VOID
            WithOptimizer(FALSE, TRUE, { =>
                TemporarySources()
                CREATE TABLE ti_table FREE (Id I)
                INSERT INTO ti_table SELECT Id FROM ti_right
                VAR range := " b ON b.Id >= a.Id AND b.Id < a.Hi"
                VAR written := SqlOptimizationBytes("TemporaryBytesWritten")
                VerifyTemporary("FROM ti_left a JOIN ti_table" + range, 128)
                VerifyTemporary("FROM ti_left a JOIN (SELECT Id FROM ti_table)" + range, 128)
                Check.Equal(written, SqlOptimizationBytes("TemporaryBytesWritten"))
                Check.False(System.IO.File.Exists("ti_table.cdx"))
            })
            RETURN

        PRIVATE STATIC METHOD WithDiskIndexes(work AS Action) AS VOID
            WithOptimizer(FALSE, TRUE, { =>
                VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
                VAR disk := RuntimeState.SqlOptimizeTemporaryDiskIndexes
                VAR memoryLimit := RuntimeState.SqlTemporaryIndexMemoryLimit
                VAR diskLimit := RuntimeState.SqlTemporaryIndexDiskLimit
                VAR delta := RuntimeState.FloatDelta
                TRY
                    RuntimeState.SqlTemporaryIndexMemoryLimit := 65536
                    RuntimeState.SqlTemporaryIndexDiskLimit := 1024 * 1024
                    RuntimeState.FloatDelta := 0
                    TemporarySources()
                    CREATE CURSOR ti_large (Id I, Seq I, Code C(64), Stamp D, Opt I NULL, Num N(8,2), Amt Y, Moment T, Flag L)
                    FOR VAR i := 1 TO 2048
                        VAR id := (2048 - i) % 64 + 1
                        VAR code := id:ToString("D4")
                        VAR stamp := {^2025-01-01} + id
                        VAR moment := DToT(stamp)
                        INSERT INTO ti_large VALUES (id, i, code, stamp, IIF(id == 1, NULL, id), id, id, moment, id <= 32)
                    NEXT
                    work()
                FINALLY
                    RuntimeState.FloatDelta := delta
                    RuntimeState.SqlTemporaryIndexDiskLimit := diskLimit
                    RuntimeState.SqlTemporaryIndexMemoryLimit := memoryLimit
                    RuntimeState.SqlOptimizeTemporaryDiskIndexes := disk
                    RuntimeState.SqlOptimizeTemporaryIndexes := saved
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryGroupStorageParity() AS VOID
            WithDiskIndexes({ =>
                FOREACH VAR budget IN <INT>{0, 1048576, 2048}
                    RuntimeState.SqlOptimizeTemporaryDiskIndexes := budget != 0
                    RuntimeState.SqlTemporaryIndexMemoryLimit := Math.Max(2048, budget)
                    VAR before := SqlOptimizationCount("HashRowSpills")
                    __SqlSelect("SELECT Id, COUNT(*) AS hits, SUM(Seq) AS total, COUNT(Opt) AS opts " + ;
                        "FROM ti_large GROUP BY Id ORDER BY Id DESC INTO CURSOR ti_groups")
                    Check.Equal(64, (INT)RecCount())
                    Check.Equal(budget == 2048, SqlOptimizationCount("HashRowSpills") > before)
                    FOR VAR id := 64 DOWNTO 1
                        Check.Equal(id, (INT)FieldGet(1))
                        Check.Equal(32, (INT)FieldGet(2))
                        Check.Equal(32 * (1057 - id), (INT)FieldGet(3))
                        Check.Equal(IIF(id == 1, 0, 32), (INT)FieldGet(4))
                        DbSkip()
                    NEXT
                    USE IN ti_groups
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE, 1048576), InlineData(TRUE, 1048576), InlineData(TRUE, 24576), InlineData(TRUE, 1)];
        PUBLIC METHOD HashSpillJoins(disk AS LOGIC, budget AS INT) AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlOptimizeTemporaryIndexes := FALSE
                RuntimeState.SqlOptimizeTemporaryDiskIndexes := disk
                RuntimeState.SqlTemporaryIndexMemoryLimit := budget
                VAR before := SqlOptimizationCount("HashPartitionSpills")
                VAR join := "FROM ti_left a JOIN ti_large b ON a.Id = b.Id"
                __SqlSelect("SELECT a.Id, b.Seq " + join + " INTO CURSOR hs_out")
                Check.Equal(2048, (INT)RecCount())
                VAR spilled := SqlOptimizationCount("HashPartitionSpills") - before
                IF budget == 1
                    Check.Equal(8, spilled)
                ELSEIF budget == 24576
                    Check.InRange(spilled, 1, 7)
                ELSE
                    Check.Equal(0, spilled)
                ENDIF
                FOR VAR id := 1 TO 64
                    FOR VAR i := 1 TO 32
                        Check.Equal(id, (INT)FieldGet(1))
                        Check.Equal(64 * i - id + 1, (INT)FieldGet(2))
                        DbSkip()
                    NEXT
                NEXT
                USE IN hs_out
                VerifyTemporary(join, 2048, FALSE)
                VerifyTemporary(join + " AND a.Opt = b.Opt", 2016, FALSE)
                VerifyTemporary("FROM ti_left a FULL JOIN ti_large b ON a.Opt = b.Opt", 2049, FALSE)
                VerifyTemporary("FROM ti_left a JOIN (SELECT Seq, Id FROM ti_large) b ON a.Id = b.Id", 2048, FALSE)
                VerifyTemporary("FROM ti_left a JOIN ti_large b ON a.Id = b.Seq", 64, FALSE)
                VerifyTemporary("FROM ti_left a JOIN ti_large b ON a.Stamp = b.Stamp", 2048, FALSE)
                VAR rows := SqlOptimizationCount("HashRowSpills")
                VerifyTemporary("FROM ti_left a JOIN (ti_right b JOIN ti_large c ON b.Id = c.Id) ON a.Id = b.Id", 4096, FALSE)
                Check.Equal(budget < 1048576, SqlOptimizationCount("HashRowSpills") > rows)
            })
            RETURN

        [Fact];
        PUBLIC METHOD HashSpillLimits() AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlOptimizeTemporaryIndexes := FALSE
                VAR join := "FROM ti_left a JOIN ti_large b ON a.Id = b.Seq"
                RuntimeState.SqlTemporaryIndexMemoryLimit := 1024
                RuntimeState.SqlOptimizeTemporaryDiskIndexes := FALSE
                VAR before := SqlOptimizationCount("HashPartitionSpills")
                VerifyTemporary(join, 64, FALSE)
                RuntimeState.SqlOptimizeTemporaryDiskIndexes := TRUE
                RuntimeState.SqlTemporaryIndexDiskLimit := 100
                VAR fallback := SqlOptimizationCount("HashFallbacks")
                VerifyTemporary(join, 64, FALSE)
                Check.True(SqlOptimizationCount("HashFallbacks") > fallback)
                Check.Equal(before, SqlOptimizationCount("HashPartitionSpills"))
                RuntimeState.SqlTemporaryIndexDiskLimit := 0
                VerifyRows("SELECT DISTINCT Seq FROM ti_large", 2048)
                RuntimeState.SqlTemporaryIndexDiskLimit := 1024 * 1024
                RuntimeState.SqlTemporaryIndexMemoryLimit := 0
                VerifyTemporary(join, 64, FALSE)
                RuntimeState.SqlTemporaryIndexMemoryLimit := 1024
                RuntimeState.Optimize := FALSE
                VerifyRows("SELECT DISTINCT Seq FROM ti_large", 2048)
                Check.Equal(before, SqlOptimizationCount("HashPartitionSpills"))
            })
            RETURN

        [Fact];
        PUBLIC METHOD HashSpillMembership() AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlOptimizeTemporaryIndexes := FALSE
                RuntimeState.SqlTemporaryIndexMemoryLimit := 2048
                VAR before := SqlOptimizationCount("HashPartitionSpills")
                VAR rows := SqlOptimizationCount("HashRowSpills")
                VAR source := "FROM ti_left a WHERE "
                VerifyTemporary(source + "a.Id IN (SELECT b.Seq FROM ti_large b)", 64, FALSE)
                Check.True(SqlOptimizationCount("HashPartitionSpills") > before)
                Check.True(SqlOptimizationCount("HashRowSpills") > rows)
                VerifyTemporary(source + "a.Id NOT IN (SELECT b.Opt FROM ti_large b)", 0, FALSE)
                VerifyTemporary(source + "a.Id IN (SELECT DISTINCT b.Opt FROM ti_large b)", 63, FALSE)
                VAR inner := " FROM ti_large b WHERE b.Id = a.Id)"
                VerifyTemporary(source + "a.Id IN (SELECT b.Seq" + inner, 0, FALSE)
                VerifyTemporary(source + "a.Id NOT IN (SELECT b.Seq" + inner, 64, FALSE)
                VerifyTemporary(source + "a.Id = ANY (SELECT b.Seq" + inner, 0, FALSE)
                VerifyTemporary(source + "a.Id < ANY (SELECT b.Seq" + inner, 64, FALSE)
                VerifyTemporary(source + "EXISTS (SELECT *" + inner, 64, FALSE)
                VerifyTemporary(source + "(SELECT COUNT(*)" + inner + " = 32", 64, FALSE)
                VerifyTemporary(source + "(SELECT MIN(b.Seq)" + inner + " = 65 - a.Id", 64, FALSE)
                VerifyTemporary(source + "(SELECT b.Id FROM ti_large b WHERE b.Seq = a.Id) = 65 - a.Id", 64, FALSE)
                VerifyTemporary(source + "a.Id IN (SELECT b.Id FROM ti_large b WHERE b.Id = a.Id UNION ALL SELECT Id FROM ti_right)", 64, FALSE)
            })
            RETURN

        [Fact];
        PUBLIC METHOD HashSpillDistinctUnion() AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlOptimizeTemporaryIndexes := FALSE
                RuntimeState.SqlTemporaryIndexMemoryLimit := 4096
                VAR before := SqlOptimizationCount("HashPartitionSpills")
                VerifyRows("SELECT DISTINCT Opt FROM ti_large", 64)
                Check.Equal(before, SqlOptimizationCount("HashPartitionSpills"))
                RuntimeState.SqlTemporaryIndexMemoryLimit := 2048
                VerifyRows("SELECT DISTINCT Opt FROM ti_large", 64)
                Check.True(SqlOptimizationCount("HashPartitionSpills") > before)
                RuntimeState.SqlTemporaryIndexMemoryLimit := 4096
                VAR rows := SqlOptimizationCount("HashRowSpills")
                __SqlSelect("SELECT DISTINCT Code, Id, Opt FROM ti_large ORDER BY Id DESC INTO CURSOR hs_dist")
                Check.True(SqlOptimizationCount("HashRowSpills") > rows)
                Check.Equal(64, (INT)RecCount())
                FOR VAR i := 64 DOWNTO 1
                    Check.Equal(i, (INT)FieldGet(2))
                    Check.Equal(i:ToString("D4"), ((STRING)FieldGet(1)):TrimEnd())
                    DbSkip()
                NEXT
                USE IN hs_dist
                VAR branch := "SELECT Id, Code FROM ti_large"
                VerifyRows(branch + " UNION ALL " + branch + " UNION SELECT Id, Code FROM ti_left", 64)
                VerifyRows(branch + " UNION SELECT Id, Code FROM ti_left UNION ALL " + branch, 2112)
                __SqlSelect("SELECT Id, Code FROM ti_left UNION " + branch + " ORDER BY 1 DESC INTO CURSOR hs_union")
                Check.Equal(64, (INT)RecCount())
                Check.Equal(64, (INT)FieldGet(1))
                DbGoBottom()
                Check.Equal(1, (INT)FieldGet(1))
                USE IN hs_union
                VerifyRows("SELECT Id FROM ti_large UNION SELECT Num FROM ti_large", 64)
                VerifyRows("SELECT DISTINCT TOP 5 Id FROM ti_large ORDER BY Id", 5)
                // Every distinct pair ties. Retain the first occurrence in input order across spills.
                rows := SqlOptimizationCount("HashRowSpills")
                __SqlSelect("SELECT DISTINCT TOP 2 Id, Code FROM ti_large ORDER BY Id - Id INTO CURSOR hs_ties")
                Check.True(SqlOptimizationCount("HashRowSpills") > rows)
                Check.Equal(64, (INT)RecCount())
                FOR VAR i := 64 DOWNTO 1
                    Check.Equal(i, (INT)FieldGet(1))
                    Check.Equal(i:ToString("D4"), ((STRING)FieldGet(2)):TrimEnd())
                    DbSkip()
                NEXT
                USE IN hs_ties
            })
            RETURN

        [Theory, InlineData(1048576), InlineData(4096)];
        PUBLIC METHOD TemporaryGroupedIntegerPromotion(budget AS INT) AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlTemporaryIndexMemoryLimit := budget
                VAR before := SqlOptimizationCount("HashPartitionSpills")
                __SqlSelect("SELECT Id, COUNT(DISTINCT -Seq) AS hits, COUNT(DISTINCT Seq - Seq) AS zeros, " + ;
                    "COUNT(DISTINCT IIF(Seq > 1024, Num, Id)) AS mixed FROM ti_large GROUP BY Id INTO CURSOR hs_counts")
                Check.Equal(64, (INT)_TALLY)
                Check.Equal(budget == 4096, SqlOptimizationCount("HashPartitionSpills") > before)
                FOR VAR i := 1 TO 64
                    Check.Equal(32, (INT)FieldGet(2))
                    Check.Equal(1, (INT)FieldGet(3))
                    Check.Equal(1, (INT)FieldGet(4))
                    DbSkip()
                NEXT
            })
            RETURN

        [Fact];
        PUBLIC METHOD HashSpillGroups() AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlOptimizeTemporaryIndexes := FALSE
                RuntimeState.SqlTemporaryIndexMemoryLimit := 4096
                VAR before := SqlOptimizationCount("HashPartitionSpills")
                VAR rows := SqlOptimizationCount("HashRowSpills")
                VAR sql := "SELECT Id, COUNT(*) AS hits, COUNT(DISTINCT Opt) AS opts, COUNT(DISTINCT Seq) AS seqs, " + ;
                    "SUM(Amt) AS money, AVG(Num) AS mean, MIN(Seq) AS lo, MAX(Seq) AS hi FROM ti_large GROUP BY Id " + ;
                    "HAVING COUNT(*) > 31 ORDER BY Id"
                __SqlSelect(sql + " INTO CURSOR hs_group")
                Check.True(SqlOptimizationCount("HashPartitionSpills") > before)
                Check.True(SqlOptimizationCount("HashRowSpills") > rows)
                Check.Equal(64, (INT)RecCount())
                FOR VAR i := 1 TO 64
                    Check.Equal(i, (INT)FieldGet(1))
                    Check.Equal(32, (INT)FieldGet(2))
                    Check.Equal(IIF(i == 1, 0, 1), (INT)FieldGet(3))
                    Check.Equal(32, (INT)FieldGet(4))
                    Check.Equal(32 * i, (INT)FieldGet(5))
                    Check.Equal(i, (INT)FieldGet(6))
                    Check.Equal(65 - i, (INT)FieldGet(7))
                    Check.Equal(2049 - i, (INT)FieldGet(8))
                    DbSkip()
                NEXT
                USE IN hs_group
                VerifyRows("SELECT Code, COUNT(*) AS hits FROM ti_large GROUP BY Code", 64)
                VerifyRows("SELECT Seq, COUNT(*) AS hits FROM ti_large GROUP BY Seq", 2048)
                VerifyRows("SELECT DISTINCT COUNT(*) AS hits FROM ti_large GROUP BY Id", 1)
                VerifyTemporary("FROM ti_left a WHERE (SELECT SUM(DISTINCT b.Seq) FROM ti_large b " + ;
                    "WHERE b.Id = a.Id) = 32 * (1057 - a.Id)", 64, FALSE)
                VerifyTemporary("FROM ti_left a WHERE (SELECT COUNT(DISTINCT b.Opt) FROM ti_large b " + ;
                    "WHERE b.Id = a.Id) = 1", 63, FALSE)
            })
            RETURN

        [Fact];
        PUBLIC METHOD HashSpillDml() AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlOptimizeTemporaryIndexes := FALSE
                RuntimeState.SqlTemporaryIndexMemoryLimit := 1024
                DbSelectArea("ti_large")
                DbGoTo(77)
                DbSelectArea("ti_left")
                VAR before := SqlOptimizationCount("HashPartitionSpills")
                VAR compact := SqlOptimizationCount("FirstDmlHashes")
                __SqlUpdate("UPDATE ti_left SET Hi = b.Seq FROM ti_large b WHERE b.Id = ti_left.Id")
                Check.Equal(64, (INT)_TALLY)
                Check.Equal(compact + 1, SqlOptimizationCount("FirstDmlHashes"))
                Check.True(SqlOptimizationCount("HashPartitionSpills") > before)
                FOR VAR i := 1 TO 64
                    DbGoTo(i)
                    Check.Equal(65 - i, (INT)FieldGet(2))
                NEXT
                __SqlUpdate("UPDATE ti_left SET Hi = b.Seq FROM ti_large b WHERE b.Id = ti_left.Id AND b.Seq > 64")
                Check.Equal(64, (INT)_TALLY)
                Check.Equal(compact + 1, SqlOptimizationCount("FirstDmlHashes"))
                DbGoTo(10)
                Check.Equal(119, (INT)FieldGet(2))
                VAR rows := SqlOptimizationCount("HashRowSpills")
                __SqlUpdate("UPDATE a SET Hi = b.Seq FROM ti_left a JOIN ti_large b ON b.Id = a.Id WHERE b.Seq > 64")
                Check.Equal(64, (INT)_TALLY)
                Check.True(SqlOptimizationCount("HashRowSpills") > rows)
                FOR VAR i := 1 TO 64
                    DbGoTo(i)
                    Check.Equal(129 - i, (INT)FieldGet(2))
                NEXT
                __SqlUpdate("UPDATE ti_left SET Hi = b.Seq FROM ti_large b JOIN ti_right c ON b.Id = c.Id WHERE b.Id = ti_left.Id")
                Check.Equal(64, (INT)_TALLY)
                DbGoTo(10)
                Check.Equal(55, (INT)FieldGet(2))
                __SqlUpdate("UPDATE ti_left SET Hi = (SELECT MAX(b.Seq) FROM ti_large b WHERE b.Id = ti_left.Id)")
                Check.Equal(64, (INT)_TALLY)
                DbGoTo(10)
                Check.Equal(2039, (INT)FieldGet(2))
                __SqlDelete("DELETE ti_left FROM ti_large b WHERE b.Id = ti_left.Id AND b.Id <= 32")
                Check.Equal(compact + 1, SqlOptimizationCount("FirstDmlHashes"))
                Check.Equal(32, (INT)_TALLY)
                FOR VAR i := 1 TO 64
                    DbGoTo(i)
                    Check.Equal(i <= 32, Deleted())
                NEXT
                __SqlDelete("DELETE ti_left FROM ti_large b WHERE b.Id = ti_left.Id")
                Check.Equal(64, (INT)_TALLY)
                Check.Equal(compact + 2, SqlOptimizationCount("FirstDmlHashes"))
                DbSelectArea("ti_large")
                Check.Equal(77, (INT)RecNo())
                Check.Equal(0, (INT)IndexOrd())
            })
            RETURN

        [Fact];
        PUBLIC METHOD HashSpillFaults() AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlOptimizeTemporaryIndexes := FALSE
                RuntimeState.SqlTemporaryIndexMemoryLimit := 2048
                VAR assembly := System.Reflection.Assembly.Load("XSharp.Data")
                VAR flags := System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.NonPublic
                VAR hook := assembly:GetType("XSharp.Data.Sql.SqlTemporaryStorage", TRUE):GetField("Fault", flags)
                VAR join := "FROM ti_left a JOIN ti_large b ON b.Seq = a.Id"
                TRY
                    FOREACH VAR stage IN <STRING>{"create", "hash-write", "hash-read"}
                        LOCAL fault := { operation =>
                            IF operation == stage
                                THROW System.IO.IOException{"scratch " + stage}
                            ENDIF
                        } AS Action<STRING>
                        hook:SetValue(NULL, fault)
                        VAR before := SqlOptimizationCount("HashFallbacks")
                        VerifyTemporary(join, 64, FALSE)
                        Check.True(SqlOptimizationCount("HashFallbacks") > before)
                        VerifyRows("SELECT DISTINCT Seq FROM ti_large", 2048)
                        hook:SetValue(NULL, NULL)
                    NEXT
                    VAR reads := 0
                    LOCAL late := { operation =>
                        IF operation == "hash-read"
                            reads++
                            IF reads == 100
                                THROW System.IO.IOException{"late state read"}
                            ENDIF
                        ENDIF
                    } AS Action<STRING>
                    hook:SetValue(NULL, late)
                    VAR failure := Check.ThrowsAny<Exception>({ => __SqlSelect("SELECT DISTINCT Seq FROM ti_large INTO CURSOR hs_fail") })
                    Check.Contains("late state read", failure:ToString())
                    hook:SetValue(NULL, NULL)
                    VerifyRows("SELECT DISTINCT Seq FROM ti_large", 2048)
                    VAR probes := 0
                    LOCAL afterWrite := { operation =>
                        IF operation == "hash-probe"
                            probes++
                            IF probes == 5
                                THROW System.IO.IOException{"late DML probe"}
                            ENDIF
                        ENDIF
                    } AS Action<STRING>
                    DbSelectArea("ti_left")
                    hook:SetValue(NULL, afterWrite)
                    VAR command := "UPDATE ti_left SET Hi = ti_left.Hi + 1 FROM ti_large b WHERE b.Id = ti_left.Id"
                    Check.ThrowsAny<System.IO.IOException>({ => __SqlUpdate(command) })
                    hook:SetValue(NULL, NULL)
                    DbSelectArea("ti_left")
                    DbGoTop()
                    Check.Equal(3, (INT)FieldGet(2))
                    DbGoBottom()
                    Check.Equal(65, (INT)FieldGet(2))
                FINALLY
                    hook:SetValue(NULL, NULL)
                END TRY
            })
            RETURN

        [Theory, InlineData(1024), InlineData(8192)];
        PUBLIC METHOD HashSpillSkew(budget AS INT) AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlTemporaryIndexMemoryLimit := budget
                CREATE CURSOR hs_skew (Id I, KeyId I)
                FOR VAR i := 1 TO 256
                    INSERT INTO hs_skew VALUES (1, i * 2048)
                    INSERT INTO hs_skew VALUES (1, i * 2048)
                NEXT
                VAR before := SqlOptimizationCount("HashPartitionSpills")
                VerifyRows("SELECT DISTINCT KeyId FROM hs_skew", 256)
                Check.True(SqlOptimizationCount("HashPartitionSpills") > before)
                VerifyRows("SELECT b.KeyId FROM ti_left a JOIN hs_skew b ON a.Id = b.Id", 512)
                VerifyRows("SELECT a.KeyId FROM hs_skew a JOIN hs_skew b ON a.KeyId = b.KeyId", 1024)
                VerifyRows("SELECT DISTINCT Stamp, Moment, Amt, Num, Flag FROM ti_large", 64)
                VerifyRows("SELECT Id FROM ti_left WHERE Id IN (1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20)", 20)
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryDiskIndexRuns() AS VOID
            WithDiskIndexes({ =>
                VAR join := "FROM ti_left a JOIN ti_large b ON "
                VAR before := SqlOptimizationCount("TemporaryDiskBuilds")
                VAR merges := SqlOptimizationCount("TemporaryMerges")
                FOREACH VAR col IN <STRING>{"Id", "Num", "Amt"}
                    VerifyTemporary(join + "a.Id <= b." + col + " AND b." + col + " < a.Hi", 2048)
                NEXT
                VerifyTemporary(join + "a.Stamp <= b.Stamp AND b.Stamp <= a.Stamp", 2048)
                VerifyTemporary(join + "a.Stamp <= b.Moment AND b.Moment <= a.Stamp", 2048)
                VerifyTemporary(join + "a.Opt <= b.Opt AND b.Opt <= a.Opt", 2016)
                VerifyTemporary(join + "a.Code <= b.Code AND b.Code <= a.Code", 2048)
                Check.Equal(before + 7, SqlOptimizationCount("TemporaryDiskBuilds"))
                Check.True(SqlOptimizationCount("TemporaryMerges") > merges + 7)
                // Spill on actual string width even though the row count fits in memory.
                RuntimeState.SqlTemporaryIndexMemoryLimit := 196608
                VerifyTemporary(join + "a.Code <= b.Code AND b.Code <= a.Code", 2048)
                Check.Equal(before + 8, SqlOptimizationCount("TemporaryDiskBuilds"))
                VerifyTemporary(join + "a.Id <= b.Id AND b.Id < a.Hi", 2048)
                Check.Equal(before + 8, SqlOptimizationCount("TemporaryDiskBuilds"))
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryDiskIndexLimits() AS VOID
            WithDiskIndexes({ =>
                VAR join := "FROM ti_left a JOIN ti_large b ON a.Id <= b.Id AND b.Id < a.Hi"
                VAR before := SqlOptimizationCount("TemporaryDiskBuilds")
                RuntimeState.SqlOptimizeTemporaryDiskIndexes := FALSE
                VerifyTemporary(join, 2048, FALSE)
                RuntimeState.SqlOptimizeTemporaryDiskIndexes := TRUE
                RuntimeState.SqlOptimizeTemporaryIndexes := FALSE
                VerifyTemporary(join, 2048, FALSE)
                RuntimeState.SqlOptimizeTemporaryIndexes := TRUE
                RuntimeState.SqlTemporaryIndexDiskLimit := 0
                VerifyTemporary(join, 2048, FALSE)
                // A run fits, but its merge output cannot coexist with all inputs.
                RuntimeState.SqlTemporaryIndexDiskLimit := 2048 * 9
                VerifyTemporary(join, 2048, FALSE)
                Check.Equal(before, SqlOptimizationCount("TemporaryDiskBuilds"))
                RuntimeState.SqlTemporaryIndexDiskLimit := 2048 * 18
                VerifyTemporary(join, 2048)
                Check.Equal(before + 1, SqlOptimizationCount("TemporaryDiskBuilds"))
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryIndexBroadTupleProbe() AS VOID
            WithDiskIndexes({ =>
                // Spill the grouped right input. Its first tuple is at offset zero.
                RuntimeState.SqlTemporaryIndexMemoryLimit := 98304
                UPDATE ti_left SET Hi = 65 WHERE Id = 1
                UPDATE ti_left SET Hi = 2 WHERE Id = 2
                VAR before := SqlOptimizationCount("TemporaryBroadProbes")
                VerifyTemporary("FROM ti_left a JOIN (ti_large b JOIN ti_right c ON b.Id = c.Id AND c.Seq <= 64) " + ;
                    "ON b.Id >= a.Id AND b.Id < a.Hi", 4032)
                Check.True(SqlOptimizationCount("TemporaryBroadProbes") > before)
            })
            RETURN

        [Theory, InlineData(65536), InlineData(106496)];
        PUBLIC METHOD CandidateProbeTransitions(budget AS INT) AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlTemporaryIndexMemoryLimit := budget
                // Alternate a broad span, no matches and narrow duplicate runs on one lookup.
                UPDATE ti_left SET Hi = 65 WHERE Id = 1
                UPDATE ti_left SET Hi = 2 WHERE Id = 2
                VAR broad := SqlOptimizationCount("TemporaryBroadProbes")
                VAR span := "b.Id >= a.Id AND b.Id < a.Hi"
                VerifyTemporary("FROM ti_left a JOIN ti_large b ON " + span, 4032)
                Check.True(SqlOptimizationCount("TemporaryBroadProbes") > broad)
                VerifyTemporary("FROM ti_left a LEFT JOIN ti_large b ON " + span, 4033)
                VerifyTemporary("FROM ti_left a WHERE NOT EXISTS (SELECT * FROM ti_large b WHERE " + span + ")", 1)
                VerifyTemporary("FROM ti_left a WHERE (SELECT COUNT(*) FROM ti_large b WHERE " + span + ") = 32", 62)
                DbSelectArea("ti_left")
                broad := SqlOptimizationCount("TemporaryBroadProbes")
                UPDATE ti_left SET Hi = b.Seq FROM ti_large b WHERE b.Id >= ti_left.Id AND b.Id < ti_left.Hi
                Check.Equal(63, (INT)_TALLY)
                Check.True(SqlOptimizationCount("TemporaryBroadProbes") > broad)
                FOR VAR i := 1 TO 64
                    DbGoTo(i)
                    Check.Equal(IIF(i <= 2, i, 65 - i), (INT)FieldGet(2))
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CandidateDuplicateOrder(indexed AS LOGIC) AS VOID
            WithOptimizer(FALSE, TRUE, { =>
                TemporarySources()
                IF indexed
                    DbSelectArea("ti_right")
                    INDEX ON Id TAG byid
                    OrdSetFocus(0)
                ENDIF
                VAR counter := IIF(indexed, "IndexJoins", "HashJoins")
                VAR before := SqlOptimizationCount(counter)
                __SqlSelect("SELECT a.Id, b.Seq FROM ti_left a JOIN ti_right b ON b.Id = a.Id INTO CURSOR ti_out")
                Check.True(SqlOptimizationCount(counter) > before)
                Check.Equal(128, (INT)_TALLY)
                DbGoTop()
                FOR VAR i := 1 TO 64
                    Check.Equal(i, (INT)FieldGet(1))
                    Check.Equal(i, (INT)FieldGet(2))
                    DbSkip()
                    Check.Equal(i, (INT)FieldGet(1))
                    Check.Equal(i + 64, (INT)FieldGet(2))
                    DbSkip()
                NEXT
                Check.True(Eof())
            })
            RETURN

        // At 2048 * 52 bytes the index fits exactly. Only the match bitmap spills.
        [Theory, InlineData(FALSE, 1048576), InlineData(TRUE, 1048576), InlineData(TRUE, 106496), InlineData(TRUE, 65536)];
        PUBLIC METHOD TemporaryBroadTopTies(disk AS LOGIC, budget AS INT) AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlOptimizeTemporaryDiskIndexes := disk
                RuntimeState.SqlTemporaryIndexMemoryLimit := budget
                VAR before := SqlOptimizationCount("TemporaryDiskBuilds")
                VAR broad := SqlOptimizationCount("TemporaryBroadProbes")
                __SqlSelect("SELECT TOP 3 Id, Flag, Seq, Code, Stamp, Num, Amt, Moment, Opt FROM ti_large " + ;
                    "ORDER BY Flag DESC INTO CURSOR ti_out")
                Check.Equal(1024, (INT)_TALLY)
                Check.Equal(1024, (INT)RecCount())
                Check.Equal(budget == 65536, SqlOptimizationCount("TemporaryDiskBuilds") > before)
                Check.Equal(broad + 1, SqlOptimizationCount("TemporaryBroadProbes"))
                Check.Equal(budget <= 106496, SqlOptimizationBytes("TemporaryPeakDisk") > 0)
                FOR VAR i := 1 TO 1024
                    Check.Equal(((i - 1) >> 5) * 64 + 33 + ((i - 1) % 32), (INT)FieldGet(3))
                    DbSkip()
                NEXT
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryDiskIndexSelect() AS VOID
            WithDiskIndexes({ =>
                VAR span := "b.Id >= a.Id AND b.Id < a.Hi"
                VAR probes := SqlOptimizationCount("TemporaryDiskProbes")
                VerifyTemporary("FROM ti_left a JOIN (SELECT Id FROM ti_large) b ON " + span, 2048)
                VerifyTemporary("FROM ti_left a LEFT JOIN ti_large b ON " + span, 2048)
                VerifyTemporary("FROM ti_left a WHERE EXISTS (SELECT * FROM ti_large b WHERE " + span + ")", 64)
                VerifyTemporary("FROM ti_left a WHERE (SELECT COUNT(*) FROM ti_large b WHERE " + span + ") = 32", 64)
                VAR reuses := SqlOptimizationCount("TemporaryDiskReuses")
                VerifyTemporary("FROM ti_left a WHERE EXISTS (SELECT * FROM ti_large b WHERE " + span + ;
                    ") AND a.Id IN (SELECT b.Id FROM ti_large b WHERE " + span + ")", 64)
                Check.True(SqlOptimizationCount("TemporaryDiskReuses") > reuses)
                Check.True(SqlOptimizationBytes("TemporaryPeakMemory") <= RuntimeState.SqlTemporaryIndexMemoryLimit)
                Check.True(SqlOptimizationBytes("TemporaryPeakDisk") <= RuntimeState.SqlTemporaryIndexDiskLimit)
                VAR broad := SqlOptimizationCount("TemporaryBroadProbes")
                VerifyTemporary("FROM ti_left a JOIN ti_large b ON b.Id >= a.Id", 66560)
                Check.True(SqlOptimizationCount("TemporaryBroadProbes") > broad)
                Check.True(SqlOptimizationCount("TemporaryDiskProbes") > probes)
                VAR ranges := System.Collections.Generic.List<STRING>{}
                FOR VAR i := 1 TO 32
                    ranges:Add(i"Id BETWEEN {i} AND {i + 1}")
                NEXT
                VerifyTemporary("FROM ti_large WHERE " + String.Join(" OR ", ranges), 1056)
                VAR before := SqlOptimizationCount("TemporaryDiskBuilds")
                __SqlSelect("SELECT TOP 3 Id, Flag, Seq, Code, Stamp, Num, Amt, Moment, Opt FROM ti_large " + ;
                    "ORDER BY Flag DESC, Id INTO CURSOR ti_out")
                Check.Equal(32, (INT)RecCount())
                DbGoTop()
                FOR VAR i := 1 TO 32
                    Check.Equal(1, (INT)FieldGet(1))
                    Check.Equal(i * 64, (INT)FieldGet(3))
                    DbSkip()
                NEXT
                USE IN ti_out
                Check.Equal(before + 1, SqlOptimizationCount("TemporaryDiskBuilds"))
                VAR expressions := RuntimeState.SqlOptimizeExpressionIndexes
                VAR trust := RuntimeState.SqlTrustExpressionIndexes
                TRY
                    VAR opaque := "FROM ti_left a JOIN ti_large b ON @@UPPER(ti_large->Code) = a.Code"
                    RuntimeState.SqlOptimizeExpressionIndexes := FALSE
                    VerifyTemporary(opaque, 2048, FALSE)
                    RuntimeState.SqlOptimizeExpressionIndexes := TRUE
                    VerifyTemporary(opaque, 2048, FALSE)
                    RuntimeState.SqlTrustExpressionIndexes := TRUE
                    VerifyTemporary(opaque, 2048)
                FINALLY
                    RuntimeState.SqlOptimizeExpressionIndexes := expressions
                    RuntimeState.SqlTrustExpressionIndexes := trust
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryDiskIndexDml() AS VOID
            WithDiskIndexes({ =>
                CREATE CURSOR ti_dest (Id I, Hi I, Picked I)
                FOR VAR i := 1 TO 64
                    INSERT INTO ti_dest VALUES (i, i + 1, 0)
                NEXT
                DbSelectArea("ti_large")
                DbGoTo(77)
                DbSelectArea("ti_dest")
                VAR before := SqlOptimizationCount("TemporaryDiskBuilds")
                UPDATE ti_dest SET Picked = b.Seq FROM ti_large b WHERE b.Id >= ti_dest.Id AND b.Id < ti_dest.Hi
                Check.Equal(64, (INT)_TALLY)
                Check.Equal(64, (INT)RecNo())
                Check.Equal(before + 1, SqlOptimizationCount("TemporaryDiskBuilds"))
                FOR VAR i := 1 TO 64
                    DbGoTo(i)
                    Check.Equal(65 - i, (INT)FieldGet(3))
                NEXT
                DELETE ti_dest FROM ti_large b WHERE b.Id >= ti_dest.Id AND b.Id < ti_dest.Hi AND b.Id <= 32
                Check.Equal(32, (INT)_TALLY)
                Check.Equal(before + 2, SqlOptimizationCount("TemporaryDiskBuilds"))
                FOR VAR i := 1 TO 64
                    DbGoTo(i)
                    Check.Equal(i <= 32, Deleted())
                NEXT
                DbSelectArea("ti_large")
                Check.Equal(77, (INT)RecNo())
                Check.Equal(0, (INT)IndexOrd())
                VAR ranges := System.Collections.Generic.List<STRING>{}
                FOR VAR i := 1 TO 32
                    ranges:Add(i"Id BETWEEN {i} AND {i + 1}")
                NEXT
                VAR predicate := " WHERE " + String.Join(" OR ", ranges)
                __SqlUpdate("UPDATE ti_large SET Id = Id + 100" + predicate)
                Check.Equal(1056, (INT)_TALLY)
                Check.Equal(2048, (INT)RecNo())
                __SqlDelete("DELETE FROM ti_large" + predicate)
                Check.Equal(0, (INT)_TALLY)
                Check.Equal(before + 4, SqlOptimizationCount("TemporaryDiskBuilds"))
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryUnionReusesBudget() AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlTemporaryIndexMemoryLimit := 2048
                VAR branch := "SELECT DISTINCT Seq FROM ti_large"
                VerifyRows(branch, 2048)
                VAR peak := SqlOptimizationBytes("TemporaryPeakDisk")
                Check.True(peak > 0)
                RuntimeState.SqlTemporaryIndexDiskLimit := peak
                VAR before := SqlOptimizationCount("HashFallbacks")
                VerifyRows(branch + " UNION ALL " + branch + " UNION ALL " + branch, 6144)
                Check.Equal(before, SqlOptimizationCount("HashFallbacks"))
                Check.True(SqlOptimizationBytes("TemporaryPeakDisk") <= peak)
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryMixedStorage() AS VOID
            WithDiskIndexes({ =>
                VAR sql := "SELECT a.Id, COUNT(DISTINCT b.Seq) AS hits, SUM(b.Seq) AS total " + ;
                    "FROM ti_left a JOIN ti_large b ON b.Id >= a.Id AND b.Id < a.Hi GROUP BY a.Id ORDER BY a.Id"
                VAR iterations := IIF(Environment.GetEnvironmentVariable("XSHARP_SQL_STRESS") == "1", 16, 2)
                FOR VAR run := 1 TO iterations
                    VAR sorted := SqlOptimizationCount("TemporaryDiskBuilds")
                    VAR hashed := SqlOptimizationCount("HashPartitionSpills")
                    __SqlSelect(sql + " INTO CURSOR ti_mixed")
                    Check.Equal(64, (INT)RecCount())
                    Check.Equal(64, (INT)_TALLY)
                    FOR VAR id := 1 TO 64
                        Check.Equal(id, (INT)FieldGet(1))
                        Check.Equal(32, (INT)FieldGet(2))
                        Check.Equal(32 * (1057 - id), (INT)FieldGet(3))
                        DbSkip()
                    NEXT
                    USE IN ti_mixed
                    Check.True(SqlOptimizationCount("TemporaryDiskBuilds") > sorted)
                    Check.True(SqlOptimizationCount("HashPartitionSpills") > hashed)
                    Check.True(SqlOptimizationBytes("TemporaryPeakMemory") <= RuntimeState.SqlTemporaryIndexMemoryLimit)
                    Check.True(SqlOptimizationBytes("TemporaryPeakDisk") <= RuntimeState.SqlTemporaryIndexDiskLimit)
                NEXT
            })
            RETURN

        [Theory, InlineData(1), InlineData(8192)];
        PUBLIC METHOD TemporarySplitHashKeys(budget AS INT) AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlTemporaryIndexMemoryLimit := budget
                VAR assembly := System.Reflection.Assembly.Load("XSharp.Data")
                VAR storage := assembly:GetType("XSharp.Data.Sql.SqlTemporaryStorage", TRUE)
                VAR flags := System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.NonPublic
                USING VAR scope := (IDisposable)storage:GetMethod("BeginStatement", flags):Invoke(NULL, <OBJECT>{FALSE})
                VAR hash := assembly:GetType("XSharp.Data.Sql.SqlHashIndex", TRUE)
                VAR instance := System.Reflection.BindingFlags.Instance | System.Reflection.BindingFlags.NonPublic
                VAR index := Activator.CreateInstance(hash, instance, NULL, <OBJECT>{NULL, FALSE}, NULL)
                VAR add := hash:GetMethod("Add", instance)
                VAR keys := hash:GetProperty("Keys", instance)
                VAR before := SqlOptimizationCount("HashPartitionSpills")
                // Identical low eleven bits force a split into a child directory.
                FOR VAR i := 1 TO 128
                    Check.True((LOGIC)add:Invoke(index, <OBJECT>{<USUAL>{i * 2048}}))
                NEXT
                Check.True(SqlOptimizationCount("HashPartitionSpills") > before)
                FOR VAR pass := 1 TO 2
                    VAR seen := System.Collections.Generic.HashSet<INT>{}
                    FOREACH VAR key IN (System.Collections.Generic.IEnumerable<USUAL[]>)keys:GetValue(index)
                        Check.True(seen:Add((INT)key[1]))
                        Check.False((LOGIC)add:Invoke(index, <OBJECT>{key}))
                    NEXT
                    FOR VAR i := 1 TO 128
                        Check.True(seen:Contains(i * 2048))
                    NEXT
                NEXT
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryOpaqueRowAfterSpill() AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlTemporaryIndexMemoryLimit := 1
                VAR assembly := System.Reflection.Assembly.Load("XSharp.Data")
                VAR storage := assembly:GetType("XSharp.Data.Sql.SqlTemporaryStorage", TRUE)
                VAR flags := System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.NonPublic
                USING VAR scope := (IDisposable)storage:GetMethod("BeginStatement", flags):Invoke(NULL, <OBJECT>{FALSE})
                VAR rowType := assembly:GetType("XSharp.Data.Sql.SqlValueRows", TRUE)
                USING VAR buffer := (IDisposable)Activator.CreateInstance(rowType, TRUE)
                VAR add := rowType:GetMethod("Add")
                VAR rows := (System.Collections.Generic.IReadOnlyList<USUAL[]>)buffer
                VAR marker := OBJECT{}
                VAR before := SqlOptimizationCount("HashRowSpills")
                add:Invoke(buffer, <OBJECT>{<USUAL>{123}})
                Check.Equal(before + 1, SqlOptimizationCount("HashRowSpills"))
                add:Invoke(buffer, <OBJECT>{<USUAL>{marker}})
                add:Invoke(buffer, <OBJECT>{<USUAL>{456}})
                Check.Equal(123, (INT)rows[0][1])
                Check.Same(marker, (OBJECT)rows[1][1])
                Check.Equal(456, (INT)rows[2][1])
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryResourceOwnership() AS VOID
            WithDiskIndexes({ =>
                VAR storage := System.Reflection.Assembly.Load("XSharp.Data"):GetType("XSharp.Data.Sql.SqlTemporaryStorage", TRUE)
                VAR flags := System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.NonPublic
                VAR beginScope := storage:GetMethod("BeginStatement", flags)
                VAR current := storage:GetField("Current", flags)
                VAR create := storage:GetMethod("NewResource", flags)
                VAR instance := System.Reflection.BindingFlags.Instance | System.Reflection.BindingFlags.NonPublic
                VAR outer := (IDisposable)beginScope:Invoke(NULL, <OBJECT>{FALSE})
                TRY
                    Check.Null(beginScope:Invoke(NULL, <OBJECT>{TRUE}))
                    Check.Same(outer, current:GetValue(NULL))
                    LOCAL workerError := NULL AS Exception
                    VAR worker := System.Threading.Thread{{ =>
                        TRY
                            Check.Null(current:GetValue(NULL))
                            RuntimeState.SqlOptimizeTemporaryDiskIndexes := TRUE
                            RuntimeState.SqlTemporaryIndexMemoryLimit := 128
                            USING VAR inner := (IDisposable)beginScope:Invoke(NULL, <OBJECT>{FALSE})
                            Check.Same(inner, current:GetValue(NULL))
                            Check.NotSame(outer, inner)
                        CATCH ex AS Exception
                            workerError := ex
                        END TRY
                    }}
                    worker:Start()
                    worker:Join()
                    Check.Null(workerError)
                    Check.Same(outer, current:GetValue(NULL))
                    Check.Equal((INT64)65536, RuntimeState.SqlTemporaryIndexMemoryLimit)
                    VAR first := (IDisposable)create:Invoke(NULL, NULL)
                    VAR second := (IDisposable)create:Invoke(NULL, NULL)
                    VAR reserve := first:GetType():GetMethod("Reserve", instance)
                    VAR file := first:GetType():GetMethod("CreateFile", instance)
                    VAR memory := <OBJECT>{RuntimeState.SqlTemporaryIndexMemoryLimit}
                    VAR disk := <OBJECT>{RuntimeState.SqlTemporaryIndexDiskLimit}
                    Check.True((LOGIC)reserve:Invoke(first, memory))
                    Check.NotNull(file:Invoke(first, disk))
                    Check.False((LOGIC)reserve:Invoke(second, <OBJECT>{1L}))
                    Check.Null(file:Invoke(second, <OBJECT>{1L}))
                    // A top-level command on this thread gets an independent budget.
                    VerifyTemporary("FROM ti_left a JOIN ti_large b ON b.Id >= a.Id AND b.Id < a.Hi", 2048)
                    Check.Same(outer, current:GetValue(NULL))
                    first:Dispose()
                    first:Dispose()
                    Check.True((LOGIC)reserve:Invoke(second, memory))
                    Check.NotNull(file:Invoke(second, disk))
                    Check.False((LOGIC)reserve:Invoke(second, <OBJECT>{1L}))
                    Check.Null(file:Invoke(second, <OBJECT>{1L}))
                    second:Dispose()
                FINALLY
                    outer:Dispose()
                END TRY
                Check.Null(current:GetValue(NULL))
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryIndependentBuildFailure() AS VOID
            WithDiskIndexes({ =>
                RuntimeState.SqlTemporaryIndexMemoryLimit := 90000
                VAR assembly := System.Reflection.Assembly.Load("XSharp.Data")
                VAR flags := System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.NonPublic
                VAR hook := assembly:GetType("XSharp.Data.Sql.SqlTemporaryStorage", TRUE):GetField("Fault", flags)
                VAR consumed := FALSE
                VAR failed := FALSE
                LOCAL fault := { operation =>
                    IF operation == "read"
                        consumed := TRUE
                    ELSEIF consumed .AND. !failed .AND. operation == "write"
                        failed := TRUE
                        THROW System.IO.IOException{"independent build"}
                    ENDIF
                } AS Action<STRING>
                VAR sql := "FROM ti_left a WHERE EXISTS (SELECT * FROM ti_large b WHERE b.Id >= a.Id AND b.Id < a.Hi) " + ;
                    "AND EXISTS (SELECT * FROM ti_large c WHERE c.Seq >= a.Id AND c.Seq < a.Hi)"
                VAR before := SqlOptimizationCount("TemporaryDiskIoFallbacks")
                TRY
                    hook:SetValue(NULL, fault)
                    VerifyTemporary(sql, 64)
                    Check.True(failed)
                    Check.Equal(before + 1, SqlOptimizationCount("TemporaryDiskIoFallbacks"))
                FINALLY
                    hook:SetValue(NULL, NULL)
                END TRY
                VerifyTemporary(sql, 64)
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryDiskIndexFaults() AS VOID
            WithDiskIndexes({ =>
                VAR assembly := System.Reflection.Assembly.Load("XSharp.Data")
                VAR flags := System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.NonPublic
                VAR hook := assembly:GetType("XSharp.Data.Sql.SqlTemporaryStorage", TRUE):GetField("Fault", flags)
                VAR directoryHook := assembly:GetType("XSharp.Data.Sql.SqlTemporaryNames", TRUE):GetMethod("SetTemporaryDirectoryForTesting", flags)
                VAR folder := System.IO.Path.Combine(System.IO.Path.GetTempPath(), Guid.NewGuid():ToString("N"))
                System.IO.Directory.CreateDirectory(folder)
                VAR previous := directoryHook:Invoke(NULL, <OBJECT>{folder})
                VAR join := "FROM ti_left a JOIN ti_large b ON b.Id >= a.Id AND b.Id < a.Hi"
                TRY
                    FOREACH VAR stage IN <STRING>{"create", "write", "merge", "read", "close"}
                        LOCAL fault := { operation =>
                            IF operation == stage
                                THROW System.IO.IOException{"scratch " + stage}
                            ENDIF
                        } AS Action<STRING>
                        hook:SetValue(NULL, fault)
                        IF stage == "read" .OR. stage == "close"
                            VAR failure := Check.ThrowsAny<Exception>({ => __SqlSelect("SELECT COUNT(*) " + join + " INTO CURSOR ti_fault") })
                            Check.Contains("scratch " + stage, failure:ToString())
                            IF Used("ti_fault")
                                USE IN ti_fault
                            ENDIF
                        ELSE
                            VAR before := SqlOptimizationCount("TemporaryDiskIoFallbacks")
                            VerifyTemporary(join, 2048, FALSE)
                            Check.Equal(before + 1, SqlOptimizationCount("TemporaryDiskIoFallbacks"))
                        ENDIF
                        hook:SetValue(NULL, NULL)
                        Check.Empty(System.IO.Directory.GetFiles(folder, "xsql*.tmp"))
                        VerifyTemporary(join, 2048)
                        Check.Empty(System.IO.Directory.GetFiles(folder, "xsql*.tmp"))
                    NEXT
                    // Fail after earlier targets have already consumed the lookup.
                    VAR blocks := 0
                    LOCAL late := { operation =>
                        IF operation == "read"
                            blocks++
                            IF blocks == 5
                                THROW System.IO.IOException{"late probe"}
                            ENDIF
                        ENDIF
                    } AS Action<STRING>
                    hook:SetValue(NULL, late)
                    VAR command := "UPDATE ti_left SET Hi = ti_left.Hi + 1 FROM ti_large b " + ;
                        "WHERE b.Id >= ti_left.Id AND b.Id < ti_left.Hi"
                    Check.ThrowsAny<System.IO.IOException>({ => __SqlUpdate(command) })
                    hook:SetValue(NULL, NULL)
                    Check.Equal(5, blocks)
                    Check.Empty(System.IO.Directory.GetFiles(folder, "xsql*.tmp"))
                    DbSelectArea("ti_left")
                    FOR VAR i := 1 TO 64
                        DbGoTo(i)
                        Check.InRange((INT)FieldGet(2), i + 1, i + 2)
                    NEXT
                    Check.Equal(65, (INT)FieldGet(2))
                FINALLY
                    hook:SetValue(NULL, NULL)
                    directoryHook:Invoke(NULL, <OBJECT>{previous})
                    System.IO.Directory.Delete(folder)
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryIndexStatementBudget() AS VOID
            WithOptimizer(FALSE, TRUE, { =>
                VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
                VAR memoryLimit := RuntimeState.SqlTemporaryIndexMemoryLimit
                TRY
                    TemporarySources()
                    RuntimeState.SqlOptimizeTemporaryIndexes := TRUE
                    VAR join := "FROM ti_left a JOIN ti_right b ON b.Id >= a.Id AND b.Id < a.Hi"
                    RuntimeState.SqlTemporaryIndexMemoryLimit := 0
                    VerifyTemporary(join, 128, FALSE)
                    RuntimeState.SqlTemporaryIndexMemoryLimit := 8000
                    VAR before := SqlOptimizationCount("TemporaryIndexBuilds")
                    VAR query := "SELECT COUNT(*) AS hits " + join
                    __SqlSelect(query + " UNION ALL " + query + " INTO CURSOR ti_out")
                    Check.Equal(2, (INT)RecCount())
                    Check.Equal(128, (INT)FieldGet(1))
                    DbGoBottom()
                    Check.Equal(128, (INT)FieldGet(1))
                    USE IN ti_out
                    Check.Equal(before + 1, SqlOptimizationCount("TemporaryIndexBuilds"))
                    VerifyTemporary(join, 128)
                FINALLY
                    RuntimeState.SqlTemporaryIndexMemoryLimit := memoryLimit
                    RuntimeState.SqlOptimizeTemporaryIndexes := saved
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD TemporaryIndexKeys() AS VOID
            WithOptimizer(FALSE, TRUE, { =>
                VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
                VAR expressions := RuntimeState.SqlOptimizeExpressionIndexes
                VAR trust := RuntimeState.SqlTrustExpressionIndexes
                VAR delta := RuntimeState.FloatDelta
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                TRY
                    RuntimeState.SqlOptimizeTemporaryIndexes := TRUE
                    RuntimeState.FloatDelta := 0
                    RuntimeState.SetValue(Set.SqlAnsi, TRUE)
                    TemporarySources()
                    CREATE CURSOR ti_types (Num N(8,2), Dbl B, Amt Y, Flt F(8,2), Moment T, Flag L, Txt V(6))
                    FOR VAR i := 1 TO 64
                        VAR stamp := DToT({^2025-01-01} + i)
                        VAR flag := i <= 32
                        VAR txt := i:ToString("D4")
                        INSERT INTO ti_types VALUES (i, i, i, i, stamp, flag, txt)
                    NEXT
                    VAR join := "FROM ti_left a JOIN ti_types b ON "
                    FOREACH VAR col IN <STRING>{"Num", "Dbl", "Amt", "Flt"}
                        VerifyTemporary(join + "a.Id <= b." + col + " AND b." + col + " < a.Hi", 64)
                    NEXT
                    VerifyTemporary(join + "a.Stamp <= b.Moment AND b.Moment <= a.Stamp", 64)
                    VerifyTemporary(join + "a.Code <= b.Txt AND b.Txt <= a.Code", 64)
                    VerifyTemporary("FROM ti_types a JOIN ti_types b ON a.Flag = b.Flag", 2048, FALSE)
                    RuntimeState.FloatDelta := 0.0001
                    VerifyTemporary(join + "a.Id <= b.Num AND b.Num < a.Hi", 64, FALSE)
                    RuntimeState.FloatDelta := 0
                    join := "FROM ti_left a JOIN ti_right b ON "
                    VerifyTemporary(join + "UPPER(b.Code) = a.Code AND b.Id < a.Hi", 128)
                    VerifyTemporary(join + "b.Id + b.Id = a.Id", 64)
                    VerifyTemporary(join + "a.Id <= b.Id OR a.Id > b.Id", 8192, FALSE)
                    VerifyTemporary(join + "a.Id <= b.Id AND b.Id < a.Hi WHERE a.Id = 1", 2)
                    FOREACH VAR enabled IN <LOGIC>{FALSE, TRUE, FALSE}
                        RuntimeState.SqlOptimizeExpressionIndexes := enabled
                        RuntimeState.SqlTrustExpressionIndexes := TRUE
                        VerifyTemporary(join + "@@UPPER(ti_right->Code) = a.Code", 128, enabled)
                    NEXT
                    VerifyTemporary("FROM ti_left a FULL JOIN ti_right b ON b.Id > a.Id AND b.Id <= a.Hi", 129)
                    VerifyTemporary("FROM ti_left a JOIN (ti_right b JOIN ti_types c ON c.Num = b.Id) " + ;
                        "ON b.Id >= a.Id AND b.Id < a.Hi", 128)
                    VAR cmd := "SELECT a.Id, b.Seq " + join + "a.Id <= b.Id AND b.Id < a.Hi INTO CURSOR ti_out"
                    VAR parsed := FoxEmbeddedSQL.ParseSqlSelect(cmd)
                    FOR VAR attempt := 1 TO 2
                        FoxEmbeddedSQL.ExecuteSelect(parsed)
                        DbGoTop()
                        FOR VAR i := 1 TO 64
                            Check.Equal(i, (INT)FieldGet(1))
                            Check.Equal(i, (INT)FieldGet(2))
                            DbSkip()
                            Check.Equal(i + 64, (INT)FieldGet(2))
                            DbSkip()
                        NEXT
                        Check.True(Eof())
                        USE IN ti_out
                    NEXT
                    SET DELETED ON
                    VerifyTemporary(join + "a.Id <= b.Id AND b.Id < a.Hi", 128, FALSE)
                    SET DELETED OFF
                    CREATE CURSOR ti_tiny (Id I)
                    INSERT INTO ti_tiny VALUES (1)
                    VerifyTemporary("FROM ti_tiny a JOIN ti_right b ON b.Id <= a.Id", 2, FALSE)
                FINALLY
                    RuntimeState.FloatDelta := delta
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                    RuntimeState.SqlOptimizeExpressionIndexes := expressions
                    RuntimeState.SqlTrustExpressionIndexes := trust
                    RuntimeState.SqlOptimizeTemporaryIndexes := saved
                END TRY
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TemporaryIndexCorrelation(enabled AS LOGIC) AS VOID
            WithOptimizer(FALSE, TRUE, { =>
                VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
                TRY
                    TemporarySources()
                    RuntimeState.SqlOptimizeTemporaryIndexes := enabled
                    VAR source := "FROM ti_left a WHERE "
                    VAR span := " FROM ti_right b WHERE b.Id >= a.Id AND b.Id < a.Hi"
                    VAR exists := "EXISTS (SELECT *" + span + ")"
                    VerifyTemporary(source + exists, 64, enabled)
                    VerifyTemporary(source + "NOT " + exists, 0, enabled)
                    VerifyTemporary(source + "a.Id IN (SELECT b.Id" + span + ")", 64, enabled)
                    VerifyTemporary(source + "a.Id NOT IN (SELECT b.Opt" + span + ")", 0, enabled)
                    VerifyTemporary(source + "(SELECT COUNT(*)" + span + ") = 2", 64, enabled)
                    VerifyTemporary(source + "(SELECT b.Id" + span + " AND b.Seq <= 64) = a.Id", 64, enabled)
                    VerifyTemporary(source + "(SELECT COUNT(*) FROM ti_right b WHERE b.Id > a.Hi AND b.Id < a.Id) = 0", 64, enabled)
                    VAR before := SqlOptimizationCount("TemporaryIndexReuses")
                    VerifyTemporary(source + exists + " AND a.Id IN (SELECT b.Id" + span + ")", 64, enabled)
                    Check.Equal(enabled, SqlOptimizationCount("TemporaryIndexReuses") > before)
                    // Reuse the same sorted input with different endpoints and independent probe results.
                    before := SqlOptimizationCount("TemporaryIndexReuses")
                    VerifyTemporary(source + exists + " AND (SELECT COUNT(*) FROM ti_right b " + ;
                        "WHERE b.Id > a.Id AND b.Id <= a.Hi) = 2", 63, enabled)
                    Check.Equal(enabled, SqlOptimizationCount("TemporaryIndexReuses") > before)
                    VerifyTemporary(source + "a.Id IN (SELECT b.Id" + span + " UNION ALL SELECT b.Id" + span + ")", 64, enabled)
                    Check.ThrowsAny<Error>({ => __SqlSelect("SELECT a.Id " + source + "(SELECT b.Id" + span + ") = 1 INTO CURSOR ti_out") })
                    Check.False(Used("ti_out"))
                    DbSelectArea("ti_right")
                    DbAppend()
                    FieldPut(1, 1)
                    VerifyTemporary(source + "(SELECT COUNT(*)" + span + ") = 2", 63, enabled)
                FINALLY
                    RuntimeState.SqlOptimizeTemporaryIndexes := saved
                END TRY
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TemporaryIndexAccess(enabled AS LOGIC) AS VOID
            WithOptimizer(FALSE, TRUE, { =>
                VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
                VAR mode := RuntimeState.CollationMode
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                TRY
                    TemporarySources()
                    RuntimeState.SqlOptimizeTemporaryIndexes := enabled
                    RuntimeState.CollationMode := CollationMode.Ordinal
                    RuntimeState.SetValue(Set.SqlAnsi, FALSE)
                    VAR source := "FROM ti_right WHERE "
                    VAR ranges := "Id BETWEEN 1 AND 2"
                    VAR patterns := "Code LIKE '0001%'"
                    FOR VAR i := 2 TO 16
                        ranges += i" OR Id BETWEEN {i} AND {i + 1}"
                        patterns += i" OR Code LIKE '{i:D4}%'"
                    NEXT
                    VerifyTemporary(source + "Id IN (1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16)", 32, enabled)
                    VerifyTemporary(source + "Opt IN (1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,NULL)", 30, enabled)
                    VerifyTemporary(source + "(" + ranges + ") AND Seq <= 64", 17, enabled)
                    VerifyTemporary(source + ranges + " OR Seq = 64", 35, FALSE)
                    VerifyTemporary(source + "Id = 1", 2, FALSE)
                    VerifyTemporary(source + patterns, 32, enabled)
                    __SqlSelect("SELECT MIN(Id), MAX(Id), COUNT(*) " + source + ranges + " INTO CURSOR ti_out")
                    VerifyTable(1, ranges, TRUE, {{1,17,34}})
                    VerifyRows("SELECT DISTINCT Id " + source + ranges, 17)
                    VerifyRows("SELECT Id, COUNT(*) " + source + ranges + " GROUP BY Id", 17)
                    VAR before := SqlOptimizationCount("TemporaryIndexBuilds")
                    __SqlSelect("SELECT TOP 3 Id, Seq FROM ti_right ORDER BY Id DESC, Code INTO CURSOR ti_out")
                    VerifyTable(4, "Compound ties", TRUE, {{64,64}, {64,128}, {63,63}, {63,127}})
                    Check.Equal(enabled, SqlOptimizationCount("TemporaryIndexBuilds") > before)
                    __SqlSelect("SELECT TOP 3 Id, Seq FROM ti_right ORDER BY Id, Seq DESC INTO CURSOR ti_out")
                    VerifyTable(3, "Mixed directions", TRUE, {{1,65}, {1,1}, {2,66}})
                    __SqlSelect("SELECT TOP 3 Id FROM ti_right ORDER BY UPPER(Code) INTO CURSOR ti_out")
                    VerifyTable(4, "Expression ties", TRUE, {{1}, {1}, {2}, {2}})
                    __SqlSelect("SELECT TOP 2 Id FROM ti_right ORDER BY Opt INTO CURSOR ti_out")
                    VerifyTable(2, "NULL ties", TRUE, {{1}, {1}})
                    VerifyRows("SELECT TOP 10 PERCENT Id FROM ti_right ORDER BY Id", 14)
                FINALLY
                    RuntimeState.SqlOptimizeTemporaryIndexes := saved
                    RuntimeState.CollationMode := mode
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                END TRY
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TemporaryIndexDml(enabled AS LOGIC) AS VOID
            WithOptimizer(FALSE, TRUE, { =>
                VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
                TRY
                    TemporarySources()
                    RuntimeState.SqlOptimizeTemporaryIndexes := enabled
                    CREATE CURSOR ti_dest (Id I, Hi I, Picked I)
                    FOR VAR i := 1 TO 64
                        INSERT INTO ti_dest VALUES (i, i + 1, 0)
                    NEXT
                    DbSelectArea("ti_right")
                    DbGoTo(77)
                    DbSelectArea("ti_dest")
                    VAR before := SqlOptimizationCount("TemporaryIndexBuilds")
                    UPDATE ti_dest SET Picked = b.Seq FROM ti_right b WHERE b.Id >= ti_dest.Id AND b.Id < ti_dest.Hi
                    Check.Equal(64, (INT)_TALLY)
                    Check.Equal(enabled, SqlOptimizationCount("TemporaryIndexBuilds") > before)
                    Check.Equal(64, (INT)RecNo())
                    FOR VAR i := 1 TO 64
                        DbGoTo(i)
                        Check.Equal(i, (INT)FieldGet(3))
                    NEXT
                    DbSelectArea("ti_right")
                    Check.Equal(77, (INT)RecNo())
                    Check.Equal(0, (INT)IndexOrd())
                    DbSelectArea("ti_dest")
                    before := SqlOptimizationCount("TemporaryIndexBuilds")
                    UPDATE ti_dest SET Picked = b.Seq FROM ti_right b JOIN ti_left c ON b.Id = c.Id ;
                        WHERE b.Id >= ti_dest.Id AND b.Id < ti_dest.Hi AND b.Seq > 64
                    Check.Equal(64, (INT)_TALLY)
                    Check.Equal(enabled, SqlOptimizationCount("TemporaryIndexBuilds") > before)
                    DbGoTo(9)
                    Check.Equal(73, (INT)FieldGet(3))

                    CREATE CURSOR ti_copy (Id I, Seq I)
                    before := SqlOptimizationCount("TemporaryIndexBuilds")
                    INSERT INTO ti_copy SELECT a.Id, b.Seq FROM ti_left a JOIN ti_right b ON b.Id >= a.Id AND b.Id < a.Hi
                    Check.Equal(128, (INT)_TALLY)
                    Check.Equal(enabled, SqlOptimizationCount("TemporaryIndexBuilds") > before)

                    DbSelectArea("ti_dest")
                    before := SqlOptimizationCount("TemporaryIndexBuilds")
                    DELETE ti_dest FROM ti_right b WHERE b.Id >= ti_dest.Id AND b.Id < ti_dest.Hi AND b.Id <= 32
                    Check.Equal(32, (INT)_TALLY)
                    Check.Equal(enabled, SqlOptimizationCount("TemporaryIndexBuilds") > before)
                    FOR VAR i := 1 TO 64
                        DbGoTo(i)
                        Check.Equal(i <= 32, Deleted())
                    NEXT
                    DbSelectArea("ti_right")
                    Check.Equal(77, (INT)RecNo())
                    Check.Equal(128, (INT)RecCount())
                    Check.False(Deleted())
                    DbSelectArea("ti_dest")
                    before := SqlOptimizationCount("TemporaryIndexBuilds")
                    DbSelectArea("ti_copy")
                    UPDATE ti_copy SET Id = Id + 100 WHERE Id IN (1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16)
                    Check.Equal(32, (INT)_TALLY)
                    Check.Equal(128, (INT)RecNo())
                    Check.Equal(enabled, SqlOptimizationCount("TemporaryIndexBuilds") > before)
                    DELETE FROM ti_copy WHERE Id IN (1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16)
                    Check.Equal(0, (INT)_TALLY)
                    DbGoTop()
                    Check.Equal(101, (INT)FieldGet(1))
                    DbSelectArea("ti_dest")
                    before := SqlOptimizationCount("TemporaryIndexBuilds")
                    UPDATE t SET Picked = t.Id FROM ti_dest t WHERE t.Id <= 32
                    Check.Equal(32, (INT)_TALLY)
                    Check.Equal(before, SqlOptimizationCount("TemporaryIndexBuilds"))
                FINALLY
                    RuntimeState.SqlOptimizeTemporaryIndexes := saved
                END TRY
            })
            RETURN

        PRIVATE STATIC METHOD VerifyExpression(predicate AS STRING, seek AS LOGIC, ids PARAMS INT[]) AS VOID
            VAR before := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
            VAR exact := SqlOptimizationCount("ExactBitmapPlans")
            DbSelectArea("op_expr")
            DbGoTo(2)
            VAR sql := "SELECT e.id FROM op_expr e WHERE " + predicate + " ORDER BY e.id INTO CURSOR op_out"
            FoxEmbeddedSQL.ExecuteSelect(FoxEmbeddedSQL.ParseSqlSelect(sql))
            Check.Equal(ids:Length, (INT)_TALLY)
            DbGoTop()
            FOREACH VAR id IN ids
                Check.Equal(id, (INT)FieldGet(1))
                DbSkip()
            NEXT
            Check.True(Eof())
            USE IN op_out
            DbSelectArea("op_expr")
            Check.Equal(2, (INT)RecNo())
            Check.Equal(0, (INT)OrdNumber())
            Check.Equal(exact, SqlOptimizationCount("ExactBitmapPlans"))
            Check.True(seek == (QueryOptimizerDiagnostic("ExpressionIndexSeeks") > before), predicate)
            RETURN

        [Theory, InlineData(FALSE, TRUE, TRUE), InlineData(FALSE, TRUE, FALSE), ;
            InlineData(TRUE, TRUE, TRUE), InlineData(FALSE, FALSE, TRUE)];
        PUBLIC METHOD ExpressionIndexes(disabled AS LOGIC, optimize AS LOGIC, enabled AS LOGIC) AS VOID
            WithOptimizer(disabled, optimize, { =>
                VAR saved := RuntimeState.SqlOptimizeExpressionIndexes
                VAR trust := RuntimeState.SqlTrustExpressionIndexes
                VAR mode := RuntimeState.CollationMode
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                TRY
                    RuntimeState.SqlOptimizeExpressionIndexes := enabled
                    RuntimeState.CollationMode := CollationMode.Ordinal
                    RuntimeState.SetValue(Set.SqlAnsi, TRUE)
                    VAR seek := enabled .AND. optimize .AND. !disabled
                    CREATE CURSOR op_expr (Id I, Qty I, Price I, Code C(4), Stamp D, Opt I NULL)
                    INSERT INTO op_expr VALUES (1, 2, 5, "aB01", {^2025-01-01}, 1)
                    INSERT INTO op_expr VALUES (2, 3, 5, "ab02", {^2025-01-01}, NULL)
                    INSERT INTO op_expr VALUES (3, 5, 2, "cd03", {^2025-01-02}, 3)
                    INSERT INTO op_expr VALUES (4, 4, 5, "ef04", {^2025-01-03}, 4)
                    Check.True(DbCreateOrder("amount",, "Qty * Price"))
                    Check.True(DbCreateOrder("label",, "UPPER(LEFT(Code,2)) + DTOS(Stamp)"))
                    Check.True(DbCreateOrder("suffix",, "Code + 'x'"))
                    Check.True(DbCreateOrder("active",, "Qty > 3"))
                    Check.True(DbCreateOrder("tomorrow",, "Stamp + 1"))
                    Check.True(DbCreateOrder("optval",, "NVL(Opt, 0) + Id"))
                    OrdSetFocus(0)
                    RuntimeState.SqlTrustExpressionIndexes := FALSE
                    VerifyExpression("((e.Qty * e.Price)) = 10", seek, 1, 3)
                    VerifyExpression("15 <= qty*price", seek, 2, 4)
                    VerifyExpression("Qty*Price BETWEEN 11 AND 19", seek, 2)
                    VerifyExpression("Qty*Price IN (10, 10, 20)", seek, 1, 3, 4)
                    VerifyExpression("Qty*Price >= 15 AND Qty*Price < 20", seek, 2)
                    VerifyExpression("Qty*Price = 10 AND Id > 1", seek, 3)
                    VerifyExpression("Qty*Price = 15 OR Qty*Price = 20", seek, 2, 4)
                    VerifyExpression("Id = 4 OR Qty*Price = 15", FALSE, 2, 4)
                    VerifyExpression("Qty*Price = 9", seek)
                    VerifyExpression("Price * Qty = 10", FALSE, 1, 3)
                    VerifyExpression("Qty * (Price + 1) = 12", FALSE, 1)
                    VerifyExpression("upper(left(e.Code, 2))+dtos(e.Stamp) = 'AB20250101'", seek, 1, 2)
                    VerifyExpression("UPPER(LEFT(Code,2)) + DTOS(Stamp) LIKE 'AB%'", seek, 1, 2)
                    VerifyExpression("Code + 'x' = 'ab02x'", seek, 2)
                    VerifyExpression("Code + 'X' = 'ab02X'", FALSE, 2)
                    RuntimeState.SqlTrustExpressionIndexes := TRUE
                    VerifyExpression("(Qty > 3) = .T.", seek, 3, 4)
                    VerifyExpression("Stamp + 1 = {^2025-01-02}", seek, 1, 2)
                    RuntimeState.SqlTrustExpressionIndexes := FALSE
                    VerifyExpression("Qty*Price >= 9007199254740992.0", FALSE)
                    OrdDescend("amount",, TRUE)
                    VerifyExpression("Qty*Price = 10", seek, 1, 3)
                    VerifyExpression("Qty*Price > 10 AND Qty*Price <= 20", seek, 2, 4)
                    VerifyExpression("Qty*Price BETWEEN 20 AND 10", seek)
                    RuntimeState.FloatDelta := 0.01
                    VerifyExpression("Qty*Price = 15", FALSE, 2)
                    RuntimeState.FloatDelta := 0
                    VerifyExpression("NVL(Opt, 0) + Id = 2", FALSE, 1, 2)
                    RuntimeState.SetValue(Set.SqlAnsi, FALSE)
                    VerifyExpression("Code + 'x' = 'ab'", seek, 2)
                    VAR before := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
                    __SqlUpdate("UPDATE op_expr SET Qty = 7 WHERE Qty * Price = 10")
                    Check.Equal(2, (INT)_TALLY)
                    Check.Equal(seek, QueryOptimizerDiagnostic("ExpressionIndexSeeks") > before)
                    before := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
                    __SqlDelete("DELETE FROM op_expr WHERE Qty * Price = 14")
                    Check.Equal(1, (INT)_TALLY)
                    Check.Equal(seek, QueryOptimizerDiagnostic("ExpressionIndexSeeks") > before)
                    SET DELETED ON
                    VerifyExpression("Qty * Price > 10", seek, 1, 2, 4)
                FINALLY
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                    RuntimeState.CollationMode := mode
                    RuntimeState.SqlOptimizeExpressionIndexes := saved
                    RuntimeState.SqlTrustExpressionIndexes := trust
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD ExpressionIndexGuards() AS VOID
            WithOptimizer(FALSE, TRUE, { =>
                VAR saved := RuntimeState.SqlOptimizeExpressionIndexes
                VAR trust := RuntimeState.SqlTrustExpressionIndexes
                TRY
                    RuntimeState.SqlOptimizeExpressionIndexes := TRUE
                    PRIVATE exprOffset := 10
                    CREATE CURSOR op_expr (Id I, Code C(4))
                    INSERT INTO op_expr VALUES (1, "ab01")
                    INSERT INTO op_expr VALUES (2, "cd02")
                    Check.True(DbCreateOrder("mem",, "Id + exprOffset"))
                    Check.True(DbCreateOrder("customfn",, "TokenIndexTestUdf(Code)"))
                    Check.True(DbCreateOrder("stateful",, "Id + RECNO()"))
                    OrdCondSet("Id = 1", {|| FieldGet(1) == 1})
                    Check.True(DbCreateOrder("limited",, "Id * 2"))
                    OrdCondSet("!DELETED()", {|| !Deleted()})
                    Check.True(DbCreateOrder("visible",, "Id * 3"))
                    OrdCondSet()
                    OrdSetFocus(0)
                    exprOffset := 100
                    VerifyExpression("Id + exprOffset = 102", FALSE, 2)
                    VerifyExpression("TokenIndexTestUdf(Code) = 'ab01'", FALSE, 1)
                    RuntimeState.SqlTrustExpressionIndexes := TRUE
                    VerifyExpression("TokenIndexTestUdf(Code) = 'ab01'", TRUE, 1)
                    VerifyExpression("Id + RECNO() = 4", FALSE, 2)
                    VerifyExpression("Id * 2 = 4", FALSE, 2)
                    VerifyExpression("Id * 3 = 6", FALSE, 2)
                    SET DELETED ON
                    VerifyExpression("Id * 3 = 6", TRUE, 2)
                FINALLY
                    RuntimeState.SqlOptimizeExpressionIndexes := saved
                    RuntimeState.SqlTrustExpressionIndexes := trust
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD OpaqueExpressionIndex() AS VOID
            WithOptimizer(FALSE, TRUE, { =>
                VAR saved := RuntimeState.SqlOptimizeExpressionIndexes
                VAR trust := RuntimeState.SqlTrustExpressionIndexes
                TRY
                    CREATE CURSOR op_expr (Id I, Code C(4))
                    INSERT INTO op_expr VALUES (1, "ab01")
                    INSERT INTO op_expr VALUES (2, "cd02")
                    Check.True(DbCreateOrder("opaque",, "@@UPPER(Code)"))
                    OrdSetFocus(0)
                    VAR query := FoxEmbeddedSQL.ParseSqlSelect("SELECT Id FROM op_expr WHERE @@UPPER(Code) = 'CD02' INTO CURSOR op_out")
                    Check.IsType<SqlSimpleExpressionContext>(((SqlCompareExpressionContext)query:WhereClause):Left)
                    RuntimeState.SqlOptimizeExpressionIndexes := TRUE
                    FOREACH VAR enabled IN <LOGIC>{FALSE, TRUE, FALSE}
                        RuntimeState.SqlTrustExpressionIndexes := enabled
                        VAR before := QueryOptimizerDiagnostic("ExpressionIndexSeeks")
                        FoxEmbeddedSQL.ExecuteSelect(query)
                        VerifyTable(1, "Opaque key", TRUE, {{2}})
                        Check.Equal(enabled, QueryOptimizerDiagnostic("ExpressionIndexSeeks") > before)
                    NEXT
                FINALLY
                    RuntimeState.SqlOptimizeExpressionIndexes := saved
                    RuntimeState.SqlTrustExpressionIndexes := trust
                END TRY
            })
            RETURN

        [Theory, InlineData(FALSE, CollationMode.Ordinal), InlineData(FALSE, CollationMode.Windows), ;
            InlineData(FALSE, CollationMode.Unicode), InlineData(TRUE, CollationMode.Ordinal)];
        PUBLIC METHOD LikeCandidates(disabled AS LOGIC, mode AS CollationMode) AS VOID
            WithOptimizer(disabled, TRUE, { =>
                VAR saved := RuntimeState.CollationMode
                TRY
                    RuntimeState.CollationMode := mode
                    CREATE CURSOR op_like (id I, txt C(6))
                    INSERT INTO op_like VALUES (1, "AB")
                    INSERT INTO op_like VALUES (2, "abc")
                    INSERT INTO op_like VALUES (3, "ABC")
                    INDEX ON txt TAG bytxt
                    INDEX ON id TAG byid
                    SET ORDER TO 0
                    VAR seeks := QueryOptimizerDiagnostic("LikePrefixSeeks")
                    VAR sql := "SELECT id FROM op_like WHERE txt LIKE 'A%'"
                    __SqlSelect(sql + " ORDER BY id INTO CURSOR op_out")
                    VerifyTable(2, sql, TRUE, {{1}, {3}})
                    Check.Equal(!disabled .AND. mode == CollationMode.Ordinal, QueryOptimizerDiagnostic("LikePrefixSeeks") > seeks)
                    VerifyRows(sql + " AND id >= 3", 1)
                    VerifyRows("SELECT id FROM op_like WHERE id = 1 OR txt LIKE 'ABC%'", 2)
                    VerifyRows("SELECT id FROM op_like WHERE txt LIKE 'a%'", 1)
                    __SqlUpdate("UPDATE op_like SET id=id+10 WHERE txt LIKE 'A%'")
                    Check.Equal(2, (INT)_TALLY)
                    __SqlSelect("SELECT id FROM op_like ORDER BY id INTO CURSOR op_out")
                    VerifyTable(3, sql, TRUE, {{2}, {11}, {13}})
                FINALLY
                    RuntimeState.CollationMode := saved
                END TRY
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE, TRUE), InlineData(TRUE, TRUE, TRUE), InlineData(FALSE, TRUE, FALSE), ;
            InlineData(FALSE, FALSE, FALSE), InlineData(FALSE, FALSE, TRUE)];
        PUBLIC METHOD BitmapGuards(disabled AS LOGIC, memoryAlias AS LOGIC, optimize AS LOGIC) AS VOID
            WithOptimizer(disabled, optimize, { =>
                VAR source := IIF(memoryAlias, "m", "op_rows")
                CREATE CURSOR (source) (id I)
                FOR VAR n := 1 TO 8
                    DbAppend()
                    FieldPut(1, IIF(n <= 4, 77, 78))
                NEXT
                INDEX ON id TAG byid
                SET ORDER TO 0
                DbGoTo(3)
                PRIVATE id := 77
                // A physical M->id reads the memory variable on all eight rows.
                VAR seeks := QueryOptimizerIndexSeekCount()
                VAR negated := SqlOptimizationCount("NegatedBitmapPlans")
                VAR indexedOr := SqlOptimizationCount("IndexedOrPlans")
                VAR ordered := SqlOptimizationCount("IndexOrderedTopPlans")
                VAR fromClause := " p.id FROM " + source + " p"
                VAR prefix := "SELECT" + fromClause + " WHERE "
                VerifyRows(prefix + "NOT (p.id = 77)", IIF(memoryAlias, 0, 4))
                VerifyRows(prefix + "NOT (78 = p.id)", IIF(memoryAlias, 8, 4))
                VerifyRows(prefix + "p.id = 78 OR ABS(p.id) = 80", IIF(memoryAlias, 0, 4))
                VerifyRows(prefix + "78 = p.id OR ABS(p.id) = 80", IIF(memoryAlias, 0, 4))
                VerifyRows(prefix + "(ABS(p.id) + 1) = 78", IIF(memoryAlias, 8, 4))
                VerifyRows(prefix + "p.id = 77 OR p.id = 79", IIF(memoryAlias, 8, 4))
                VerifyRows(prefix + "p.id >= 78 ORDER BY p.id", IIF(memoryAlias, 0, 4))
                VerifyRows("SELECT TOP 1" + fromClause + " ORDER BY p.id DESC", IIF(memoryAlias, 8, 4))
                VAR enabled := optimize .AND. !memoryAlias .AND. !disabled
                Check.Equal(enabled, QueryOptimizerIndexSeekCount() > seeks)
                Check.Equal(enabled, SqlOptimizationCount("NegatedBitmapPlans") > negated)
                Check.Equal(enabled, SqlOptimizationCount("IndexedOrPlans") > indexedOr)
                Check.Equal(enabled, SqlOptimizationCount("IndexOrderedTopPlans") > ordered)
                DbSelectArea(source)
                Check.Equal(3, (INT)RecNo())
                Check.Equal(0, (INT)IndexOrd())
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(TRUE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, FALSE)];
        PUBLIC METHOD WriteCandidates(disabled AS LOGIC, memoryAlias AS LOGIC) AS VOID
            WithOptimizer(disabled, TRUE, { =>
                VAR source := IIF(memoryAlias, "m", "op_rows")
                CREATE CURSOR (source) (id I, hit I)
                FOR VAR key := 77 TO 78
                    DbAppend()
                    FieldPut(1, key)
                NEXT
                INDEX ON id TAG byid
                SET ORDER TO 0
                PRIVATE id := 77
                VAR expected := IIF(memoryAlias, 2, 1)
                VAR seeks := QueryOptimizerIndexSeekCount()
                __SqlUpdate("UPDATE " + source + " SET hit=1 WHERE id=77")
                Check.Equal(expected, (INT)_TALLY)
                __SqlDelete("DELETE FROM " + source + " WHERE id=77")
                Check.Equal(expected, (INT)_TALLY)
                Check.Equal(!disabled .AND. !memoryAlias, QueryOptimizerIndexSeekCount() > seeks)
                DbSelectArea(source)
                FOR VAR row := 1 TO 2
                    DbGoTo(row)
                    Check.Equal(IIF(row <= expected, 1, 0), (INT)FieldGet(2))
                    Check.Equal(row <= expected, Deleted())
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE, FALSE, TRUE), InlineData(FALSE, TRUE, TRUE), InlineData(TRUE, TRUE, TRUE), ;
            InlineData(FALSE, TRUE, FALSE)];
        PUBLIC METHOD MemoryAliasKeys(disabled AS LOGIC, indexed AS LOGIC, optimize AS LOGIC) AS VOID
            WithOptimizer(disabled, optimize, { =>
                CREATE CURSOR op_parent (id I)
                INSERT INTO op_parent VALUES (77)
                INSERT INTO op_parent VALUES (78)
                CREATE CURSOR m (id I)
                // Exceed the small join threshold. Every physical key differs from the variable.
                FOR VAR n := 1 TO 20
                    DbAppend()
                    FieldPut(1, 78)
                NEXT
                IF indexed
                    INDEX ON id TAG byid
                    SET ORDER TO 0
                ENDIF
                PRIVATE id := 77
                VAR sql := "SELECT p.id, COUNT(*) AS hits FROM op_parent p JOIN m c ON p.id = c.id GROUP BY p.id"
                __SqlSelect(sql + " INTO CURSOR op_out")
                VerifyTable(1, sql, TRUE, {{77,20}})
                sql := "SELECT p.id, COUNT(*) AS hits FROM m c JOIN op_parent p ON c.id = p.id GROUP BY p.id"
                __SqlSelect(sql + " INTO CURSOR op_out")
                VerifyTable(1, sql, TRUE, {{77,20}})
                VAR source := " FROM m c WHERE c.id = p.id)"
                sql := "SELECT p.id, (SELECT COUNT(*)" + source + " AS hits, EXISTS (SELECT c.id" + source + ;
                    " AS foundrow, p.id IN (SELECT c.id" + source + " AS present FROM op_parent p ORDER BY 1"
                __SqlSelect(sql + " INTO CURSOR op_out")
                VerifyTable(2, sql, TRUE, {{77,20,TRUE,TRUE}, {78,0,FALSE,FALSE}})
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(TRUE, TRUE), InlineData(FALSE, FALSE)];
        PUBLIC METHOD MixedCaseCorrelation(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithOptimizer(disabled, optimize, { =>
                CREATE CURSOR op_self (id I)
                INSERT INTO op_self VALUES (1)
                INSERT INTO op_self VALUES (2)
                INSERT INTO op_self VALUES (3)
                DbGoTo(2)
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                VAR scalar := SqlOptimizationCount("InMemoryScalarExecutions")
                VAR existsPlans := SqlOptimizationCount("InMemoryExistsExecutions")
                VAR lists := SqlOptimizationCount("InMemoryValueListExecutions")
                // Inequalities require independent outer and inner record positions.
                VAR sql := "SELECT p.id, (SELECT COUNT(*) FROM OP_SELF c WHERE c.id < p.id) AS fewer, " + ;
                    "EXISTS (SELECT c.id FROM Op_Self c WHERE p.id < c.id) AS later, " + ;
                    "1 IN (SELECT c.id FROM OP_self c WHERE c.id < p.id) AS prior FROM op_self p ORDER BY 1"
                __SqlSelect(sql + " INTO CURSOR op_out")
                VerifyTable(3, sql, TRUE, {{1,0,TRUE,FALSE}, {2,1,TRUE,TRUE}, {3,2,FALSE,TRUE}})
                VerifySqlOptimization("InMemoryScalarExecutions", scalar)
                VerifySqlOptimization("InMemoryExistsExecutions", existsPlans)
                VerifySqlOptimization("InMemoryValueListExecutions", lists)
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                DbSelectArea("op_self")
                Check.Equal(2, (INT)RecNo())
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(TRUE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, FALSE)];
        PUBLIC METHOD CurrencyComparison(disabled AS LOGIC, currencyFirst AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR op_outer (id I)
                INSERT INTO op_outer VALUES (1)
                CREATE CURSOR op_price (id I, price Y, amount B)
                INSERT INTO op_price VALUES (1, $1.00, 1.0)
                INSERT INTO op_price VALUES (2, $1.00, 1.0)
                INSERT INTO op_price VALUES (3, $1.00, 1.0)
                DbGoTo(3)
                FieldPut(3, Math.Pow(10.0, 35.0))
                INDEX ON id TAG byid
                SET ORDER TO 0
                DbGoTo(1)
                VAR predicate := IIF(currencyFirst, "price = amount", "amount = price")
                VAR sql := "SELECT id FROM op_price WHERE " + predicate
                VAR filtered := sql + " AND id = 1"
                VAR existsSql := "SELECT id FROM op_outer WHERE EXISTS (" + sql + ")"
                VAR scalar := "SELECT id FROM op_outer WHERE id = (" + sql + ")"
                IF currencyFirst
                    // A later filter or an early match must not hide row 3's overflow.
                    FOREACH VAR query IN <STRING>{filtered, existsSql, scalar}
                        Check.ThrowsAny<OverflowException>({ => __SqlSelect(query + " INTO CURSOR op_out") })
                        Check.False(Used("op_out"))
                        Check.Equal(1, (INT)RecNo())
                    NEXT
                ELSE
                    // The reverse comparison converts to Double and reaches the cardinality check.
                    VerifyRows(filtered, 1)
                    VerifyRows(existsSql, 1)
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(scalar + " INTO CURSOR op_scalar") })
                    Check.Contains("more than one record", failure:Message)
                    Check.False(Used("op_scalar"))
                ENDIF
                __SqlSelect("SELECT id FROM op_price WHERE id = 1 AND " + predicate + " INTO CURSOR op_out")
                VerifyTable(1, "The leading filter guards the conversion", TRUE, {{1}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
