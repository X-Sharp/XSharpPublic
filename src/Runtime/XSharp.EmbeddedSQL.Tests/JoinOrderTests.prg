USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS JoinOrderTests
        PRIVATE CONST Pair := "order_left a JOIN broad_rows b ON a.Grp = b.Bucket " AS STRING
        PRIVATE CONST Chain := Pair + "JOIN order_keys d ON d.Pick = b.Id" AS STRING

        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, work AS Action, compact := FALSE AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR saved := RuntimeState.Optimize
                TRY
                    SET OPTIMIZE ON
                    SET DELETED OFF
                    // Keep the same matches in the smaller Cartesian reference scan.
                    VAR small := disabled .OR. compact
                    CREATE CURSOR order_left (Aid I, Grp I, Marker I)
                    FOR VAR n := 1 TO IIF(small, 3, 300)
                        VAR id := IIF(small, 2 + (n - 1) * 100, n)
                        DbAppend()
                        FieldPut(1, id)
                        FieldPut(2, 1 + (id - 1) % 100)
                        FieldPut(3, id + 7)
                    NEXT
                    DbGoTo(2)
                    CREATE CURSOR order_keys (Pick I, Seq I, Score I NULL)
                    INSERT INTO order_keys VALUES (102, 1, .NULL.)
                    INSERT INTO order_keys VALUES (2, 2, 20)
                    INSERT INTO order_keys VALUES (2, 3, 30)
                    FOR VAR n := 4 TO IIF(small, 3, 16)
                        DbAppend()
                        FieldPut(1, -n)
                        FieldPut(2, n)
                    NEXT
                    DbGoTo(3)
                    CREATE CURSOR broad_rows (Id I, Bucket I)
                    FOR VAR n := 1 TO IIF(compact, 1024, IIF(disabled, 102, 3200))
                        DbAppend()
                        FieldPut(1, n)
                        FieldPut(2, 1 + (n - 1) % 100)
                    NEXT
                    INDEX ON Id TAG byid
                    OrdSetFocus(0)
                    DbGoTo(42)
                    work()
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, rows AS ARRAY, restore := FALSE AS LOGIC, driver := TRUE AS LOGIC) AS VOID
            VAR plans := SqlOptimizationCount("JoinReorders")
            VAR drivers := SqlOptimizationCount("JoinDriverChanges")
            VAR restores := SqlOptimizationCount("JoinOrderRestores")
            BroadRangeTests.VerifyRows(sql, rows)
            VAR active := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.True(SqlOptimizationCount("JoinReorders") - plans == IIF(active, 1, 0), sql)
            Check.Equal(IIF(active .AND. driver, 1, 0), SqlOptimizationCount("JoinDriverChanges") - drivers)
            Check.Equal(IIF(active .AND. restore, 1, 0), SqlOptimizationCount("JoinOrderRestores") - restores)
            RETURN

        [Fact];
        PUBLIC METHOD TemporarySpilledJoinRestoration() AS VOID
            WithRows(FALSE, { =>
                VAR memory := RuntimeState.SqlTemporaryIndexMemoryLimit
                TRY
                    RuntimeState.SqlTemporaryIndexMemoryLimit := 1
                    VAR before := SqlOptimizationCount("HashRowSpills")
                    Verify("SELECT a.Aid, b.Id, d.Seq FROM " + Chain, ;
                        {{2, 2, 2}, {2, 2, 3}, {2, 102, 1}, {102, 2, 2}, {102, 2, 3}, {102, 102, 1}, ;
                        {202, 2, 2}, {202, 2, 3}, {202, 102, 1}}, TRUE)
                    Check.True(SqlOptimizationCount("HashRowSpills") > before)
                FINALLY
                    RuntimeState.SqlTemporaryIndexMemoryLimit := memory
                END TRY
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DriverAndReplay(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                Verify("SELECT COUNT(*), CNT(d.Score) FROM " + Chain, {{9, 6}})
                Verify("SELECT CNT(*) FROM order_left x, broad_rows y, order_keys z " + ;
                    "WHERE z.Pick = y.Id AND y.Bucket = x.Grp AND z.Seq < x.Aid", {{7}})
                Verify("SELECT * FROM " + Chain + " WHERE a.Aid <= d.Seq", ;
                    {{2, 2, 9, 2, 2, 2, 2, 20}, {2, 2, 9, 2, 2, 2, 3, 30}}, TRUE)
                // Ties follow the original a,b,d order, even though d drives the physical join.
                LOCAL ties := {{2, 102, 1}, {102, 102, 1}, {202, 102, 1}, {2, 2, 2}, {2, 2, 3}, ;
                    {102, 2, 2}, {102, 2, 3}, {202, 2, 2}, {202, 2, 3}} AS ARRAY
                VAR sql := "SELECT a.Aid, b.Id, d.Seq FROM "
                Verify(sql + Chain + " ORDER BY b.Id DESC", ties, TRUE)
                VAR unqualified := "order_left a JOIN broad_rows b ON ((Bucket)) = Grp JOIN order_keys d ON (Id) = (Pick)"
                Verify(sql + unqualified + " ORDER BY b.Id DESC", ties, TRUE)
                VAR plans := SqlOptimizationCount("JoinReorders")
                BroadRangeTests.VerifyRows(sql + "FORCE " + Chain + " ORDER BY b.Id DESC", ties)
                BroadRangeTests.VerifyRows(sql + "FORCE " + unqualified + " ORDER BY b.Id DESC", ties)
                Check.Equal(plans, SqlOptimizationCount("JoinReorders"))
                // Replan after the forced order with a predicate that rejects every duplicate.
                BroadRangeTests.VerifyRows(sql + Chain + " WHERE a.Aid < d.Seq AND d.Seq < 2", {})
                Verify(sql + Chain + " ORDER BY b.Id DESC", ties, TRUE)
                DbSelectArea("order_left")
                Check.Equal(2, (INT)RecNo())
                DbSelectArea("order_keys")
                Check.Equal(3, (INT)RecNo())
            })
            RETURN

        [Fact];
        PUBLIC METHOD NarrowIndexedDriver() AS VOID
            WithRows(FALSE, { =>
                VAR sources := " FROM broad_rows b JOIN order_left a ON a.Grp = b.Bucket JOIN order_keys d ON b.Id = d.Pick"
                Verify("SELECT COUNT(*)" + sources, {{9}})
                Verify("SELECT b.Id, a.Aid, d.Seq" + sources + " WHERE a.Aid < 100", {{2, 2, 2}, {2, 2, 3}, {102, 2, 1}}, TRUE)
            })
            RETURN

        [Fact];
        PUBLIC METHOD FilteredDriver() AS VOID
            WithRows(FALSE, { =>
                DbSelectArea("order_keys")
                FOR VAR n := 17 TO 1600
                    DbAppend()
                    FieldPut(1, n)
                    FieldPut(2, n)
                NEXT
                INDEX ON Seq TAG byseq
                OrdSetFocus(0)
                DbSelectArea("broad_rows")
                // Only the bitmap makes this source small enough to drive the join.
                Verify("SELECT COUNT(*) FROM " + Chain + " WHERE d.Seq <= 3", {{9}})
                Verify("SELECT a.Aid, d.Seq FROM " + Chain + " AND d.Seq <= 2 WHERE a.Aid < 100", {{2, 2}, {2, 1}}, TRUE)
            })
            RETURN

        [Fact];
        PUBLIC METHOD LongerChains() AS VOID
            WithRows(FALSE, { =>
                CREATE CURSOR order_gate (Gid I)
                INSERT INTO order_gate VALUES (1)
                INSERT INTO order_gate VALUES (2)
                CREATE CURSOR order_end (Eid I)
                INSERT INTO order_end VALUES (2)
                DbSelectArea("broad_rows")
                VAR four := "SELECT COUNT(*) FROM " + Chain + " JOIN order_gate g ON g.Gid = d.Seq"
                Verify(four, {{6}})
                Verify(four + " JOIN order_end e ON g.Gid = e.Eid", {{3}})
            })
            RETURN

        [Fact];
        PUBLIC METHOD IndependentStep() AS VOID
            WithRows(FALSE, { =>
                CREATE CURSOR order_one (Code I)
                INSERT INTO order_one VALUES (9)
                DbSelectArea("broad_rows")
                VAR sql := "SELECT a.Aid, b.Id FROM " + Pair + "JOIN order_one s ON a.Marker = s.Code WHERE b.Id <= a.Aid"
                Verify(sql, {{2, 2}}, FALSE, FALSE)
                CREATE CURSOR order_one (Code I UNIQUE)
                INSERT INTO order_one VALUES (9)
                INSERT INTO order_one VALUES (10)
                Check.True((LOGIC)DbOrderInfo(XSharp.RDD.Enums.DbOrder_Info.DBOI_CANDIDATE, NIL, 1))
                OrdSetFocus(0)
                DbSelectArea("broad_rows")
                Verify(sql, {{2, 2}, {3, 3}}, FALSE, FALSE)

                // UNIQUE suppresses duplicate index entries but does not prove a single matching row.
                CREATE CURSOR order_dupes (Code I, Nth I)
                INSERT INTO order_dupes VALUES (209, 2)
                INSERT INTO order_dupes VALUES (209, 1)
                INDEX ON Code TAG onecode UNIQUE
                OrdSetFocus(0)
                DbSelectArea("broad_rows")
                BroadRangeTests.VerifyRows("SELECT b.Id, s.Nth FROM " + Pair + ;
                    "JOIN order_dupes s ON s.Code = a.Marker WHERE b.Id <= a.Aid", ;
                    {{2, 2}, {2, 1}, {102, 2}, {102, 1}, {202, 2}, {202, 1}})
            })
            RETURN

        [Fact];
        PUBLIC METHOD OrderSensitiveQueries() AS VOID
            VAR compact := UseCompactSqlFixture(TRUE)
            WithRows(FALSE, { =>
                // Prove the unguarded query still qualifies for reordering.
                Verify("SELECT COUNT(*) FROM " + Chain, {{9}})
                VAR plans := SqlOptimizationCount("JoinReorders")
                BroadRangeTests.VerifyRows("SELECT TOP 1 a.Aid FROM " + Chain + " ORDER BY a.Aid", {{2}, {2}, {2}})
                BroadRangeTests.VerifyRows("SELECT DISTINCT b.Id FROM " + Chain + " ORDER BY b.Id", {{2}, {102}})
                BroadRangeTests.VerifyRows("SELECT b.Id, COUNT(*) FROM " + Chain + " GROUP BY b.Id ORDER BY b.Id", {{2, 6}, {102, 3}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM " + Chain + " WHERE SqlVolatileProbe(d.Seq) = 2", {{3}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM " + Pair + "LEFT JOIN order_keys d ON d.Pick = b.Id", {{IIF(compact, 36, 9603)}})
                VAR sql := "SELECT COUNT(*) FROM " + Chain
                SET DELETED ON
                BroadRangeTests.VerifyRows(sql, {{9}})
                SET DELETED OFF
                SET OPTIMIZE OFF
                BroadRangeTests.VerifyRows(sql, {{9}})
                SET OPTIMIZE ON
                OrdDescend("byid",, TRUE)
                BroadRangeTests.VerifyRows(sql, {{9}})
                OrdDescend("byid",, FALSE)
                // Reversing the second edge would expose an unsupported order on the first.
                DbSelectArea("order_left")
                INDEX ON Grp TAG bygrp
                OrdDescend("bygrp",, TRUE)
                OrdSetFocus(0)
                DbSelectArea("broad_rows")
                BroadRangeTests.VerifyRows(sql, {{9}})
                Check.Equal(plans, SqlOptimizationCount("JoinReorders"))
            }, compact)
            RETURN

        [Fact];
        PUBLIC METHOD RestoreLimit() AS VOID
            WithRows(FALSE, { =>
                // Sixteen reversed keys match 256 rows each. One additional match forces a full retry.
                UPDATE order_left SET Grp = IIF(Aid <= 256, 1, IIF(Aid = 257, 2, 0))
                UPDATE order_keys SET Pick = 1 + (16 - Seq) * 100
                FOR VAR size := 4096 TO 4097
                    IF size == 4097
                        INSERT INTO order_keys VALUES (2, 17, 0)
                    ENDIF
                    VAR restores := SqlOptimizationCount("JoinOrderRestores")
                    VAR fallbacks := SqlOptimizationCount("JoinOrderFallbacks")
                    VAR sql := "SELECT a.Aid, b.Id, d.Seq FROM " + Chain
                    __SqlSelect(sql + " INTO CURSOR order_out")
                    Check.Equal(size, (INT)_TALLY)
                    VerifyTable((DWORD)size, sql)
                    DbGoTop()
                    FOR VAR n := 1 TO size
                        VAR offset := (n - 1) % 16
                        Check.Equal(1 + ((n - 1) >> 4), (INT)FieldGet(1))
                        Check.Equal(IIF(n == 4097, 2, 1 + offset * 100), (INT)FieldGet(2))
                        Check.Equal(IIF(n == 4097, 17, 16 - offset), (INT)FieldGet(3))
                        DbSkip()
                    NEXT
                    DbCloseArea()
                    Check.Equal(4097 - size, SqlOptimizationCount("JoinOrderRestores") - restores)
                    Check.Equal(size - 4096, SqlOptimizationCount("JoinOrderFallbacks") - fallbacks)
                NEXT
            })
            RETURN
    END CLASS
END NAMESPACE
