USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS JoinKeyFilterTests
        PRIVATE CONST CountJoin := "SELECT COUNT(*) FROM broad_rows b INNER JOIN probe_keys k ON " AS STRING

        PRIVATE STATIC METHOD CreateKeys() AS VOID
            CREATE CURSOR probe_keys (Seq I, Id I NULL, DayKey D NULL, Qty N(8,2) NULL)
            // Deliberately unsorted, with a duplicate, a miss and a NULL.
            FOREACH VAR key IN <INT>{2, 100, 2, 7, -1, 0, 8}
                DbAppend()
                FieldPut(1, (INT)RecNo())
                IF key == 0
                    FieldPut(2, NULL)
                    FieldPut(3, NULL)
                    FieldPut(4, NULL)
                ELSE
                    FieldPut(2, key)
                    FieldPut(3, SToD("20231231") + key)
                    FieldPut(4, key)
                ENDIF
            NEXT
            INDEX ON Seq TAG byseq
            OrdSetFocus(0)
            DbGoTo(3)
            DbSelectArea("broad_rows")
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, probes := 5 AS INT, candidates := 4 AS INT) AS VOID
            VAR filters := SqlOptimizationCount("JoinKeyFilters")
            VAR seeks := SqlOptimizationCount("JoinKeyProbes")
            VAR rows := SqlOptimizationCount("JoinKeyCandidates")
            VAR fallbacks := SqlOptimizationCount("JoinKeyFallbacks")
            BroadRangeTests.VerifyRows(sql, expected)
            VAR active := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.True(SqlOptimizationCount("JoinKeyFilters") - filters == IIF(active, 1, 0), sql)
            Check.Equal(IIF(active, probes, 0), SqlOptimizationCount("JoinKeyProbes") - seeks)
            Check.Equal(IIF(active, candidates, 0), SqlOptimizationCount("JoinKeyCandidates") - rows)
            Check.Equal(fallbacks, SqlOptimizationCount("JoinKeyFallbacks"))
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD PreserveJoinOrder(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                OrdDescend("bytwin",, TRUE)
                OrdSetFocus(0)
                DbGoTo(0)
                // Twin = 2 yields two left records and two matching right records for each.
                Verify("SELECT b.Id, k.Seq FROM broad_rows b INNER JOIN probe_keys k ON k.Id = b.Twin", ;
                    {{100, 2}, {8, 7}, {7, 4}, {2, 1}, {2, 3}, {1, 1}, {1, 3}}, 5, 5)
                // Intersect both WHERE bitmaps and still check the residual comparison per pair.
                Verify("SELECT b.Id, k.Seq FROM broad_rows b, probe_keys k " + ;
                    "WHERE k.Seq <= 6 AND b.Twin = k.Id AND b.Id > 1 AND b.Id > k.Seq", ;
                    {{100, 2}, {7, 4}, {2, 1}}, 4, 3)
                Verify(CountJoin + "b.Id = k.Id AND b.Id > k.Seq", {{4}})
                Verify(CountJoin + "b.Id = k.Id WHERE k.Seq = 5", {{0}}, 1, 0)
                Verify(CountJoin + "b.Id = k.Id WHERE k.Seq = 6", {{0}}, 0, 0)
                VAR filters := SqlOptimizationCount("JoinKeyFilters")
                VAR joins := SqlOptimizationCount("IndexJoins")
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM probe_keys k INNER JOIN broad_rows b ON b.Id = k.Id", {{5}})
                VerifySqlOptimization("IndexJoins", joins)
                Check.Equal(filters, SqlOptimizationCount("JoinKeyFilters"))
                DbSelectArea("probe_keys")
                Check.Equal(3, (INT)RecNo())
                Check.Equal(0, (INT)OrdNumber())
            }, 1025, TRUE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD StreamingMiddleIndex(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateStreamingKeys()
                VAR streams := SqlOptimizationCount("StreamingMultiTableJoins")
                VAR skips := SqlOptimizationCount("JoinKeySkips")
                // Both prefixes visit the even IDs. The first middle row (1024) misses.
                Verify("SELECT p.Id AS LeadId, b.Id, k.Seq FROM prefix_rows p INNER JOIN broad_rows b ON p.Flag = b.Extra " + ;
                    "INNER JOIN probe_keys k ON b.Twin = k.Id AND p.Id <> k.Seq", ;
                    {{4, 100, 2}, {4, 8, 7}, {4, 2, 1}, {4, 2, 3}, {2, 8, 7}, {2, 2, 1}, {2, 2, 3}}, 5, 5)
                VerifySqlOptimization("StreamingMultiTableJoins", streams)
                VAR skipped := SqlOptimizationCount("JoinKeySkips") - skips
                Check.True(IIF(disabled, skipped == 0, skipped >= 500))
                SET OPTIMIZE OFF
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM prefix_rows p INNER JOIN broad_rows b ON p.Flag = b.Extra " + ;
                    "INNER JOIN probe_keys k ON b.Twin = k.Id", {{8}})
                Check.Equal(skipped, SqlOptimizationCount("JoinKeySkips") - skips)
            }, 1024, TRUE)
            RETURN

        PRIVATE STATIC METHOD CreateStreamingKeys() AS VOID
            CREATE CURSOR prefix_rows (Id I, Flag I)
            INSERT INTO prefix_rows VALUES (4, 0)
            INSERT INTO prefix_rows VALUES (2, 0)
            CreateKeys()
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD StreamingHashIntersection(disabled AS LOGIC) AS VOID
            VAR rows := IIF(UseCompactSqlFixture(disabled), 128, 1024)
            BroadRangeTests.WithRows(disabled, { =>
                VAR hot := rows >> 1
                DbGoTo(hot)
                CREATE CURSOR fanout_rows (Id I NULL, Seq I)
                FOR VAR n := 1 TO 16
                    INSERT INTO fanout_rows VALUES (n, n)
                NEXT
                INSERT INTO fanout_rows VALUES (2, 17)
                INSERT INTO fanout_rows VALUES (m.rows, 18)
                INSERT INTO fanout_rows VALUES (m.rows, 19)
                INSERT INTO fanout_rows VALUES (.NULL., 20)
                CreateStreamingKeys()
                VAR intersections := SqlOptimizationCount("JoinHashIntersections")
                VAR probes := SqlOptimizationCount("JoinKeyProbes")
                VAR fallbacks := SqlOptimizationCount("JoinKeyFallbacks")
                VAR skips := SqlOptimizationCount("JoinFanoutSkips")
                VAR sources := " FROM FORCE broad_rows b JOIN fanout_rows f ON b.Id = f.Id JOIN probe_keys k ON k.Id = b.Id"
                // The first key misses. Keep both duplicate lists for Id = 2 in their original order.
                BroadRangeTests.VerifyRows("SELECT b.Id, f.Seq AS FirstSeq, k.Seq" + sources, ;
                    {{8, 8, 7}, {7, 7, 4}, {2, 2, 1}, {2, 2, 3}, {2, 17, 1}, {2, 17, 3}})
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("JoinFanoutSkips") - skips)
                // The 512 records for Twin = 2 exceed the CDX traversal budget.
                __SqlUpdate(i"UPDATE broad_rows SET Twin = IIF(Id <= {hot}, 2, Id)")
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM FORCE broad_rows b, fanout_rows f, probe_keys k " + ;
                    "WHERE b.Twin = f.Id AND b.Twin = k.Id", {{rows * 2}})
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("JoinHashIntersections") - intersections)
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM FORCE broad_rows b, fanout_rows f, probe_keys k " + ;
                    "WHERE (Twin) = f.Id AND (k.Id) = ((Twin))", {{rows * 2}})
                Check.Equal(IIF(disabled, 0, 3), SqlOptimizationCount("JoinHashIntersections") - intersections)
                Check.Equal(probes, SqlOptimizationCount("JoinKeyProbes"))
                Check.Equal(fallbacks, SqlOptimizationCount("JoinKeyFallbacks"))

                // p.Id and b.Id belong to different sources. The missing key 4 must not exclude p.
                intersections := SqlOptimizationCount("JoinHashIntersections")
                Verify("SELECT COUNT(*) FROM FORCE broad_rows b JOIN prefix_rows p ON b.Extra = p.Flag " + ;
                    "JOIN fanout_rows f ON p.Id = f.Id JOIN probe_keys k ON b.Id = k.Id", {{12}})
                Check.Equal(intersections, SqlOptimizationCount("JoinHashIntersections"))
            }, rows)
            RETURN

        [Theory, InlineData(FALSE, 4096), InlineData(TRUE, 65536), InlineData(TRUE, 4096), InlineData(TRUE, 1)];
        PUBLIC METHOD StreamingHashIntersectionStorage(disk AS LOGIC, budget AS INT) AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                VAR saved := RuntimeState.SqlOptimizeTemporaryDiskIndexes
                VAR memory := RuntimeState.SqlTemporaryIndexMemoryLimit
                TRY
                    RuntimeState.SqlOptimizeTemporaryDiskIndexes := disk
                    RuntimeState.SqlTemporaryIndexMemoryLimit := budget
                    SELECT Id FROM broad_rows INTO CURSOR wide_keys READWRITE
                    INSERT INTO wide_keys VALUES (2)
                    CreateKeys()
                    VAR intersections := SqlOptimizationCount("JoinHashIntersections")
                    VAR spills := SqlOptimizationCount("HashPartitionSpills")
                    BroadRangeTests.VerifyRows("SELECT b.Id, k.Seq FROM FORCE broad_rows b JOIN wide_keys w ON b.Id = w.Id " + ;
                        "JOIN probe_keys k ON b.Id = k.Id", {{100, 2}, {8, 7}, {7, 4}, {2, 1}, {2, 3}, {2, 1}, {2, 3}})
                    VAR spilled := disk .AND. budget <= 4096
                    Check.Equal(spilled, SqlOptimizationCount("HashPartitionSpills") > spills)
                    Check.Equal(intersections + 1, SqlOptimizationCount("JoinHashIntersections"))
                FINALLY
                    RuntimeState.SqlTemporaryIndexMemoryLimit := memory
                    RuntimeState.SqlOptimizeTemporaryDiskIndexes := saved
                END TRY
            }, 128)
            RETURN

        [Fact];
        PUBLIC METHOD StreamingHashIntersectionLimits() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CREATE CURSOR wide_keys (Id I)
                FOR VAR n := 1 TO 127
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                SELECT Id FROM wide_keys WHERE Id <= 64 INTO CURSOR small_keys READWRITE
                VAR sql := "SELECT COUNT(*) FROM FORCE broad_rows b JOIN wide_keys w ON b.Id = w.Id JOIN small_keys k ON b.Id = k.Id"
                VAR intersections := SqlOptimizationCount("JoinHashIntersections")
                DbSelectArea("broad_rows")
                DbGoTop()
                BroadRangeTests.VerifyRows(sql, {{8}})
                Check.Equal(intersections, SqlOptimizationCount("JoinHashIntersections"))
                // Exactly half the earlier key count and exactly 64 later keys.
                INSERT INTO wide_keys VALUES (128)
                DbSelectArea("broad_rows")
                BroadRangeTests.VerifyRows(sql, {{8}})
                Check.Equal(intersections + 1, SqlOptimizationCount("JoinHashIntersections"))
                INSERT INTO wide_keys VALUES (129)
                INSERT INTO wide_keys VALUES (130)
                INSERT INTO small_keys VALUES (65)
                DbSelectArea("broad_rows")
                BroadRangeTests.VerifyRows(sql, {{8}})
                Check.Equal(intersections + 1, SqlOptimizationCount("JoinHashIntersections"))
            }, 8)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD StreamingFanoutMiss(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                SET OPTIMIZE ON
                SET DELETED OFF
                CREATE CURSOR broad_rows (Id I NULL, Flag I)
                INSERT INTO broad_rows VALUES (.NULL., 0)
                INSERT INTO broad_rows VALUES (2, 0)
                INSERT INTO broad_rows VALUES (7, 0)
                INSERT INTO broad_rows VALUES (2, 0)
                INSERT INTO broad_rows VALUES (99, 0)
                CREATE CURSOR bridge_rows (Id I, Flag I)
                INSERT INTO bridge_rows VALUES (1, 0)
                INSERT INTO bridge_rows VALUES (2, 0)
                CreateStreamingKeys()
                VAR skips := SqlOptimizationCount("JoinFanoutSkips")
                VAR tail := " JOIN bridge_rows c ON p.Flag = c.Flag JOIN probe_keys k ON b.Id = k.Id"
                // Both intervening steps have a sibling. A rejected residual for p.Id = 4 still allows p.Id = 2.
                BroadRangeTests.VerifyRows("SELECT b.Id, c.Id AS OtherId, k.Seq FROM FORCE broad_rows b " + ;
                    "JOIN prefix_rows p ON b.Flag = p.Flag" + tail + " AND p.Id < k.Seq", ;
                    {{2, 1, 3}, {2, 2, 3}, {7, 1, 4}, {7, 2, 4}, {2, 1, 3}, {2, 2, 3}})
                Check.Equal(IIF(disabled, 0, 4), SqlOptimizationCount("JoinFanoutSkips") - skips)
                skips := SqlOptimizationCount("JoinFanoutSkips")
                // The only left tuple to reach the final join starts on the last driver record.
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM FORCE broad_rows b JOIN prefix_rows p " + ;
                    "ON b.Flag = p.Flag AND b.Id > 90" + tail, {{0}})
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("JoinFanoutSkips") - skips)
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD StreamingDriverIndex(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateStreamingKeys()
                OrdDescend("bytwin",, TRUE)
                OrdSetFocus(0)
                VAR skips := SqlOptimizationCount("JoinKeySkips")
                VAR sources := " FROM FORCE broad_rows b JOIN prefix_rows p ON b.Extra = p.Flag JOIN probe_keys k ON "
                // The first tuple consumes two driving records. Its key misses.
                Verify("SELECT b.Id, p.Id AS LeadId, k.Seq" + sources + "k.Id = b.Twin AND p.Id <> k.Seq", ;
                    {{100, 4, 2}, {8, 4, 7}, {8, 2, 7}, {2, 4, 1}, {2, 4, 3}, {2, 2, 1}, {2, 2, 3}}, 5, 5)
                Check.Equal(IIF(disabled, 0, 1027 - 2 - 5), SqlOptimizationCount("JoinKeySkips") - skips)
                // Rev = 2 hits on the first tuple. Finish both prefixes without replaying it.
                Verify("SELECT b.Rev, p.Id AS LeadId, k.Seq FROM FORCE broad_rows b, prefix_rows p, probe_keys k " + ;
                    "WHERE b.Extra = p.Flag AND b.Rev = k.Id", ;
                    {{2, 4, 1}, {2, 4, 3}, {2, 2, 1}, {2, 2, 3}, {8, 4, 7}, {8, 2, 7}, {100, 4, 2}, {100, 2, 2}})
                skips := SqlOptimizationCount("JoinKeySkips")
                // The tag also finds IDs 1 and 2, which the driver's WHERE bitmap excluded.
                Verify("SELECT COUNT(*)" + sources + "b.Twin = k.Id WHERE b.Id > 3", {{4}}, 5, 5)
                Check.Equal(IIF(disabled, 0, 1024 - 2 - 3), SqlOptimizationCount("JoinKeySkips") - skips)
                Verify("SELECT COUNT(*)" + sources + "b.Id = k.Id WHERE k.Seq = 5", {{0}}, 1, 0)
                Verify("SELECT COUNT(*)" + sources + "b.Id = k.Id WHERE k.Seq = 6", {{0}}, 0, 0)
            }, 1027, TRUE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD StreamingEarlierIndex(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateStreamingKeys()
                CREATE CURSOR bridge_rows (Id I, Flag I)
                INSERT INTO bridge_rows VALUES (2, 0)
                INSERT INTO bridge_rows VALUES (8, 0)
                CREATE CURSOR tail_rows (Id I)
                INSERT INTO tail_rows VALUES (2)
                DbSelectArea("broad_rows")
                VAR prefix := "SELECT COUNT(*) FROM FORCE prefix_rows p JOIN broad_rows b ON p.Flag = b.Extra "
                VAR bridge := "JOIN bridge_rows c ON p.Flag = c.Flag "
                VAR keys := "JOIN probe_keys k ON b.Twin = k.Id "
                VAR skips := SqlOptimizationCount("JoinKeySkips")
                Verify(prefix + bridge + keys, {{16}}, 5, 5)
                VerifySqlOptimization("JoinKeySkips", skips)
                Verify(prefix + bridge + "JOIN tail_rows t ON c.Id = t.Id " + keys + "AND p.Id <> k.Seq", {{7}}, 5, 5)
                // Keep the installed filter when a second join targets b.
                Verify(prefix + keys + "JOIN bridge_rows c ON b.Id = c.Id", {{6}}, 5, 5)
                // The pruned driving list is now too small for a second probe.
                Verify("SELECT COUNT(*) FROM FORCE broad_rows b JOIN prefix_rows p ON b.Extra = p.Flag " + ;
                    keys + "JOIN bridge_rows c ON b.Id = c.Id", {{6}}, 5, 5)
                // The adjacent join has reserved miss caching before the first odd ID misses.
                VAR probes := SqlOptimizationCount("JoinKeyProbes")
                skips := SqlOptimizationCount("JoinKeySkips")
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM prefix_rows p JOIN broad_rows b ON p.Flag <= b.Extra " + ;
                    "JOIN bridge_rows c ON b.Extra = c.Flag " + keys, {{16}})
                Check.Equal(probes, SqlOptimizationCount("JoinKeyProbes"))
                Check.Equal(IIF(disabled, 0, 512), SqlOptimizationCount("JoinKeySkips") - skips)
            }, 1024, TRUE)
            RETURN

        [Fact];
        PUBLIC METHOD StreamingFilterBoundaries() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CreateStreamingKeys()
                CREATE CURSOR tail_rows (Id I)
                INSERT INTO tail_rows VALUES (2)
                DbSelectArea("broad_rows")
                VAR probes := SqlOptimizationCount("JoinKeyProbes")
                VAR buffered := SqlOptimizationCount("BufferedJoinRows")
                VAR sources := " FROM FORCE broad_rows b JOIN prefix_rows p ON b.Extra = p.Flag "
                VAR keys := "JOIN probe_keys k ON b.Twin = k.Id"
                VAR replay := "SELECT COUNT(*)" + sources + "JOIN probe_keys k ON p.Id = k.Seq JOIN tail_rows t ON b.Id = t.Id"
                BroadRangeTests.VerifyRows(replay, {{2}})
                VerifySqlOptimization("BufferedJoinRows", buffered)
                buffered := SqlOptimizationCount("BufferedJoinRows")
                DbSelectArea("probe_keys")
                OrdDescend("byseq",, TRUE)
                OrdSetFocus(0)
                DbSelectArea("broad_rows")
                // A descending index materializes the prefix instead of buffering it.
                BroadRangeTests.VerifyRows(replay, {{2}})
                Check.Equal(buffered, SqlOptimizationCount("BufferedJoinRows"))
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM broad_rows b JOIN prefix_rows p ON b.Extra > p.Id " + keys, {{0}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*)" + sources + "LEFT " + keys, {{1026}})
                BroadRangeTests.VerifyRows("SELECT TOP 1 b.Id" + sources + keys + " ORDER BY b.Id DESC", {{100}, {100}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*)" + sources + keys + " WHERE SqlVolatileProbe(b.Id) > 2", {{4}})
                Check.Equal(probes, SqlOptimizationCount("JoinKeyProbes"))

                UPDATE broad_rows SET Twin = IIF(Id <= 128, 2, 0)
                VAR sql := "SELECT COUNT(*)" + sources + keys
                Verify(sql, {{256}}, 5, 128)
                // One additional indexed record exceeds the scan budget. Discard all partial results.
                DbGoTo(895)
                FieldPut(3, 2)
                DbGoTo(512)
                VAR fallbacks := SqlOptimizationCount("JoinKeyFallbacks")
                BroadRangeTests.VerifyRows(sql, {{260}})
                Check.Equal(fallbacks + 1, SqlOptimizationCount("JoinKeyFallbacks"))
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD StreamingFilterChain(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateStreamingKeys()
                CREATE CURSOR tail_rows (Id I)
                INSERT INTO tail_rows VALUES (2)
                DbSelectArea("broad_rows")
                VAR chain := "SELECT p.Id AS LeadId, b.Id, k.Seq FROM FORCE prefix_rows p " + ;
                    "JOIN broad_rows b ON p.Flag = b.Extra JOIN probe_keys k ON b.Twin = k.Id JOIN tail_rows t ON "
                // Filter b by the keys from k. Neither a rejected residual nor a miss on p can exclude k for the next prefix.
                Verify(chain + "k.Id = t.Id AND p.Id <= t.Id", {{2, 2, 1}, {2, 2, 3}}, 5, 5)
                Verify(chain + "p.Id = t.Id", {{2, 100, 2}, {2, 8, 7}, {2, 2, 1}, {2, 2, 3}}, 5, 5)
                // Move the indexed source one step later.
                Verify("SELECT COUNT(*) FROM prefix_rows p JOIN tail_rows t ON p.Id >= t.Id " + ;
                    "JOIN broad_rows b ON p.Flag = b.Extra JOIN probe_keys k ON b.Twin = k.Id", {{8}}, 5, 5)
            }, 1024, TRUE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD StreamingMiddleMisses(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                SET OPTIMIZE ON
                SET DELETED OFF
                CREATE CURSOR broad_rows (Id I, Twin I NULL, Extra I)
                INSERT INTO broad_rows VALUES (1, 99, 0)
                INSERT INTO broad_rows VALUES (2, 2, 0)
                INSERT INTO broad_rows VALUES (3, .NULL., 0)
                INSERT INTO broad_rows VALUES (4, 7, 0)
                INSERT INTO broad_rows VALUES (5, 2, 0)
                CreateStreamingKeys()
                VAR streams := SqlOptimizationCount("StreamingMultiTableJoins")
                VAR skips := SqlOptimizationCount("JoinKeySkips")
                VAR sources := " FROM prefix_rows p, broad_rows b, probe_keys k WHERE p.Flag = b.Extra AND "
                // A failed residual on middle row 4 must not hide the match for the next prefix.
                BroadRangeTests.VerifyRows("SELECT p.Id AS LeadId, b.Id, k.Seq" + sources + "b.Twin = k.Id AND p.Id <> k.Seq", ;
                    {{4, 2, 1}, {4, 2, 3}, {4, 5, 1}, {4, 5, 3}, ;
                     {2, 2, 1}, {2, 2, 3}, {2, 4, 4}, {2, 5, 1}, {2, 5, 3}})
                VerifySqlOptimization("StreamingMultiTableJoins", streams)
                VerifySqlOptimization("JoinKeySkips", skips)
                skips := SqlOptimizationCount("JoinKeySkips")
                // The first prefix misses every final key. The second matches twice per middle row.
                BroadRangeTests.VerifyRows("SELECT COUNT(*)" + sources + "p.Id = k.Id", {{10}})
                BroadRangeTests.VerifyRows("SELECT TOP 1 b.Id, p.Id AS LeadId, k.Seq" + sources + ;
                    "b.Twin = k.Id ORDER BY b.Id, p.Id, k.Seq", {{2, 2, 1}})
                SET DELETED ON
                BroadRangeTests.VerifyRows("SELECT COUNT(*)" + sources + "b.Twin = k.Id", {{10}})
                Check.Equal(skips, SqlOptimizationCount("JoinKeySkips"))
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TypedKeys(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                Verify(CountJoin + "b.MaybeId = k.Id", {{4}}, 5, 3)
                Verify(CountJoin + "b.DayKey = k.DayKey", {{5}})
                DbGoTo(1019)
                FieldPut(5, -7.25)
                DbSelectArea("probe_keys")
                DbGoTo(4)
                FieldPut(4, -7.25)
                DbSelectArea("broad_rows")
                DbGoTo(512)
                Verify(CountJoin + "b.Qty = k.Qty", {{5}})
                VAR filters := SqlOptimizationCount("JoinKeyFilters")
                RuntimeState.FloatDelta := 0.01
                BroadRangeTests.VerifyRows(CountJoin + "b.Qty = k.Qty", {{5}})
                RuntimeState.FloatDelta := 0

                // Empty dates and signed zero cannot be dropped from the hash join.
                DbGoTo(1)
                FieldPut(5, 0)
                FieldPut(7, SToD(""))
                DbSelectArea("probe_keys")
                DbGoTo(5)
                FieldPut(3, SToD(""))
                FieldPut(4, 0)
                DbGoTo(3)
                DbSelectArea("broad_rows")
                DbGoTo(512)
                BroadRangeTests.VerifyRows(CountJoin + "b.DayKey = k.DayKey", {{6}})
                BroadRangeTests.VerifyRows(CountJoin + "b.Qty = k.Qty", {{6}})
                Check.Equal(filters, SqlOptimizationCount("JoinKeyFilters"))
            })
            RETURN

        [Theory, InlineData(1024, 32), InlineData(2048, 64), InlineData(4096, 64)];
        PUBLIC METHOD DistinctKeyLimit(size AS INT, limit AS INT) AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CREATE CURSOR probe_keys (Id I)
                FOR VAR n := 1 TO limit + 1
                    DbAppend()
                    FieldPut(1, IIF(n == 1, 1, n - 1))
                NEXT
                CREATE CURSOR one_row (Id I)
                INSERT INTO one_row VALUES (1)
                DbSelectArea("broad_rows")
                VAR sql := CountJoin + "b.Id = k.Id"
                VAR stream := "SELECT COUNT(*) FROM broad_rows b JOIN one_row p ON b.Id >= p.Id JOIN probe_keys k ON b.Id = k.Id"
                Verify(sql, {{limit + 1}}, limit, limit)
                Verify(stream, {{limit + 1}}, limit, limit)
                DbSelectArea("probe_keys")
                DbAppend()
                FieldPut(1, limit + 1)
                DbSelectArea("broad_rows")
                VAR probes := SqlOptimizationCount("JoinKeyProbes")
                BroadRangeTests.VerifyRows(sql, {{limit + 2}})
                BroadRangeTests.VerifyRows(stream, {{limit + 2}})
                Check.Equal(probes, SqlOptimizationCount("JoinKeyProbes"))
            }, size)
            RETURN

        [Fact];
        PUBLIC METHOD IncompleteTagsAndRelations() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CreateKeys()
                VAR probes := SqlOptimizationCount("JoinKeyProbes")
                INDEX ON Extra TAG part FOR Extra = 0
                INDEX ON Extra TAG single UNIQUE
                OrdSetFocus(0)
                BroadRangeTests.VerifyRows(CountJoin + "b.Extra = k.Seq", {{512}})
                OrdSetFocus("byid")
                OrdScope(0, 10)
                OrdSetFocus(0)
                BroadRangeTests.VerifyRows(CountJoin + "b.Id = k.Id", {{5}})
                OrdSetFocus("byid")
                Check.Equal(10, (INT)OrdScope(0))
                OrdScope(0, NIL)
                OrdSetFocus(0)
                CREATE CURSOR key_child (Id I)
                INSERT INTO key_child VALUES (1)
                INDEX ON Id TAG keyid
                DbSelectArea("broad_rows")
                Check.True(DbSetRelation("key_child", {|| 1}, "1"))
                BroadRangeTests.VerifyRows(CountJoin + "b.Id = k.Id", {{5}})
                DbClearRelation()
                Check.Equal(probes, SqlOptimizationCount("JoinKeyProbes"))
            }, 1024)
            RETURN

        [Fact];
        PUBLIC METHOD Eligibility() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CreateKeys()
                VAR sql := CountJoin + "b.Id = k.Id"
                VAR filters := SqlOptimizationCount("JoinKeyFilters")
                BroadRangeTests.VerifyRows(sql + " WHERE b.Id > 1", {{5}})
                BroadRangeTests.VerifyRows(sql + " AND b.Rev = k.Seq", {{0}})
                BroadRangeTests.VerifyRows(sql + " WHERE SqlVolatileProbe(b.Id) > 2", {{3}})
                BroadRangeTests.VerifyRows(CountJoin + "b.Id = k.Qty", {{5}})
                BroadRangeTests.VerifyRows(CountJoin + "b.Extra = k.Id", {{0}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM broad_rows b CROSS JOIN probe_keys k WHERE b.Id = k.Id", {{5}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM broad_rows b LEFT JOIN probe_keys k ON b.Id = k.Id", {{1025}})
                BroadRangeTests.VerifyRows("SELECT TOP 2 b.Id FROM broad_rows b INNER JOIN probe_keys k " + ;
                    "ON b.Id = k.Id ORDER BY b.Id DESC", {{100}, {8}})
                DbSetFilter("Id < 10")
                BroadRangeTests.VerifyRows(sql, {{5}})
                DbClearFilter()
                OrdSetFocus("byid")
                BroadRangeTests.VerifyRows(sql, {{5}})
                OrdSetFocus(0)
                DbSelectArea("probe_keys")
                DbSetFilter("Seq > 3")
                DbSelectArea("broad_rows")
                BroadRangeTests.VerifyRows(sql, {{5}})
                DbSelectArea("probe_keys")
                DbClearFilter()
                DbSelectArea("broad_rows")
                DbGoTo(1023)
                DbDelete()
                DbGoTo(512)
                SET DELETED ON
                BroadRangeTests.VerifyRows(sql, {{3}})
                SET DELETED OFF
                Check.True(MakeTransactable())
                BEGIN TRANSACTION
                TRY
                    BroadRangeTests.VerifyRows(sql, {{5}})
                FINALLY
                    ROLLBACK
                END TRY
                SET OPTIMIZE OFF
                BroadRangeTests.VerifyRows(sql, {{5}})
                Check.Equal(filters, SqlOptimizationCount("JoinKeyFilters"))
            }, 1024)
            RETURN
    END CLASS
END NAMESPACE
