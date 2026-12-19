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
            })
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
                DbSelectArea("broad_rows")
                VAR sql := CountJoin + "b.Id = k.Id"
                Verify(sql, {{limit + 1}}, limit, limit)
                DbSelectArea("probe_keys")
                DbAppend()
                FieldPut(1, limit + 1)
                DbSelectArea("broad_rows")
                VAR probes := SqlOptimizationCount("JoinKeyProbes")
                BroadRangeTests.VerifyRows(sql, {{limit + 2}})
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
                BroadRangeTests.VerifyRows(sql, {{4}})
                DbClearFilter()
                OrdSetFocus("byid")
                BroadRangeTests.VerifyRows(sql, {{5}})
                OrdSetFocus(0)
                DbSelectArea("probe_keys")
                DbSetFilter("Seq > 3")
                DbSelectArea("broad_rows")
                BroadRangeTests.VerifyRows(sql, {{2}})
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
