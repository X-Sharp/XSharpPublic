USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS MembershipIndexTests
        PRIVATE CONST CountRows := "SELECT COUNT(*) FROM broad_rows b WHERE " AS STRING
        PRIVATE CONST ReadIds := "SELECT b.Id FROM broad_rows b WHERE " AS STRING
        PRIVATE CONST Keys := "(SELECT k.Id FROM member_keys k)" AS STRING

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, seeks AS INT, plan := "" AS STRING) AS VOID
            VAR probes := QueryOptimizerIndexSeekCount()
            VAR before := IIF(plan:Length > 0, SqlOptimizationCount(plan), 0)
            BroadRangeTests.VerifyRows(sql, expected)
            VAR enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.True(QueryOptimizerIndexSeekCount() - probes == IIF(enabled, seeks, 0), sql)
            IF plan:Length > 0
                Check.True(SqlOptimizationCount(plan) - before == IIF(enabled, 1, 0), sql)
            ENDIF
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD PreparedPoints(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                CREATE CURSOR member_keys (Id I NULL, Qty N(8,2), DayKey D)
                INSERT INTO member_keys VALUES (1, 1.25, {^2024-02-29})
                INSERT INTO member_keys VALUES (2, 1.25, {^2024-02-29})
                INSERT INTO member_keys VALUES (2, 1.25, {^2024-02-29})
                DbSelectArea("broad_rows")
                FOREACH VAR descending IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byid",, descending)
                    OrdDescend("bytwin",, descending)
                    OrdSetFocus(0)
                    DbGoTo(512)
                    Verify(ReadIds + "b.Id IN " + Keys, {{2}, {1}}, 2, "ExactBitmapPlans")
                    Verify(ReadIds + "Id IN " + Keys + " AND Extra = 0", {{2}}, 2, "PartialBitmapPlans")
                    Verify(ReadIds + "b.DayKey IN (SELECT k.DayKey FROM member_keys k)", {{65}, {64}}, 1)
                    Verify(CountRows + "b.Qty IN (SELECT k.Qty FROM member_keys k)", {{64}}, 1)
                    Verify(CountRows + "b.Twin IN " + Keys, {{1014}}, 2, "RangeCountPlans")
                    Verify(CountRows + "b.Twin NOT IN " + Keys, {{10}}, 2, "RangeCountPlans")
                    Verify(CountRows + "b.Id NOT IN (1, 2, 2)", {{1022}}, 2, "BitmapCountPlans")
                    Verify("SELECT SUM(b.Id) FROM broad_rows b WHERE b.Twin NOT IN " + Keys, {{55}}, 2)
                NEXT
                INSERT INTO member_keys VALUES (NULL, 0, {^2024-01-01})
                DbSelectArea("broad_rows")
                Verify(ReadIds + "b.Id IN " + Keys, {{2}, {1}}, 2)
                Verify(CountRows + "b.Id NOT IN " + Keys, {{0}}, 0)
                Verify(CountRows + "b.Qty IN (SELECT k.Qty FROM member_keys k)", {{64}}, 0)
                // At a quarter of the table size, the point planner scans instead of seeking.
                DbSelectArea("member_keys")
                FOR VAR n := 3 TO 256
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                DbSelectArea("broad_rows")
                Verify(CountRows + "b.Id NOT IN (SELECT k.Id FROM member_keys k WHERE k.Id > 0)", ;
                    {{768}}, 0, "PointScanPlans")
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MemoryVariableAlias(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR member_keys (Id I)
                INSERT INTO member_keys VALUES (77)
                CREATE CURSOR m (Id I)
                FOR VAR n := 1 TO 1024
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                INDEX ON Id TAG byid
                SET ORDER TO 0
                PRIVATE Id := 77
                // Every row ties on the memory variable, regardless of the physical index keys.
                SET DELETED OFF
                SELECT TOP 1 PERCENT Id FROM m ORDER BY Id INTO CURSOR m_result
                Check.Equal(1024, (INT)_TALLY)
                Check.Equal(77, (INT)FieldGet(1))
                USE IN m_result
                VAR before := QueryOptimizerIndexSeekCount()
                VAR sql := "SELECT COUNT(*) FROM m p WHERE p.Id IN " + Keys
                FOREACH VAR suffix IN <STRING>{"", " AND p.Id = 77"}
                    __SqlSelect(sql + suffix + " INTO CURSOR m_result")
                    VerifyTable(1, sql, TRUE, {{1024}})
                NEXT
                Check.Equal(before, QueryOptimizerIndexSeekCount())
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MembershipGuards(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                CREATE CURSOR member_keys (Id I)
                DbSelectArea("broad_rows")
                Verify(CountRows + "b.Id IN " + Keys, {{0}}, 0)
                Verify(CountRows + "b.Id NOT IN " + Keys, {{1024}}, 0)
                INSERT INTO member_keys VALUES (1)
                INSERT INTO member_keys VALUES (2)
                DbSelectArea("broad_rows")
                Verify(CountRows + "b.MaybeId NOT IN " + Keys, {{1021}}, 0)
                Verify(CountRows + "b.Id NOT IN (1, .NULL.)", {{0}}, 0)
                Verify(CountRows + "b.Id IN " + Keys + " OR b.Extra = 0", {{513}}, 0)
                OrdSetFocus("byid")
                Verify(ReadIds + "b.Id IN " + Keys, {{1}, {2}}, 0)
                OrdSetFocus(0)
                DbSetFilter("Id >= 2")
                Verify(ReadIds + "b.Id IN " + Keys, {{2}, {1}}, 0)
                DbClearFilter()
                DbGoTo(1023)
                DbDelete()
                DbGoTo(512)
                SET DELETED ON
                Verify(ReadIds + "b.Id IN " + Keys, {{1}}, 0)
            })
            RETURN
    END CLASS
END NAMESPACE
