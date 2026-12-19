USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS MergedRangeTests
        PRIVATE STATIC METHOD Verify(predicate AS STRING, expected AS ARRAY, merges := 1 AS INT, projection := "b.Id" AS STRING) AS VOID
            VAR plans := SqlOptimizationCount("MergedRangePlans")
            BroadRangeTests.VerifyRows("SELECT " + projection + " FROM broad_rows b WHERE " + predicate, expected)
            VAR enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.True(SqlOptimizationCount("MergedRangePlans") - plans == IIF(enabled, merges, 0), predicate)
            RETURN

        PRIVATE STATIC METHOD VerifyCount(predicate AS STRING, count AS INT, merges := 1 AS INT) AS VOID
            Verify(predicate, {{count}}, merges, "COUNT(*)")
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RangeUnions(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                FOREACH VAR descending IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byid",, descending)
                    OrdDescend("bytwin",, descending)
                    OrdSetFocus(0)
                    DbGoTo(512)
                    FOREACH VAR predicate IN <STRING>{"b.Id BETWEEN 5 AND 7 OR b.Id BETWEEN 3 AND 6", ;
                        "Id BETWEEN 3 AND 7 OR Id BETWEEN 4 AND 6", "Id BETWEEN 3 AND 7 OR Id BETWEEN 3 AND 7", ;
                        "(3 <= Id AND Id < 5) OR (Id >= 5 AND 7 >= Id)", "(Id > 5 AND Id <= 7) OR Id BETWEEN 3 AND 5", ;
                        "Id BETWEEN 6 AND 7 OR (Id BETWEEN 3 AND 4 OR Id BETWEEN 4 AND 6)"}
                        Verify(predicate, {{7}, {6}, {5}, {4}, {3}})
                    NEXT
                    // Both arms exclude the shared endpoint.
                    Verify("(Id >= 3 AND Id < 5) OR (Id > 5 AND Id <= 7)", {{7}, {6}, {4}, {3}}, 0)
                    Verify("Id BETWEEN 6 AND 7 OR Id BETWEEN 2 AND 3", {{7}, {6}, {3}, {2}}, 0)
                    Verify("Id BETWEEN 6 AND 7 OR Id BETWEEN 2 AND 3 OR Id BETWEEN 3 AND 4", ;
                        {{7}, {6}, {4}, {3}, {2}})
                    Verify("Twin <= 2 OR Twin BETWEEN 2 AND 4", {{4}, {3}, {2}, {1}})
                    Verify("Twin >= 1024 OR Twin BETWEEN 1023 AND 1025", {{1025}, {1024}, {1023}})
                    VAR counts := SqlOptimizationCount("RangeCountPlans")
                    VerifyCount("Id < 500 OR Id >= 500", 1025)
                    VerifyCount("Id < 500 OR Id > 500 OR Id BETWEEN 500 AND 501", 1025)
                    Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("RangeCountPlans") - counts)
                    VerifyCount("Twin < 2 OR Twin > 2", 1023, 0)
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TypedUnions(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                DbGoTo(1025)
                FieldPut(5, -1.25)
                FOREACH VAR descending IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byqty",, descending)
                    OrdDescend("bydate",, descending)
                    OrdSetFocus(0)
                    DbGoTo(512)
                    Verify("Qty BETWEEN 3.999 AND 5.001 OR Qty BETWEEN 1.999 AND 4.001", {{5}, {4}, {3}, {2}})
                    Verify("Qty BETWEEN -2.251 AND -1.25 OR Qty BETWEEN -1.25 AND 2.01", {{2}, {1}})
                    Verify("DayKey BETWEEN {^2024-02-29} AND {^2024-03-02} OR DayKey BETWEEN {^2024-02-28} AND {^2024-02-29}", ;
                        {{62}, {61}, {60}, {59}})
                NEXT
                Verify("Qty < 0 OR Qty < 2.5", {{2}, {1}}, 0)
                Verify("DayKey < {^2024-01-03 12:00:00} OR DayKey <= {^2024-01-02}", {{3}, {2}, {1}}, 0)
                RuntimeState.FloatDelta := 0.01
                Verify("Qty <= 2.25 OR Qty <= 3.25", {{3}, {2}, {1}}, 0)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CompoundUnions(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                DbGoTo(0)
                Verify("(Id BETWEEN 2 AND 5 OR Id BETWEEN 4 AND 8) AND Extra = 0", {{8}, {6}, {4}, {2}})
                VerifyCount("(Id <= 500 OR Id BETWEEN 450 AND 800) AND (Rev BETWEEN 2 AND 600 OR Rev BETWEEN 400 AND 810)", ;
                    585, 2)
                Verify("Id <= 3 OR Rev <= 2", {{1025}, {1024}, {3}, {2}, {1}}, 0)
                Verify("Id = 3 OR Id = 3 OR Id = 1", {{3}, {1}}, 0)
                Verify("MaybeId BETWEEN 5 AND 7 OR MaybeId BETWEEN 6 AND 8", {{8}, {6}, {5}}, 0)
                PRIVATE boundId := 3
                Verify("Id < 3 OR Id <= m.boundId", {{3}, {2}, {1}}, 0)
                Verify("Id <= 3 OR Id <= ABS(-2)", {{3}, {2}, {1}}, 0)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD UnionGuards(disabled AS LOGIC) AS VOID
            VAR predicate := "Id <= 4 OR Id BETWEEN 3 AND 6"
            BroadRangeTests.WithRows(disabled, { => VerifyCount(predicate, 6, 0) }, 1023)
            BroadRangeTests.WithRows(disabled, { =>
                VerifyCount(predicate, 6)
                DbGoBottom()
                DbSkip(1)
                DbSetFilter("Id >= 4")
                VerifyCount(predicate, 3, 0)
                DbClearFilter()
                OrdSetFocus("byid")
                VerifyCount(predicate, 6, 0)
                OrdSetFocus(0)
                DbGoBottom()
                DbDelete()
                DbGoTo(512)
                SET DELETED ON
                VerifyCount(predicate, 5, 0)
                SET DELETED OFF
                SET OPTIMIZE OFF
                VerifyCount(predicate, 6, 0)
            }, 1024)
            RETURN
    END CLASS
END NAMESPACE
