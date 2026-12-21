USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS PointPredicateTests
        PRIVATE CONST CountRows := "SELECT COUNT(*) FROM broad_rows WHERE " AS STRING
        PRIVATE CONST SumIds := "SELECT SUM(Id) FROM broad_rows WHERE " AS STRING

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, plan AS STRING) AS VOID
            VAR before := SqlOptimizationCount(plan)
            BroadRangeTests.VerifyRows(sql, expected)
            Check.True(SqlOptimizationCount(plan) - before == IIF(EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), 1, 0), sql)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DuplicateRuns(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                FOREACH VAR descending IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("bytwin",, descending)
                    OrdDescend("byqty",, descending)
                    OrdDescend("bydate",, descending)
                    OrdSetFocus(0)
                    DbGoTo(0)
                    // Runs of 63, 64 and 65 entries. The last can end at EOF.
                    Verify(CountRows + "DayKey IN ({^2024-01-01}, .NULL.)", {{63}}, "BitmapCountPlans")
                    Verify(CountRows + "Qty = 1.25 OR 1.250 == Qty", {{64}}, "BitmapCountPlans")
                    Verify(CountRows + "Twin IN (-1, 2, 2, .NULL.)", {{65}}, "RangeCountPlans")
                    Verify(CountRows + "Twin IN (0, 1, 0, 3)", {{959}}, "RangeCountPlans")
                    Verify("SELECT (SELECT COUNT(*) FROM broad_rows WHERE Twin = 0 OR 1 == Twin) AS Hits " + ;
                        "FROM broad_rows b WHERE b.Id = 7", {{959}}, "RangeCountPlans")
                    Verify("SELECT CNT(*), COUNT(b.Id) FROM broad_rows b WHERE 1 == b.Twin OR " + ;
                        "(b.Twin = 0 OR b.Twin IN (0, .NULL., 1, -1))", {{959, 959}}, "RangeCountPlans")
                    Verify(CountRows + "Qty IN (-2.50, -2.5, 1.251)", {{960}}, "RangeCountPlans")
                    Verify(CountRows + "DayKey = {^2024-01-01} OR DayKey IN ({^2024-03-01}, {^2024-01-01})", ;
                        {{1022}}, "RangeCountPlans")
                NEXT
                DbGoTo(949)
                FieldPut(3, 2)
                DbGoTo(512)
                Verify(CountRows + "Twin IN (2, 3)", {{66}}, "RangeCountPlans")
                Verify(SumIds + "2 == Twin", {{2871}}, "ExactBitmapPlans")
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MultipleLongRuns(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                UPDATE broad_rows SET Twin = IIF(Id <= 66, -1, IIF(Id <= 132, 2147483647, 0))
                FOREACH VAR reverse IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("bytwin",, reverse)
                    OrdSetFocus(0)
                    DbGoTo(512)
                    // Both runs need positions. Only the bitmap consumer needs the keys again.
                    VAR keys := "Twin IN (2147483647, -1, 7, -1)"
                    Verify(CountRows + keys, {{132}}, "RangeCountPlans")
                    Verify(SumIds + keys, {{8778}}, "ExactBitmapPlans")
                    Verify(CountRows + "Twin IN (2147483647, 0, -1)", {{1024}}, "RangeCountPlans")
                    Verify(SumIds + "Twin IN (0, 2147483647)", {{522589}}, "BroadRangePlans")
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD PointBitmaps(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                FOREACH VAR descending IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("bytwin",, descending)
                    OrdSetFocus(0)
                    DbGoTop()
                    DbSkip(-1)
                    Verify(SumIds + "Twin = 1", {{521950}}, "BroadRangePlans")
                    Verify(SumIds + "Twin IN (2, 0, 1, .NULL., 2)", {{524800}}, "BroadRangePlans")
                    // Keep both outer runs but exclude the gap occupied by key 1.
                    Verify(SumIds + "0 = Twin OR Twin == 2 OR Twin = 0", {{2850}}, "ExactBitmapPlans")
                    BroadRangeTests.VerifyRows("SELECT TOP 3 Id FROM broad_rows WHERE Twin IN (0, 2) ORDER BY Rev", {{75}, {74}, {73}})
                    BroadRangeTests.VerifyRows("SELECT COUNT(MaybeId), COUNT(DISTINCT Twin), SUM(Id) FROM broad_rows " + ;
                        "WHERE Twin IN (0, 1)", {{958, 2, 522005}})
                NEXT
                // A selective conjunct still has to evaluate the complete disjunction.
                VAR terms := "(Twin = 1 OR Twin IN (0, .NULL., 1))"
                VAR sql := "SELECT Id FROM broad_rows WHERE "
                BroadRangeTests.VerifyRows(sql + terms + " AND Id IN (10, 11, 75, 76)", {{76}, {10}})
                BroadRangeTests.VerifyRows(sql + "Id IN (10, 11, 75, 76) AND " + terms, {{76}, {10}})
                BroadRangeTests.VerifyRows(sql + "Id BETWEEN 74 AND 78 AND " + terms + " AND Extra = 0", {{78}, {76}})
                Verify(CountRows + "Twin IN (1, 3) AND Id BETWEEN 41 AND 110", {{35}}, "PointScanPlans")
                // Move the small run past key 2. The complement is now a single interior gap.
                UPDATE broad_rows SET Twin = 3 WHERE Id <= 10
                DbGoTo(512)
                Verify(SumIds + "Twin IN (3, 1, 3)", {{522005}}, "BroadRangePlans")
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD LongLists(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                VAR keys := ""
                FOR VAR n := 1 TO 257
                    keys += i"-{n},"
                    IF n == 63 .OR. n == 64 .OR. n == 254 .OR. n == 255
                        // Keep the last hit across the probe budget and the 255-item boundary.
                        BroadRangeTests.VerifyRows(CountRows + "Id IN (" + keys + "7)", {{1}})
                    ENDIF
                NEXT
                VAR predicate := "Id IN (" + keys + "7, .NULL., 1024, 7)"
                Verify("SELECT Id FROM broad_rows WHERE " + predicate, {{1024}, {7}}, "PointScanPlans")
                Verify(CountRows + "Twin IN (" + keys + "2, 0, 2)", {{75}}, "PointScanPlans")
                Verify("SELECT Id FROM broad_rows WHERE " + predicate + " AND Rev >= 2", {{7}}, "PointScanPlans")
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD PointGuards(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                BroadRangeTests.VerifyRows(CountRows + "Id IN (1, 2)", {{0}})
            }, 0)
            BroadRangeTests.WithPointRows(disabled, { =>
                BroadRangeTests.VerifyRows(CountRows + "Twin IN (.NULL., .NULL.)", {{0}})
                VAR plans := SqlOptimizationCount("RangeCountPlans")
                BroadRangeTests.VerifyRows(CountRows + "Twin NOT IN (1, .NULL.)", {{0}})
                BroadRangeTests.VerifyRows(CountRows + "Twin = 1 OR Id = 7", {{950}})
                BroadRangeTests.VerifyRows(CountRows + "Twin = 1 OR Twin = ABS(-2)", {{1014}})
                BroadRangeTests.VerifyRows(CountRows + "MaybeId IN (7, 8, .NULL.)", {{1}})
                BroadRangeTests.VerifyRows(CountRows + "Qty IN (0, -2.50)", {{960}})
                RuntimeState.FloatDelta := 0.01
                BroadRangeTests.VerifyRows(CountRows + "Qty IN (-2.50, 1.25)", {{1024}})
                RuntimeState.FloatDelta := 0
                VAR sql := CountRows + "Twin IN (1, 2)"
                DbSetFilter("Id <= 12")
                BroadRangeTests.VerifyRows(sql, {{1014}})
                DbClearFilter()
                OrdSetFocus("byid")
                BroadRangeTests.VerifyRows(sql, {{1014}})
                OrdSetFocus(0)
                DbGoTo(1)
                DbDelete()
                DbGoTo(512)
                SET DELETED ON
                BroadRangeTests.VerifyRows(sql, {{1013}})
                SET DELETED OFF
                SET OPTIMIZE OFF
                BroadRangeTests.VerifyRows(sql, {{1014}})
                Check.Equal(plans, SqlOptimizationCount("RangeCountPlans"))
            })
            RETURN
    END CLASS
END NAMESPACE
