USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS OrderedAccessTests
        PRIVATE CONST Filtered := " FROM broad_rows WHERE Id <= 384 AND Rev >= 600" AS STRING
        PRIVATE CONST Ordered := "BitmapIndexOrderPlans" AS STRING
        PRIVATE CONST Endpoints := "BitmapIndexMinMaxPlans" AS STRING

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, plan AS STRING, eligible := TRUE AS LOGIC) AS VOID
            VAR before := SqlOptimizationCount(plan)
            BroadRangeTests.VerifyRows(sql, expected)
            VAR active := eligible .AND. RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.True(SqlOptimizationCount(plan) - before == IIF(active, 1, 0), sql)
            RETURN

        PRIVATE STATIC METHOD VerifyRetry(sql AS STRING, expected AS ARRAY, plan AS STRING) AS VOID
            VAR counter := IIF(plan == Ordered, "AdaptiveTopFallbacks", "AdaptiveMinMaxFallbacks")
            VAR retries := SqlOptimizationCount(counter)
            Verify(sql, expected, plan, FALSE)
            Check.True(SqlOptimizationCount(counter) - retries == IIF(EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), 1, 0), sql)
            RETURN

        PRIVATE STATIC METHOD Rows(count AS INT, wide AS LOGIC) AS ARRAY
            VAR expected := __Array{(DWORD)count}
            VAR firstDay := SToD("20231231")
            FOR VAR id := 1 TO count
                IF wide
                    expected:Add({id, 8193 - id, id, id % 2, firstDay + id})
                ELSE
                    expected:Add({id})
                ENDIF
            NEXT
            RETURN expected

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD OrderedPlanCounters(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                VAR plain := SqlOptimizationCount("IndexOrderedPlans")
                VAR visited := SqlOptimizationCount("IndexOrderedTopRows")
                Verify("SELECT TOP 2 Id FROM broad_rows ORDER BY DayKey", {{1}, {2}}, "IndexOrderedTopPlans")
                Check.Equal(plain, SqlOptimizationCount("IndexOrderedPlans"))
                VAR after := SqlOptimizationCount("IndexOrderedTopRows")
                Check.True(IIF(disabled, after == visited, after >= visited + 2))
                OrdSetFocus("byrev")
                Verify("SELECT TOP 2 Id FROM broad_rows ORDER BY Id", {{1}, {2}}, "IndexOrderedTopPlans", FALSE)
                Check.Equal(after, SqlOptimizationCount("IndexOrderedTopRows"))
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD OrderedKeyEligibility(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                FOREACH VAR exact IN <LOGIC>{TRUE, FALSE, TRUE}
                    RuntimeState.FloatDelta := IIF(exact, 0.0, 0.01)
                    Verify("SELECT TOP 2 Id FROM broad_rows ORDER BY Qty", {{1}, {2}}, "IndexOrderedTopPlans", exact)
                    Verify("SELECT MIN(Qty), MAX(Qty) FROM broad_rows", {{1, 1024}}, "IndexMinMaxPlans", exact)
                    Verify("SELECT TOP 2 Id FROM broad_rows ORDER BY DayKey", {{1}, {2}}, "IndexOrderedTopPlans")
                    Verify("SELECT MIN(Id), MAX(Id) FROM broad_rows", {{1, 1024}}, "IndexMinMaxPlans")
                NEXT
                // Eligible field types do not override the caller's active order.
                OrdSetFocus("byrev")
                Verify("SELECT TOP 2 Id FROM broad_rows ORDER BY Id", {{1}, {2}}, "IndexOrderedTopPlans", FALSE)
                Verify("SELECT MIN(Id) FROM broad_rows", {{1}}, "IndexMinMaxPlans", FALSE)
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD OrderedProjections(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                DbGoTo(0)
                VAR columns := "SELECT Id, Rev, Qty, Extra, DayKey FROM broad_rows WHERE Id <= "
                Verify(columns + "512 ORDER BY Rev DESC", Rows(512, TRUE), Ordered, FALSE)
                Verify("SELECT Id FROM broad_rows WHERE Id <= 5800 ORDER BY Rev DESC", Rows(5800, FALSE), Ordered, FALSE)
#ifdef NET8_0_OR_GREATER
                Verify(columns + "5800 ORDER BY Rev DESC", Rows(5800, TRUE), Ordered, FALSE)
#else
                Verify(columns + "5800 ORDER BY Rev DESC", Rows(5800, TRUE), Ordered)
#endif
            }, 8192)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD OrderedBoundaryGroups(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                // Both ends tie. Reuse slots across shorter groups and flush the last pair.
                FOREACH VAR reverse IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("bytwin",, reverse)
                    OrdSetFocus(0)
                    DbGoTo(4)
                    Verify("SELECT Id FROM broad_rows ORDER BY Twin DESC", ;
                        {{8}, {7}, {6}, {5}, {4}, {3}, {2}, {1}}, "IndexOrderedPlans")
                    Verify("SELECT TOP 1 Twin, Id FROM broad_rows ORDER BY Twin", {{2, 2}, {2, 1}}, "IndexOrderedTopPlans")
                    Verify("SELECT TOP 1 Id FROM broad_rows ORDER BY Twin DESC", {{8}, {7}}, "IndexOrderedTopPlans")
                    Verify("SELECT TOP 1 Twin FROM broad_rows ORDER BY Twin", {{2}, {2}}, "IndexOrderedTopPlans")
                NEXT
            }, 8)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TopAndTies(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("bytwin",, isDesc)
                    OrdSetFocus(0)
                    DbGoTop()
                    DbSkip(-1)
                    // The two lowest keys tie. Source order is descending Id.
                    Verify("SELECT TOP 1 Id" + Filtered + " ORDER BY Twin", {{2}, {1}}, Ordered)
                    VerifyRetry("SELECT TOP 3 Id" + Filtered + " ORDER BY Twin DESC", {{384}, {383}, {382}}, Ordered)
                NEXT
                // 384 matches give a cutoff of 3, including after a failed index walk.
                VAR percentSql := "SELECT TOP 0.75 PERCENT Id" + Filtered + " ORDER BY Twin"
                Verify(percentSql, {{2}, {1}, {3}}, Ordered)
                VerifyRetry(percentSql + " DESC", {{384}, {383}, {382}}, Ordered)
                // The trial admits two rows before a long gap. A retry must discard them.
                UPDATE broad_rows SET Twin = IIF(Id <= 382, 1, IIF(Id >= 1023, 2, 0))
                DbGoTo(512)
                VAR sql := "SELECT TOP 4 Id FROM broad_rows WHERE Twin IN (1, 2) ORDER BY Id"
                Verify(sql, {{1}, {2}, {3}, {4}}, "AdaptiveTopPlans")
                VerifyRetry(sql + " DESC", {{1024}, {1023}, {382}, {381}}, Ordered)
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ReuseScalarAfterOrderedRetry(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                VAR sql := "SELECT (SELECT MAX(Rev) FROM broad_rows WHERE Twin = 1 AND Id BETWEEN 73 AND 78) AS Hi " + ;
                    "FROM broad_rows b WHERE b.Id = 7 INTO CURSOR broad_out"
                VAR query := FoxEmbeddedSQL.ParseSqlSelect(sql)
                FOR VAR pass := 1 TO 3
                    DbSelectArea("broad_rows")
                    OrdSetFocus(IIF(pass == 2, 1, 0))
                    DbGoTo(949)
                    FieldPut(3, IIF(pass == 2, 2, 1))
                    VAR retries := SqlOptimizationCount("AdaptiveMinMaxFallbacks")
                    FoxEmbeddedSQL.ExecuteSelect(query)
                    VerifyTable(1u, sql, TRUE, {{IIF(pass == 2, 948, 949)}})
                    DbSelectArea("broad_rows")
                    Check.Equal(IIF(pass == 2, 1, 0), (INT)OrdNumber())
                    Check.Equal(949, (INT)RecNo())
                    Check.Equal(IIF(disabled .OR. pass == 2, 0, 1), SqlOptimizationCount("AdaptiveMinMaxFallbacks") - retries)
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD PointProbes(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                VAR topSql := "SELECT TOP 2 Id FROM broad_rows WHERE "
                VAR tail := " ORDER BY Id DESC"
                VAR bitmaps := SqlOptimizationCount("ExactBitmapPlans")
                Verify(topSql + "Twin = 1" + tail, {{1024}, {1023}}, "AdaptiveTopPlans")
                Verify(topSql + "1 == Twin AND Rev BETWEEN 3 AND 500" + tail, {{1022}, {1021}}, "AdaptiveTopPlans")
                Verify("SELECT MIN(Id), MAX(Id) FROM broad_rows WHERE Twin = 0 OR 1 == Twin", ;
                    {{1,1024}}, "AdaptiveMinMaxPlans")
                Check.Equal(bitmaps, SqlOptimizationCount("ExactBitmapPlans"))
                Verify("SELECT (SELECT MIN(Rev) FROM broad_rows WHERE Twin IN (1, 0, .NULL., 1)) AS Lo " + ;
                    "FROM broad_rows b WHERE b.Id = 7", {{1}}, "AdaptiveMinMaxPlans")

                // A short seek wins even if a different term overflowed its candidate limit.
                VAR visits := SqlOptimizationCount("AdaptiveTopRows")
                Verify(topSql + "Twin = 1 AND Id IN (1024, 1023, 7) AND Rev > 1" + tail, {{1023}}, "ExactBitmapPlans")
                // The two runs contain 75 matches in total. Both finish within the per-key limit.
                Verify(topSql + "Twin IN (0, 2) ORDER BY Id", {{1}, {2}}, "ExactBitmapPlans")
                Check.Equal(visits, SqlOptimizationCount("AdaptiveTopRows"))
                visits := SqlOptimizationCount("AdaptiveMinMaxRows")
                Verify("SELECT MIN(Id) FROM broad_rows WHERE Qty = 1.25", {{1}}, "ExactBitmapPlans")
                Check.Equal(visits, SqlOptimizationCount("AdaptiveMinMaxRows"))

                // On retry the short Id range leaves Twin = 1 to reject IDs 73 through 75.
                VAR partial := SqlOptimizationCount("PartialBitmapPlans")
                VAR rangeSql := " FROM broad_rows WHERE Twin = 1 AND Id BETWEEN 73 AND "
                VerifyRetry("SELECT TOP 2 Id" + rangeSql + "78 ORDER BY Rev DESC", {{76}, {77}}, Ordered)
                VerifyRetry("SELECT MAX(Rev)" + rangeSql + "78", {{949}}, Endpoints)
                VerifyRetry("SELECT (SELECT MAX(Rev)" + rangeSql + "75) AS Hi FROM broad_rows b WHERE b.Id = 7", ;
                    {{NULL}}, Endpoints)
                Check.Equal(IIF(disabled, 0, 3), SqlOptimizationCount("PartialBitmapPlans") - partial)

                // A residual expression can still fail after the first two matching rows.
                VAR failure := Check.ThrowsAny<Error>({ =>
                    __SqlSelect(topSql + "Twin = 1 AND (Id > 1000 OR SqlDynamicThrowUdf(Id) > 0)" + tail + " INTO CURSOR broad_out")
                })
                Check.Contains("Dynamic UDF error for id 1000", failure:Message)
                Check.False(Used("broad_out"))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MixedAndScalarEndpoints(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                OrdDescend("byrev",, TRUE)
                OrdSetFocus(0)
                DbGoTo(0)
                VAR counts := SqlOptimizationCount("BitmapCountPlans")
                Verify("SELECT MIN(Id), COUNT(*), MAX(Rev), CNT(Qty)" + Filtered, {{1,384,1024,384}}, Endpoints)
                VerifySqlOptimization("BitmapCountPlans", counts)
                counts := SqlOptimizationCount("BitmapCountPlans")
                // The second endpoint lies beyond the probe budget. Count each candidate only once.
                VerifyRetry("SELECT MIN(Id), MAX(Id), COUNT(*)" + Filtered, {{1,384,384}}, Endpoints)
                Verify("SELECT COUNT(MaybeId), MAX(Rev)" + Filtered, {{383,1024}}, Endpoints, FALSE)
                Check.Equal(counts, SqlOptimizationCount("BitmapCountPlans"))
                VAR scalar := Filtered + ") AS Extrema FROM broad_rows b WHERE b.Id = 7"
                Verify("SELECT (SELECT MAX(Rev)" + scalar, {{1024}}, Endpoints)
                BroadRangeTests.VerifyRows("SELECT (SELECT MIN(Rev)" + Filtered + ") AS Lo, " + ;
                    "(SELECT MAX(Rev)" + Filtered + " AND Id > 400) AS Hi FROM broad_rows b WHERE b.Id = 7", {{641,NULL}})
                VerifyRetry("SELECT (SELECT MIN(Rev)" + scalar, {{641}}, Endpoints)
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD OrderedGuards(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                VAR sql := "SELECT TOP 2 Id" + Filtered
                Verify(sql + " AND Extra = 0 ORDER BY Id", {{2}, {4}}, Ordered, FALSE)
                Verify(sql + " ORDER BY Id, Rev", {{1}, {2}}, Ordered, FALSE)
                OrdSetFocus("byrev")
                DbGoTo(700)
                Verify(sql + " ORDER BY Qty", {{1}, {2}}, Ordered, FALSE)
                Verify("SELECT MIN(Id)" + Filtered, {{1}}, Endpoints, FALSE)
                OrdSetFocus(0)
                DbSetFilter("Id >= 5")
                Verify(sql + " ORDER BY Qty", {{1}, {2}}, Ordered, FALSE)
                Verify("SELECT MIN(Id)" + Filtered, {{1}}, Endpoints, FALSE)
                DbClearFilter()
                SET OPTIMIZE OFF
                Verify(sql + " ORDER BY Qty", {{1}, {2}}, Ordered, FALSE)
                Verify("SELECT MIN(Id)" + Filtered, {{1}}, Endpoints, FALSE)
            }, 1024)
            RETURN
    END CLASS
END NAMESPACE
