USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS BroadRangeTests
        INTERNAL STATIC METHOD WithRows(disabled AS LOGIC, work AS Action, size := 1025 AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR savedOptimize := RuntimeState.Optimize
                VAR savedDelta := RuntimeState.FloatDelta
                VAR savedDeleted := SetDeleted()
                TRY
                    RuntimeState.FloatDelta := 0
                    SET OPTIMIZE ON
                    SET DELETED OFF
                    CREATE CURSOR broad_rows (Id I, Rev I, Twin I, MaybeId I NULL, Qty N(8,2), DayVal D NULL, DayKey D, Extra I)
                    VAR startDate := SToD("20231231")
                    // The lowest keys have the highest physical record numbers.
                    FOR VAR n := 1 TO size
                        VAR key := size + 1 - n
                        DbAppend()
                        FieldPut(1, key)
                        FieldPut(2, n)
                        FieldPut(3, Math.Min(size - 1, Math.Max(2, key)))
                        FieldPut(4, IIF(key == 7, (USUAL).NULL., (USUAL)key))
                        FieldPut(5, key)
                        IF n != 2
                            FieldPut(6, startDate + n)
                        ELSE
                            FieldPut(6, NULL)
                        ENDIF
                        FieldPut(7, startDate + key)
                        FieldPut(8, key % 2)
                    NEXT
                    INDEX ON Id TAG byid
                    INDEX ON Rev TAG byrev
                    INDEX ON Twin TAG bytwin
                    INDEX ON MaybeId TAG bymaybe
                    INDEX ON Qty TAG byqty
                    INDEX ON DayVal TAG byday
                    INDEX ON DayKey TAG bydate
                    OrdSetFocus(0)
                    DbGoTo(512)
                    work()
                FINALLY
                    SetDeleted(savedDeleted)
                    RuntimeState.FloatDelta := savedDelta
                    RuntimeState.Optimize := savedOptimize
                END TRY
            }, disabled)
            RETURN

        INTERNAL STATIC METHOD WithPointRows(disabled AS LOGIC, work AS Action) AS VOID
            WithRows(disabled, { =>
                // Twin = 2 ends the tag with 65 matches. Qty and DayKey have runs of 64 and 63.
                UPDATE broad_rows SET Twin = IIF(Id <= 10, 0, IIF(Id <= 75, 2, 1)), ;
                    Qty = IIF(Id <= 64, 1.25, -2.50), ;
                    DayKey = IIF(Id <= 63, {^2024-01-01}, IIF(Id <= 65, {^2024-02-29}, {^2024-03-01}))
                DbGoTo(512)
                work()
            }, 1024)
            RETURN

        INTERNAL STATIC METHOD VerifyRows(sql AS STRING, expected AS ARRAY) AS VOID
            VAR position := i"{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}"
            __SqlSelect(sql + " INTO CURSOR broad_out")
            Check.Equal((INT)expected:Count, (INT)_TALLY)
            VerifyTable((DWORD)expected:Count, sql, TRUE, expected)
            DbSelectArea("broad_rows")
            Check.Equal(position, i"{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}")
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, plan := "" AS STRING) AS VOID
            VAR broad := SqlOptimizationCount("BroadRangePlans")
            VAR direct := SqlOptimizationCount("RangeCountPlans")
            VAR exact := SqlOptimizationCount("ExactBitmapPlans")
            VerifyRows(sql, expected)
            VAR active := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.True(SqlOptimizationCount("BroadRangePlans") - broad == IIF(active .AND. plan == "BroadRangePlans", 1, 0), sql)
            Check.True(SqlOptimizationCount("RangeCountPlans") - direct == IIF(active .AND. plan == "RangeCountPlans", 1, 0), sql)
            IF plan == "ExactBitmapPlans" .OR. plan == "BroadRangePlans"
                Check.Equal(IIF(active, 1, 0), SqlOptimizationCount("ExactBitmapPlans") - exact)
            ENDIF
            RETURN

        PRIVATE STATIC METHOD VerifyCount(predicate AS STRING, count AS INT, eligible := TRUE AS LOGIC) AS VOID
            VAR bitmaps := SqlOptimizationCount("BitmapCountPlans")
            Verify("SELECT COUNT(*) FROM broad_rows WHERE " + predicate, {{count}}, IIF(eligible, "RangeCountPlans", ""))
            IF eligible
                Check.Equal(bitmaps, SqlOptimizationCount("BitmapCountPlans"))
            ENDIF
            RETURN

        PRIVATE STATIC METHOD VerifySum(predicate AS STRING, total AS INT, broad := TRUE AS LOGIC) AS VOID
            Verify("SELECT SUM(Id) FROM broad_rows WHERE " + predicate, {{total}}, IIF(broad, "BroadRangePlans", "ExactBitmapPlans"))
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RangeBoundaries(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byid",, isDesc)
                    OrdDescend("bytwin",, isDesc)
                    OrdSetFocus(0)
                    DbGoTo(512)
                    VerifyCount("Id > 0", 1025)
                    VerifyCount("Id < 1025", 1024)
                    VerifySum("64 < Id", 523745)
                    VerifyCount("Id <= 961", 961)
                    VerifyCount("Id BETWEEN 33 AND 993", 961)
                    VerifyCount("Id > 30 AND 994 > Id AND Id > 32", 961)
                    VerifyCount("Id BETWEEN 33 AND 992", 960)
                    VerifyCount("Id > 63", 962)
                    VerifyCount("Id > 65", 960)
                    VerifyCount("Id > 50 OR Id < 2", 976)
                    VerifyCount("Id < 1", 0)
                    VerifyCount("Id > 1025", 0)
                    // A single match at the far end is cheaper to read than to rank.
                    VerifyCount("Id > 1024", 1, FALSE)
                    VerifySum("Id > 1023 AND Id < 1025", 1024, FALSE)
                    VerifyCount("Id > 15 AND Id < 16", 0)
                    Verify("SELECT CNT(*) FROM broad_rows b WHERE 66 <= b.Id AND 960 >= b.Id", {{895}}, "RangeCountPlans")
                    VerifyCount("Twin >= 1 AND Twin <= 1025", 1025)
                    VerifyCount("Twin > 2 AND Twin < 1024", 1021)
                    VerifyCount("Twin >= 1024", 2)
                    VerifyCount("Twin <= 2", 2)
                    VerifySum("Id > 65", 523680)
                    VerifySum("Id BETWEEN 33 AND 992", 492000)
                    VerifySum("Twin > 2 AND Twin < 1024", 523773)
                    VerifySum("Id > 0", 525825)
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TypedRanges(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byqty",, isDesc)
                    OrdDescend("bydate",, isDesc)
                    OrdSetFocus(0)
                    DbGoTo(512)
                    VerifyCount("Qty BETWEEN 32.999 AND 992.001", 960)
                    VerifyCount("Qty BETWEEN 1.001 AND 1.999", 0)
                    VerifyCount("DayKey > {^2024-03-05}", 960)
                    VerifyCount("DayKey BETWEEN {^2024-02-29} AND {^2024-03-01}", 2)
                    VerifySum("Qty < 960.999", 461280)
                    VerifySum("DayKey > {^2024-03-05}", 523680)
                NEXT
                DbGoTo(1025)
                FieldPut(1, Int32.MinValue)
                FieldPut(5, -12.50)
                FieldPut(7, SToD(""))
                DbGoTo(1)
                FieldPut(1, Int32.MaxValue)
                DbGoTo(512)
                VerifyCount("Id > -2147483647 AND Id < 2147483647", 1023)
                VerifyCount("Qty BETWEEN -12.501 AND -12.499", 1)
                VerifyCount("DayKey < {^2024-01-02}", 1)
                VerifyCount("DayKey > {//}", 1024, FALSE)
                VerifyCount("DayVal > {^2024-03-05}", 960, FALSE)
                VerifyCount("DayKey > {^2024-03-05 12:00:00}", 960, FALSE)
                VerifyCount("Qty > 0", 1024, FALSE)
                VerifyCount("Qty > -0.00", 1024, FALSE)
                VerifyCount("Qty < 9007199254740992", 1025, FALSE)
                RuntimeState.FloatDelta := 0.01
                VerifyCount("Qty > 1.25", 1024, FALSE)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD BitmapConsumers(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                DbGoTop()
                DbSkip(-1)
                // The first 16 keys miss in Rev order. The fallback can exclude those keys.
                Verify("SELECT TOP 2 Id FROM broad_rows WHERE Id <= 1008 ORDER BY Rev", {{1008}, {1007}}, "BroadRangePlans")
                VerifySum("Id <= 511", 130816, FALSE)
                VerifySum("Id <= 512", 131328, FALSE)
                VerifySum("Id <= 513", 131841)
                VerifySum("Id BETWEEN 257 AND 768", 262400, FALSE)
                VerifySum("Id BETWEEN 257 AND 769", 263169)
                VerifyCount("Id <= 512", 512)
                VerifyCount("Id <= 513", 513)
                DbGoTo(0)
                Verify("SELECT (SELECT COUNT(*) FROM broad_rows WHERE Id > 65) AS Hits FROM broad_rows b WHERE b.Id = 7", ;
                    {{959}}, "RangeCountPlans")
                DbGoTo(10)
                DbDelete()
                DbGoTo(512)
                VerifyCount("Id > 0", 1024)
                SET DELETED ON
                VerifyCount("Id > 0", 1023, FALSE)
            }, 1024)
            WithRows(disabled, { => VerifyCount("Id > 0", 1023, FALSE) }, 1023)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD LongGapRetry(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byrev",, isDesc)
                    OrdSetFocus(0)
                    DbGoTo(512)
                    VAR retries := SqlOptimizationCount("AdaptiveMinMaxFallbacks")
                    VAR endpoints := SqlOptimizationCount("BitmapIndexMinMaxPlans")
                    // Both ends miss the first 128 keys. At 75% density retry in Rev order.
                    Verify("SELECT MAX(Rev), MIN(Rev) FROM broad_rows WHERE Id BETWEEN 129 AND 896", ;
                        {{896,129}}, "BroadRangePlans")
                    Verify("SELECT TOP 2 Id FROM broad_rows WHERE Id BETWEEN 129 AND 896 ORDER BY Rev", ;
                        {{896}, {895}}, "BroadRangePlans")
                    Verify("SELECT (SELECT MIN(Rev) FROM broad_rows WHERE Id <= 960) AS Lo FROM broad_rows b WHERE b.Id = 7", ;
                        {{65}}, "BroadRangePlans")
                    // One less match requires an ordinary aggregate scan.
                    Verify("SELECT MIN(Rev), MAX(Rev) FROM broad_rows WHERE Id BETWEEN 129 AND 895", ;
                        {{130,896}}, "BroadRangePlans")
                    Check.Equal(IIF(disabled, 0, 3), SqlOptimizationCount("AdaptiveMinMaxFallbacks") - retries)
                    Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("BitmapIndexMinMaxPlans") - endpoints)
                NEXT
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TypedProbes(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR plans := SqlOptimizationCount("AdaptiveTopPlans")
                VAR retries := SqlOptimizationCount("AdaptiveTopFallbacks")
                Verify("SELECT TOP 2 Id FROM broad_rows WHERE Qty < 1024.999 ORDER BY Rev", {{1024}, {1023}})
                Verify("SELECT TOP 2 Rev FROM broad_rows WHERE DayVal BETWEEN {^2024-01-02} AND {^2024-01-05} ORDER BY Rev", ;
                    {{3}, {4}})
                Verify("SELECT TOP 2 Id FROM broad_rows WHERE Qty <= 2.01 ORDER BY Rev", {{2}, {1}})
                Verify("SELECT TOP 2 Rev FROM broad_rows WHERE DayVal > {^2024-02-29} ORDER BY Rev", {{61}, {62}})
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("AdaptiveTopPlans") - plans)
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("AdaptiveTopFallbacks") - retries)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RangeFallbacks(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VerifyCount("Id = 42", 1, FALSE)
                VerifyCount("Id BETWEEN 42 AND 42", 1, FALSE)
                VerifyCount("Id > 42 AND Id <= 42", 0, FALSE)
                VerifyCount("MaybeId > 0", 1024, FALSE)
                VerifyCount("Id > 0 AND SqlVolatileProbe(Id) > 2", 1023, FALSE)
                DbSetFilter("Id <= 5")
                VerifyCount("Id > 0", 1025, FALSE)
                DbClearFilter()
                OrdSetFocus("byid")
                VerifyCount("Id > 0", 1025, FALSE)
                OrdScope(0, 1000)
                VerifyCount("Id > 0", 26, FALSE)
                OrdSetFocus(0)
                VerifyCount("Id > 0", 1025, FALSE)
                OrdSetFocus("byid")
                OrdScope(0, NIL)
                OrdSetFocus(0)
                Check.True(MakeTransactable())
                BEGIN TRANSACTION
                TRY
                    VerifyCount("Id > 0", 1025, FALSE)
                FINALLY
                    ROLLBACK
                END TRY
                SET OPTIMIZE OFF
                VerifyCount("Id > 0", 1025, FALSE)
            })
            RETURN
    END CLASS
END NAMESPACE
