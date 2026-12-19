USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS BroadRangeTests
        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, work AS Action, size := 1025 AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR savedOptimize := RuntimeState.Optimize
                TRY
                    SET OPTIMIZE ON
                    SET DELETED OFF
                    CREATE CURSOR broad_rows (Id I, Rev I, Twin I, MaybeId I NULL, Qty N(8,2), DayVal D NULL)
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
                    NEXT
                    INDEX ON Id TAG byid
                    INDEX ON Rev TAG byrev
                    INDEX ON Twin TAG bytwin
                    INDEX ON MaybeId TAG bymaybe
                    INDEX ON Qty TAG byqty
                    INDEX ON DayVal TAG byday
                    OrdSetFocus(0)
                    DbGoTo(512)
                    work()
                FINALLY
                    RuntimeState.Optimize := savedOptimize
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, eligible := TRUE AS LOGIC) AS VOID
            VAR plans := SqlOptimizationCount("BroadRangePlans")
            VAR position := i"{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}"
            __SqlSelect(sql + " INTO CURSOR broad_out")
            Check.Equal((INT)expected:Count, (INT)_TALLY)
            VerifyTable((DWORD)expected:Count, sql, TRUE, expected)
            DbSelectArea("broad_rows")
            Check.Equal(position, i"{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}")
            VAR active := eligible .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.Equal(IIF(active, 1, 0), SqlOptimizationCount("BroadRangePlans") - plans)
            RETURN

        PRIVATE STATIC METHOD VerifyCount(predicate AS STRING, count AS INT, eligible := TRUE AS LOGIC) AS VOID
            Verify("SELECT COUNT(*) FROM broad_rows WHERE " + predicate, {{count}}, eligible)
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
                    Verify("SELECT SUM(Id) FROM broad_rows WHERE 64 < Id", {{523745}})
                    VerifyCount("Id <= 961", 961)
                    // Both ends share the 64-record limit.
                    VerifyCount("Id BETWEEN 33 AND 993", 961)
                    VerifyCount("Id > 30 AND 994 > Id AND Id > 32", 961)
                    VerifyCount("Id BETWEEN 33 AND 992", 960, FALSE)
                    VerifyCount("Id > 65", 960, FALSE)
                    VerifyCount("Twin >= 1 AND Twin <= 1025", 1025)
                    VerifyCount("Twin > 2 AND Twin < 1024", 1021)
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD BitmapConsumers(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                DbGoTop()
                DbSkip(-1)
                // The first 16 keys miss in Rev order. The fallback can exclude those keys.
                Verify("SELECT TOP 2 Id FROM broad_rows WHERE Id <= 1008 ORDER BY Rev", {{1008}, {1007}})
                DbGoTo(0)
                Verify("SELECT (SELECT COUNT(*) FROM broad_rows WHERE Id > 64) AS Hits FROM broad_rows b WHERE b.Id = 7", ;
                    {{960}})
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
        PUBLIC METHOD TypedProbes(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR plans := SqlOptimizationCount("AdaptiveTopPlans")
                VAR retries := SqlOptimizationCount("AdaptiveTopFallbacks")
                Verify("SELECT TOP 2 Id FROM broad_rows WHERE Qty < 1024.999 ORDER BY Rev", {{1024}, {1023}}, FALSE)
                Verify("SELECT TOP 2 Rev FROM broad_rows WHERE DayVal BETWEEN {^2024-01-02} AND {^2024-01-05} ORDER BY Rev", ;
                    {{3}, {4}}, FALSE)
                Verify("SELECT TOP 2 Id FROM broad_rows WHERE Qty <= 2.01 ORDER BY Rev", {{2}, {1}}, FALSE)
                Verify("SELECT TOP 2 Rev FROM broad_rows WHERE DayVal > {^2024-02-29} ORDER BY Rev", {{61}, {62}}, FALSE)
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
                VerifyCount("Id < 1", 0, FALSE)
                VerifyCount("MaybeId > 0", 1024, FALSE)
                VerifyCount("Qty > 1.25", 1024, FALSE)
                VerifyCount("Id > 0 AND Rev > 1", 1024, FALSE)
                VerifyCount("Id > 50 OR Id < 2", 976, FALSE)
                VerifyCount("Id > 0 AND SqlVolatileProbe(Id) > 2", 1023, FALSE)
                DbSetFilter("Id <= 5")
                VerifyCount("Id > 0", 5, FALSE)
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
