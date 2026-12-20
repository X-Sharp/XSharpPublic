USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS AdaptiveCorrelationTests
        PRIVATE CONST Source := " FROM corr_keys k" AS STRING
        PRIVATE CONST ByTwin := " FROM broad_rows r WHERE r.Twin = k.Id)" AS STRING
        PRIVATE CONST WhereExists := "SELECT k.Seq FROM corr_keys k WHERE EXISTS (SELECT r.Id FROM broad_rows r WHERE " AS STRING
        PRIVATE CONST ExistsSql := WhereExists + "r.Twin = k.Id)" AS STRING

        PRIVATE STATIC METHOD CreateKeys() AS VOID
            CREATE CURSOR corr_keys (Seq I, Id I NULL, Item I NULL)
            INSERT INTO corr_keys VALUES (1, 2, 1)
            INSERT INTO corr_keys VALUES (2, 7, 8)
            INSERT INTO corr_keys VALUES (3, 2, 9)
            INSERT INTO corr_keys VALUES (4, 2000, .NULL.)
            INSERT INTO corr_keys VALUES (5, .NULL., 7)
            INSERT INTO corr_keys VALUES (6, 8, .NULL.)
            INSERT INTO corr_keys VALUES (7, 2000, 7)
            DbGoTo(3)
            DbSelectArea("broad_rows")
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, probes := 4 AS INT, rows := 4 AS INT, plans := 1 AS INT) AS VOID
            VAR before := SqlOptimizationCount("CorrelationIndexPlans")
            VAR seeks := SqlOptimizationCount("CorrelationIndexProbes")
            VAR accepted := SqlOptimizationCount("CorrelationIndexRows")
            BroadRangeTests.VerifyRows(sql, expected)
            IF !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
                plans := 0
            ENDIF
            Check.True(SqlOptimizationCount("CorrelationIndexPlans") - before == plans, sql)
            Check.Equal(probes * plans, SqlOptimizationCount("CorrelationIndexProbes") - seeks)
            Check.Equal(rows * plans, SqlOptimizationCount("CorrelationIndexRows") - accepted)
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD Membership(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                RuntimeState.Optimize := optimize
                Verify(ExistsSql, {{1}, {2}, {3}, {6}})
                Verify("SELECT k.Seq" + Source + " WHERE NOT EXISTS (SELECT r.Id" + ByTwin, {{4}, {5}, {7}})
                // Key 7 contains NULL, key 8 has a NULL probe, and a NULL correlation key finds no rows.
                VAR membership := " IN (SELECT r.MaybeId FROM broad_rows r WHERE k.Id = r.Twin)"
                Verify("SELECT k.Seq" + Source + " WHERE k.Item" + membership, {{1}})
                Verify("SELECT k.Seq" + Source + " WHERE k.Item NOT" + membership, {{3}, {4}, {5}, {7}})
                Verify(WhereExists + "r.Extra = 0 AND r.Twin = k.Id)", {{1}, {3}, {6}})
                // Repeat after an edit. The previous miss must now find the new value.
                DbGoTo(1)
                FieldPut(3, 2000)
                DbGoTo(512)
                Verify(ExistsSql, {{1}, {2}, {3}, {4}, {6}, {7}}, 4, 5)
                DbSelectArea("corr_keys")
                Check.Equal(3, (INT)RecNo())
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ScalarResults(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                Verify("SELECT (SELECT r.Rev FROM broad_rows r WHERE r.Id = k.Id) AS Hit" + Source, ;
                    {{1023}, {1018}, {1023}, {NULL}, {NULL}, {1017}, {NULL}}, 4, 3)
                Verify("SELECT (SELECT COUNT(*)" + ByTwin + " AS Hits, (SELECT COUNT(r.MaybeId)" + ByTwin + ;
                    " AS Known, (SELECT SUM(r.MaybeId)" + ByTwin + " AS Total, (SELECT AVG(r.Qty)" + ByTwin + ;
                    " AS Mean, (SELECT MIN(r.Id)" + ByTwin + " AS LowId, (SELECT MAX(r.Id)" + ByTwin + " AS HighId" + Source, ;
                    {{2,2,3,1.5,1,2}, {1,0,NULL,7,7,7}, {2,2,3,1.5,1,2}, {0,0,NULL,NULL,NULL,NULL}, ;
                     {0,0,NULL,NULL,NULL,NULL}, {1,1,8,8,8,8}, {0,0,NULL,NULL,NULL,NULL}}, 4, 4, 6)

                // Projection cardinality is checked only for included rows. WHERE checks before short circuiting.
                VAR scalar := "(SELECT r.Id" + ByTwin
                Verify("SELECT " + scalar + " AS Hit" + Source + " WHERE k.Seq = 2", {{7}})
                FOREACH VAR sql IN <STRING>{"SELECT " + scalar + " AS Hit" + Source, ;
                        "SELECT k.Seq" + Source + " WHERE k.Seq = 2 AND k.Id = " + scalar}
                    _TALLY := 77
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql + " INTO CURSOR broad_out") })
                    Check.Contains("more than one record", failure:Message)
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("broad_out"))
                NEXT
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TypedKeys(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                DbGoTo(1023)
                FieldPut(5, -2.50)
                DbGoTo(512)
                CREATE CURSOR corr_keys (Seq I, Qty N(8,3), DayKey D)
                INSERT INTO corr_keys VALUES (1, -2.50, {^2024-02-29})
                INSERT INTO corr_keys VALUES (2, 7.001, {^2023-12-31})
                INSERT INTO corr_keys VALUES (3, 7, {^2024-01-01})
                DbSelectArea("broad_rows")
                VAR qty := WhereExists + "r.Qty = k.Qty)"
                Verify(qty, {{1}, {3}}, 3, 2)
                Verify(WhereExists + "r.DayKey = k.DayKey)", {{1}, {3}}, 3, 2)
                RuntimeState.FloatDelta := 0.0001
                Verify(qty, {{1}, {3}}, 0, 0, 0)
            }, 1024)
            RETURN

        [Theory, InlineData(1023, 0), InlineData(1024, 32), InlineData(2048, 64)];
        PUBLIC METHOD InputLimits(size AS INT, limit AS INT) AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CREATE CURSOR corr_keys (Id I)
                FOR VAR n := 1 TO limit
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                VAR sql := "SELECT COUNT(*)" + Source + " WHERE EXISTS (SELECT r.Id FROM broad_rows r WHERE r.Id = k.Id)"
                IF limit > 0
                    DbSelectArea("broad_rows")
                    Verify(sql, {{limit}}, limit, limit)
                    DbSelectArea("corr_keys")
                ENDIF
                INSERT INTO corr_keys VALUES (1)
                DbSelectArea("broad_rows")
                Verify(sql, {{limit + 1}}, 0, 0, 0)
            }, size)
            RETURN

        [Theory, InlineData(1024, 128), InlineData(4096, 256)];
        PUBLIC METHOD TraversalLimit(size AS INT, limit AS INT) AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                __SqlUpdate(i"UPDATE broad_rows SET Twin = IIF(Id < {limit}, 2, IIF(Id = {limit}, 7, 0))")
                CreateKeys()
                VAR sql := "SELECT (SELECT COUNT(*)" + ByTwin + " AS Hits" + Source
                Verify(sql, {{limit - 1}, {1}, {limit - 1}, {0}, {0}, {0}, {0}}, 4, limit)
                // One additional record exceeds the combined limit. No partial counts may survive.
                DbGoTo(size - limit)
                FieldPut(3, 2)
                DbGoTo(512)
                VAR fallbacks := SqlOptimizationCount("CorrelationIndexFallbacks")
                VAR rows := SqlOptimizationCount("CorrelationIndexRows")
                BroadRangeTests.VerifyRows(sql, {{limit}, {1}, {limit}, {0}, {0}, {0}, {0}})
                Check.Equal(fallbacks + 1, SqlOptimizationCount("CorrelationIndexFallbacks"))
                Check.Equal(rows, SqlOptimizationCount("CorrelationIndexRows"))
            }, size)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD EmptyAggregate(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                CREATE CURSOR corr_keys (Id I)
                DbSelectArea("broad_rows")
                // An empty global group reads the EOF field default, which has no physical outer key.
                VAR exists := "EXISTS (SELECT r.Id" + ByTwin
                Verify("SELECT COUNT(*)" + Source + " WHERE " + exists, {{0}}, 0, 0)
                Verify("SELECT COUNT(*)" + Source + " HAVING " + exists, {{0}}, 0, 0, 0)
                Verify("SELECT COUNT(*), " + exists + " AS Hit" + Source, {{0, TRUE}}, 0, 0, 0)
            })
            RETURN

        [Fact];
        PUBLIC METHOD SourceGuards() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CreateKeys()
                VAR probes := SqlOptimizationCount("CorrelationIndexProbes")
                INDEX ON Extra TAG partial FOR Extra = 0
                OrdSetFocus(0)
                BroadRangeTests.VerifyRows(WhereExists + "r.Extra = k.Item)", {{1}})
                OrdSetFocus("byid")
                BroadRangeTests.VerifyRows(ExistsSql, {{1}, {2}, {3}, {6}})
                OrdSetFocus(0)
                DbSetFilter("Id <> 7")
                BroadRangeTests.VerifyRows(ExistsSql, {{1}, {3}, {6}})
                DbClearFilter()
                DbGoTo(1018)
                DbDelete()
                DbGoTo(512)
                SET DELETED ON
                BroadRangeTests.VerifyRows(ExistsSql, {{1}, {3}, {6}})
                SET DELETED OFF
                Check.True(MakeTransactable())
                BEGIN TRANSACTION
                TRY
                    BroadRangeTests.VerifyRows(ExistsSql, {{1}, {2}, {3}, {6}})
                FINALLY
                    ROLLBACK
                END TRY
                CREATE TABLE corr_disk FREE (Id I)
                INSERT INTO corr_disk VALUES (2)
                VAR path := DBF()
                DbCloseArea()
                Check.True(DbUseArea(TRUE, "DBFVFP", path, "corr_disk", TRUE, FALSE))
                DbSelectArea("broad_rows")
                BroadRangeTests.VerifyRows("SELECT k.Id FROM corr_disk k WHERE EXISTS (SELECT r.Id" + ByTwin, {{2}})
                Check.Equal(probes, SqlOptimizationCount("CorrelationIndexProbes"))
            }, 1024)
            RETURN

        [Fact];
        PUBLIC METHOD ExpressionGuards() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CreateKeys()
                VAR probes := SqlOptimizationCount("CorrelationIndexProbes")
                BroadRangeTests.VerifyRows(ExistsSql + " AND SqlVolatileProbe(k.Seq) = 2", {{2}})
                BroadRangeTests.VerifyRows(WhereExists + "r.Id = k.Item AND r.Twin = k.Id)", {{1}})
                BroadRangeTests.VerifyRows("SELECT (SELECT r.Rev + 1 FROM broad_rows r WHERE r.Id = k.Id) AS Hit" + ;
                    Source + " WHERE k.Seq = 2", {{1019}})
                // Even an unused inner key must fail if the failing expression precedes the equality.
                Check.ThrowsAny<OverflowException>({ => __SqlSelect(WhereExists + ;
                    "CAST(r.Id + 2147483646 AS I) > 0 AND r.Twin = k.Id) INTO CURSOR broad_out") })
                Check.False(Used("broad_out"))
                VAR clause := "WHERE EXISTS (SELECT r.Id FROM broad_rows r WHERE r.Twin = corr_keys.Id)"
                __SqlUpdate("UPDATE corr_keys SET Item = 0 " + clause)
                Check.Equal(4, (INT)_TALLY)
                __SqlDelete("DELETE FROM corr_keys " + clause)
                Check.Equal(4, (INT)_TALLY)
                Check.Equal(probes, SqlOptimizationCount("CorrelationIndexProbes"))
            }, 1024)
            RETURN
    END CLASS
END NAMESPACE
