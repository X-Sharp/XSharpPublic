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
                VAR hits := SqlOptimizationCount("CorrelationFirstHits")
                Verify(ExistsSql, {{1}, {2}, {3}, {6}}, 4, 3)
                Verify("SELECT k.Seq" + Source + " WHERE NOT EXISTS (SELECT r.Id" + ByTwin, {{4}, {5}, {7}}, 4, 3)
                // Key 7 contains NULL, key 8 has a NULL probe, and a NULL correlation key finds no rows.
                VAR membership := " IN (SELECT r.MaybeId FROM broad_rows r WHERE k.Id = r.Twin)"
                Verify("SELECT k.Seq" + Source + " WHERE k.Item" + membership, {{1}})
                Verify("SELECT k.Seq" + Source + " WHERE k.Item NOT" + membership, {{3}, {4}, {5}, {7}})
                Verify(WhereExists + "r.Extra = 0 AND r.Twin = k.Id)", {{1}, {3}, {6}})
                Verify(WhereExists + "r.Extra = 1 AND r.Twin = k.Id)", {{1}, {2}, {3}})
                Check.Equal(IIF(disabled .OR. !optimize, 0, 6), SqlOptimizationCount("CorrelationFirstHits") - hits)
                // Repeat after an edit. The previous miss must now find the new value.
                DbGoTo(1)
                FieldPut(3, 2000)
                DbGoTo(512)
                Verify(ExistsSql, {{1}, {2}, {3}, {4}, {6}, {7}})
                DbSelectArea("corr_keys")
                Check.Equal(3, (INT)RecNo())
            }, 1024)
            RETURN

        PRIVATE STATIC METHOD VerifyMembership(query AS STRING, expected AS ARRAY) AS VOID
            VAR before := SqlOptimizationCount("CorrelatedInPlans")
            BroadRangeTests.VerifyRows(i"SELECT k.Item IN ({query}) AS Hit, k.Item NOT IN ({query}) AS Miss" + Source, expected)
            Check.Equal(IIF(EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), 2, 0), SqlOptimizationCount("CorrelatedInPlans") - before)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MembershipBuckets(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR broad_rows (Twin I NULL, Item I NULL)
                INSERT INTO broad_rows VALUES (2, 1)
                INSERT INTO broad_rows VALUES (2, .NULL.)
                INSERT INTO broad_rows VALUES (2, 1)
                INSERT INTO broad_rows VALUES (7, .NULL.)
                INSERT INTO broad_rows VALUES (8, 1)
                INSERT INTO broad_rows VALUES (.NULL., 7)
                CREATE CURSOR corr_static (Item I NULL)
                INSERT INTO corr_static VALUES (8)
                INSERT INTO corr_static VALUES (8)
                CreateKeys()
                INSERT INTO corr_keys VALUES (8, 2, 7)
                VAR query := "SELECT r.Item FROM broad_rows r WHERE r.Twin = k.Id"
                VerifyMembership(query, {{TRUE,FALSE}, {NULL,NULL}, {NULL,NULL}, {FALSE,TRUE}, ;
                    {FALSE,TRUE}, {NULL,NULL}, {FALSE,TRUE}, {NULL,NULL}})
                // A second distinct value must retain both the first match and the NULL on a miss.
                INSERT INTO broad_rows VALUES (2, 7)
                VerifyMembership(query, {{TRUE,FALSE}, {NULL,NULL}, {NULL,NULL}, {FALSE,TRUE}, ;
                    {FALSE,TRUE}, {NULL,NULL}, {FALSE,TRUE}, {TRUE,FALSE}})
                // The static branch matches after a NULL-only bucket and makes the empty set nonempty.
                FOREACH VAR op IN <STRING>{" UNION ", " UNION ALL "}
                    VerifyMembership(query + op + "SELECT s.Item FROM corr_static s", ;
                        {{TRUE,FALSE}, {TRUE,FALSE}, {NULL,NULL}, {NULL,NULL}, ;
                         {FALSE,TRUE}, {NULL,NULL}, {FALSE,TRUE}, {TRUE,FALSE}})
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD EqualityKeys(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                RuntimeState.Optimize := optimize
                Verify(WhereExists + "((k.Id)) = (Twin))", {{1}, {2}, {3}, {6}}, 4, 3)
                Verify("SELECT k.Seq" + Source + " WHERE k.Item NOT IN (SELECT r.MaybeId FROM broad_rows r WHERE (r.Twin) == k.Id)", ;
                    {{3}, {4}, {5}, {7}})
                VAR reused := SqlOptimizationCount("CorrelationIndexReuses")
                Verify("SELECT (SELECT r.Rev FROM broad_rows r WHERE k.Id == r.Id) AS Hit, " + ;
                    "(SELECT COUNT(*) FROM broad_rows r WHERE (r.Id) = (k.Id) AND r.Extra = 0) AS Evens" + Source, ;
                    {{1023,1}, {1018,0}, {1023,1}, {NULL,0}, {NULL,0}, {1017,1}, {NULL,0}}, 4, 3)
                Check.Equal(IIF(disabled .OR. !optimize, 0, 1), SqlOptimizationCount("CorrelationIndexReuses") - reused)
                VerifyCardinalityError("SELECT (SELECT r.Id FROM broad_rows r WHERE (k.Id) == r.Twin) AS Hit" + Source)
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD EqualityGuards(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR corr_keys (Seq I, Id I, Code C(1))
                INSERT INTO corr_keys VALUES (1, 2, "A")
                INSERT INTO corr_keys VALUES (2, 2, "B")
                INSERT INTO corr_keys VALUES (3, 3, "C")
                INSERT INTO corr_keys VALUES (4, 4, "D")
                CREATE CURSOR broad_rows (Id I, Part I, Code C(2))
                INSERT INTO broad_rows VALUES (2, 1, "AB")
                INSERT INTO broad_rows VALUES (2, 2, "B")
                INSERT INTO broad_rows VALUES (3, 1, "B")
                INSERT INTO broad_rows VALUES (3, 4, "D")
                // Id binds locally and Seq belongs to the outer query. Both keys and the residual matter.
                VAR sql := WhereExists + "(k.Id) = (Id)"
                VAR plans := SqlOptimizationCount("CorrelatedExistsPlans")
                BroadRangeTests.VerifyRows(sql + " AND ((r.Part) == Seq AND r.Code = 'B '))", {{2}})
                VerifySqlOptimization("CorrelatedExistsPlans", plans)
                plans := SqlOptimizationCount("CorrelatedExistsPlans")
                BroadRangeTests.VerifyRows(WhereExists + "corr_keys.Id = Id OR r.Part = corr_keys.Seq)", {{1}, {2}, {3}, {4}})
                BroadRangeTests.VerifyRows(sql + " AND r.Part < k.Seq)", {{2}, {3}})
                BroadRangeTests.VerifyRows(WhereExists + "(Id) == r.Id)", {{1}, {2}, {3}, {4}})
                DbSetFilter("Part > 0")
                BroadRangeTests.VerifyRows(sql + ")", {{1}, {2}, {3}})
                DbClearFilter()
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                TRY
                    RuntimeState.SetValue(Set.SqlAnsi, FALSE)
                    BroadRangeTests.VerifyRows(sql + " AND (r.Code) = k.Code)", {{1}, {2}})
                    BroadRangeTests.VerifyRows(sql + " AND (r.Code) == k.Code)", {{2}})
                FINALLY
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                END TRY
                Check.Equal(plans, SqlOptimizationCount("CorrelatedExistsPlans"))
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ScalarResults(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                Verify("SELECT (SELECT r.Rev FROM broad_rows r WHERE r.Id = k.Id) AS Hit" + Source, ;
                    {{1023}, {1018}, {1023}, {NULL}, {NULL}, {1017}, {NULL}}, 4, 3)
                VAR reused := SqlOptimizationCount("CorrelationIndexReuses")
                Verify("SELECT (SELECT COUNT(*)" + ByTwin + " AS Hits, (SELECT COUNT(r.MaybeId)" + ByTwin + ;
                    " AS Known, (SELECT SUM(r.MaybeId)" + ByTwin + " AS Total, (SELECT AVG(r.Qty)" + ByTwin + ;
                    " AS Mean, (SELECT MIN(r.Id)" + ByTwin + " AS LowId, (SELECT MAX(r.Id)" + ByTwin + " AS HighId" + Source, ;
                    {{2,2,3,1.5,1,2}, {1,0,NULL,7,7,7}, {2,2,3,1.5,1,2}, {0,0,NULL,NULL,NULL,NULL}, ;
                     {0,0,NULL,NULL,NULL,NULL}, {1,1,8,8,8,8}, {0,0,NULL,NULL,NULL,NULL}})
                Check.Equal(IIF(disabled, 0, 5), SqlOptimizationCount("CorrelationIndexReuses") - reused)

                // Independent AND conditions exclude duplicate keys before scalar cardinality checks.
                VAR scalar := "(SELECT r.Id" + ByTwin
                Verify("SELECT " + scalar + " AS Hit" + Source + " WHERE k.Seq = 2", {{7}})
                VerifyCardinalityError("SELECT " + scalar + " AS Hit" + Source)
                Verify("SELECT k.Seq" + Source + " WHERE k.Seq = 2 AND k.Id = " + scalar, {{2}})
                VerifyCardinalityError("SELECT k.Seq" + Source + " WHERE k.Seq = 1 AND k.Id = " + scalar)
            }, 1024)
            RETURN

        PRIVATE STATIC METHOD VerifyCardinalityError(sql AS STRING) AS VOID
            _TALLY := 77
            VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql + " INTO CURSOR broad_out") })
            Check.Contains("more than one record", failure:Message)
            Check.Equal(77, (INT)_TALLY)
            Check.False(Used("broad_out"))
            RETURN

        PRIVATE STATIC METHOD CreateScanRows() AS VOID
            SET DELETED OFF
            CREATE CURSOR broad_rows (Id I, Twin I NULL, MaybeId I NULL, Qty N(8,2) NULL)
            INSERT INTO broad_rows VALUES (1, 2, 1, 1.25)
            INSERT INTO broad_rows VALUES (1, 2, 3, 2.25)
            INSERT INTO broad_rows VALUES (3, 2, .NULL., .NULL.)
            INSERT INTO broad_rows VALUES (8, 7, .NULL., .NULL.)
            INSERT INTO broad_rows VALUES (7, 8, 8, 8.50)
            INSERT INTO broad_rows VALUES (7, .NULL., 99, 99)
            DbGoTo(2)
            CreateKeys()
            RETURN

        PRIVATE STATIC METHOD VerifyScans(sql AS STRING, expected AS ARRAY, plans AS INT, scans := 1 AS INT, ;
                countGroups := 0 AS INT) AS VOID
            VAR before := SqlOptimizationCount("SharedCorrelationScans")
            VAR scalars := SqlOptimizationCount("CorrelatedScalarPlans")
            VAR grouped := SqlOptimizationCount("GroupedCountPlans")
            BroadRangeTests.VerifyRows(sql, expected)
            VAR active := RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.True(SqlOptimizationCount("SharedCorrelationScans") - before == IIF(active, scans, 0), sql)
            Check.True(SqlOptimizationCount("CorrelatedScalarPlans") - scalars == IIF(active, plans, 0), sql)
            Check.True(SqlOptimizationCount("GroupedCountPlans") - grouped == IIF(active, countGroups, 0), sql)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SharedScans(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateScanRows()
                VAR sql := "SELECT (SELECT COUNT(*)" + ByTwin + " AS Hits, (SELECT CNT(r.MaybeId)" + ByTwin + ;
                    " AS Known, (SELECT SUM(s.MaybeId) FROM broad_rows s WHERE k.Id == s.Twin) AS Total," + ;
                    " (SELECT AVG(r.Qty)" + ByTwin + " AS Mean, (SELECT MIN(r.MaybeId)" + ByTwin + ;
                    " AS LowId, (SELECT MAX(r.MaybeId)" + ByTwin + " AS HighId" + Source
                VerifyScans(sql, {{3,2,4,1.75,1,3}, {1,0,NULL,NULL,NULL,NULL}, {3,2,4,1.75,1,3}, ;
                    {0,0,NULL,NULL,NULL,NULL}, {0,0,NULL,NULL,NULL,NULL}, {1,1,8,8.5,8,8}, {0,0,NULL,NULL,NULL,NULL}}, 6)
                // No output row is available to infer types from.
                __SqlSelect(sql + " WHERE k.Seq = 0 INTO CURSOR broad_out")
                VAR schema := DbStruct()
                VerifySchemaColumn(schema, 1, "N", 10, 0, TRUE)
                VerifySchemaColumn(schema, 3, "I", 4, 0, TRUE)
                VerifySchemaColumn(schema, 4, "N", 16, 2, TRUE)
                VerifyTable(0, sql, TRUE)
                DbSelectArea("broad_rows")
                // A plain field separates two independently shareable groups.
                VAR byPair := " FROM broad_rows r WHERE r.Twin = k.Id AND r.Id = k.Item)"
                VerifyScans("SELECT (SELECT COUNT(*)" + byPair + " AS Hits, (SELECT SUM(r.MaybeId)" + byPair + ;
                    " AS Total, k.Seq, (SELECT CNT(*)" + ByTwin + " AS Twins, (SELECT MAX(r.Id)" + ByTwin + ;
                    " AS HighId" + Source + " WHERE k.Seq <= 3", {{2,4,1,3,3}, {1,NULL,2,1,8}, {0,NULL,3,3,3}}, 4, 2)
                DbSelectArea("corr_keys")
                Check.Equal(3, (INT)RecNo())
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SharedCounts(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateScanRows()
                // Most inner keys have no outer probe.
                FOR VAR n := 1 TO 1024
                    DbAppend()
                    FieldPut(2, n + 3000)
                NEXT
                DbGoTo(2)
                VAR sql := "SELECT (SELECT COUNT(*)" + ByTwin + " AS Hits"
                VerifyScans(sql + Source, {{3}, {1}, {3}, {0}, {0}, {1}, {0}}, 1, 0)
                sql += ", (SELECT CNT(r.Id)" + ByTwin + " AS AllIds, (SELECT COUNT(r.MaybeId)" + ByTwin + " AS Known" + Source
                VerifyScans(sql, {{3,3,2}, {1,1,0}, {3,3,2}, {0,0,0}, {0,0,0}, {1,1,1}, {0,0,0}}, 3)
                Check.True(DbZap())
                VerifyScans(sql + " WHERE k.Seq = 1", {{0,0,0}}, 3)
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SharedLiteralCounts(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                SET DELETED OFF
                CREATE CURSOR broad_rows (Id I, Twin I, Flag L)
                INSERT INTO broad_rows VALUES (0, 2, FALSE)
                INSERT INTO broad_rows VALUES (1, 2, TRUE)
                INSERT INTO broad_rows VALUES (8, 7, FALSE)
                CreateKeys()
                VAR sql := "SELECT (SELECT CNT((0))" + ByTwin + " AS Hits"
                VerifyScans(sql + Source, {{2}, {1}, {2}, {0}, {0}, {0}, {0}}, 1, 0)
                sql += ", (SELECT COUNT(*)" + ByTwin + " AS RowsSeen, (SELECT COUNT(r.Id)" + ByTwin + ;
                    " AS AllIds, (SELECT COUNT(r.Flag)" + ByTwin + " AS Flags" + Source
                VerifyScans(sql, {{2,2,2,2}, {1,1,1,1}, {2,2,2,2}, {0,0,0,0}, {0,0,0,0}, {0,0,0,0}, {0,0,0,0}}, 4, 1, 1)
            }, disabled)
            RETURN

        [Fact];
        PUBLIC METHOD SharedScanGuards() AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateScanRows()
                VAR before := SqlOptimizationCount("SharedCorrelationScans")
                VAR prefix := "SELECT (SELECT COUNT(*)" + ByTwin + " AS Hits, "
                VAR suffix := Source + " WHERE k.Seq = 1"
                VAR minimum := "(SELECT MIN(r.Id)" + ByTwin + " AS LowId"
                BroadRangeTests.VerifyRows(prefix + "k.Seq, " + minimum + suffix, {{3,1,1}})
                BroadRangeTests.VerifyRows(prefix + "(SELECT COUNT(DISTINCT r.Id)" + ByTwin + " AS Kinds" + suffix, {{3,2}})
                BroadRangeTests.VerifyRows(prefix + "(SELECT COUNT(DISTINCT 1)" + ByTwin + " AS Kinds" + suffix, {{3,1}})
                BroadRangeTests.VerifyRows(prefix + "(SELECT COUNT(1 + 1)" + ByTwin + " AS Exprs" + suffix, {{3,3}})
                BroadRangeTests.VerifyRows(prefix + "(SELECT SUM(r.Id + 1)" + ByTwin + " AS Total" + suffix, {{3,8}})
                VAR secondCount := prefix + "(SELECT COUNT(*) FROM broad_rows r WHERE "
                BroadRangeTests.VerifyRows(secondCount + "r.Twin = k.Item) AS ByItem" + suffix, {{3,0}})
                BroadRangeTests.VerifyRows(secondCount + "r.Id = k.Id) AS ById" + suffix, {{3,0}})
                BroadRangeTests.VerifyRows(secondCount + "r.Twin = k.Id AND r.Id = 3) AS Third" + suffix, {{3,1}})
                BroadRangeTests.VerifyRows(secondCount + "r.Twin = k.Id UNION SELECT COUNT(*)" + ByTwin + " AS Merged" + suffix, {{3,3}})
                BroadRangeTests.VerifyRows("SELECT (SELECT COUNT(*) FROM broad_rows r WHERE r.Twin = k.Id AND r.Id = k.Item) AS Hits," + ;
                    " (SELECT SUM(r.MaybeId) FROM broad_rows r WHERE r.Id = k.Item AND r.Twin = k.Id) AS Total" + suffix, {{2,4}})
                // WHERE binds the outer alias. The projection reads the original work area.
                VAR shadow := " FROM broad_rows r WHERE r.Twin = broad_rows.Id)"
                BroadRangeTests.VerifyRows("SELECT (SELECT COUNT(*)" + shadow + " AS Hits, (SELECT SUM(broad_rows.Id)" + ;
                    shadow + " AS Total FROM corr_keys broad_rows WHERE broad_rows.Seq = 1", {{3,3}})
                VAR sql := prefix + minimum + suffix
                BroadRangeTests.VerifyRows(sql + " AND SqlVolatileProbe(k.Seq) = 1", {{3,1}})
                CREATE CURSOR corr_other (Id I, Twin I NULL)
                INSERT INTO corr_other VALUES (9, 2)
                DbSelectArea("broad_rows")
                BroadRangeTests.VerifyRows(prefix + "(SELECT MIN(r.Id) FROM corr_other r WHERE r.Twin = k.Id) AS LowId" + suffix, {{3,9}})
                BroadRangeTests.VerifyRows(prefix + minimum + Source + ", corr_other t WHERE k.Seq = 1", {{3,1}})
                DbSetFilter("Id > 1")
                BroadRangeTests.VerifyRows(sql, {{3,1}})
                DbClearFilter()
                DbDelete()
                SET DELETED ON
                BroadRangeTests.VerifyRows(sql, {{2,1}})
                SET DELETED OFF
                Check.True(MakeTransactable())
                BEGIN TRANSACTION
                TRY
                    BroadRangeTests.VerifyRows(sql, {{3,1}})
                FINALLY
                    ROLLBACK
                END TRY
                INDEX ON Twin TAG bytwin
                OrdSetFocus(0)
                BroadRangeTests.VerifyRows(sql, {{3,1}})
                Check.Equal(before, SqlOptimizationCount("SharedCorrelationScans"))
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ReuseIsolation(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                VAR reused := SqlOptimizationCount("CorrelationIndexReuses")
                // A first hit cannot satisfy COUNT. A complete list can be filtered again for MIN.
                BroadRangeTests.VerifyRows("SELECT EXISTS (SELECT r.Id" + ByTwin + " AS Hit, (SELECT COUNT(*)" + ByTwin + ;
                    " AS Hits, (SELECT MIN(r.Id) FROM broad_rows r WHERE r.Twin = k.Id AND r.Extra = 0) AS EvenId," + ;
                    " (SELECT COUNT(*) FROM broad_rows r WHERE r.Twin = k.Item) AS ByItem," + ;
                    " (SELECT COUNT(*) FROM broad_rows r WHERE r.Id = k.Item) AS ById" + Source, ;
                    {{TRUE,2,2,0,1}, {TRUE,1,NULL,1,1}, {TRUE,2,2,1,1}, {FALSE,0,NULL,0,0}, ;
                     {FALSE,0,NULL,1,1}, {TRUE,1,8,0,0}, {FALSE,0,NULL,1,1}})
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("CorrelationIndexReuses") - reused)

                // Cache a complete miss for this statement only.
                UPDATE corr_keys SET Id = 1
                DbSelectArea("broad_rows")
                VAR sql := "SELECT (SELECT COUNT(*)" + ByTwin + " AS Hits, (SELECT MIN(r.Id)" + ByTwin + ;
                    " AS MinId" + Source + " WHERE k.Seq = 1"
                Verify(sql, {{0,NULL}}, 1, 0)
                DbGoTo(1)
                FieldPut(3, 1)
                DbGoTo(512)
                Verify(sql, {{1,1024}}, 1, 1)
                Check.Equal(IIF(disabled, 0, 3), SqlOptimizationCount("CorrelationIndexReuses") - reused)
            }, 1024)
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD BitmapResiduals(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                // Id 1500 is the first physical match for key 2. Only the later two pass the low range.
                DbGoTo(37)
                FieldPut(3, 2)
                DbGoTo(512)
                CreateKeys()
                RuntimeState.Optimize := optimize
                VAR bitmaps := SqlOptimizationCount("CorrelationBitmapProbes")
                VAR firstHits := SqlOptimizationCount("CorrelationFirstHits")
                VAR low := " FROM broad_rows r WHERE r.Twin = k.Id AND r.Id <= 1024)"
                Verify("SELECT k.Seq" + Source + " WHERE EXISTS (SELECT r.Id" + low, {{1}, {2}, {3}, {6}}, 4, 5)
                Check.Equal(firstHits, SqlOptimizationCount("CorrelationFirstHits"))
                Verify("SELECT k.Seq" + Source + " WHERE k.Item IN (SELECT r.MaybeId" + low, {{1}}, 4, 5)
                Verify("SELECT k.Seq" + Source + " WHERE k.Item < ANY (SELECT r.Id" + low, {{1}}, 4, 5)
                VAR reused := SqlOptimizationCount("CorrelationIndexReuses")
                // Both residuals and the unrestricted count must see the same unfiltered record list.
                Verify("SELECT (SELECT COUNT(r.Id)" + low + " AS Lo, " + ;
                    "(SELECT CNT(*) FROM broad_rows r WHERE r.Twin = k.Id AND r.Id >= 500) AS Hi, " + ;
                    "(SELECT COUNT(*)" + ByTwin + " AS Hits" + Source, ;
                    {{2,1,3}, {1,0,1}, {2,1,3}, {0,0,0}, {0,0,0}, {1,0,1}, {0,0,0}}, 4, 5)
                Check.Equal(IIF(disabled .OR. !optimize, 0, 2), SqlOptimizationCount("CorrelationIndexReuses") - reused)
                Check.Equal(IIF(disabled .OR. !optimize, 0, 5), SqlOptimizationCount("CorrelationBitmapProbes") - bitmaps)
                Verify("SELECT k.Seq" + Source + " WHERE k.Seq = 2 AND k.Id = (SELECT r.Id" + low, {{2}}, 4, 5)
                VerifyCardinalityError("SELECT k.Seq" + Source + " WHERE k.Seq = 1 AND k.Id = (SELECT r.Id" + low)
            }, 1536)
            RETURN

        [Fact];
        PUBLIC METHOD BitmapBudget() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                UPDATE broad_rows SET Twin = IIF(Id <= 128, 2, 0)
                CreateKeys()
                VAR bitmaps := SqlOptimizationCount("CorrelationBitmapProbes")
                VAR fallbacks := SqlOptimizationCount("CorrelationIndexFallbacks")
                VAR sql := "SELECT (SELECT COUNT(r.Id) FROM broad_rows r WHERE r.Twin = k.Id AND r.Id <= "
                VAR suffix := ") AS Hits" + Source
                LOCAL expected := {{128}, {0}, {128}, {0}, {0}, {0}, {0}} AS ARRAY
                Verify(sql + "0" + suffix, {{0}, {0}, {0}, {0}, {0}, {0}, {0}}, 0, 0, 0)
                Verify(sql + "1023" + suffix, expected, 0, 0, 0)
                Verify(sql + "1024" + suffix, expected, 4, 128)
                Check.Equal(fallbacks, SqlOptimizationCount("CorrelationIndexFallbacks"))
                // One more key match exceeds 1/8 of the bitmap, even though it fits 1/8 of the table.
                DbGoTo(1920)
                FieldPut(3, 2)
                DbGoTo(512)
                BroadRangeTests.VerifyRows(sql + "1024" + suffix, {{129}, {0}, {129}, {0}, {0}, {0}, {0}})
                Check.Equal(fallbacks + 1, SqlOptimizationCount("CorrelationIndexFallbacks"))
                Check.Equal(bitmaps + 1, SqlOptimizationCount("CorrelationBitmapProbes"))
            }, 2048)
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

        [Theory, InlineData(1024, 32), InlineData(2048, 64)];
        PUBLIC METHOD SelectiveOuter(size AS INT, limit AS INT) AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CREATE CURSOR corr_keys (Seq I, Id I, Part I, Maybe I NULL)
                FOR VAR n := 1 TO 1024
                    DbAppend()
                    FieldPut(1, n)
                    FieldPut(2, n)
                    FieldPut(3, IIF(n <= limit, 1, IIF(n < 1024 - limit, 2, 3)))
                    FieldPut(4, n)
                NEXT
                INDEX ON Seq TAG byseq
                INDEX ON Part TAG bypart
                INDEX ON Maybe TAG bymaybe
                OrdSetFocus(0)
                DbGoTo(300)
                DbSelectArea("broad_rows")
                VAR sql := "SELECT COUNT(*)" + Source + " WHERE "
                VAR exists := "EXISTS (SELECT r.Id FROM broad_rows r WHERE r.Id = k.Id)"
                VAR selections := SqlOptimizationCount("CorrelationOuterSelections")
                Verify(sql + "k.Seq = 0 AND " + exists, {{0}}, 0, 0)
                Verify(sql + "1 = k.Seq AND " + exists, {{1}}, 1, 1)
                Verify(sql + "k.Seq IN (9,3,9) AND " + exists, {{2}}, 2, 2)
                Verify(sql + "(k.Seq = 9 OR k.Seq = 3) AND " + exists, {{2}}, 2, 2)
                Verify(sql + "k.Part = 1 AND " + exists, {{limit}}, limit, limit)
                Verify(sql + "k.Seq = 7 AND k.Id IN (SELECT r.Id" + ByTwin, {{1}}, 1, 1)
                Verify(sql + "k.Seq = 2 AND 2 = (SELECT COUNT(*)" + ByTwin, {{1}}, 1, 2)
                Verify(sql + "k.Seq = 2 AND 2 = (SELECT CNT(r.Id)" + ByTwin, {{1}}, 1, 2)
                VAR scalar := "(SELECT r.Id" + ByTwin
                Verify("SELECT " + scalar + " AS Hit" + Source + " WHERE k.Seq = 7", {{7}}, 1, 1)
                Check.Equal(selections + 9, SqlOptimizationCount("CorrelationOuterSelections"))

                // The final key ends at EOF and exceeds the limit by exactly one row.
                Verify(sql + "k.Part = 3 AND " + exists, {{limit + 1}}, 0, 0, 0)
                Verify(sql + "k.Id = 7 AND " + exists, {{1}}, 0, 0, 0)
                Verify(sql + "k.Maybe = 7 AND " + exists, {{1}}, 0, 0, 0)
                Verify(sql + "k.Seq IN (7,.NULL.) AND " + exists, {{1}}, 0, 0, 0)
                Verify(sql + "k.Seq = 7 OR " + exists, {{1024}}, 0, 0, 0)
                Verify(sql + "k.Seq = 7 AND 0 = (SELECT COUNT(r.MaybeId)" + ByTwin, {{1}}, 0, 0, 0)
                Verify(sql + "k.Seq = 2 AND 1 = (SELECT COUNT(DISTINCT r.Twin)" + ByTwin, {{1}}, 0, 0, 0)
                Verify(sql + "k.Seq = 7 AND 7 = (SELECT SUM(r.Id)" + ByTwin, {{1}}, 0, 0, 0)
                Verify(sql + "k.Seq = 7 AND k.Id = " + scalar, {{1}}, 0, 0, 0)
                VerifyCardinalityError(sql + "k.Seq = 2 AND k.Id = " + scalar)
                Check.Equal(selections + 9, SqlOptimizationCount("CorrelationOuterSelections"))

                VAR reused := SqlOptimizationCount("CorrelationCandidateReuses")
                Verify(sql + i"k.Seq BETWEEN {1025 - limit} AND 1024 AND " + exists, {{limit}}, limit, limit)
                Verify(sql + i"101 <= k.Seq AND k.Seq < {101 + limit} AND k.Id IN (SELECT r.Id" + ByTwin, {{limit}}, limit, limit)
                Check.Equal(reused + 2, SqlOptimizationCount("CorrelationCandidateReuses"))
                Verify(sql + "k.Seq < 1 AND " + exists, {{0}}, 0, 0)
                Verify(sql + "k.Part <= 1 AND " + exists, {{limit}}, limit, limit)
                Verify(sql + "k.Seq > 100 AND k.Seq <= 103 AND " + exists, {{3}}, 4, 4)
                Verify(sql + "k.Part > 2 AND k.Part <= 3 AND " + exists, {{limit + 1}}, 0, 0, 0)
                Verify(sql + i"k.Seq <= {limit + 1} AND " + exists, {{limit + 1}}, 0, 0, 0)
                Verify(sql + "k.Maybe BETWEEN 2 AND 3 AND " + exists, {{2}}, 0, 0, 0)
                Verify(sql + "k.Seq NOT BETWEEN 2 AND 1023 AND " + exists, {{2}}, 0, 0, 0)

                // An empty global group reads the first physical row, even when WHERE rejected every candidate.
                VAR grouped := "SELECT COUNT(*), EXISTS (SELECT r.Id FROM broad_rows r WHERE r.Id = k.Id AND r.Id = 1) AS Hit" + Source + " WHERE "
                Verify(grouped + "k.Seq = 7 AND NOT " + exists, {{0,TRUE}}, 1, 1)
                Verify(grouped + "k.Seq = 0 AND " + exists, {{0,TRUE}}, 0, 0)
                // Projection and WHERE must agree about the eligible keys.
                VAR projection := "SELECT (SELECT COUNT(*)" + ByTwin + " AS Hits" + Source + " WHERE "
                BroadRangeTests.VerifyRows(projection + "k.Seq = 7 AND k.Id = " + scalar, {{1}})
                BroadRangeTests.VerifyRows(projection + "k.Seq BETWEEN 6 AND 8 AND k.Id = " + scalar, {{1}, {1}, {1}})
                VerifyCardinalityError(projection + "k.Seq BETWEEN 2 AND 8 AND k.Id = " + scalar)
                DbSelectArea("corr_keys")
                Check.Equal(300, (INT)RecNo())
                Check.Equal(0, (INT)IndexOrd())
            }, size)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD OuterRanges(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                SELECT Id FROM broad_rows INTO CURSOR corr_keys READWRITE
                INDEX ON Id TAG byid
                OrdSetFocus(0)
                DbGoTo(300)
                DbSelectArea("broad_rows")
                VAR byKey := " FROM corr_keys k WHERE k.Id = r.Twin)"
                VAR sql := "SELECT r.Id, (SELECT COUNT(*)" + byKey + " AS Hits, (SELECT MIN(k.Id)" + byKey + ;
                    " AS LowId FROM broad_rows r WHERE "
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byid",, isDesc)
                    OrdSetFocus(0)
                    DbGoTo(512)
                    // Physical order is descending. Ids 1 and 2 share a lookup key.
                    Verify(sql + "r.Id BETWEEN 1 AND 4 AND r.Extra = 0", {{4,1,4}, {2,1,2}}, 3, 3)
                    Verify(sql + "1 <= r.Id AND r.Id < 4", {{3,1,3}, {2,1,2}, {1,1,2}}, 2, 2)
                    Verify(sql + "r.Id > 2 AND r.Id < 11", ;
                        {{10,1,10}, {9,1,9}, {8,1,8}, {7,1,7}, {6,1,6}, {5,1,5}, {4,1,4}, {3,1,3}}, 8, 8)
                    Verify(sql + "r.Id > 2 AND r.Id <= 4", {{4,1,4}, {3,1,3}}, 3, 3)
                    IF !disabled
                        // Check probe budgets without repeating a full inner scan for every outer row.
                        VAR count := "SELECT COUNT(*) FROM broad_rows r WHERE "
                        VAR exists := " AND EXISTS (SELECT k.Id" + byKey
                        Verify(count + "r.Id > 1016" + exists, {{8}}, 7, 7)
                        Verify(count + "r.Id > 10 AND r.Id < 43" + exists, {{32}}, 32, 32)
                        Verify(count + "r.Id > 959" + exists, {{65}}, 0, 0, 0)
                    ENDIF
                NEXT
                Verify(sql + "r.DayKey BETWEEN {^2024-01-03} AND {^2024-01-04}", {{4,1,4}, {3,1,3}}, 2, 2)
                Verify(sql + "r.Qty < 1.25", {{1,1,2}}, 1, 1)
                RuntimeState.FloatDelta := 0.0001
                Verify(sql + "r.Qty < 1.25", {{1,1,2}}, 0, 0, 0)
                DbSelectArea("corr_keys")
                Check.Equal(300, (INT)RecNo())
                Check.Equal(0, (INT)IndexOrd())
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DuplicateRuns(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                UPDATE broad_rows SET Twin = IIF(Id <= 64, 2, IIF(Id <= 129, 7, IIF(Id <= 195, 8, 0)))
                CreateKeys()
                VAR sql := "SELECT (SELECT COUNT(*)" + ByTwin + " AS Hits, (SELECT MIN(r.Id)" + ByTwin + " AS MinId" + Source
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("bytwin",, isDesc)
                    OrdSetFocus(0)
                    DbGoTo(512)
                    VAR spans := SqlOptimizationCount("CorrelationSpanCounts")
                    VAR reused := SqlOptimizationCount("CorrelationIndexReuses")
                    Verify(ExistsSql, {{1}, {2}, {3}, {6}}, 4, 3)
                    // Runs of 64, 65 and 66. Only the last needs ranks and MIN needs every record.
                    BroadRangeTests.VerifyRows(sql, {{64,1}, {65,65}, {64,1}, {0,NULL}, {0,NULL}, {66,130}, {0,NULL}})
                    Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("CorrelationSpanCounts") - spans)
                    Check.Equal(reused, SqlOptimizationCount("CorrelationIndexReuses"))
                NEXT
                DbGoTo(2048 - 195)
                FieldPut(3, 7)
                DbGoTo(512)
                VAR before := SqlOptimizationCount("CorrelationSpanCounts")
                BroadRangeTests.VerifyRows("SELECT (SELECT CNT(*)" + ByTwin + " AS Hits" + Source, ;
                    {{64}, {66}, {64}, {0}, {0}, {66}, {0}})
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("CorrelationSpanCounts") - before)
            }, 2048)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TypedSpans(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                UPDATE broad_rows SET Twin = IIF(Id <= 512, -7, 2147483647)
                CREATE CURSOR corr_keys (Id I, Qty N(8,3), DayKey D)
                INSERT INTO corr_keys VALUES (2147483647, 1.25, {^2024-03-01})
                INSERT INTO corr_keys VALUES (-7, -2.50, {^2024-01-01})
                DbSelectArea("broad_rows")
                FOREACH VAR reverse IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("bytwin",, reverse)
                    OrdSetFocus(0)
                    DbGoTo(512)
                    VAR before := SqlOptimizationCount("CorrelationSpanCounts")
                    // Two broad integer keys share the minimum budget. The successor of -7 is absent.
                    BroadRangeTests.VerifyRows("SELECT (SELECT COUNT(*)" + ByTwin + ;
                        " AS Hits, (SELECT COUNT(*) FROM broad_rows r WHERE r.Qty = k.Qty) AS Amounts," + ;
                        " (SELECT COUNT(*) FROM broad_rows r WHERE r.DayKey = k.DayKey) AS Days" + Source, ;
                        {{512,64,959}, {512,960,63}})
                    Check.Equal(IIF(disabled, 0, 4), SqlOptimizationCount("CorrelationSpanCounts") - before)
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD FieldCounts(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                UPDATE broad_rows SET Twin = IIF(Id <= 512, 2, IIF(Id = 513, 7, 0))
                CreateKeys()
                VAR spans := SqlOptimizationCount("CorrelationSpanCounts")
                // Only the first two counts can use the full duplicate run.
                BroadRangeTests.VerifyRows("SELECT (SELECT COUNT(r.Id)" + ByTwin + " AS Hits, (SELECT CNT(r.DayKey)" + ByTwin + ;
                    " AS Days, (SELECT COUNT(r.MaybeId)" + ByTwin + " AS Known, (SELECT COUNT(DISTINCT r.Extra)" + ByTwin + ;
                    " AS Kinds, (SELECT COUNT(r.Id + 1)" + ByTwin + ;
                    " AS Exprs, (SELECT COUNT(r.Id) FROM broad_rows r WHERE r.Twin = k.Id AND r.Extra = 0) AS Evens" + Source, ;
                    {{512,512,511,2,512,256}, {1,1,1,1,1,0}, {512,512,511,2,512,256}, ;
                     {0,0,0,0,0,0}, {0,0,0,0,0,0}, {0,0,0,0,0,0}, {0,0,0,0,0,0}})
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("CorrelationSpanCounts") - spans)
                spans := SqlOptimizationCount("CorrelationSpanCounts")
                BroadRangeTests.VerifyRows("SELECT (SELECT COUNT((1))" + ByTwin + " AS Hits, " + ;
                    "(SELECT CNT(DISTINCT 1)" + ByTwin + " AS Kinds" + Source, ;
                    {{512,1}, {1,1}, {512,1}, {0,0}, {0,0}, {0,0}, {0,0}})
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("CorrelationSpanCounts") - spans)
            }, 1024)
            RETURN

        [Theory, InlineData(1024, 128), InlineData(4096, 256)];
        PUBLIC METHOD TraversalLimit(size AS INT, limit AS INT) AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                __SqlUpdate(i"UPDATE broad_rows SET Twin = IIF(Id < {limit}, 2, IIF(Id = {limit}, 7, 0))")
                CreateKeys()
                // DISTINCT requires the actual records, even though Id is unique.
                VAR sql := "SELECT (SELECT COUNT(DISTINCT r.Id)" + ByTwin + " AS Hits" + Source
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
                BroadRangeTests.VerifyRows(ExistsSql, {{1}, {2}, {3}, {6}})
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
