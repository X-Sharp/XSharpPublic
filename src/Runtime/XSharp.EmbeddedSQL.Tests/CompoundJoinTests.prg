USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS CompoundJoinTests
        PRIVATE CONST InnerQuery := "SELECT COUNT(*) FROM broad_rows r INNER JOIN join_keys j ON r.Id = j.Id WHERE " AS STRING

        PRIVATE STATIC METHOD CreateKeys(size := 60 AS INT) AS VOID
            CREATE CURSOR join_keys (Id I, Rev I)
            // Keys 7..65 and a duplicate 64, in a different record order than broad_rows.
            FOR VAR n := 1 TO size
                DbAppend()
                FieldPut(1, IIF(n == 1, 64, n + 5))
                FieldPut(2, n)
            NEXT
            INDEX ON Id TAG keyid
            INDEX ON Rev TAG keyrev
            OrdSetFocus(0)
            DbGoTo(2)
            DbSelectArea("broad_rows")
            RETURN

        PRIVATE STATIC METHOD VerifyPrefilter(sql AS STRING, expected AS ARRAY, entries := -1 AS INT) AS VOID
            VAR plans := SqlOptimizationCount("WherePrefilteredJoins")
            VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
            BroadRangeTests.VerifyRows(sql, expected)
            VerifySqlOptimization("WherePrefilteredJoins", plans)
            IF entries >= 0
                Check.True(QueryOptimizerDiagnostic("IndexRangeEntriesScanned") - scanned == ;
                    IIF(EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), entries, 0), sql)
            ENDIF
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InheritedJoinNulls(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR qa_left (id I)
                INSERT INTO qa_left VALUES (1)
                INSERT INTO qa_left VALUES (2)
                INSERT INTO qa_left VALUES (3)
                CREATE CURSOR qa_mid (id I)
                INSERT INTO qa_mid VALUES (1)
                CREATE CURSOR qa_right (id I)
                INSERT INTO qa_right VALUES (1)
                INSERT INTO qa_right VALUES (2)
                SELECT a.id, NVL(b.id,0) AS midid, NVL(c.id,0) AS rid ;
                    FROM qa_left a LEFT JOIN (qa_mid b RIGHT JOIN qa_right c ON b.id=c.id) ON a.id=c.id ;
                    WHERE b.id IS NULL OR c.id=1 ORDER BY a.id INTO CURSOR qa_out
                VerifyTable(3, "Inherited and local NULLs", TRUE, {{1,1,1},{2,0,2},{3,0,0}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD PreserveAfterOn(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR cj_left (id I)
                INSERT INTO cj_left VALUES (1)
                INSERT INTO cj_left VALUES (2)
                CREATE CURSOR cj_right (id I, seq I)
                INSERT INTO cj_right VALUES (1, 10)
                INSERT INTO cj_right VALUES (1, 20)
                INSERT INTO cj_right VALUES (3, 30)
                SELECT NVL(a.id,0) AS lid, NVL(b.seq,0) AS seq FROM cj_left a FULL JOIN cj_right b ;
                    ON a.id=b.id WHERE b.seq IS NULL OR b.seq<>10 ORDER BY lid INTO CURSOR cj_out
                VerifyTable(3, "ON match survives WHERE rejection", TRUE, {{0,30},{1,20},{2,0}})
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD OnClauseCandidates(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                VAR sql := "SELECT COUNT(*) FROM broad_rows r JOIN join_keys j ON r.Id = j.Id AND "
                VerifyPrefilter(sql + "8 > r.Id", {{1}})
                VerifyPrefilter(sql + "j.Id == 64", {{2}})
                VerifyPrefilter(sql + "(j.Rev = 1 AND r.Id < 65)", {{1}})

                // Applying ON and WHERE together cuts the left input from 64 to 54 before costing.
                VAR seeks := SqlOptimizationCount("IndexJoins")
                VerifyPrefilter(sql + "r.Qty > 10.25 AND r.Rev >= 700 WHERE r.Id <= 64 AND r.Qty < 400.25", {{55}}, 64)
                VerifySqlOptimization("IndexJoins", seeks)
                VerifyPrefilter(sql + "r.Id > 10 WHERE r.Id IN (7, 8, 64)", {{2}}, 0)
                VAR broad := SqlOptimizationCount("BroadRangePlans")
                VerifyPrefilter(sql + "r.Id > 2 AND r.Rev > 32", {{60}}, 34)
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("BroadRangePlans") - broad)

                seeks := SqlOptimizationCount("IndexJoins")
                VAR hashes := SqlOptimizationCount("HashJoins")
                BroadRangeTests.VerifyRows(sql + "r.Id < 1", {{0}})
                BroadRangeTests.VerifyRows(sql + "j.Rev = 61", {{0}})
                Check.Equal(seeks, SqlOptimizationCount("IndexJoins"))
                Check.Equal(hashes, SqlOptimizationCount("HashJoins"))
            }, 1024, TRUE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD FlatJoinCandidates(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys(3)
                CREATE CURSOR join_extra (Id I, Part I)
                INSERT INTO join_extra VALUES (7, 1)
                INSERT INTO join_extra VALUES (8, 2)
                INSERT INTO join_extra VALUES (64, 3)
                INSERT INTO join_extra VALUES (64, 4)
                INDEX ON Part TAG bypart
                OrdSetFocus(0)
                CREATE CURSOR join_last (Part I)
                INSERT INTO join_last VALUES (1)
                INSERT INTO join_last VALUES (3)
                INSERT INTO join_last VALUES (3)
                INSERT INTO join_last VALUES (4)
                DbSelectArea("broad_rows")
                VAR sql := "SELECT COUNT(*) FROM join_keys j JOIN broad_rows r ON j.Id = r.Id "
                VAR extra := "JOIN join_extra x ON x.Id = r.Id "
                VerifyPrefilter(sql + "AND r.Id >= 8 " + extra + "AND x.Part <= 3", {{2}})
                VerifyPrefilter(sql + extra + "WHERE r.Qty BETWEEN 10 AND 800 AND j.Rev = 1 AND r.Rev >= 700 " + ;
                    "AND x.Part IN (2, 3, 4) AND r.Id <= 64", {{2}}, 64)
                VerifyPrefilter(sql + "AND r.Qty > 10.25 " + extra + "AND r.Rev >= 700 " + ;
                    "WHERE r.Id <= 64 AND r.Qty < 400.25", {{2}}, 64)
                VerifyPrefilter(sql + extra + "WHERE r.DayKey BETWEEN {^2024-01-11} AND {^2024-12-31} " + ;
                    "AND r.Rev >= 700 AND r.Id <= 64", {{2}}, 64)
                VerifyPrefilter(sql + extra + "AND r.DayKey > {^2024-01-08} WHERE r.Qty IN (7.00, 64.00)", {{2}}, 0)
                // Both rows for Id 64 survive, and Part 3 contributes two pairs.
                VerifyPrefilter("SELECT r.Id, x.Part FROM join_keys j, broad_rows r, join_extra x, join_last t " + ;
                    "WHERE r.Qty BETWEEN 10 AND 800 AND j.Id = r.Id AND r.Rev >= 700 AND x.Id = j.Id " + ;
                    "AND x.Part = t.Part AND r.Id <= 64 ORDER BY x.Part", {{64, 3}, {64, 3}, {64, 4}}, 64)
                VAR broad := SqlOptimizationCount("BroadRangePlans")
                VerifyPrefilter(sql + extra + "WHERE r.Id > 2 AND r.Rev > 32", {{4}}, 34)
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("BroadRangePlans") - broad)
            }, 1024, TRUE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD FilterBeforeJoinChoice(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                VAR rows := (INT)RecCount()
                FOR VAR n := rows - 63 TO rows
                    DbGoTo(n)
                    FieldPut(3, 0)
                NEXT
                DbGoTo(rows >> 1)
                // Twin = 0 selects 64 rows. Filtering to 54 before joining changes which side is smaller.
                VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
                VAR prefiltered := SqlOptimizationCount("WherePrefilteredJoins")
                VAR seeks := SqlOptimizationCount("IndexJoins")
                BroadRangeTests.VerifyRows(InnerQuery + "r.Id > 10 AND r.Twin = 0", {{55}})
                VerifySqlOptimization("IndexJoins", seeks)
                VAR hashes := SqlOptimizationCount("HashJoins")
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM join_keys j, broad_rows r " + ;
                    "WHERE r.Qty > 10.25 AND (j.Id = r.Id AND r.Twin IN (0, 0, .NULL.))", {{55}})
                VerifySqlOptimization("HashJoins", hashes)
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("WherePrefilteredJoins") - prefiltered)

                // A missing key or an empty intersection needs neither a range scan nor a join lookup.
                seeks := SqlOptimizationCount("IndexJoins")
                hashes := SqlOptimizationCount("HashJoins")
                BroadRangeTests.VerifyRows(InnerQuery + "r.Id > 10 AND r.Twin = -1", {{0}})
                BroadRangeTests.VerifyRows(InnerQuery + "r.Twin = 0 AND r.Id > 64", {{0}})
                Check.Equal(seeks, SqlOptimizationCount("IndexJoins"))
                Check.Equal(hashes, SqlOptimizationCount("HashJoins"))
                Check.Equal(scanned, QueryOptimizerDiagnostic("IndexRangeEntriesScanned"))

                VAR broad := SqlOptimizationCount("BroadRangePlans")
                BroadRangeTests.VerifyRows(InnerQuery + "r.Id > 10 AND r.Twin IN (0, 65, 65)", {{56}})
                VerifySqlOptimization("BroadRangePlans", broad)
                Check.Equal(IIF(disabled, 0, 10), QueryOptimizerDiagnostic("IndexRangeEntriesScanned") - scanned)
            }, 1024, TRUE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DeferredPointCandidates(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                CreateKeys()
                // The deferred point restriction cuts 64 rows to 54 before costing against 60.
                VAR seeks := SqlOptimizationCount("IndexJoins")
                VerifyPrefilter(InnerQuery + "r.Twin IN (2, 2, .NULL.) AND r.Id <= 64", {{55}}, 64)
                VerifySqlOptimization("IndexJoins", seeks)
                VerifyPrefilter("SELECT r.Id, j.Rev FROM join_keys j JOIN broad_rows r ON j.Id = r.Id AND 2 == r.Twin " + ;
                    "WHERE r.Id IN (7, 64, 65) AND j.Rev IN (1, 2, 3, 4, 5, 6, 7, 59, 60) ORDER BY j.Rev", ;
                    {{64, 1}, {64, 59}, {65, 60}}, 0)
                VerifyPrefilter(InnerQuery + "r.Qty IN (-2.50, .NULL., -2.5) AND r.Id IN (64, 65)", {{1}}, 0)
                VerifyPrefilter(InnerQuery + "r.DayKey = {^2024-02-29} AND r.Twin = 2", {{3}}, 0)
                seeks := SqlOptimizationCount("IndexJoins")
                VAR hashes := SqlOptimizationCount("HashJoins")
                BroadRangeTests.VerifyRows(InnerQuery + "r.Twin = 2 AND r.Id = 7", {{0}})
                Check.Equal(seeks, SqlOptimizationCount("IndexJoins"))
                Check.Equal(hashes, SqlOptimizationCount("HashJoins"))
            }, TRUE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD InterleavedBounds(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                OrdDescend("byid",, TRUE)
                OrdSetFocus(0)
                DbGoTo(0)
                VAR broad := SqlOptimizationCount("BroadRangePlans")
                VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
                BroadRangeTests.VerifyRows("SELECT r.Id, j.Rev FROM join_keys j, broad_rows r " + ;
                    "WHERE 10 < r.Id AND (j.Rev IN (1, 59, 60) AND r.Id = j.Id) AND r.Id <= 1000 " + ;
                    "ORDER BY r.Id, j.Rev", {{64, 1}, {64, 59}, {65, 60}})
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("BroadRangePlans") - broad)
                Check.Equal(IIF(disabled, 0, 34), QueryOptimizerDiagnostic("IndexRangeEntriesScanned") - scanned)

                broad := SqlOptimizationCount("BroadRangePlans")
                BroadRangeTests.VerifyRows(InnerQuery + "r.DayKey >= {^2024-02-29} AND j.Rev = 1 AND r.Qty < 999.75", {{1}})
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("BroadRangePlans") - broad)
                DbSelectArea("join_keys")
                Check.Equal(2, (INT)RecNo())
                Check.Equal(0, (INT)OrdNumber())
            }, 1024, TRUE)
            RETURN

        [Fact];
        PUBLIC METHOD BothSources() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CreateKeys(1024)
                VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
                BroadRangeTests.VerifyRows(InnerQuery + "r.Qty BETWEEN 10 AND 800 AND j.Rev <= 40 AND " + ;
                    "r.Rev >= 700 AND j.Id BETWEEN 10 AND 600 AND r.Id <= 40", {{31}})
                Check.Equal(80, QueryOptimizerDiagnostic("IndexRangeEntriesScanned") - scanned)

                // Only Id 21..40 survive on the right. Probe the left CDX once for each surviving key.
                VAR probes := SqlOptimizationCount("JoinKeyProbes")
                VAR candidates := SqlOptimizationCount("JoinKeyCandidates")
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM join_keys j, broad_rows r WHERE r.Rev >= 700 " + ;
                    "AND r.Qty BETWEEN 20.25 AND 800.75 AND j.Id = r.Id AND r.Id <= 40", {{20}})
                Check.Equal(20, SqlOptimizationCount("JoinKeyProbes") - probes)
                Check.Equal(20, SqlOptimizationCount("JoinKeyCandidates") - candidates)
                Check.Equal(120, QueryOptimizerDiagnostic("IndexRangeEntriesScanned") - scanned)
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ScheduleBeforeJoinChoice(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
                VAR seeks := SqlOptimizationCount("IndexJoins")
                VAR hashes := SqlOptimizationCount("HashJoins")
                // Id 11..64 survive, so costing compares 54 rows against 60.
                VAR terms := "r.DayKey BETWEEN {^2024-01-03} AND {^2024-10-26} AND r.Qty BETWEEN 10.25 AND 800.75 " + ;
                    "AND r.Rev >= 700 AND r.Id <= 64"
                BroadRangeTests.VerifyRows(InnerQuery + terms, {{55}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM join_keys j, broad_rows r WHERE j.Id = r.Id AND " + ;
                    terms, {{55}})
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("IndexJoins") - seeks)
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("HashJoins") - hashes)
                Check.Equal(IIF(disabled, 0, 128), QueryOptimizerDiagnostic("IndexRangeEntriesScanned") - scanned)
            }, 1024, TRUE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD UnindexedTerms(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                VAR scans := QueryOptimizerDiagnostic("BoundedRangeScans")
                BroadRangeTests.VerifyRows(InnerQuery + "r.Id BETWEEN 10 AND 500 AND r.Extra = 0", {{29}})
                BroadRangeTests.VerifyRows(InnerQuery + "r.Id BETWEEN 10 AND 500 AND r.Extra > 0", {{28}})
                Check.Equal(IIF(disabled, 0, 2), QueryOptimizerDiagnostic("BoundedRangeScans") - scans)
            }, 1024, TRUE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD JoinGuards(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys(3)
                VAR plans := SqlOptimizationCount("WherePrefilteredJoins")
                VAR onSql := "SELECT COUNT(*) FROM broad_rows r JOIN join_keys j ON r.Id = j.Id AND "
                BroadRangeTests.VerifyRows(onSql + "(r.Id = 7 OR j.Rev = 1)", {{2}})
                BroadRangeTests.VerifyRows(onSql + "r.Id > 7 AND SqlVolatileProbe(j.Rev) > 2", {{1}})
                BroadRangeTests.VerifyRows(onSql + "r.Id > 7 WHERE SqlVolatileProbe(j.Rev) > 2", {{1}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*), COUNT(r.Id) FROM join_keys j LEFT JOIN broad_rows r " + ;
                    "ON r.Id = j.Id AND j.Rev = 1", {{3, 1}})
                Check.Equal(plans, SqlOptimizationCount("WherePrefilteredJoins"))
                VAR predicate := "r.Id > 2 AND r.Rev > 950"
                VAR sql := InnerQuery + predicate
                VAR broad := SqlOptimizationCount("BroadRangePlans")
                BroadRangeTests.VerifyRows(sql + " AND SqlVolatileProbe(r.Id) > 7", {{2}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM broad_rows r INNER JOIN join_keys j " + ;
                    "ON r.Id = j.Id AND SqlVolatileProbe(r.Id) > 7 WHERE " + predicate, {{2}})
                BroadRangeTests.VerifyRows(InnerQuery + "r.Id > 2 AND r.MaybeId < 1000", {{2}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM broad_rows r CROSS JOIN join_keys j WHERE " + ;
                    predicate + " AND r.Id = j.Id", {{3}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM broad_rows r LEFT JOIN join_keys j ON r.Id = j.Id WHERE " + ;
                    predicate, {{72}})
                DbSetFilter("Id < 10")
                BroadRangeTests.VerifyRows(sql, {{3}})
                DbClearFilter()
                OrdSetFocus("byid")
                BroadRangeTests.VerifyRows(sql, {{3}})
                OrdSetFocus(0)
                DbGoTo(1018)
                DbDelete()
                DbGoTo(512)
                SET DELETED ON
                BroadRangeTests.VerifyRows(sql, {{2}})
                SET DELETED OFF
                SET OPTIMIZE OFF
                BroadRangeTests.VerifyRows(sql, {{3}})
                Check.Equal(broad, SqlOptimizationCount("BroadRangePlans"))
            }, 1024)
            RETURN
    END CLASS
END NAMESPACE
