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

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD FilterBeforeJoinChoice(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                FOR VAR n := 961 TO 1024
                    DbGoTo(n)
                    FieldPut(3, 0)
                NEXT
                DbGoTo(512)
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
            }, 1024)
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
            }, 1024)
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
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD UnindexedTerms(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys()
                VAR scans := QueryOptimizerDiagnostic("BoundedRangeScans")
                BroadRangeTests.VerifyRows(InnerQuery + "r.Id BETWEEN 10 AND 500 AND r.Extra = 0", {{29}})
                BroadRangeTests.VerifyRows(InnerQuery + "r.Id BETWEEN 10 AND 500 AND r.Extra > 0", {{28}})
                Check.Equal(IIF(disabled, 0, 2), QueryOptimizerDiagnostic("BoundedRangeScans") - scans)
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD JoinGuards(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateKeys(3)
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
                BroadRangeTests.VerifyRows(sql, {{2}})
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
