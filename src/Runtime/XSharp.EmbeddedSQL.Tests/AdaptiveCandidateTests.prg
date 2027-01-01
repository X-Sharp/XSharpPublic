USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS AdaptiveCandidateTests
        PRIVATE CONST JoinSql := "SELECT COUNT(*) FROM candidate_keys k JOIN broad_rows r ON r.Id = k.Id " AS STRING
        PRIVATE CONST WhereSql := "SELECT k.Id FROM candidate_keys k WHERE " AS STRING
        PRIVATE CONST ExistsSql := "EXISTS (SELECT * FROM broad_rows r WHERE k.Id = r.Id AND " AS STRING

        PRIVATE STATIC METHOD WithKeys(disabled AS LOGIC, work AS Action) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                CREATE CURSOR candidate_keys (Id I, Part I)
                INSERT INTO candidate_keys VALUES (7, 0)
                INSERT INTO candidate_keys VALUES (66, 2)
                INSERT INTO candidate_keys VALUES (76, 1)
                INSERT INTO candidate_keys VALUES (1024, 1)
                INSERT INTO candidate_keys VALUES (76, 2)
                INSERT INTO candidate_keys VALUES (2000, 3)
                DbGoTo(3)
                DbSelectArea("broad_rows")
                work()
            })
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, plan := "BroadRangePlans" AS STRING) AS VOID
            VAR before := SqlOptimizationCount(plan)
            BroadRangeTests.VerifyRows(sql, expected)
            Check.True(SqlOptimizationCount(plan) - before == IIF(EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), 1, 0), sql)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CandidateDomains(disabled AS LOGIC) AS VOID
            WithKeys(disabled, { =>
                VAR joinSql := "SELECT K.Id FROM candidate_keys k JOIN broad_rows r ON k.Id = r.Id WHERE "
                // Repeated aliases use the same domain. All-match, empty and selective maps must remain distinct.
                BroadRangeTests.VerifyRows(joinSql + "R.Id >= 1", {{7}, {66}, {76}, {1024}, {76}})
                BroadRangeTests.VerifyRows(joinSql + "r.Id < 1", {})
                BroadRangeTests.VerifyRows(joinSql + "R.Id >= 1 AND (r.Id = 66 OR R.Id = 76)", {{66}, {76}, {76}})
                BroadRangeTests.VerifyRows(joinSql + "R.Id >= 1 AND (K.Part = 2 OR r.Id = 7)", {{7}, {66}, {76}})
                BroadRangeTests.VerifyRows(joinSql + "r.Id >= 1", {{7}, {66}, {76}, {1024}, {76}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CorrelatedMembership(disabled AS LOGIC) AS VOID
            WithKeys(disabled, { =>
                VAR plans := SqlOptimizationCount("CorrelatedExistsPlans")
                Verify(WhereSql + ExistsSql + "r.Twin = 1)", {{76}, {1024}, {76}})
                Verify(WhereSql + "NOT " + ExistsSql + "(r.Twin = 0 OR 1 == r.Twin))", {{66}, {2000}})
                VerifySqlOptimization("CorrelatedExistsPlans", plans)
                VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
                Verify(WhereSql + ExistsSql + "r.Id IN (7, 76) AND r.Twin = 1)", {{76}, {76}}, "CorrelatedExistsPlans")
                Check.Equal(scanned, QueryOptimizerDiagnostic("IndexRangeEntriesScanned"))

                // Key 7 sees a NULL, key 2000 sees an empty bucket, and 76 occurs in two different buckets.
                plans := SqlOptimizationCount("CorrelatedInPlans")
                VAR membership := "IN (SELECT r.MaybeId FROM broad_rows r WHERE r.Id <= 960 AND r.Twin = k.Part)"
                Verify(WhereSql + "k.Id " + membership, {{66}, {76}})
                Verify(WhereSql + "k.Id NOT " + membership, {{1024}, {76}, {2000}})
                VerifySqlOptimization("CorrelatedInPlans", plans)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CorrelatedScalars(disabled AS LOGIC) AS VOID
            WithKeys(disabled, { =>
                VAR plans := SqlOptimizationCount("CorrelatedScalarPlans")
                Verify("SELECT k.Id, (SELECT COUNT(*) FROM broad_rows r WHERE r.Twin = k.Part AND r.Qty = -2.50) " + ;
                    "AS Hits FROM candidate_keys k", {{7,0}, {66,11}, {76,949}, {1024,949}, {76,11}, {2000,0}})
                Verify("SELECT (SELECT r.Rev FROM broad_rows r WHERE r.Id = k.Id AND " + ;
                    "r.DayKey IN ({^2024-02-29}, {^2024-03-01})) AS HitId FROM candidate_keys k", ;
                    {{NULL}, {959}, {949}, {1}, {949}, {NULL}})
                VerifySqlOptimization("CorrelatedScalarPlans", plans)

                // The duplicate scalar keys are harmless until an outer row requests one.
                VAR sql := "SELECT (SELECT r.Id FROM broad_rows r WHERE r.Twin = k.Part AND r.Id >= 10) " + ;
                    "AS HitId FROM candidate_keys k WHERE k.Part = "
                Verify(sql + "0", {{10}})
                VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql + "2 INTO CURSOR broad_out") })
                Check.Contains("more than one record", failure:Message)
                Check.False(Used("broad_out"))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD JoinRestrictions(disabled AS LOGIC) AS VOID
            WithKeys(disabled, { =>
                OrdDescend("bytwin",, TRUE)
                OrdSetFocus(0)
                DbGoTo(0)
                Verify(JoinSql + "AND 1 == r.Twin", {{3}})
                Verify(JoinSql + "AND r.DayKey >= {^2024-03-01}", {{4}})
                Verify(JoinSql + "WHERE r.Twin IN (0, 1, .NULL., 1)", {{4}})
                Verify("SELECT k.Id, k.Part FROM candidate_keys k JOIN broad_rows r ON r.Id = k.Id " + ;
                    "WHERE r.Twin = 0 OR r.Twin = 1 ORDER BY k.Part, k.Id", {{7,0}, {76,1}, {1024,1}, {76,2}})
                VAR seeks := QueryOptimizerDiagnostic("InListSeeks")
                BroadRangeTests.VerifyRows(JoinSql + "WHERE r.Id IN (7, 76, 76)", {{3}})
                Check.Equal(IIF(disabled, 0, 1), QueryOptimizerDiagnostic("InListSeeks") - seeks)
                Verify("SELECT COUNT(*) FROM broad_rows r, candidate_keys k WHERE r.Qty = -2.50 AND r.Id = k.Id", {{4}})

                CREATE CURSOR candidate_parts (Part I)
                INSERT INTO candidate_parts VALUES (1)
                INSERT INTO candidate_parts VALUES (1)
                INSERT INTO candidate_parts VALUES (2)
                DbSelectArea("broad_rows")
                VAR extra := "JOIN candidate_parts p ON p.Part = k.Part "
                Verify(JoinSql + "AND r.Twin = 1 " + extra, {{5}})
                Verify(JoinSql + extra + "WHERE r.DayKey IN ({^2024-02-29}, {^2024-03-01})", {{6}})
                Verify(JoinSql + extra + "WHERE r.Twin = 1 OR r.Twin IN (0, 1)", {{5}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD LongLists(disabled AS LOGIC) AS VOID
            WithKeys(disabled, { =>
                VAR predicate := "r.Id IN ("
                FOR VAR n := 1 TO 257
                    predicate += i"-{n},"
                NEXT
                predicate += "66, 1024, 66, .NULL.)"
                Verify(JoinSql + "WHERE " + predicate, {{2}}, "PointScanPlans")
                Verify(JoinSql + "WHERE " + predicate + " AND r.Id <= 100", {{1}}, "PointScanPlans")
                Verify(WhereSql + ExistsSql + predicate + ")", {{66}, {1024}}, "PointScanPlans")
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CandidateGuards(disabled AS LOGIC) AS VOID
            WithKeys(disabled, { =>
                VAR plans := SqlOptimizationCount("BroadRangePlans")
                VAR sql := JoinSql + "AND r.Twin = 1"
                BroadRangeTests.VerifyRows(sql + " AND SqlVolatileProbe(k.Id) < 100", {{2}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*), COUNT(r.Id) FROM candidate_keys k LEFT JOIN broad_rows r " + ;
                    "ON r.Id = k.Id AND r.Twin = 1", {{6,3}})
                BroadRangeTests.VerifyRows(WhereSql + ExistsSql + "r.MaybeId <= 960)", {{66}, {76}, {76}})
                BroadRangeTests.VerifyRows(WhereSql + ExistsSql + "r.Twin = 1 AND SqlVolatileProbe(r.Id) < 100)", ;
                    {{76}, {76}})
                OrdSetFocus("byid")
                BroadRangeTests.VerifyRows(sql, {{3}})
                OrdSetFocus(0)
                DbSetFilter("Id < 100")
                BroadRangeTests.VerifyRows(sql, {{3}})
                DbClearFilter()
                DbGoTo(949)
                DbDelete()
                DbGoTo(512)
                SET DELETED ON
                BroadRangeTests.VerifyRows(sql, {{1}})
                BroadRangeTests.VerifyRows(WhereSql + ExistsSql + "r.Twin = 1)", {{1024}})
                SET DELETED OFF
                SET OPTIMIZE OFF
                BroadRangeTests.VerifyRows(sql, {{3}})
                Check.Equal(plans, SqlOptimizationCount("BroadRangePlans"))
            })
            RETURN
    END CLASS
END NAMESPACE
