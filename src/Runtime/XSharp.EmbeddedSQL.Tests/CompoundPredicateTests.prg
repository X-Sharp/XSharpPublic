USING System
USING System.Collections.Generic
USING System.Reflection
USING XSharp.Parsers
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS CompoundPredicateTests
        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, broad AS INT, plan := "" AS STRING) AS VOID
            VAR ranges := SqlOptimizationCount("BroadRangePlans")
            VAR direct := SqlOptimizationCount("RangeCountPlans")
            VAR before := IIF(plan:Length > 0, SqlOptimizationCount(plan), 0)
            BroadRangeTests.VerifyRows(sql, expected)
            VAR active := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.Equal(direct, SqlOptimizationCount("RangeCountPlans"))
            Check.True(SqlOptimizationCount("BroadRangePlans") - ranges == IIF(active, broad, 0), sql)
            IF plan:Length > 0
                Check.True(SqlOptimizationCount(plan) - before == IIF(active, 1, 0), sql)
            ENDIF
            RETURN

        PRIVATE STATIC METHOD VerifyCount(predicate AS STRING, count AS INT, broad := 0 AS INT, plan := "" AS STRING) AS VOID
            Verify("SELECT COUNT(*) FROM broad_rows WHERE " + predicate, {{count}}, broad, plan)
            RETURN

        PRIVATE STATIC METHOD VerifyScans(predicate AS STRING, count AS INT, work AS INT, broad := 0 AS INT, ;
                plan := "PartialBitmapPlans" AS STRING) AS VOID
            VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
            VerifyCount(predicate, count, broad, plan)
            Check.True(QueryOptimizerDiagnostic("IndexRangeEntriesScanned") - scanned == ;
                IIF(EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), work, 0), predicate)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BoundOperandsAndPreparedKeys(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                VAR sql := "SELECT Id FROM broad_rows WHERE "
                VAR span := "(4 <= Id AND 9 > Id)"
                VAR mixed := "((Id BETWEEN 2 AND 5) OR (8 == Id))"
                BroadRangeTests.VerifyRows(sql + span + " AND " + mixed, {{8},{5},{4}})
                BroadRangeTests.VerifyRows(sql + "((2.25 < Qty AND Qty <= 5.00) OR (Qty BETWEEN 5 AND 6))", ;
                    {{6},{5},{4},{3}})
                CREATE CURSOR bound_keys (k I NULL)
                INSERT INTO bound_keys VALUES (4)
                INSERT INTO bound_keys VALUES (4)
                INSERT INTO bound_keys VALUES (8)
                INSERT INTO bound_keys VALUES (.NULL.)
                DbSelectArea("broad_rows")
                VAR keys := "(SELECT k FROM bound_keys)"
                BroadRangeTests.VerifyRows(sql + span + " AND Id IN " + keys, {{8},{4}})
                BroadRangeTests.VerifyRows(sql + span + " AND Id NOT IN " + keys, {})
            })
            RETURN

        [Fact];
        PUBLIC METHOD IndexBindingRejectsDifferentSource() AS VOID
            VAR assembly := TYPEOF(SqlExpressionContext):Assembly
            VAR planType := assembly:GetType("XSharp.Data.Sql.SqlExpressionPlan", TRUE)
            VAR bindingType := assembly:GetType("XSharp.Data.Sql.SqlIndexBinding", TRUE)
            VAR flags := BindingFlags.Instance | BindingFlags.NonPublic
            VAR plan := Activator.CreateInstance(planType, TRUE)
            VAR kind := planType:GetField("Kind", flags)
            kind:SetValue(plan, Enum.Parse(kind:FieldType, "Compare"))
            VAR sql := "id > 4"
            VAR original := ParseSqlExpressionForTest(sql)
            planType:GetField("Source", flags):SetValue(plan, original)
            planType:GetField("Right", flags):SetValue(plan, Activator.CreateInstance(planType, TRUE))
            VAR ctor := bindingType:GetConstructor(flags, NULL, <System.Type>{planType}, NULL)
            VAR binding := ctor:Invoke(<OBJECT>{plan})
            VAR compare := bindingType:GetMethod("TryComparison", flags)
            Check.True((LOGIC)compare:Invoke(binding, <OBJECT>{original, FALSE, NULL}))
            Check.False((LOGIC)compare:Invoke(binding, <OBJECT>{ParseSqlExpressionForTest(sql), FALSE, NULL}))
            Check.False((LOGIC)compare:Invoke(binding, <OBJECT>{original, TRUE, NULL}))
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD OverlappingRangesAndResiduals(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                VAR ranges := "((Id>=4 AND Id<=7) OR (Id>=6 AND Id<10))"
                VAR keys := "Id IN (9,5,7,5,.NULL.)"
                VAR sql := "SELECT Id FROM broad_rows WHERE "
                BroadRangeTests.VerifyRows(sql + ranges + " AND (" + keys + " AND MaybeId>0)", {{9},{5}})
                BroadRangeTests.VerifyRows(sql + keys + " AND " + ranges + " AND Extra=0", {})
                BroadRangeTests.VerifyRows(sql + ranges + " AND MaybeId NOT IN (5,.NULL.)", {})
                BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM broad_rows WHERE " + ranges, {{6}})
                BroadRangeTests.VerifyRows(sql + ranges + " AND MaybeId IS NULL", {{7}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SelectiveTermsFirst(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                // Twin = 0 selects Id 1..64. Adding key 65 crosses the candidate limit.
                FOR VAR n := 961 TO 1024
                    DbGoTo(n)
                    FieldPut(3, 0)
                NEXT
                DbGoTo(512)
                VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
                VAR lists := QueryOptimizerDiagnostic("InListSeeks")
                VerifyCount("Id > 10 AND Twin = 0", 54, 0, "PartialBitmapPlans")
                VerifyCount("0 == Twin AND (Id > 10 AND Rev < 1000)", 39, 0, "PartialBitmapPlans")
                VerifyCount("Id > 10 AND Twin IN (0, .NULL., 0)", 54, 0, "PartialBitmapPlans")
                Verify("SELECT Id FROM broad_rows WHERE Rev > 1 AND Id IN (7, 9, 7) AND Extra = 1", ;
                    {{9}, {7}}, 0, "PartialBitmapPlans")
                Check.Equal(IIF(disabled, 0, 2), QueryOptimizerDiagnostic("InListSeeks") - lists)
                // Neither a missing key nor disjoint exact lookups need the remaining range.
                VerifyCount("Id > 10 AND Twin = -1", 0)
                VerifyCount("Id > 10 AND Twin = 0 AND Rev = 1", 0)
                Check.Equal(scanned, QueryOptimizerDiagnostic("IndexRangeEntriesScanned"))

                VerifyCount("Rev > 1017 AND Id >= 5 AND Id < 9", 3, 0, "PartialBitmapPlans")
                VerifyCount("Id > 10 AND Twin IN (0, 65, 65, .NULL.)", 55, 1, "BitmapCountPlans")
                DbGoTo(960)
                FieldPut(3, 0)
                DbGoTo(512)
                VerifyCount("Twin = 0 AND Id > 10", 55, 1, "ExactBitmapPlans")
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DeferredPointLookups(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                FOREACH VAR descending IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("bytwin",, descending)
                    OrdSetFocus(0)
                    DbGoTo(0)
                    VerifyCount("Twin = 2 AND Id = 11", 1, 0, "ExactBitmapPlans")
                    VerifyCount("Twin = 1 AND Id = 76", 1, 0, "PartialBitmapPlans")
                    VerifyCount("Id = 10 AND 2 == Twin", 0, 0, "PartialBitmapPlans")
                    // The bounded scan visits one more key to detect the end of the range.
                    VerifyScans("Twin = 2 AND Id BETWEEN 8 AND 13", 3, 7, 0, "ExactBitmapPlans")
                    VerifyScans("Twin = 1 AND Id BETWEEN 73 AND 78", 3, 7)
                    VerifyScans("Id BETWEEN 73 AND 78 AND Twin IN (2, .NULL., 2)", 3, 7)
                    VerifyCount("Twin = 1 AND Qty = -2.50", 949, 2, "BitmapCountPlans")
                    Verify("SELECT Id FROM broad_rows WHERE Twin IN (1, 2, 1) AND Id IN (10, 11, 75, 76)", ;
                        {{76}, {75}, {11}}, 0, "PartialBitmapPlans")
                NEXT
                // Neither date alone exceeds the limit, but the two together do.
                VAR dates := "DayKey IN ({^2024-01-01}, .NULL., {^2024-02-29}, {^2024-01-01})"
                VerifyScans(dates + " AND Id BETWEEN 64 AND 67", 2, 5)
                VerifyCount("Qty IN (-2.50, -2.5, .NULL.) AND (" + dates + " AND Id IN (64, 65, 66))", ;
                    1, 0, "PartialBitmapPlans")
                VerifyCount("Twin = 1 AND Id IN (.NULL., .NULL.)", 0)
                VerifyCount("Twin = 1 AND Id NOT IN (1, .NULL.)", 0)
                VerifyCount("Twin = 2 AND Extra = 0 AND Id <= 16", 3, 0, "PartialBitmapPlans")
                // All lookups are dense. No partial run can stand in for the complete intersection.
                BroadRangeTests.VerifyRows("SELECT COUNT(*), SUM(Id) FROM broad_rows WHERE Twin = 2 " + ;
                    "AND Qty IN (-2.5, .NULL.) AND DayKey = {^2024-03-01}", {{10, 705}})
                VAR keys := ""
                FOR VAR n := 1 TO 64
                    keys += i"-{n},"
                NEXT
                VerifyCount("Id IN (" + keys + "64) AND Rev = 961", 1, 0, "PartialBitmapPlans")
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SparseRangeIntersections(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                FOREACH VAR descending IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byid",, descending)
                    OrdSetFocus(0)
                    DbGoTo(512)
                    // Both ranges have the same priority. Only the first 64 candidates qualify for a residual scan.
                    FOR VAR limit := 63 TO 65
                        VAR broad := IIF(limit > 64, 1, 0)
                        VAR plan := IIF(limit > 64, "BitmapCountPlans", "PartialBitmapPlans")
                        VerifyCount(i"Id <= {limit} AND Rev <= 1000", limit - 24, broad, plan)
                        VerifyCount(i"Id BETWEEN 1 AND {limit} AND Rev BETWEEN 11 AND 1000", limit - 24, broad, plan)
                    NEXT
                    VerifyCount("Rev <= 1000 AND Id <= 64", 40, 1, "ExactBitmapPlans")
                    VerifyCount("Id <= 64 AND Extra > 0 AND Rev <= 1000", 20, 0, "PartialBitmapPlans")
                    VerifyCount("Id <= 65 AND Rev <= 1000 AND Qty > 40", 25, 1, "PartialBitmapPlans")
                NEXT
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DeferredRangeIntersections(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                FOREACH VAR descending IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byid",, descending)
                    OrdDescend("byqty",, !descending)
                    OrdDescend("bydate",, descending)
                    OrdSetFocus(0)
                    DbGoTo(0)
                    FOR VAR limit := 63 TO 65
                        VAR plan := IIF(limit > 64, "BitmapCountPlans", "PartialBitmapPlans")
                        VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
                        VerifyCount(i"Qty <= 300.5 AND Id <= {limit}", limit, 0, plan)
                        VerifyCount(i"Id <= {limit} AND Qty <= 300.5", limit, 0, plan)
                        VAR work := limit + IIF(limit > 64, 300, 0)
                        Check.Equal(IIF(disabled, 0, 2 * work), QueryOptimizerDiagnostic("IndexRangeEntriesScanned") - scanned)

                        VAR broad := IIF(limit > 64, 1, 0)
                        VerifyCount(i"Qty BETWEEN 20.25 AND 800.75 AND Id BETWEEN 1 AND {limit}", limit - 20, broad, plan)
                        VerifyCount(i"Id BETWEEN 1 AND {limit} AND Qty BETWEEN 20.25 AND 800.75", limit - 20, broad, plan)
                    NEXT
                    VerifyCount("DayKey BETWEEN {^2024-01-21} AND {^2024-10-26} AND Qty <= 64.5", 44, 0, "PartialBitmapPlans")
                    VerifyCount("Qty BETWEEN 20.25 AND 800.75 AND DayKey <= {^2024-03-04}", 44, 0, "PartialBitmapPlans")
                    // Coalesced bounds must all stay in the residual, along with the third range.
                    VerifyCount("Qty > 12 AND (Qty < 700 AND Qty > 20) AND Id <= 63 AND Rev > 980", 24, 0, "PartialBitmapPlans")
                    VerifyCount("Extra >= 0 AND Extra < 2 AND Qty BETWEEN 21 AND 800 AND Id <= 64", 44, 0, "PartialBitmapPlans")
                    Verify("SELECT Id FROM broad_rows WHERE Qty <= 300 AND Twin <= 3", {{3}, {2}, {1}}, 0, "PartialBitmapPlans")
                    VerifyCount("Qty <= 700 AND Id < 1", 0, 0, "ExactBitmapPlans")
                    VerifyCount("Id < 1 AND Qty <= 700", 0, 0, "ExactBitmapPlans")
                NEXT
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ScheduleMultipleRanges(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                FOREACH VAR descending IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byid",, descending)
                    OrdDescend("byrev",, !descending)
                    OrdDescend("byqty",, descending)
                    OrdSetFocus(0)
                    DbGoTo(0)
                    // Rev excludes 100 low Ids. Only 65 survivors justify scanning both Qty tails.
                    FOR VAR limit := 63 TO 65
                        VAR last := limit + 100
                        VAR work := 100 + last + IIF(limit > 64, 344, 0)
                        VAR broad := IIF(limit > 64, 2, 1)
                        VAR plan := IIF(limit > 64, "ExactBitmapPlans", "PartialBitmapPlans")
                        VerifyScans(i"Qty BETWEEN 120.25 AND 800.75 AND Rev <= 924 AND Id <= {last}", ;
                            limit - 20, work, broad, plan)
                        VerifyScans(i"Id <= {last} AND Qty < 801 AND (Rev <= 924 AND Qty > 120.25)", ;
                            limit - 20, work, broad, plan)
                    NEXT
                    VerifyScans("Qty <= 400.25 AND Id <= 300 AND Rev >= 961", 64, 64)
                    // Equal scan costs prefer fewer matches, then the lower field ordinal.
                    VerifyScans("Id <= 924 AND Rev <= 100 AND Twin <= 100", 0, 200, 0, "ExactBitmapPlans")
                    VerifyScans("Twin > 924 AND Rev <= 100 AND Id <= 100", 0, 200, 0, "ExactBitmapPlans")
                    VerifyScans("Qty <= 300.5 AND Rev >= 700 AND Id < 1", 0, 0, 0, "ExactBitmapPlans")
                    // A cheap complement is collected immediately, even when two other ranges are pending.
                    VerifyScans("Qty <= 400 AND Rev > 800 AND Id > 64 AND Twin <= 65", 1, 129, 1)
                    VerifyScans("DayKey <= {^2025-01-31} AND Qty <= 400 AND Rev <= 924 AND Id <= 164 AND Extra > 0", ;
                        32, 264, 1)
                NEXT
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SkewedRangeConsumers(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                // Twin <= 2 now includes every even Id up to 800, plus Id 1.
                FOR VAR n := 225 TO 1023 STEP 2
                    DbGoTo(n)
                    FieldPut(3, 2)
                NEXT
                DbGoTo(512)
                VAR terms := "Twin <= 2 AND Qty < 400.25 AND DayKey <= {^2025-01-31} AND Rev <= 924"
                VerifyScans(terms + " AND Id <= 164", 32, 264, 1)
                VerifyScans("Id <= 164 AND " + terms, 32, 264, 1)
                Verify("SELECT COUNT(*), SUM(Id) FROM broad_rows WHERE " + terms + " AND Id <= 164", ;
                    {{32, 4256}}, 1, "PartialBitmapPlans")
                Verify("SELECT Id FROM broad_rows WHERE " + terms + " AND Id <= 104", {{104}, {102}}, 1, "PartialBitmapPlans")
                Verify("SELECT Id FROM broad_rows WHERE " + terms + " AND Id <= 104 ORDER BY Id", {{102}, {104}}, 1)
                Verify("SELECT (SELECT COUNT(*) FROM broad_rows WHERE " + terms + " AND Id <= 164) AS Hits " + ;
                    "FROM broad_rows b WHERE b.Id = 7", {{32}}, 1)
                VAR merged := SqlOptimizationCount("MergedRangePlans")
                VerifyCount("Qty BETWEEN 20.25 AND 800.75 AND (Id BETWEEN 18 AND 32 OR Id BETWEEN 25 AND 63) " + ;
                    "AND Rev BETWEEN 224 AND 990 AND Twin <= 2", 14, 0, "PartialBitmapPlans")
                VerifySqlOptimization("MergedRangePlans", merged)
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IntersectRanges(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byid",, isDesc)
                    OrdDescend("byqty",, !isDesc)
                    OrdSetFocus(0)
                    DbGoTop()
                    DbSkip(-1)
                    VerifyCount("Id > 0 AND Rev > 1", 1023, 2, "BitmapCountPlans")
                    VerifyCount("Id > 32 AND (Rev BETWEEN 65 AND 1000 AND (Id <= 1000 AND 12 < Id))", ;
                        928, 2, "BitmapCountPlans")
                    VerifyCount("DayKey >= {^2024-02-29} AND Qty < 961.25", 902, 2, "ExactBitmapPlans")
                    VerifyCount("Id > 10 AND (Extra = 0 AND Rev > 32)", 491, 2, "PartialBitmapPlans")
                    VerifyCount("Extra = 0 AND Id > 10", 507, 1, "PartialBitmapPlans")
                    DbGoTo(0)
                    Verify("SELECT TOP 3 Id FROM broad_rows WHERE Id > 32 AND Rev > 32 ORDER BY Id DESC", ;
                        {{992}, {991}, {990}}, 2, "BitmapIndexOrderPlans")
                    Verify("SELECT MIN(Id), MAX(Id) FROM broad_rows WHERE Id > 65 AND Rev > 65", ;
                        {{66, 959}}, 2, "BitmapIndexMinMaxPlans")
                    Verify("SELECT (SELECT COUNT(*) FROM broad_rows WHERE Id > 65 AND Rev > 65) AS Hits " + ;
                        "FROM broad_rows b WHERE b.Id = 7", {{894}}, 2, "BitmapCountPlans")
                NEXT
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CoverageOrder(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                FOR VAR attempt := 1 TO 2
                    // A merged range still has one proof slot per bound, including duplicates.
                    VerifyCount("Id >= 5 AND Rev > 1017 AND Id < 9 AND Id >= 5", 3, 0, "PartialBitmapPlans")
                    BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM broad_rows WHERE " + ;
                        "Id > 10 AND ((Extra = 0 AND Rev > 32) AND Id > 10)", {{491}})
                    BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM broad_rows WHERE " + ;
                        "Id >= 1015 AND (Id <= 1020 AND Extra + 0 = 0)", {{3}})
                    BroadRangeTests.VerifyRows("SELECT COUNT(*) FROM broad_rows WHERE " + ;
                        "Id IN (7, 1024) AND (MaybeId IS NULL OR Extra = 0)", {{2}})
                NEXT
            }, 1024)
            RETURN

        // Inject an impossible plan directly. A compiler rewrite must never remove an unrelated term.
        [Theory, InlineData("swapped"), InlineData("compiled"), InlineData("short"), InlineData("long")];
        [InlineData("single"), InlineData("nested"), InlineData("valid"), InlineData("missing")];
        [InlineData("cdx"), InlineData("cdx-swapped"), InlineData("cdx-merged-swapped")];
        PUBLIC METHOD ValidateCoverage(change AS STRING) AS VOID
            VAR sqlAssembly := TYPEOF(SqlExpressionContext):Assembly
            VAR planType := sqlAssembly:GetType("XSharp.Data.Sql.SqlExpressionPlan", TRUE)
            VAR coverageType := sqlAssembly:GetType("XSharp.Data.Query.SqlPredicateCoverage", TRUE)
            VAR termType := sqlAssembly:GetType("XSharp.Data.Query.SqlTermCoverage", TRUE)
            VAR flags := BindingFlags.Instance | BindingFlags.NonPublic
            VAR source := planType:GetField("Source", flags)
            VAR kind := planType:GetField("Kind", flags)
            VAR leftField := planType:GetField("Left", flags)
            VAR rightField := planType:GetField("Right", flags)
            VAR expression := (SqlLogicExpressionContext)ParseSqlExpressionForTest("A >= 1 AND A <= 2")
            VAR root := Activator.CreateInstance(planType, TRUE)
            VAR first := Activator.CreateInstance(planType, TRUE)
            VAR last := Activator.CreateInstance(planType, TRUE)
            source:SetValue(root, expression)
            kind:SetValue(root, Enum.Parse(kind:FieldType, "AndOp"))
            source:SetValue(first, expression:Left)
            source:SetValue(last, expression:Right)
            leftField:SetValue(root, first)
            rightField:SetValue(root, last)
            VAR proof := Activator.CreateInstance(coverageType)
            IF change:StartsWith("cdx", StringComparison.Ordinal)
                VAR probes := coverageType:GetField("IndexTerms", flags)
                VAR slots := (System.Collections.IList)Activator.CreateInstance(probes:FieldType)
                VAR probeType := sqlAssembly:GetType("XSharp.Data.Query.SqlSelectIndexTerm", TRUE)
                VAR slotType := sqlAssembly:GetType("XSharp.Data.Query.SqlSelectIndexSlot", TRUE)
                VAR constructors := slotType:GetConstructors(flags)
                VAR covered := Activator.CreateInstance(probeType, TRUE)
                probeType:GetField("Covered", flags):SetValue(covered, TRUE)
                VAR remaining := IIF(change == "cdx-merged-swapped", covered, Activator.CreateInstance(probeType, TRUE))
                VAR swapped := change != "cdx"
                slots:Add(constructors[1]:Invoke(<OBJECT>{IIF(swapped, expression:Right, expression:Left), covered}))
                slots:Add(constructors[1]:Invoke(<OBJECT>{IIF(swapped, expression:Left, expression:Right), remaining}))
                probes:SetValue(proof, slots)
            ELSE
                VAR length := IIF(change == "short" .OR. change == "single", 1, IIF(change == "long", 3, 2))
                VAR terms := System.Array.CreateInstance(termType, length)
                terms:SetValue(Enum.Parse(termType, "Exact"), 0)
                coverageType:GetField("Terms", flags):SetValue(proof, terms)
                IF change != "single" .AND. change != "missing"
                    VAR leaves := List<SqlExpressionContext>{} {expression:Left, expression:Right}
                    IF change == "swapped"
                        leaves:Reverse()
                    ELSEIF change == "compiled"
                        source:SetValue(last, expression:Left)
                    ENDIF
                    coverageType:GetField("Conjuncts", flags):SetValue(proof, leaves)
                ENDIF
            ENDIF
            VAR reduce := sqlAssembly:GetType("XSharp.Data.Sql.SqlResidualPredicate", TRUE):GetMethod( ;
                "TryReduce", BindingFlags.Static | BindingFlags.NonPublic)
            IF change == "nested"
                VAR tree := (SqlLogicExpressionContext)ParseSqlExpressionForTest("A >= 1 AND A <= 2 AND B = 3")
                VAR pair := (SqlLogicExpressionContext)tree:Left
                VAR parent := Activator.CreateInstance(planType, TRUE)
                VAR tail := Activator.CreateInstance(planType, TRUE)
                source:SetValue(parent, tree)
                kind:SetValue(parent, kind:GetValue(root))
                leftField:SetValue(parent, root)
                rightField:SetValue(parent, tail)
                source:SetValue(tail, tree:Right)
                source:SetValue(root, pair)
                source:SetValue(first, pair:Left)
                source:SetValue(last, pair:Right)
                coverageType:GetField("Conjuncts", flags):SetValue(proof, ;
                    List<SqlExpressionContext>{} {pair:Left, pair:Right})
                FOR VAR pass := 1 TO 2
                    VAR nestedArgs := <OBJECT>{parent, tree, proof, pair, NULL}
                    Check.True((LOGIC)reduce:Invoke(NULL, nestedArgs))
                    Check.Same(last, leftField:GetValue(nestedArgs[5]))
                    Check.Same(tail, rightField:GetValue(nestedArgs[5]))
                    Check.Same(root, leftField:GetValue(parent))
                NEXT
                RETURN
            ENDIF
            VAR args := <OBJECT>{root, expression, proof, IIF(change == "single", expression:Left, NULL), NULL}
            VAR accepted := (LOGIC)reduce:Invoke(NULL, args)
            Check.Equal(change == "valid" .OR. change == "single" .OR. change == "cdx", accepted)
            Check.Same(IIF(accepted, last, root), args[5])
            Check.Same(first, leftField:GetValue(root))
            Check.Same(last, rightField:GetValue(root))
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RangeGuards(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                PRIVATE lowId := 4
                VerifyCount("Id > m.lowId AND Rev > ABS(924)", 96)
                VerifyCount("Qty > 0 AND MaybeId > 1", 1022)
                VerifyCount("Id > 32 AND Rev > 32 AND SqlVolatileProbe(Id) > 990", 2)
                VAR predicate := "Id > 32 AND Rev > 32"
                DbSetFilter("Id < 40")
                VerifyCount(predicate, 960)
                DbClearFilter()
                OrdSetFocus("byid")
                DbGoTo(512)
                VerifyCount(predicate, 960)
                OrdSetFocus(0)
                DbGoTo(512)
                DbDelete()
                DbGoTo(513)
                SET DELETED ON
                VerifyCount(predicate, 959)
                SET DELETED OFF
                SET OPTIMIZE OFF
                VerifyCount(predicate, 960)
            }, 1024)
            BroadRangeTests.WithRows(disabled, { => VerifyCount("Id > 32 AND Rev > 32", 959) }, 1023)
            RETURN
    END CLASS
END NAMESPACE
