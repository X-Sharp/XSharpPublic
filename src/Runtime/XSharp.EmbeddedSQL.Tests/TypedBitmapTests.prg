USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS TypedBitmapTests
        PRIVATE STATIC METHOD Verify(predicate AS STRING, expected AS ARRAY, exact := TRUE AS LOGIC, partial := FALSE AS LOGIC) AS VOID
            VAR fullPlans := SqlOptimizationCount("ExactBitmapPlans")
            VAR partialPlans := SqlOptimizationCount("PartialBitmapPlans")
            __SqlSelect("SELECT Id FROM range_rows WHERE " + predicate + " INTO CURSOR typed_result")
            Check.Equal((INT)expected:Count, (INT)_TALLY)
            VerifyTable((DWORD)expected:Count, predicate, TRUE, expected)
            DbSelectArea("range_rows")
            Check.Equal(3, (INT)RecNo())
            Check.Equal(0, (INT)IndexOrd())
            VAR enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.True(SqlOptimizationCount("ExactBitmapPlans") - fullPlans == IIF(enabled .AND. exact, 1, 0), predicate)
            Check.True(SqlOptimizationCount("PartialBitmapPlans") - partialPlans == IIF(enabled .AND. partial, 1, 0), predicate)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD LiteralPredicates(disabled AS LOGIC) AS VOID
            IndexRangeTests.WithTypedRows(disabled, { =>
                FOREACH VAR descending IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byqty",, descending)
                    OrdDescend("byday",, descending)
                    OrdSetFocus(0)
                    DbGoTo(3)
                    FOREACH VAR predicate IN <STRING>{"Qty = 1.25", "+1.25 == Qty", "1.249 < Qty AND Qty < 1.259", ;
                        "Qty BETWEEN 1.25 AND 1.25", "Qty IN (1.25, +1.250, .NULL.)", ;
                        "DayVal = {^2024-02-29}", "{^2024-02-28} < DayVal AND DayVal < {^2024-03-01}", ;
                        "DayVal BETWEEN {^2024-02-29} AND {^2024-02-29}", ;
                        "DayVal IN ({^2024-02-29}, .NULL., {^2024-02-29})", "Qty > 1 AND DayVal <= {^2024-02-29}"}
                        Verify(predicate, {{5}, {6}})
                    NEXT
                    Verify("Qty = -2.50", {{4}})
                    Verify("Qty IN (1.26, -2.50, .NULL.)", {{4}, {7}})
                    Verify("Qty BETWEEN 1.251 AND 1.259", {})
                    Verify("Qty < -2 OR DayVal = {^2024-02-29}", {{4}, {5}, {6}})
                    Verify("DayVal BETWEEN {^2024-02-28} AND {^2024-02-29}", {{4}, {5}, {6}})
                    Verify("DayVal BETWEEN {^2024-03-01} AND {^2024-02-28}", {})
                    Verify("DayVal < {^2024-02-29}", {{1}, {2}, {4}})
                    Verify("Qty > -1", {{1}, {2}, {5}, {6}, {7}})
                NEXT
                DbGoTo(5)
                DbDelete()
                DbGoTo(3)
                SET DELETED ON
                Verify("Qty = 1.25 AND DayVal = {^2024-02-29}", {{6}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ResidualPredicates(disabled AS LOGIC) AS VOID
            IndexRangeTests.WithTypedRows(disabled, { =>
                PRIVATE boundQty := 1.25
                PRIVATE nullQty := .NULL.
                Verify("(Qty < -2 OR DayVal = {^2024-02-29}) AND Id > 5", {{6}}, FALSE, TRUE)
                Verify("(Qty = 1.25 AND Id > 5 OR Qty < -2) AND DayVal >= {^2024-02-28}", {{4}, {6}}, FALSE, TRUE)
                // An ineligible bound still needs checking when another term makes it redundant.
                FOREACH VAR predicate IN <STRING>{"Qty = m.boundQty", "Qty IN (1.25, ABS(-1.25))", "Qty IN (1.25, m.nullQty, .NULL.)", ;
                    "Qty >= 0 AND Qty >= 1.25 AND Qty < 1.26", "Qty >= ABS(1) AND Qty >= 1.25 AND Qty < 1.26", ;
                    "DayVal = {^2024-02-29 00:00:00}", "DayVal IN ({^2024-02-29}, {^2024-03-01 12:00:00})", ;
                    "DayVal > {^2024-02-28 12:00:00} AND DayVal >= {^2024-02-29} AND DayVal < {^2024-03-01}"}
                    Verify(predicate, {{5}, {6}}, FALSE)
                NEXT
                Verify("Qty = 0", {{1}, {2}}, FALSE)
                Verify("Qty < 9007199254740992", {{1}, {2}, {4}, {5}, {6}, {7}}, FALSE)
                Verify("Qty <= -0.00", {{1}, {2}, {4}}, FALSE)
                Verify("Qty IN (0, 1.25)", {{1}, {2}, {5}, {6}}, FALSE)
                Verify("DayVal > {//}", {{4}, {5}, {6}, {7}}, FALSE)
                Verify("DayVal > {^0001-01-01}", {{4}, {5}, {6}, {7}}, FALSE)
                Verify("DayVal >= {^2024-02-29 12:00:00}", {{7}}, FALSE)
                RuntimeState.FloatDelta := 0.01
                Verify("Qty = 1.255", {{5}, {6}, {7}}, FALSE)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TypedCounts(disabled AS LOGIC) AS VOID
            IndexRangeTests.WithTypedRows(disabled, { =>
                CREATE CURSOR plain_rows (Qty N(8,2), DayVal D)
                INSERT INTO plain_rows VALUES (1.25, {^2024-02-29})
                INSERT INTO plain_rows VALUES (1.25, {^2024-03-01})
                INDEX ON Qty TAG byqty
                INDEX ON DayVal TAG byday
                OrdSetFocus(0)
                VAR plans := SqlOptimizationCount("BitmapCountPlans")
                SELECT COUNT(*) FROM plain_rows WHERE Qty >= 1.25 INTO CURSOR typed_result
                VerifyTable(1, "All numeric keys match", TRUE, {{2}})
                SELECT COUNT(*) FROM plain_rows WHERE DayVal > {^2024-03-01} INTO CURSOR typed_result
                VerifyTable(1, "No dates match", TRUE, {{0}})
                SELECT (SELECT COUNT(*) FROM range_rows WHERE Qty = 1.25 AND DayVal < {^2024-03-01}) AS Hits ;
                    FROM plain_rows INTO CURSOR typed_result
                VerifyTable(2, "Uncorrelated count with nullable keys", TRUE, {{2}, {2}})
                Check.Equal(IIF(disabled, 0, 3), SqlOptimizationCount("BitmapCountPlans") - plans)
            })
            RETURN
    END CLASS
END NAMESPACE
