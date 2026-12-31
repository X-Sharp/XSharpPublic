USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS ComparisonBindingTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SignedAndComputedBounds(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR bound_rows (id I)
                INSERT INTO bound_rows VALUES (-2)
                INSERT INTO bound_rows VALUES (-1)
                INSERT INTO bound_rows VALUES (0)
                INSERT INTO bound_rows VALUES (1)
                INDEX ON id TAG byid
                OrdSetFocus(0)
                SELECT id FROM bound_rows WHERE id >= (-(1)) AND id < (+1) ORDER BY id INTO CURSOR bound_answer
                VerifyTable(2, "Signed bounds", TRUE, {{-1}, {0}})
                PRIVATE limitValue := 1
                SELECT id FROM bound_rows WHERE id >= -(1+1) AND id < -m.limitValue INTO CURSOR bound_answer
                VerifyTable(1, "Computed bounds", TRUE, {{-2}})
                SELECT COUNT(*) AS hits FROM bound_rows WHERE id >= (1) AND id < -1 INTO CURSOR bound_answer
                VerifyTable(1, "Empty signed range", TRUE, {{0}})
            }, disabled)
            RETURN

        [Fact];
        PUBLIC METHOD ExactInequality() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR cmp_rows (Id I, Qty I NULL)
                INSERT INTO cmp_rows VALUES (1, 1)
                INSERT INTO cmp_rows VALUES (2, NULL)
                INSERT INTO cmp_rows VALUES (3, 3)
                INDEX ON Id TAG byid
                INDEX ON Qty TAG byqty
                OrdSetFocus(0)
                VAR aliases := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
                aliases["c"] := "cmp_rows"
                FOREACH VAR source IN <STRING>{"c.Id <> 1", "c.Id # 1", "1 != c.Id"}
                    VAR expr := ParseSqlExpressionForTest(source)
                    VAR matches := QueryOptimizer.OptimizeQuery(expr, 3, aliases, TRUE, "cmp_rows")
                    Check.Equal(2, matches:CountMatches())
                    Check.Equal(2, matches:NextMatch(1))
                NEXT
                SELECT Id FROM cmp_rows WHERE Qty <> 1 INTO CURSOR cmp_out
                VerifyTable(1, "Nullable inequality", TRUE, {{3}})
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD UnindexedBounds() AS VOID
            IndexRangeTests.WithTypedRows(FALSE, { =>
                VAR aliases := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
                aliases["r"] := "range_rows"
                PRIVATE Id := 2
                VAR expr := ParseSqlExpressionForTest("m.Id < (r.Id) AND r.Id <= 6 AND 7 > r.Id")
                OrdSetFocus("byday")
                DbSetFilter("Id <= 3")
                DbGoTo(3)
                VAR position := i"{RecNo()}:{OrdName()}:{DbFilter()}"
                // With no Id tag, a failed merge must still allow the public filter scan.
                Check.True(QueryOptimizer.OptimizeQuery(expr, 7, aliases, TRUE, "range_rows"):IsAllMatch())
                VAR rows := QueryOptimizer.OptimizeQuery(expr, 7, aliases, FALSE, "RANGE_ROWS")
                Check.Equal(4, rows:CountMatches())
                Check.Equal(3, rows:NextMatch(1))
                m.Id := 5
                rows := QueryOptimizer.OptimizeQuery(expr, 7, aliases, FALSE, "range_rows")
                Check.Equal(1, rows:CountMatches())
                Check.Equal(6, rows:NextMatch(1))
                Check.Equal(position, i"{RecNo()}:{OrdName()}:{DbFilter()}")
                Check.True(QueryOptimizer.OptimizeQuery(expr, 7, aliases, FALSE, "other"):IsAllMatch())
            })
            RETURN

        [Fact];
        PUBLIC METHOD DeletedAndUnsupportedTargets() AS VOID
            IndexRangeTests.WithTypedRows(FALSE, { =>
                VAR aliases := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
                aliases["r"] := "range_rows"
                DbGoTo(6)
                __DbDelete()
                INDEX ON DELETED() TAG bydeleted
                OrdSetFocus(0)
                VAR expr := ParseSqlExpressionForTest(".F. = DELETED() AND 1.25 = r.Qty AND r.Id + 1 = 7")
                // The arithmetic term still needs a residual check. Only row 5 is a candidate.
                VAR rows := QueryOptimizer.OptimizeQuery(expr, 7, aliases, TRUE, "range_rows")
                Check.Equal(1, rows:CountMatches())
                Check.Equal(5, rows:NextMatch(1))
                Check.True(QueryOptimizer.OptimizeQuery(expr, 7, aliases, TRUE, "other"):IsAllMatch())
            })
            RETURN

        [Fact];
        PUBLIC METHOD UnpreparedSubqueryInResidual() AS VOID
            IndexRangeTests.WithTypedRows(FALSE, { =>
                VAR aliases := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
                aliases["r"] := "range_rows"
                VAR counts := Dictionary<STRING, LONG>{StringComparer.OrdinalIgnoreCase}
                counts["range_rows"] := 7
                // Candidate discovery must leave the scalar subquery for the executor.
                VAR residual := "r.Id + (SELECT MAX(s.Id) FROM other_rows s) = 4"
                VAR expr := ParseSqlExpressionForTest(residual)
                VAR plan := QueryOptimizer.OptimizeMultiTableQuery(expr, aliases, counts, TRUE)
                Check.Empty(plan:CandidateBitmaps)
                expr := ParseSqlExpressionForTest(residual + " AND r.Qty = 1.25")
                plan := QueryOptimizer.OptimizeMultiTableQuery(expr, aliases, counts, TRUE)
                VAR rows := plan:CandidateBitmaps["range_rows"]
                Check.Equal(2, rows:CountMatches())
                Check.Equal(5, rows:NextMatch(1))
                Check.Equal(6, rows:NextMatch(6))
                rows := QueryOptimizer.OptimizeQuery(expr, 7, aliases, TRUE, "range_rows")
                Check.Equal(2, rows:CountMatches())
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ExpressionBounds(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR saved := RuntimeState.Optimize
                TRY
                    SET OPTIMIZE ON
                    CREATE CURSOR cmp_rows (Id I, Name C(1))
                    INSERT INTO cmp_rows VALUES (1, "a")
                    INSERT INTO cmp_rows VALUES (2, "b")
                    INSERT INTO cmp_rows VALUES (3, "c")
                    INSERT INTO cmp_rows VALUES (4, "d")
                    INSERT INTO cmp_rows VALUES (5, "e")
                    INDEX ON UPPER(Name) TAG byname
                    OrdSetFocus(0)
                    PRIVATE pcMinimum := "b"
                    VAR sql := "SELECT c.Id FROM cmp_rows c WHERE UPPER(m.pcMinimum) <= UPPER(c.Name) " + ;
                        "AND UPPER(Name) >= 'A' AND 'D' >= UPPER(c.Name) AND c.Id <> 3 INTO CURSOR cmp_out"
                    VAR scans := QueryOptimizerDiagnostic("BoundedRangeScans")
                    VAR exact := SqlOptimizationCount("ExactBitmapPlans")
                    __SqlSelect(sql)
                    VerifyTable(2, sql, TRUE, {{2}, {4}})
                    m.pcMinimum := "c"
                    __SqlSelect(sql)
                    VerifyTable(1, sql, TRUE, {{4}})
                    Check.Equal(IIF(disabled, 0, 2), QueryOptimizerDiagnostic("BoundedRangeScans") - scans)
                    Check.Equal(exact, SqlOptimizationCount("ExactBitmapPlans"))
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
