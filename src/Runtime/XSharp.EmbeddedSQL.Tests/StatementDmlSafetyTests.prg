USING System
USING System.Collections.Generic
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS StatementDmlSafetyTests
        PRIVATE CONST MatchingRows := " FROM sc_indexed a WHERE a.qty = 1 AND a.id = sc_outer.id)" AS STRING

        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, optimize AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sc_indexed (id I, qty I)
                INSERT INTO sc_indexed VALUES (1, 1)
                INSERT INTO sc_indexed VALUES (2, 0)
                INDEX ON qty TAG qty
                SET ORDER TO 0
                DbGoTo(1)
                CREATE CURSOR sc_outer (id I, qty I, hits I)
                INSERT INTO sc_outer VALUES (1, 0, 0)
                INSERT INTO sc_outer VALUES (2, 0, 0)
                INSERT INTO sc_outer VALUES (3, 0, 0)
                DbGoTo(1)
                VAR saved := RuntimeState.Optimize
                VAR area := RuntimeState.Workareas:CurrentWorkarea
                VAR existsPlans := SqlOptimizationCount("CorrelatedExistsPlans")
                VAR inPlans := SqlOptimizationCount("CorrelatedInPlans")
                VAR scalarPlans := SqlOptimizationCount("CorrelatedScalarPlans")
                VAR memoPlans := SqlOptimizationCount("CorrelatedScalarCachePlans")
                TRY
                    RuntimeState.Optimize := optimize
                    DifferentialTests.Calls := List<INT>{}
                    work()
                    Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
                    Check.Equal(existsPlans, SqlOptimizationCount("CorrelatedExistsPlans"))
                    Check.Equal(inPlans, SqlOptimizationCount("CorrelatedInPlans"))
                    Check.Equal(scalarPlans, SqlOptimizationCount("CorrelatedScalarPlans"))
                    Check.Equal(memoPlans, SqlOptimizationCount("CorrelatedScalarCachePlans"))
                FINALLY
                    DifferentialTests.Calls := NULL
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD ResetSource() AS VOID
            UPDATE sc_indexed SET qty = 0 WHERE id = 2
            DifferentialTests.Calls:Clear()
            RETURN

        PRIVATE STATIC METHOD VerifyMatches(deletedRows := FALSE AS LOGIC) AS VOID
            Check.Equal(2, (INT)_TALLY)
            Check.Equal("1,2", String.Join(",", DifferentialTests.Calls))
            FOR VAR n := 1 TO 3
                DbGoTo(n)
                Check.Equal(IIF(n <= 2, n, 0), (INT)FieldGet(2))
                Check.Equal(deletedRows .AND. n <= 2, Deleted())
            NEXT
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD CorrelatedWhere(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            FOREACH VAR predicate IN <STRING>{"EXISTS (SELECT a.id" + MatchingRows, ;
                    "EXISTS (SELECT a.id FROM sc_indexed a WHERE a.qty = 1 AND (sc_outer.id) == a.id)", ;
                    "sc_outer.id IN (SELECT a.id" + MatchingRows, "1 = (SELECT COUNT(*)" + MatchingRows}
                WithRows(disabled, optimize, { =>
                    __SqlUpdate("UPDATE sc_outer SET qty = SqlEnableNextRow(sc_outer.id) WHERE " + predicate)
                    VerifyMatches()
                    ResetSource()
                    __SqlDelete("DELETE FROM sc_outer WHERE " + predicate + " AND SqlEnableNextRow(sc_outer.id) > 0")
                    VerifyMatches(TRUE)
                })
            NEXT
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD SetSubquery(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                // The first assignment needs to see changes made by the second on the previous row.
                UPDATE sc_outer SET hits = (SELECT COUNT(*) FROM sc_indexed a WHERE a.id = sc_outer.id AND a.qty = 1), ;
                    qty = SqlEnableNextRow(sc_outer.id)
                Check.Equal(3, (INT)_TALLY)
                Check.Equal("1,2,3", String.Join(",", DifferentialTests.Calls))
                FOR VAR n := 1 TO 3
                    DbGoTo(n)
                    Check.Equal(n, (INT)FieldGet(2))
                    Check.Equal(IIF(n <= 2, 1, 0), (INT)FieldGet(3))
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD JoinedSource(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                UPDATE sc_outer SET qty = SqlEnableNextRow(sc_outer.id) FROM sc_indexed a ;
                    WHERE sc_outer.id = a.id AND a.qty = 1
                VerifyMatches()
                ResetSource()
                UPDATE sc_outer SET qty = 0
                UPDATE p SET qty = SqlEnableNextRow(p.id) FROM sc_outer p JOIN sc_indexed a ON a.id = p.id WHERE a.qty = 1
                VerifyMatches()
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD SecondRowFailure(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                VAR predicate := "EXISTS (SELECT a.id" + MatchingRows
                VAR probe := "SqlTopSortProbe(SqlEnableNextRow(sc_outer.id) + 3)"
                FOREACH VAR isDelete IN <LOGIC>{FALSE, TRUE}
                    _TALLY := 77
                    VAR failure := Check.ThrowsAny<Error>({ =>
                        IF isDelete
                            __SqlDelete("DELETE FROM sc_outer WHERE " + predicate + " AND " + probe + " > 0")
                        ELSE
                            __SqlUpdate("UPDATE sc_outer SET qty = " + probe + " WHERE " + predicate)
                        ENDIF
                    })
                    Check.Contains("Sort error on row 5", failure:Message)
                    Check.Equal(77, (INT)_TALLY)
                    Check.Equal(2, (INT)RecNo())
                    Check.Equal("1,2", String.Join(",", DifferentialTests.Calls))
                    // Earlier updates survive. Correlated DELETE defers all writes.
                    FOR VAR n := 1 TO 3
                        DbGoTo(n)
                        Check.Equal(IIF(n == 1, 4, 0), (INT)FieldGet(2))
                        Check.False(Deleted())
                    NEXT
                    IF !isDelete
                        ResetSource()
                    ENDIF
                NEXT
            })
            RETURN
    END CLASS
END NAMESPACE
