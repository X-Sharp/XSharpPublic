USING System
USING System.Collections.Generic
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS MembershipSafetyTests
        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, optimize AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR picks (id I)
                INSERT INTO picks VALUES (1)
                CREATE CURSOR details (id I)
                INSERT INTO details VALUES (1)
                INSERT INTO details VALUES (5)
                CREATE CURSOR guard_rows (id I, qty I)
                INSERT INTO guard_rows VALUES (1, 0)
                INSERT INTO guard_rows VALUES (5, 0)
                INSERT INTO guard_rows VALUES (1, 0)
                DbGoTo(1)
                VAR saved := RuntimeState.Optimize
                TRY
                    RuntimeState.Optimize := optimize
                    work()
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD VolatileRemainder(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                VAR before := SqlOptimizationCount("MembershipBitmaps")
                VAR calls := List<INT>{}
                DifferentialTests.Calls := calls
                TRY
                    VAR membership := "p.id IN (SELECT k.id FROM picks k)"
                    VAR suffix := " FROM details e WHERE e.id = p.id AND SqlParityProbe(e.id) > 0)"
                    FOREACH VAR predicate IN <STRING>{"EXISTS (SELECT e.id" + suffix, "1 = (SELECT COUNT(*)" + suffix}
                        FOREACH VAR condition IN <STRING>{membership + " AND " + predicate, predicate + " AND " + membership}
                            VAR sql := "SELECT p.id FROM guard_rows p WHERE " + condition + " INTO CURSOR picked"
                            calls:Clear()
                            __SqlSelect(sql)
                            VerifyTable(2, sql, TRUE, {{1}, {1}})
                            Check.Equal("1,5,1", String.Join(",", calls))

                            // Correlated expressions refresh even on the row excluded by IN.
                            _TALLY := 77
                            VAR failure := Check.ThrowsAny<Error>({ =>
                                __SqlSelect(sql:Replace("SqlParityProbe", "SqlTopSortProbe"))
                            })
                            Check.Contains("Sort error on row 5", failure:Message)
                            Check.Equal(77, (INT)_TALLY)
                            Check.False(Used("picked"))
                        NEXT
                    NEXT
                    Check.Equal(before, SqlOptimizationCount("MembershipBitmaps"))
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD ExcludedRowWriteFailure(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                _TALLY := 77
                VAR failure := Check.ThrowsAny<Error>({ =>
                    UPDATE guard_rows SET qty = qty + 1 WHERE guard_rows.id IN (SELECT k.id FROM picks k) AND ;
                        EXISTS (SELECT e.id FROM details e WHERE e.id = guard_rows.id AND SqlTopSortProbe(e.id) > 0)
                })
                Check.Contains("Sort error on row 5", failure:Message)
                Check.Equal(2, (INT)RecNo())
                Check.Equal(77, (INT)_TALLY)
                failure := Check.ThrowsAny<Error>({ =>
                    DELETE FROM guard_rows WHERE ;
                        1 = (SELECT COUNT(*) FROM details e WHERE e.id = guard_rows.id AND SqlTopSortProbe(e.id) > 0) ;
                        AND guard_rows.id IN (SELECT k.id FROM picks k)
                })
                Check.Contains("Sort error on row 5", failure:Message)
                Check.Equal(2, (INT)RecNo())
                Check.Equal(77, (INT)_TALLY)
                // UPDATE retains earlier writes. Correlated DELETE defers all writes.
                FOR VAR n := 1 TO 3
                    DbGoTo(n)
                    Check.Equal(IIF(n == 1, 1, 0), (INT)FieldGet(2))
                    Check.False(Deleted())
                NEXT
            })
            RETURN
    END CLASS
END NAMESPACE
