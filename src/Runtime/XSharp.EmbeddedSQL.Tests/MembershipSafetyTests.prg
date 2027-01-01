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
        PUBLIC METHOD MembershipArgumentFailureAndReuse(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                VAR tail := " FROM guard_rows p INTO CURSOR arg_out"
                VAR lazy := "SELECT p.id IN (1,5,SqlTopSortProbe(p.id)) AS hit" + tail
                __SqlSelect(lazy)
                VerifyTable(3u, lazy, TRUE, {{TRUE}, {TRUE}, {TRUE}})

                VAR eager := "SELECT INLIST(p.id,1,SqlTopSortProbe(p.id)) AS hit, p.id IN (1,5,NULL) AS known" + tail
                VAR query := XSharp.VFP.FoxEmbeddedSQL.ParseSqlSelect(eager)
                FOR VAR pass := 1 TO 3
                    DbSelectArea("guard_rows")
                    DbGoTo(2)
                    FieldPut(1, IIF(pass == 2, 4, 5))
                    IF pass == 2
                        XSharp.VFP.FoxEmbeddedSQL.ExecuteSelect(query)
                        VerifyTable(3u, eager, TRUE, {{TRUE,TRUE}, {TRUE,NULL}, {TRUE,TRUE}})
                    ELSE
                        VAR failure := Check.ThrowsAny<Error>({ => XSharp.VFP.FoxEmbeddedSQL.ExecuteSelect(query) })
                        Check.Contains("Sort error on row 5", failure:Message)
                        Check.False(Used("arg_out"))
                    ENDIF
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD VolatileRemainder(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                VAR before := SqlOptimizationCount("ExactBitmapPlans")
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
                    Check.Equal(before, SqlOptimizationCount("ExactBitmapPlans"))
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

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MixedConditionalMembership(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR mm_outer (id I, qty I)
                INSERT INTO mm_outer VALUES (1,10)
                INSERT INTO mm_outer VALUES (2,20)
                INSERT INTO mm_outer VALUES (3,30)
                CREATE CURSOR mm_inner (kid I)
                FOR VAR i := 1 TO 20
                    INSERT INTO mm_inner VALUES (i)
                NEXT
                SELECT id FROM mm_outer WHERE id IN (SELECT IIF(kid=2,'2',kid) FROM mm_inner) ORDER BY id INTO CURSOR mm_out
                VerifyTable(2, "Mixed membership", TRUE, {{1},{3}})
                SELECT id FROM mm_outer WHERE id NOT IN (SELECT DISTINCT ICASE(kid=1,kid,kid=2,'x',kid) FROM mm_inner) INTO CURSOR mm_out
                VerifyTable(1, "Incompatible values do not match", TRUE, {{2}})
                SELECT id FROM mm_outer WHERE id NOT IN (SELECT IIF(kid=2,NULL,kid) FROM mm_inner) INTO CURSOR mm_out
                VerifyTable(0, "Real NULL still propagates", TRUE)
                SELECT id FROM mm_outer WHERE id IN (SELECT IIF(kid=1,1,'2') FROM mm_inner WHERE kid=id) INTO CURSOR mm_out
                VerifyTable(1, "Correlated sample precedes filtering", TRUE, {{1}})
                SELECT id FROM mm_outer WHERE id = ANY (SELECT IIF(kid=2,'2',kid) FROM mm_inner) ORDER BY id INTO CURSOR mm_out
                VerifyTable(2, "ANY uses membership equality", TRUE, {{1},{3}})
                SELECT id FROM mm_outer WHERE id <> ALL (SELECT IIF(kid=2,'2',kid) FROM mm_inner) INTO CURSOR mm_out
                VerifyTable(1, "ALL uses membership inequality", TRUE, {{2}})
                Check.Equal(9u, Check.ThrowsAny<Error>({ =>
                    SELECT id FROM mm_outer WHERE id < ALL (SELECT IIF(kid=2,'2',kid) FROM mm_inner WHERE kid=2) INTO CURSOR mm_bad
                }):SubCode)
                Check.Equal(107u, Check.ThrowsAny<Error>({ =>
                    UPDATE mm_outer SET qty=0 WHERE id IN (SELECT IIF(kid=1,'1',kid) FROM mm_inner WHERE kid>1)
                }):SubCode)
                Check.Equal(107u, Check.ThrowsAny<Error>({ =>
                    DELETE FROM mm_outer WHERE id NOT IN (SELECT IIF(kid=1,'1',kid) FROM mm_inner)
                }):SubCode)
                UPDATE mm_outer SET qty=qty+1 WHERE id IN (SELECT IIF(kid=2,'2',kid) FROM mm_inner)
                Check.Equal(2, (INT)_TALLY)
                DELETE FROM mm_outer WHERE id NOT IN (SELECT IIF(kid=2,'2',kid) FROM mm_inner)
                Check.Equal(1, (INT)_TALLY)
                DbSelectArea("mm_outer")
                FOR VAR i := 1 TO 3
                    DbGoTo(i)
                    Check.Equal(i == 2, Deleted())
                    Check.Equal(i * 10 + IIF(i == 2, 0, 1), (INT)FieldGet(2))
                NEXT
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
