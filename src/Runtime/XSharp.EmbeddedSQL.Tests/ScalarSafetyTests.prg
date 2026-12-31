USING System
USING System.Collections.Generic
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS ScalarSafetyTests
        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sc_left (id I, grp I)
                INSERT INTO sc_left VALUES (1, 7)
                CREATE CURSOR sc_right (id I)
                INSERT INTO sc_right VALUES (1)
                CREATE CURSOR sc_outer (seq I, id I NULL, grp I, qty I)
                INSERT INTO sc_outer VALUES (1, 1, 7, 0)
                INSERT INTO sc_outer VALUES (2, 1, 7, 0)
                INSERT INTO sc_outer VALUES (3, 2, 7, 0)
                INSERT INTO sc_outer VALUES (4, 1, 7, 0)
                INSERT INTO sc_outer VALUES (5, .NULL., 7, 0)
                DbGoTo(2)
                VAR saved := RuntimeState.Optimize
                TRY
                    SET OPTIMIZE ON
                    DifferentialTests.Calls := List<INT>{}
                    work()
                FINALLY
                    DifferentialTests.Calls := NULL
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD UnionCursorResults(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                // Each result comes from a different branch. UNION forces cursor execution for all three kinds.
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                SELECT o.seq, (SELECT a.grp FROM sc_left a WHERE a.id = 0 ;
                    UNION ALL SELECT b.id FROM sc_right b WHERE b.id = 0 ;
                    UNION SELECT c.grp FROM sc_left c) AS answer FROM sc_outer o ;
                    WHERE o.id IN (SELECT a.id FROM sc_left a WHERE a.id = 0 ;
                        UNION ALL SELECT b.id FROM sc_right b UNION ALL SELECT c.id FROM sc_left c WHERE c.id = 0) ;
                    AND EXISTS (SELECT a.id FROM sc_left a UNION SELECT b.id FROM sc_right b WHERE b.id = 0) ;
                    INTO CURSOR sc_result
                VerifyTable(3, "Mixed subquery results", TRUE, {{1,7}, {2,7}, {4,7}})
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD UnionCursorErrors(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR area := RuntimeState.Workareas:CurrentWorkarea
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                _TALLY := 77
                VAR failure := Check.ThrowsAny<Error>({ =>
                    SELECT o.seq FROM sc_outer o WHERE 1 = (SELECT a.id FROM sc_left a ;
                        UNION SELECT b.id FROM sc_right b UNION ALL SELECT c.id FROM sc_left c) INTO CURSOR sc_fail
                })
                Check.Contains("more than one record", failure:Message)
                Check.Equal(77, (INT)_TALLY)
                Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                Check.Equal(2, (INT)RecNo())
                Check.False(Used("sc_fail"))

                failure := Check.ThrowsAny<Error>({ =>
                    SELECT o.seq FROM sc_outer o WHERE EXISTS (SELECT a.id FROM sc_left a ;
                        UNION ALL SELECT b.id FROM sc_right b UNION ALL SELECT COUNT(*) FROM sc_left c) INTO CURSOR sc_fail
                })
                Check.Contains("Aggregate expressions in EXISTS", failure:Message)
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                Check.False(Used("sc_fail"))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MemoRefresh(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                INSERT INTO sc_outer VALUES (6, .NULL., 1, 0)
                INSERT INTO sc_outer VALUES (7, .NULL., 1, 0)
                INSERT INTO sc_outer VALUES (8, 2, 1, 0)
                VAR hits := SqlOptimizationCount("CorrelatedScalarCacheHits")
                VAR executions := SqlOptimizationCount("ScalarExecutions")
                // A NULL first component can still match the second branch.
                SELECT o.seq, (SELECT SUM(a.grp) FROM sc_left a WHERE a.id = o.id GROUP BY a.id ;
                    UNION SELECT SUM(b.id) FROM sc_right b WHERE b.id = o.grp GROUP BY b.id) AS amount ;
                    FROM sc_outer o INTO CURSOR sc_result
                VerifyTable(8, "Repeated and changed UNION keys", TRUE, ;
                    {{1,7}, {2,7}, {3,NULL}, {4,7}, {5,NULL}, {6,1}, {7,1}, {8,1}})
                Check.Equal(IIF(disabled, 0, 3), SqlOptimizationCount("CorrelatedScalarCacheHits") - hits)
                Check.Equal(IIF(disabled, 8, 5), SqlOptimizationCount("ScalarExecutions") - executions)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MemoAliasChange(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                PRIVATE wanted := 7, lateWidth := 0
                VAR hits := SqlOptimizationCount("CorrelatedScalarCacheHits")
                VAR executions := SqlOptimizationCount("ScalarExecutions")
                // A caller variable keeps the width dynamic. Opening m must
                // validate m.wanted again even though it repeats the first key.
                VAR failure := Check.ThrowsAny<Error>({ =>
                    SELECT SPACE(ABS(o.seq + lateWidth)) AS filler FROM sc_outer o WHERE 7 = ;
                        (SELECT a.grp FROM sc_left a WHERE a.id = o.id AND a.grp = m.wanted GROUP BY a.grp) INTO CURSOR m
                })
                Check.Contains("Unknown table alias in subquery", failure:Message)
                Check.Equal(1, SqlOptimizationCount("ScalarExecutions") - executions)
                Check.Equal(hits, SqlOptimizationCount("CorrelatedScalarCacheHits"))
                Check.False(Used("m"))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MemoMissAfterHit(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                INSERT INTO sc_left VALUES (2, 8)
                INSERT INTO sc_left VALUES (2, 9)
                DbSelectArea("sc_outer")
                DbGoTo(2)
                VAR hits := SqlOptimizationCount("CorrelatedScalarCacheHits")
                VAR executions := SqlOptimizationCount("ScalarExecutions")
                _TALLY := 77
                VAR failure := Check.ThrowsAny<Error>({ =>
                    SELECT o.seq FROM sc_outer o WHERE 7 = ;
                        (SELECT a.grp FROM sc_left a WHERE a.id = o.id GROUP BY a.grp) INTO CURSOR sc_fail
                })
                Check.Contains("more than one record", failure:Message)
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("CorrelatedScalarCacheHits") - hits)
                Check.Equal(IIF(disabled, 3, 2), SqlOptimizationCount("ScalarExecutions") - executions)
                Check.Equal(77, (INT)_TALLY)
                Check.Equal(2, (INT)RecNo())
                Check.False(Used("sc_fail"))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD JoinedScalar(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR plans := SqlOptimizationCount("CorrelatedScalarCachePlans")
                VAR skips := SqlOptimizationCount("CorrelatedScalarNullKeys")
                SELECT o.seq, (SELECT COUNT(*) FROM sc_left a JOIN sc_right b ;
                    ON a.id = b.id AND SqlScalarCall(b.id) = 2 WHERE a.id = o.id AND a.grp = o.grp) AS hits ;
                    FROM sc_outer o INTO CURSOR sc_result
                VerifyTable(5, "Only the second call matches", TRUE, {{1, 0}, {2, 1}, {3, 0}, {4, 0}, {5, 0}})
                Check.Equal(5, DifferentialTests.Calls:Count)
                DifferentialTests.Calls:Clear()
                UPDATE sc_outer SET qty = (SELECT COUNT(*) FROM sc_left a JOIN sc_right b ;
                    ON a.id = b.id AND SqlScalarCall(b.id) = 4 WHERE a.id = sc_outer.id AND a.grp = sc_outer.grp)
                Check.Equal(5, (INT)_TALLY)
                Check.Equal(5, DifferentialTests.Calls:Count)
                SELECT seq, qty FROM sc_outer INTO CURSOR sc_result
                VerifyTable(5, "Only the fourth call matches", TRUE, {{1, 0}, {2, 0}, {3, 0}, {4, 1}, {5, 0}})
                Check.Equal(plans, SqlOptimizationCount("CorrelatedScalarCachePlans"))
                Check.Equal(skips, SqlOptimizationCount("CorrelatedScalarNullKeys"))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RepeatedKeyError(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR area := RuntimeState.Workareas:CurrentWorkarea
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                _TALLY := 77
                VAR failure := Check.ThrowsAny<Error>({ =>
                    SELECT o.seq FROM sc_outer o WHERE 1 = (SELECT COUNT(*) FROM sc_left a JOIN sc_right b ;
                        ON a.id = b.id AND SqlTopSortProbe(SqlScalarCall(b.id) + 1) > 0 WHERE a.id = o.id) INTO CURSOR sc_fail
                })
                Check.Contains("Sort error on row 5", failure:Message)
                Check.Equal(4, DifferentialTests.Calls:Count)
                Check.Equal(77, (INT)_TALLY)
                Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                Check.Equal(2, (INT)RecNo())
                Check.False(Used("sc_fail"))
            })
            RETURN

        [Theory, InlineData(TRUE, TRUE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, FALSE)];
        PUBLIC METHOD IndexedSourceChange(disabled AS LOGIC, scalar AS LOGIC) AS VOID
            WithRows(disabled, { =>
                CREATE CURSOR sc_indexed (id I, qty I)
                INSERT INTO sc_indexed VALUES (1, 1)
                INSERT INTO sc_indexed VALUES (2, 0)
                INDEX ON qty TAG qty
                SET ORDER TO 0
                PRIVATE rowOffset := 0
                VAR counter := IIF(scalar, "InMemoryScalarExecutions", "InMemoryValueListExecutions")
                VAR before := SqlOptimizationCount(counter)
                IF scalar
                    SELECT o.seq FROM sc_outer o WHERE o.seq = (SELECT CAST(SqlEnableNextRow(a.id + m.rowOffset) AS I) FROM sc_indexed a ;
                        WHERE a.qty = 1 AND a.id = o.seq) INTO CURSOR sc_result
                ELSE
                    SELECT o.seq FROM sc_outer o WHERE o.seq IN (SELECT SqlEnableNextRow(a.id + m.rowOffset) FROM sc_indexed a ;
                        WHERE a.qty = 1 AND a.id = o.seq) INTO CURSOR sc_result
                ENDIF
                VerifyTable(2, "A projection can make the next key eligible", TRUE, {{1}, {2}})
                Check.Equal(IIF(disabled, 0, 5), SqlOptimizationCount(counter) - before)
                Check.Equal("1,2", String.Join(",", DifferentialTests.Calls))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ExpandedView(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                CREATE DATABASE sc_database
                CREATE TABLE sc_source (id I)
                INSERT INTO sc_source VALUES (1)
                CREATE VIEW sc_view AS SELECT id FROM sc_source WHERE SqlParityProbe(id) > 0
                DifferentialTests.Calls:Clear()
                VAR plans := SqlOptimizationCount("CorrelatedScalarCachePlans")
                SELECT o.seq, (SELECT COUNT(*) FROM sc_view v WHERE v.id = o.id) AS hits ;
                    FROM sc_outer o INTO CURSOR sc_result
                VerifyTable(5, "Volatile view", TRUE, {{1, 1}, {2, 1}, {3, 0}, {4, 1}, {5, 0}})
                Check.Equal(5, DifferentialTests.Calls:Count)
                Check.Equal(plans, SqlOptimizationCount("CorrelatedScalarCachePlans"))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DerivedSources(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR nested := " WHERE EXISTS (SELECT b.id FROM sc_right b WHERE b.id = a.id"
                VAR plans := SqlOptimizationCount("CorrelatedScalarCachePlans")
                VAR hits := SqlOptimizationCount("CorrelatedScalarCacheHits")
                VAR skips := SqlOptimizationCount("CorrelatedScalarNullKeys")
                FOREACH VAR suffix IN <STRING>{ " WHERE SqlParityProbe(a.id) > 0", ;
                    nested + " AND SqlParityProbe(b.id) > 0)", ;
                    " UNION SELECT b.id FROM sc_right b WHERE SqlParityProbe(b.id) > 0", ;
                    " WITH (BUFFERING = SqlParityProbe(1) < 0)", nested + ")" }
                    DifferentialTests.Calls:Clear()
                    VAR sql := "SELECT o.seq, (SELECT COUNT(*) FROM (SELECT a.id FROM sc_left a" + suffix + ;
                        ") d WHERE d.id = o.id) AS hits FROM sc_outer o INTO CURSOR sc_result"
                    __SqlSelect(sql)
                    VerifyTable(5, sql, TRUE, {{1, 1}, {2, 1}, {3, 0}, {4, 1}, {5, 0}})
                    IF suffix == nested + ")"
                        Check.Empty(DifferentialTests.Calls)
                    ELSE
                        // VFP evaluates a buffering hint once per statement, even for a correlated derived table.
                        Check.Equal(IIF(suffix:Contains("BUFFERING"), 1, 5), DifferentialTests.Calls:Count)
                        Check.Equal(plans, SqlOptimizationCount("CorrelatedScalarCachePlans"))
                    ENDIF
                NEXT
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("CorrelatedScalarCachePlans") - plans)
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("CorrelatedScalarCacheHits") - hits)
                // Materializing a derived source can fail even for a NULL key.
                Check.Equal(skips, SqlOptimizationCount("CorrelatedScalarNullKeys"))
            })
            RETURN
    END CLASS
END NAMESPACE

FUNCTION SqlScalarCall(id AS INT) AS INT
    SqlParityProbe(id)
    RETURN XSharp.EmbeddedSQL.Tests.DifferentialTests.Calls:Count

FUNCTION SqlEnableNextRow(id AS INT) AS INT
    IF id == 1
        VAR area := Select()
        TRY
            DbSelectArea("sc_indexed")
            DbGoTo(2)
            FieldPut(2, 1)
            DbGoTo(1)
        FINALLY
            DbSelectArea(area)
        END TRY
    ENDIF
    RETURN SqlParityProbe(id)
