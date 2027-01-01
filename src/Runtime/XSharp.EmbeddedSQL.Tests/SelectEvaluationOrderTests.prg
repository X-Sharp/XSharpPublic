USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SelectEvaluationOrderTests
        PRIVATE CONST Source := " FROM se_rows a WHERE " AS STRING
        PRIVATE CONST Probe := "CAST(a.id + 2147483646.0 AS I) > 0" AS STRING
        PRIVATE CONST Guarded := "a.qty = 1 AND " + Probe AS STRING
        PRIVATE CONST Reversed := Probe + " AND a.qty = 1" AS STRING

        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, optimize AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR se_outer (id I)
                INSERT INTO se_outer VALUES (1)
                CREATE CURSOR se_rows (id I, qty I, maybeqty I NULL)
                INSERT INTO se_rows VALUES (1, 1, 1)
                INSERT INTO se_rows VALUES (2, 0, .NULL.)
                INDEX ON id TAG byid
                INDEX ON qty TAG byqty
                INDEX ON maybeqty TAG bymaybe
                SET ORDER TO 0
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

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinedScanRetry(disabled AS LOGIC) AS VOID
            WithRows(disabled, TRUE, { =>
                VAR joinSql := " FROM se_rows a JOIN se_outer b ON a.id>=b.id WHERE "
                Verify("SELECT a.id" + joinSql + Probe, TRUE)
                Verify("SELECT a.id" + joinSql + Guarded)
                Verify("SELECT id FROM se_outer WHERE EXISTS (SELECT a.id" + joinSql + "a.qty=1)")
                Verify("SELECT id FROM se_outer WHERE id IN (SELECT a.id" + joinSql + "a.qty>=0)")
                Check.ThrowsAny<Error>({ =>
                    __SqlSelect("SELECT id FROM se_outer WHERE id=(SELECT a.id" + joinSql + "a.qty>=0) INTO CURSOR se_result")
                })
                Verify("SELECT id FROM se_outer WHERE id=(SELECT a.id" + joinSql + "a.qty=1)")
            })
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD CompleteRows(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                INSERT INTO se_rows VALUES (3, 0, .NULL.)
                SELECT DISTINCT COUNT(*) AS hits FROM se_rows GROUP BY id INTO CURSOR se_result
                VerifyTable(1, "Streaming groups", TRUE, {{1}})
                SELECT DISTINCT COUNT(*) AS hits FROM se_rows GROUP BY qty ORDER BY hits DESC INTO CURSOR se_result
                VerifyTable(2, "Buffered groups", TRUE, {{2}, {1}})
                SELECT DISTINCT TOP 1 qty, id FROM se_rows ORDER BY qty, id INTO CURSOR se_result
                VerifyTable(1, "Top distinct", TRUE, {{0, 2}})
                SELECT TOP 1 id FROM se_rows ORDER BY qty INTO CURSOR se_result
                VerifyTable(2, "Top ties", TRUE, {{2}, {3}})
                SELECT id FROM se_outer WHERE NOT EXISTS (SELECT id FROM se_rows WHERE qty=9) INTO CURSOR se_result
                VerifyTable(1, "Empty EXISTS", TRUE, {{1}})
                Check.ThrowsAny<Error>({ =>
                    __SqlSelect("SELECT id FROM se_outer WHERE id=(SELECT id FROM se_rows WHERE qty=0) INTO CURSOR se_result")
                })
                SELECT id FROM se_outer WHERE id IN (SELECT id FROM se_rows WHERE qty=1) INTO CURSOR se_result
                VerifyTable(1, "Membership after scalar failure", TRUE, {{1}})
            })
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, fails := FALSE AS LOGIC) AS VOID
            VAR area := RuntimeState.Workareas:CurrentWorkarea
            VAR count := RuntimeState.Workareas:OpenAliases:Count
            _TALLY := 77
            IF fails
                Check.ThrowsAny<OverflowException>({ => __SqlSelect(sql + " INTO CURSOR se_result") })
                Check.Equal(77, (INT)_TALLY)
            ELSE
                __SqlSelect(sql + " INTO CURSOR se_result")
                Check.Equal(1, (INT)_TALLY)
                VerifyTable(1, sql, TRUE, {{1}})
                DbSelectArea("se_rows")
            ENDIF
            Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
            Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
            Check.False(Used("se_result"))
            Check.Equal(1, (INT)RecNo())
            Check.Equal(0, (INT)IndexOrd())
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD IndexedPredicate(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                VAR prefix := "SELECT a.id" + Source
                Verify(prefix + Reversed, TRUE)
                VAR partial := SqlOptimizationCount("PartialBitmapPlans")
                Verify(prefix + Guarded)
                Check.Equal(IIF(optimize .AND. !disabled, 1, 0), SqlOptimizationCount("PartialBitmapPlans") - partial)

                // UNKNOWN must reach the right operand even though this row cannot qualify.
                Verify(prefix + "a.maybeqty = 1 AND " + Probe, TRUE)
                Verify(prefix + "a.qty IN (1, .NULL.) AND " + Probe, TRUE)
                Verify(prefix + "(a.qty = 1 OR a.maybeqty = 1) AND " + Probe, TRUE)
                Verify(prefix + "a.id > 0 AND (a.qty = 1 AND " + Probe + ")")
                Verify(prefix + "a.id > 0 AND (a.maybeqty = 1 AND " + Probe + ")", TRUE)
                Verify(prefix + "NOT (a.maybeqty = 0) AND " + Probe, TRUE)
                Verify(prefix + "a.maybeqty IS NOT NULL AND a.maybeqty = 1 AND " + Probe)
                Verify(prefix + "a.id >= 1 AND (" + Reversed + ")", TRUE)
                Verify(prefix + "a.id = 1 OR (" + Reversed + ")", TRUE)
                Verify(prefix + "a.id = 1 OR (" + Guarded + ")")
                Verify(prefix + "NOT (NOT (" + Probe + ") OR a.qty = 0)", TRUE)
                Verify(prefix + "NOT (a.qty = 0 OR NOT (" + Probe + "))")
                Verify(prefix + "a.id = 1 AND (a.qty = 1 OR CAST(2147483648 AS I) > 0)")
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD OrderedAndAggregateRows(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                VAR top := "SELECT TOP 1 a.id"
                VAR orderBy := " ORDER BY a.id"
                VAR plans := SqlOptimizationCount("IndexOrderedTopPlans")
                Verify(top + " FROM se_rows a" + orderBy)
                Check.Equal(IIF(optimize .AND. !disabled, 1, 0), SqlOptimizationCount("IndexOrderedTopPlans") - plans)
                Verify(top + Source + Reversed + orderBy, TRUE)
                Verify(top + Source + Guarded + orderBy)
                FOREACH VAR field IN <STRING>{"COUNT(*)", "MIN(a.id)"}
                    Verify("SELECT " + field + Source + Reversed, TRUE)
                    Verify("SELECT " + field + Source + Guarded)
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD IndependentSubqueries(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                VAR existsPlans := SqlOptimizationCount("InMemoryExistsExecutions")
                VAR lists := SqlOptimizationCount("InMemoryValueListExecutions")
                VAR scalars := SqlOptimizationCount("InMemoryScalarExecutions")
                VAR prefix := "SELECT o.id FROM se_outer o WHERE "
                FOREACH VAR expression IN <STRING>{"EXISTS (SELECT a.id", "o.id IN (SELECT a.id", ;
                        "o.id = (SELECT a.id", "o.id = (SELECT COUNT(*)", "o.id = (SELECT MIN(a.id)"}
                    VAR sql := prefix + expression + Source
                    Verify(sql + Reversed + ")", TRUE)
                    Verify(sql + "a.maybeqty = 1 AND " + Probe + ")", TRUE)
                    Verify(sql + Guarded + ")")
                NEXT
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("InMemoryExistsExecutions") - existsPlans)
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("InMemoryValueListExecutions") - lists)
                Check.Equal(IIF(disabled, 0, 3), SqlOptimizationCount("InMemoryScalarExecutions") - scalars)
            })
            RETURN
    END CLASS
END NAMESPACE
