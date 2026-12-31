USING System
USING System.Collections.Generic
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS StatementSafetyTests
        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, optimize AS LOGIC, indexed AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sc_outer (id I, qty I)
                INSERT INTO sc_outer VALUES (1, 1)
                INSERT INTO sc_outer VALUES (2, 1)
                CREATE CURSOR sc_indexed (id I, qty I)
                INSERT INTO sc_indexed VALUES (1, 1)
                INSERT INTO sc_indexed VALUES (2, 0)
                IF indexed
                    INDEX ON qty TAG qty
                    SET ORDER TO 0
                ENDIF
                DbGoTop()
                VAR saved := RuntimeState.Optimize
                TRY
                    RuntimeState.Optimize := optimize
                    DifferentialTests.Calls := List<INT>{}
                    // A caller variable defers the mutating callback until the scan.
                    PRIVATE rowOffset := 0
                    work()
                FINALLY
                    DifferentialTests.Calls := NULL
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD LogicalXorRejectedDuringBinding(optimize AS LOGIC) AS VOID
            WithRows(FALSE, optimize, TRUE, { =>
                FOREACH VAR sql IN <STRING>{ "SELECT id FROM sc_indexed WHERE qty = 1 .XOR. qty = 0", ;
                    "SELECT .T. XOR .F. AS val FROM sc_indexed", ;
                    "SELECT id FROM sc_indexed WHERE .F. AND (.T. XOR .F.)" }
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql + " INTO CURSOR sc_result") })
                    Check.Equal(10u, failure:SubCode)
                    Check.False(Used("sc_result"))
                NEXT
                __SqlSelect("SELECT id xor FROM sc_indexed INTO CURSOR sc_result")
                Check.Equal("XOR", FieldName(1):ToUpperInvariant())
            })
            RETURN

        PRIVATE STATIC METHOD VerifyBoth(sql AS STRING) AS VOID
            UPDATE sc_indexed SET qty = 0 WHERE id = 2
            DifferentialTests.Calls:Clear()
            __SqlSelect(sql + " INTO CURSOR sc_result")
            VerifyTable(2, sql, TRUE, {{1, 1}, {2, 2}})
            Check.Equal("1,2", String.Join(",", DifferentialTests.Calls))
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD CandidateRows(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, TRUE, { =>
                VAR prefix := "SELECT a.id, SqlEnableNextRow(a.id + m.rowOffset) AS called FROM sc_indexed a WHERE "
                VAR before := SqlOptimizationCount("ExactBitmapPlans")
                FOREACH VAR predicate IN <STRING>{"a.qty = 1", "a.qty >= 1", "NOT (a.qty = 0)", ;
                    "a.qty = 1 OR a.qty = 2", "a.qty IN (SELECT o.qty FROM sc_outer o)"}
                    VerifyBoth(prefix + predicate)
                NEXT
                Check.Equal(before, SqlOptimizationCount("ExactBitmapPlans"))
                VerifyBoth("SELECT a.id, a.id AS copyid FROM sc_indexed a WHERE a.qty = 1 ORDER BY SqlEnableNextRow(a.id + m.rowOffset)")
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD CorrelatedPredicates(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, TRUE, { =>
                VAR prefix := "SELECT o.id, SqlEnableNextRow(o.id + m.rowOffset) AS called FROM sc_outer o WHERE "
                VAR source := " FROM sc_indexed a WHERE a.qty = 1 AND a.id = o.id)"
                VAR scalar := SqlOptimizationCount("CorrelatedScalarPlans")
                VAR existsPlans := SqlOptimizationCount("CorrelatedExistsPlans")
                VAR inPlans := SqlOptimizationCount("CorrelatedInPlans")
                VerifyBoth(prefix + "EXISTS (SELECT a.id" + source)
                VerifyBoth(prefix + "o.id IN (SELECT a.id" + source)
                VerifyBoth(prefix + "1 = (SELECT COUNT(*)" + source)
                VerifyBoth(prefix + "EXISTS (SELECT a.id" + source:Replace("a.id = o.id)", ;
                    "a.id = o.id UNION ALL SELECT b.id FROM sc_indexed b WHERE b.id < 0)"))
                // Even a compiled per-row scan must see the newly eligible indexed record.
                VAR scans := SqlOptimizationCount("InMemoryValueListExecutions")
                VerifyBoth(prefix + "o.id IN (SELECT a.id FROM sc_indexed a WHERE a.qty = 1 AND a.id >= o.id)")
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("InMemoryValueListExecutions") - scans)
                Check.Equal(scalar, SqlOptimizationCount("CorrelatedScalarPlans"))
                Check.Equal(existsPlans, SqlOptimizationCount("CorrelatedExistsPlans"))
                Check.Equal(inPlans, SqlOptimizationCount("CorrelatedInPlans"))
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD NewlyEligibleRowError(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, TRUE, { =>
                VAR area := RuntimeState.Workareas:CurrentWorkarea
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                _TALLY := 77
                VAR failure := Check.ThrowsAny<Error>({ =>
                    SELECT SqlTopSortProbe(SqlEnableNextRow(a.id + m.rowOffset) + 3) AS called ;
                        FROM sc_indexed a WHERE a.qty = 1 INTO CURSOR sc_failed
                })
                Check.Contains("Sort error on row 5", failure:Message)
                Check.Equal("1,2", String.Join(",", DifferentialTests.Calls))
                Check.Equal(77, (INT)_TALLY)
                Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                Check.Equal(1, (INT)RecNo())
                Check.False(Used("sc_failed"))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SiblingProjections(disabled AS LOGIC) AS VOID
            WithRows(disabled, TRUE, FALSE, { =>
                VAR plans := SqlOptimizationCount("CorrelatedScalarPlans")
                VAR count := "(SELECT COUNT(*) FROM sc_indexed a WHERE a.id = o.id AND a.qty = 1) AS hits"
                VAR change := "SqlEnableNextRow(o.id + m.rowOffset) AS called"
                FOREACH VAR fields IN <STRING>{change + ", " + count, count + ", " + change}
                    UPDATE sc_indexed SET qty = 0 WHERE id = 2
                    DifferentialTests.Calls:Clear()
                    __SqlSelect("SELECT " + fields + " FROM sc_outer o INTO CURSOR sc_result")
                    IF fields:StartsWith(change)
                        VerifyTable(2, fields, TRUE, {{1, 1}, {2, 1}})
                    ELSE
                        VerifyTable(2, fields, TRUE, {{1, 1}, {1, 2}})
                    ENDIF
                    Check.Equal("1,2", String.Join(",", DifferentialTests.Calls))
                NEXT
                // An independent subquery runs once, even when it follows the correlated one.
                UPDATE sc_indexed SET qty = 0 WHERE id = 2
                DifferentialTests.Calls:Clear()
                __SqlSelect("SELECT " + count + ", (SELECT SqlEnableNextRow(s.id + m.rowOffset) FROM sc_outer s WHERE s.id = 1) AS called " + ;
                    "FROM sc_outer o INTO CURSOR sc_result")
                VerifyTable(2, "Prepared independent expression", TRUE, {{1, 1}, {1, 1}})
                Check.Equal("1", String.Join(",", DifferentialTests.Calls))
                Check.Equal(plans, SqlOptimizationCount("CorrelatedScalarPlans"))
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD ExistsEvaluation(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, FALSE, { =>
                SELECT o.id FROM sc_outer o WHERE EXISTS (SELECT DISTINCT SqlParityProbe(a.id + m.rowOffset) ;
                    FROM sc_indexed a WHERE a.id = o.id) INTO CURSOR sc_result
                VerifyTable(2, "DISTINCT evaluates its projection", TRUE, {{1}, {2}})
                Check.Equal("1,2", String.Join(",", DifferentialTests.Calls))
                DifferentialTests.Calls:Clear()

                VAR before := SqlOptimizationCount("InMemoryExistsExecutions")
                SELECT o.id FROM sc_outer o WHERE EXISTS (SELECT a.id FROM sc_indexed a ;
                    WHERE a.id >= o.id AND SqlParityProbe(a.id) > 0) INTO CURSOR sc_result
                VerifyTable(2, "A match cannot suppress later calls", TRUE, {{1}, {2}})
                Check.Equal("1,2,2", String.Join(",", DifferentialTests.Calls))
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("InMemoryExistsExecutions") - before)

                VAR failure := Check.ThrowsAny<Error>({ =>
                    SELECT o.id FROM sc_outer o WHERE o.id = 1 AND EXISTS (SELECT a.id FROM sc_indexed a ;
                        WHERE a.id >= o.id AND SqlTopSortProbe(a.id + 3) > 0) INTO CURSOR sc_failed
                })
                Check.Contains("Sort error on row 5", failure:Message)
                Check.False(Used("sc_failed"))
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD ExistsProjectionErrors(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, FALSE, { =>
                VAR prefix := "SELECT o.id FROM sc_outer o WHERE EXISTS (SELECT "
                VAR value := "CAST(2147483648 AS I) FROM sc_indexed a WHERE a.id"
                VAR suffix := ") INTO CURSOR sc_failed"
                FOREACH VAR branch IN <STRING>{"DISTINCT " + value + " = o.id", "DISTINCT " + value + " >= o.id", ;
                    value + " = o.id GROUP BY a.id", value + " = o.id UNION ALL SELECT b.id FROM sc_indexed b", ;
                    "b.id FROM sc_indexed b WHERE b.id = o.id UNION SELECT " + value + " = 1"}
                    Check.ThrowsAny<OverflowException>({ => __SqlSelect(prefix + branch + suffix) })
                    Check.False(Used("sc_failed"))
                NEXT
                // A simple EXISTS only validates its projection.
                __SqlSelect(prefix + value + " = o.id) INTO CURSOR sc_result")
                VerifyTable(2, "Unused cast", TRUE, {{1}, {2}})
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD ScalarErrorOrder(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, FALSE, { =>
                INSERT INTO sc_indexed VALUES (3, 0)
                FOREACH VAR lateError IN <LOGIC>{FALSE, TRUE}
                    DifferentialTests.Calls:Clear()
                    VAR value := IIF(lateError, "SqlTopSortProbe(SqlParityProbe(a.id + m.rowOffset) + 2)", "SqlParityProbe(a.id + m.rowOffset)")
                    VAR sql := "SELECT o.id FROM sc_outer o WHERE 1 = (SELECT CAST(" + value + ;
                        " AS I) FROM sc_indexed a WHERE a.id >= o.id) INTO CURSOR sc_failed"
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql) })
                    Check.Contains(IIF(lateError, "Sort error on row 5", "more than one record"), failure:Message)
                    Check.Equal("1,2,3", String.Join(",", DifferentialTests.Calls))
                    Check.False(Used("sc_failed"))
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RepeatedKey(disabled AS LOGIC) AS VOID
            WithRows(disabled, TRUE, FALSE, { =>
                VAR plans := SqlOptimizationCount("CorrelatedScalarCachePlans")
                SELECT o.id, SqlEnableNextRow(o.id + m.rowOffset) AS called FROM sc_outer o ;
                    WHERE (SELECT COUNT(*) FROM sc_indexed a JOIN sc_outer b ON a.id = b.id WHERE a.qty = o.qty) = 1 ;
                    INTO CURSOR sc_result
                VerifyTable(1, "The same key now matches two rows", TRUE, {{1, 1}})
                Check.Equal("1", String.Join(",", DifferentialTests.Calls))
                Check.Equal(plans, SqlOptimizationCount("CorrelatedScalarCachePlans"))
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD InnerJoinEvaluation(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, FALSE, { =>
                CREATE CURSOR sc_mid (id I)
                INSERT INTO sc_mid VALUES (2)
                INSERT INTO sc_mid VALUES (1)
                CREATE CURSOR sc_tail (id I)
                INSERT INTO sc_tail VALUES (1)
                INSERT INTO sc_tail VALUES (2)
                INSERT INTO sc_tail VALUES (3)
                SELECT o.id, SqlEnableNextRow(o.id + m.rowOffset) AS called FROM sc_outer o ;
                    JOIN sc_indexed a ON o.id = a.id AND o.qty = a.qty ;
                    JOIN sc_mid m1 ON a.id = m1.id JOIN sc_tail t ON m1.id = t.id INTO CURSOR sc_result
                VerifyTable(2, "Recheck the next pair after a projection changes its key", TRUE, {{1, 1}, {2, 2}})
                Check.Equal("1,2", String.Join(",", DifferentialTests.Calls))
                DifferentialTests.Calls:Clear()

                // A failed volatile ON still runs for every combination.
                SELECT o.id FROM sc_outer o JOIN sc_indexed a ON SqlParityProbe(a.id) = 0 ;
                    JOIN sc_tail t ON a.id = t.id INTO CURSOR sc_result
                VerifyTable(0, "Volatile ON", TRUE)
                Check.Equal("1,1,1,2,2,2,1,1,1,2,2,2", String.Join(",", DifferentialTests.Calls))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IndependentJoinSubquery(disabled AS LOGIC) AS VOID
            WithRows(disabled, TRUE, FALSE, { =>
                VAR predicate := "a.id = o.id AND 1 = (SELECT CAST(SqlParityProbe(x.id) AS I) FROM sc_indexed x WHERE x.id = 1)"
                FOREACH VAR source IN <STRING>{"sc_outer o LEFT JOIN sc_indexed a ON " + predicate, ;
                    "(sc_outer o JOIN sc_indexed a ON " + predicate + ") JOIN sc_outer b ON b.id = o.id"}
                    DifferentialTests.Calls:Clear()
                    __SqlSelect("SELECT o.id, a.id AS aid FROM " + source + " INTO CURSOR sc_result")
                    VerifyTable(2, "Independent ON subquery", TRUE, {{1, 1}, {2, 2}})
                    Check.Equal("1,1,1", String.Join(",", DifferentialTests.Calls))
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE), InlineData(TRUE, FALSE)];
        PUBLIC METHOD JoinMatches(disabled AS LOGIC, indexed AS LOGIC) AS VOID
            WithRows(disabled, TRUE, indexed, { =>
                VAR hash := SqlOptimizationCount("HashJoins")
                VAR seeks := SqlOptimizationCount("IndexJoins")
                SELECT o.id, a.id AS aid, SqlEnableNextRow(a.id + m.rowOffset) AS called ;
                    FROM sc_outer o JOIN sc_indexed a ON a.qty = o.qty INTO CURSOR sc_result
                VerifyTable(4, "A new match appears during the first probe", TRUE, ;
                    {{1, 1, 1}, {1, 2, 2}, {2, 1, 1}, {2, 2, 2}})
                Check.Equal("1,2,1,2", String.Join(",", DifferentialTests.Calls))
                Check.Equal(hash, SqlOptimizationCount("HashJoins"))
                Check.Equal(seeks, SqlOptimizationCount("IndexJoins"))
                VAR prefix := "SELECT o.id, SqlEnableNextRow(o.id + m.rowOffset) AS called FROM sc_outer o JOIN sc_indexed a ON a.id = o.id "
                VerifyBoth(prefix + "WHERE a.qty = 1")
                VerifyBoth(prefix + "JOIN sc_outer b ON b.id = a.id WHERE a.qty = 1")
                VerifyBoth("SELECT a.id, SqlEnableNextRow(a.id + m.rowOffset) AS called FROM sc_indexed a " + ;
                    "LEFT JOIN sc_outer o ON a.id = o.id WHERE a.qty = 1")
                VerifyBoth("SELECT a.id, SqlEnableNextRow(a.id + m.rowOffset) AS called FROM (sc_indexed a " + ;
                    "JOIN sc_outer o ON a.id = o.id) JOIN sc_outer b ON b.id = a.id WHERE a.qty = 1")
            })
            RETURN
    END CLASS
END NAMESPACE
