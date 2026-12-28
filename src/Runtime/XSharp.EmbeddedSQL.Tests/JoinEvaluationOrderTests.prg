USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS JoinEvaluationOrderTests
        PRIVATE CONST Prefix := "SELECT o.id FROM je_one o " AS STRING
        PRIVATE CONST EqualKey := "o.id = a.id" AS STRING
        PRIVATE CONST Probe := "CAST(a.id + 2147483646.0 AS I) > 0" AS STRING
        PRIVATE CONST Guarded := EqualKey + " AND " + Probe AS STRING
        PRIVATE CONST Reversed := Probe + " AND " + EqualKey AS STRING

        [ThreadStatic];
        INTERNAL STATIC PairCount AS INT
        [ThreadStatic];
        INTERNAL STATIC FailLastPair AS LOGIC

        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, indexed AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR je_one (id I, qty I)
                INSERT INTO je_one VALUES (1, 0)
                CREATE CURSOR je_other (id I)
                INSERT INTO je_other VALUES (1)
                CREATE CURSOR je_empty (id I)
                CREATE CURSOR je_rows (id I, grp I, maybeid I NULL)
                INSERT INTO je_rows VALUES (1, 1, 1)
                // Exceed the small nested-loop threshold with one matching row.
                FOR VAR n := 2 TO 20
                    INSERT INTO je_rows VALUES (2, 1, .NULL.)
                NEXT
                IF indexed
                    INDEX ON id TAG byid
                    SET ORDER TO 0
                ENDIF
                DbGoTo(1)
                work()
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD Verify(source AS STRING, fails := FALSE AS LOGIC, count := 1 AS INT) AS VOID
            VAR area := RuntimeState.Workareas:CurrentWorkarea
            VAR aliases := RuntimeState.Workareas:OpenAliases:Count
            VAR sql := Prefix + source + " INTO CURSOR je_result"
            _TALLY := 77
            IF fails
                Check.ThrowsAny<OverflowException>({ => __SqlSelect(sql) })
                Check.Equal(77, (INT)_TALLY)
            ELSE
                __SqlSelect(sql)
                Check.Equal(count, (INT)_TALLY)
                Check.Equal(count, (INT)RecCount())
                IF count > 0
                    Check.Equal(1, (INT)FieldGet(1))
                ENDIF
                DbCloseArea()
                DbSelectArea("je_rows")
            ENDIF
            Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
            Check.Equal(aliases, RuntimeState.Workareas:OpenAliases:Count)
            Check.False(Used("je_result"))
            Check.Equal(1, (INT)RecNo())
            Check.Equal(0, (INT)IndexOrd())
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE), InlineData(TRUE, FALSE)];
        PUBLIC METHOD TwoTablePositions(disabled AS LOGIC, indexed AS LOGIC) AS VOID
            WithRows(disabled, indexed, { =>
                SELECT je_one
                INSERT INTO je_one VALUES (2, 0)
                INSERT INTO je_one VALUES (3, 0)
                INDEX ON id TAG byid
                OrdSetFocus(0)
                VAR counter := IIF(indexed, "IndexJoins", "HashJoins")
                VAR before := SqlOptimizationCount(counter)
                VAR filtered := SqlOptimizationCount("WherePrefilteredJoins")
                VAR source := " o.id FROM je_one o JOIN je_rows a ON o.id = a.id WHERE o.id >= 2 INTO CURSOR je_result"
                __SqlSelect("SELECT TOP 1" + source)
                VerifyTable(1, "Early TOP stops at the first qualifying pair", TRUE, {{2}})
                Check.Equal(2, (INT)XSharp.RT.Functions.RecNo("je_one"))
                Check.Equal(2, (INT)XSharp.RT.Functions.RecNo("je_rows"))

                __SqlSelect("SELECT TOP 20" + source)
                VerifyTable(19, "Exhaustion returns both sources to the top", TRUE)
                Check.Equal(1, (INT)XSharp.RT.Functions.RecNo("je_one"))
                Check.Equal(1, (INT)XSharp.RT.Functions.RecNo("je_rows"))
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount(counter) - before)
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("WherePrefilteredJoins") - filtered)
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE), InlineData(TRUE, FALSE)];
        PUBLIC METHOD OrderedKeys(disabled AS LOGIC, indexed AS LOGIC) AS VOID
            WithRows(disabled, indexed, { =>
                FOREACH VAR source IN <STRING>{"JOIN je_rows a ON ", "LEFT JOIN je_rows a ON ", ", je_rows a WHERE "}
                    Verify(source + Reversed, TRUE)
                    Verify(source + "o.id = a.grp AND (" + Reversed + ")", TRUE)
                    Verify(source + "o.id = a.maybeid AND " + Probe, TRUE)
                    VAR counter := IIF(indexed, "IndexJoins", "HashJoins")
                    VAR before := SqlOptimizationCount(counter)
                    Verify(source + "(" + Guarded + ")")
                    VerifySqlOptimization(counter, before)
                    Verify(source + EqualKey + " AND CAST(a.id + 2147483647.0 AS I) > 0", TRUE)
                NEXT
                // A WHERE equality or bitmap must not bypass a failing ON.
                Verify("JOIN je_rows a ON " + Probe + " WHERE " + EqualKey, TRUE)
                Verify("JOIN je_rows a ON " + Probe + " WHERE a.id = 1", TRUE)
                Verify("JOIN je_rows a ON o.id = a.grp AND " + Probe + " WHERE " + EqualKey, TRUE)
                // Per-pair correlated results are refreshed before evaluating ON.
                INSERT INTO je_other VALUES (2)
                DbSelectArea("je_rows")
                VAR refresh := "je_rows a ON " + EqualKey + " AND EXISTS (SELECT b.id FROM je_other b WHERE " + ;
                    "b.id=a.id AND CAST(b.id + 2147483646.0 AS I) > 0)"
                Verify("JOIN " + refresh, TRUE)
                Verify("LEFT JOIN " + refresh, TRUE)
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD CurrencyConversion(disabled AS LOGIC, indexed AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR je_price (id I, price Y)
                INSERT INTO je_price VALUES (1, $1.00)
                CREATE CURSOR je_value (sid I, amount B)
                FOR VAR n := 1 TO 17
                    DbAppend()
                    FieldPut(1, n)
                    FieldPut(2, IIF(n == 1, 1.0, Math.Pow(10.0, 35.0)))
                NEXT
                IF indexed
                    INDEX ON sid TAG bysid
                    SET ORDER TO 0
                ENDIF
                VAR sql := "SELECT id FROM je_price JOIN je_value ON "
                Check.ThrowsAny<OverflowException>({ => __SqlSelect(sql + "price = amount AND (id) == sid INTO CURSOR je_result") })
                __SqlSelect(sql + "(id) == sid AND price = amount INTO CURSOR je_result")
                VerifyTable(1, sql, TRUE, {{1}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD MultiSource(disabled AS LOGIC, indexed AS LOGIC) AS VOID
            WithRows(disabled, indexed, { =>
                VAR grouped := "LEFT JOIN (je_rows a JOIN je_other b ON a.grp >= b.id) ON "
                Verify(grouped + Reversed, TRUE)
                VAR hashes := SqlOptimizationCount("HashJoins")
                Verify(grouped + Guarded)
                VerifySqlOptimization("HashJoins", hashes)
                // No grp matches qty. Only a leading equality can suppress the overflow.
                Verify(grouped + Probe + " AND (grp) = ((qty))", TRUE)
                hashes := SqlOptimizationCount("HashJoins")
                Verify(grouped + "(grp) = ((qty)) AND " + Probe + " WHERE a.id IS NULL")
                VerifySqlOptimization("HashJoins", hashes)
                VAR streams := SqlOptimizationCount("StreamingGroupedJoins")
                Verify(grouped + "(maybeid) = (o.id) WHERE a.id IS NOT NULL")
                VerifySqlOptimization("StreamingGroupedJoins", streams)
                VAR flat := "JOIN je_other b ON o.id = b.id JOIN je_rows a ON "
                Verify(flat + Reversed, TRUE)
                Verify(flat + "o.id = a.grp WHERE " + Reversed, TRUE)
                Verify(flat + "o.id = a.grp WHERE " + Guarded)
                // Null extension can turn a normally definite key into UNKNOWN.
                Verify("LEFT JOIN je_empty e ON o.id = e.id LEFT JOIN je_rows a ON e.id = a.id AND " + Probe, TRUE)
                Verify("LEFT JOIN (je_rows a LEFT JOIN je_empty e ON a.id = e.id) ON o.id = e.id AND " + Probe, TRUE)
                Verify("LEFT JOIN je_empty e ON o.id = e.id LEFT JOIN je_rows a ON (e.id) = (grp) AND " + Probe, TRUE)
                // An empty final source leaves no combination on which to evaluate ON.
                Verify("JOIN je_rows a ON " + Reversed + " JOIN je_empty e ON a.id = e.id", FALSE, 0)
            })
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD OuterJoinSteps(disabled AS LOGIC, indexed AS LOGIC) AS VOID
            WithRows(disabled, indexed, { =>
                INSERT INTO je_one VALUES (3, 0)
                INSERT INTO je_other VALUES (1)
                // A materialized full join feeds a second step with duplicates and null-extended inputs.
                VAR sql := "SELECT o.id AS lhs, r.id AS rhs, t.id AS lastid, COUNT(*) AS hits " + ;
                    "FROM je_one o FULL JOIN je_rows r ON o.id=r.id LEFT JOIN je_other t ON r.id=t.id " + ;
                    "GROUP BY 1,2,3 ORDER BY 2,1 INTO CURSOR je_result"
                __SqlSelect(sql)
                VerifyTable(3, sql, TRUE, {{3, NULL, NULL, 1}, {1, 1, 1, 2}, {NULL, 2, NULL, 19}})
                sql := "SELECT o.id, r.id AS matched, t.id AS extra FROM je_one o " + ;
                    "LEFT JOIN je_rows r ON o.id=r.id LEFT JOIN je_other t ON r.id=t.id " + ;
                    "ORDER BY 1 INTO CURSOR je_result"
                __SqlSelect(sql)
                VerifyTable(3, sql, TRUE, {{1, 1, 1}, {1, 1, 1}, {3, NULL, NULL}})
                sql := "SELECT o.id, r.id AS matched FROM je_empty e JOIN je_one o ON e.id=o.id " + ;
                    "RIGHT JOIN je_other r ON o.id=r.id INTO CURSOR je_result"
                __SqlSelect(sql)
                VerifyTable(2, sql, TRUE, {{NULL, 1}, {NULL, 1}})
                // Rejecting both matches in WHERE must not synthesize an unmatched row for id 1.
                sql := "SELECT o.id FROM je_one o LEFT JOIN (je_rows r JOIN je_other t ON r.id=t.id) " + ;
                    "ON o.id=r.id WHERE t.id IS NULL INTO CURSOR je_result"
                __SqlSelect(sql)
                VerifyTable(1, sql, TRUE, {{3}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CommaGroupSnapshots(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR je_a (id I)
                INSERT INTO je_a VALUES (1)
                INSERT INTO je_a VALUES (2)
                CREATE CURSOR je_b (id I)
                INSERT INTO je_b VALUES (10)
                INSERT INTO je_b VALUES (20)
                CREATE CURSOR je_c (id I)
                INSERT INTO je_c VALUES (100)
                INSERT INTO je_c VALUES (200)
                CREATE CURSOR je_d (id I)
                INSERT INTO je_d VALUES (121)
                INSERT INTO je_d VALUES (212)
                // ON reads both earlier groups at entry, while WHERE and projection see the current rows.
                VAR operand := "je_c c LEFT JOIN je_d d ON A.id + B.id + c.id = d.id"
                FOREACH VAR source IN <STRING>{operand, "(" + operand + ")"}
                    DbSelectArea("je_a")
                    DbGoTo(1)
                    DbSelectArea("je_b")
                    DbGoTo(2)
                    __SqlSelect("SELECT a.id, b.id, c.id, d.id FROM je_a a, je_b b, " + source + ;
                        " WHERE a.id = 2 AND b.id = 10 ORDER BY c.id INTO CURSOR je_result")
                    VerifyTable(2, source, TRUE, {{2, 10, 100, 121}, {2, 10, 200, NULL}})
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD JoinedTargetRetry(disabled AS LOGIC, grouped AS LOGIC) AS VOID
            WithRows(disabled, FALSE, { =>
                CREATE TABLE je_open (id I)
                INSERT INTO je_open VALUES (1)
                INSERT INTO je_open VALUES (2)
                DbCloseArea()
                CREATE CURSOR je_result (previous I)
                INSERT INTO je_result VALUES (77)
                VAR previous := RuntimeState.Workareas:CurrentWorkarea
                DbSelectArea("je_rows")
                VAR caller := RuntimeState.Workareas:CurrentWorkarea
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                VAR rightSource := IIF(grouped, "(je_open a LEFT JOIN je_empty e ON a.id = e.id)", "je_open a")
                VAR sql := "SELECT TOP 1 o.id, a.id AS matched FROM je_one o LEFT JOIN " + rightSource + ;
                    " ON SqlJoinedPair(a.id) = o.id INTO CURSOR je_result"

                PairCount := 0
                FailLastPair := TRUE
                _TALLY := 77
                TRY
                    Check.ThrowsAny<OverflowException>({ => __SqlSelect(sql) })
                FINALLY
                    FailLastPair := FALSE
                END TRY
                Check.Equal(2, PairCount)
                Check.Equal(77, (INT)_TALLY)
                Check.Same(caller, RuntimeState.Workareas:CurrentWorkarea)
                Check.Same(previous, RuntimeState.Workareas:GetRDD(previous:Area))
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                Check.False(Used("je_open"))
                DbSelectArea("je_result")
                Check.Equal(77, (INT)FieldGet(1))

                PairCount := 0
                __SqlSelect(sql)
                Check.Equal(2, PairCount)
                Check.Equal(1, (INT)_TALLY)
                Check.True(String.Equals("je_result", Alias(), StringComparison.OrdinalIgnoreCase))
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                Check.False(Used("je_open"))
                VerifyTable(1, "ON runs once per pair before TOP and target replacement", TRUE, {{1, 1}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD PhysicalJoin(disabled AS LOGIC) AS VOID
            WithRows(disabled, TRUE, { =>
                VAR prefixSql := "UPDATE o SET qty = a.id FROM je_one o JOIN je_rows a ON "
                Check.ThrowsAny<OverflowException>({ => __SqlUpdate(prefixSql + Reversed) })
                Check.ThrowsAny<OverflowException>({ => __SqlUpdate(prefixSql + Probe + " WHERE " + EqualKey) })
                DbSelectArea("je_one")
                Check.Equal(0, (INT)FieldGet(2))
                __SqlUpdate(prefixSql + Guarded)
                Check.Equal(1, (INT)_TALLY)
                Check.Equal(1, (INT)FieldGet(2))
            })
            RETURN
    END CLASS
END NAMESPACE

FUNCTION SqlJoinedPair(id AS INT) AS INT
    XSharp.EmbeddedSQL.Tests.JoinEvaluationOrderTests.PairCount++
    DbSelectArea("je_other")
    IF id == 2 .AND. XSharp.EmbeddedSQL.Tests.JoinEvaluationOrderTests.FailLastPair
        THROW OverflowException{"Last ON pair"}
    ENDIF
    RETURN id
