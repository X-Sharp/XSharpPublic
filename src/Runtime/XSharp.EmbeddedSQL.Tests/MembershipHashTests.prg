USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS MembershipHashTests
        PRIVATE CONST Fifteen := "1,2,3,4,5,6,7,8,9,10,11,12,13,14,15" AS STRING
        PRIVATE CONST Sixteen := "(" + Fifteen + ",16)" AS STRING
        PRIVATE CONST Source := "SELECT p.seq FROM mh_rows p WHERE " AS STRING

        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, optimize AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR mh_rows (seq I, id I NULL, label V(6), qty N(8,3))
                INSERT INTO mh_rows VALUES (1, 1, "AB", 1.250)
                INSERT INTO mh_rows VALUES (2, 17, "ABC", 1.255)
                INSERT INTO mh_rows VALUES (3, 16, "AB ", 1.260)
                INSERT INTO mh_rows VALUES (4, .NULL., "X", 0)
                VAR saved := RuntimeState.Optimize
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                VAR delta := RuntimeState.FloatDelta
                TRY
                    RuntimeState.Optimize := optimize
                    RuntimeState.FloatDelta := 0
                    work()
                FINALLY
                    RuntimeState.FloatDelta := delta
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, plans := 1 AS INT) AS VOID
            VAR before := SqlOptimizationCount("MembershipHashPlans")
            __SqlSelect(sql + " INTO CURSOR mh_result")
            VAR builds := SqlOptimizationCount("MembershipHashPlans") - before
            IF !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
                plans := 0
            ENDIF
            Check.True(builds == plans, i"{sql} expected {plans} membership sets, got {builds}")
            Check.Equal((INT)expected:Count, (INT)_TALLY)
            VerifyTable((DWORD)expected:Count, sql, TRUE, expected)
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD LiteralLists(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                Verify(Source + "p.id IN (" + Fifteen + ")", {{1}}, 0)
                Verify(Source + "p.id IN " + Sixteen, {{1}, {3}})
                Verify(Source + "p.id NOT IN " + Sixteen, {{2}})
                Verify(Source + "p.seq = 1 AND p.id IN " + Sixteen, {{1}}, 0)
                Verify("SELECT p.seq FROM mh_rows p GROUP BY p.seq HAVING p.seq IN " + Sixteen + " ORDER BY p.seq", ;
                    {{1}, {2}, {3}, {4}})
                VAR nullable := "(" + Fifteen + ",16,16,NULL)"
                Verify("SELECT p.id IN " + nullable + " AS Hit, p.id NOT IN " + nullable + " AS Miss FROM mh_rows p", ;
                    {{TRUE,FALSE}, {NULL,NULL}, {TRUE,FALSE}, {NULL,NULL}}, 2)
                Verify(Source + "p.id IN (" + Fifteen + ",p.id)", {{1}, {2}, {3}}, 0)
                Verify(Source + "INLIST(p.id," + Fifteen + ",16)", {{1}, {3}}, 0)

                // A match must still compare the incompatible final literal.
                VAR mixed := "p.id IN (" + Fifteen + ",'bad')"
                Verify(Source + "p.seq > 0 OR " + mixed, {{1}, {2}, {3}, {4}}, 0)
                _TALLY := 77
                Check.ThrowsAny<Error>({ => __SqlSelect(Source + mixed + " INTO CURSOR mh_result") })
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("mh_result"))
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD PreparedValues(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                CREATE CURSOR mh_keys (id I NULL)
                FOR VAR n := 1 TO 16
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                VAR innerSql := "(SELECT k.id FROM mh_keys k)"
                FOREACH VAR op IN <STRING>{" IN ", " = ANY ", " = SOME "}
                    Verify(Source + "p.id" + op + innerSql, {{1}, {3}})
                NEXT
                FOREACH VAR op IN <STRING>{" NOT IN ", " <> ALL "}
                    Verify(Source + "p.id" + op + innerSql, {{2}})
                NEXT
                Verify(Source + "p.id > ALL " + innerSql, {{2}}, 0)
                Verify(Source + "p.id NOT IN (SELECT k.id FROM mh_keys k WHERE k.id < 0)", {{1}, {2}, {3}, {4}}, 0)
                Verify(Source + "p.id <> ALL (SELECT k.id FROM mh_keys k WHERE k.id < 0)", {{1}, {2}, {3}, {4}}, 0)

                INSERT INTO mh_keys VALUES (.NULL.)
                Verify(Source + "p.id = ANY " + innerSql, {{1}, {3}})
                Verify(Source + "p.id NOT IN " + innerSql, {})
                Verify(Source + "p.id <> ALL " + innerSql, {})
                INSERT INTO mh_keys VALUES (17)
                Verify(Source + "p.id IN " + innerSql, {{1}, {2}, {3}})

                // Even when every refreshed list is large, only the first contains 1.
                INSERT INTO mh_keys VALUES (18)
                INSERT INTO mh_keys VALUES (19)
                FOREACH VAR op IN <STRING>{" IN ", " = ANY "}
                    Verify(Source + "1" + op + "(SELECT k.id FROM mh_keys k WHERE k.id >= p.seq)", {{1}}, 0)
                NEXT
                UPDATE mh_keys SET id = .NULL.
                Verify("SELECT p.id IN " + innerSql + " AS Hit FROM mh_rows p", {{NULL}, {NULL}, {NULL}, {NULL}})
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD ComparisonErrors(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                INDEX ON seq TAG byseq
                SET ORDER TO 0
                CREATE CURSOR mh_text (code C(1))
                INSERT INTO mh_text VALUES ("X")
                VAR incompatible := "p.id IN (SELECT k.code FROM mh_text k)"
                // The left operand is evaluated before the indexed condition.
                Check.ThrowsAny<Error>({ => __SqlSelect(Source + incompatible + " AND p.seq = 0 INTO CURSOR mh_result") })
                Check.False(Used("mh_result"))
                Verify(Source + "p.seq = 0 AND " + incompatible, {}, 0)
                VAR before := SqlOptimizationCount("MembershipHashPlans")
                __SqlUpdate("UPDATE mh_rows SET qty = 9 WHERE id IN " + Sixteen)
                Check.Equal(2, (INT)_TALLY)
                __SqlDelete("DELETE FROM mh_rows WHERE id NOT IN " + Sixteen)
                Check.Equal(1, (INT)_TALLY)
                Check.Equal(before, SqlOptimizationCount("MembershipHashPlans"))
                DbSelectArea("mh_rows")
                FOR VAR n := 1 TO 4
                    DbGoTo(n)
                    Check.Equal(n == 2, Deleted())
                    Check.Equal(n == 1 .OR. n == 3, (LOGIC)(FieldGet(4) == 9))
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD TypedKeys(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                CREATE CURSOR mh_values (stamp T, amount Y, active L)
                FOR VAR n := 1 TO 16
                    DbAppend()
                    FieldPut(1, DateTime{2024, 2, n})
                    FieldPut(2, n)
                    FieldPut(3, TRUE)
                NEXT
                CREATE CURSOR mh_typed (id I, daykey D, amount Y, active L)
                INSERT INTO mh_typed VALUES (1, {^2024-02-01}, 1, TRUE)
                INSERT INTO mh_typed VALUES (2, {^2024-02-16}, 16, FALSE)
                INSERT INTO mh_typed VALUES (3, {^2024-02-17}, 16.001, TRUE)
                VAR sql := "SELECT p.id FROM mh_typed p WHERE p."
                Verify(sql + "daykey IN (SELECT k.stamp FROM mh_values k)", {{1}, {2}})
                Verify(sql + "amount IN (SELECT k.amount FROM mh_values k)", {{1}, {2}})
                Verify(sql + "active NOT IN (SELECT k.active FROM mh_values k)", {{2}})
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD ComparisonSettings(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                VAR labels := Source + "p.label IN ('AB','B','C','D','E','F','G','H','I','J','K','L','M','N','O','P')"
                RuntimeState.SetValue(Set.SqlAnsi, FALSE)
                Verify(labels, {{1}, {2}, {3}}, 0)
                RuntimeState.SetValue(Set.SqlAnsi, TRUE)
                Verify(labels, {{1}, {3}})
                VAR amounts := Source + "p.qty IN (1.255,2.1,3.1,4.1,5.1,6.1,7.1,8.1,9.1,10.1,11.1,12.1,13.1,14.1,15.1,16.1)"
                Verify(amounts, {{2}})
                RuntimeState.FloatDelta := 0.01
                Verify(amounts, {{1}, {2}, {3}}, 0)
            })
            RETURN
    END CLASS
END NAMESPACE
