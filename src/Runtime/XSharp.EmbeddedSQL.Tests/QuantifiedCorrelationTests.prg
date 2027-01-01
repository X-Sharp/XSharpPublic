USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS QuantifiedCorrelationTests
        PRIVATE CONST Source := " FROM qc_keys p" AS STRING
        PRIVATE CONST SelectKeys := "SELECT p.Seq" + Source + " WHERE " AS STRING
        PRIVATE CONST Choices := " (SELECT c.Item FROM qc_values c WHERE c.KeyId = p.KeyId)" AS STRING

        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, optimize AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR qc_keys (Seq I, KeyId I NULL, Item I NULL)
                INSERT INTO qc_keys VALUES (1, 1, 1)
                INSERT INTO qc_keys VALUES (2, 1, 3)
                INSERT INTO qc_keys VALUES (3, 2, 1)
                INSERT INTO qc_keys VALUES (4, 3, .NULL.)
                INSERT INTO qc_keys VALUES (5, .NULL., 1)
                INSERT INTO qc_keys VALUES (6, 4, .NULL.)
                INSERT INTO qc_keys VALUES (7, 4, 1)
                CREATE CURSOR qc_values (KeyId I NULL, Item I NULL)
                INSERT INTO qc_values VALUES (1, .NULL.)
                INSERT INTO qc_values VALUES (1, 1)
                INSERT INTO qc_values VALUES (1, 1)
                INSERT INTO qc_values VALUES (1, 2)
                INSERT INTO qc_values VALUES (2, .NULL.)
                INSERT INTO qc_values VALUES (.NULL., 1)
                INSERT INTO qc_values VALUES (4, 1)
                VAR saved := RuntimeState.Optimize
                TRY
                    SET DELETED OFF
                    RuntimeState.Optimize := optimize
                    work()
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, plans := 1 AS INT, extrema := 0 AS INT) AS VOID
            VAR before := SqlOptimizationCount("CorrelatedQuantifiedPlans")
            VAR summaries := SqlOptimizationCount("QuantifiedExtrema")
            __SqlSelect(sql + " INTO CURSOR qc_result")
            IF !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
                plans := 0
                extrema := 0
            ENDIF
            Check.True(SqlOptimizationCount("CorrelatedQuantifiedPlans") - before == plans, sql)
            Check.True(SqlOptimizationCount("QuantifiedExtrema") - summaries == extrema, sql)
            Check.Equal((INT)expected:Count, (INT)_TALLY)
            VerifyTable((DWORD)expected:Count, sql, TRUE, expected)
            RETURN

        PRIVATE STATIC METHOD Compare(op AS STRING, low AS ARRAY, high AS ARRAY, same AS ARRAY, extrema := 0 AS INT) AS VOID
            VAR lhs := "p.Item " + op
            // NULL-only, missing, NULL key, and NULL probe against a nonempty set.
            Verify("SELECT " + lhs + " ANY" + Choices + " AS Hit, " + lhs + " SOME" + Choices + " AS SomeHit, " + ;
                lhs + " ALL" + Choices + " AS AllHit" + Source, {low, high, {NULL,NULL,NULL}, ;
                    {FALSE,FALSE,TRUE}, {FALSE,FALSE,TRUE}, {NULL,NULL,NULL}, same}, 3, extrema)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD OrderedCorrelationKeys(disabled AS LOGIC) AS VOID
            WithRows(disabled, TRUE, { =>
                VAR keys := " FROM qc_values c WHERE (c.Item=p.Item AND p.KeyId=c.KeyId)"
                VAR rows := keys + " AND c.Item>0"
                VAR sql := "SELECT p.Seq, (SELECT COUNT(*)" + keys + ") AS n, " + ;
                    "(SELECT COUNT(*) FROM qc_values c WHERE p.KeyId=c.Item AND c.KeyId=p.Item) AS swapped" + ;
                    Source + " ORDER BY p.Seq INTO CURSOR qc_counts"
                __SqlSelect(sql)
                VerifyTable(7, sql, TRUE, {{1,2,2},{2,0,0},{3,0,1},{4,0,0},{5,0,0},{6,0,0},{7,1,0}})
                FOREACH VAR predicate IN <STRING>{"EXISTS (SELECT c.Item" + rows + ")", ;
                    "p.Item IN (SELECT c.Item" + rows + ")", "0 < (SELECT COUNT(*)" + rows + ")"}
                    sql := SelectKeys + predicate + " ORDER BY p.Seq INTO CURSOR qc_result"
                    __SqlSelect(sql)
                    VerifyTable(2, sql, TRUE, {{1},{7}})
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MixedRefreshCapabilities(disabled AS LOGIC) AS VOID
            WithRows(disabled, TRUE, { =>
                __SqlSelect(SelectKeys + "p.Item IN" + Choices + " OR p.Item > ALL" + Choices + ;
                    " ORDER BY p.Seq INTO CURSOR qc_mix")
                VerifyTable(4, "Membership and quantified empty sets", TRUE, {{1},{4},{5},{7}})
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD TruthTables(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                FOREACH VAR op IN <STRING>{"=", "=="}
                    Compare(op, {TRUE,TRUE,FALSE}, {NULL,NULL,FALSE}, {TRUE,TRUE,TRUE})
                NEXT
                FOREACH VAR op IN <STRING>{"<>", "!=", "#"}
                    Compare(op, {TRUE,TRUE,FALSE}, {TRUE,TRUE,NULL}, {FALSE,FALSE,FALSE})
                NEXT
                Compare("<", {TRUE,TRUE,FALSE}, {NULL,NULL,FALSE}, {FALSE,FALSE,FALSE}, 3)
                Compare("<=", {TRUE,TRUE,NULL}, {NULL,NULL,FALSE}, {TRUE,TRUE,TRUE}, 3)
                Compare(">", {NULL,NULL,FALSE}, {TRUE,TRUE,NULL}, {FALSE,FALSE,FALSE}, 3)
                Compare(">=", {TRUE,TRUE,FALSE}, {TRUE,TRUE,NULL}, {TRUE,TRUE,TRUE}, 3)
                Verify(SelectKeys + "p.Item < SOME (SELECT c.Item FROM qc_values c WHERE p.KeyId = c.KeyId AND c.Item = 2)", {{1}}, 1, 1)
                // Key 1 now has only 1 and NULL. Key 4 has duplicate ones without NULL.
                UPDATE qc_values SET Item = 1 WHERE KeyId = 1 AND Item = 2
                INSERT INTO qc_values VALUES (4, 1)
                Compare("=", {TRUE,TRUE,NULL}, {NULL,NULL,FALSE}, {TRUE,TRUE,TRUE})
                FOREACH VAR op IN <STRING>{"<>", "#"}
                    Compare(op, {NULL,NULL,FALSE}, {TRUE,TRUE,NULL}, {FALSE,FALSE,FALSE})
                NEXT
                Compare(">=", {TRUE,TRUE,NULL}, {TRUE,TRUE,NULL}, {TRUE,TRUE,TRUE}, 3)
                VAR sql := SelectKeys + "NOT (p.Item = ANY" + Choices + ")"
                Verify(sql, {{4}, {5}})
                INSERT INTO qc_values VALUES (3, 3)
                Verify(sql, {{5}})
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD EqualityKeys(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                VAR values := " (SELECT c.Item FROM qc_values c WHERE "
                Verify("SELECT p.Item = ANY" + values + "(c.KeyId) = p.KeyId) AS Hit, p.Item >= ALL" + ;
                    values + "((p.KeyId)) == c.KeyId) AS High" + Source, ;
                    {{TRUE,FALSE}, {NULL,NULL}, {NULL,NULL}, {FALSE,TRUE}, {FALSE,TRUE}, {NULL,NULL}, {TRUE,TRUE}}, 2, 1)
                // A composite correlation is ineligible for a single-key probe.
                Verify(SelectKeys + "p.Item = SOME" + values + "(c.KeyId) == p.KeyId AND c.Item = p.Item)", {{1}, {7}}, 0)
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD PreparedInequalities(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                CREATE CURSOR qc_static (Item I NULL, Code C(1))
                FOR VAR n := 1 TO 15
                    INSERT INTO qc_static VALUES (2, "X")
                NEXT
                VAR items := " (SELECT c.Item FROM qc_static c)"
                VAR less := "p.KeyId < ALL" + items
                Verify(SelectKeys + less, {{1}, {2}}, 0)
                INSERT INTO qc_static VALUES (2, "X")
                Verify(SelectKeys + "p.Seq = 1 AND " + less, {{1}}, 0)
                Verify(SelectKeys + "p.KeyId = 1 AND p.KeyId < SOME" + items, {{1}, {2}}, 0)
                Verify(SelectKeys + less, {{1}, {2}}, 0, 1)
                Verify(SelectKeys + "'A' < ALL (SELECT c.Code FROM qc_static c)", {{1},{2},{3},{4},{5},{6},{7}}, 0)

                // Both extremes and the NULL occur after the repeated prefix.
                INSERT INTO qc_static VALUES (1, "X")
                INSERT INTO qc_static VALUES (4, "X")
                INSERT INTO qc_static VALUES (.NULL., "X")
                Verify("SELECT p.KeyId < ANY" + items + " AS LtAny, p.KeyId > SOME" + items + ;
                    " AS GtSome, p.KeyId <= ALL" + items + " AS LeAll, p.KeyId >= ALL" + items + " AS GeAll" + Source, ;
                    {{TRUE,NULL,NULL,FALSE}, {TRUE,NULL,NULL,FALSE}, {TRUE,TRUE,FALSE,FALSE}, {TRUE,TRUE,FALSE,FALSE}, ;
                     {NULL,NULL,NULL,NULL}, {NULL,TRUE,FALSE,NULL}, {NULL,TRUE,FALSE,NULL}}, 0, 4)
                Verify(SelectKeys + "p.KeyId > ALL (SELECT c.Item FROM qc_static c WHERE c.Item = 0)", ;
                    {{1},{2},{3},{4},{5},{6},{7}}, 0)
                UPDATE qc_static SET Item = .NULL.
                Verify("SELECT p.KeyId >= ALL" + items + " AS Hit" + Source, ;
                    {{NULL},{NULL},{NULL},{NULL},{NULL},{NULL},{NULL}}, 0, 1)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD Fallbacks(disabled AS LOGIC) AS VOID
            WithRows(disabled, TRUE, { =>
                Verify(SelectKeys + "p.Item = ANY (SELECT c.Item FROM qc_values c WHERE c.KeyId > p.KeyId)", {{1}, {3}}, 0)
                Verify(SelectKeys + "p.Item >= ALL (SELECT c.Item FROM qc_keys c WHERE c.KeyId = p.KeyId)", {{2}, {3}, {5}}, 0)
                Verify(SelectKeys + "p.Item = ANY" + Choices + " AND SqlVolatileProbe(p.Seq) = 1", {{1}}, 0)
                Verify(SelectKeys + "p.Item = ANY (SELECT c.Item + 0 FROM qc_values c WHERE c.KeyId = p.KeyId)", {{1}, {7}}, 0)
                SET DELETED ON
                Verify(SelectKeys + "p.Item = SOME" + Choices, {{1}, {7}}, 0)
                SET DELETED OFF

                CREATE CURSOR qc_text (KeyId I, Code C(1))
                INSERT INTO qc_text VALUES (1, "X")
                CREATE CURSOR qc_labels (KeyId I, Code C(1))
                INSERT INTO qc_labels VALUES (1, "X")
                INSERT INTO qc_labels VALUES (1, "A")
                VAR names := "SELECT p.Code FROM qc_labels p WHERE p.Code "
                VAR codes := " ANY (SELECT c.Code FROM qc_text c WHERE c.KeyId = p.KeyId)"
                Verify(names + "=" + codes, {{"X"}})
                Verify(names + "<" + codes, {{"A"}}, 0)

                VAR bad := "p.Item < ANY (SELECT c.Code FROM qc_text c WHERE c.KeyId = p.KeyId)"
                Verify(SelectKeys + "p.Seq = 0 AND " + bad, {}, 0)
                _TALLY := 77
                Check.ThrowsAny<Error>({ => __SqlSelect(SelectKeys + bad + " AND p.Seq = 0 INTO CURSOR qc_result") })
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("qc_result"))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IndexedValues(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CREATE CURSOR qc_keys (Seq I, KeyId I, Qty N(8,3), DayKey D)
                INSERT INTO qc_keys VALUES (1, 2, 1.999, {^2024-01-01})
                INSERT INTO qc_keys VALUES (2, 7, 7.001, {^2024-01-08})
                INSERT INTO qc_keys VALUES (3, 2000, 0, {^2024-01-01})
                VAR byKey := " FROM broad_rows r WHERE r.Twin = p.KeyId)"
                VAR sql := SelectKeys + "p.Qty < ANY (SELECT r.Qty" + byKey
                VAR before := SqlOptimizationCount("CorrelationIndexPlans")
                Verify(sql, {{1}}, 1, 1)
                Verify(SelectKeys + "p.DayKey <= ALL (SELECT r.DayKey" + byKey, {{1}, {3}}, 1, 1)
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("CorrelationIndexPlans") - before)
                VAR amounts := SelectKeys + "p.Qty < ALL (SELECT r.Qty FROM broad_rows r)"
                Verify(amounts, {{3}}, 0, 1)
                Verify(SelectKeys + "p.DayKey <= ALL (SELECT r.DayKey FROM broad_rows r)", {{1}, {3}}, 0, 1)
                RuntimeState.FloatDelta := 0.0001
                Verify(sql, {{1}}, 0)
                Verify(amounts, {{3}}, 0)
            }, 1024)
            RETURN
    END CLASS
END NAMESPACE
