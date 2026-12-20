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

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, plans := 1 AS INT) AS VOID
            VAR before := SqlOptimizationCount("CorrelatedQuantifiedPlans")
            __SqlSelect(sql + " INTO CURSOR qc_result")
            IF !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
                plans := 0
            ENDIF
            Check.True(SqlOptimizationCount("CorrelatedQuantifiedPlans") - before == plans, sql)
            Check.Equal((INT)expected:Count, (INT)_TALLY)
            VerifyTable((DWORD)expected:Count, sql, TRUE, expected)
            RETURN

        PRIVATE STATIC METHOD Compare(op AS STRING, low AS ARRAY, high AS ARRAY, same AS ARRAY) AS VOID
            VAR lhs := "p.Item " + op
            // NULL-only, missing, NULL key, and NULL probe against a nonempty set.
            Verify("SELECT " + lhs + " ANY" + Choices + " AS Hit, " + lhs + " SOME" + Choices + " AS SomeHit, " + ;
                lhs + " ALL" + Choices + " AS AllHit" + Source, {low, high, {NULL,NULL,NULL}, ;
                    {FALSE,FALSE,TRUE}, {FALSE,FALSE,TRUE}, {NULL,NULL,NULL}, same}, 3)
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
                Compare("<", {TRUE,TRUE,FALSE}, {NULL,NULL,FALSE}, {FALSE,FALSE,FALSE})
                Compare("<=", {TRUE,TRUE,NULL}, {NULL,NULL,FALSE}, {TRUE,TRUE,TRUE})
                Compare(">", {NULL,NULL,FALSE}, {TRUE,TRUE,NULL}, {FALSE,FALSE,FALSE})
                Compare(">=", {TRUE,TRUE,FALSE}, {TRUE,TRUE,NULL}, {TRUE,TRUE,TRUE})
                Verify(SelectKeys + "p.Item < SOME (SELECT c.Item FROM qc_values c WHERE p.KeyId = c.KeyId AND c.Item = 2)", {{1}})
                VAR sql := SelectKeys + "NOT (p.Item = ANY" + Choices + ")"
                Verify(sql, {{4}, {5}})
                INSERT INTO qc_values VALUES (3, 3)
                Verify(sql, {{5}})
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
                Verify(sql, {{1}})
                Verify(SelectKeys + "p.DayKey <= ALL (SELECT r.DayKey" + byKey, {{1}, {3}})
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("CorrelationIndexPlans") - before)
                RuntimeState.FloatDelta := 0.0001
                Verify(sql, {{1}}, 0)
            }, 1024)
            RETURN
    END CLASS
END NAMESPACE
