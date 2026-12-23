USING System
USING System.Collections.Generic
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlExpressionParityTests
        PRIVATE CONST Guarded := "IIF(a.id = 1, 0, 1 / (a.id - 1))" AS STRING

        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR xp_key (wanted I)
                INSERT INTO xp_key VALUES (1)
                CREATE CURSOR xp_rows (id I, qty I NULL, stamp I)
                INSERT INTO xp_rows VALUES (1, .NULL., 0)
                INSERT INTO xp_rows VALUES (2, 2, 0)
                work()
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConditionalClauses(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                FOREACH VAR sql IN <STRING>{ ;
                    "SELECT a.id FROM xp_rows a WHERE " + Guarded + " = 1", ;
                    "SELECT a.id FROM xp_rows a HAVING " + Guarded + " = 1", ;
                    "SELECT a.id FROM xp_rows a GROUP BY a.id HAVING " + Guarded + " = 1", ;
                    "SELECT a.id FROM xp_rows a JOIN xp_key k ON " + Guarded + " = k.wanted"}
                    __SqlSelect(sql + " INTO CURSOR xp_out")
                    VerifyTable(1, sql, TRUE, {{2}})
                NEXT
                __SqlSelect("SELECT " + Guarded + " AS bucket, COUNT(*) AS hits FROM xp_rows a GROUP BY " + ;
                    Guarded + " ORDER BY 1 INTO CURSOR xp_out")
                VerifyTable(2, "Conditional group keys", TRUE, {{0,1}, {1,1}})
                SELECT id, IIF(qty = 2, CAST(qty AS I NOT NULL), 8) AS fallback, ;
                    ICASE(id = 1, 7, id = 2, IIF(qty = 2, 9, 1 / (id - 2)), 1 / (id - 1)) AS nested, ;
                    ICASE(id < 0, CAST(qty AS I NOT NULL)) AS unmatched ;
                    FROM xp_rows ORDER BY id INTO CURSOR xp_out
                VerifyTable(2, "NULL condition, nested values and missing default", TRUE, {{1,8,7,NULL}, {2,2,9,NULL}})
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConditionalEffects(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                DifferentialTests.Calls := List<INT>{}
                TRY
                    SELECT IIF(SqlParityProbe(id) = 1, SqlParityProbe(10), SqlParityProbe(20)) AS chosen, ;
                        ICASE(SqlParityProbe(id + 30) = 31, SqlParityProbe(40), ;
                        SqlParityProbe(id + 50) = 52, SqlParityProbe(60), SqlParityProbe(70)) AS picked ;
                        FROM xp_rows INTO CURSOR xp_out
                    VerifyTable(2, "Only reached conditions and values run", TRUE, {{10,40}, {20,60}})
                    Check.Equal("1,10,31,40,2,20,32,52,60", String.Join(",", DifferentialTests.Calls))
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY
                FOREACH VAR expr IN <STRING>{"IIF(id = 1, CAST(qty AS I NOT NULL), 0)", ;
                        "ICASE(id = 2, 0, CAST(qty AS I NOT NULL))"}
                    VAR failure := Check.ThrowsAny<Error>({ =>
                        __SqlSelect("SELECT " + expr + " AS chosen FROM xp_rows INTO CURSOR xp_out")
                    })
                    Check.Equal(2159u, failure:SubCode)
                    Check.False(Used("xp_out"))
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConditionalSubqueries(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR scalar := SqlOptimizationCount("InMemoryScalarExecutions")
                VAR existsPlans := SqlOptimizationCount("InMemoryExistsExecutions")
                VAR lists := SqlOptimizationCount("InMemoryValueListExecutions")
                FOREACH VAR test IN <STRING>{"EXISTS", "k.wanted IN", "k.wanted ="}
                    VAR sql := "SELECT k.wanted FROM xp_key k WHERE " + test + ;
                        " (SELECT a.id - 1 FROM xp_rows a WHERE " + Guarded + " = 1)"
                    __SqlSelect(sql + " INTO CURSOR xp_out")
                    VerifyTable(1, sql, TRUE, {{1}})
                NEXT
                VerifySqlOptimization("InMemoryScalarExecutions", scalar)
                VerifySqlOptimization("InMemoryExistsExecutions", existsPlans)
                VerifySqlOptimization("InMemoryValueListExecutions", lists)
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConditionalWrites(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                UPDATE xp_rows SET stamp = IIF(id = 1, 8, 1 / (id - 1)) ;
                    WHERE IIF(id = 1, .T., 1 / (id - 1) = 1)
                Check.Equal(2, (INT)_TALLY)
                VAR failure := Check.ThrowsAny<Error>({ =>
                    UPDATE xp_rows SET stamp = IIF(id = 1, CAST(qty AS I NOT NULL), 0)
                })
                Check.Equal(2159u, failure:SubCode)
                SELECT id, stamp FROM xp_rows ORDER BY id INTO CURSOR xp_out
                VerifyTable(2, "Failed assignment leaves both rows intact", TRUE, {{1,8}, {2,1}})
                DELETE FROM xp_rows WHERE IIF(id = 1, .F., 1 / (id - 1) = 1)
                Check.Equal(1, (INT)_TALLY)
                DbSelectArea("xp_rows")
                DbGoTo(1)
                Check.False(Deleted())
                DbGoTo(2)
                Check.True(Deleted())
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AssignmentOperators(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR xp_text (id I, label V(12) NULL, pat V(6) NULL, lhs L NULL, rhs L NULL, ;
                    listed L NULL, matched L NULL, ranged L, combined L NULL)
                INSERT INTO xp_text (id,label,pat) VALUES (1, "50% off", "50%")
                INSERT INTO xp_text (id,label,pat) VALUES (2, "50", "5_%")
                INSERT INTO xp_text (id,label,pat) VALUES (3, .NULL., "%")
                INSERT INTO xp_text (id,label,pat) VALUES (4, "other", .NULL.)
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                VAR exact := RuntimeState.GetValue<LOGIC>(Set.Exact)
                TRY
                    FOREACH VAR enabled IN <LOGIC>{FALSE, TRUE}
                        RuntimeState.SetValue(Set.SqlAnsi, enabled)
                        RuntimeState.SetValue(Set.Exact, !enabled)
                        UPDATE xp_text SET lhs = ('50' = label), rhs = (label = '50'), listed = label IN ('50', 'x'), ;
                            matched = label LIKE pat, ranged = id BETWEEN 2 AND 3, ;
                            combined = NOT (label LIKE '50%') AND id = 4 OR id = 2
                        Check.Equal(4, (INT)_TALLY)
                        SELECT lhs, rhs, listed, matched, ranged, combined FROM xp_text ORDER BY id INTO CURSOR xp_out
                        VerifyTable(4, "SET uses SQL comparisons in both operand orders", TRUE, ;
                            {{!enabled,!enabled,!enabled,TRUE,FALSE,FALSE}, {TRUE,TRUE,TRUE,TRUE,TRUE,TRUE}, ;
                             {NULL,NULL,NULL,NULL,TRUE,FALSE}, {FALSE,FALSE,FALSE,NULL,FALSE,TRUE}})
                    NEXT
                FINALLY
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                    RuntimeState.SetValue(Set.Exact, exact)
                END TRY
                SELECT id, label LIKE pat AS hit, label NOT LIKE pat AS miss FROM xp_text ORDER BY id INTO CURSOR xp_out
                VerifyTable(4, "Dynamic patterns and NULL operands", TRUE, ;
                    {{1,TRUE,FALSE}, {2,TRUE,FALSE}, {3,NULL,NULL}, {4,NULL,NULL}})
                SELECT id FROM xp_text WHERE label LIKE '50%' ORDER BY id INTO CURSOR xp_out
                VerifyTable(2, "Percent in data", TRUE, {{1}, {2}})
                DELETE FROM xp_text WHERE label NOT LIKE '50%'
                Check.Equal(1, (INT)_TALLY)
                DbSelectArea("xp_text")
                DbGoTo(4)
                Check.True(Deleted())
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
