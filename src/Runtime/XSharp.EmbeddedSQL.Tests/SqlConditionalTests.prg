USING System
USING System.Collections.Generic
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlConditionalTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD FallbackEvaluation(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR cond_args (id I, saved I)
                INSERT INTO cond_args VALUES (1, 0)
                INSERT INTO cond_args VALUES (2, 0)
                VAR calls := List<INT>{}
                DifferentialTests.Calls := calls
                TRY
                    SELECT NVL(SqlParityProbe(id), SqlParityProbe(id + 10)) AS kept, ;
                        EVL(SqlParityProbe(id - 1), SqlParityProbe(id + 20)) AS chosen ;
                        FROM cond_args INTO CURSOR cond_out
                    VerifyTable(2, "Fallback values", TRUE, {{1,21}, {2,1}})
                    Check.Equal("1,1,11,0,0,21," + "1,11,0,21,2,12,1,22", String.Join(",", calls))

                    FOREACH VAR functionName IN <STRING>{"NVL", "EVL"}
                        calls:Clear()
                        _TALLY := 77
                        VAR failure := Check.ThrowsAny<Error>({ =>
                            __SqlUpdate(i"UPDATE cond_args SET saved = {functionName}(SqlParityProbe(id), SqlTopSortProbe(id + 4))")
                        })
                        Check.Contains("Sort error on row 5", failure:Message)
                        Check.Equal(1, Check.Single(calls))
                        Check.Equal(77, (INT)_TALLY)
                    NEXT
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY

                SELECT saved, IIF(id = 1, id, NVL(id, SqlTopSortProbe(id + 4))) AS firstval, ;
                    ICASE(id = 1, id, SqlTopSortProbe(id + 4) = 6, EVL(0, id + 10), 0) AS secondval ;
                    FROM cond_args INTO CURSOR cond_out
                VerifyTable(2, "Skipped branches and unchanged rows after failed writes", TRUE, {{0,1,1}, {0,2,12}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BlankAndDeclaredTypes(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR cond_vals (id I, qty I NULL, cost Y NULL, dayval D NULL, stamp T NULL, ;
                    label V(4) NULL, flag L NULL)
                VAR moment := System.DateTime{2024, 2, 29, 12, 34, 56}
                INSERT INTO cond_vals VALUES (1, 2, 1.25, SToD("20240229"), moment, "A", .T.)
                INSERT INTO cond_vals VALUES (2, 0, 0, SToD(""), System.DateTime.MinValue, "  ", .F.)
                INSERT INTO cond_vals VALUES (3, .NULL., .NULL., .NULL., .NULL., .NULL., .NULL.)
                SELECT id, ISBLANK(qty), ISBLANK(flag), ISBLANK(dayval), ISBLANK(DTOT(dayval)), ISBLANK(label) ;
                    FROM cond_vals ORDER BY id INTO CURSOR cond_out
                VerifyTable(3, "Blank values by field type", TRUE, {{1,FALSE,FALSE,FALSE,FALSE,FALSE}, ;
                    {2,FALSE,FALSE,TRUE,TRUE,TRUE}, {3,FALSE,FALSE,FALSE,FALSE,FALSE}})

                SELECT v.id, VARTYPE(v.qty), VARTYPE(v.cost, .F.), VARTYPE((v.qty), .T.), VARTYPE(v.cost, .T.), ;
                    VARTYPE(v.dayval, .T.), VARTYPE(v.stamp, .T.), VARTYPE(v.flag, .T.) ;
                    FROM cond_vals v WHERE v.id IN (1, 3) ORDER BY v.id INTO CURSOR cond_out
                VerifyTable(2, "Typed NULL retains the declared field type on request", TRUE, ;
                    {{1,"N","Y","N","Y","D","T","L"}, {3,"X","X","N","Y","D","T","L"}})
                __SqlSelect("SELECT ISBLANK({}), ISBLANK({/:}), VARTYPE(({})), VARTYPE({/:}), " + ;
                    "VARTYPE({^2024-02-29}), ISBLANK({^2024-02-29}), VARTYPE({^2024-02-29 12:34:56}) " + ;
                    "FROM cond_vals WHERE id=1 INTO CURSOR cond_out")
                VerifyTable(1, "SQL date and timestamp literals", TRUE, {{TRUE,TRUE,"D","T","D",FALSE,"T"}})
                VAR failure := Check.ThrowsAny<Error>({ =>
                    UPDATE cond_vals SET qty = 99 WHERE VARTYPE(qty, 1) = 'N'
                })
                Check.Equal(11u, failure:SubCode)

                CREATE CURSOR cond_dest (id I, bynull I, byempty I NULL)
                INSERT INTO cond_dest SELECT id, NVL(qty, 7), EVL(qty, 8) FROM cond_vals ORDER BY id
                Check.Equal(3, (INT)_TALLY)
                DbSelectArea("cond_dest")
                VerifyTable(3, "INSERT distinguishes zero from NULL", TRUE, {{1,2,2}, {2,0,8}, {3,7,NULL}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InvalidArityOnEmptySource(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR cond_empty (id I)
                FOREACH VAR expr IN <STRING>{"NVL(id)", "NVL(id, 1, 2)", "EVL(id)", "EVL(id, 1, 2)", ;
                        "IIF(.T., id)", "IIF(.T., id, 1, 2)", "ICASE(.T.)", "ISBLANK()", "ISBLANK(id, 1)", ;
                        "VARTYPE()", "VARTYPE(id, .T., .F.)"}
                    Check.ThrowsAny<ArgumentException>({ =>
                        __SqlSelect(i"SELECT id FROM cond_empty WHERE ISNULL({expr}) INTO CURSOR cond_bad")
                    })
                    Check.False(Used("cond_bad"))
                NEXT
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
