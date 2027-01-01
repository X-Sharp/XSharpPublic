USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlPredicateTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NullArguments(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR pred_src (id I, txt C(6) NULL, qty I NULL, dayval D NULL)
                INSERT INTO pred_src VALUES (1, "abc", 1, {^2024-01-02})
                INSERT INTO pred_src VALUES (2, .NULL., .NULL., .NULL.)
                FOREACH VAR expr IN <STRING>{ "UPPER(txt)", "LOWER(txt)", "PROPER(txt)", "ALLTRIM(txt)", ;
                    "LTRIM(txt)", "RTRIM(txt)", "LEFT(txt,2)", "RIGHT('ab',qty)", "SUBSTR('xyz',1,qty)", ;
                    "LEN(txt)", "VAL(txt)", "STR(qty)", "INT(qty)", "ABS(qty)", "FLOOR(qty)", ;
                    "ROUND(1,qty)", "MOD(5,qty)", "YEAR(dayval)", "MONTH(dayval)", "DAY(dayval)", ;
                    "DTOS(dayval)", "DTOC(dayval)", "UPPER(ALLTRIM(txt))", "UPPER(txt)+'X'" }
                    __SqlSelect(i"SELECT id FROM pred_src WHERE ISNULL({expr}) INTO CURSOR pred_out")
                    VerifyTable(1, expr, TRUE, {{2}})
                NEXT
                SELECT id, UPPER(txt), NVL(INT(qty),99), LEN(txt) FROM pred_src ORDER BY 1 INTO CURSOR pred_out
                VerifyTable(2, "Scalar values", TRUE, {{1,"ABC",1,6},{2,NULL,99,NULL}})
                SELECT id FROM pred_src GROUP BY id,txt HAVING ISNULL(UPPER(txt)) INTO CURSOR pred_out
                VerifyTable(1, "Grouped NULL", TRUE, {{2}})
                SELECT p.id, NVL(INT(s.qty),99) FROM pred_src p LEFT JOIN pred_src s ;
                    ON p.id=s.id AND LEN(s.txt)>0 ORDER BY 1 INTO CURSOR pred_out
                VerifyTable(2, "Null-extended argument", TRUE, {{1,1},{2,99}})
                SELECT id FROM pred_src WHERE id IN (SELECT id FROM pred_src WHERE ISNULL(LOWER(txt))) INTO CURSOR pred_out
                VerifyTable(1, "Nested predicate", TRUE, {{2}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NullWrites(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR pred_sink (id I, mark I, txt C(6) NULL, qty I NULL)
                INSERT INTO pred_sink VALUES (1,0,"abc",0)
                INSERT INTO pred_sink VALUES (2,0,.NULL.,.NULL.)
                INSERT INTO pred_sink VALUES (3,0,"abcd",0)
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                TRY
                    SET ANSI OFF
                    UPDATE pred_sink SET mark=1 WHERE UPPER(txt) = 'ZZZ' OR ALLTRIM(txt)==''
                    Check.Equal(0, (INT)_TALLY)
                    UPDATE pred_sink SET mark=2 WHERE INT(qty)=0
                    Check.Equal(2, (INT)_TALLY)
                    DELETE FROM pred_sink WHERE UPPER(txt) = 'ZZZ' OR LEN(txt)=0
                    Check.Equal(0, (INT)_TALLY)
                FINALLY
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                END TRY
                FOR VAR n := 1 TO 3
                    DbGoTo(n)
                    Check.False(Deleted())
                    Check.Equal(IIF(n==2,0,2), (INT)FieldGet(2))
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD LogicalOperands(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR pred_target (id I, txt C(3), dayval D, flag L NULL)
                FOR VAR n := 0 TO 1
                    FOREACH VAR expr IN <STRING>{"id","txt","dayval","1",".NULL.","IIF(id,.T.,.F.)", ;
                        "ICASE(id,.T.,.F.)","id=1 OR id","NOT id"}
                        LOCAL expected := IIF(expr == "NOT id",9u,IIF(expr:Contains("id") .AND. expr != "id",11u,1833u)) AS DWORD
                        VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT id FROM pred_target WHERE " + expr + " INTO CURSOR pred_out") })
                        Check.Equal(expected, failure:SubCode)
                        failure := Check.ThrowsAny<Error>({ => __SqlUpdate("UPDATE pred_target SET id=9 WHERE " + expr) })
                        Check.Equal(expected, failure:SubCode)
                        failure := Check.ThrowsAny<Error>({ => __SqlDelete("DELETE FROM pred_target WHERE " + expr) })
                        Check.Equal(expected, failure:SubCode)
                    NEXT
                    IF n == 0
                        INSERT INTO pred_target VALUES (1,"abc",{^2024-01-02},.NULL.)
                    ENDIF
                NEXT
                DbGoTop()
                Check.False(Deleted())
                Check.Equal(1, (INT)FieldGet(1))
                SELECT id FROM pred_target WHERE flag INTO CURSOR pred_out
                Check.Equal(0, (INT)_TALLY)
                SELECT IIF(flag,1,2), ICASE(.NULL.,3,4) FROM pred_target INTO CURSOR pred_out
                VerifyTable(1, "Unknown conditions fall through", TRUE, {{2,4}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD PredicateOperandTypes(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR pred_src (id I, txt C(5), qty I NULL, flag L, mark I)
                INSERT INTO pred_src VALUES (1,'abc',.NULL.,.T.,0)
                CREATE CURSOR pred_values (seq I, fl L)
                INSERT INTO pred_values VALUES (1,.T.)
                FOREACH VAR expr IN <STRING>{"id=.T.", "flag==1", "id<flag", "id<>'1'", "id={^2020-01-01}", ;
                    "id IN (.T.)", "id NOT IN (.F.,1)", "INLIST(id,flag)", "id BETWEEN .F. AND .T.", ;
                    "id BETWEEN '1' AND '2'", "id IN (SELECT fl FROM pred_values)", ;
                    "id=ANY (SELECT fl FROM pred_values)", "id<>ALL (SELECT fl FROM pred_values)"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(i"SELECT id FROM pred_src WHERE {expr} INTO CURSOR pred_out") })
                    Check.Equal(107u, failure:SubCode)
                NEXT
                FOREACH VAR expr IN <STRING>{"id LIKE '1%'", "txt NOT LIKE id", "id $ txt", "txt $ flag", ;
                    "qty LIKE '%'", "CAST(qty AS I) $ txt"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(i"SELECT id FROM pred_src WHERE {expr} INTO CURSOR pred_out") })
                    Check.Equal(11u, failure:SubCode)
                NEXT
                FOREACH VAR expr IN <STRING>{"txt LIKE .NULL.", ".NULL. $ txt"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(i"SELECT id FROM pred_src WHERE {expr} INTO CURSOR pred_out") })
                    Check.Equal(1833u, failure:SubCode)
                NEXT
                VAR rejected := Check.ThrowsAny<Error>({ =>
                    UPDATE pred_src SET mark=1 WHERE id=.T.
                })
                Check.Equal(107u, rejected:SubCode)
                rejected := Check.ThrowsAny<Error>({ =>
                    DELETE FROM pred_src WHERE id LIKE '1%'
                })
                Check.Equal(11u, rejected:SubCode)
                SELECT mark,DELETED() AS gone FROM pred_src WHERE id=1.0 AND flag=.T. AND ;
                    (qty=.T. OR id IN (1,.F.)) AND INLIST(id,1,'bad') INTO CURSOR pred_out
                VerifyTable(1, "Compatible pairs and short-circuiting", TRUE, {{0,FALSE}})
                SELECT id FROM pred_src WHERE id=0 AND id=flag INTO CURSOR pred_out
                Check.Equal(0, (INT)_TALLY)
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD PaddedLikeAndSubstring(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR pred_pad (id I, txt C(5) NULL, mark I)
                INSERT INTO pred_pad VALUES (1,'abc',0)
                INSERT INTO pred_pad VALUES (2,'ab',0)
                INSERT INTO pred_pad VALUES (3,'',0)
                INSERT INTO pred_pad VALUES (4,.NULL.,0)
                CREATE CURSOR pred_key (id I, txt C(5))
                INSERT INTO pred_key VALUES (1,'abc')
                INSERT INTO pred_key VALUES (2,'ab')
                INSERT INTO pred_key VALUES (3,'abcd')
                INDEX ON txt TAG bytxt
                SET ORDER TO 0
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                TRY
                    FOREACH VAR setting IN <LOGIC>{FALSE,TRUE}
                        RuntimeState.SetValue(Set.SqlAnsi, setting)
                        FOREACH VAR pattern IN <STRING>{"abc","abc ","%c","%c_","%c__","a%c","%%c"}
                            __SqlSelect(i"SELECT id FROM pred_pad WHERE txt LIKE '{pattern}' INTO CURSOR pred_out")
                            VerifyTable(1, pattern, TRUE, {{1}})
                        NEXT
                        FOREACH VAR pattern IN <STRING>{"ab_","ab__","ab___","%b_","ab%"}
                            __SqlSelect(i"SELECT id FROM pred_pad WHERE txt LIKE '{pattern}' ORDER BY id INTO CURSOR pred_out")
                            VerifyTable(2, pattern, TRUE, {{1},{2}})
                        NEXT
                        SELECT id FROM pred_pad WHERE txt LIKE 'ab____' OR txt LIKE 'abc   ' OR ;
                            txt LIKE '%c___' OR '' $ txt OR '' $ '' OR 'A' $ txt INTO CURSOR pred_out
                        Check.Equal(0, (INT)_TALLY)
                        SELECT id FROM pred_key WHERE id=1 AND 'b   b  ' LIKE '%b' AND 'b   c' NOT LIKE '%b' INTO CURSOR pred_out
                        VerifyTable(1, "Backtracking across embedded spaces", TRUE, {{1}})
                        SELECT id FROM pred_key WHERE txt LIKE 'ab%' AND txt LIKE '%c' INTO CURSOR pred_out
                        VerifyTable(1, "Indexed prefix with padded suffix", TRUE, {{1}})
                        SELECT id FROM pred_pad WHERE txt LIKE '' INTO CURSOR pred_out
                        VerifyTable(1, "Blank input", TRUE, {{3}})
                        SELECT id FROM pred_pad WHERE 'b' $ txt AND txt NOT LIKE 'abc' INTO CURSOR pred_out
                        VerifyTable(1, "Substring and NOT LIKE", TRUE, {{2}})
                    NEXT
                FINALLY
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                END TRY
                UPDATE pred_pad SET mark=1 WHERE txt NOT LIKE 'abc'
                Check.Equal(2, (INT)_TALLY)
                SELECT id, mark FROM pred_pad ORDER BY id INTO CURSOR pred_out
                VerifyTable(4, "NULL never matches NOT LIKE", TRUE, {{1,0},{2,1},{3,1},{4,0}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
