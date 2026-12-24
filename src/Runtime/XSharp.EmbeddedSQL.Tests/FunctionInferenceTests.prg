USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS FunctionInferenceTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NestedFields(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR fn_rows (id I, txt C(6), amount N(6,2), price Y, opt C(5) NULL)
                INSERT INTO fn_rows VALUES (1, "Ab", 1.25, $2.50, .NULL.)
                FOREACH VAR predicate IN <STRING>{"id < 0", "id = 1"}
                    SELECT LEFT(UPPER(txt), 254) AS ShortTxt, ;
                        REPLICATE('ab', 127) AS LastChar, REPLICATE('abc', 85) AS FirstMemo, ;
                        ROUND(ABS(amount), 12) AS WideNum, ROUND(price, 2) AS MoneyVal, ;
                        ICASE(id = 1, IIF(id > 0, PADR('x', 3), 'hello'), id = 2, 'word', 'longest') AS WithDef, ;
                        ICASE(id = 1, .NULL., id = 2, 'word') AS NoDef, ;
                        IIF(id = 1, .NULL., .NULL.) AS NullOnly, ;
                        LOWER(NVL(opt, 'missing')) AS Coalesced ;
                        FROM fn_rows WHERE &predicate INTO CURSOR fn_out
                    VAR schema := DbStruct()
                    VerifySchemaColumn(schema, 1, "C", 6, 0, FALSE)
                    VerifySchemaColumn(schema, 2, "C", 254, 0, FALSE)
                    VerifySchemaColumn(schema, 3, "M", 4, 0, FALSE)
                    VerifySchemaColumn(schema, 4, "N", 12, 10, FALSE)
                    VerifySchemaColumn(schema, 5, "Y", 8, 4, FALSE)
                    VerifySchemaColumn(schema, 6, "C", 3, 0, FALSE)
                    VerifySchemaColumn(schema, 7, "C", 4, 0, TRUE)
                    VerifySchemaColumn(schema, 8, "L", 1, 0, TRUE)
                    VerifySchemaColumn(schema, 9, "C", 7, 0, TRUE)
                    Check.Equal(IIF(predicate == "id = 1", 1, 0), (INT)_TALLY)
                    IF !Eof()
                        Check.Equal("AB", AllTrim((STRING)FieldGet(1)))
                        Check.Equal(254, ((STRING)FieldGet(2)):Length)
                        Check.Equal(255, ((STRING)FieldGet(3)):Length)
                        Check.Equal(1.25, Convert.ToDouble(FieldGet(4)))
                        Check.Equal("x", AllTrim((STRING)FieldGet(6)))
                        Check.True(IsNull(FieldGet(7)))
                        Check.True(IsNull(FieldGet(8)))
                        Check.Equal("missing", AllTrim((STRING)FieldGet(9)))
                    ENDIF
                    DbCloseArea()
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD FirstRecord(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR fn_size (id I, opt C(3) NULL, plain C(3) NOT NULL)
                INSERT INTO fn_size VALUES (1, "AB", "AB")
                INSERT INTO fn_size VALUES (2, .NULL., "")
                INSERT INTO fn_size VALUES (3, "", "")
                INDEX ON id TAG byid DESCENDING
                DbGoTo(3)
                FOREACH VAR predicate IN <STRING>{"id > 1", "id < 0"}
                    SELECT NVL(opt,'missing') AS bynull, EVL(opt,'missing') AS byempty, ;
                        NVL(plain,'missing') AS nonnull, NVL(.NULL.,'missing') AS byliteral, ;
                        IIF(id=1,'a','longer') AS byflag, ICASE(id=2,'a','longer') AS bycase, ;
                        ISBLANK(opt) AS blankval, VARTYPE(opt,.T.) AS declared ;
                        FROM fn_size WHERE &predicate ORDER BY id INTO CURSOR fn_out
                    VAR schema := DbStruct()
                    VerifySchemaColumn(schema, 1, "C", 3, 0, TRUE)
                    VerifySchemaColumn(schema, 2, "C", 3, 0, TRUE)
                    VerifySchemaColumn(schema, 3, "C", 3, 0, FALSE)
                    VerifySchemaColumn(schema, 4, "C", 7, 0, TRUE)
                    VerifySchemaColumn(schema, 5, "C", 1, 0, FALSE)
                    VerifySchemaColumn(schema, 6, "C", 6, 0, FALSE)
                    VerifySchemaColumn(schema, 7, "L", 1, 0, FALSE)
                    VerifySchemaColumn(schema, 8, "C", 1, 0, TRUE)
                    IF predicate == "id > 1"
                        VerifyTable(2, "Size before filtering and ordering", TRUE, ;
                            {{"mis", NULL, "", "missing", "l", "a", FALSE, "C"}, ;
                             {"", "mis", "", "missing", "l", "longer", TRUE, "C"}})
                    ELSE
                        Check.Equal(0, (INT)_TALLY)
                    ENDIF
                NEXT
                UPDATE fn_size SET opt=.NULL. WHERE id=1
                SELECT NVL(opt,'missing'), EVL(opt,'missing') FROM fn_size WHERE id=2 INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(), 1, "C", 7, 0, TRUE)
                VerifySchemaColumn(DbStruct(), 2, "C", 3, 0, TRUE)
                VerifyTable(1, "Changed first record", TRUE, {{"missing",NULL}})
                CREATE CURSOR fn_empty (id I, opt C(3) NULL)
                SELECT NVL(opt,'missing'), EVL(opt,'missing'), IIF(id=1,'x','longer') FROM fn_empty INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(), 1, "C", 3, 0, TRUE)
                VerifySchemaColumn(DbStruct(), 2, "C", 7, 0, TRUE)
                VerifySchemaColumn(DbStruct(), 3, "C", 6, 0, FALSE)
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConditionalSubqueries(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR fn_inner (id I, opt C(3) NULL)
                INSERT INTO fn_inner VALUES (1, "A")
                INSERT INTO fn_inner VALUES (2, .NULL.)
                CREATE CURSOR fn_outer (id I, label C(8))
                INSERT INTO fn_outer VALUES (2, "missing")
                INSERT INTO fn_outer VALUES (2, "mistake")
                SELECT LEN((SELECT NVL(opt,'missing') FROM fn_inner WHERE id=2)) AS singleval, ;
                    LEN((SELECT NVL(i.opt,'missing') FROM fn_inner i WHERE i.id=p.id)) AS correlated, ;
                    LEN((SELECT IIF(id=1,'a','longer') FROM fn_inner WHERE id=2)) AS shorter, ;
                    LEN((SELECT IIF(id=1,'longer','a') FROM fn_inner WHERE id=2)) AS longer ;
                    FROM fn_outer p INTO CURSOR fn_out
                VerifyTable(2, "Scalar widths cap text without padding", TRUE, {{3,3,1,1},{3,3,1,1}})
                SELECT label FROM fn_outer p WHERE label IN (SELECT NVL(i.opt,'missing') FROM fn_inner i WHERE i.id=p.id) ;
                    INTO CURSOR fn_out
                VerifyTable(1, "Membership keeps the full value", TRUE, {{"missing"}})
                SELECT ISNULL(EVL(.NULL.,'text')) AS byempty, ISNULL(NVL(.NULL.,.NULL.)) AS bynull ;
                    FROM fn_inner WHERE id=1 INTO CURSOR fn_out
                VerifyTable(1, "Untyped NULLs inside predicates", TRUE, {{TRUE,TRUE}})
                FOREACH VAR expr IN <STRING>{"EVL(.NULL.,'text')", "NVL(.NULL.,.NULL.)"}
                    VAR failure := Check.ThrowsAny<Error>({ =>
                        __SqlSelect(i"SELECT {expr} AS val FROM fn_inner WHERE .F. INTO CURSOR fn_out")
                    })
                    Check.Equal(1890u, failure:SubCode)
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DynamicArguments(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR fn_rows (id I, amount N(20,2))
                INSERT INTO fn_rows VALUES (1, 1.25)
                INSERT INTO fn_rows VALUES (2, 2.50)
                SELECT ROUND(amount, -1) AS Rounded, ROUND(amount, 12) AS HighScale, ;
                    LEFT('abc', id) AS DynSlice, UPPER(SqlDynamicThrowUdf(id)) AS NoEval ;
                    FROM fn_rows WHERE id < 0 INTO CURSOR fn_out
                VAR schema := DbStruct()
                VerifySchemaColumn(schema, 1, "N", 20, 0, FALSE)
                VerifySchemaColumn(schema, 2, "N", 20, 10, FALSE)
                VerifySchemaColumn(schema, 3, "C", 50, 0, FALSE)
                VerifySchemaColumn(schema, 4, "C", 50, 0, TRUE)
                Check.Equal(0, (INT)_TALLY)
                DbCloseArea()

                SELECT IIF(id = 1, .NULL., SqlDynamicIntUdf(id)) AS DynInt, ;
                    IIF(id = 1, .NULL., UPPER(SqlDynamicStringUdf(id))) AS DynText ;
                    FROM fn_rows ORDER BY id INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(), 1, "I", 4, 0, TRUE)
                VerifySchemaColumn(DbStruct(), 2, "C", 5, 0, TRUE)
                VerifyTable(2, "Nested dynamic branches", TRUE, {{.NULL., .NULL.}, {200, "VAL_2"}})
                Check.ThrowsAny<Error>({ =>
                    SELECT UPPER(SqlDynamicThrowUdf(id)) AS Failed FROM fn_rows INTO CURSOR fn_out
                })
                Check.False(Used("fn_out"))
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MaterializedFields(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE fn_db
                CREATE TABLE fn_src (grp I, txt C(6))
                INSERT INTO fn_src VALUES (1, "Aa")
                INSERT INTO fn_src VALUES (1, "Bb")
                INSERT INTO fn_src VALUES (2, "Cc")
                CREATE SQL VIEW fn_view AS SELECT grp, LOWER(SUBSTR(txt, 1, 3)) AS label FROM fn_src
                SELECT d.grp, MAX(LEFT(d.label, 2)) AS MaxLabel ;
                    FROM (SELECT grp, label FROM fn_view) d GROUP BY d.grp ORDER BY d.grp INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(), 2, "C", 2, 0, TRUE)
                VerifyTable(2, "View and derived fields in groups", TRUE, {{1, "bb"}, {2, "cc"}})

                SELECT UPPER(LEFT(label, 1)) AS ShortVal FROM fn_view WHERE grp = 2 ;
                    UNION ALL SELECT PADR(LOWER(LEFT(txt, 2)), 7) FROM fn_src WHERE grp = 2 INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(), 1, "C", 7, 0, FALSE)
                VerifyTable(2, "Widen function results across UNION branches", TRUE, {{"C"}, {"cc"}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ScalarWidths(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR fn_rows (id I, amount N(15,2) NULL, stamp T NULL)
                FOR VAR pass := 1 TO 2
                    IF pass == 2
                        INSERT INTO fn_rows VALUES (1,12345678901.2,DateTime{2024,1,2,23,59,58})
                        INSERT INTO fn_rows VALUES (2,-12345678901.2,DateTime{2024,1,2})
                        INSERT INTO fn_rows VALUES (3,.NULL.,.NULL.)
                    ENDIF
                    SELECT CEILING(amount) AS rounded, SIGN(amount) AS sgn, HOUR(stamp) AS hr, ;
                        MINUTE(stamp) AS mins, SEC(stamp) AS secs FROM fn_rows ORDER BY id INTO CURSOR fn_out
                    VAR schema := DbStruct()
                    FOR VAR col := 1 TO 5
                        VerifySchemaColumn(schema, col, "N", IIF(col<=2,20,3), 0, TRUE)
                    NEXT
                    IF pass == 1
                        Check.Equal(0, (INT)_TALLY)
                        DbCloseArea()
                    ELSE
                        VerifyTable(3, "Wide scalar results and typed NULL propagation", TRUE, ;
                            {{12345678902L,1,23,59,58},{-12345678901L,-1,0,0,0},{NULL,NULL,NULL,NULL,NULL}})
                    ENDIF
                NEXT
                SELECT INT(id) AS whole, MONTH(stamp) AS mo, SIGN(0) AS zero FROM fn_rows WHERE id=1 INTO CURSOR fn_out
                VAR fields := DbStruct()
                VerifySchemaColumn(fields, 1, "N", 10, 0, FALSE)
                VerifySchemaColumn(fields, 2, "N", 2, 0, TRUE)
                VerifySchemaColumn(fields, 3, "N", 20, 0, FALSE)
                VerifyTable(1, "Neighbouring functions keep their own widths", TRUE, {{1,1,0}})
                FOREACH VAR expr IN <STRING>{"CEILING('bad')","SIGN('bad')","HOUR(1)","MINUTE(1)","SEC(1)"}
                    Check.Equal(11u, Check.ThrowsAny<Error>({ =>
                        __SqlSelect(i"SELECT {expr} FROM fn_rows WHERE .F. INTO CURSOR fn_out")
                    }):SubCode)
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ScalarWidthConsumers(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR fn_rows (id I)
                INSERT INTO fn_rows VALUES (1)
                CREATE CURSOR fn_key (kid I)
                INSERT INTO fn_key VALUES (1)
                SELECT MAX(CEILING(12345678901.2)) AS total, MIN(SIGN(id)) AS sgn, ;
                    MAX(HOUR({^2024-01-02 23:59:58})) AS hr FROM fn_rows INTO CURSOR fn_out
                VAR fields := DbStruct()
                VerifySchemaColumn(fields, 1, "N", 20, 0, TRUE)
                VerifySchemaColumn(fields, 2, "N", 20, 0, TRUE)
                VerifySchemaColumn(fields, 3, "N", 3, 0, TRUE)
                VerifyTable(1, "Aggregate projection widths", TRUE, {{12345678902L,1,23}})
                SELECT d.num, d.hr FROM (SELECT CEILING(12345678901.2) AS num, ;
                    HOUR({^2024-01-02 23:59:58}) AS hr FROM fn_rows) d INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(), 1, "N", 20, 0, FALSE)
                VerifySchemaColumn(DbStruct(), 2, "N", 3, 0, FALSE)
                VerifyTable(1, "Derived column widths", TRUE, {{12345678902L,23}})
                SELECT (SELECT CEILING(12345678901.2) FROM fn_rows WHERE id=kid) AS num, ;
                    (SELECT SEC({^2024-01-02 23:59:58}) FROM fn_rows WHERE id=kid) AS secs ;
                    FROM fn_key INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(), 1, "N", 20, 0, TRUE)
                VerifySchemaColumn(DbStruct(), 2, "N", 3, 0, TRUE)
                VerifyTable(1, "Scalar subqueries preserve the result width", TRUE, {{12345678902L,58}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
