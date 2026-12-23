USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlSubqueryConversionTests
        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                TRY
                    SET DELETED OFF
                    RuntimeState.SetValue(Set.SqlAnsi, FALSE)
                    CREATE CURSOR cv_src (id I, code C(4), amt N(6,2))
                    INSERT INTO cv_src VALUES (1, "A", 1.40)
                    CREATE CURSOR cv_rows (id I, label C(4), hit I)
                    INSERT INTO cv_rows VALUES (1, "A", 0)
                    INSERT INTO cv_rows VALUES (2, "ABC", 0)
                    INSERT INTO cv_rows VALUES (3, "B", 0)
                    work()
                FINALLY
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AggregateScale(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR scalar := SqlOptimizationCount("InMemoryScalarExecutions")
                SELECT (SELECT SUM(CAST(amt AS N(6,0))) FROM cv_src) * 10 AS projected, ;
                    (SELECT SUM(CAST(amt AS N(6,0))) * 10 FROM cv_src) AS rawval, ;
                    (SELECT MIN(CAST(amt AS N(6,0))) FROM cv_src) * 10 AS lowval, ;
                    (SELECT MAX(CAST(amt AS N(6,0))) FROM cv_src) * 10 AS highval ;
                    FROM cv_rows WHERE id = 1 INTO CURSOR cv_out
                VerifyTable(1, "Only the completed aggregate takes the declared scale", TRUE, {{10,14,10,10}})
                VerifySqlOptimization("InMemoryScalarExecutions", scalar)

                INSERT INTO cv_src VALUES (1, "A", 1.40)
                INSERT INTO cv_src VALUES (2, "B", -1.50)
                VAR plans := SqlOptimizationCount("CorrelatedScalarPlans")
                SELECT p.id, (SELECT SUM(CAST(s.amt AS N(6,0))) FROM cv_src s WHERE s.id=p.id) * 10 AS total, ;
                    (SELECT MIN(CAST(s.amt AS N(6,0))) FROM cv_src s WHERE s.id=p.id) * 10 AS lowval, ;
                    (SELECT MAX(CAST(s.amt AS N(6,0))) FROM cv_src s WHERE s.id=p.id) * 10 AS highval ;
                    FROM cv_rows p ORDER BY 1 INTO CURSOR cv_out
                VerifyTable(3, "Round once after summing, including negative ties and missing groups", TRUE, ;
                    {{1,30,10,10}, {2,-20,-20,-20}, {3,NULL,NULL,NULL}})
                VerifySqlOptimization("CorrelatedScalarPlans", plans)
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WrappedText(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                SELECT (SELECT UPPER(ALLTRIM(code)) FROM cv_src) AS trimmed, ;
                    LEN((SELECT MAX(UPPER(ALLTRIM(code))) FROM cv_src)) AS agglen, ;
                    LEN((SELECT ALLTRIM(code)+'x' FROM cv_src)) AS joined FROM cv_rows WHERE id=1 INTO CURSOR cv_out
                VerifySchemaColumn(DbStruct(), 1, "V", 4, 0, TRUE)
                VerifyTable(1, "Nested expressions preserve actual text length", TRUE, {{"A",1,2}})
                SELECT LEN((SELECT '' FROM cv_src)) AS emptylen, ;
                    LEN((SELECT LTRIM(code) FROM cv_src)) AS ltrimlen, ;
                    LEN((SELECT ALLTRIM(code)+' ' FROM cv_src)) AS concatlen, ;
                    LEN((SELECT SUBSTR(code,4,3) FROM cv_src)) AS shortlen, ;
                    LEN((SELECT IIF(id=1,code,'X') FROM cv_src)) AS chosenlen ;
                    FROM cv_rows WHERE id=1 INTO CURSOR cv_out
                VerifyTable(1, "Preserve explicit spaces and empty text", TRUE, {{0,4,2,1,4}})
                SELECT id FROM cv_rows WHERE label IN (SELECT LTRIM(code) FROM cv_src) INTO CURSOR cv_out
                VerifyTable(1, "Trailing spaces are significant in a membership prefix", TRUE, {{1}})
                FOREACH VAR filter IN <STRING>{"", " WHERE s.id=p.id"}
                    VAR source := " FROM cv_src s" + filter + ")"
                    VAR sql := "SELECT LEN((SELECT UPPER(ALLTRIM(s.code))" + source + ") AS trimmed, " + ;
                        "LEN((SELECT IIF(s.id=1,'A','LONG')" + source + ") AS chosen, " + ;
                        "LEN((SELECT CAST(UPPER(ALLTRIM(s.code)) AS C(4))" + source + ") AS padded " + ;
                        "FROM cv_rows p WHERE p.id=1"
                    __SqlSelect(sql + " INTO CURSOR cv_out")
                    VerifyTable(1, sql, TRUE, {{1,1,4}})
                    FOREACH VAR op IN <STRING>{"IN", "= ANY", "= ALL"}
                        sql := "SELECT 'ABC' " + op + " (SELECT UPPER(ALLTRIM(s.code))" + source + " AS trimmed, " + ;
                            "'ABC' " + op + " (SELECT IIF(s.id=1,'A','LONG')" + source + " AS chosen, " + ;
                            "'ABC' " + op + " (SELECT UPPER(s.code)" + source + " AS padded FROM cv_rows p WHERE p.id=1"
                        __SqlSelect(sql + " INTO CURSOR cv_out")
                        VerifyTable(1, sql, TRUE, {{TRUE,TRUE,FALSE}})
                    NEXT
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ScalarUnion(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                CREATE CURSOR cv_extra (amt N(6,2))
                INSERT INTO cv_extra VALUES (1.40)
                VAR sql := "SELECT (SELECT s.id FROM cv_src s WHERE s.id=p.id UNION " + ;
                    "SELECT CAST(amt AS N(6,0)) FROM cv_extra) AS val FROM cv_rows p ORDER BY p.id"
                __SqlSelect(sql + " INTO CURSOR cv_out")
                VerifyTable(3, "Independent UNION branch projects before comparing with its correlated peer", TRUE, ;
                    {{1},{1},{1}})
                FOREACH VAR invalid IN <STRING>{sql:Replace("UNION ", "UNION ALL "), sql:Replace("N(6,0)", "N(6,1)")}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(invalid + " INTO CURSOR cv_out") })
                    Check.Contains("more than one record", failure:Message)
                    Check.False(Used("cv_out"))
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UnionStorageAndMembership(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                CREATE CURSOR cv_dbl (id I, amount B(0))
                INSERT INTO cv_dbl VALUES (1, 1.40)
                CREATE CURSOR cv_num (amount N(6,0))
                SELECT (SELECT d.amount FROM cv_dbl d WHERE d.id=p.id UNION ALL SELECT amount FROM cv_num)*10 AS val, ;
                    p.id IN (SELECT d.amount FROM cv_dbl d WHERE d.id=p.id UNION SELECT amount FROM cv_num) AS corr, ;
                    p.id IN (SELECT amount FROM cv_num WHERE amount=p.id UNION SELECT amount FROM cv_dbl) AS independent ;
                    FROM cv_rows p WHERE p.id=1 INTO CURSOR cv_out
                VerifyTable(1, "Mixed Double and Numeric arms use the merged scale", TRUE, {{10,TRUE,TRUE}})
                SELECT CAST(1.40 AS B(0)) AS val, 1 AS pos FROM cv_dbl UNION ALL ;
                    SELECT CAST(1 AS N(6,0)), 2 FROM cv_dbl ORDER BY val,pos INTO CURSOR cv_out
                VerifyTable(2, "Merged scale precedes ordering", TRUE, {{1,1},{1,2}})
                SELECT id IN (SELECT CAST(1.40 AS N(6,0)) FROM cv_src) AS fixedval, ;
                    id IN (SELECT CAST(1.40+0 AS N(6,0)) FROM cv_src) AS fixedexpr, ;
                    id IN (SELECT CAST(amt AS N(6,0)) FROM cv_src) AS fieldval, ;
                    id IN (SELECT MAX(CAST(amt AS N(6,0))) FROM cv_src) AS aggval ;
                    FROM cv_rows WHERE id=1 INTO CURSOR cv_out
                VerifyTable(1, "Only row-dependent membership keeps raw numeric precision", TRUE, {{TRUE,TRUE,FALSE,TRUE}})
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD WriteValues(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                UPDATE cv_rows SET hit=1 WHERE id=(SELECT MAX(CAST(amt AS N(6,0))) FROM cv_src)
                Check.Equal(1, (INT)_TALLY)
                UPDATE cv_rows SET hit=(SELECT SUM(CAST(amt AS N(6,0))) FROM cv_src)*10 WHERE hit=1
                Check.Equal(1, (INT)_TALLY)
                SELECT id, hit FROM cv_rows ORDER BY id INTO CURSOR cv_out
                VerifyTable(3, "Numeric scalar predicates and assignments", TRUE, {{1,10},{2,0},{3,0}})
                UPDATE cv_rows SET hit=hit+1 WHERE label IN (SELECT UPPER(ALLTRIM(code)) FROM cv_src)
                Check.Equal(2, (INT)_TALLY)
                DELETE FROM cv_rows WHERE label NOT IN (SELECT UPPER(ALLTRIM(code)) FROM cv_src)
                Check.Equal(1, (INT)_TALLY)
                DbSelectArea("cv_rows")
                FOR VAR row := 1 TO 3
                    DbGoTo(row)
                    Check.Equal(row == 3, Deleted())
                    Check.Equal(IIF(row == 1, 11, IIF(row == 2, 1, 0)), (INT)FieldGet(3))
                NEXT
            })
            RETURN
    END CLASS
END NAMESPACE
