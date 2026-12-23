USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlStoredProjectionTests
        PRIVATE CONST Choice := "IIF(id=1,'a',IIF(id=2,'ac','ab'))" AS STRING

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CharacterKeys(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_data (id I)
                FOR VAR n := 1 TO 3
                    INSERT INTO sp_data VALUES (n)
                NEXT
                __SqlSelect(i"SELECT DISTINCT {Choice} AS val FROM sp_data INTO CURSOR sp_out")
                VerifyTable(1, "DISTINCT uses the projected width", TRUE, {{"a"}})
                FOREACH VAR key IN <STRING>{"val", "1"}
                    VAR sql := i"SELECT TOP 1 {Choice} AS val,id FROM sp_data ORDER BY {key} DESC"
                    __SqlSelect(sql + ",id INTO CURSOR sp_out")
                    VerifyTable(1, sql, TRUE, {{"a",1}})
                    __SqlSelect(sql + " INTO CURSOR sp_out")
                    VerifyTable(3, "All three values tie at the output width", TRUE, {{"a",1},{"a",2},{"a",3}})
                NEXT
                __SqlSelect(i"SELECT {Choice} AS val, COUNT(*) AS hits FROM sp_data GROUP BY 1 INTO CURSOR sp_out")
                VerifyTable(3, "Grouping precedes character truncation", TRUE, {{"a",1},{"a",1},{"a",1}})
                __SqlSelect(i"SELECT id FROM sp_data WHERE {Choice} == 'ac' INTO CURSOR sp_out")
                VerifyTable(1, "Predicates read the full expression", TRUE, {{2}})
                __SqlSelect(i"SELECT 'ac' IN (SELECT {Choice} FROM sp_data WHERE id=2) AS hit FROM sp_data WHERE id=1 INTO CURSOR sp_out")
                VerifyTable(1, "Membership reads the full expression", TRUE, {{TRUE}})

                CREATE CURSOR sp_codes (code C(3))
                INSERT INTO sp_codes VALUES ("AB")
                INSERT INTO sp_codes VALUES ("")
                INSERT INTO sp_codes VALUES ("")
                CREATE CURSOR sp_dest (code C(6))
                INSERT INTO sp_dest SELECT DISTINCT EVL(code,'AB missing') FROM sp_codes
                Check.Equal(1, (INT)_TALLY)
                SELECT code FROM sp_dest INTO CURSOR sp_out
                VerifyTable(1, "INSERT uses the source projection width", TRUE, {{"AB"}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UnionText(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_keys (id I)
                INSERT INTO sp_keys VALUES (3)
                CREATE CURSOR sp_data (id I, txt C(6))
                INSERT INTO sp_data VALUES (1, "A")
                INSERT INTO sp_data VALUES (2, "B")
                CREATE CURSOR sp_var (id I, txt V(6))
                INSERT INTO sp_var VALUES (1, "A")
                VAR fixedArm := "SELECT d.txt FROM sp_data d WHERE d.id=p.id"
                VAR choiceArm := "SELECT IIF(e.id=1,'A','ALONG') FROM sp_data e"
                FOREACH VAR order IN <LOGIC>{FALSE, TRUE}
                    FOREACH VAR op IN <STRING>{" UNION ", " UNION ALL "}
                        VAR arm := choiceArm + IIF(op == " UNION ", "", " WHERE e.id=2")
                        VAR source := IIF(order, fixedArm + op + arm, arm + op + fixedArm)
                        __SqlSelect("SELECT (" + source + ") AS v FROM sp_keys p INTO CURSOR sp_out")
                        VerifyTable(1, "Each UNION branch converts before deduplication and widening", TRUE, {{"A"}})
                    NEXT
                NEXT
                Check.ThrowsAny<Error>({ =>
                    __SqlSelect("SELECT (" + fixedArm + " UNION ALL " + choiceArm + ") AS v FROM sp_keys p INTO CURSOR sp_out")
                })
                Check.False(Used("sp_out"))
                UPDATE sp_keys SET id=1
                SELECT LEN((SELECT d.txt FROM sp_data d WHERE d.id=p.id UNION ALL ;
                        SELECT e.txt FROM sp_var e WHERE e.id=9)) AS varying, ;
                    LEN((SELECT ALLTRIM(d.txt) FROM sp_data d WHERE d.id=p.id UNION ;
                        SELECT CAST(e.txt AS M) FROM sp_var e WHERE e.id=9)) AS memoLen ;
                    FROM sp_keys p INTO CURSOR sp_out
                VerifyTable(1, "Merged Varchar and Memo widths", TRUE, {{1,6}})
                SELECT txt AS code, 1 AS pos FROM sp_data WHERE id=1 UNION ALL ;
                    SELECT txt, 2 FROM sp_var ORDER BY code,pos INTO CURSOR sp_out
                VerifyTable(2, "Sort by the merged Varchar before the secondary key", TRUE, {{"A",1},{"A",2}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TimestampValues(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_keys (id I, hit I)
                CREATE CURSOR sp_days (id I, dayval D NULL)
                FOR VAR n := 1 TO 4
                    INSERT INTO sp_keys VALUES (n, 0)
                NEXT
                INSERT INTO sp_days VALUES (1, SToD(""))
                INSERT INTO sp_days VALUES (2, SToD("20240229"))
                INSERT INTO sp_days VALUES (3, .NULL.)
                SELECT p.id, ISNULL((SELECT DTOT(d.dayval) FROM sp_days d WHERE d.id=p.id)) AS missing, ;
                    DTOT({^2024-02-29}) NOT IN (SELECT DTOT(d.dayval) FROM sp_days d WHERE d.id=p.id) AS outside, ;
                    DTOT({^2024-02-29}) <> ALL (SELECT CAST(d.dayval AS T NULL) FROM sp_days d WHERE d.id=p.id) AS differs ;
                    FROM sp_keys p ORDER BY 1 INTO CURSOR sp_out
                VerifyTable(4, "Blank nullable timestamps, valid values, NULL and empty sets", TRUE, ;
                    {{1,TRUE,NULL,NULL}, {2,FALSE,FALSE,FALSE}, {3,TRUE,NULL,NULL}, {4,TRUE,TRUE,TRUE}})
                SELECT ISNULL((SELECT CAST(d.dayval AS T NULL) FROM sp_days d WHERE d.id=1)) AS nullable, ;
                    ISBLANK((SELECT CAST(d.dayval AS T NOT NULL) FROM sp_days d WHERE d.id=1)) AS required, ;
                    VARTYPE((SELECT IIF(d.id=2,d.dayval,DTOT(d.dayval)) FROM sp_days d WHERE d.id=2)) AS choice, ;
                    VARTYPE((SELECT d.dayval FROM sp_days d WHERE d.id=p.id UNION ALL ;
                        SELECT DTOT(dayval) FROM sp_days WHERE id=9)) AS combined ;
                    FROM sp_keys p WHERE p.id=2 INTO CURSOR sp_out
                VerifyTable(1, "DateTime nullability and Date promotion", TRUE, {{TRUE,TRUE,"T","T"}})
                UPDATE sp_keys SET hit=1 WHERE ISNULL((SELECT DTOT(d.dayval) FROM sp_days d WHERE d.id=sp_keys.id))
                Check.Equal(3, (INT)_TALLY)
                SELECT id FROM sp_keys WHERE hit=1 ORDER BY 1 INTO CURSOR sp_out
                VerifyTable(3, "UPDATE sees the same timestamp values", TRUE, {{1},{3},{4}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NarrowNumbers(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_keys (id I, hit I)
                INSERT INTO sp_keys VALUES (1, 0)
                CREATE CURSOR sp_values (id I, amt N(7,2))
                INSERT INTO sp_values VALUES (1, 999.49)
                INSERT INTO sp_values VALUES (2, 999.99)
                SELECT (SELECT CAST(d.amt AS N(3)) FROM sp_values d WHERE d.id=p.id) AS rounded, ;
                    999.99 IN (SELECT CAST(amt AS N(3)) FROM sp_values WHERE id=2) AS rawval ;
                    FROM sp_keys p INTO CURSOR sp_out
                VerifyTable(1, "In-range scalar and raw membership", TRUE, {{999,TRUE}})
                INSERT INTO sp_keys VALUES (2, 0)
                FOREACH VAR predicate IN <STRING>{"p.id < (SELECT CAST(d.amt AS N(3)) FROM sp_values d WHERE d.id=p.id)", ;
                        "p.id IN (SELECT CAST(1000 AS N(3)) FROM sp_values)", ;
                        "p.id = ANY (SELECT CAST(-100 AS F(3)) FROM sp_values)", ;
                        "p.id < (SELECT CAST(999.99 AS N(3)) FROM sp_values WHERE id=1)"}
                    _TALLY := 77
                    Check.ThrowsAny<XSharp.RDD.RddError>({ =>
                        __SqlSelect("SELECT p.id FROM sp_keys p WHERE " + predicate + " INTO CURSOR sp_out")
                    })
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("sp_out"))
                NEXT
                Check.ThrowsAny<XSharp.RDD.RddError>({ =>
                    UPDATE sp_keys SET hit=1 WHERE id < (SELECT CAST(1000 AS N(3)) FROM sp_values WHERE id=1)
                })
                Check.Equal(77, (INT)_TALLY)
                SELECT hit FROM sp_keys INTO CURSOR sp_out
                VerifyTable(2, "Failed scalar leaves both records unchanged", TRUE, {{0},{0}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
