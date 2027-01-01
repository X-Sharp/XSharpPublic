USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlStoredProjectionTests
        PRIVATE CONST Choice := "IIF(id=1,'a',IIF(id=2,'ac','ab'))" AS STRING

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MixedUnionBoundaries(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ub_src (id I, txt C(3))
                INSERT INTO ub_src VALUES (2, "ab")
                INSERT INTO ub_src VALUES (1, "a")
                VAR first := "SELECT id FROM ub_src UNION ALL SELECT id FROM ub_src "
                VAR nextBranch := "UNION SELECT id FROM ub_src WHERE id=2 "
                VAR last := "UNION ALL SELECT id FROM ub_src WHERE id=1 ORDER BY id INTO CURSOR ub_result"
                __SqlSelect(first + nextBranch + last)
                VerifyTable(3, "Only the last ALL retains duplicates", FALSE, {{1},{1},{2}})
                VAR invalid := first + nextBranch + "UNION ALL SELECT txt FROM ub_src INTO CURSOR ub_result"
                Check.Equal(1851u, Check.ThrowsAny<Error>({ => __SqlSelect(invalid) }):SubCode)
                DbSelectArea("ub_result")
                VerifyTable(3, "Late conversion failure preserves the destination", FALSE, {{1},{1},{2}})
                __SqlSelect(first + nextBranch + "UNION SELECT id FROM ub_src ORDER BY id DESC INTO CURSOR ub_result")
                VerifyTable(2, "Repeated DISTINCT replaces the destination", TRUE, {{2},{1}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RetainedProjectionRows(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR kept_src (id I, grp I)
                INSERT INTO kept_src VALUES (4, 2)
                INSERT INTO kept_src VALUES (1, 1)
                INSERT INTO kept_src VALUES (3, 2)
                INSERT INTO kept_src VALUES (4, 2)
                INSERT INTO kept_src VALUES (2, 1)
                SELECT DISTINCT TOP 3 id, grp FROM kept_src ORDER BY grp, id INTO CURSOR kept_rows
                VerifyTable(3, "TOP retains distinct keys", TRUE, {{1,1},{2,1},{3,2}})
                SELECT TOP 1 grp, COUNT(*) AS n FROM kept_src GROUP BY grp ORDER BY n DESC INTO CURSOR kept_groups
                VerifyTable(1, "Grouped alias order", TRUE, {{2,3}})
                SELECT id, grp FROM kept_src WHERE id=1 UNION ALL SELECT id, grp FROM kept_src WHERE id=2 INTO CURSOR kept_src
                VerifyTable(2, "UNION replaces source after both branches", TRUE, {{1,1},{2,1}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD StoredVarchar(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR stored_v (id I, txt V(6) NULL)
                INSERT INTO stored_v VALUES (1, "A  ")
                INSERT INTO stored_v VALUES (2, "      ")
                INSERT INTO stored_v VALUES (3, "")
                INSERT INTO stored_v VALUES (4, .NULL.)
                SELECT id, txt FROM stored_v ORDER BY id INTO CURSOR copied_v
                SELECT id, txt FROM copied_v INTO TABLE saved_v
                SELECT id, NVL(LEN(txt),-1) AS n FROM (SELECT id, txt FROM saved_v) d ORDER BY id INTO CURSOR stored_out
                VerifyTable(4, "Stored Varchar lengths", TRUE, {{1,3},{2,6},{3,0},{4,-1}})
                SELECT id, txt FROM saved_v WHERE id=1 UNION ALL SELECT id, txt FROM saved_v WHERE id=2 INTO CURSOR merged_v
                SELECT id, LEN(txt) AS n FROM merged_v ORDER BY id INTO CURSOR merged_out
                VerifyTable(2, "Materialized UNION preserves Varchar spaces", TRUE, {{1,3},{2,6}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BinaryMemoResults(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR bytes_src (id I, rawnote M NOCPTRANS NULL, payload W NULL)
                PRIVATE newMemo := 0h00FF802000, newBlob := 0h801A00, editedMemo := 0h001AFF
                INSERT INTO bytes_src VALUES (1, m.newMemo, m.newBlob)
                INSERT INTO bytes_src VALUES (2, .NULL., .NULL.)
                UPDATE bytes_src SET payload=rawnote, rawnote=m.editedMemo WHERE id=1
                CREATE CURSOR bytes_copy (id I, rawnote M NOCPTRANS NULL, payload W NULL)
                INSERT INTO bytes_copy SELECT * FROM bytes_src
                SELECT * FROM bytes_copy ORDER BY id INTO CURSOR bytes_out
                CheckBinaryFields()
                SELECT * FROM bytes_out ORDER BY id INTO TABLE bytes_tbl
                CheckBinaryFields()
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD CheckBinaryFields() AS VOID
            VAR table := RuntimeState.Workareas:CurrentWorkarea
            Check.True(table:GoTop())
            Check.Equal<BYTE>(<BYTE>{0, 26, 255}, (BYTE[])table:GetValue(2))
            Check.Equal<BYTE>(<BYTE>{0, 255, 128, 32, 0}, (BYTE[])table:GetValue(3))
            Check.True(table:Skip(1))
            Check.Same(DBNull.Value, table:GetValue(2))
            Check.Same(DBNull.Value, table:GetValue(3))
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IntegerTruncation(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR int_src (amount N(14,2), rate N(5,2))
                INSERT INTO int_src VALUES (3000000000.50, 0.29)
                INSERT INTO int_src VALUES (-3000000000.50, -0.29)
                FOREACH VAR enabled IN <LOGIC>{FALSE, TRUE}
                    RunWithFoxParenArrayAccess({ =>
                        SELECT INT(amount) AS n, INT(rate * 100) AS r, INT(0.3 / 0.1) AS q, INT(3000000000.50) AS bigval ;
                            FROM int_src WHERE ABS(INT(rate * 100)) = 29 ORDER BY amount INTO CURSOR int_out
                        VerifyTable(2, "INT uses FoxPro numeric truncation", TRUE, ;
                            {{-3000000000,-29,3,3000000000},{3000000000,29,3,3000000000}})
                    }, enabled)
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SignedLimits(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR limits_src (num I)
                INSERT INTO limits_src VALUES (-2147483647)
                INSERT INTO limits_src VALUES (2147483647)
                SELECT ABS(-2147483648) AS magnitude, ABS(num-1) AS calculated, num-2 AS below, (num-1)*(-1) AS product ;
                    FROM limits_src WHERE num < 0 INTO CURSOR limits_out
                VerifySchemaColumn(DbStruct(),1,"N",11,0,FALSE)
                VerifySchemaColumn(DbStruct(),2,"N",10,0,FALSE)
                VerifyTable(1, "Negative signed boundary", TRUE, {{2147483648,2147483648,-2147483649,2147483648}})
                SELECT num+1 AS above, 2147483647+1 AS literal FROM limits_src WHERE num > 0 INTO CURSOR limits_out
                VerifyTable(1, "Positive signed boundary", TRUE, {{2147483648,2147483648}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UnionVarchar(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_keys (id I)
                INSERT INTO sp_keys VALUES (1)
                CREATE CURSOR sp_data (id I, txt C(6))
                INSERT INTO sp_data VALUES (1,"A")
                VAR emptyArm := "SELECT CAST(txt AS V(8)) FROM sp_data WHERE id=9"
                FOREACH VAR op IN <STRING>{" UNION ALL ", " UNION "}
                    FOREACH VAR reverse IN <LOGIC>{FALSE,TRUE}
                        VAR fixedArm := "SELECT d.txt FROM sp_data d WHERE d.id=p.id"
                        VAR variableArm := "SELECT CAST('A  ' AS V(6)) FROM sp_data"
                        VAR padded := IIF(reverse, emptyArm + op + fixedArm, fixedArm + op + emptyArm)
                        VAR varying := IIF(reverse, emptyArm + op + variableArm, variableArm + op + emptyArm)
                        __SqlSelect(i"SELECT LEN(({padded})) AS fixedLen, LEN(({varying})) AS varLen FROM sp_keys p INTO CURSOR sp_out")
                        VerifyTable(1,"Keep fixed padding and explicit variable blanks",TRUE,{{6,3}})
                    NEXT
                NEXT
                SELECT LEN((SELECT CAST('   ' AS V(6)) AS val FROM sp_data UNION ALL ;
                        SELECT txt FROM sp_data WHERE id=9 UNION ALL SELECT txt FROM sp_data WHERE id=9 ORDER BY 1)) AS blankLen, ;
                    LEN((SELECT CAST('A  ' AS V(6)) FROM sp_data UNION SELECT CAST('A' AS V(6)) FROM sp_data)) AS firstLen, ;
                    LEN((SELECT CAST('' AS V(6)) FROM sp_data UNION ALL SELECT txt FROM sp_data WHERE id=9)) AS emptyLen, ;
                    ISNULL((SELECT CAST(.NULL. AS V(6)) FROM sp_data UNION ALL SELECT txt FROM sp_data WHERE id=9)) AS missing ;
                    FROM sp_keys INTO CURSOR sp_out
                VerifyTable(1,"Ordering, deduplication, empty text and NULL",TRUE,{{3,3,0,TRUE}})
                SELECT LEN((SELECT CAST('A'+CHR(9)+' ' AS V(6)) FROM sp_data UNION ALL ;
                    SELECT txt FROM sp_data WHERE id=9 UNION ALL SELECT txt FROM sp_data WHERE id=9)) AS n ;
                    FROM sp_keys INTO CURSOR sp_out
                VerifyTable(1,"Intermediate widening keeps tabs and spaces",TRUE,{{3}})
                SELECT id FROM sp_keys p WHERE 'A' IN (SELECT d.txt FROM sp_data d WHERE d.id=p.id ;
                    UNION SELECT CAST('A  ' AS V(6)) FROM sp_data) INTO CURSOR sp_out
                VerifyTable(1,"Membership still ignores trailing blanks",TRUE,{{1}})
            }, disabled)
            RETURN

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
                    LEN((SELECT ALLTRIM(d.txt) FROM sp_data d WHERE d.id=p.id UNION ALL ;
                        SELECT CAST(e.txt AS M) FROM sp_var e WHERE e.id=9)) AS memoLen ;
                    FROM sp_keys p INTO CURSOR sp_out
                VerifyTable(1, "Merged Varchar and Memo widths", TRUE, {{6,6}})
                Check.Equal(34u, Check.ThrowsAny<Error>({ =>
                    __SqlSelect("SELECT (" + fixedArm + " UNION SELECT CAST(txt AS M) FROM sp_var WHERE id=9) FROM sp_keys p INTO CURSOR sp_out")
                }):SubCode)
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

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CastConversions(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_cast (id I, txt C(12), qty N(8,3), dy D NULL, hit I)
                INSERT INTO sp_cast VALUES (1,'12abc',10.25,{^2024-02-29},0)
                INSERT INTO sp_cast VALUES (2,'bad',-2.125,.NULL.,0)
                SELECT id, CAST(txt AS I), CAST(txt AS N(8,2)), CAST(txt AS B(3)), CAST(txt AS Y), ;
                    CAST(qty AS I) FROM sp_cast ORDER BY id INTO CURSOR sp_out
                VerifyTable(2, "Numeric prefixes and truncation", TRUE, {{1,12,12,12,12,10},{2,0,0,0,0,-2}})
                SELECT CAST(' -2.19e2end' AS I), CAST('+1e2' AS F(8,2)), CAST('1,234' AS I), ;
                    CAST(' .5e2' AS Y), CAST('$-1.23x' AS Y), CAST('1e-' AS I), CAST('0x10' AS I), ;
                    CAST(.T. AS I), CAST(.F. AS N(6,2)) FROM sp_cast WHERE id=1 INTO CURSOR sp_out
                VerifyTable(1, "Decimal prefixes and currency", TRUE, {{-219,100,1,0.5,-1.23,1,0,1,0}})
                SELECT CAST('yes' AS L), CAST('.t.' AS L), CAST('True' AS L), CAST('' AS L), ;
                    CAST(' Y' AS L), CAST('1' AS L), CAST(' ' AS L), CAST('.Y.' AS L), CAST('x' AS L), ;
                    CAST(0 AS L), CAST(-1 AS L), CAST(.NULL. AS L) FROM sp_cast WHERE id=1 INTO CURSOR sp_out
                VerifyTable(1, "Logical prefixes", TRUE, {{TRUE,TRUE,TRUE,TRUE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,TRUE,NULL}})
                SELECT CAST(qty AS C(8)), CAST(12.50 AS C(6)), CAST(CAST(10.2 AS N(8,4)) AS C(8)), ;
                    CAST(123.45 AS C(4)), CAST(.F. AS C(1)), CAST(.T. AS M), CAST(CAST(12.5 AS Y) AS C(9)) ;
                    FROM sp_cast WHERE id=1 INTO CURSOR sp_out
                VerifyTable(1, "Text retains source scale", TRUE, {{"10.250  ","12.50 ","10.2000 ","123.","F","T","12.5000  "}})
                SELECT CAST(CAST(dy AS T) AS D), CAST(DTOC(dy) AS D), CAST(dy AS C(12)) ;
                    FROM sp_cast WHERE id=1 INTO CURSOR sp_out
                VerifyTable(1, "SET DATE round trip", TRUE, {{{^2024-02-29},{^2024-02-29},DToC({^2024-02-29}):PadRight(12)}})
                VAR hours := RuntimeState.GetValue<LONG>(Set.Hours)
                VAR seconds := RuntimeState.GetValue<LOGIC>(Set.Seconds)
                TRY
                    RuntimeState.SetValue(Set.Hours, 12)
                    RuntimeState.SetValue(Set.Seconds, TRUE)
                    SELECT CAST(CAST(dy AS T) AS C(24)), CAST('14:30' AS T) FROM sp_cast WHERE id=1 INTO CURSOR sp_out
                    VerifyTable(1, "DateTime formatting and time-only input", TRUE, ;
                        {{(DToC({^2024-02-29}) + " 12:00:00 AM"):PadRight(24), DateTime{1899,12,30,14,30,0}}})
                FINALLY
                    RuntimeState.SetValue(Set.Hours, hours)
                    RuntimeState.SetValue(Set.Seconds, seconds)
                END TRY
                SELECT id FROM sp_cast WHERE CAST(txt AS I)=12 AND CAST(qty AS N(6,1))>10.23 INTO CURSOR sp_out
                VerifyTable(1, "Arithmetic and comparisons keep precision", TRUE, {{1}})
                UPDATE sp_cast SET hit=CAST(txt AS I)
                SELECT hit FROM sp_cast ORDER BY id INTO CURSOR sp_out
                VerifyTable(2, "Assignments share conversions", TRUE, {{12},{0}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UnsupportedCasts(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_cast (id I, dy D NULL)
                FOR VAR pass := 1 TO 2
                    IF pass == 2
                        INSERT INTO sp_cast VALUES (1,.NULL.)
                    ENDIF
                    FOREACH VAR conversion IN <STRING>{"dy AS I", "dy AS L", "id AS D", ".F. AS T", ;
                        "CAST(dy AS T) AS B", "{^2024-02-29} AS Y", "CAST(.NULL. AS I) AS D"}
                        VAR failure := Check.ThrowsAny<Error>({ =>
                            __SqlSelect(i"SELECT CAST({conversion}) AS v FROM sp_cast INTO CURSOR sp_bad")
                        })
                        Check.Equal(1532u, failure:SubCode)
                        Check.False(Used("sp_bad"))
                    NEXT
                NEXT
                SELECT IIF(.T., 2, CAST(dy AS I)) AS chosen, CAST(.NULL. AS D) AS blankday ;
                    FROM sp_cast INTO CURSOR sp_out
                VerifyTable(1, "Unchosen CAST and untyped NULL", TRUE, {{2,NULL}})
                VAR rejected := Check.ThrowsAny<Error>({ =>
                    UPDATE sp_cast SET id=CAST(dy AS I)
                })
                Check.Equal(1532u, rejected:SubCode)
                SELECT id FROM sp_cast INTO CURSOR sp_out
                VerifyTable(1, "Invalid CAST leaves the target unchanged", TRUE, {{1}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ProjectionPreparation(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_data (id I, qty I NULL)
                CREATE CURSOR sp_key (kid I)
                FOR VAR pass := 1 TO 2
                    IF pass == 2
                        INSERT INTO sp_data VALUES (1,10)
                        INSERT INTO sp_data VALUES (2,.NULL.)
                        INSERT INTO sp_key VALUES (1)
                        INSERT INTO sp_key VALUES (2)
                    ENDIF
                    FOREACH VAR expr IN <STRING>{"NULL", "(.NULL.)", "qty+NULL", "id*NULL", "SUM(id+.NULL.)"}
                        VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT " + expr + " AS val FROM sp_data WHERE .F. INTO CURSOR sp_out") })
                        Check.Equal(1890u, failure:SubCode)
                    NEXT
                    FOREACH VAR expr IN <STRING>{"id+'a'", "'a'-qty", "id='abc'"}
                        VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT " + expr + " AS val FROM sp_data WHERE .F. INTO CURSOR sp_out") })
                        Check.Equal(107u, failure:SubCode)
                    NEXT
                    Check.Equal(2159u, Check.ThrowsAny<Error>({ =>
                        __SqlSelect("SELECT CAST(NULL AS I NOT NULL) FROM sp_data WHERE .F. INTO CURSOR sp_out")
                    }):SubCode)
                NEXT
                DbSelectArea("sp_data")
                DbGoTo(2)
                FOREACH VAR expr IN <STRING>{"IIF(id=1,CAST(id AS D),1)", "ICASE(id=1,CAST(id AS D),1)", ;
                    "NVL(id,CAST(id AS D))", "EVL(id,CAST(id AS D))"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT " + expr + " FROM sp_data WHERE id=2 INTO CURSOR sp_out") })
                    Check.Equal(1532u, failure:SubCode)
                    Check.Equal(2, (INT)RecNo())
                NEXT
                SELECT IIF(id=2,CAST(id AS D),1) AS chosen, CAST(NULL AS I) AS emptyid, id+CAST(NULL AS I) AS total ;
                    FROM sp_data WHERE id=1 INTO CURSOR sp_out
                VerifyTable(1, "Only the chosen branch supplies a type", TRUE, {{1,NULL,NULL}})
                FOREACH VAR op IN <STRING>{"=","IN","<> ALL"}
                    Check.Equal(1890u, Check.ThrowsAny<Error>({ =>
                        __SqlSelect("SELECT id FROM sp_data WHERE id " + op + " (SELECT NULL FROM sp_key WHERE kid=id) INTO CURSOR sp_out")
                    }):SubCode)
                NEXT
                Check.Equal(1890u, Check.ThrowsAny<Error>({ =>
                    UPDATE sp_data SET qty=(SELECT NULL FROM sp_key WHERE kid=1)
                }):SubCode)
                Check.Equal(1532u, Check.ThrowsAny<Error>({ =>
                    UPDATE sp_data SET qty=99 WHERE EXISTS (SELECT CAST(kid AS D) FROM sp_key)
                }):SubCode)
                Check.Equal(1890u, Check.ThrowsAny<Error>({ =>
                    DELETE FROM sp_data WHERE EXISTS (SELECT .NULL. FROM sp_key)
                }):SubCode)
                SELECT id,qty,DELETED() AS gone FROM sp_data ORDER BY id INTO CURSOR sp_out
                VerifyTable(2, "Preparation errors precede writes", TRUE, {{1,10,FALSE},{2,NULL,FALSE}})
                FOREACH VAR expr IN <STRING>{"NULL", "CAST(kid AS D)", "kid+'abc'"}
                    __SqlSelect("SELECT id FROM sp_data WHERE EXISTS (SELECT " + expr + " FROM sp_key WHERE kid=id) ORDER BY id INTO CURSOR sp_out")
                    VerifyTable(2, "Correlated EXISTS only binds its projection", TRUE, {{1},{2}})
                NEXT
                SELECT id FROM sp_data WHERE EXISTS (SELECT CAST(NULL AS I) FROM sp_key) INTO CURSOR sp_out
                VerifyTable(2, "Typed NULL is valid", TRUE, {{1},{2}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NestedProjectionValidation(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_target (id I, qty I NULL)
                INSERT INTO sp_target VALUES (1,15)
                INSERT INTO sp_target VALUES (2,25)
                CREATE CURSOR sp_src (kid I, txt C(6))
                FOR VAR pass := 1 TO 2
                    IF pass == 2
                        INSERT INTO sp_src VALUES (1,'abc')
                        INSERT INTO sp_src VALUES (2,'def')
                    ENDIF
                    FOREACH VAR expr IN <STRING>{"ABS(kid+'x')", "ROUND(kid+'x',0)", "SUM(ABS(kid+'x'))", ;
                        "CAST(kid+'x' AS N(6,0))", "ABS(kid+'x')=1"}
                        VAR sql := "SELECT " + expr + " FROM sp_src WHERE .F. INTO CURSOR sp_bad"
                        Check.Equal(107u, Check.ThrowsAny<Error>({ => __SqlSelect(sql) }):SubCode)
                        Check.False(Used("sp_bad"))
                    NEXT
                    FOREACH VAR expr IN <STRING>{"LEN(kid)", "UPPER(kid)", "ABS(txt)", "LEFT(txt,txt)", ;
                        "YEAR(kid)", "ROUND(txt,0)", "IIF(kid,1,2)"}
                        VAR sql := "SELECT " + expr + " FROM sp_src WHERE .F. INTO CURSOR sp_bad"
                        Check.Equal(11u, Check.ThrowsAny<Error>({ => __SqlSelect(sql) }):SubCode)
                    NEXT
                    Check.Equal(9u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT kid*txt FROM sp_src WHERE .F. INTO CURSOR sp_bad") }):SubCode)
                    DbSelectArea("sp_target")
                    DbGoTo(2)
                    _TALLY := 77
                    Check.Equal(107u, Check.ThrowsAny<Error>({ =>
                        UPDATE sp_target SET qty=(SELECT ABS(kid+'x') FROM sp_src WHERE .F.)
                    }):SubCode)
                    Check.Equal(1532u, Check.ThrowsAny<Error>({ =>
                        UPDATE sp_target SET qty=99 WHERE NOT EXISTS (SELECT CAST(CAST(kid AS D) AS C(10)) FROM sp_src WHERE .F.)
                    }):SubCode)
                    Check.Equal(11u, Check.ThrowsAny<Error>({ =>
                        DELETE FROM sp_target WHERE NOT EXISTS (SELECT LEN(kid) FROM sp_src WHERE .F.)
                    }):SubCode)
                    Check.Equal(11u, Check.ThrowsAny<Error>({ =>
                        DELETE FROM sp_target WHERE NOT EXISTS (SELECT LEN(kid) FROM sp_src WHERE kid=id AND .F.)
                    }):SubCode)
                    Check.Equal(77, (INT)_TALLY)
                    Check.Equal(2, (INT)RecNo())
                    SELECT id,qty,DELETED() FROM sp_target ORDER BY id INTO CURSOR sp_out
                    VerifyTable(2, "Preparation failures leave the target intact", TRUE, {{1,15,FALSE},{2,25,FALSE}})
                NEXT
                SELECT id FROM sp_target WHERE NOT EXISTS (SELECT LEN(kid) FROM sp_src WHERE kid=id AND kid=99) ORDER BY id INTO CURSOR sp_out
                VerifyTable(2, "Data-dependent correlated EXISTS ignores its projection", TRUE, {{1},{2}})
                SELECT IIF(.F.,LEN(kid),1), ICASE(.T.,2,LEN(kid)>0,3,4),CAST(NULL+kid AS I) FROM sp_src WHERE kid=1 INTO CURSOR sp_out
                VerifyTable(1, "Lazy branches and typed NULL remain valid", TRUE, {{1,2,NULL}})
                Check.Equal(11u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT kid FROM sp_src WHERE LEN(kid)>0 INTO CURSOR sp_bad") }):SubCode)
                UPDATE sp_target SET qty=qty+1 WHERE NOT EXISTS (SELECT LEN(txt) FROM sp_src WHERE .F.)
                Check.Equal(2, (INT)_TALLY)
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConditionalColumns(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_data (id I, qty I NULL)
                SELECT IIF(id=1,id,'a') AS mixed FROM sp_data INTO CURSOR sp_out
                VerifySchemaColumn(DbStruct(), 1, "C", 1, 0, FALSE)
                DbCloseArea()
                INSERT INTO sp_data VALUES (1,1)
                INSERT INTO sp_data VALUES (2,2)
                INSERT INTO sp_data VALUES (3,.NULL.)
                DbSelectArea("sp_data")
                DbGoTo(3)
                FOREACH VAR expr IN <STRING>{"IIF(id=1,id,'x')", "IIF(id=1,'2',id)", "IIF(id=1,.T.,1)", ;
                    "ICASE(id=1,'a',id=2,id,'c')", "ICASE(id=1,id,id=2,'x')", ;
                    "IIF(id=1,CAST(NULL AS I),'x')", "IIF(id=1,'a',IIF(id=2,'b',id))", ;
                    "IIF(id=1,IIF(qty=1,id,'a'),'x')", "NVL(qty,'x')", "EVL(id-1,'x')"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(i"SELECT {expr} AS mixed FROM sp_data INTO CURSOR sp_out") })
                    Check.Equal(9u, failure:SubCode)
                    Check.False(Used("sp_out"))
                    Check.Equal(3, (INT)RecNo())
                NEXT
                Check.Equal(9u, Check.ThrowsAny<Error>({ =>
                    SELECT IIF(d.id=1,d.id,'x') AS mixed FROM sp_data d WHERE d.id=2 INTO CURSOR sp_out
                }):SubCode)
                SELECT IIF(id=1,id,'x') AS nval, ICASE(id=1,'a',id) AS cval, ;
                    IIF(id=1,CAST(NULL AS I),'x') AS emptyval FROM sp_data WHERE id=1 INTO CURSOR sp_out
                VAR fields := DbStruct()
                VerifySchemaColumn(fields, 1, "N", 11, 0, FALSE)
                VerifySchemaColumn(fields, 2, "C", 1, 0, FALSE)
                VerifySchemaColumn(fields, 3, "N", 11, 0, TRUE)
                VerifyTable(1, "Only produced values need to fit", TRUE, {{1,"a",NULL}})
                SELECT IIF(id=1,id,'x') AS mixed FROM sp_data WHERE id>5 INTO CURSOR sp_out
                VerifySchemaColumn(DbStruct(), 1, "N", 11, 0, FALSE)
                Check.Equal(0, (INT)_TALLY)
                DbCloseArea()
                SELECT EVL(qty,'x') AS amount FROM sp_data ORDER BY id INTO CURSOR sp_out
                VerifyTable(3, "EVL keeps NULL", TRUE, {{1},{2},{NULL}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConditionalConsumers(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_data (id I)
                FOR VAR n := 1 TO 3
                    INSERT INTO sp_data VALUES (n)
                NEXT
                SELECT CAST(IIF(id=1,'1',id) AS I) AS amount, VARTYPE(IIF(id=1,'1',id)) AS kind ;
                    FROM sp_data ORDER BY id INTO CURSOR sp_out
                VerifyTable(3, "CAST and arguments consume raw branches", TRUE, {{1,"C"},{2,"N"},{3,"N"}})
                SELECT COUNT(IIF(id=1,'a',id)) AS hits FROM sp_data INTO CURSOR sp_out
                VerifyTable(1, "Aggregate inputs can vary", TRUE, {{3}})
                CREATE CURSOR sp_key (kid I)
                INSERT INTO sp_key VALUES (1)
                INSERT INTO sp_key VALUES (2)
                SELECT kid FROM sp_key WHERE kid IN (SELECT IIF(id=1,id,'2') FROM sp_data) INTO CURSOR sp_out
                VerifyTable(1, "Membership compares raw values", TRUE, {{1}})
                SELECT kid FROM sp_key WHERE EXISTS (SELECT IIF(id=1,id,'x') FROM sp_data) ORDER BY 1 INTO CURSOR sp_out
                VerifyTable(2, "EXISTS skips the projection", TRUE, {{1},{2}})
                SqlDynamicNullUdfCalls := 0
                Check.Equal(9u, Check.ThrowsAny<Error>({ =>
                    SELECT IIF(ISNULL(SqlDynamicNullOnlyUdf(id)) AND id=1,'a',id) AS mixed ;
                        FROM sp_data ORDER BY id DESC INTO CURSOR sp_out
                }):SubCode)
                Check.Equal(3 + 2, SqlDynamicNullUdfCalls)
                SELECT IIF(id>0,'a',SqlDynamicThrowUdf(id)) AS safeval FROM sp_data INTO CURSOR sp_out
                VerifyTable(3, "Unchosen callback cannot fail the scan", TRUE, {{"a"},{"a"},{"a"}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConditionalConversions(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_data (id I, txt C(3))
                INSERT INTO sp_data VALUES (1,'a')
                INSERT INTO sp_data VALUES (2,'b')
                SELECT IIF(id=1,{^2024-01-01},{^2024-01-02 12:00:00}) AS dayval, ;
                    ICASE(id=1,{^2024-01-01 12:00:00},{^2024-01-02}) AS stamp, ;
                    IIF(id=1,'q',CAST(txt AS V(4))) AS shortval, IIF(id=1,CAST('q' AS V(4)),txt) AS longval ;
                    FROM sp_data ORDER BY id INTO CURSOR sp_out
                VAR fields := DbStruct()
                VerifySchemaColumn(fields, 1, "D", 8, 0, FALSE)
                VerifySchemaColumn(fields, 2, "T", 8, 0, FALSE)
                VerifySchemaColumn(fields, 3, "V", 1, 0, FALSE)
                VerifySchemaColumn(fields, 4, "V", 4, 0, FALSE)
                DbSkip()
                Check.Equal(SToD("20240102"), (DATE)FieldGet(1))
                Check.Equal(DateTime{2024,1,2}, (DateTime)FieldGet(2))
                Check.Equal("b", (STRING)FieldGet(3))
                DbCloseArea()
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConditionalPaths(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_data (id I)
                INSERT INTO sp_data VALUES (1)
                INSERT INTO sp_data VALUES (2)
                INDEX ON id TAG byid
                DbGoTo(2)
                FOREACH VAR sql IN <STRING>{ ;
                    "SELECT DISTINCT IIF(id=1,'2',id) AS mixed FROM sp_data", ;
                    "SELECT TOP 1 IIF(id=1,id,'x') AS mixed FROM sp_data ORDER BY id", ;
                    "SELECT IIF(id=1,id,'x') AS mixed FROM sp_data GROUP BY id HAVING id=1", ;
                    "SELECT IIF(id=1,id,'x') AS mixed FROM sp_data GROUP BY id HAVING .F.", ;
                    "SELECT mixed FROM (SELECT IIF(id=1,'a',id) AS mixed FROM sp_data) d", ;
                    "SELECT IIF(id=1,'a',id) AS mixed FROM sp_data UNION ALL SELECT 'a' FROM sp_data"}
                    _TALLY := 77
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql + " INTO CURSOR sp_out") })
                    Check.Equal(9u, failure:SubCode)
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("sp_out"))
                    Check.Equal(2, (INT)RecNo())
                NEXT
                SELECT IIF(id=1,id,'x') AS mixed FROM sp_data WHERE id=1 GROUP BY id HAVING .T. INTO CURSOR sp_out
                VerifyTable(1, "WHERE removes incompatible rows before grouping", TRUE, {{1}})
                SELECT IIF(id=1,id,SqlDynamicThrowUdf(id)) AS safeval FROM sp_data ;
                    GROUP BY id HAVING id=1 INTO CURSOR sp_out
                VerifyTable(1, "Rejected groups never call user functions", TRUE, {{1}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConditionalSubqueries(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_data (id I)
                CREATE CURSOR sp_key (kid I)
                FOR VAR n := 1 TO 3
                    INSERT INTO sp_data VALUES (n)
                    INSERT INTO sp_key VALUES (n)
                NEXT
                DbSelectArea("sp_data")
                DbGoTo(3)
                FOREACH VAR sql IN <STRING>{ ;
                    "SELECT (SELECT IIF(id=1,id,'x') FROM sp_data WHERE id=2) AS mixed FROM sp_key WHERE kid=1", ;
                    "SELECT (SELECT IIF(id=1,id,'x') FROM sp_data WHERE id=kid) AS mixed FROM sp_key WHERE kid=1", ;
                    "SELECT (SELECT ICASE(id=2,'x',id) FROM sp_data WHERE id=kid) AS mixed FROM sp_key ORDER BY kid", ;
                    "SELECT (SELECT id FROM sp_data WHERE id=kid UNION ALL SELECT IIF(id=1,id,'x') FROM sp_data WHERE id=2) AS mixed FROM sp_key WHERE kid=1"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql + " INTO CURSOR sp_out") })
                    Check.Equal(9u, failure:SubCode)
                    Check.Equal(3, (INT)RecNo())
                    Check.False(Used("sp_out"))
                NEXT
                SELECT (SELECT IIF(id=1,id,'x') FROM sp_data WHERE id=1) AS directval, ;
                    (SELECT IIF(id=1,id,'x') FROM sp_data WHERE id=kid) AS textval, ;
                    (SELECT IIF(id=1,'a',id) FROM sp_data WHERE id=kid) AS numval, ;
                    (SELECT IIF(id=1,'a','longer') FROM sp_data WHERE id=kid) AS longval ;
                    FROM sp_key WHERE kid=2 INTO CURSOR sp_out
                VerifyTable(1, "Only correlated scalars bind against blank inner fields", TRUE, {{1,"x",2,"longer"}})
                SELECT (SELECT IIF(id=1,'a',id) FROM sp_data WHERE id=kid UNION ALL ;
                    SELECT id FROM sp_data WHERE id=99) AS mixed FROM sp_key WHERE kid=2 INTO CURSOR sp_out
                VerifyTable(1, "A scalar UNION checks each reached branch", TRUE, {{2}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConditionalWrites(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sp_data (id I)
                CREATE CURSOR sp_dst (kid I, qty I, txt C(5))
                CREATE CURSOR sp_ins (txt C(5))
                FOR VAR n := 1 TO 3
                    INSERT INTO sp_data VALUES (n)
                    INSERT INTO sp_dst VALUES (n,0,'old')
                NEXT
                _TALLY := 77
                Check.Equal(9u, Check.ThrowsAny<Error>({ =>
                    INSERT INTO sp_ins SELECT IIF(id=1,'a',id) FROM sp_data
                }):SubCode)
                Check.Equal(77, (INT)_TALLY)
                DbSelectArea("sp_ins")
                Check.Equal(0, (INT)RecCount())
                DbSelectArea("sp_dst")
                DbGoTo(3)
                Check.Equal(9u, Check.ThrowsAny<Error>({ =>
                    UPDATE sp_dst SET qty=(SELECT IIF(id=2,'x',id) FROM sp_data WHERE id=kid)
                }):SubCode)
                Check.Equal(77, (INT)_TALLY)
                Check.Equal(3, (INT)RecNo())
                SELECT qty FROM sp_dst INTO CURSOR sp_out
                VerifyTable(3, "A scalar projection failure precedes all writes", TRUE, {{0},{0},{0}})
                UPDATE sp_dst SET qty=(SELECT IIF(id=2,'x',id) FROM sp_data WHERE id=kid) WHERE kid<>2
                Check.Equal(2, (INT)_TALLY)
                Check.Equal(9u, Check.ThrowsAny<Error>({ =>
                    UPDATE sp_dst SET txt=IIF(kid=1,'a',kid)
                }):SubCode)
                SELECT qty,txt FROM sp_dst ORDER BY kid INTO CURSOR sp_out
                VerifyTable(3, "Direct assignment errors keep earlier writes", TRUE, {{1,"a"},{0,"old"},{3,"old"}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
