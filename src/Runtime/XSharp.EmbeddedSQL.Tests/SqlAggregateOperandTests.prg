USING System
USING System.Collections.Generic
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlAggregateOperandTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TextExtrema(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ao_src (id I, grp I, txt C(6) NULL)
                INSERT INTO ao_src VALUES (1,1,'abc')
                INSERT INTO ao_src VALUES (2,1,'ab')
                INSERT INTO ao_src VALUES (3,2,'ab')
                INSERT INTO ao_src VALUES (4,2,'abc')
                INSERT INTO ao_src VALUES (5,2,.NULL.)
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                VAR exact := RuntimeState.GetValue<LOGIC>(Set.Exact)
                TRY
                    FOR VAR mode := 0 TO 3
                        RuntimeState.SetValue(Set.SqlAnsi, mode >= 2)
                        RuntimeState.SetValue(Set.Exact, mode % 2 == 1)
                        SELECT LEN(MIN(ALLTRIM(txt))), LEN(MAX(ALLTRIM(txt))), ;
                            LEN(MIN(IIF(id=1,'a',''))), LEN(MAX(IIF(id=1,'a',''))), ;
                            LEN(MIN(IIF(id=1,'a ','a'))), LEN(MAX(IIF(id=1,'a','b'))), ;
                            LEN(MAX(IIF(id=1,'a','a '))), LEN(MIN(IIF(id=1,'','a'))), ;
                            MIN(txt), MAX(txt) FROM ao_src WHERE id<=2 INTO CURSOR ao_out
                        VerifyTable(1,"Incoming prefixes, empty strings and padding",TRUE, ;
                            {{3,3,1,1,2,1,2,0,"ab","abc"}})
                    NEXT
                FINALLY
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                    RuntimeState.SetValue(Set.Exact, exact)
                END TRY
                SELECT grp, LEN(MIN(ALLTRIM(txt))), LEN(MAX(ALLTRIM(txt))) ;
                    FROM ao_src GROUP BY grp ORDER BY 1 INTO CURSOR ao_out
                VerifyTable(2,"Scan order within groups",TRUE,{{1,3,3},{2,2,3}})
                SELECT grp FROM ao_src GROUP BY grp HAVING MIN(ALLTRIM(txt))=='abc' INTO CURSOR ao_out
                VerifyTable(1,"HAVING uses the retained value",TRUE,{{1}})
                SELECT a.id FROM ao_src a WHERE 3=(SELECT LEN(MIN(ALLTRIM(b.txt))) FROM ao_src b WHERE b.grp=a.grp) ;
                    ORDER BY 1 INTO CURSOR ao_out
                VerifyTable(2,"Correlated prefix aggregate",TRUE,{{1},{2}})
                CREATE CURSOR ao_dst (qty I)
                INSERT INTO ao_dst VALUES (1)
                UPDATE ao_dst SET qty=42 WHERE 'abc'==(SELECT MIN(ALLTRIM(txt)) FROM ao_src WHERE grp=1)
                Check.Equal(1,(INT)_TALLY)
                DELETE FROM ao_dst WHERE 'ab'==(SELECT MIN(ALLTRIM(txt)) FROM ao_src WHERE grp=1)
                Check.Equal(0,(INT)_TALLY)
                SELECT qty FROM ao_dst INTO CURSOR ao_out
                VerifyTable(1,"Aggregate predicates on writes",TRUE,{{42}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ComputedTextGrouping(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ao_src (id I, txt C(6))
                INSERT INTO ao_src VALUES (1,'abc')
                INSERT INTO ao_src VALUES (2,'ab')
                INSERT INTO ao_src VALUES (3,'ab')
                SELECT EVL(txt,'n/a') AS k, COUNT(*) AS n FROM ao_src GROUP BY k ORDER BY 1 INTO CURSOR ao_out
                VerifyTable(2,"EVL group alias",TRUE,{{"ab",2},{"abc",1}})
                SELECT IIF(id=1,'abc','ab') AS k, COUNT(*) AS n FROM ao_src GROUP BY 1 ORDER BY 1 INTO CURSOR ao_out
                VerifyTable(2,"Conditional group ordinal",TRUE,{{"ab",2},{"abc",1}})
                SELECT STRTRAN(txt,'a','long') AS k, COUNT(*) AS n FROM ao_src GROUP BY k ORDER BY 1 INTO CURSOR ao_out
                VerifyTable(2,"Replacement group alias",TRUE,{{"longb",2},{"longbc",1}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NumericPrecision(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ao_prices (id I, price N(12,6) NULL)
                INSERT INTO ao_prices VALUES (1, 0.000012)
                INSERT INTO ao_prices VALUES (2, 0.000012)
                SELECT SUM(NVL(price,0)), AVG(NVL(price,0)), SUM(-price), SUM(ABS(price)), SUM(ROUND(price,6)), ;
                    SUM(DISTINCT EVL(price,0)), AVG(-id), AVG(NVL(id,0)), AVG(-id) * 2 ;
                    FROM ao_prices INTO CURSOR ao_out
                VAR schema := DbStruct()
                FOR VAR col := 1 TO 6
                    VerifySchemaColumn(schema, col, "N", 16, 6, TRUE)
                NEXT
                VerifySchemaColumn(schema, 7, "N", 16, 2, TRUE)
                VerifySchemaColumn(schema, 8, "N", 16, 2, TRUE)
                VerifyTable(1, "Unary and wrapped numeric operands retain their scale", TRUE, ;
                    {{0.000024,0.000012,-0.000024,0.000024,0.000024,0.000012,-1.5,1.5,-3}})

                SELECT AVG(id), AVG(CAST(id AS I)), AVG(ABS(id)), AVG(IIF(id>1,id,id)), SUM(-id) ;
                    FROM ao_prices INTO CURSOR ao_out
                VerifySchemaColumn(DbStruct(), 5, "N", 16, 0, TRUE)
                VerifyTable(1, "Only direct integer averages truncate", TRUE, {{1,1,1.5,1.5,-3}})
                SELECT SUM(val), AVG(val) FROM (SELECT NVL(price,0) AS val FROM ao_prices) d INTO CURSOR ao_out
                VerifyTable(1, "Derived numeric totals", TRUE, {{0.000024,0.000012}})

                INSERT INTO ao_prices VALUES (3, .NULL.)
                SELECT SUM(NVL(price,0)), AVG(ROUND(price,6)), SUM(-price) FROM ao_prices WHERE id=3 INTO CURSOR ao_out
                VerifyTable(1, "Fallback zero and all-NULL operands", TRUE, {{0,NULL,NULL}})
                SELECT SUM(NVL(price,0)), AVG(ABS(price)) FROM ao_prices WHERE id=4 INTO CURSOR ao_out
                VerifySchemaColumn(DbStruct(), 1, "N", 16, 6, TRUE)
                VerifySchemaColumn(DbStruct(), 2, "N", 16, 6, TRUE)
                VerifyTable(1, "No input rows", TRUE, {{NULL,NULL}})

                VAR calls := List<INT>{}
                DifferentialTests.Calls := calls
                TRY
                    SELECT SUM(IIF(SqlParityProbe(id)=1,price,0)), SUM(SqlParityProbe(id+10)) ;
                        FROM ao_prices WHERE id<3 INTO CURSOR ao_out
                    VerifySchemaColumn(DbStruct(), 1, "N", 16, 6, TRUE)
                    VerifySchemaColumn(DbStruct(), 2, "N", 16, 0, TRUE)
                    VerifyTable(1, "Known and dynamic function results", TRUE, {{0.000012,23}})
                    Check.Equal("1,1,11,11," + "1,11,2,12", String.Join(",", calls))
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CurrencyPrecision(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ao_cost (grp I, amt Y NULL)
                VAR large := (CURRENCY)500000000000000m
                VAR debit := (CURRENCY)-500000000000000m
                INSERT INTO ao_cost VALUES (1, m.large)
                INSERT INTO ao_cost VALUES (1, $0.0003)
                INSERT INTO ao_cost VALUES (1, m.debit)
                INSERT INTO ao_cost VALUES (2, $0.0001)
                INSERT INTO ao_cost VALUES (2, $0.0002)
                INSERT INTO ao_cost VALUES (3, .NULL.)
                SELECT grp, SUM(NVL(amt,amt)), AVG(-amt), SUM(ICASE(grp=1,amt,amt)) ;
                    FROM ao_cost GROUP BY grp ORDER BY 1 INTO CURSOR ao_out
                VAR schema := DbStruct()
                FOR VAR col := 2 TO 4
                    VerifySchemaColumn(schema, col, "Y", 8, 4, TRUE)
                NEXT
                VerifyTable(3, "Currency cancellation, negative midpoint and NULL", TRUE, ;
                    {{1,(CURRENCY)0.0003m,(CURRENCY)-0.0001m,(CURRENCY)0.0003m}, ;
                     {2,(CURRENCY)0.0003m,(CURRENCY)-0.0002m,(CURRENCY)0.0003m}, {3,NULL,NULL,NULL}})

                CREATE CURSOR ao_keys (grp I)
                INSERT INTO ao_keys VALUES (1)
                INSERT INTO ao_keys VALUES (4)
                SELECT k.grp, (SELECT SUM(NVL(a.amt,a.amt)) FROM ao_cost a WHERE a.grp=k.grp) AS total, ;
                    (SELECT SUM(-a.amt) FROM ao_cost a WHERE a.grp=k.grp) AS negated, ;
                    (SELECT AVG(NVL(amt,amt)) FROM ao_cost WHERE grp=1) AS mean ;
                    FROM ao_keys k ORDER BY 1 INTO CURSOR ao_out
                VerifyTable(2, "Correlated and independent currency totals", TRUE, ;
                    {{1,(CURRENCY)0.0003m,(CURRENCY)-0.0003m,(CURRENCY)0.0001m}, {4,NULL,NULL,(CURRENCY)0.0001m}})
                INSERT INTO ao_cost VALUES (9, m.large)
                INSERT INTO ao_cost VALUES (9, m.large)
                Check.Equal(1988u, Check.ThrowsAny<Error>({ =>
                    SELECT SUM(NVL(amt,amt)) FROM ao_cost WHERE grp=9 INTO CURSOR ao_out
                }):SubCode)
                Check.False(Used("ao_out"))
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD ExpectError(sql AS STRING, code AS DWORD) AS VOID
            VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql + " INTO CURSOR ao_bad") })
            Check.True(failure:SubCode == code, i"{sql} returned {failure:SubCode} ({failure:Message})")
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AggregateValidation(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ao_keys (id I, hit I)
                INSERT INTO ao_keys VALUES (1,0)
                CREATE CURSOR ao_values (id I, txt C(5) NULL, flag L)
                FOR VAR pass := 1 TO 2
                    IF pass == 2
                        INSERT INTO ao_values VALUES (1,'abc',.T.)
                        INSERT INTO ao_values VALUES (2,.NULL.,.F.)
                    ENDIF
                    FOREACH VAR item IN <STRING>{"SUM(txt)", "AVG(flag)", "SUM(DISTINCT txt)", ;
                        "AVG(UPPER(txt))", "SUM(id=1)", "SUM(CAST(.NULL. AS C(4)))", "AVG({^2020-01-02})"}
                        ExpectError("SELECT " + item + " FROM ao_values", 1811u)
                        ExpectError("SELECT " + item + " FROM ao_values WHERE id=0 GROUP BY id", 1811u)
                    NEXT
                    FOREACH VAR item IN <STRING>{"COUNT(.NULL.)", "CNT(.NULL.)", "COUNT(DISTINCT .NULL.)", ;
                        "SUM(.NULL.)", "AVG((.NULL.))", "MIN(.NULL.)", "MAX(.NULL.)"}
                        ExpectError("SELECT " + item + " FROM ao_values", 1890u)
                    NEXT
                    ExpectError("SELECT k.id FROM ao_keys k WHERE k.id=(SELECT AVG(v.txt) FROM ao_values v WHERE v.id=k.id)", 1811u)
                    ExpectError("SELECT id FROM ao_keys WHERE EXISTS (SELECT COUNT(*) FROM ao_values)", 1825u)
                    ExpectError("SELECT id FROM ao_keys WHERE EXISTS (SELECT SUM(txt) FROM ao_values)", 1825u)
                    ExpectError("SELECT id FROM ao_keys WHERE EXISTS (SELECT id FROM ao_values UNION ALL SELECT COUNT(*) FROM ao_values)", 1825u)
                    Check.False(Used("ao_bad"))
                    SELECT COUNT(CAST(.NULL. AS I)), SUM(CAST(.NULL. AS I)), AVG(CAST(.NULL. AS I)) ;
                        FROM ao_values INTO CURSOR ao_out
                    VerifyTable(1, "Typed NULLs retain their argument types", TRUE, {{0,NULL,NULL}})
                NEXT
                VAR rejected := Check.ThrowsAny<Error>({ =>
                    UPDATE ao_keys SET hit=(SELECT SUM(txt) FROM ao_values)
                })
                Check.Equal(1811u, rejected:SubCode)
                SELECT hit FROM ao_keys INTO CURSOR ao_out
                VerifyTable(1, "Failed aggregate leaves rows intact", TRUE, {{0}})
                SELECT COUNT(DISTINCT id), SUM(DISTINCT id), MIN(DISTINCT txt), MAX(DISTINCT txt) ;
                    FROM ao_values INTO CURSOR ao_out
                VerifyTable(1, "Independent DISTINCT aggregates", TRUE, {{2,3,"abc  ","abc  "}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD OrdinalValidation(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ao_values (id I)
                INSERT INTO ao_values VALUES (1)
                CREATE CURSOR ao_bad (marker I)
                INSERT INTO ao_bad VALUES (77)
                ExpectError("SELECT id FROM ao_values ORDER BY 0", 1808u)
                ExpectError("SELECT id FROM ao_values GROUP BY id ORDER BY 2", 1808u)
                ExpectError("SELECT id FROM ao_values GROUP BY 2", 1807u)
                ExpectError("SELECT SUM(id) FROM ao_values GROUP BY 1", 1846u)
                ExpectError("SELECT AVG(id) AS mean FROM ao_values GROUP BY mean", 1846u)
                DbSelectArea("ao_bad")
                VerifyTable(1, "Ordinary validation preserves the target", TRUE, {{77}})
                ExpectError("SELECT id FROM ao_values UNION ALL SELECT id FROM ao_values ORDER BY 2", 1808u)
                Check.False(Used("ao_bad"))
                ExpectError("SELECT id FROM ao_values UNION SELECT id FROM ao_values ORDER BY absent", 1806u)
                SELECT id FROM ao_values GROUP BY 1 ORDER BY 1 INTO CURSOR ao_out
                VerifyTable(1, "Valid ordinals", TRUE, {{1}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RowAndWrappedAggregates(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ao_rows (id I, txt C(5) NULL)
                FOR VAR pass := 0 TO 2
                    IF pass > 0
                        INSERT INTO ao_rows VALUES (pass,'abc')
                    ENDIF
                    FOREACH VAR term IN <STRING>{"COUNT(*) IS NULL", "id>0 OR COUNT(*)=1", "COUNT(DISTINCT id)=1"}
                        ExpectError("SELECT id FROM ao_rows WHERE " + term, 1300u)
                        Check.Equal(1300u, Check.ThrowsAny<Error>({ => __SqlUpdate("UPDATE ao_rows SET id=99 WHERE " + term) }):SubCode)
                        Check.Equal(1300u, Check.ThrowsAny<Error>({ => __SqlDelete("DELETE FROM ao_rows WHERE " + term) }):SubCode)
                    NEXT
                    ExpectError("SELECT a.id FROM ao_rows a JOIN ao_rows b ON COUNT(*)=1", 1300u)
                    ExpectError("SELECT id FROM ao_rows WHERE MAX(id)>0", 1229u)
                    Check.Equal(1300u, Check.ThrowsAny<Error>({ => __SqlUpdate("UPDATE ao_rows SET id=COUNT(*)") }):SubCode)
                    ExpectError("SELECT SUM(txt)+1 FROM ao_rows", 107u)
                    ExpectError("SELECT AVG(txt)+1 FROM ao_rows", 107u)
                    ExpectError("SELECT SUM(.NULL.)+1 FROM ao_rows", 107u)
                    SELECT COUNT(.NULL.)+1 FROM ao_rows INTO CURSOR ao_out
                    VerifyTable(1, "Wrapped NULL count", TRUE, {{1}})
                    IF pass == 2
                        ExpectError("SELECT NVL(SUM(txt),'xx') FROM ao_rows", 107u)
                        SELECT id FROM ao_rows GROUP BY id HAVING SUM(txt)='abc' ORDER BY 1 INTO CURSOR ao_out
                        VerifyTable(2, "Each group has one text input", TRUE, {{1},{2}})
                        ExpectError("SELECT COUNT(*) FROM ao_rows HAVING SUM(txt)='abc'", 107u)
                    ELSE
                        SELECT NVL(SUM(txt),'xx') FROM ao_rows INTO CURSOR ao_out
                        VerifyTable(1, "Wrapped total uses the first non-NULL input", TRUE, {{IIF(pass == 0,"xx   ","abc  ")}})
                        SELECT COUNT(*) FROM ao_rows HAVING SUM(txt)='abc' INTO CURSOR ao_out
                        VerifyTable((DWORD)pass, "Empty HAVING or first operand", TRUE)
                    ENDIF
                NEXT
                SELECT id FROM ao_rows WHERE .T. OR COUNT(id)>0 INTO CURSOR ao_out
                VerifyTable(2, "Unreached host call", TRUE)
                ExpectError("SELECT id FROM ao_rows WHERE COUNT(id)>0", 1u)
                ExpectError("SELECT id FROM ao_rows WHERE SUM(id)>0", 1u)
                SELECT id, DELETED() AS gone FROM ao_rows WHERE MAX(id,1)>0 AND id<=(SELECT COUNT(*) FROM ao_rows) ORDER BY 1 INTO CURSOR ao_out
                VerifyTable(2, "Scalar functions and nested aggregates remain valid", TRUE, {{1,FALSE},{2,FALSE}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD GroupedClauseErrors(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ao_values (id I, grp I, qty I)
                VAR sql := "SELECT grp,COUNT(*) AS hits FROM ao_values GROUP BY grp"
                FOR VAR pass := 1 TO 2
                    CREATE CURSOR ao_bad (marker I)
                    INSERT INTO ao_bad VALUES (77)
                    IF pass == 2
                        INSERT INTO ao_values VALUES (1,1,1)
                        INSERT INTO ao_values VALUES (2,1,2)
                        INSERT INTO ao_values VALUES (3,2,3)
                    ENDIF
                    FOREACH VAR ordering IN <STRING>{"qty","ao_values.qty","qty+1","ABS(qty)","grp,qty DESC","3"}
                        ExpectError(sql+" ORDER BY "+ordering, 1808u)
                    NEXT
                    ExpectError(sql+" ORDER BY missing", 1806u)
                    ExpectError(sql+" HAVING qty>0 ORDER BY id", 1803u)
                    ExpectError("SELECT grp,qty FROM ao_values GROUP BY grp ORDER BY id", 1807u)
                    ExpectError("SELECT COUNT(*) FROM ao_values ORDER BY qty", 1808u)
                    ExpectError("SELECT grp,MAX(id) AS qty FROM ao_values GROUP BY grp ORDER BY qty", 1808u)
                    DbSelectArea("ao_bad")
                    VerifyTable(1, "Grouped validation preserves the target", TRUE, {{77}})
                NEXT
                SELECT grp,MAX(id) AS qty FROM ao_values GROUP BY grp ORDER BY 2 DESC INTO CURSOR ao_out
                VerifyTable(2, "Ordinal takes the projected value", TRUE, {{2,3},{1,2}})
                SELECT grp,MAX(id) AS biggest FROM ao_values GROUP BY grp HAVING MAX(id)>0 ORDER BY biggest DESC INTO CURSOR ao_out
                VerifyTable(2, "Unambiguous alias remains valid", TRUE, {{2,3},{1,2}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
