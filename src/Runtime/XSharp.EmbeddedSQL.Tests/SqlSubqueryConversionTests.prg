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
        PUBLIC METHOD ComputedNumbers(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                FOREACH VAR operand IN <STRING>{"2^40","EXP(25)","MAX(EXP(25))","MIN(2^40)"}
                    VAR innerSql := "SELECT " + operand + " FROM cv_src"
                    __SqlSelect("SELECT id FROM cv_rows WHERE 0 < (" + innerSql + ") ORDER BY id INTO CURSOR cv_out")
                    VerifyTable(3,operand,TRUE,{{1},{2},{3}})
                    __SqlSelect("SELECT p.id FROM cv_rows p WHERE 0 < (" + innerSql + " WHERE cv_src.id=p.id) INTO CURSOR cv_out")
                    VerifyTable(1,"Correlated " + operand,TRUE,{{1}})
                    FOREACH VAR op IN <STRING>{"< ANY","< ALL"}
                        __SqlSelect("SELECT id FROM cv_rows WHERE id=2 AND 0 " + op + " (" + innerSql + ") INTO CURSOR cv_out")
                        VerifyTable(1,op + operand,TRUE,{{2}})
                    NEXT
                NEXT
                SELECT id FROM cv_rows WHERE 2^40 IN (SELECT 2^40 FROM cv_src UNION ALL ;
                    SELECT -(2^40) FROM cv_src) AND id=1 INTO CURSOR cv_out
                VerifyTable(1,"Streaming and buffered UNION ALL",TRUE,{{1}})
                SELECT id FROM cv_rows WHERE 0 < (SELECT 2^40 FROM cv_src UNION ;
                    SELECT 2^40 FROM cv_src) AND id=3 INTO CURSOR cv_out
                VerifyTable(1,"Deduplicated scalar",TRUE,{{3}})
                SELECT id FROM cv_src WHERE 0 < (SELECT DISTINCT 2^40 FROM cv_rows) AND ;
                    0 > (SELECT TOP 1 -(2^40) AS val FROM cv_rows ORDER BY id) INTO CURSOR cv_out
                VerifyTable(1,"Cardinality after DISTINCT and TOP",TRUE,{{1}})
                SELECT ISNULL((SELECT EXP(25) FROM cv_rows WHERE id=9)), ;
                    ISNULL((SELECT MAX(EXP(25)) FROM cv_rows WHERE id=9)) FROM cv_src INTO CURSOR cv_out
                VerifyTable(1,"Empty scalar and NULL aggregate",TRUE,{{TRUE,TRUE}})
                Check.Equal(1860u,Check.ThrowsAny<Error>({ =>
                    SELECT id FROM cv_src WHERE 0 < (SELECT 2^40 FROM cv_rows) INTO CURSOR cv_out
                }):SubCode)
                Check.False(Used("cv_out"))
                UPDATE cv_rows SET hit=1 WHERE 0 < (SELECT EXP(25) FROM cv_src WHERE cv_src.id=cv_rows.id)
                Check.Equal(1,(INT)_TALLY)
                DELETE FROM cv_rows WHERE id=2 AND 0 < (SELECT MAX(2^40) FROM cv_src)
                Check.Equal(1,(INT)_TALLY)
                SELECT id,hit,DELETED() FROM cv_rows ORDER BY id INTO CURSOR cv_out
                VerifyTable(3,"DML predicates",TRUE,{{1,1,FALSE},{2,0,TRUE},{3,0,FALSE}})
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NumericStorageErrors(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                FOREACH VAR sql IN <STRING>{"SELECT 2^40 FROM cv_src", ;
                    "SELECT id FROM cv_rows WHERE 0<(SELECT CAST(2^40 AS N(11)) FROM cv_src)", ;
                    "SELECT id FROM cv_rows WHERE 0<(SELECT MAX(CAST(2^40 AS N(11))) FROM cv_src)", ;
                    "SELECT id FROM cv_rows WHERE 0<(SELECT CAST(2^40 AS N(11)) FROM cv_src UNION SELECT 0 FROM cv_src)"}
                    _TALLY := 77
                    Check.ThrowsAny<XSharp.RDD.RddError>({ => __SqlSelect(sql+" INTO CURSOR cv_out") })
                    Check.False(Used("cv_out"))
                    Check.Equal(77,(INT)_TALLY)
                NEXT
                Check.ThrowsAny<XSharp.RDD.RddError>({ =>
                    UPDATE cv_rows SET hit=1 WHERE 0 < (SELECT CAST(2^40 AS N(11)) FROM cv_src)
                })
                Check.ThrowsAny<XSharp.RDD.RddError>({ =>
                    DELETE FROM cv_rows WHERE 0 < (SELECT CAST(2^40 AS N(11)) FROM cv_src)
                })
                SELECT hit,DELETED() FROM cv_rows WHERE 0 < (SELECT 2^40 FROM cv_src) INTO CURSOR cv_out
                VerifyTable(3,"Retry after failed writes",TRUE,{{0,FALSE},{0,FALSE},{0,FALSE}})
            })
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
                VerifyTable(1, "Leading Double retains precision and leading Numeric applies its scale", TRUE, {{14,FALSE,TRUE}})
                SELECT CAST(1.40 AS B(0)) AS val, 1 AS pos FROM cv_dbl UNION ALL ;
                    SELECT CAST(1 AS N(6,0)), 2 FROM cv_dbl ORDER BY val,pos INTO CURSOR cv_out
                VerifyTable(2, "Double precision precedes ordering", TRUE, {{1,2},{1.4,1}})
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

        PRIVATE STATIC INITONLY NumericFields := <STRING>{"ni","zn","nf","nb","ny"} AS STRING[]
        PRIVATE STATIC INITONLY UnionTypes := <STRING>{"INFBY","NNNN-","FFFF-","BBBB-","Y---Y"} AS STRING[]
        PRIVATE STATIC INITONLY UnionWidths := <INT>{4,11,11,8,8, 11,8,10,20,0, 11,10,10,20,0, 8,8,8,8,0, 8,0,0,0,8} AS INT[]
        PRIVATE STATIC INITONLY NumericScales := <INT>{0,3,4,5,4} AS INT[]

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UnionNumericTypes(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR cv_types (ni I, zn N(8,3) NULL, nf F(10,4), nb B(5), ny Y)
                INSERT INTO cv_types VALUES (1,1.234,1.2345,1.23456,$1.2345)
                FOR VAR i := 1 TO NumericFields:Length
                    FOR VAR j := 1 TO NumericFields:Length
                        VAR sql := "SELECT " + NumericFields[i] + " FROM cv_types UNION ALL SELECT " + NumericFields[j] + " FROM cv_types INTO CURSOR cv_out"
                        VAR code := UnionTypes[i]:Substring(j-1, 1)
                        IF code == "-"
                            Check.Equal(1851u, Check.ThrowsAny<Error>({ => __SqlSelect(sql) }):SubCode)
                        ELSE
                            __SqlSelect(sql)
                            VerifySchemaColumn(DbStruct(), 1, code, UnionWidths[(i-1)*5+j], Math.Max(NumericScales[i],NumericScales[j]), i==2 .OR. j==2)
                            Check.Equal(2, (INT)_TALLY)
                        ENDIF
                    NEXT
                NEXT
                FOREACH VAR projection IN <STRING>{"ni,ny","zn","nb","nf","'text'"}
                    VAR sql := "SELECT ny FROM cv_types WHERE .F. UNION SELECT " + projection + " FROM cv_types WHERE .F. INTO CURSOR cv_bad"
                    Check.Equal(1851u, Check.ThrowsAny<Error>({ => __SqlSelect(sql) }):SubCode)
                    Check.False(Used("cv_bad"))
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UnionConversions(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR cv_scale (n1 N(6,0), b1 B(0), n2 N(6,2))
                INSERT INTO cv_scale VALUES (1,1.40,1.25)
                SELECT n1 FROM cv_scale UNION SELECT b1 FROM cv_scale INTO CURSOR cv_out
                VerifyTable(1, "Round before distinct", TRUE, {{1}})
                SELECT b1 FROM cv_scale UNION SELECT n1 FROM cv_scale ORDER BY 1 INTO CURSOR cv_out
                VerifyTable(2, "Double retains precision", TRUE, {{1},{1.4}})
                SELECT n1 FROM cv_scale UNION ALL SELECT b1 FROM cv_scale UNION ALL SELECT n2 FROM cv_scale INTO CURSOR cv_all
                VerifySchemaColumn(DbStruct(), 1, "N", 20, 2, FALSE)
                VerifyTable(3, "Intermediate scale survives final widening", TRUE, {{1},{1},{1.25}})
                SELECT n1 FROM cv_scale UNION SELECT b1 FROM cv_scale UNION ALL SELECT n1 FROM cv_scale INTO CURSOR cv_out
                VerifyTable(2, "Only the first merge removes duplicates", TRUE, {{1},{1}})
                SELECT n1 FROM cv_scale UNION ALL SELECT b1 FROM cv_scale UNION SELECT n2 FROM cv_scale ORDER BY 1 INTO CURSOR cv_out
                VerifyTable(2, "Distinct after widening", TRUE, {{1},{1.25}})
                SELECT n1 FROM cv_scale UNION SELECT n1 FROM cv_scale UNION SELECT b1 FROM cv_scale UNION SELECT n2 FROM cv_scale INTO CURSOR cv_out
                VerifyTable(2, "Rebuild distinct keys across width and scale changes", TRUE, {{1},{1.25}})
                SELECT (SELECT a.n1 FROM cv_scale a WHERE a.n1=p.n1 UNION SELECT b1 FROM cv_scale) AS val FROM cv_scale p INTO CURSOR cv_out
                VerifyTable(1, "Correlated scalar counts rows after conversion", TRUE, {{1}})
                SELECT CAST(v AS N(9,5)) FROM (SELECT CAST(1.23451 AS B) AS v FROM cv_scale UNION ALL ;
                    SELECT 1.23 FROM cv_scale) u WHERE v>1.23 INTO CURSOR cv_out
                VerifyTable(1, "Derived table retains Double precision", TRUE, {{1.23451}})
                CREATE CURSOR cv_dest (val N(10,5))
                INSERT INTO cv_dest SELECT b1 FROM cv_scale UNION ALL SELECT n1 FROM cv_scale
                SELECT val FROM cv_dest ORDER BY val INTO CURSOR cv_out
                VerifyTable(2, "Insert preserves Double values", TRUE, {{1},{1.4}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UnionLargeFields(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR cv_mixed (txt C(3), rawtxt C(4) NOCPTRANS, vtxt V(6) NULL, note M, binval Q(5), blobval W, obj G)
                APPEND BLANK
                SELECT vtxt FROM cv_mixed UNION ALL SELECT rawtxt FROM cv_mixed INTO CURSOR cv_out
                VAR schema := DbStruct()
                VerifySchemaColumn(schema, 1, "V", 6, 0, TRUE)
                Check.True(((LONG)((ARRAY)schema[1])[6] & (LONG)XSharp.RDD.Enums.DBFFieldFlags.Binary) != 0)
                SELECT txt FROM cv_mixed UNION ALL SELECT note FROM cv_mixed INTO CURSOR cv_out
                VerifySchemaColumn(DbStruct(), 1, "M", 4, 0, FALSE)
                SELECT binval FROM cv_mixed WHERE .F. UNION ALL SELECT blobval FROM cv_mixed WHERE .F. INTO CURSOR cv_out
                VerifySchemaColumn(DbStruct(), 1, "W", 4, 0, FALSE)
                SELECT obj FROM cv_mixed WHERE .F. UNION ALL SELECT obj FROM cv_mixed WHERE .F. INTO CURSOR cv_out
                VerifySchemaColumn(DbStruct(), 1, "G", 4, 0, FALSE)
                FOREACH VAR column IN <STRING>{"note","obj","blobval"}
                    VAR sql := "SELECT " + column + " FROM cv_mixed WHERE .F. UNION SELECT " + column + " FROM cv_mixed WHERE .F. INTO CURSOR cv_bad"
                    Check.Equal(34u, Check.ThrowsAny<Error>({ => __SqlSelect(sql) }):SubCode)
                    Check.False(Used("cv_bad"))
                NEXT
                Check.Equal(1851u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT txt FROM cv_mixed UNION SELECT binval FROM cv_mixed INTO CURSOR cv_bad") }):SubCode)
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
