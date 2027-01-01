USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS FunctionInferenceTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SamplingAcrossExecutions(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sample_meta (id I, flag L)
                INSERT INTO sample_meta VALUES (1, .T.)
                INSERT INTO sample_meta VALUES (2, .F.)
                DbGoTo(2)
                VAR sql := "SELECT UPPER(IIF(flag,'a','long')) AS label FROM sample_meta WHERE id=2 INTO CURSOR meta_out"
                __SqlSelect(sql)
                Check.Equal(1, (INT)DbStruct()[1,3])
                VerifyTable(1, sql, TRUE, {{"L"}})
                DbSelectArea("sample_meta")
                Check.Equal(2, (INT)RecNo())
                DbGoTo(1)
                FieldPut(2, FALSE)
                DbGoTo(2)
                __SqlSelect(sql)
                Check.Equal(4, (INT)DbStruct()[1,3])
                VerifyTable(1, sql, TRUE, {{"LONG"}})
                DbSelectArea("sample_meta")
                Check.Equal(2, (INT)RecNo())
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NarrowStr(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR str_src (id I, amount N(7,3) NULL)
                INSERT INTO str_src VALUES (1,1.23)
                INSERT INTO str_src VALUES (2,1.24)
                INSERT INTO str_src VALUES (3,-0.5)
                INSERT INTO str_src VALUES (4,9.95)
                INSERT INTO str_src VALUES (5,.NULL.)
                SELECT STR(amount,3,2), STR(123.95,4,2), STR(0.5,2,1) FROM str_src ORDER BY id INTO CURSOR str_out
                VerifySchemaColumn(DbStruct(),1,"C",3,0,TRUE)
                VerifySchemaColumn(DbStruct(),2,"C",4,0,FALSE)
                VerifySchemaColumn(DbStruct(),3,"C",2,0,FALSE)
                VerifyTable(5,"Narrow numeric text",TRUE,{{"1.2"," 124",".5"},{"1.2"," 124",".5"}, ;
                    {"-.5"," 124",".5"},{" 10"," 124",".5"},{NULL," 124",".5"}})
                SELECT STR(12345678901), STR(-12345678901,10,0), STR(999999999.99999,6,1), ;
                    STR(999999999.99999,6,2) FROM str_src WHERE id=1 INTO CURSOR str_out
                FOR VAR col := 1 TO 4
                    VerifySchemaColumn(DbStruct(),col,"C",IIF(col<=2,10,6),0,FALSE)
                NEXT
                VerifyTable(1,"Scientific notation and carry",TRUE,{{" 1.234E+10","-1.234E+10"," 1.E+9"," 9.E+8"}})
                SELECT MIN(STR(amount,3,2)), MAX(STR(amount,3,2)) FROM str_src INTO CURSOR str_out
                VerifyTable(1,"Text extrema after rounding",TRUE,{{" 10","1.2"}})
                SELECT DISTINCT STR(amount,3,2) AS label FROM str_src WHERE id<=2 INTO CURSOR str_out
                VerifyTable(1,"DISTINCT after rounding",TRUE,{{"1.2"}})
                SELECT STR(amount,3,2) AS label, COUNT(*) FROM str_src GROUP BY label HAVING COUNT(*)>1 INTO CURSOR str_out
                VerifyTable(1,"Grouped numeric text",TRUE,{{"1.2",2}})
                UPDATE str_src SET amount=0 WHERE STR(amount,3,2)=='1.2'
                Check.Equal(2,(INT)_TALLY)
                DELETE FROM str_src WHERE STR(amount,3,2)=='-.5'
                Check.Equal(1,(INT)_TALLY)
                SELECT id FROM str_src WHERE STR(amount,3,2)==' 10' INTO CURSOR str_out
                VerifyTable(1,"Comparison after carry",TRUE,{{4}})
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD VerifyArithmeticWidths(fields AS ARRAY) AS VOID
            VAR widths := <INT>{1,2,14,14,16,12,12,12,13,14,14,14,14,16}
            VAR scales := <INT>{0,0,2,2,2,0,0,1,2,2,2,2,2,4}
            FOR VAR j := 1 TO widths:Length
                VerifySchemaColumn(fields,j,"N",widths[j],scales[j],FALSE)
            NEXT
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConsumedArithmetic(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR math_src (id I, amount N(7,2))
                FOR VAR i := 1 TO 5
                    INSERT INTO math_src VALUES (i,1.25)
                NEXT
                VAR places := RuntimeState.Decimals
                TRY
                    RuntimeState.Decimals := 2u
                    FOREACH VAR predicate IN <STRING>{"id=1","id<0"}
                        __SqlSelect("SELECT 1/3, 1/3+0, id+1/3, 1.0/3+id, id*(1/2), id+4/2, id+6/(1+1), " + ;
                            "0.1^2, ABS(0.1^2), id+0.1^2, id+2^3, id+(1/3*1/3), id+(-1/3), id+1.23/7.00 " + ;
                            "FROM math_src WHERE " + predicate + " INTO CURSOR math_out")
                        VerifyArithmeticWidths(DbStruct())
                        IF predicate == "id=1"
                            VerifyTable(1,"Constant operands",TRUE,{{0,0,1.33,1.33,0.5,3,4,0,0.01,1.01,9,1.11,0.67,1.1757}})
                        ELSE
                            VerifyTable(0,"Empty arithmetic result",TRUE)
                        ENDIF
                    NEXT
                    SELECT DISTINCT id*(1/2) AS half FROM math_src ORDER BY 1 INTO CURSOR math_out
                    VerifyTable(5,"Distinct fractions",TRUE,{{0.5},{1},{1.5},{2},{2.5}})
                    SELECT TOP 1 id*(1/2) AS half FROM math_src ORDER BY half INTO CURSOR math_out
                    VerifyTable(1,"No artificial ties",TRUE,{{0.5}})
                    SELECT id FROM math_src WHERE id < (SELECT id+1/3 FROM math_src WHERE id=1) INTO CURSOR math_out
                    VerifyTable(1,"Scalar fraction",TRUE,{{1}})
                    SELECT SUM(id*(1/2)), SUM(1/3), MAX(1/3), AVG(1/3) FROM math_src WHERE id=1 INTO CURSOR math_out
                    VerifyTable(1,"Aggregate precision",TRUE,{{0.5,0,0,0.33}})
                    RuntimeState.Decimals := 4u
                    SELECT id+1/3, id+(1.2*2), id+1.2, id+0.1^2, id+CAST(1/3 AS N(5,1)) ;
                        FROM math_src WHERE id=1 INTO CURSOR math_out
                    VerifySchemaColumn(DbStruct(),2,"N",16,4,FALSE)
                    VerifySchemaColumn(DbStruct(),3,"N",13,1,FALSE)
                    VerifyTable(1,"Operand and explicit cast scales",TRUE,{{1.3333,3.4,2.2,1.01,1.3}})
                    SELECT AVG(amount), AVG(1/3), AVG(CAST(amount AS B(3))), SUM(1/3)+0 FROM math_src INTO CURSOR math_out
                    VerifySchemaColumn(DbStruct(),1,"N",16,4,TRUE)
                    VerifySchemaColumn(DbStruct(),3,"B",8,4,TRUE)
                    VerifyTable(1,"Aggregate decimals",TRUE,{{1.25,0.3333,1.25,1.6667}})
                    SELECT ABS(-1.0), ABS((1/2)*(1/2)), ABS((1+1)/2) FROM math_src WHERE id=1 INTO CURSOR math_out
                    VerifySchemaColumn(DbStruct(),1,"N",4,1,FALSE)
                    VerifySchemaColumn(DbStruct(),2,"N",8,4,FALSE)
                    VerifySchemaColumn(DbStruct(),3,"N",10,0,FALSE)
                    VerifyTable(1,"Compound arguments",TRUE,{{1,0.25,1}})
                    RuntimeState.Decimals := 0u
                    SELECT id+1/3, id+1.0/3, ABS(0.1^2) FROM math_src WHERE id=1 INTO CURSOR math_out
                    VerifyTable(1,"Literal scales",TRUE,{{1,1.3,0}})
                FINALLY
                    RuntimeState.Decimals := places
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD VerifyAbsoluteWidths(fields AS ARRAY) AS VOID
            VAR widths := <INT>{10,10,10,10,10,10,10,10,10,10,10,10,10,11,6,8,7,20,6,6,2,12,13,10,5,3,3,10}
            FOR VAR i := 1 TO widths:Length
                VerifySchemaColumn(fields,i,"N",widths[i],0,FALSE)
            NEXT
            VerifySchemaColumn(fields,29,"N",10,2,FALSE)
            VerifySchemaColumn(fields,30,"Y",8,4,FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AbsoluteWidths(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR abs_src (id I, small N(5), n9 N(9), n10 N(10), amount N(9,2), stamp T)
                INSERT INTO abs_src VALUES (2,2,2,2,1.25,{^2024-02-29 12:34:56})
                FOREACH VAR predicate IN <STRING>{"id=2","id<0"}
                    __SqlSelect("SELECT ABS(-id), ABS((id+1)*id), ABS(-INT(amount)), ABS(FLOOR(amount)), " + ;
                        "ABS(CEILING(amount)), ABS(SIGN(id)), ABS(MOD(id,3)), ABS(id%3), ABS(NVL(id,1)), " + ;
                        "ABS(IIF(id>0,id+1,0)), ABS(-ABS(id)), ABS(small), ABS(n9*id), ABS(-n10), " + ;
                        "ABS(CAST(id AS N(6))), ABS(-CAST(id AS N(7))), ABS(CAST(id AS F(7,0))), " + ;
                        "ABS(CAST(id AS B(0))), ABS(CAST(id AS N(5))+1), ABS(-ABS(CAST(id AS N(5)))), " + ;
                        "ABS(ROUND(1,0)), ABS(ROUND(id,0)), ABS(ROUND(id,0)+1), ABS(ROUND(amount,0)), " + ;
                        "ABS(YEAR(stamp)), ABS(MONTH(stamp)), ABS(DAY(stamp)), ABS(HOUR(stamp)), " + ;
                        "ABS(-amount), ABS(CAST(id AS Y)) FROM abs_src WHERE " + predicate + " INTO CURSOR abs_out")
                    VerifyAbsoluteWidths(DbStruct())
                    IF RecCount() > 0
                        VerifyTable(1,"Integer and declared numeric operands",TRUE, ;
                            {{2,6,1,1,2,1,2,2,2,3,2,2,4,2,2,2,2,2,3,2,1,2,3,1,2024,2,29,12,1.25,$2.00}})
                    ELSE
                        DbCloseArea()
                    ENDIF
                NEXT
                SELECT ABS(CAST(id AS N(6)))+1, ROUND(ABS(-id),0), ABS(SUM(id)) FROM abs_src GROUP BY id INTO CURSOR abs_out
                VerifySchemaColumn(DbStruct(),1,"N",7,0,FALSE)
                VerifySchemaColumn(DbStruct(),2,"N",11,0,FALSE)
                VerifySchemaColumn(DbStruct(),3,"N",10,0,TRUE)
                VerifyTable(1,"Widths consumed by outer expressions",TRUE,{{3,2,2}})
                SELECT ABS(CAST(id AS N(6))) AS n FROM abs_src WHERE id<0 ;
                    UNION ALL SELECT ABS(CAST(id AS N(7))) FROM abs_src INTO CURSOR abs_out
                VerifySchemaColumn(DbStruct(),1,"N",7,0,FALSE)
                VerifyTable(1,"UNION retains the wider declared type",TRUE,{{2}})
                VAR places := RuntimeState.Decimals
                TRY
                    RuntimeState.Decimals := 2u
                    SELECT ABS(7/2), ABS(6/2), ABS((7/2)*2), ROUND(7/2,1), 7/2 FROM abs_src INTO CURSOR abs_out
                    VAR schema := DbStruct()
                    VerifySchemaColumn(schema,1,"N",4,2,FALSE)
                    VerifySchemaColumn(schema,2,"N",10,0,FALSE)
                    VerifySchemaColumn(schema,3,"N",6,2,FALSE)
                    VerifySchemaColumn(schema,4,"N",5,1,FALSE)
                    VerifySchemaColumn(schema,5,"N",1,0,FALSE)
                    VerifyTable(1,"Numeric functions consume the quotient before projection",TRUE,{{3.5,3,7,3.5,4}})
                FINALLY
                    RuntimeState.Decimals := places
                END TRY
                Check.Equal(11u, Check.ThrowsAny<Error>({ =>
                    SELECT ABS('bad') FROM abs_src WHERE .F. INTO CURSOR abs_out
                }):SubCode)
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TextOperands(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR widths (id I, txt C(6))
                INSERT INTO widths VALUES (1,'abc')
                INSERT INTO widths VALUES (2,'abc')
                INSERT INTO widths VALUES (3,'abc')
                SELECT ''+'Z', SPACE(0)+'Z', LEFT(txt,0)+txt, RIGHT(txt,0)-'Z', ;
                    SUBSTR(txt,9,1)+'Z', LEFT(txt,id-1)+'Z', IIF(id=1,'','a')+'Z', ;
                    LEFT(txt,id-1)+'Z'+RIGHT(txt,id-1), REPLICATE('a',0)+'Z', ''+'' ;
                    FROM widths WHERE id=2 INTO CURSOR w_out
                VAR fields := DbStruct()
                FOR VAR i := 1 TO 10
                    VerifySchemaColumn(fields,i,"C",IIF(i==3,6,1),0,FALSE)
                NEXT
                VerifyTable(1,"Empty operands",TRUE,{{"Z","Z","abc","Z","Z","a","a","a","Z",""}})
                SELECT DISTINCT LEFT(txt,id-1)+'Z' AS label FROM widths ORDER BY 1 INTO CURSOR w_out
                VerifyTable(2,"Width before DISTINCT",TRUE,{{"Z"},{"a"}})
                SELECT LEFT(txt,id-1)+'Z' AS label FROM widths WHERE id<0 ;
                    UNION ALL SELECT 'ab' FROM widths WHERE id=1 INTO CURSOR w_out
                VerifySchemaColumn(DbStruct(),1,"C",2,0,FALSE)
                VerifyTable(1,"Union of independently sized arms",TRUE,{{"ab"}})
                SELECT a.id FROM widths a WHERE 'a' == (SELECT LEFT(b.txt,b.id)+'!' FROM widths b WHERE b.id=a.id) ;
                    ORDER BY 1 INTO CURSOR w_out
                VerifyTable(3,"Blank sample in a nested operand",TRUE,{{1},{2},{3}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TextProjectionLimits(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR bounds (id I, note M)
                INSERT INTO bounds VALUES (1,'abc')
                INSERT INTO bounds VALUES (2,REPLICATE('m',260))
                SELECT SPACE(254)+'AB', SPACE(253)+'AB', ''+SPACE(254), SPACE(200)-SPACE(56), ;
                    LEFT('ab',254)+LEFT('cd',254) FROM bounds WHERE .F. INTO CURSOR w_out
                FOR VAR i := 1 TO 5
                    VerifySchemaColumn(DbStruct(),i,"C",254,0,FALSE)
                NEXT
                DbCloseArea()
                SELECT REPLICATE('x',253)+'AB', LEFT(SPACE(254)+'AB',254), ;
                    CAST(SPACE(254)+'AB' AS M), CAST(SPACE(254)+'AB' AS C(254)), note ;
                    FROM bounds WHERE id=2 INTO CURSOR w_out
                Check.Equal(Replicate("x",253)+"A", (STRING)FieldGet(1))
                Check.Equal(254, ((STRING)FieldGet(2)):Length)
                Check.Equal(256, ((STRING)FieldGet(3)):Length)
                Check.Equal(254, ((STRING)FieldGet(4)):Length)
                Check.Equal(260, ((STRING)FieldGet(5)):Length)
                DbCloseArea()
                SELECT note+'x', UPPER(note), note+note FROM bounds WHERE id=1 INTO CURSOR w_out
                VerifySchemaColumn(DbStruct(),1,"C",4,0,FALSE)
                VerifySchemaColumn(DbStruct(),2,"C",3,0,FALSE)
                VerifySchemaColumn(DbStruct(),3,"C",6,0,FALSE)
                VerifyTable(1,"Computed Memo text",TRUE,{{"abcx","ABC","abcabc"}})
                FOREACH VAR expr IN <STRING>{"SPACE(254)+'AB'","SPACE(200)-SPACE(56)","SPACE(253)+SPACE(id+1)", ;
                    "UPPER(SPACE(254)+'AB')","note+'x'","LOWER(note)","SqlWideText(id)"}
                    Check.Equal(1903u, Check.ThrowsAny<Error>({ =>
                        __SqlSelect(i"SELECT {expr} AS val FROM bounds INTO CURSOR w_out")
                    }):SubCode)
                    Check.False(Used("w_out"))
                NEXT
                SELECT DISTINCT SPACE(254)+STR(id,1) AS label FROM bounds INTO CURSOR w_out
                VerifyTable(1,"Retry after overflow",TRUE,{{""}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ExpressionDefinitions(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR def_src (id I, txt C(6) NULL, n N(6,2))
                INSERT INTO def_src VALUES (1,'abc',1.25)
                INSERT INTO def_src VALUES (2,.NULL.,2.50)
                FOREACH VAR predicate IN <STRING>{"id>0","id<0"}
                    SELECT id+1 AS incval, ((n)) AS amount, LEFT(txt,3)+'!' AS label, ;
                        CAST(n AS B(5)) AS dbl, CAST(n AS Y) AS cashval, CAST(n AS F(8,3)) AS flt ;
                        FROM def_src WHERE &predicate ORDER BY id INTO CURSOR def_out
                    VAR fields := DbStruct()
                    VerifySchemaColumn(fields,1,"N",12,0,FALSE)
                    VerifySchemaColumn(fields,2,"N",6,2,FALSE)
                    VerifySchemaColumn(fields,3,"C",4,0,TRUE)
                    VerifySchemaColumn(fields,4,"B",8,5,FALSE)
                    VerifySchemaColumn(fields,5,"Y",8,4,FALSE)
                    VerifySchemaColumn(fields,6,"F",8,3,FALSE)
                    IF predicate == "id>0"
                        VerifyTable(2,"Expression definitions",TRUE,{{2,1.25,"abc!",1.25,1.25,1.25},{3,2.5,NULL,2.5,2.5,2.5}})
                    ELSE
                        Check.Equal(0,(INT)_TALLY)
                        DbCloseArea()
                    ENDIF
                NEXT
                SELECT d.label FROM (SELECT LEFT(txt,3)+'!' AS label FROM def_src WHERE id=1) d ;
                    UNION ALL SELECT LEFT(txt,2) FROM def_src WHERE id=2 INTO CURSOR def_out
                VerifySchemaColumn(DbStruct(),1,"C",4,0,TRUE)
                VerifyTable(2,"Derived and union output",TRUE,{{"abc!"},{NULL}})
                SELECT LEN((SELECT ALLTRIM(txt) FROM def_src WHERE id=1)) AS n ;
                    FROM def_src WHERE id=2 INTO CURSOR def_out
                VerifyTable(1,"Scalar keeps variable length",TRUE,{{3}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NestedInference(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sample_src (id I, txt C(6))
                INSERT INTO sample_src VALUES (1,'abc')
                INSERT INTO sample_src VALUES (2,'def')
                DbGoBottom()
                SELECT ROUND(1.23,SqlTopSortProbe(id))+0 AS n, ABS(ROUND(1.23,SqlTopSortProbe(id))) AS a, ;
                    IIF(SqlTopSortProbe(id)=1,'a','long')+'Z' AS label, ;
                    UPPER(IIF(SqlTopSortProbe(id)=1,'a','long')) AS shortval ;
                    FROM sample_src WHERE id=2 INTO CURSOR nested_out
                VerifyTable(1, "Nested function samples", TRUE, {{1.2,1.2,"lo","L"}})
                DbSelectArea("sample_src")
                Check.Equal(2, (INT)RecNo())
                SELECT ROUND(1.23,SqlTopSortProbe(id))+0 AS n FROM sample_src WHERE .F. INTO CURSOR nested_out
                Check.Equal(1, (INT)DbStruct()[1,4])
                DbCloseArea()
                CREATE CURSOR sample_tgt (id I, qty I)
                INSERT INTO sample_tgt VALUES (1,0)
                INSERT INTO sample_tgt VALUES (2,0)
                INSERT INTO sample_tgt VALUES (3,0)
                INSERT INTO sample_src VALUES (3,'xyz')
                SELECT a.id, (SELECT ROUND(1.23,b.id) FROM sample_src b WHERE b.id=a.id) AS plain, ;
                    (SELECT ROUND(1.23,b.id)+0 FROM sample_src b WHERE b.id=a.id) AS pluszero, ;
                    (SELECT ABS(ROUND(1.23,b.id)) FROM sample_src b WHERE b.id=a.id) AS wrapped, ;
                    (SELECT ROUND(1.23,b.id)*1 FROM sample_src b WHERE b.id=a.id) AS timesone ;
                    FROM sample_tgt a ORDER BY 1 INTO CURSOR nested_out
                VerifyTable(3, "Correlated blank sample", TRUE, {{1,1,1,1,1},{2,1,1,1,1},{3,1,1,1,1}})
                UPDATE sample_tgt SET qty=42 WHERE 1=(SELECT ROUND(1.23,b.id)+0 FROM sample_src b WHERE b.id=sample_tgt.id)
                Check.Equal(3, (INT)_TALLY)
                DELETE FROM sample_tgt WHERE 1.2=(SELECT ROUND(1.23,b.id)*1 FROM sample_src b WHERE b.id=sample_tgt.id)
                Check.Equal(0, (INT)_TALLY)
                SELECT qty FROM sample_tgt INTO CURSOR nested_out
                VerifyTable(3, "Nested projections control writes", TRUE, {{42},{42},{42}})
                DELETE FROM sample_tgt WHERE 1=(SELECT ABS(ROUND(1.23,b.id)) FROM sample_src b WHERE b.id=sample_tgt.id)
                Check.Equal(3, (INT)_TALLY)
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD MetadataCallbacks(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR cb_src (id I, txt C(6))
                INSERT INTO cb_src VALUES (1,"abc")
                INSERT INTO cb_src VALUES (2,"def")
                SqlSampleCalls := 0
                SELECT LEFT(txt,SqlSampleSize(id)) AS val FROM cb_src WHERE id=2 INTO CURSOR cb_out
                VerifySchemaColumn(DbStruct(),1,"C",1,0,TRUE)
                Check.Equal(3,SqlSampleCalls)
                VerifyTable(1,"Nullable inspection",TRUE,{{.NULL.}})
                SqlSampleCalls := 1
                Check.Equal(1890u,Check.ThrowsAny<Error>({ =>
                    SELECT LEFT(txt,SqlSampleSize(id)) AS val FROM cb_src WHERE id<0 INTO CURSOR cb_out
                }):SubCode)
                SqlSampleCalls := 3
                Check.Equal(1581u,Check.ThrowsAny<Error>({ =>
                    SELECT LEFT(txt,SqlSampleSize(id)) AS val FROM cb_src WHERE id=2 INTO CURSOR cb_out
                }):SubCode)
                FOREACH VAR clause IN <STRING>{""," NULL"," NOT NULL"}
                    SqlSampleCalls := 0
                    __SqlSelect("SELECT CAST(ABS(SqlSampleSize(id)) AS I"+clause+") AS val FROM cb_src WHERE id<0 INTO CURSOR cb_out")
                    Check.Equal(IIF(clause:Length==0,3,1),SqlSampleCalls)
                    VerifySchemaColumn(DbStruct(),1,"I",4,0,clause!=" NOT NULL")
                    DbCloseArea()
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DeferredConversion(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR late_src (id I)
                INSERT INTO late_src VALUES (1)
                INSERT INTO late_src VALUES (2)
                INSERT INTO late_src VALUES (3)
                PRIVATE shiftBy := 0
                FOREACH VAR suffix IN <STRING>{"", " ORDER BY val", " GROUP BY id ORDER BY 1"}
                    SqlSampleCalls := 0
                    __SqlSelect("SELECT DISTINCT SqlDeferredText(id+m.shiftBy) AS val FROM late_src"+suffix+" INTO CURSOR late_out")
                    Check.Equal(3,SqlSampleCalls)
                    VerifySchemaColumn(DbStruct(),1,"C",1,0,TRUE)
                    VerifyTable(2,"Convert before DISTINCT",TRUE,{{NULL},{"x"}})
                NEXT
                SELECT TOP 1 SqlDeferredText(id+m.shiftBy) AS val FROM late_src WHERE id>1 ORDER BY val INTO CURSOR late_out
                VerifyTable(2,"Projected ties",TRUE,{{"x"},{"x"}})
                SELECT SqlDeferredText(id+m.shiftBy) AS a, SqlDeferredText(id-1+m.shiftBy) AS b FROM late_src INTO CURSOR late_out
                VerifyTable(3,"Independent pending columns",TRUE,{{NULL,NULL},{"x",NULL},{"x","x"}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CharacterDimensions(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR dim_src (id I, txt C(6))
                INSERT INTO dim_src VALUES (1,"abc")
                INSERT INTO dim_src VALUES (2,"ab")
                SELECT LEFT(txt,ABS(id)), RIGHT(txt,INT(id)), PADR(txt,ABS(id)), ;
                    REPLICATE(ALLTRIM(txt),ABS(id)), LEFT(txt,LEN(ALLTRIM(txt))), ;
                    STRTRAN(UPPER(txt),'A','long') ;
                    FROM dim_src WHERE id<0 INTO CURSOR dim_out
                VerifySchemaColumn(DbStruct(),6,"C",9,0,FALSE)
                FOR VAR col := 1 TO 5
                    VerifySchemaColumn(DbStruct(),col,"C",IIF(col<=3,1,6),0,FALSE)
                NEXT
                DbCloseArea()
                FOREACH VAR expr IN <STRING>{"LEFT(txt,.NULL.)","STR(id,.NULL.)","SPACE(.NULL.)"}
                    Check.Equal(1890u,Check.ThrowsAny<Error>({ =>
                        __SqlSelect(i"SELECT {expr} FROM dim_src WHERE .F. INTO CURSOR dim_out")
                    }):SubCode)
                NEXT
                Check.Equal(11u,Check.ThrowsAny<Error>({ =>
                    SELECT STRTRAN(txt,'a','b',1,0) FROM dim_src WHERE .F. INTO CURSOR dim_out
                }):SubCode)
                SELECT DISTINCT LEFT(txt,ABS(id)) AS val FROM dim_src ORDER BY 1 INTO CURSOR dim_out
                VerifyTable(1,"First record sizing before DISTINCT",TRUE,{{"a"}})
                SELECT LEN((SELECT LEFT(i.txt,8) FROM dim_src i WHERE i.id=p.id)), ;
                    LEN((SELECT RIGHT(i.txt,0) FROM dim_src i WHERE i.id=p.id)), ;
                    LEN((SELECT SUBSTR(i.txt,9,1) FROM dim_src i WHERE i.id=p.id)), ;
                    LEN((SELECT PADR(i.txt,6-i.id) FROM dim_src i WHERE i.id=p.id)), ;
                    LEN((SELECT CAST(i.txt AS C(8)) FROM dim_src i WHERE i.id=p.id)) ;
                    FROM dim_src p ORDER BY p.id INTO CURSOR dim_out
                VerifyTable(2,"Preserve actual scalar lengths",TRUE,{{6,0,0,5,8},{6,0,0,4,8}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CharacterWidths(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sizes (id I, txt C(6), v V(4), note M)
                INSERT INTO sizes VALUES (1,"abc","abc","abcdef")
                INSERT INTO sizes VALUES (2,"ab","ab","ab")
                INSERT INTO sizes VALUES (3,"axy","axy","axy")
                INDEX ON id TAG byid DESCENDING
                DbGoTo(3)
                FOREACH VAR predicate IN <STRING>{"id=2","id<0"}
                    __SqlSelect("SELECT LEFT(txt,id) AS a, RIGHT(txt,2+id) AS b, SUBSTR(txt,id+1) AS c, " + ;
                        "SUBSTR(txt,1,id) AS d, SPACE(id+1) AS e, STR(id,id+2) AS f, PADR(txt,id) AS g, " + ;
                        "PADL(txt,id+2) AS h, PADC(txt,id+3) AS j, REPLICATE(ALLTRIM(txt),id) AS k, " + ;
                        "STUFF(txt,3,9,'X') AS l, STRTRAN(ALLTRIM(txt),'a','long') AS m, " + ;
                        "STRTRAN(txt,' ','xx',2,1) AS n, STRTRAN(txt,'ab','X') AS o, " + ;
                        "LEFT(v,8) AS p, SUBSTR(v,2) AS q, REPLICATE(note,2) AS r " + ;
                        "FROM sizes WHERE " + predicate + " INTO CURSOR fn_out")
                    VAR schema := DbStruct()
                    VAR i := 0
                    FOREACH VAR width IN <INT>{1,3,5,1,2,3,1,3,4,6,3,9,7,5,8,3,12}
                        i++
                        VerifySchemaColumn(schema,i,IIF(i==15 .OR. i==16,"V","C"),width,0,FALSE)
                    NEXT
                    DbCloseArea()
                NEXT
                Check.ThrowsAny<Error>({ =>
                    SELECT LEFT(txt,SqlDynamicThrowUdf(id)) AS unsafe FROM sizes WHERE id<0 INTO CURSOR fn_out
                })
                SELECT DISTINCT LEFT(txt,id) AS val FROM sizes WHERE id>1 ORDER BY val INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(),1,"C",1,0,FALSE)
                VerifyTable(1,"Truncate before DISTINCT",TRUE,{{"a"}})
                SELECT TOP 1 d.val FROM (SELECT SUBSTR(txt,1,id) AS val FROM sizes WHERE id>1) d ;
                    ORDER BY d.val INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(),1,"C",1,0,FALSE)
                VerifyTable(2,"TOP retains ties after projection",TRUE,{{"a"},{"a"}})
                SELECT MAX(PADR(txt,id)) AS val FROM sizes GROUP BY id ORDER BY id INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(),1,"C",1,0,TRUE)
                VerifyTable(3,"Grouped width",TRUE,{{"a"},{"a"},{"a"}})
                CREATE CURSOR dest (val C(6))
                INSERT INTO dest SELECT LEFT(txt,id) FROM sizes WHERE id=2
                SELECT val FROM dest UNION ALL SELECT LEFT(txt,id) FROM sizes WHERE id=3 INTO CURSOR fn_out
                VerifyTable(2,"Insert and union consume projected text",TRUE,{{"a"},{"a"}})
                SELECT LEN((SELECT LEFT(txt,id) FROM sizes WHERE id=2)) AS n FROM dest INTO CURSOR fn_out
                VerifyTable(1,"Scalar width",TRUE,{{1}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CharacterLimits(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR sizes (id I NULL, txt C(6))
                SELECT LEFT(txt,id), SUBSTR(txt,8), SPACE(0), REPLICATE(txt,0), SPACE(256) FROM sizes INTO CURSOR fn_out
                FOR VAR i := 1 TO 5
                    VerifySchemaColumn(DbStruct(),i,"C",IIF(i==5,254,1),0,i==1)
                NEXT
                DbCloseArea()
                INSERT INTO sizes VALUES (.NULL.,"abc")
                SELECT LEFT(txt,id), SUBSTR(txt,1,id), SPACE(id) FROM sizes INTO CURSOR fn_out
                FOR VAR i := 1 TO 3
                    VerifySchemaColumn(DbStruct(),i,"C",1,0,TRUE)
                NEXT
                VerifyTable(1,"NULL dimensions",TRUE,{{NULL,NULL,NULL}})
                FOREACH VAR expr IN <STRING>{"SPACE(-1)","PADL(txt,-1)","STR(id,238)","STR(id,5,-1)","REPLICATE(txt,-1)"}
                    VAR code := IIF(expr:StartsWith("STR"),1908u,IIF(expr:StartsWith("REP"),1903u,11u))
                    Check.Equal((DWORD)code, Check.ThrowsAny<Error>({ =>
                        __SqlSelect(i"SELECT {expr} FROM sizes WHERE .F. INTO CURSOR fn_out")
                    }):SubCode)
                NEXT
                FOREACH VAR expr IN <STRING>{"SPACE(16777185)","REPLICATE('aa',8388593)","PADL(txt,16777185)"}
                    Check.Equal((DWORD)IIF(expr:StartsWith("PAD"),11u,1903u), Check.ThrowsAny<Error>({ =>
                        __SqlSelect(i"SELECT {expr} FROM sizes WHERE .F. INTO CURSOR fn_out")
                    }):SubCode)
                NEXT
                FOREACH VAR expr IN <STRING>{"SPACE(256)","REPLICATE('ab',128)","PADL(txt,256)"}
                    Check.Equal(1903u, Check.ThrowsAny<Error>({ =>
                        __SqlSelect(i"SELECT {expr} FROM sizes INTO CURSOR fn_out")
                    }):SubCode)
                    Check.False(Used("fn_out"))
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NestedFields(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR fn_rows (id I, txt C(6), amount N(6,2), price Y, opt C(5) NULL)
                INSERT INTO fn_rows VALUES (1, "Ab", 1.25, $2.50, .NULL.)
                FOREACH VAR predicate IN <STRING>{"id < 0", "id = 1"}
                    SELECT LEFT(UPPER(txt), 254) AS ShortTxt, ;
                        REPLICATE('ab', 127) AS LastChar, REPLICATE('abc', 85) AS Capped, ;
                        ROUND(ABS(amount), 12) AS WideNum, ROUND(price, 2) AS MoneyVal, ;
                        ICASE(id = 1, IIF(id > 0, PADR('x', 3), 'hello'), id = 2, 'word', 'longest') AS WithDef, ;
                        ICASE(id = 1, .NULL., id = 2, 'word') AS NoDef, ;
                        IIF(id = 1, .NULL., .NULL.) AS NullOnly, ;
                        LOWER(NVL(opt, 'missing')) AS Coalesced ;
                        FROM fn_rows WHERE &predicate INTO CURSOR fn_out
                    VAR schema := DbStruct()
                    VerifySchemaColumn(schema, 1, "C", 254, 0, FALSE)
                    VerifySchemaColumn(schema, 2, "C", 254, 0, FALSE)
                    VerifySchemaColumn(schema, 3, "C", 254, 0, FALSE)
                    VerifySchemaColumn(schema, 4, "N", 17, 12, FALSE)
                    VerifySchemaColumn(schema, 5, "Y", 8, 4, FALSE)
                    VerifySchemaColumn(schema, 6, "C", 3, 0, FALSE)
                    VerifySchemaColumn(schema, 7, "C", 4, 0, TRUE)
                    VerifySchemaColumn(schema, 8, "L", 1, 0, TRUE)
                    VerifySchemaColumn(schema, 9, "C", 7, 0, TRUE)
                    Check.Equal(IIF(predicate == "id = 1", 1, 0), (INT)_TALLY)
                    IF !Eof()
                        Check.Equal("AB", AllTrim((STRING)FieldGet(1)))
                        Check.Equal(254, ((STRING)FieldGet(2)):Length)
                        Check.Equal(254, ((STRING)FieldGet(3)):Length)
                        Check.Equal(1.25d, Convert.ToDouble(FieldGet(4)))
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
                    LEFT('abc', id) AS DynSlice ;
                    FROM fn_rows WHERE id < 0 INTO CURSOR fn_out
                VAR schema := DbStruct()
                VerifySchemaColumn(schema, 1, "N", 20, 0, FALSE)
                VerifySchemaColumn(schema, 2, "N", 20, 12, FALSE)
                VerifySchemaColumn(schema, 3, "C", 1, 0, FALSE)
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

        PRIVATE STATIC METHOD VerifyNumericDimensions(schema AS ARRAY) AS VOID
            VAR widths := <INT>{10,17,20,11,4,14,13,20,20,10,12}
            VAR scales := <INT>{0,9,12,2,2,2,2,2,2,0,0}
            FOR VAR i := 1 TO widths:Length
                VerifySchemaColumn(schema,i,"N",widths[i],scales[i],FALSE)
            NEXT
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NumericDimensions(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR nums (id I, amount N(9,2))
                INSERT INTO nums VALUES (1,1.25)
                INSERT INTO nums VALUES (2,1.50)
                FOREACH VAR predicate IN <STRING>{"id=2","id<0"}
                    __SqlSelect("SELECT ROUND(amount,id-1), ROUND(amount,9), ROUND(amount,12), VAL('1.234567'), " + ;
                        "SQRT(2), SQRT(id), EXP(id), LOG(id), LOG10(id), ABS(id), -id " + ;
                        "FROM nums WHERE " + predicate + " INTO CURSOR fn_out")
                    VerifyNumericDimensions(DbStruct())
                    IF RecCount()>0
                        Check.Equal(2,Convert.ToInt32(FieldGet(1)))
                        Check.True(Math.Abs((REAL8)FieldGet(4) - 1.23) < 0.000001)
                    ENDIF
                    DbCloseArea()
                NEXT
                SELECT SQRT(id) AS n FROM nums WHERE id<0 UNION ALL SELECT CAST(1 AS N(5,2)) FROM nums WHERE id=1 INTO CURSOR fn_out
                VerifyTable(1,"Empty numeric arm",TRUE,{{1}})
                SELECT CAST(1 AS N(5,2)) AS n FROM nums WHERE id=1 UNION ALL SELECT SQRT(id) FROM nums WHERE id<0 INTO CURSOR fn_out
                VerifyTable(1,"Trailing empty numeric arm",TRUE,{{1}})
                VAR saved := RuntimeState.Decimals
                TRY
                    RuntimeState.Decimals := 4u
                    SELECT VAL('1.234567'), SQRT(amount), EXP(id), LOG10(amount), ROUND(amount,19), ;
                        ROUND(amount,-1), ABS(CAST(amount AS F(7,3))), ABS(CAST(amount AS B(3))) ;
                        FROM nums WHERE .F. INTO CURSOR fn_out
                    VAR fields := DbStruct()
                    VerifySchemaColumn(fields,1,"N",13,4,FALSE)
                    VerifySchemaColumn(fields,2,"N",11,4,FALSE)
                    VerifySchemaColumn(fields,3,"N",15,4,FALSE)
                    VerifySchemaColumn(fields,4,"N",20,4,FALSE)
                    VerifySchemaColumn(fields,5,"N",20,18,FALSE)
                    VerifySchemaColumn(fields,6,"N",10,0,FALSE)
                    VerifySchemaColumn(fields,7,"N",7,3,FALSE)
                    VerifySchemaColumn(fields,8,"N",20,3,FALSE)
                    DbCloseArea()
                FINALLY
                    RuntimeState.Decimals := saved
                END TRY
                SELECT DISTINCT ROUND(1.234567,id) AS val FROM nums INTO CURSOR fn_out
                VerifyTable(1,"Sampled scale",TRUE,{{1.2}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ProjectionRounding(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR scale_src (id I, qty I)
                INSERT INTO scale_src VALUES (1,0)
                INSERT INTO scale_src VALUES (2,0)
                SELECT CAST(1.005 AS N(7,2)), CAST(-1.005 AS F(7,2)), CAST(0.575 AS N(7,2)), ;
                    CAST(10.075 AS N(7,2)), CAST(1.0049949 AS N(7,2)), CAST(1.004995 AS N(7,2)), ;
                    CAST(-1.004995 AS N(7,2)), CAST(1.00499999 AS N(7,2)), ROUND(1.00499999,2) ;
                    FROM scale_src WHERE id=1 INTO CURSOR scale_out
                VerifyTable(1,"Guard digits at the projection boundary",TRUE,{{1.01,-1.01,0.58,10.08,1.00,1.01,-1.01,1.01,1.00}})
                SELECT CAST(0.4995 AS N(3,0)), CAST(1.04995 AS N(6,1)), CAST(-1.00004995 AS N(9,4)), ;
                    CAST(1.0000004995 AS N(10,6)), CAST(.NULL. AS N(7,2)) FROM scale_src WHERE id=1 INTO CURSOR scale_out
                VerifyTable(1,"Guard digits relative to scale",TRUE,{{1,1.1,-1.0001,1.000001,NULL}})
                SELECT DISTINCT CAST(IIF(id=1,1.005,1.01) AS N(7,2)) AS val FROM scale_src INTO CURSOR scale_out
                VerifyTable(1,"Distinct after rounding",TRUE,{{1.01}})
                SELECT CAST(1.005 AS N(7,2)) AS val FROM scale_src UNION SELECT CAST(1.01 AS N(7,2)) FROM scale_src INTO CURSOR scale_out
                VerifyTable(1,"Union after rounding",TRUE,{{1.01}})
                SELECT TOP 1 CAST(IIF(id=1,1.005,1.01) AS N(7,2)) AS val FROM scale_src ORDER BY val INTO CURSOR scale_out
                VerifyTable(2,"Top includes projected ties",TRUE,{{1.01},{1.01}})
                CREATE CURSOR scale_key (k I)
                INSERT INTO scale_key VALUES (1)
                UPDATE scale_src SET qty=42 WHERE 1.01=(SELECT CAST(1.005 AS N(7,2)) FROM scale_key)
                Check.Equal(2,(INT)_TALLY)
                DELETE FROM scale_src WHERE id=(SELECT CAST(1.005 AS N(7,2)) FROM scale_key)
                Check.Equal(0,(INT)_TALLY)
                SELECT qty FROM scale_src INTO CURSOR scale_out
                VerifyTable(2,"Scalar result controls writes",TRUE,{{42},{42}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NumericStringCounts(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR count_src (id I, txt C(3), n N(6,2) NULL, units N(4))
                INSERT INTO count_src VALUES (1,"abc",1.9,2)
                INSERT INTO count_src VALUES (2,"xyz",0.0,1)
                INSERT INTO count_src VALUES (3,"def",.NULL.,0)
                FOREACH VAR fox2 IN <LOGIC>{FALSE, TRUE}
                    RunWithFoxParenArrayAccess({ =>
                        SELECT LEFT(txt,n), RIGHT(txt,n), LEN(SPACE(n)), LEN(REPLICATE(txt,n)), ;
                            LEFT(txt,units), RIGHT(txt,1.9), LEFT(txt,id+0.0) FROM count_src ORDER BY id INTO CURSOR count_out
                        VerifyTable(3,"Numeric string counts",TRUE,{{"a","c",1,3,"ab","c","a"}, ;
                            {"","",0,0,"x","z","x"},{NULL,NULL,NULL,NULL,"","f","d"}})
                        SELECT id FROM count_src WHERE RIGHT(LEFT(txt,n),1.0)=='a' AND ;
                            REPLICATE(txt,n)==txt AND LEN(SPACE(n))=1 INTO CURSOR count_out
                        VerifyTable(1,"Nested numeric count predicates",TRUE,{{1}})
                        SELECT id, EMPTY(txt) FROM count_src WHERE EMPTY(LEFT(txt,units)) INTO CURSOR count_out
                        VerifyTable(1,"Empty slice",TRUE,{{3,FALSE}})
                    }, fox2)
                NEXT
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD RunWithStringOptions(work AS Action, disabled AS LOGIC, nullable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR options := ((XSharp.Runtime.MacroCompiler)RuntimeState.MacroCompiler):Options
                VAR previous := options:FoxNullableFunctions
                TRY
                    options:FoxNullableFunctions := nullable
                    Check.Equal(nullable, UsualType(Evaluate("STR(.NULL.)")) == (DWORD)__UsualType.Null)
                    work()
                    Check.Equal(nullable, options:FoxNullableFunctions)
                    Check.Equal(nullable, UsualType(Evaluate("STR(.NULL.)")) == (DWORD)__UsualType.Null)
                FINALLY
                    options:FoxNullableFunctions := previous
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE,FALSE), InlineData(FALSE,TRUE), InlineData(TRUE,FALSE), InlineData(TRUE,TRUE)];
        PUBLIC METHOD NullablePaddingAndStr(disabled AS LOGIC, nullable AS LOGIC) AS VOID
            RunWithStringOptions({ =>
                CREATE CURSOR pad_src (id I, txt C(1) NULL, width I NULL, fill C(1) NULL, places I NULL)
                INSERT INTO pad_src VALUES (1,"x",3,".",0)
                INSERT INTO pad_src VALUES (2,.NULL.,3,".",.NULL.)
                INSERT INTO pad_src VALUES (3,"y",.NULL.,"-",0)
                INSERT INTO pad_src VALUES (4,"z",3,.NULL.,0)
                FOREACH VAR fox2 IN <LOGIC>{FALSE, TRUE}
                    RunWithFoxParenArrayAccess({ =>
                        SELECT PADL(txt,3,"."), PADR(txt,width,"."), PADC(txt,3,fill), ;
                            STR(id,width), STR(id,3,places), PADL(STR(width,1),3,"0") ;
                            FROM pad_src ORDER BY id INTO CURSOR pad_out
                        VAR fields := DbStruct()
                        FOR VAR col := 1 TO 6
                            VerifySchemaColumn(fields,col,"C",3,0,TRUE)
                        NEXT
                        VerifyTable(4,"Nullable padding and formatting",TRUE,{{"..x","x..",".x.","  1","  1","003"}, ;
                            {NULL,NULL,NULL,"  2",NULL,"003"},{"..y",NULL,"-y-",NULL,"  3",NULL}, ;
                            {"..z","z..",NULL,"  4","  4","003"}})
                        SELECT id FROM pad_src WHERE ISNULL(PADC(txt,width,fill)) AND ;
                            ISNULL(STR(id,3,places)) INTO CURSOR pad_out
                        VerifyTable(1,"Nullable string predicates",TRUE,{{2}})
                    }, fox2)
                NEXT
            }, disabled, nullable)
            RETURN

        [Theory, InlineData(FALSE,FALSE), InlineData(FALSE,TRUE), InlineData(TRUE,FALSE), InlineData(TRUE,TRUE)];
        PUBLIC METHOD NullableFunctionFallback(disabled AS LOGIC, nullable AS LOGIC) AS VOID
            RunWithStringOptions({ =>
                CREATE CURSOR fallback_src (id I, n I NULL)
                INSERT INTO fallback_src VALUES (1,1)
                INSERT INTO fallback_src VALUES (2,.NULL.)
                VAR previous := RuntimeState.MacroCompiler
                VAR fallback := UnpreparedFunctions{previous}
                TRY
                    FOREACH VAR forceFallback IN <LOGIC>{FALSE,TRUE}
                        IF forceFallback
                            RuntimeState.MacroCompiler := fallback
                        ENDIF
                        SELECT PADL(STR(n,1),3,"0"), PADR("a",n+2,"."), PADC("a",n+2,".") ;
                            FROM fallback_src ORDER BY id INTO CURSOR fallback_out
                        VerifyTable(2,"Nullable function fallback",TRUE,{{"001","a..",".a."},{NULL,NULL,NULL}})
                        Check.Equal(1908u,Check.ThrowsAny<Error>({ =>
                            SELECT id FROM fallback_src WHERE ISNULL(STR(1,-1,n)) INTO CURSOR fallback_out
                        }):SubCode)
                    NEXT
                    Check.True(fallback:Rejected >= 4)
                FINALLY
                    RuntimeState.MacroCompiler := previous
                END TRY
            }, disabled, nullable)
            RETURN

        [Theory, InlineData(FALSE,FALSE), InlineData(FALSE,TRUE), InlineData(TRUE,FALSE), InlineData(TRUE,TRUE)];
        PUBLIC METHOD RuntimeStringNulls(disabled AS LOGIC, nullable AS LOGIC) AS VOID
            RunWithStringOptions({ =>
                CREATE CURSOR str_key (id I)
                INSERT INTO str_key VALUES (1)
                INSERT INTO str_key VALUES (2)
                CREATE CURSOR str_arg (id I, txt C(2) NULL, n I NULL, result C(4) NULL)
                INSERT INTO str_arg VALUES (1,"ab",2,"")
                SELECT k.id, RIGHT(LEFT(a.txt,2),1), PADL(a.txt,4,"."), PADR(a.txt,4,"."), ;
                    PADC(a.txt,4,"."), LEN(SPACE(a.n)) FROM str_key k LEFT JOIN str_arg a ;
                    ON k.id=a.id ORDER BY k.id INTO CURSOR str_out
                VerifyTable(2,"Outer join string arguments",TRUE,{{1,"b","..ab","ab..",".ab.",2}, ;
                    {2,NULL,NULL,NULL,NULL,NULL}})

                INSERT INTO str_arg VALUES (2,.NULL.,.NULL.,"")
                UPDATE str_arg SET result=PADL(LEFT(txt,n),4,".")
                Check.Equal(2,(INT)_TALLY)
                SELECT id, result FROM str_arg ORDER BY id INTO CURSOR str_out
                VerifyTable(2,"Nullable string assignment",TRUE,{{1,"..ab"},{2,NULL}})
                SELECT COUNT(RIGHT(txt,n)), MAX(PADR(txt,4,".")) FROM str_arg INTO CURSOR str_out
                VerifyTable(1,"Nullable aggregate operands",TRUE,{{1,"ab.."}})

                VAR calls := System.Collections.Generic.List<INT>{}
                DifferentialTests.Calls := calls
                TRY
                    SELECT id FROM str_arg WHERE ISNULL(PADL(.NULL.,SqlParityProbe(id), ;
                        SqlParityProbe(id+10))) INTO CURSOR str_out
                    VerifyTable(2,"NULL before invalid fill",TRUE,{{1},{2}})
                    Check.Equal("1,11,2,12",String.Join(",",calls))
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY
                DELETE FROM str_arg WHERE ISNULL(RIGHT(result,1))
                Check.Equal(1,(INT)_TALLY)
            }, disabled, nullable)
            RETURN

        [Theory, InlineData(FALSE,FALSE), InlineData(FALSE,TRUE), InlineData(TRUE,FALSE), InlineData(TRUE,TRUE)];
        PUBLIC METHOD NullStringDimensions(disabled AS LOGIC, nullable AS LOGIC) AS VOID
            RunWithStringOptions({ =>
                CREATE CURSOR fmt_rows (id I, txt C(6) NULL, n I NULL, w I NULL, d I NULL)
                INSERT INTO fmt_rows VALUES (1,.NULL.,.NULL.,-1,.NULL.)
                INSERT INTO fmt_rows VALUES (2,"abcdef",1,.NULL.,19)
                DbGoBottom()
                SELECT PADL(txt,9,"."), PADR(txt,3,"."), PADC(txt,8,"."), PADL("abc",4,.NULL.), ;
                    PADL(.NULL.,4), STR(n,3), STR(id,3,.NULL.) FROM fmt_rows ORDER BY id INTO CURSOR fmt_out
                VAR fields := DbStruct()
                FOR VAR col := 1 TO 7
                    VAR width := IIF(col<=3,6,IIF(col==5,1,3))
                    VerifySchemaColumn(fields,col,"C",width,0,TRUE)
                NEXT
                VerifyTable(2,"First physical NULL sets padding width",TRUE,{{NULL,NULL,NULL,NULL,NULL,NULL,NULL}, ;
                    {"...abc","abc",".abcde",NULL,NULL,"  1",NULL}})
                SELECT PADL(txt,9,".") FROM fmt_rows WHERE id=2 INTO CURSOR fmt_out
                VerifyTable(1,"Excluded NULL sample",TRUE,{{"...abc"}})
                SELECT PADL(txt,-1), PADC(txt,3,""), PADR("x",-1,.NULL.) FROM fmt_rows WHERE id=1 INTO CURSOR fmt_out
                VerifyTable(1,"NULL before invalid padding",TRUE,{{NULL,NULL,NULL}})
                SELECT id FROM fmt_rows WHERE ISNULL(STR(.NULL.,-1)) AND ISNULL(REPLICATE(.NULL.,-1)) ;
                    AND ISNULL(STR(1,.NULL.,19)) INTO CURSOR fmt_out
                VerifyTable(2,"Literal NULL precedes invalid dimensions",TRUE,{{1},{2}})
                FOREACH VAR expr IN <STRING>{"STR(.NULL.)","STR(.NULL.,3)","STR(1,.NULL.)","REPLICATE(.NULL.,1)", ;
                    "LEFT(.NULL.,1)","RIGHT(txt,.NULL.)","SPACE(.NULL.)"}
                    Check.Equal(1890u,Check.ThrowsAny<Error>({ =>
                        __SqlSelect(i"SELECT {expr} FROM fmt_rows WHERE .F. INTO CURSOR fmt_out")
                    }):SubCode)
                    Check.False(Used("fmt_out"))
                NEXT
                FOREACH VAR expr IN <STRING>{"STR(n,-1)","STR(n,3,19)","STR(id,w,d)","STR(1,-1,.NULL.)", ;
                    "REPLICATE(txt,-1)","REPLICATE(txt,2796198)","PADL('x',2,'')","PADR(.T.,3)","PADC('x',2,1)"}
                    VAR code := IIF(expr:StartsWith("STR"),1908u,IIF(expr:StartsWith("REP"),1903u,11u))
                    FOREACH VAR sql IN <STRING>{i"SELECT {expr} FROM fmt_rows WHERE .F.", ;
                        i"SELECT id FROM fmt_rows WHERE ISNULL({expr})"}
                        _TALLY := 77
                        Check.Equal((DWORD)code,Check.ThrowsAny<Error>({ => __SqlSelect(sql+" INTO CURSOR fmt_out") }):SubCode)
                        Check.Equal(77,(INT)_TALLY)
                        Check.False(Used("fmt_out"))
                    NEXT
                NEXT
                Check.Equal(1908u,Check.ThrowsAny<Error>({ =>
                    UPDATE fmt_rows SET txt=STR(id,3,IIF(id=1,0,d))
                }):SubCode)
                SELECT id, txt FROM fmt_rows ORDER BY id INTO CURSOR fmt_out
                VerifyTable(2,"UPDATE stops at the invalid format",TRUE,{{1,"  1"},{2,"abcdef"}})
            }, disabled, nullable)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD HostStringArguments(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR arg_src (id I, txt C(6), qty I)
                INSERT INTO arg_src VALUES (1,"abc",0)
                INSERT INTO arg_src VALUES (2,"az",0)
                SELECT LEN(LEFT(txt,AT('z',txt)-1)), LEN(RIGHT(txt,AT('z',txt)-1)), ;
                    LEN(SUBSTR(txt,AT('z',txt),2)) FROM arg_src ORDER BY id INTO CURSOR arg_out
                VerifyTable(2,"Missing delimiter",TRUE,{{0,0,0},{1,1,2}})
                SELECT REPLICATE('',-1) FROM arg_src WHERE id=1 INTO CURSOR arg_out
                VerifyTable(1,"Empty input",TRUE,{{""}})
                FOREACH VAR expr IN <STRING>{"PADL(txt,LEN(txt)-9)","PADR(txt,LEN(txt)-9)","PADC(txt,LEN(txt)-9)", ;
                    "PADL(txt,3-2*id)","SPACE(3-2*id)","REPLICATE(txt,3-2*id)", ;
                    "STR(id,3-2*id)","STRTRAN(txt,'a','b',2-id)"}
                    VAR code := IIF(expr:StartsWith("STR("),1908u,IIF(expr:StartsWith("REP"),1903u,11u))
                    Check.Equal((DWORD)code, Check.ThrowsAny<Error>({ =>
                        __SqlSelect(i"SELECT {expr} FROM arg_src INTO CURSOR arg_out")
                    }):SubCode)
                    Check.False(Used("arg_out"))
                NEXT
                UPDATE arg_src SET qty=1 WHERE LEN(LEFT(txt,AT('z',txt)-1))=0
                Check.Equal(1,(INT)_TALLY)
                DELETE FROM arg_src WHERE LEN(SUBSTR(txt,AT('z',txt),2))=0
                Check.Equal(1,(INT)_TALLY)
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD NumericWidths(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR amounts (id I, amount N(9,2) NULL, price Y, txt C(3))
                LOCAL priceValue := (CURRENCY)(-2.25m) AS CURRENCY
                INSERT INTO amounts VALUES (1,-13.75,priceValue,"A")
                INSERT INTO amounts VALUES (2,.NULL.,$0.00,"B")
                FOREACH VAR predicate IN <STRING>{"id>0","id<0"}
                    SELECT ASC(txt), FLOOR(amount), INT(amount), INT(id), INT(-1.23), INT(price), ;
                        INT(CAST(amount AS F(7,2))), INT(CAST(amount AS B(3))), ;
                        FLOOR(price), CEILING(price), amount-amount, 1-2, INT(amount+0.25) ;
                        FROM amounts WHERE &predicate ORDER BY id INTO CURSOR fn_out
                    VAR schema := DbStruct()
                    VerifySchemaColumn(schema,1,"N",4,0,FALSE)
                    VerifySchemaColumn(schema,2,"N",20,0,TRUE)
                    VerifySchemaColumn(schema,3,"N",9,0,TRUE)
                    VerifySchemaColumn(schema,4,"N",11,0,FALSE)
                    VerifySchemaColumn(schema,5,"N",5,0,FALSE)
                    VerifySchemaColumn(schema,6,"Y",8,4,FALSE)
                    VerifySchemaColumn(schema,7,"N",7,0,TRUE)
                    VerifySchemaColumn(schema,8,"N",20,0,TRUE)
                    VerifySchemaColumn(schema,9,"Y",8,4,FALSE)
                    VerifySchemaColumn(schema,10,"Y",8,4,FALSE)
                    VerifySchemaColumn(schema,11,"N",10,2,TRUE)
                    VerifySchemaColumn(schema,12,"N",3,0,FALSE)
                    VerifySchemaColumn(schema,13,"N",10,0,TRUE)
                    IF predicate == "id>0"
                        VerifyTable(2,"Scalar operand widths",TRUE, ;
                            {{65,-14,-13,1,-1,-2,-13,-13,-2,-3,0,-1,-13},{66,NULL,NULL,2,-1,0,NULL,NULL,0,0,NULL,-1,NULL}})
                    ELSE
                        Check.Equal(0,(INT)_TALLY)
                        DbCloseArea()
                    ENDIF
                NEXT
                SELECT INT(amount) AS val FROM amounts WHERE id=1 UNION ALL SELECT INT(-1.23) FROM amounts WHERE id=2 INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(),1,"N",9,0,TRUE)
                VerifyTable(2,"Widen truncated numbers",TRUE,{{-13},{-1}})
                FOREACH VAR expr IN <STRING>{"ASC(1)","FLOOR('bad')","INT('bad')"}
                    Check.Equal(11u, Check.ThrowsAny<Error>({ =>
                        __SqlSelect(i"SELECT {expr} FROM amounts WHERE .F. INTO CURSOR fn_out")
                    }):SubCode)
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AggregateWidths(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR amounts (id I, amount N(9,2) NULL)
                INSERT INTO amounts VALUES (1,1.25)
                INSERT INTO amounts VALUES (2,1.50)
                INSERT INTO amounts VALUES (3,.NULL.)
                SELECT AVG(amount), AVG(amount)+0, AVG(amount)/2, SUM(amount)+0, MAX(amount)-MIN(amount), ;
                    MAX(id)-MIN(id), 1-COUNT(*), ABS(AVG(amount)), INT(AVG(amount)), -AVG(amount), ;
                    MIN(CAST(amount AS F(7,3)))+1, AVG(CAST(amount AS N(6,0)))+1 FROM amounts INTO CURSOR fn_out
                VAR schema := DbStruct()
                VerifySchemaColumn(schema,1,"N",16,2,TRUE)
                VerifySchemaColumn(schema,2,"N",14,2,TRUE)
                VerifySchemaColumn(schema,3,"N",15,4,TRUE)
                VerifySchemaColumn(schema,4,"N",14,2,TRUE)
                VerifySchemaColumn(schema,5,"N",14,2,TRUE)
                VerifySchemaColumn(schema,6,"N",11,0,TRUE)
                VerifySchemaColumn(schema,7,"N",11,0,FALSE)
                VerifySchemaColumn(schema,8,"N",13,2,TRUE)
                VerifySchemaColumn(schema,9,"N",13,0,TRUE)
                VerifySchemaColumn(schema,10,"N",14,2,TRUE)
                VerifySchemaColumn(schema,11,"N",15,3,TRUE)
                VerifySchemaColumn(schema,12,"N",11,0,TRUE)
                VerifyTable(1,"Aggregate arithmetic precedes projection",TRUE,{{1.38,1.38,0.6875,2.75,0.25,2,-2,1.38,1,-1.38,2.25}})
                SELECT d.val FROM (SELECT AVG(amount)/2 AS val FROM amounts GROUP BY id) d INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(),1,"N",15,4,TRUE)
                Check.Equal(3,(INT)_TALLY)
                DbCloseArea()
                SELECT (SELECT SUM(amount)+0 FROM amounts WHERE id<0) AS val FROM amounts WHERE id=1 INTO CURSOR fn_out
                VerifySchemaColumn(DbStruct(),1,"N",14,2,TRUE)
                VerifyTable(1,"Empty aggregate expression",TRUE,{{NULL}})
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
                VerifySchemaColumn(fields, 1, "N", 11, 0, FALSE)
                VerifySchemaColumn(fields, 2, "N", 3, 0, TRUE)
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

    // Reject prepared calls only. The row-time compiler still accepts their literal arguments.
    INTERNAL CLASS UnpreparedFunctions IMPLEMENTS IMacroCompiler
        PRIVATE inner AS IMacroCompiler
        INTERNAL Rejected AS INT

        CONSTRUCTOR(compiler AS IMacroCompiler)
            SELF:inner := compiler

        METHOD Compile(source AS STRING, quotes AS LOGIC, module AS System.Reflection.Module, ;
            isBlock OUT LOGIC, addsMemVars OUT LOGIC) AS ICodeblock
            IF source:StartsWith("{|__sqlArg") .AND. source:Contains("Nullable(")
                SELF:Rejected++
                THROW InvalidOperationException{}
            ENDIF
            RETURN SELF:inner:Compile(source, quotes, module, OUT isBlock, OUT addsMemVars)
    END CLASS
END NAMESPACE

GLOBAL SqlSampleCalls AS INT

FUNCTION SqlSampleSize(id AS INT) AS USUAL
    SqlSampleCalls++
    IF SqlSampleCalls==2 .OR. id==2
        RETURN .NULL.
    ENDIF
    RETURN id

FUNCTION SqlDeferredText(id AS INT) AS USUAL
    SqlSampleCalls++
    IF id<2
        RETURN .NULL.
    ENDIF
    RETURN Replicate("x",(DWORD)(id-1))

FUNCTION SqlWideText(id AS INT) AS STRING
    RETURN Replicate("x", 254+id)
