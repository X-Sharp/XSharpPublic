USING System
USING System.Collections.Generic
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlExpressionParityTests
        PRIVATE CONST Guarded := "IIF(a.id = 1, 0, 1 / (a.id - 1))" AS STRING

        [Fact];
        PUBLIC METHOD FoxProCompilerOptions() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR text := "abc"
                VAR prefix := "ab"
                LOCAL fraction := 1.9 AS USUAL
                VAR literal := 1.25
                VAR choose := text:Length == 3
                Check.Equal(1, (INT)IIF(choose, 1, text))
                Check.Equal(text, (STRING)IIF(!choose, 1, text))
                Check.Equal(1, (INT)fraction)
                Check.Equal(1.5d, (REAL8)(1 + 1 / 2))
                Check.Equal(TYPEOF(FLOAT), literal:GetType())
                VAR exact := RuntimeState.GetValue<LOGIC>(Set.Exact)
                TRY
                    RuntimeState.SetValue(Set.Exact, FALSE)
                    Check.False(text > prefix)
                    Check.True(text = prefix)
                    Check.False(text == prefix)
                FINALLY
                    RuntimeState.SetValue(Set.Exact, exact)
                END TRY
            }, FALSE)
            RETURN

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
                    Check.Equal("1,1,1,10,20,31,31,31,40,51,51,60,70," + "1,10,31,40,2,20,32,52,60", String.Join(",", DifferentialTests.Calls))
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
        PUBLIC METHOD CastValues(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR xp_cast (id I, qty N(8,4) NULL)
                INSERT INTO xp_cast VALUES (1, 1.25)
                INSERT INTO xp_cast VALUES (2, 2.75)
                INSERT INTO xp_cast VALUES (3, .NULL.)
                SELECT id, CAST(qty AS N(6)), CAST(qty AS N(6,0)), CAST(qty AS F(6,1)), ;
                    CAST(qty AS B(0)), CAST(qty AS N(6,1)) + 0.0000, CAST(qty AS F(6,0)) + 0.0000 ;
                    FROM xp_cast ORDER BY id INTO CURSOR xp_out
                VerifyTable(3, "Only projected numeric and float values take the declared scale", TRUE, ;
                    {{1,1,1,1.3,1.25,1.25,1.25}, {2,3,3,2.8,2.75,2.75,2.75}, {3,NULL,NULL,NULL,NULL,NULL,NULL}})

                FOREACH VAR target IN <STRING>{"N(6)", "N(6,0)", "F(6)", "F(6,1)", "B(0)", ;
                        "N(20,15)", "N(20,16)", "F(20,17)", "N(20,18)", "F(20,19)", "B(18)"}
                    __SqlSelect(i"SELECT id FROM xp_cast WHERE CAST(qty AS {target}) = 1.25 INTO CURSOR xp_out")
                    VerifyTable(1, target, TRUE, {{1}})
                NEXT
                SELECT AVG(CAST(qty AS N(6,1))), AVG(CAST(qty AS I)), AVG(CAST(qty AS B(5))), AVG(CAST(qty AS I)) * 2 ;
                    FROM xp_cast INTO CURSOR xp_out
                VAR schema := DbStruct()
                VerifySchemaColumn(schema, 1, "N", 16, 2, TRUE)
                VerifySchemaColumn(schema, 2, "I", 4, 0, TRUE)
                VerifySchemaColumn(schema, 3, "B", 8, 5, TRUE)
                VerifyTable(1, "AVG uses raw arguments and the cast type", TRUE, {{2,1,2,3}})
                SELECT (SELECT AVG(CAST(c.qty AS I)) FROM xp_cast c) * 2 AS doubled ;
                    FROM xp_cast k WHERE k.id = 1 INTO CURSOR xp_out
                VerifyTable(1, "Scalar AVG returns the projected integer", TRUE, {{2}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CastDimensions(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR saved := RuntimeState.Decimals
                TRY
                    Set(Set.Decimals, 5)
                    SELECT CAST('AB' AS C), CAST('AB' AS VARCHAR), CAST(qty AS N), CAST(qty AS FLOAT), CAST(qty AS B), ;
                        LEN(CAST('AB' AS C)), LEN(CAST('AB' AS V)), LEN(CAST('A' AS C(4))), LEN(CAST('A' AS V(4))) ;
                        FROM xp_rows WHERE id = 2 INTO CURSOR xp_out
                    VAR schema := DbStruct()
                    VerifySchemaColumn(schema, 1, "C", 1, 0, FALSE)
                    VerifySchemaColumn(schema, 2, "V", 1, 0, FALSE)
                    VerifySchemaColumn(schema, 3, "N", 10, 0, TRUE)
                    VerifySchemaColumn(schema, 4, "F", 10, 0, TRUE)
                    VerifySchemaColumn(schema, 5, "B", 8, 5, TRUE)
                    VerifyTable(1, "Default CAST widths and fixed padding", TRUE, {{"A","A",2,2,2,1,1,4,1}})
                FINALLY
                    Set(Set.Decimals, saved)
                END TRY

                CREATE CURSOR xp_empty (qty N(6,2) NULL)
                SELECT CAST(qty AS N(20,18)), CAST(qty AS F(20,16)), CAST(qty AS B(18)) FROM xp_empty INTO CURSOR xp_out
                VAR emptySchema := DbStruct()
                VerifySchemaColumn(emptySchema, 1, "N", 20, 18, TRUE)
                VerifySchemaColumn(emptySchema, 2, "F", 20, 16, TRUE)
                VerifySchemaColumn(emptySchema, 3, "B", 8, 18, TRUE)
                FOREACH VAR invalid IN <STRING>{"C(0)", "V(255)", "C(3,2)", "N(0)", "N(21,2)", ;
                        "N(20,20)", "F(6,6)", "B(19)", "B(8,2)"}
                    VAR failure := Check.ThrowsAny<Error>({ =>
                        __SqlSelect(i"SELECT CAST(qty AS {invalid}) FROM xp_empty INTO CURSOR xp_bad")
                    })
                    Check.Equal((DWORD)IIF(invalid == "B(8,2)", 10u, 1713u), failure:SubCode)
                    Check.False(Used("xp_bad"))
                NEXT
                VAR predicate := Check.ThrowsAny<Error>({ =>
                    __SqlSelect("SELECT qty FROM xp_empty WHERE CAST(qty AS N(3,3)) = 0 INTO CURSOR xp_bad")
                })
                Check.Equal(1713u, predicate:SubCode)
                Check.False(Used("xp_bad"))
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

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ArithmeticDimensions(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR xp_calc (id I, qty N(7,2) NULL, hit I)
                INSERT INTO xp_calc VALUES (1,2,0)
                INSERT INTO xp_calc VALUES (2,.NULL.,0)
                CREATE CURSOR xp_one (k I)
                INSERT INTO xp_one VALUES (1)
                VAR saved := RuntimeState.Decimals
                TRY
                    VAR query := XSharp.VFP.FoxEmbeddedSQL.ParseSqlSelect("SELECT 2/3,2.0/3,2.00/3,2.000/3,2.0/3.00,2/3.00," + ;
                        "(2/3)*3,2/3+0.0,-(2.0/3),CAST(2/3 AS C(10)),CAST(2/3 AS N(8,4)),id/3,qty/3 " + ;
                        "FROM xp_calc WHERE id=1 INTO CURSOR xp_out")
                    FOREACH VAR places IN <INT>{0,2,5}
                        Set(Set.Decimals, places)
                        XSharp.VFP.FoxEmbeddedSQL.ExecuteSelect(query)
                        VAR schema := DbStruct()
                        VerifySchemaColumn(schema, 1, "N", 1, 0, FALSE)
                        VerifySchemaColumn(schema, 2, "N", 3, 1, FALSE)
                        VerifySchemaColumn(schema, 5, "N", 5, 3, FALSE)
                        VerifySchemaColumn(schema, 7, "N", 3, 0, FALSE)
                        VerifySchemaColumn(schema, 12, "N", 14+places, 2+places, FALSE)
                        VerifySchemaColumn(schema, 13, "N", 7+places, 2+places, TRUE)
                        VAR display := IIF(places == 0, "1", IIF(places == 2, "0.67", "0.66667"))
                        VerifyTable(1, "Only the final projection rounds", TRUE, {{1,0.7,0.67,0.667,0.667,0.67,2,0.7,-0.7, ;
                            PadR(display,10),0.6667,Round(1.0/3,places+2),Round(2.0/3,places+2)}})
                    NEXT
                    Set(Set.Decimals, 2)
                    SELECT 2.00+3.0,2.00-3.0,2.00*3.0,2.00/3.0/7,1/0.01,CAST(2.0/3 AS C(6)),CAST(4/2 AS C(6)), ;
                        CAST(2.000/3 AS C(6)),CAST(2 AS I)/3 FROM xp_one INTO CURSOR xp_out
                    VAR dimensions := DbStruct()
                    VerifySchemaColumn(dimensions, 1, "N", 5, 2, FALSE)
                    VerifySchemaColumn(dimensions, 2, "N", 6, 2, FALSE)
                    VerifySchemaColumn(dimensions, 3, "N", 7, 3, FALSE)
                    VerifySchemaColumn(dimensions, 4, "N", 5, 3, FALSE)
                    VerifySchemaColumn(dimensions, 5, "N", 6, 2, FALSE)
                    VerifyTable(1, "Constant dimensions and character conversion", TRUE, {{5,-1,6,0.095,100,"0.67  ","2     ","0.667 ",0.6667}})
                    SELECT id FROM xp_calc WHERE id=2/3 INTO CURSOR xp_out
                    VerifyTable(0, "Direct comparisons retain the full quotient", TRUE)
                    FOREACH VAR op IN <STRING>{"=", "IN", "= ANY", "= ALL"}
                        __SqlSelect("SELECT id FROM xp_calc WHERE id " + op + " (SELECT 2/3 FROM xp_one) INTO CURSOR xp_out")
                        VerifyTable(1, "Constant subquery " + op, TRUE, {{1}})
                    NEXT
                    UPDATE xp_calc SET hit=1 WHERE id IN (SELECT 2/3 FROM xp_one)
                    SELECT id,qty/3,hit FROM xp_calc ORDER BY 1 INTO CURSOR xp_out
                    VerifyTable(2, "DML membership and NULL division", TRUE, {{1,0.6667,1},{2,NULL,0}})
                FINALLY
                    Set(Set.Decimals, saved)
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CurrencyLiterals(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR xp_money (id I, cost Y NULL)
                INSERT INTO xp_money VALUES (1,$1.00)
                INSERT INTO xp_money VALUES (2,.NULL.)
                SELECT $1.50 AS price, $1.5+id AS total FROM xp_money WHERE cost = $1.00 INTO CURSOR xp_out
                VerifyTable(1, "Currency in SQL commands", TRUE, {{$1.50,$2.50}})
                VAR sql := "SELECT $12.5,$.5,$ 12,$-1.25,-$1.25,$ -1.25,CAST($12.5 AS C(9))," + ;
                    "CAST($0.00005 AS C(7)),CAST($-0.00005 AS C(7)),CAST($0.00004999999999999999999999999999 AS C(6)) " + ;
                    "FROM xp_money WHERE id=1 INTO CURSOR xp_out"
                __SqlSelect(sql)
                VAR schema := DbStruct()
                FOR VAR n := 1 TO 6
                    VerifySchemaColumn(schema, n, "Y", 8, 4, FALSE)
                NEXT
                VerifyTable(1, "Currency signs and precision", TRUE, {{$12.5,$0.5,$12,-$1.25,-$1.25,-$1.25,"12.5000  ","0.0001 ","-0.0001","0.0000"}})
                __SqlSelect("SELECT $922337203685477.5807,$-922337203685477.5807 FROM xp_money WHERE id=1 INTO CURSOR xp_out")
                VerifyTable(1, "Currency boundaries", TRUE, {{(CURRENCY)922337203685477.5807m,(CURRENCY)-922337203685477.5807m}})
                FOREACH VAR invalid IN <STRING>{"$", "$+1", "$- 1", "$text", "$1.2.3"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT " + invalid + " FROM xp_money INTO CURSOR xp_out") })
                    Check.Equal(36u, failure:SubCode)
                NEXT
                FOREACH VAR tooLarge IN <STRING>{"$922337203685477.5808", "$-922337203685477.5808", "$922337203685477.58075", ;
                    "$999999999999999999999999999999999"}
                    VAR rejected := Check.ThrowsAny<Error>({ => __SqlUpdate("UPDATE xp_money SET cost=" + tooLarge) })
                    Check.Equal(1988u, rejected:SubCode)
                NEXT
                __SqlSelect("SELECT id,cost+$0.25,2*$1.25,1/$1.5 FROM xp_money WHERE 'b' $ 'abc' AND id < $3 ORDER BY id INTO CURSOR xp_out")
                VAR amounts := DbStruct()
                VerifySchemaColumn(amounts, 2, "Y", 8, 4, TRUE)
                VerifySchemaColumn(amounts, 3, "Y", 8, 4, FALSE)
                VerifySchemaColumn(amounts, 4, "Y", 8, 4, FALSE)
                VerifyTable(2, "Currency arithmetic and substring", TRUE, {{1,$1.25,$2.5,$0.6667},{2,NULL,$2.5,$0.6667}})
                __SqlSelect("SELECT $1-$-2, $-1.5-$-2.1, -$-1.5 FROM xp_money WHERE id=1 INTO CURSOR xp_out")
                VerifyTable(1, "Adjacent signs preserve subtraction and negation", TRUE, {{$3,$0.60,$1.50}})
                __SqlSelect("SELECT SUM(id+$0.25),AVG($1*id),MIN($-1.11),MAX($ 2.5) FROM xp_money INTO CURSOR xp_out")
                VerifyTable(1, "Currency aggregate operands", TRUE, {{$3.50,$1.50,-$1.11,$2.50}})
                __SqlUpdate("UPDATE xp_money SET cost=$-1.23455 WHERE id=2")
                __SqlSelect("SELECT cost+$1.0 AS total FROM xp_money GROUP BY cost + $ 1.00 ORDER BY 1 INTO CURSOR xp_out")
                VerifyTable(2, "Equivalent literals in grouped expressions", TRUE, {{-$0.2346},{$2.00}})
                VAR mismatch := Check.ThrowsAny<Error>({ =>
                    __SqlSelect("SELECT cost+$1.00 AS total FROM xp_money GROUP BY cost+$1.01 INTO CURSOR xp_out")
                })
                Check.Equal(1807u, mismatch:SubCode)
                __SqlDelete("DELETE FROM xp_money WHERE cost < $0.00")
                Check.Equal(1, (INT)_TALLY)
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CompatibilityExtensions(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR xp_rows (grp I, amt I)
                INSERT INTO xp_rows VALUES (1,5)
                INSERT INTO xp_rows VALUES (1,9)
                INSERT INTO xp_rows VALUES (2,3)
                CREATE CURSOR xp_keys (k I)
                INSERT INTO xp_keys VALUES (1)
                CREATE CURSOR xp_other (k I)
                INSERT INTO xp_other VALUES (2)
                FOREACH VAR predicate IN <STRING>{"(SELECT k FROM xp_keys)=grp", "grp=(SELECT k FROM xp_keys)"}
                    __SqlSelect("SELECT amt FROM xp_rows WHERE " + predicate + " ORDER BY amt INTO CURSOR xp_out")
                    VerifyTable(2, predicate, TRUE, {{5},{9}})
                NEXT
                FOREACH VAR predicate IN <STRING>{"grp IN (SELECT k FROM xp_keys UNION SELECT k FROM xp_other)", ;
                    "grp IN (SELECT k FROM xp_keys) OR grp IN (SELECT k FROM xp_other)"}
                    __SqlSelect("SELECT amt FROM xp_rows WHERE " + predicate + " ORDER BY amt INTO CURSOR xp_out")
                    VerifyTable(3, predicate, TRUE, {{3},{5},{9}})
                NEXT
                FOREACH VAR ordering IN <STRING>{"SUM(amt)", "total"}
                    __SqlSelect("SELECT grp,SUM(amt) AS total FROM xp_rows GROUP BY grp ORDER BY " + ordering + " INTO CURSOR xp_out")
                    VerifyTable(2, ordering, TRUE, {{2,3},{1,14}})
                NEXT
                FOREACH VAR joined IN <STRING>{"$1e2", "$0x12"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT " + joined + " FROM xp_keys INTO CURSOR xp_out") })
                    Check.Equal(36u, failure:SubCode)
                NEXT
                __SqlSelect("SELECT $1 AS e2, $0 AS x12 FROM xp_keys INTO CURSOR xp_out")
                Check.Equal(1, (INT)FieldPos("e2"))
                Check.Equal(2, (INT)FieldPos("x12"))
                VerifyTable(1, "Explicit Currency aliases", TRUE, {{$1,$0}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CurrencyArithmetic(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR xp_rate (id I, rate N(10,5) NULL, dbl B(5) NULL, cash Y NULL)
                INSERT INTO xp_rate VALUES (1,0.00004,0.00004,$10000)
                INSERT INTO xp_rate VALUES (2,0.00005,0.00005,$10000)
                INSERT INTO xp_rate VALUES (3,0.00006,0.00006,$10000)
                INSERT INTO xp_rate VALUES (4,-0.00005,-0.00005,$10000)
                INSERT INTO xp_rate VALUES (5,.NULL.,.NULL.,$10000)
                SELECT id,rate*cash,cash*rate,dbl*cash,cash*dbl,CAST(rate AS Y)*10000 FROM xp_rate ORDER BY id INTO CURSOR xp_out
                VerifyTable(5, "Currency operands are converted before multiplication", TRUE, ;
                    {{1,$0,$0,$0,$0,$0},{2,$1,$1,$1,$1,$1},{3,$1,$1,$1,$1,$1},{4,-$1,-$1,-$1,-$1,-$1},{5,NULL,NULL,NULL,NULL,NULL}})
                SELECT SUM(rate*cash),AVG(cash*dbl) FROM xp_rate WHERE id<4 INTO CURSOR xp_out
                VerifyTable(1, "Currency totals", TRUE, {{$2,$0.6667}})
                FOREACH VAR product IN <STRING>{"rate*cash","cash*rate","dbl*cash","cash*dbl","rate*$10000","$10000*rate"}
                    __SqlSelect("SELECT id FROM xp_rate WHERE " + product + ">=1 ORDER BY id INTO CURSOR xp_out")
                    VerifyTable(2, product, TRUE, {{2},{3}})
                NEXT
                __SqlSelect("SELECT $1+0.00005,0.00005-$1,$10000/1.00005,$0.0001*0.5,$0.0003/2,$0.0005/2," + ;
                    "CAST(1.23445 AS Y),CAST('-1.23445' AS Y),0.00004*$10000,$10000*0.00005 FROM xp_rate WHERE id=1 INTO CURSOR xp_out")
                VerifyTable(1, "Operand and result rounding", TRUE, {{$1.0001,-$0.9999,$9999.0001,$0,$0.0002,$0.0002,$1.2345,-$1.2345,$0,$1}})
                __SqlSelect("SELECT -$922337203685477.5807-$0.0001,CAST('9999999999999999' AS Y) FROM xp_rate WHERE id=1 INTO CURSOR xp_out")
                VerifyTable(1, "Signed result range and overflowing text", TRUE, {{(CURRENCY)-922337203685477.5808m,$0}})
                Check.Equal(39u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT CAST(9999999999999999 AS Y) FROM xp_rate INTO CURSOR xp_out") }):SubCode)
                FOREACH VAR expr IN <STRING>{"$1/0","$1/0.00004","-$922337203685477.5807-$0.0002","$500000000000000*2","$922337203685477.5807+$0.0001"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT " + expr + " FROM xp_rate INTO CURSOR xp_out") })
                    Check.Equal(1988u, failure:SubCode)
                NEXT
                Check.Equal(39u, Check.ThrowsAny<Error>({ => __SqlUpdate("UPDATE xp_rate SET cash=9999999999999999") }):SubCode)
                CREATE CURSOR xp_copy (id I, val Y NULL)
                INSERT INTO xp_copy SELECT id,rate FROM xp_rate
                SELECT id,val FROM xp_copy ORDER BY id INTO CURSOR xp_out
                VerifyTable(5, "Batch Currency assignments", TRUE, {{1,$0},{2,$0.0001},{3,$0.0001},{4,-$0.0001},{5,NULL}})
                UPDATE xp_rate SET cash=rate*cash WHERE rate*cash>=1
                Check.Equal(2, (INT)_TALLY)
                DELETE FROM xp_rate WHERE rate*cash<0
                Check.Equal(1, (INT)_TALLY)
                SELECT id,cash FROM xp_rate WHERE id<4 ORDER BY id INTO CURSOR xp_out
                VerifyTable(3, "Currency writes", TRUE, {{1,$10000},{2,$1},{3,$1}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD LikeEscape(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR xp_like (id I, txt C(6) NULL, escape C(1), hit I)
                INSERT INTO xp_like VALUES (1,'a%b','!',0)
                INSERT INTO xp_like VALUES (2,'a_b','!',0)
                INSERT INTO xp_like VALUES (3,'a!b','!',0)
                INSERT INTO xp_like VALUES (4,'acb','!',0)
                INSERT INTO xp_like VALUES (5,'a!%b','!',0)
                INSERT INTO xp_like VALUES (6,.NULL.,'!',0)
                INSERT INTO xp_like VALUES (7,'a!!b','!',0)
                FOR VAR pass := 1 TO 2
                    DbSelectArea("xp_like")
                    IF pass == 2
                        INDEX ON txt TAG bytxt
                        SET ORDER TO 0
                    ENDIF
                    VAR seeks := QueryOptimizerDiagnostic("LikePrefixSeeks")
                    __SqlSelect("SELECT id FROM xp_like WHERE txt LIKE 'a!%%' ESCAPE '!' ORDER BY id INTO CURSOR xp_out")
                    VerifyTable(1, "Escaped percent precedes trailing wildcard", TRUE, {{1}})
                    Check.Equal(seeks, QueryOptimizerDiagnostic("LikePrefixSeeks"))
                    __SqlSelect("SELECT id FROM xp_like WHERE txt LIKE '%!_b' ESCAPE '!!' ORDER BY id INTO CURSOR xp_out")
                    VerifyTable(1, "Escaped underscore after wildcard", TRUE, {{2}})
                    __SqlSelect("SELECT id FROM xp_like WHERE txt NOT LIKE 'a!_b' ESCAPE escape AND id<=4 ORDER BY id INTO CURSOR xp_out")
                    VerifyTable(3, "Contextual identifier and NOT LIKE", TRUE, {{1},{3},{4}})
                    __SqlSelect("SELECT id FROM xp_like WHERE txt LIKE 'a!!b' ESCAPE '!' INTO CURSOR xp_out")
                    VerifyTable(1, "Escape is literal outside wildcard runs", TRUE, {{7}})
                    __SqlSelect("SELECT id FROM xp_like WHERE txt LIKE 'a!!%b' ESCAPE '!' ORDER BY id INTO CURSOR xp_out")
                    VerifyTable(3, "Escaped escape before wildcard", TRUE, {{3},{5},{7}})
                    FOREACH VAR suffix IN <STRING>{"", " ESCAPE ''"}
                        __SqlSelect("SELECT id FROM xp_like WHERE txt LIKE 'a!%b'" + suffix + " ORDER BY id INTO CURSOR xp_out")
                        VerifyTable(3, "No retained escape state", TRUE, {{3},{5},{7}})
                    NEXT
                NEXT
                __SqlSelect("SELECT id,txt LIKE 'a!%b' ESCAPE LEFT(escape,1) AS hit FROM xp_like WHERE id=1 OR id=6 ORDER BY id INTO CURSOR xp_out")
                VerifyTable(2, "Nullable text", TRUE, {{1,TRUE},{6,NULL}})
                CREATE CURSOR xp_patterns (kid I, sample C(6), pat V(8), esc C(1))
                INSERT INTO xp_patterns VALUES (2,'a_b','a!_b','!')
                __SqlSelect("SELECT d.id FROM xp_like d JOIN xp_patterns p ON d.txt LIKE p.pat ESCAPE p.esc INTO CURSOR xp_out")
                VerifyTable(1, "JOIN escape from a different source", TRUE, {{2}})
                VAR nested := "SELECT id FROM xp_like d WHERE EXISTS (SELECT * FROM xp_patterns p WHERE "
                Check.Equal(1801u, Check.ThrowsAny<Error>({ =>
                    __SqlSelect(nested + "p.sample LIKE p.pat ESCAPE d.escape) INTO CURSOR xp_bad")
                }):SubCode)
                __SqlSelect(nested + "p.kid=d.id AND p.sample LIKE p.pat ESCAPE p.esc) INTO CURSOR xp_out")
                VerifyTable(1, "Escaped pattern in correlated subquery", TRUE, {{2}})
                __SqlSelect("SELECT txt,COUNT(*) FROM xp_like GROUP BY txt HAVING txt LIKE 'a!%b' ESCAPE '!' INTO CURSOR xp_out")
                VerifyTable(1, "Grouped pattern", TRUE, {{"a%b   ",1}})
                VAR grouped := "SELECT txt LIKE 'a!%b' ESCAPE '!' AS hit,COUNT(*) FROM xp_like WHERE id<=2 GROUP BY txt LIKE 'a!%b' ESCAPE "
                __SqlSelect(grouped + "'!' ORDER BY 1 INTO CURSOR xp_out")
                VerifyTable(2, "Matching group expressions", TRUE, {{FALSE,1},{TRUE,1}})
                Check.Equal(1807u, Check.ThrowsAny<Error>({ => __SqlSelect(grouped + "'#' INTO CURSOR xp_bad") }):SubCode)
                FOREACH VAR arg IN <STRING>{"1",".NULL.",".T."}
                    VAR sql := "SELECT id FROM xp_like WHERE txt LIKE 'a!%b' ESCAPE " + arg + " INTO CURSOR xp_bad"
                    Check.Equal(11u, Check.ThrowsAny<Error>({ => __SqlSelect(sql) }):SubCode)
                NEXT
                Check.Equal(36u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT id FROM xp_like WHERE txt LIKE 'a%' ESCAPE INTO CURSOR xp_bad") }):SubCode)
                __SqlUpdate("UPDATE xp_like SET hit=1 WHERE txt LIKE 'a!%b' ESCAPE '!'")
                Check.Equal(1, (INT)_TALLY)
                __SqlDelete("DELETE FROM xp_like WHERE txt LIKE 'a!_b' ESCAPE escape")
                Check.Equal(1, (INT)_TALLY)
                SET DELETED OFF
                SELECT id,hit,DELETED() FROM xp_like WHERE id<=2 ORDER BY id INTO CURSOR xp_out
                VerifyTable(2, "Only literal wildcard rows were changed", TRUE, {{1,1,FALSE},{2,0,TRUE}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TemporalArithmetic(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ar_time (id I, stamp T NULL, baseval T, dayval D)
                VAR origin := System.DateTime{2024, 2, 29, 23, 59, 59}
                INSERT INTO ar_time VALUES (1, m.origin, m.origin, {^2024-02-29})
                INSERT INTO ar_time VALUES (2, NULL, m.origin, {^2024-02-29})
                SELECT t.stamp+1, 1 + t.stamp, t.stamp-0.5, (t.stamp+1.5)-t.baseval, ;
                    t.dayval-0.6, t.dayval+1.9, t.dayval-{^2024-02-28} FROM ar_time t WHERE id=1 INTO CURSOR ar_out
                Check.Equal(origin:AddSeconds(1), (System.DateTime)FieldGet(1))
                Check.Equal(origin:AddSeconds(1), (System.DateTime)FieldGet(2))
                Check.Equal(origin:AddSeconds(-1), (System.DateTime)FieldGet(3))
                Check.Equal(2, (INT)FieldGet(4))
                Check.True((DATE)FieldGet(5) == {^2024-02-28})
                Check.True((DATE)FieldGet(6) == {^2024-03-01})
                Check.Equal(1, (INT)FieldGet(7))
                VAR fields := DbStruct()
                Check.Equal(20, (INT)fields[4,3])
                Check.Equal(0, (INT)fields[4,4])
                DbCloseArea()
                SELECT stamp+1,stamp-baseval FROM ar_time WHERE id=2 INTO CURSOR ar_out
                VerifyTable(1, "NULL temporal operands", TRUE, {{NULL,NULL}})
                SELECT CAST(stamp AS T)+1, {^2024-03-01 00:00:00}-stamp, ;
                    {^2024-02-29 23:59:59}+1, {/:}+1, stamp-{/:} FROM ar_time WHERE id=1 INTO CURSOR ar_out
                Check.Equal(origin:AddSeconds(1), (System.DateTime)FieldGet(1))
                Check.Equal(1, (INT)FieldGet(2))
                Check.Equal(origin:AddSeconds(1), (System.DateTime)FieldGet(3))
                Check.True(Empty(FieldGet(4)))
                Check.Equal(0, (INT)FieldGet(5))
                DbCloseArea()
                FOREACH VAR expr IN <STRING>{"stamp-dayval","dayval-stamp","stamp+stamp","stamp+$1","1-stamp"}
                    VAR sql := "SELECT " + expr + " FROM ar_time WHERE .F. INTO CURSOR ar_bad"
                    Check.Equal(107u, Check.ThrowsAny<Error>({ => __SqlSelect(sql) }):SubCode)
                NEXT
                DbSelectArea("ar_time")
                INDEX ON stamp TAG idxstamp
                SELECT id FROM ar_time WHERE stamp={^2024-03-01 00:00:00}-1 INTO CURSOR ar_out
                VerifyTable(1, "Index bound in seconds", TRUE, {{1}})
                SELECT a.id FROM ar_time a JOIN ar_time b ON a.stamp+1=b.baseval+1 WHERE b.id=2 INTO CURSOR ar_out
                VerifyTable(1, "Join offsets", TRUE, {{1}})
                SELECT SUM((stamp+60)-baseval) FROM ar_time GROUP BY dayval INTO CURSOR ar_out
                VerifyTable(1, "Aggregate of seconds", TRUE, {{60}})
                UPDATE ar_time SET stamp=stamp+1 WHERE stamp-baseval=0
                Check.Equal(1, (INT)_TALLY)
                DELETE FROM ar_time WHERE stamp-baseval=1
                Check.Equal(1, (INT)_TALLY)
                SET DELETED OFF
                SELECT id, DELETED() FROM ar_time ORDER BY id INTO CURSOR ar_out
                VerifyTable(2, "Temporal writes", TRUE, {{1,TRUE},{2,FALSE}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ModuloArithmetic(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ar_mod (id I, n I NULL, flag I)
                INSERT INTO ar_mod VALUES (1,-5,0)
                INSERT INTO ar_mod VALUES (2,-4,0)
                INSERT INTO ar_mod VALUES (3,5,0)
                INSERT INTO ar_mod VALUES (4,NULL,0)
                SELECT id,n%2,MOD(n,2),n%(-2),MOD(n,-2) FROM ar_mod ORDER BY id INTO CURSOR ar_out
                VerifySchemaColumn(DbStruct(), 2, "N", 12, 0, TRUE)
                VerifySchemaColumn(DbStruct(), 3, "N", 12, 0, TRUE)
                VerifyTable(4, "Divisor sign and NULLs", TRUE, {{1,1,1,-1,-1},{2,0,0,0,0},{3,1,1,-1,-1},{4,NULL,NULL,NULL,NULL}})
                SELECT SUM(n%2),SUM(MOD(n,2)),COUNT(n%2) FROM ar_mod INTO CURSOR ar_out
                VerifyTable(1, "Aggregates ignore NULL", TRUE, {{2,2,3}})
                SELECT -5.01%2.00,MOD(1.25,-0.2),0.3%0.1,$1.2345%0.01,MOD($5.0001,2.00005), ;
                    CAST(1.23456%$1 AS C(18)), 1e30%2, 1%1e-32 FROM ar_mod WHERE id=1 INTO CURSOR ar_out
                VAR schema := DbStruct()
                VerifySchemaColumn(schema, 2, "N", 5, 2, FALSE)
                VerifySchemaColumn(schema, 4, "Y", 8, 4, FALSE)
                Check.Equal((REAL8)0.99, (REAL8)FieldGet(1), 2)
                Check.Equal((REAL8)-0.15, (REAL8)FieldGet(2), 2)
                Check.Equal(0, (INT)FieldGet(3))
                Check.Equal((CURRENCY)0.0045m, (CURRENCY)FieldGet(4))
                Check.Equal((CURRENCY)1m, (CURRENCY)FieldGet(5))
                Check.Equal("0.23456", ((STRING)FieldGet(6)):Trim())
                Check.Equal(0, (INT)FieldGet(7))
                Check.Equal(0, (INT)FieldGet(8))
                DbCloseArea()
                FOREACH VAR expr IN <STRING>{"n%0", "MOD(n,0)"}
                    VAR sql := "SELECT " + expr + " FROM ar_mod WHERE id=1 INTO CURSOR ar_bad"
                    Check.Equal(1307u, Check.ThrowsAny<Error>({ => __SqlSelect(sql) }):SubCode)
                NEXT
                Check.Equal(11u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT MOD('x',2) FROM ar_mod WHERE .F. INTO CURSOR ar_bad") }):SubCode)
                Check.Equal(1229u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT MOD(n) FROM ar_mod INTO CURSOR ar_bad") }):SubCode)
                Check.Equal(1230u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT MOD(n,2,3) FROM ar_mod INTO CURSOR ar_bad") }):SubCode)
                Check.Equal(1307u, Check.ThrowsAny<Error>({ =>
                    UPDATE ar_mod SET flag=(SELECT n%(n+5) FROM ar_mod WHERE .F.)
                }):SubCode)
                Check.Equal(1307u, Check.ThrowsAny<Error>({ =>
                    DELETE FROM ar_mod WHERE NOT EXISTS (SELECT MOD(n,0) FROM ar_mod WHERE .F.)
                }):SubCode)
                SELECT IIF(.F.,n%0,1), MOD(1,n) FROM ar_mod WHERE id=4 INTO CURSOR ar_out
                VerifyTable(1, "Unreached and NULL operands", TRUE, {{1,NULL}})
                DbSelectArea("ar_mod")
                INDEX ON id TAG idxmod
                SELECT id FROM ar_mod WHERE id=MOD(-5,2) INTO CURSOR ar_out
                VerifyTable(1, "Modulo index bound", TRUE, {{1}})
                SELECT id FROM ar_mod WHERE id IN (SELECT n%2 FROM ar_mod) INTO CURSOR ar_out
                VerifyTable(1, "Projected membership", TRUE, {{1}})
                UPDATE ar_mod SET flag=n%2 WHERE MOD(n,2)=1
                Check.Equal(2, (INT)_TALLY)
                DELETE FROM ar_mod WHERE n%(-2)=-1
                Check.Equal(2, (INT)_TALLY)
                SET DELETED OFF
                SELECT flag, DELETED() FROM ar_mod ORDER BY id INTO CURSOR ar_out
                VerifyTable(4, "Modulo writes", TRUE, {{1,TRUE},{0,FALSE},{1,TRUE},{0,FALSE}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD PowerArithmetic(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ar_pow (id I, n I NULL, flag I)
                INSERT INTO ar_pow VALUES (1,-5,0)
                INSERT INTO ar_pow VALUES (2,2,0)
                INSERT INTO ar_pow VALUES (3,0,0)
                INSERT INTO ar_pow VALUES (4,NULL,0)
                SELECT 2^3,2**3,2^3^2,-2^2,0^0,2^-1,2^(1-2),2^0.5,2^0.5*2 FROM ar_pow WHERE id=1 INTO CURSOR ar_out
                VAR schema := DbStruct()
                VerifySchemaColumn(schema, 1, "N", 10, 0, FALSE)
                VerifySchemaColumn(schema, 6, "N", 13, 2, FALSE)
                VerifySchemaColumn(schema, 8, "N", 10, 0, FALSE)
                VerifyTable(1, "Signs, associativity and final rounding", TRUE, {{8,8,64,4,1,0.5,0.5,1,3}})
                SELECT id,n^2,n**2,CAST(n AS I)^2,2^n,ISNULL(n^2) FROM ar_pow ORDER BY id INTO CURSOR ar_out
                VerifySchemaColumn(DbStruct(), 2, "N", 13, 2, TRUE)
                Check.Equal((REAL8)0.03, (REAL8)FieldGet(5), 2)
                VerifyTable(4, "Both operands propagate NULL", TRUE, {{1,25,25,25},{2,4,4,4,4,FALSE},{3,0,0,0,1,FALSE},{4,NULL,NULL,NULL,NULL,TRUE}})
                SELECT CAST(n AS F(10,4))^2,CAST(n AS B(6))^2,$2.5^2 FROM ar_pow WHERE id=2 INTO CURSOR ar_out
                schema := DbStruct()
                VerifySchemaColumn(schema, 1, "N", 15, 4, TRUE)
                VerifySchemaColumn(schema, 2, "N", 17, 6, TRUE)
                VerifySchemaColumn(schema, 3, "N", 15, 4, FALSE)
                VerifyTable(1, "Power scales", TRUE, {{4,4,6.25}})
                SELECT COUNT(n^2),COUNT(2**n),SUM(n^2) FROM ar_pow INTO CURSOR ar_out
                VerifyTable(1, "Aggregate powers", TRUE, {{3,3,29}})
                SELECT id FROM ar_pow WHERE n^2=0 ORDER BY id INTO CURSOR ar_out
                VerifyTable(1, "NULL never equals zero", TRUE, {{3}})
                SELECT id FROM ar_pow WHERE 2^n<0.0313 INTO CURSOR ar_out
                VerifyTable(1, "Predicates retain full precision", TRUE, {{1}})
                SELECT IIF(.F.,0^-1,1) FROM ar_pow WHERE id=1 INTO CURSOR ar_out
                VerifyTable(1, "Skipped power", TRUE, {{1}})
                FOREACH VAR expr IN <STRING>{"0^-1", "(-2)**0.5", "n^0.5"}
                    VAR sql := "SELECT " + expr + " FROM ar_pow WHERE .F. INTO CURSOR ar_bad"
                    Check.Equal(78u, Check.ThrowsAny<Error>({ => __SqlSelect(sql) }):SubCode)
                NEXT
                Check.Equal(39u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT 10^1000 FROM ar_pow INTO CURSOR ar_bad") }):SubCode)
                Check.Equal(11u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT n^'x' FROM ar_pow INTO CURSOR ar_bad") }):SubCode)
                Check.Equal(78u, Check.ThrowsAny<Error>({ =>
                    DELETE FROM ar_pow WHERE NOT EXISTS (SELECT 0^-1 FROM ar_pow WHERE .F.)
                }):SubCode)
                DbSelectArea("ar_pow")
                INDEX ON id TAG idxpower
                SELECT id FROM ar_pow WHERE id=2**2 INTO CURSOR ar_out
                VerifyTable(1, "Indexed power", TRUE, {{4}})
                SELECT id FROM ar_pow WHERE id IN (SELECT n^2 FROM ar_pow) INTO CURSOR ar_out
                VerifyTable(1, "Power membership", TRUE, {{4}})
                UPDATE ar_pow SET flag=n^2 WHERE n**2>0
                Check.Equal(2, (INT)_TALLY)
                DELETE FROM ar_pow WHERE n^2=0
                Check.Equal(1, (INT)_TALLY)
                SET DELETED OFF
                SELECT flag, DELETED() FROM ar_pow ORDER BY id INTO CURSOR ar_out
                VerifyTable(4, "Power writes", TRUE, {{25,FALSE},{4,FALSE},{0,TRUE},{0,FALSE}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
