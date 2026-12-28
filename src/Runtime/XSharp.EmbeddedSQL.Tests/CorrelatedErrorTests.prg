USING System
USING XSharp.RDD
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS CorrelatedErrorTests
        PRIVATE CONST Overflowing := "CAST(a.id + 2147483646 AS I)" AS STRING
        PRIVATE CONST Matching := " FROM ce_data a WHERE a.id = o.id" AS STRING

        PRIVATE CONST Residual := Matching + " AND " + Overflowing + " > 0)" AS STRING
        PRIVATE STATIC METHOD Predicates() AS STRING[]
            RETURN <STRING>{ "0 < (SELECT " + Overflowing + Matching + ")", ;
                "0 < (SELECT SUM(" + Overflowing + ")" + Matching + ")", ;
                "1 = (SELECT COUNT(*)" + Residual, "EXISTS (SELECT a.id" + Residual, "o.id IN (SELECT a.id" + Residual }

        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, optimize AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ce_data (id I, qty I NULL, txt C(3))
                INSERT INTO ce_data VALUES (1, 1, "1")
                INSERT INTO ce_data VALUES (2, .NULL., "bad")
                DbGoTo(1)
                CREATE CURSOR ce_rows (id I NULL, qty I)
                INSERT INTO ce_rows VALUES (1, 0)
                VAR saved := RuntimeState.Optimize
                TRY
                    RuntimeState.Optimize := optimize
                    work()
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD UnusedFunctionArguments(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                CREATE CURSOR ce_flags (id I, flag L NULL)
                INSERT INTO ce_flags VALUES (1,.T.)
                INSERT INTO ce_flags VALUES (2,.NULL.)
                VAR source := " FROM ce_flags a WHERE a.id=o.id"
                VAR residual := source + " AND VARTYPE(a.id,a.flag)='N')"
                FOREACH VAR predicate IN <STRING>{"'N'=(SELECT VARTYPE(a.id,a.flag)" + source + ")", ;
                        "EXISTS (SELECT a.id" + residual, "o.id IN (SELECT a.id" + residual, ;
                        "1=(SELECT COUNT(*)" + residual}
                    VAR sql := "SELECT o.id FROM ce_rows o WHERE " + predicate + " INTO CURSOR ce_result"
                    __SqlSelect(sql)
                    VerifyTable(1, predicate, TRUE, {{1}})
                    UPDATE ce_rows SET id=2
                    _TALLY := 77
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql) })
                    Check.Equal(11u, failure:SubCode)
                    Check.Equal(77, (INT)_TALLY)
                    Check.False(Used("ce_result"))
                    UPDATE ce_rows SET id=1
                NEXT
                UPDATE ce_flags SET flag=.F. WHERE id=2
                VAR before := SqlOptimizationCount("CorrelatedScalarPlans")
                SELECT (SELECT VARTYPE(a.id,a.flag) FROM ce_flags a WHERE a.id=o.id) AS kind ;
                    FROM ce_rows o INTO CURSOR ce_result
                VerifyTable(1, "Reuse after recovery", TRUE, {{"N"}})
                Check.Equal(IIF(optimize .AND. !disabled, 1, 0), SqlOptimizationCount("CorrelatedScalarPlans") - before)
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD DeferredLogicalOperands(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                // The scan evaluates the residual alone. Per-row execution evaluates it under AND.
                FOREACH VAR negate IN <LOGIC>{FALSE, TRUE}
                    VAR operand := IIF(negate, "NOT IIF(a.id=1,.F.,1)", "IIF(a.id=1,.T.,1)")
                    VAR sql := "SELECT o.id FROM ce_rows o WHERE EXISTS (SELECT a.id" + Matching + ;
                        " AND " + operand + ") INTO CURSOR ce_result"
                    __SqlSelect(sql)
                    VerifyTable(1, operand, TRUE, {{1}})
                    UPDATE ce_rows SET id=2
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql) })
                    Check.Equal((DWORD)IIF(negate, 9u, 11u), failure:SubCode)
                    UPDATE ce_rows SET id=1
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UnknownSubCode(disabled AS LOGIC) AS VOID
            WithRows(disabled, TRUE, { =>
                CREATE TABLE ce_probe FREE (id I)
                INSERT INTO ce_probe VALUES (1)
                VAR path := DBF()
                DbCloseArea()
                Check.True(CoreDb.UseArea(TRUE, TYPEOF(ReadFaultRdd), path, "ce_probe", FALSE, FALSE))
                VAR driver := (ReadFaultRdd)RuntimeState.DataSession:CurrentWorkarea
                VAR injected := Error{"Unexpected scan error"} { SubCode := 60001u }
                // A fallback would silently consume this one-shot failure.
                driver:OnSkip := { =>
                    THROW injected
                }
                LOCAL execute := { =>
                    SELECT (SELECT COUNT(*) FROM ce_probe a WHERE a.id=o.id) AS hits ;
                        FROM ce_rows o INTO CURSOR ce_result
                } AS Action
                _TALLY := 77
                VAR failure := Check.ThrowsAny<Error>(execute)
                Check.Same(injected, failure)
                Check.Equal(60001u, failure:SubCode)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("ce_result"))
                VAR before := SqlOptimizationCount("CorrelatedScalarPlans")
                execute()
                VerifyTable(1, "Retry after scan error", TRUE, {{1}})
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("CorrelatedScalarPlans") - before)
            })
            RETURN

        PRIVATE STATIC METHOD ExpectOverflow(predicate AS STRING) AS VOID
            SELECT ce_data
            DbGoTo(1)
            VAR count := RuntimeState.Workareas:OpenAliases:Count
            VAR area := RuntimeState.Workareas:CurrentWorkarea
            _TALLY := 77
            Check.ThrowsAny<OverflowException>({ =>
                __SqlSelect("SELECT o.id FROM ce_rows o WHERE " + predicate + " INTO CURSOR ce_failed")
            })
            Check.Equal(77, (INT)_TALLY)
            Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
            Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
            Check.Equal(1, (INT)RecNo())
            Check.False(Used("ce_failed"))
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD UnusedKeys(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                VAR plans := SqlOptimizationCount("CorrelatedScalarPlans")
                VAR existsPlans := SqlOptimizationCount("CorrelatedExistsPlans")
                VAR inPlans := SqlOptimizationCount("CorrelatedInPlans")
                FOREACH VAR predicate IN Predicates()
                    __SqlSelect("SELECT o.id FROM ce_rows o WHERE " + predicate + " INTO CURSOR ce_result")
                    VerifyTable(1, predicate, TRUE, {{1}})
                NEXT
                Check.Equal(plans, SqlOptimizationCount("CorrelatedScalarPlans"))
                Check.Equal(existsPlans, SqlOptimizationCount("CorrelatedExistsPlans"))
                Check.Equal(inPlans, SqlOptimizationCount("CorrelatedInPlans"))
                // Even an unused key can fail before the equality is tested.
                ExpectOverflow("EXISTS (SELECT a.id FROM ce_data a WHERE " + Overflowing + " > 0 AND a.id = o.id)")
                ExpectOverflow("EXISTS (SELECT a.id FROM ce_data a WHERE " + Overflowing + " > 0 AND (o.id) == a.id)")
                INSERT INTO ce_rows VALUES (2, 0)
                FOREACH VAR predicate IN Predicates()
                    ExpectOverflow(predicate)
                NEXT
                // The same statements can still build single-pass plans when every key succeeds.
                UPDATE ce_data SET id = 0 WHERE id = 2
                FOREACH VAR predicate IN Predicates()
                    __SqlSelect("SELECT o.id FROM ce_rows o WHERE " + predicate + " INTO CURSOR ce_result")
                    VerifyTable(1, predicate, TRUE, {{1}})
                NEXT
                VAR enabled := optimize .AND. !disabled
                Check.Equal(IIF(enabled, 3, 0), SqlOptimizationCount("CorrelatedScalarPlans") - plans)
                Check.Equal(IIF(enabled, 1, 0), SqlOptimizationCount("CorrelatedExistsPlans") - existsPlans)
                Check.Equal(IIF(enabled, 1, 0), SqlOptimizationCount("CorrelatedInPlans") - inPlans)
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD MembershipRefresh(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                INSERT INTO ce_rows VALUES (2, 0)
                VAR before := SqlOptimizationCount("ExactBitmapPlans")
                VAR membership := "o.id IN (SELECT k.id FROM ce_data k WHERE k.id = 1)"
                VAR residual := Matching + " AND " + Overflowing + " > 0)"
                FOREACH VAR predicate IN <STRING>{"EXISTS (SELECT a.id" + residual, ;
                        "1 = (SELECT COUNT(*)" + residual, "o.id IN (SELECT a.id" + residual}
                    ExpectOverflow(membership + " AND " + predicate)
                    ExpectOverflow(predicate + " AND " + membership)
                NEXT
                Check.Equal(before, SqlOptimizationCount("ExactBitmapPlans"))
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD EmptyOuterUnion(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                CREATE CURSOR ce_empty (id I)
                VAR branch := "SELECT a.id" + Matching + " UNION ALL SELECT a.id FROM ce_data a WHERE " + Overflowing + " > 0)"
                FOREACH VAR prefix IN <STRING>{"o.id = (", "o.id IN (", "EXISTS ("}
                    VAR predicate := prefix + branch
                    __SqlSelect("SELECT o.id FROM ce_empty o WHERE " + predicate + " INTO CURSOR ce_result")
                    VerifyTable(0, predicate, TRUE)
                    ExpectOverflow(predicate)
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD ProjectionErrors(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                VAR prefix := "SELECT o.id FROM ce_rows o WHERE 1 = (SELECT "
                VAR suffix := Matching + ") INTO CURSOR ce_failed"
                VAR required := "CAST(a.qty AS I NOT NULL)"
                VAR numeric := "CAST(a.txt AS I)"
                FOREACH VAR projection IN <STRING>{required, numeric}
                    __SqlSelect(prefix + projection + Matching + ") INTO CURSOR ce_result")
                    VerifyTable(1, projection, TRUE, {{1}})
                NEXT
                INSERT INTO ce_rows VALUES (2, 0)
                __SqlSelect(prefix + numeric + Matching + ") INTO CURSOR ce_result")
                VerifyTable(1, "Nonnumeric text casts to zero", TRUE, {{1}})
                VAR missing := Check.ThrowsAny<Error>({ => __SqlSelect(prefix + required + suffix) })
                Check.Equal(2159u, missing:SubCode)
                // The second projection fails before cardinality is checked.
                UPDATE ce_data SET id = 1 WHERE id = 2
                VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(prefix + required + suffix) })
                Check.Equal(2159u, failure:SubCode)
                // DISTINCT already has two distinct values when the third projection fails.
                UPDATE ce_data SET qty = 2 WHERE qty IS NULL
                INSERT INTO ce_data VALUES (1, .NULL., "bad")
                failure := Check.ThrowsAny<Error>({ => __SqlSelect(prefix + "DISTINCT " + required + suffix) })
                Check.Equal(2159u, failure:SubCode)
                Check.False(Used("ce_failed"))
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD SharedCurrencyOverflow(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                SET DELETED OFF
                CREATE CURSOR ce_money (id I, amt Y NULL)
                INSERT INTO ce_money VALUES (1, $1.0001)
                INSERT INTO ce_money VALUES (1, $2.0002)
                INSERT INTO ce_money VALUES (1, .NULL.)
                FOR VAR n := 1 TO 2
                    DbAppend()
                    FieldPut(1, 2)
                    FieldPut(2, (CURRENCY)600000000000000m)
                NEXT
                LOCAL execute := { =>
                    SELECT (SELECT COUNT(*) FROM ce_money a WHERE a.id = o.id) AS hits, ;
                        (SELECT SUM(a.amt) FROM ce_money a WHERE a.id = o.id) AS total, ;
                        (SELECT AVG(a.amt) FROM ce_money a WHERE a.id = o.id) AS mean ;
                        FROM ce_rows o INTO CURSOR ce_result
                } AS Action
                // Key 2 overflows during preparation but no outer row needs it yet.
                VAR scans := SqlOptimizationCount("SharedCorrelationScans")
                execute()
                VerifyTable(1, "Unused currency overflow", TRUE, {{3,$3.0003,$1.5002}})
                Check.Equal(scans, SqlOptimizationCount("SharedCorrelationScans"))

                INSERT INTO ce_rows VALUES (2, 0)
                DbSelectArea("ce_money")
                DbGoTo(2)
                VAR area := RuntimeState.Workareas:CurrentWorkarea
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                _TALLY := 77
                VAR failure := Check.ThrowsAny<Error>(execute)
                Check.Equal(1988u, failure:SubCode)
                Check.Equal(scans, SqlOptimizationCount("SharedCorrelationScans"))
                Check.Equal(77, (INT)_TALLY)
                Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(2, (INT)RecNo())
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                Check.False(Used("ce_result"))

                UPDATE ce_money SET amt = .NULL. WHERE id = 2
                VAR plans := SqlOptimizationCount("CorrelatedScalarPlans")
                VAR enabled := optimize .AND. !disabled
                execute()
                Check.Equal(IIF(enabled, 1, 0), SqlOptimizationCount("SharedCorrelationScans") - scans)
                Check.Equal(IIF(enabled, 3, 0), SqlOptimizationCount("CorrelatedScalarPlans") - plans)
                Check.Equal("Y:0", (STRING)DbStruct()[2][2])
                Check.Equal("Y:0", (STRING)DbStruct()[3][2])
                VerifyTable(2, "Currency retry and rounding", TRUE, {{3,$3.0003,$1.5002}, {2,NULL,NULL}})
            })
            RETURN

        [Theory, InlineData(FALSE, "c.id = p.id"), InlineData(TRUE, "c.id = p.id"), ;
            InlineData(FALSE, "(c.id) == p.id"), InlineData(TRUE, "(c.id) == p.id")];
        PUBLIC METHOD CurrencyConversion(disabled AS LOGIC, key AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ce_child (id I, price Y)
                INSERT INTO ce_child VALUES (1, $1.00)
                CREATE CURSOR ce_parent (id I NULL, amount B)
                INSERT INTO ce_parent VALUES (.NULL., 0)
                FieldPut(2, Math.Pow(10.0, 35.0))
                // A later NULL key cannot bypass an overflowing currency comparison.
                VAR sql := "SELECT (SELECT COUNT(*) FROM ce_child c WHERE c.price = p.amount AND " + key + ;
                    ") AS hits FROM ce_parent p INTO CURSOR ce_failed"
                Check.ThrowsAny<OverflowException>({ => __SqlSelect(sql) })
                Check.False(Used("ce_failed"))
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD NullKey(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                UPDATE ce_rows SET id = .NULL.
                CREATE CURSOR ce_probe (id I)
                INSERT INTO ce_probe VALUES (2)
                VAR joinSql := "0 = (SELECT COUNT(*) FROM ce_data a JOIN ce_probe b ON a.id = b.id"
                VAR key := " WHERE a.id = o.id"
                VAR exactKey := " WHERE (o.id) == (a.id)"
                VAR skips := SqlOptimizationCount("CorrelatedScalarNullKeys")
                ExpectOverflow(joinSql + key + " AND " + Overflowing + " > 0)")
                ExpectOverflow(joinSql + exactKey + " AND " + Overflowing + " > 0)")
                ExpectOverflow(joinSql + " AND " + Overflowing + " > 0" + key + ")")
                ExpectOverflow("0 = (SELECT COUNT(*) FROM (SELECT a.id FROM ce_data a WHERE " + ;
                    Overflowing + " > 0) d WHERE d.id = o.id)")
                Check.Equal(skips, SqlOptimizationCount("CorrelatedScalarNullKeys"))
                INSERT INTO ce_rows VALUES (2, 1)
                INSERT INTO ce_rows VALUES (2, 2)
                VAR expected := IIF(disabled .OR. !optimize, 0, 1)
                FOREACH VAR predicate IN <STRING>{key, exactKey}
                    VAR hits := SqlOptimizationCount("CorrelatedScalarCacheHits")
                    skips := SqlOptimizationCount("CorrelatedScalarNullKeys")
                    __SqlSelect("SELECT o.qty FROM ce_rows o WHERE " + joinSql + predicate + ") INTO CURSOR ce_result")
                    VerifyTable(1, "Only the NULL key has no matches", TRUE, {{0}})
                    Check.Equal(expected, SqlOptimizationCount("CorrelatedScalarNullKeys") - skips)
                    Check.Equal(expected, SqlOptimizationCount("CorrelatedScalarCacheHits") - hits)
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD SecondRowFailure(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithRows(disabled, optimize, { =>
                INSERT INTO ce_rows VALUES (2, 0)
                SELECT ce_rows
                VAR area := RuntimeState.Workareas:CurrentWorkarea
                FOREACH VAR isDelete IN <LOGIC>{FALSE, TRUE}
                    DbGoTo(1)
                    _TALLY := 77
                    IF isDelete
                        Check.ThrowsAny<OverflowException>({ =>
                            DELETE FROM ce_rows WHERE EXISTS (SELECT a.id FROM ce_data a WHERE a.id = ce_rows.id ;
                                AND CAST(a.id + 2147483646 AS I) > 0)
                        })
                    ELSE
                        VAR failure := Check.ThrowsAny<XSharp.RDD.RddError>({ =>
                            UPDATE ce_rows SET qty = (SELECT CAST(a.id + 2147483646 AS I) - 2147483646 ;
                                FROM ce_data a WHERE a.id = ce_rows.id)
                        })
                        Check.IsType<OverflowException>(failure:InnerException)
                    ENDIF
                    Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
                    Check.Equal(77, (INT)_TALLY)
                    Check.Equal(2, (INT)RecNo())
                    Check.Equal(0, (INT)FieldGet(2))
                    Check.False(Deleted())
                    DbGoTo(1)
                    Check.Equal(1, (INT)FieldGet(2))
                    // Correlated DELETE collects all matches before deleting any row.
                    Check.False(Deleted())
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SubqueryDiagnostics(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ce_parent (id I, hit I)
                INSERT INTO ce_parent VALUES (1,0)
                INSERT INTO ce_parent VALUES (2,0)
                CREATE CURSOR ce_child (pid I, val I)
                FOREACH VAR op IN <STRING>{"=", "IN", "= ANY", "< ALL"}
                    VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT id FROM ce_parent WHERE id " + op + ;
                        " (SELECT pid,val FROM ce_child) INTO CURSOR ce_out") })
                    Check.Equal(1825u, failure:SubCode)
                NEXT
                INSERT INTO ce_child VALUES (1,1)
                INSERT INTO ce_child VALUES (1,2)
                SELECT id FROM ce_parent WHERE EXISTS (SELECT pid,val FROM ce_child WHERE pid=id) INTO CURSOR ce_out
                VerifyTable(1, "EXISTS accepts multiple columns", TRUE, {{1}})
                Check.Equal(1825u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT id FROM ce_parent WHERE id IN (SELECT * FROM ce_child)") }):SubCode)
                Check.Equal(1825u, Check.ThrowsAny<Error>({ => __SqlSelect("SELECT id FROM ce_parent WHERE id=(SELECT c.* FROM ce_child c WHERE pid=id)") }):SubCode)
                CREATE CURSOR ce_key (pid I)
                INSERT INTO ce_key VALUES (2)
                SELECT id FROM ce_parent WHERE id=(SELECT * FROM ce_key) AND id IN (SELECT * FROM ce_key) INTO CURSOR ce_out
                VerifyTable(1, "Single-column wildcard", TRUE, {{2}})
                FOR VAR pass := 1 TO 2
                    IF pass == 2
                        DbSelectArea("ce_child")
                        INDEX ON pid TAG bypid
                        SET ORDER TO 0
                    ENDIF
                    FOREACH VAR clause IN <STRING>{"", " WHERE pid=id", " WHERE pid=id GROUP BY val"}
                        VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT id FROM ce_parent WHERE id=" + ;
                            "(SELECT val FROM ce_child" + clause + ") INTO CURSOR ce_out") })
                        Check.Equal(1860u, failure:SubCode)
                    NEXT
                    SELECT id, (SELECT val FROM ce_child WHERE pid=id) AS item FROM ce_parent WHERE id=2 INTO CURSOR ce_out
                    VerifyTable(1, "Skip duplicate key, project empty scalar", TRUE, {{2,NULL}})
                    Check.Equal(1860u, Check.ThrowsAny<Error>({ =>
                        UPDATE ce_parent SET hit=(SELECT val FROM ce_child WHERE pid=id)
                    }):SubCode)
                    Check.Equal(1860u, Check.ThrowsAny<Error>({ =>
                        DELETE FROM ce_parent WHERE id=(SELECT val FROM ce_child WHERE pid=id)
                    }):SubCode)
                NEXT
                SELECT id, hit, DELETED() AS gone FROM ce_parent ORDER BY id INTO CURSOR ce_out
                VerifyTable(2, "Scalar failures leave the target intact", TRUE, {{1,0,FALSE},{2,0,FALSE}})
                SELECT id, (SELECT MAX(val) FROM ce_child WHERE pid=id) AS item FROM ce_parent ORDER BY id INTO CURSOR ce_out
                VerifyTable(2, "Retry with one scalar per key", TRUE, {{1,2},{2,NULL}})
                // An empty inner input resets each kind independently after the matching key.
                SELECT id, (SELECT MAX(val) FROM ce_child WHERE pid=id) AS item FROM ce_parent ;
                    WHERE EXISTS (SELECT * FROM ce_child WHERE pid=id) AND id IN (SELECT val FROM ce_child WHERE pid=id) ;
                    OR id < ALL (SELECT val FROM ce_child WHERE pid=id) ORDER BY id INTO CURSOR ce_out
                VerifyTable(2, "Refresh scalar, EXISTS, IN and ALL together", TRUE, {{1,2},{2,NULL}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD EmptyCastProjections(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ce_orders (id I, qty I NULL)
                INSERT INTO ce_orders VALUES (1,10)
                INSERT INTO ce_orders VALUES (2,20)
                CREATE CURSOR ce_keys (kid I)
                FOR VAR pass := 1 TO 3
                    IF pass == 2
                        INSERT INTO ce_keys VALUES (1)
                    ELSEIF pass == 3
                        DbSelectArea("ce_keys")
                        INDEX ON kid TAG bykid
                        SET ORDER TO 0
                    ENDIF
                    FOREACH VAR clause IN <STRING>{"", " AND kid=ce_orders.id"}
                        VAR inner := "(SELECT CAST(kid AS D) FROM ce_keys WHERE kid=999" + clause + ")"
                        FOREACH VAR op IN <STRING>{"=", "IN", "NOT IN", "= ANY", "<> ALL"}
                            VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect("SELECT id FROM ce_orders WHERE id " + op + " " + inner + ;
                                " INTO CURSOR ce_out") })
                            Check.Equal(1532u, failure:SubCode)
                            Check.False(Used("ce_out"))
                        NEXT
                        DbSelectArea("ce_orders")
                        DbGoTo(2)
                        _TALLY := 17
                        Check.Equal(1532u, Check.ThrowsAny<Error>({ => __SqlUpdate("UPDATE ce_orders SET qty=99 WHERE id NOT IN " + inner) }):SubCode)
                        Check.Equal(1532u, Check.ThrowsAny<Error>({ => __SqlUpdate("UPDATE ce_orders SET qty=" + inner) }):SubCode)
                        Check.Equal(1532u, Check.ThrowsAny<Error>({ => __SqlDelete("DELETE FROM ce_orders WHERE id NOT IN " + inner) }):SubCode)
                        Check.Equal(17, (INT)_TALLY)
                        Check.Equal("CE_ORDERS", Alias():ToUpperInvariant())
                    NEXT
                    SELECT id,qty,DELETED() AS gone FROM ce_orders ORDER BY id INTO CURSOR ce_out
                    VerifyTable(2, "Invalid empty projections cannot change rows", TRUE, {{1,10,FALSE},{2,20,FALSE}})
                NEXT
                VAR before := SqlOptimizationCount("InMemoryValueListExecutions")
                SELECT id FROM ce_orders WHERE id NOT IN (SELECT CAST(kid AS I NOT NULL) FROM ce_keys WHERE kid=999) INTO CURSOR ce_out
                VerifyTable(2, "Valid empty cast list", TRUE, {{1},{2}})
                IF !disabled
                    VerifySqlOptimization("InMemoryValueListExecutions", before)
                ENDIF
                SELECT IIF(id>0,qty,CAST(id AS D)) AS chosen FROM ce_orders INTO CURSOR ce_out
                VerifyTable(2, "Unreached casts remain conditional", TRUE, {{10},{20}})
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
