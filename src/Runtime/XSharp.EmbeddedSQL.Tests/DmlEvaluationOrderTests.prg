USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS DmlEvaluationOrderTests
        PRIVATE STATIC METHOD CreateFeed() AS VOID
            CREATE CURSOR ed_feed (sid I, delta I)
            INSERT INTO ed_feed VALUES (1, 1)
            INSERT INTO ed_feed VALUES (1, 99)
            INSERT INTO ed_feed VALUES (2, 2)
            INSERT INTO ed_feed VALUES (2, 99)
            INSERT INTO ed_feed VALUES (4, 99)
            INSERT INTO ed_feed VALUES (5, 99)
            INDEX ON delta TAG bydelta
            SET ORDER TO 0
            DbSelectArea("ed_target")
            RETURN

        PRIVATE STATIC METHOD Verify(disabled AS LOGIC, optimize AS LOGIC, sql AS STRING, isDelete AS LOGIC, ;
                changed AS INT, failedAt AS INT, joined := FALSE AS LOGIC, assignment := FALSE AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ed_target (id I, qty I NULL, stamp I)
                INSERT INTO ed_target VALUES (1, 1, 0)
                INSERT INTO ed_target VALUES (2, 0, 0)
                INSERT INTO ed_target VALUES (3, .NULL., 0)
                INDEX ON id TAG byid
                INDEX ON qty TAG byqty
                SET ORDER TO 0
                IF joined
                    CreateFeed()
                ENDIF
                DbGoTo(1)
                VAR saved := RuntimeState.Optimize
                VAR area := RuntimeState.Workareas:CurrentWorkarea
                LOCAL execute := { =>
                    IF isDelete
                        __SqlDelete(sql)
                    ELSE
                        __SqlUpdate(sql)
                    ENDIF
                } AS Action
                TRY
                    RuntimeState.Optimize := optimize
                    _TALLY := 77
                    IF failedAt > 0
                        IF assignment
                            VAR failure := Check.ThrowsAny<XSharp.RDD.RddError>(execute)
                            Check.IsType<OverflowException>(failure:InnerException)
                        ELSE
                            Check.ThrowsAny<OverflowException>(execute)
                        ENDIF
                        Check.Equal(77, (INT)_TALLY)
                        Check.Equal(failedAt, (INT)RecNo())
                    ELSE
                        execute()
                        Check.Equal(changed, (INT)_TALLY)
                    ENDIF
                    Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
                    Check.Equal(0, (INT)IndexOrd())
                    FOR VAR n := 1 TO 3
                        DbGoTo(n)
                        Check.Equal(IIF(!isDelete .AND. n <= changed, n, 0), (INT)FieldGet(3))
                        Check.Equal(isDelete .AND. n <= changed, Deleted())
                    NEXT
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD JoinedFirstMatchAndEmptyFeed(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ed_target (id I, stamp I)
                INSERT INTO ed_target VALUES (1, 0)
                INSERT INTO ed_target VALUES (2, 0)
                INSERT INTO ed_target VALUES (3, 0)
                CreateFeed()
                UPDATE ed_target SET stamp=s.delta FROM ed_feed s WHERE ed_target.id=s.sid
                Check.Equal(2, (INT)_TALLY)
                SELECT id, stamp FROM ed_target ORDER BY id INTO CURSOR ed_out
                VerifyTable(3, "First source per target", TRUE, {{1,1},{2,2},{3,0}})
                CREATE CURSOR ed_empty (sid I)
                DELETE ed_target FROM ed_empty e WHERE ed_target.id=e.sid
                Check.Equal(0, (INT)_TALLY)
                DbSelectArea("ed_target")
                Check.Equal(3, (INT)RecNo())
                Check.False(Deleted())
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD IndexedPredicate(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            FOREACH VAR isDelete IN <LOGIC>{FALSE, TRUE}
                VAR prefix := IIF(isDelete, "DELETE FROM ed_target WHERE ", "UPDATE ed_target SET stamp = id WHERE ")
                VAR probe := "CAST(id + 2147483646.0 AS I) > 0"
                Verify(disabled, optimize, prefix + probe + " AND id = 1", isDelete, 1, 2)
                Verify(disabled, optimize, prefix + "id = 1 AND " + probe, isDelete, 1, 0)
                Verify(disabled, optimize, prefix + "id <= 2 AND (" + probe + " AND id = 1)", isDelete, 1, 2)
                // FALSE short-circuits the cast. UNKNOWN must still evaluate it.
                VAR nullable := "qty = 1 AND CAST(id + 2147483645.0 AS I) > 0"
                Verify(disabled, optimize, prefix + nullable, isDelete, 1, 3)
                Verify(disabled, optimize, prefix + "qty IS NOT NULL AND " + nullable, isDelete, 1, 0)
            NEXT
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD JoinedPredicate(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            FOREACH VAR isDelete IN <LOGIC>{FALSE, TRUE}
                VAR prefix := IIF(isDelete, "DELETE ed_target", "UPDATE ed_target SET stamp = s.delta") + " FROM ed_feed s WHERE "
                VAR probe := "CAST(s.delta + 2147483600.0 AS I) > 0"
                // The second target encounters the first target's duplicate before its own match.
                // Joined DELETE defers writes until all matches are known.
                VAR changed := IIF(isDelete, 0, 1)
                FOREACH VAR key IN <STRING>{"ed_target.id = s.sid", "((sid)) == (id)"}
                    Verify(disabled, optimize, prefix + probe + " AND " + key, isDelete, changed, 2, TRUE)
                    Verify(disabled, optimize, prefix + probe + " AND " + key + " AND s.delta <= 2", isDelete, changed, 2, TRUE)
                    Verify(disabled, optimize, prefix + key + " AND " + probe, isDelete, 2, 0, TRUE)
                NEXT
            NEXT
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD FirstMatchingAssignment(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            VAR assignment := " SET stamp = CAST(s.delta + 2147483600.0 AS I) - 2147483600 FROM "
            Verify(disabled, optimize, "UPDATE p" + assignment + "ed_target p JOIN ed_feed s ON p.id = s.sid", FALSE, 2, 0, TRUE)
            Verify(disabled, optimize, "UPDATE ed_target" + assignment + ;
                "ed_feed s WHERE ed_target.id = s.sid AND (ed_target.id = 1 OR s.delta = 99)", FALSE, 1, 2, TRUE, TRUE)
            RETURN

        PRIVATE CONST Scalar := "(SELECT f.delta FROM ed_feed f WHERE f.sid = ed_target.id)" AS STRING

        PRIVATE STATIC METHOD WithScalarRows(disabled AS LOGIC, optimize AS LOGIC, indexed AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR ed_feed (sid I, delta I)
                INSERT INTO ed_feed VALUES (1, 10)
                INSERT INTO ed_feed VALUES (3, 30)
                IF indexed
                    INDEX ON sid TAG bysid
                    SET ORDER TO 0
                ENDIF
                CREATE CURSOR ed_target (id I, qty I NULL, stamp I)
                INSERT INTO ed_target VALUES (1, 0, 0)
                INSERT INTO ed_target VALUES (2, 0, 0)
                INSERT INTO ed_target VALUES (3, .NULL., 0)
                IF indexed
                    INDEX ON id TAG byid
                    SET ORDER TO 0
                ENDIF
                DbGoTo(1)
                VAR saved := RuntimeState.Optimize
                TRY
                    RuntimeState.Optimize := optimize
                    work()
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE, TRUE, TRUE), InlineData(FALSE, TRUE, FALSE), InlineData(FALSE, FALSE, TRUE), InlineData(TRUE, TRUE, TRUE)];
        PUBLIC METHOD OriginalCorrelationKey(disabled AS LOGIC, optimize AS LOGIC, indexed AS LOGIC) AS VOID
            WithScalarRows(disabled, optimize, indexed, { =>
                // VFP uses the old correlation key but the new id outside the subquery.
                __SqlUpdate("UPDATE ed_target SET id=id+1, qty=id+" + Scalar + ", stamp=id")
                Check.Equal(3, (INT)_TALLY)
                SELECT id, qty, stamp FROM ed_target INTO CURSOR ed_result
                VerifyTable(3, "Original scalar, sequential assignments", TRUE, {{2,12,2}, {3,NULL,3}, {4,34,4}})
                UPDATE ed_target SET id=id-1, qty=id+(SELECT COUNT(*) FROM ed_feed f WHERE f.sid=ed_target.id)
                SELECT id, qty FROM ed_target INTO CURSOR ed_result
                VerifyTable(3, "A cardinality-safe evaluator still needs the old key", TRUE, {{1,1}, {2,3}, {3,3}})
            })
            RETURN

        PRIVATE STATIC METHOD ExpectCardinalityError(execute AS Action) AS VOID
            VAR area := RuntimeState.Workareas:CurrentWorkarea
            _TALLY := 77
            VAR failure := Check.ThrowsAny<Error>(execute)
            Check.Contains("more than one record", failure:Message)
            Check.False(Used("ed_result"))
            Check.Equal(77, (INT)_TALLY)
            Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
            RETURN

        [Theory, InlineData(FALSE, TRUE, TRUE), InlineData(FALSE, TRUE, FALSE), InlineData(FALSE, FALSE, TRUE), InlineData(TRUE, TRUE, TRUE)];
        PUBLIC METHOD ScalarQualification(disabled AS LOGIC, optimize AS LOGIC, indexed AS LOGIC) AS VOID
            WithScalarRows(disabled, optimize, indexed, { =>
                INSERT INTO ed_feed VALUES (3, 31)
                DbSelectArea("ed_target")
                VAR predicate := "0 < " + Scalar
                FOREACH VAR clause IN <STRING>{predicate, "id=3 OR " + predicate, "qty=0 AND " + predicate}
                    ExpectCardinalityError({ => __SqlSelect("SELECT id FROM ed_target WHERE " + clause + " INTO CURSOR ed_result") })
                    ExpectCardinalityError({ => __SqlUpdate("UPDATE ed_target SET stamp=7 WHERE " + clause) })
                    ExpectCardinalityError({ => __SqlDelete("DELETE FROM ed_target WHERE " + clause) })
                NEXT
                VAR sql := "UPDATE ed_target SET stamp=9, qty=" + Scalar
                DbGoTo(2)
                ExpectCardinalityError({ => __SqlUpdate(sql) })
                Check.Equal(2, (INT)RecNo())
                FOR VAR n := 1 TO 3
                    DbGoTo(n)
                    Check.False(Deleted())
                    Check.Equal(0, (INT)FieldGet(3))
                NEXT
                __SqlUpdate(sql + " WHERE id<>3")
                Check.Equal(2, (INT)_TALLY)
                FOREACH VAR clause IN <STRING>{"id<>3 AND " + predicate, "(" + predicate + " AND id<>3)"}
                    __SqlSelect("SELECT id,qty FROM ed_target WHERE " + clause + " INTO CURSOR ed_result")
                    VerifyTable(1, "Exclude duplicate scalar keys", TRUE, {{1,10}})
                    __SqlUpdate("UPDATE ed_target SET stamp=stamp+1 WHERE " + clause)
                    Check.Equal(1, (INT)_TALLY)
                NEXT
                __SqlDelete("DELETE FROM ed_target WHERE " + predicate + " AND id<>3")
                Check.Equal(1, (INT)_TALLY)
                DbSelectArea("ed_target")
                FOR VAR n := 1 TO 3
                    DbGoTo(n)
                    Check.Equal(n == 1, Deleted())
                    Check.Equal(IIF(n == 1, 11, IIF(n == 2, 9, 0)), (INT)FieldGet(3))
                NEXT
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD JoinedScalarReplay(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithScalarRows(disabled, optimize, TRUE, { =>
                CREATE CURSOR ed_map (mid I, datum I)
                INSERT INTO ed_map VALUES (1, 6)
                INSERT INTO ed_map VALUES (1, 7)
                INSERT INTO ed_map VALUES (3, 8)
                __SqlUpdate("UPDATE ed_target SET qty=" + Scalar + ", stamp=NVL(s.datum,99)" + ;
                    " FROM ed_target LEFT JOIN ed_map s ON s.mid=ed_target.id")
                Check.Equal(3, (INT)_TALLY)
                SELECT id, qty, stamp FROM ed_target INTO CURSOR ed_result
                VerifyTable(3, "First match and null extension survive replay", TRUE, {{1,10,6}, {2,NULL,99}, {3,30,8}})
                __SqlUpdate("UPDATE ed_target SET qty=" + Scalar + "+s.datum FROM ed_map s WHERE ed_target.id=s.mid")
                Check.Equal(2, (INT)_TALLY)
                SELECT id, qty FROM ed_target INTO CURSOR ed_result
                VerifyTable(3, "Single source preserves the first match", TRUE, {{1,16}, {2,NULL}, {3,38}})
            })
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD ScalarAssignmentFailure(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            WithScalarRows(disabled, optimize, TRUE, { =>
                _TALLY := 77
                VAR failure := Check.ThrowsAny<XSharp.RDD.RddError>({ =>
                    __SqlUpdate("UPDATE ed_target SET qty=" + Scalar + ", stamp=CAST(id+2147483646.0 AS I)")
                })
                Check.IsType<OverflowException>(failure:InnerException)
                Check.Equal(77, (INT)_TALLY)
                Check.Equal(2, (INT)RecNo())
                SELECT id, qty, stamp FROM ed_target INTO CURSOR ed_result
                VerifyTable(3, "Ordinary write failure retains earlier updates", TRUE, ;
                    {{1,10,2147483647}, {2,0,0}, {3,NULL,0}})
            })
            RETURN
    END CLASS
END NAMESPACE
