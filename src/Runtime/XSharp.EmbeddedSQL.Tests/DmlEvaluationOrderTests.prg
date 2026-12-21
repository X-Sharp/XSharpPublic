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
    END CLASS
END NAMESPACE
