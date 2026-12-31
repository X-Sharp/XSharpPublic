USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS OptimizerContractTests
        [Theory, InlineData("DBFCDX"), InlineData("DBFVFP"), InlineData("DBF"), InlineData("DBFNTX")];
        PUBLIC METHOD XBaseCandidates(driver AS STRING) AS VOID
            RunInEmbeddedSqlScope({ => XBasePredicateTests.CheckDriver(System.IO.Path.Combine(SetDefault(), "items.dbf"), driver) }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IndependentAccessAttempts(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR oc_range (id I, flag L)
                INSERT INTO oc_range VALUES (1, TRUE)
                INSERT INTO oc_range VALUES (2, FALSE)
                INSERT INTO oc_range VALUES (3, TRUE)
                INDEX ON id TAG byid
                OrdSetFocus(0)
                SELECT id FROM oc_range WHERE id >= 1 AND flag ORDER BY id INTO CURSOR oc_check
                VerifyTable(2, "All-match candidate still checks residual", TRUE, {{1},{3}})
                SELECT COUNT(*) AS n FROM oc_range WHERE id > 3 INTO CURSOR oc_check
                VerifyTable(1, "Empty candidate", TRUE, {{0}})
                SELECT id FROM oc_range WHERE id = 2 OR flag ORDER BY id INTO CURSOR oc_check
                VerifyTable(3, "Incomplete OR checks remaining rows", TRUE, {{1},{2},{3}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CandidateRecordOrder(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR oc_target (id I, picked I)
                INSERT INTO oc_target VALUES (1, 0)
                CREATE CURSOR oc_feed (id I, seq I)
                INSERT INTO oc_feed VALUES (1, 30)
                INSERT INTO oc_feed VALUES (1, 20)
                INSERT INTO oc_feed VALUES (1, 10)
                INSERT INTO oc_feed VALUES (2, 40)
                DbGoTo(1)
                DbDelete()
                INDEX ON id TAG byid
                INDEX ON seq TAG byseq

                // The cross-product scan follows the active order. UPDATE takes the first visible physical match.
                FOREACH VAR hideDeleted IN <LOGIC>{FALSE, TRUE}
                    SetDeleted(hideDeleted)
                    SELECT f.seq FROM oc_target t, oc_feed f WHERE t.id = 1 AND f.id = 1 INTO CURSOR oc_out
                    IF hideDeleted
                        VerifyTable(2, "Visible ordered candidates", TRUE, {{10}, {20}})
                    ELSE
                        VerifyTable(3, "All ordered candidates", TRUE, {{10}, {20}, {30}})
                    ENDIF
                    SELECT oc_target
                    UPDATE oc_target SET picked = f.seq FROM oc_feed f WHERE oc_target.id = f.id AND f.id = 1
                    Check.Equal(1, (INT)_TALLY)
                    DbGoTo(1)
                    Check.Equal(IIF(hideDeleted, 20, 30), (INT)FieldGet(2))
                    SELECT oc_feed
                    Check.Equal(2, (INT)OrdNumber())
                    Check.Equal(hideDeleted, SetDeleted())
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD OuterJoinAccess(disabled AS LOGIC, filtered AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR oc_left (Id I)
                INSERT INTO oc_left VALUES (1)
                INSERT INTO oc_left VALUES (2)
                CREATE CURSOR oc_right (Id I)
                INSERT INTO oc_right VALUES (1)
                VAR sql := "SELECT a.Id, b.Id AS MatchId FROM oc_left a LEFT JOIN oc_right b ON a.Id = b.Id" + ;
                    IIF(filtered, " WHERE b.Id IS NULL", "") + " INTO CURSOR oc_out"
                VAR reason := IIF(disabled, "AccessPlanFallbackOptimizationsDisabled", ;
                    IIF(filtered, "AccessPlanFallbackAlternativePlan", "AccessPlanFallbackNoPredicate"))

                // The same join must finish its ON checks before replacing an open target.
                FOREACH VAR replacing IN <LOGIC>{FALSE, TRUE}
                    VAR streams := SqlOptimizationCount("StreamingOuterJoins")
                    VAR fallbacks := SqlOptimizationCount("AccessPlanFallbacks")
                    VAR plans := SqlOptimizationCount(reason)
                    __SqlSelect(sql)
                    Check.Equal(IIF(disabled .OR. replacing, 0, 1), SqlOptimizationCount("StreamingOuterJoins") - streams)
                    Check.Equal(1, SqlOptimizationCount("AccessPlanFallbacks") - fallbacks)
                    Check.Equal(1, SqlOptimizationCount(reason) - plans)
                    Check.Equal(IIF(filtered, 1, 2), (INT)_TALLY)
                    IF filtered
                        VerifyTable(1, sql, replacing, {{2, NULL}})
                    ELSE
                        VerifyTable(2, sql, replacing, {{1, 1}, {2, NULL}})
                    ENDIF
                NEXT
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
