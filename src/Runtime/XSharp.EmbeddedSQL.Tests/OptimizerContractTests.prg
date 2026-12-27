USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS OptimizerContractTests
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
