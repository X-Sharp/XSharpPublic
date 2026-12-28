USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS CompactDmlTests
        PRIVATE CONST Joined := "UPDATE cd_t SET Qty = b.Delta FROM cd_a a JOIN cd_b b ON a.LinkId = b.LinkId " AS STRING
        PRIVATE CONST Keys := "WHERE cd_t.Grp = a.Grp AND (b.Slot = cd_t.Slot)" AS STRING
        PRIVATE CONST InFrom := "UPDATE t SET Qty = b.Delta FROM cd_a a JOIN cd_t t ON a.Grp = t.Grp " + ;
            "JOIN cd_b b ON b.LinkId = a.LinkId AND b.Slot = t.Slot " AS STRING

        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR saved := RuntimeState.Optimize
                TRY
                    SET OPTIMIZE ON
                    CREATE CURSOR cd_t (Id I, Grp I NULL, Slot I, Qty I)
                    INSERT INTO cd_t VALUES (1, 1, 10, 5)
                    INSERT INTO cd_t VALUES (2, 1, 10, 0)
                    INSERT INTO cd_t VALUES (3, 1, 20, 0)
                    INSERT INTO cd_t VALUES (4, 2, 10, 0)
                    INSERT INTO cd_t VALUES (5, 3, 10, 0)
                    INSERT INTO cd_t VALUES (6, .NULL., 10, 0)
                    CREATE CURSOR cd_a (Grp I NULL, LinkId I)
                    INSERT INTO cd_a VALUES (1, 1)
                    INSERT INTO cd_a VALUES (2, 2)
                    INSERT INTO cd_a VALUES (.NULL., 3)
                    CREATE CURSOR cd_b (LinkId I, Slot I, Delta I)
                    INSERT INTO cd_b VALUES (1, 10, 1)
                    INSERT INTO cd_b VALUES (1, 10, 9)
                    INSERT INTO cd_b VALUES (1, 10, 7)
                    INSERT INTO cd_b VALUES (1, 20, 15)
                    INSERT INTO cd_b VALUES (2, 10, 3)
                    INSERT INTO cd_b VALUES (3, 10, 88)
                    DbSelectArea("cd_t")
                    work()
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, affected AS INT, expected AS ARRAY, compact := TRUE AS LOGIC) AS VOID
            VAR before := SqlOptimizationCount("CompactDmlRows")
            __SqlUpdate(sql)
            Check.Equal(affected, (INT)_TALLY)
            VAR active := compact .AND. RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.True(SqlOptimizationCount("CompactDmlRows") - before == IIF(active, 1, 0), sql)
            SELECT Qty FROM cd_t ORDER BY Id INTO CURSOR cd_result
            VerifyTable(6, sql, TRUE, expected)
            DbSelectArea("cd_t")
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD FirstMatch(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                // Two targets share the first key. The next key differs only in the second source.
                Verify(Joined + Keys, 4, {{1}, {1}, {15}, {3}, {0}, {0}})
                Verify(Joined, 6, {{1}, {1}, {1}, {1}, {1}, {1}})
                Verify(Joined + "AND b.Delta > 99", 0, {{1}, {1}, {1}, {1}, {1}, {1}}, FALSE)
                Verify(InFrom + "WHERE t.Id <= 3", 3, {{1}, {1}, {15}, {1}, {1}, {1}})
                Verify(InFrom, 4, {{1}, {1}, {15}, {3}, {1}, {1}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MixedKeys(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR sql := Joined + "WHERE ((Id)) == (a.LinkId) AND (b.Slot) = (cd_t.Slot)"
                // The first duplicate has Delta 1. Only the residual requires searching past it.
                Verify(sql + " AND Qty < Delta", 2, {{9}, {3}, {0}, {0}, {0}, {0}}, FALSE)
                Verify(sql, 2, {{1}, {3}, {0}, {0}, {0}, {0}})
                Check.Equal(6, (INT)RecNo())

                // Rebuild the match list after an empty result, then skip the first duplicate.
                Verify(sql + " AND Delta > 99", 0, {{1}, {3}, {0}, {0}, {0}, {0}}, FALSE)
                Verify(sql + " AND Qty < Delta", 1, {{9}, {3}, {0}, {0}, {0}, {0}}, FALSE)
                Check.Equal(6, (INT)RecNo())

                // The integer key alone cannot identify the first qualifying tuple.
                CREATE CURSOR cd_codes (link I, label C(3), delta I)
                INSERT INTO cd_codes VALUES (1, "ABC", 1)
                INSERT INTO cd_codes VALUES (1, "AB", 9)
                CREATE CURSOR cd_pick (id I, code C(2), qty I)
                INSERT INTO cd_pick VALUES (1, "AB", 0)
                VAR before := SqlOptimizationCount("CompactDmlRows")
                UPDATE cd_pick SET qty = delta FROM cd_a a JOIN cd_codes b ON a.LinkId = b.link ;
                    WHERE (id) = a.LinkId AND code == label
                Check.Equal(before, SqlOptimizationCount("CompactDmlRows"))
                Check.Equal(1, (INT)_TALLY)
                DbGoTop()
                Check.Equal(9, (INT)FieldGet(3))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD Residuals(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                // Only the first target skips 1. The next physical match is 9, not 7.
                Verify(Joined + Keys + " AND cd_t.Qty < b.Delta", 4, {{9}, {1}, {15}, {3}, {0}, {0}}, FALSE)
                Verify(InFrom + "WHERE t.Qty < Delta", 1, {{9}, {9}, {15}, {3}, {0}, {0}}, FALSE)
                Verify(Joined + Keys + " AND SqlVolatileProbe(b.Delta) > 1", 4, {{9}, {9}, {15}, {3}, {0}, {0}}, FALSE)
                SET OPTIMIZE OFF
                Verify(Joined + Keys, 4, {{1}, {1}, {15}, {3}, {0}, {0}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DeleteOnce(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR before := SqlOptimizationCount("CompactDmlRows")
                DELETE cd_t FROM cd_a a, cd_b b WHERE cd_t.Grp = a.Grp AND b.Slot = cd_t.Slot
                Check.Equal(4, (INT)_TALLY)
                VerifySqlOptimization("CompactDmlRows", before)
                FOR VAR n := 1 TO 6
                    DbGoTo(n)
                    Check.Equal(n <= 4, Deleted())
                NEXT
            })
            RETURN
    END CLASS
END NAMESPACE
