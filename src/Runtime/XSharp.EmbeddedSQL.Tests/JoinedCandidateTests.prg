USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS JoinedCandidateTests
        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SmallJoin(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR saved := RuntimeState.Optimize
                TRY
                    SET OPTIMIZE ON
                    CREATE CURSOR destrows (id I, qty I)
                    CREATE CURSOR feed (sid I, delta I)
                    FOR VAR n := 1 TO 4
                        INSERT INTO destrows VALUES (n, 0)
                        INSERT INTO feed VALUES (2, n)
                    NEXT
                    SELECT destrows
                    VAR hashes := SqlOptimizationCount("HashJoins")
                    UPDATE destrows SET qty = f.delta FROM feed f WHERE destrows.id = f.sid
                    Check.Equal(1, (INT)_TALLY)
                    Check.Equal(hashes, SqlOptimizationCount("HashJoins"))
                    DbGoTo(2)
                    Check.Equal(1, (INT)FieldGet(2))

                    INSERT INTO feed VALUES (3, 5)
                    UPDATE destrows SET qty = f.delta FROM feed f WHERE destrows.id = f.sid AND f.delta > destrows.qty
                    Check.Equal(2, (INT)_TALLY)
                    VerifySqlOptimization("HashJoins", hashes)
                    DbGoTo(2)
                    Check.Equal(2, (INT)FieldGet(2))
                    DbGoTo(3)
                    Check.Equal(5, (INT)FieldGet(2))
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ProbeTarget(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                DbGoTo(1024)
                DbDelete()
                CREATE CURSOR feed (sid I NULL, delta I)
                INSERT INTO feed VALUES (2, 0)
                INSERT INTO feed VALUES (9, 3)
                INSERT INTO feed VALUES (2, 5)
                INSERT INTO feed VALUES (2, 7)
                INSERT INTO feed VALUES (.NULL., 8)
                INSERT INTO feed VALUES (2000, 9)
                INSERT INTO feed VALUES (101, 10)
                DbDelete()
                DbGoTo(4)
                SET DELETED ON
                VAR filters := SqlOptimizationCount("JoinKeyFilters")
                VAR probes := SqlOptimizationCount("JoinKeyProbes")
                // Key 2 becomes 9. Each physical target must still be visited once.
                UPDATE broad_rows SET Twin = Twin + 7, Extra = f.delta FROM feed f ;
                    WHERE broad_rows.Twin = f.sid AND f.delta > broad_rows.Extra
                Check.Equal(2, (INT)_TALLY)
                VerifySqlOptimization("JoinKeyFilters", filters)
                Check.Equal(IIF(disabled, 0, 3), SqlOptimizationCount("JoinKeyProbes") - probes)
                Check.Equal("FEED", Alias())
                Check.Equal(4, (INT)RecNo())
                SELECT broad_rows
                Check.Equal(1024, (INT)RecNo())
                Check.True(Deleted())
                Check.Equal(2, (INT)FieldGet(3))
                DbGoTo(1023)
                Check.Equal(9, (INT)FieldGet(3))
                Check.Equal(5, (INT)FieldGet(8))
                DbGoTo(1016)
                Check.Equal(16, (INT)FieldGet(3))

                // Id 2 is outside the target range. Its last candidate has no match.
                VAR broad := SqlOptimizationCount("BroadRangePlans")
                DELETE broad_rows FROM feed f WHERE broad_rows.Id = f.sid AND broad_rows.Rev <= 1022
                VerifySqlOptimization("BroadRangePlans", broad)
                Check.Equal(1, (INT)_TALLY)
                Check.Equal(IIF(disabled, 1024, 1022), (INT)RecNo())
                DbGoTo(1016)
                Check.True(Deleted())
                DbGoTo(0)
                DELETE broad_rows FROM feed f WHERE broad_rows.Id = f.sid AND broad_rows.Id IN (2001, 2000)
                Check.Equal(0, (INT)_TALLY)
                Check.Equal(!disabled, Eof())
                Check.True(SetDeleted())
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ProbeSource(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                UPDATE broad_rows SET Extra = Twin
                DbGoTo(1018)
                DbDelete()
                DbGoTo(512)
                CREATE CURSOR destrows (seq I, wanted I, cutoff I, picked I)
                INSERT INTO destrows VALUES (1, 2, 1023, 0)
                INSERT INTO destrows VALUES (2, 7, 0, 0)
                INSERT INTO destrows VALUES (3, 2, 0, 0)
                INSERT INTO destrows VALUES (4, 99, 0, 0)
                INSERT INTO destrows VALUES (5, 11, 0, 0)
                DbDelete()
                INSERT INTO destrows VALUES (6, 12, 0, 0)
                INDEX ON seq TAG byseq
                OrdSetFocus(0)
                SET DELETED ON
                VAR probes := SqlOptimizationCount("JoinKeyProbes")
                VAR filters := SqlOptimizationCount("JoinKeyFilters")
                // Two targets with the same key choose different physical duplicates.
                UPDATE destrows SET picked = b.Rev FROM broad_rows b ;
                    WHERE destrows.wanted = b.Twin AND b.Rev > destrows.cutoff AND destrows.seq IN (1, 2, 3, 5)
                Check.Equal(2, (INT)_TALLY)
                Check.Equal(IIF(disabled, 6, 5), (INT)RecNo())
                VerifySqlOptimization("JoinKeyFilters", filters)
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("JoinKeyProbes") - probes)
                DbGoTo(1)
                Check.Equal(1024, (INT)FieldGet(4))
                DbGoTo(3)
                Check.Equal(1023, (INT)FieldGet(4))

                filters := SqlOptimizationCount("JoinKeyFilters")
                UPDATE destrows SET picked = b.Id FROM broad_rows b ;
                    WHERE ((Twin)) == (wanted) AND b.Rev > cutoff AND destrows.seq IN (1, 2, 3, 5)
                Check.Equal(2, (INT)_TALLY)
                Check.Equal(IIF(disabled, 6, 5), (INT)RecNo())
                VerifySqlOptimization("JoinKeyFilters", filters)
                DbGoTo(1)
                Check.Equal(1, (INT)FieldGet(4))
                DbGoTo(3)
                Check.Equal(2, (INT)FieldGet(4))

                SET DELETED OFF
                UPDATE destrows SET picked = b.Rev FROM broad_rows b ;
                    WHERE b.Twin = destrows.wanted AND b.Rev IN (1018, 1024, 1024)
                Check.Equal(3, (INT)_TALLY)
                DbGoTo(3)
                Check.Equal(1024, (INT)FieldGet(4))

                // Extra holds the same keys without a tag. Restrict the hash instead.
                probes := SqlOptimizationCount("JoinKeyProbes")
                VAR builds := SqlOptimizationCount("LeftBuildHashJoins")
                DELETE destrows FROM broad_rows b WHERE destrows.wanted = b.Extra AND destrows.seq IN (1, 2, 3)
                VerifySqlOptimization("LeftBuildHashJoins", builds)
                Check.Equal(probes, SqlOptimizationCount("JoinKeyProbes"))
                Check.Equal(3, (INT)_TALLY)
                Check.Equal(IIF(disabled, 6, 3), (INT)RecNo())
                DbGoTo(2)
                Check.True(Deleted())
                SELECT broad_rows
                Check.Equal(512, (INT)RecNo())
                Check.Equal(0, (INT)IndexOrd())
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TargetInFrom(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                DbGoTo(5)
                DbDelete()
                CREATE CURSOR feed (sid I, delta I)
                INSERT INTO feed VALUES (5, 7)
                INSERT INTO feed VALUES (3, 10)
                INSERT INTO feed VALUES (3, 20)
                INSERT INTO feed VALUES (1049, 30)
                SET DELETED ON
                SELECT broad_rows
                VAR filters := SqlOptimizationCount("JoinKeyFilters")
                UPDATE b SET Extra = f.delta FROM broad_rows b JOIN feed f ON b.Rev = f.sid
                Check.Equal(2, (INT)_TALLY)
                Check.Equal(1057, (INT)RecNo())
                DbGoTo(3)
                Check.Equal(10, (INT)FieldGet(8))
                DbGoTo(5)
                Check.Equal(1, (INT)FieldGet(8))

                CREATE CURSOR wanted (keyval I)
                INSERT INTO wanted VALUES (3)
                INSERT INTO wanted VALUES (1049)
                SELECT broad_rows
                DELETE b FROM feed f, broad_rows b, wanted w ;
                    WHERE b.Rev = f.sid AND b.Rev = w.keyval AND b.Rev <= 1024
                Check.Equal(1, (INT)_TALLY)
                Check.Equal(1057, (INT)RecNo())
                DbGoTo(3)
                Check.True(Deleted())
                DbGoTo(1049)
                Check.False(Deleted())
                Check.Equal(30, (INT)FieldGet(8))

                // No visible match remains. Keep the last physical WHERE candidate, on a word boundary.
                DbGoTo(1024)
                DbDelete()
                DbGoTo(0)
                UPDATE broad_rows SET Extra = f.delta FROM feed f ;
                    WHERE broad_rows.Rev = f.sid AND broad_rows.Rev <= 1024
                Check.Equal(0, (INT)_TALLY)
                Check.Equal(IIF(disabled, 1057, 1024), (INT)RecNo())
                Check.Equal(!disabled, Deleted())
                Check.Equal(IIF(disabled, 0, 3), SqlOptimizationCount("JoinKeyFilters") - filters)
            }, 1057)
            RETURN

        [Fact];
        PUBLIC METHOD TypedKeys() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CREATE CURSOR feed (dayval D, amount N(8,2))
                INSERT INTO feed VALUES ({^2024-01-02}, 2)
                INSERT INTO feed VALUES ({^2024-01-04}, 4)
                INSERT INTO feed VALUES ({^2023-01-01}, -1.25)
                VAR filters := SqlOptimizationCount("JoinKeyFilters")
                UPDATE broad_rows SET Extra = 5 FROM feed f WHERE f.dayval = broad_rows.DayKey
                Check.Equal(2, (INT)_TALLY)
                DELETE feed FROM broad_rows b WHERE b.Qty = feed.amount
                Check.Equal(2, (INT)_TALLY)
                Check.Equal(filters + 2, SqlOptimizationCount("JoinKeyFilters"))
                Check.Equal(3, (INT)RecNo())
                Check.False(Deleted())
            }, 1024)
            RETURN

        [Fact];
        PUBLIC METHOD GuardsAndFallback() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                UPDATE broad_rows SET Twin = IIF(Id <= 129, 2, 0)
                CREATE CURSOR feed (sid I)
                INSERT INTO feed VALUES (2)
                SELECT broad_rows
                VAR probes := SqlOptimizationCount("JoinKeyProbes")
                OrdSetFocus("byid")
                UPDATE broad_rows SET Extra = 1 FROM feed f WHERE broad_rows.Id = f.sid
                Check.Equal(1, (INT)_TALLY)
                Check.Equal(1, (INT)IndexOrd())
                OrdSetFocus(0)
                DbSetFilter("Id = 99")
                UPDATE broad_rows SET Extra = 2 FROM feed f WHERE broad_rows.Id = f.sid
                Check.Equal(1, (INT)_TALLY)
                DbSetFilter(NULL)
                UPDATE broad_rows SET Extra = SqlVolatileProbe(f.sid) FROM feed f WHERE broad_rows.Id = f.sid
                Check.Equal(1, (INT)_TALLY)
                Check.True(MakeTransactable())
                BEGIN TRANSACTION
                TRY
                    DELETE broad_rows FROM feed f WHERE broad_rows.Id = f.sid
                    Check.Equal(1, (INT)_TALLY)
                FINALLY
                    ROLLBACK
                END TRY
                SET OPTIMIZE OFF
                UPDATE broad_rows SET Extra = 4 FROM feed f WHERE broad_rows.Id = f.sid
                Check.Equal(1, (INT)_TALLY)
                Check.Equal(probes, SqlOptimizationCount("JoinKeyProbes"))

                // The 129th match exceeds the budget. Discard the partial list.
                SET OPTIMIZE ON
                VAR fallbacks := SqlOptimizationCount("JoinKeyFallbacks")
                VAR hashes := SqlOptimizationCount("HashJoins")
                DELETE broad_rows FROM feed f WHERE broad_rows.Twin = f.sid
                VerifySqlOptimization("JoinKeyFallbacks", fallbacks)
                VerifySqlOptimization("HashJoins", hashes)
                Check.Equal(129, (INT)_TALLY)
                Check.Equal(1024, (INT)RecNo())
                Check.True(Deleted())

                // Reverse the lookup. Hide the first duplicate and keep physical order on fallback.
                RECALL ALL
                DbGoTo(896)
                DbDelete()
                SET DELETED ON
                SELECT feed
                fallbacks := SqlOptimizationCount("JoinKeyFallbacks")
                UPDATE feed SET sid = b.Rev FROM broad_rows b WHERE feed.sid = b.Twin
                VerifySqlOptimization("JoinKeyFallbacks", fallbacks)
                Check.Equal(1, (INT)_TALLY)
                Check.Equal(897, (INT)FieldGet(1))
            }, 1024)
            RETURN
    END CLASS
END NAMESPACE
