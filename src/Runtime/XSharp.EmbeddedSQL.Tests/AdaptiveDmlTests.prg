USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS AdaptiveDmlTests
        // Id runs backwards. Rev is the physical record number.
        PRIVATE STATIC METHOD VerifyTarget(affected AS INT, lastCandidate AS INT) AS VOID
            Check.Equal(affected, (INT)_TALLY)
            VAR optimized := RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.Equal(IIF(optimized, lastCandidate, 1024), (INT)RecNo())
            Check.Equal(0, (INT)IndexOrd())
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD PhysicalCandidates(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                // Id 7 is excluded by an indexed range but examined for an unindexed residual.
                VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
                UPDATE broad_rows SET Extra = 5 WHERE Id IN (7, 31, 980, 31, .NULL.) AND Rev <= 1000
                VerifyTarget(2, 994)
                Check.Equal(scanned, QueryOptimizerDiagnostic("IndexRangeEntriesScanned"))
                DELETE FROM broad_rows WHERE Id IN (7, 31, 980) AND Extra = 5
                VerifyTarget(2, 1018)

                SET DELETED ON
                UPDATE broad_rows SET Extra = 9 WHERE Id IN (31, 977)
                VerifyTarget(1, 994)
                Check.True(SetDeleted())
                DbGoTo(994)
                Check.True(Deleted())
                Check.Equal(5, (INT)FieldGet(8))
                DbGoTo(48)
                Check.Equal(9, (INT)FieldGet(8))

                // BOF must remain on the first visible record after a physical probe.
                DbGoTo(1)
                DbDelete()
                DbGoTop()
                DbSkip(-1)
                Check.Equal(2, (INT)RecNo())
                DELETE FROM broad_rows WHERE Id IN (7, 31) AND Rev < 100
                VerifyTarget(0, 2)
                Check.Equal(!disabled, Bof())
                DbGoTo(0)
                UPDATE broad_rows SET Extra = 0 WHERE Id = 2000
                VerifyTarget(0, 1025)
                Check.Equal(!disabled, Eof())
                SET OPTIMIZE OFF
                DELETE FROM broad_rows WHERE Id = 2000
                VerifyTarget(0, 1025)
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IndexedMutation(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                OrdDescend("byid",, TRUE)
                OrdSetFocus(0)
                VAR broad := SqlOptimizationCount("BroadRangePlans")
                UPDATE broad_rows SET Id = Id + 1 WHERE Id BETWEEN 33 AND 992
                VerifyTarget(960, 992)
                VerifySqlOptimization("BroadRangePlans", broad)

                // Include the deleted last candidate when positioning, but skip its write.
                DbGoTo(992)
                DbDelete()
                SET DELETED ON
                broad := SqlOptimizationCount("BroadRangePlans")
                DELETE FROM broad_rows WHERE Rev BETWEEN 33 AND 992
                VerifyTarget(959, 992)
                VerifySqlOptimization("BroadRangePlans", broad)
                Check.True(SetDeleted())
                FOR VAR n := 1 TO 1024
                    DbGoTo(n)
                    VAR changed := n >= 33 .AND. n <= 992
                    Check.Equal(1025 - n + IIF(changed, 1, 0), (INT)FieldGet(1))
                    Check.Equal(changed, Deleted())
                NEXT
            }, 1024)
            RETURN

        [Theory, InlineData(256, 256, 0, 0), InlineData(257, 257, 1, 0)];
        [InlineData(257, 257, 0, 512)];
        [InlineData(8192, 257, 1, 0), InlineData(8193, 512, 0, 0), InlineData(8193, 513, 1, 0)];
        PUBLIC METHOD DeferredDeleteBoundary(size AS INT, hits AS INT, promotions AS INT, budget AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR dmlfeed (cutoff I)
                INSERT INTO dmlfeed VALUES (hits)
                CREATE CURSOR dmlrows (id I)
                FOR VAR n := 1 TO size
                    DbAppend()
                    FieldPut(1, n)
                NEXT
                // At 8193 records the first 256 matches are too sparse. Wait for the next resize.
                VAR before := SqlOptimizationCount("DeferredDeleteBitmaps")
                VAR spills := SqlOptimizationCount("HashRowSpills")
                VAR saved := RuntimeState.SqlTemporaryIndexMemoryLimit
                TRY
                    IF budget > 0
                        RuntimeState.SqlTemporaryIndexMemoryLimit := budget
                    ENDIF
                    DELETE dmlrows FROM dmlfeed f WHERE dmlrows.id <= f.cutoff
                FINALLY
                    RuntimeState.SqlTemporaryIndexMemoryLimit := saved
                END TRY
                Check.Equal(budget > 0, SqlOptimizationCount("HashRowSpills") > spills)
                Check.Equal(promotions, SqlOptimizationCount("DeferredDeleteBitmaps") - before)
                Check.Equal(hits, (INT)_TALLY)
                Check.Equal(size, (INT)RecNo())
                FOR VAR n := 1 TO size
                    DbGoTo(n)
                    Check.Equal(n <= hits, Deleted())
                NEXT
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD CreateDeleteFeed() AS VOID
            CREATE CURSOR dmlfeed (grp I)
            INSERT INTO dmlfeed VALUES (1)
            INSERT INTO dmlfeed VALUES (1)
            DbSelectArea("broad_rows")
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD DeferredDeleteReplay(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CreateDeleteFeed()
                RuntimeState.Optimize := optimize
                DbGoTo(512)
                DbDelete()
                SET DELETED ON
                VAR before := SqlOptimizationCount("DeferredDeleteBitmaps")
                // Even physical records match twice. Record 512 is already deleted and 961 is a miss.
                DELETE broad_rows FROM dmlfeed f WHERE broad_rows.Extra = f.grp AND broad_rows.Rev <= 961
                VerifyTarget(479, 961)
                DELETE FROM broad_rows WHERE NOT EXISTS (SELECT f.grp FROM dmlfeed f WHERE f.grp = broad_rows.Extra)
                VerifyTarget(512, 1024)
                Check.Equal(IIF(disabled .OR. !optimize, 0, 2), SqlOptimizationCount("DeferredDeleteBitmaps") - before)
                FOR VAR n := 1 TO 1024
                    DbGoTo(n)
                    Check.Equal(n <= 961 .OR. n % 2 == 1, Deleted())
                NEXT
            }, 1024)
            RETURN

        [Fact];
        PUBLIC METHOD DeferredDeleteFailure() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                CreateDeleteFeed()
                VAR before := SqlOptimizationCount("DeferredDeleteBitmaps")
                _TALLY := 77
                Check.ThrowsAny<OverflowException>({ => __SqlDelete("DELETE FROM broad_rows WHERE " + ;
                    "EXISTS (SELECT f.grp FROM dmlfeed f WHERE f.grp = broad_rows.Extra) AND CAST(Rev + 2147483048.0 AS I) > 0") })
                Check.Equal(77, (INT)_TALLY)
                Check.Equal(600, (INT)RecNo())
                Check.Equal(before + 1, SqlOptimizationCount("DeferredDeleteBitmaps"))
                FOR VAR n := 1 TO 1024
                    DbGoTo(n)
                    Check.False(Deleted())
                NEXT

                // Replay must stop on the second physical match without retrying the failed write.
                Check.True(MakeTransactable())
                BEGIN TRANSACTION
                USING VAR fault := TransactionFault{"stage.record", "", 1, 1}
                _TALLY := 77
                Check.ThrowsAny<Exception>({ => __SqlDelete("DELETE broad_rows FROM dmlfeed f WHERE broad_rows.Extra = f.grp") })
                Check.Equal(77, (INT)_TALLY)
                Check.Equal(4, (INT)RecNo())
                Check.Equal(before + 2, SqlOptimizationCount("DeferredDeleteBitmaps"))
                END TRANSACTION
                FOR VAR n := 1 TO 1024
                    DbGoTo(n)
                    Check.Equal(n == 2, Deleted())
                NEXT
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD JoinedTarget(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CREATE CURSOR dmlfeed (sourceid I, delta I)
                INSERT INTO dmlfeed VALUES (701, 5)
                INSERT INTO dmlfeed VALUES (701, 9)
                DbGoTo(2)
                VAR broad := SqlOptimizationCount("BroadRangePlans")
                UPDATE broad_rows SET Extra = f.delta FROM dmlfeed f ;
                    WHERE broad_rows.Id = f.sourceid AND broad_rows.Id > 96 AND broad_rows.Rev <= 960
                Check.Equal(2, (INT)RecNo())
                SELECT broad_rows
                VerifyTarget(1, 928)
                VerifySqlOptimization("BroadRangePlans", broad)
                DbGoTo(324)
                Check.Equal(5, (INT)FieldGet(8))

                // Id 71 has no source match but is the last candidate after the intersection.
                DELETE broad_rows FROM dmlfeed f ;
                    WHERE broad_rows.Id = f.sourceid AND broad_rows.Id IN (7, 31, 701, 71) AND broad_rows.Rev <= 990
                VerifyTarget(1, 954)
                DbGoTo(324)
                Check.True(Deleted())
            }, 1024)
            RETURN
    END CLASS
END NAMESPACE
