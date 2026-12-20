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
