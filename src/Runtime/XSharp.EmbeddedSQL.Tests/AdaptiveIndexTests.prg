USING System
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS AdaptiveIndexTests
        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, work AS Action, size := 1024 AS INT, alternating := FALSE AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR savedOptimize := RuntimeState.Optimize
                VAR savedDeleted := SetDeleted()
                TRY
                    SET OPTIMIZE ON
                    SET DELETED OFF
                    CREATE CURSOR probe_rows (Id I, Score I NULL, Bucket I NULL)
                    FOR VAR n := 1 TO size
                        DbAppend()
                        FieldPut(1, n)
                        FieldPut(2, IIF(n == 65 .OR. n == 66, 64, n))
                        FieldPut(3, IIF(alternating, n % 2, IIF(n == 1 .OR. n > 64, 2, IIF(n == 64, 1, 0))))
                    NEXT
                    INDEX ON Id TAG byid
                    INDEX ON Score TAG byscore
                    INDEX ON Bucket TAG bybucket
                    OrdSetFocus(0)
                    DbGoTo(512)
                    work()
                FINALLY
                    RuntimeState.Optimize := savedOptimize
                    SetDeleted(savedDeleted)
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, kind AS STRING, ;
            visits := 0 AS INT, fallback := FALSE AS LOGIC) AS VOID
            VAR prefix := "Adaptive" + kind
            VAR plans := SqlOptimizationCount(prefix + "Plans")
            VAR fallbacks := SqlOptimizationCount(prefix + "Fallbacks")
            VAR rows := SqlOptimizationCount(prefix + "Rows")
            VAR scanned := QueryOptimizerDiagnostic("IndexRangeEntriesScanned")
            VAR position := i"{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}"
            Check.False(Used("probe_out"))
            __SqlSelect(sql + " INTO CURSOR probe_out")
            Check.Equal((INT)expected:Count, (INT)_TALLY)
            VerifyTable((DWORD)expected:Count, sql, TRUE, expected)
            DbSelectArea("probe_rows")
            Check.Equal(position, i"{RecNo()}:{Bof()}:{Eof()}:{Found()}:{OrdName()}")
            VAR active := visits > 0 .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.Equal(IIF(active .AND. !fallback, 1, 0), SqlOptimizationCount(prefix + "Plans") - plans)
            Check.Equal(IIF(active .AND. fallback, 1, 0), SqlOptimizationCount(prefix + "Fallbacks") - fallbacks)
            Check.Equal(IIF(active, visits, 0), SqlOptimizationCount(prefix + "Rows") - rows)
            IF active .AND. !fallback
                Check.Equal(scanned, QueryOptimizerDiagnostic("IndexRangeEntriesScanned"))
            ENDIF
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TopBoundaries(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                Verify("SELECT TOP 1 Id FROM probe_rows WHERE Id > 15 ORDER BY Score", {{16}}, "Top", 17)
                Verify("SELECT TOP 1 Id FROM probe_rows WHERE Id >= 17 ORDER BY Score", {{17}}, "Top", 16, TRUE)
                Verify("SELECT TOP 2 Id FROM probe_rows WHERE Id BETWEEN 900 AND 901 ORDER BY Score", ;
                    {{900}, {901}}, "Top", 16, TRUE)
                Verify("SELECT TOP 2 p.Id, p.Score AS Points FROM probe_rows p WHERE p.Id BETWEEN 100 AND 102 ORDER BY 2 DESC", ;
                    {{102,102}, {101,101}}, "Top", 16, TRUE)
                DbGoTop()
                DbSkip(-1)
                // Rows 64 to 66 tie. One filter reaches TOP on visit 64, the other only on visit 65.
                Verify("SELECT TOP 2 Id FROM probe_rows WHERE Bucket > 0 ORDER BY Score", ;
                    {{1}, {64}, {65}, {66}}, "Top", 67)
                Verify("SELECT TOP 2 Id FROM probe_rows WHERE Bucket >= 2 ORDER BY Score", ;
                    {{1}, {65}, {66}}, "Top", 64, TRUE)
                Verify("SELECT TOP 32 Id FROM probe_rows WHERE Id <= 2 ORDER BY Score", {{1}, {2}}, "Top", 64, TRUE)
                Verify("SELECT TOP 33 Id FROM probe_rows WHERE Id <= 31 ORDER BY Score", Ids(31), "Top", 64, TRUE)
                Verify("SELECT TOP 33 Id FROM probe_rows WHERE Id <= 32 ORDER BY Score", Ids(32), "Top", 66, TRUE)
                Verify("SELECT TOP 64 Id FROM probe_rows WHERE Id > 0 ORDER BY Score", Ids(66), "Top", 67)
                Verify("SELECT TOP 128 Id FROM probe_rows WHERE Id > 0 ORDER BY Score", Ids(128), "Top", 129)
                Verify("SELECT TOP 129 Id FROM probe_rows WHERE Id > 0 ORDER BY Score", Ids(129), "Top")
            })
            RETURN

        PRIVATE STATIC METHOD Ids(count AS INT, first := 1 AS INT, stride := 1 AS INT) AS ARRAY
            VAR expected := __Array{(DWORD)count}
            FOR VAR i := 0 TO count - 1
                expected:Add({first + i * stride})
            NEXT
            RETURN expected

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD LargerTopBudgets(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                // Every odd visit misses. Visit 512 completes TOP before the next key ends the tie group.
                Verify("SELECT TOP 256 Id FROM probe_rows WHERE Bucket > 0 ORDER BY Score DESC", ;
                    Ids(256, 2055, -2), "Top", 513)
                Verify("SELECT TOP 257 Id FROM probe_rows WHERE Id > 0 ORDER BY Score", Ids(257), "Top")
                Verify("SELECT TOP 64 Id FROM probe_rows WHERE Id >= 17 ORDER BY Score", Ids(64, 17), "Top", 16, TRUE)
                Verify("SELECT TOP 256 Id FROM probe_rows WHERE Id <= 100 ORDER BY Score", Ids(100), "Top", 202, TRUE)
            }, 2056, TRUE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD EndpointBudgets(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                DbGoTo(0)
                Verify("SELECT MIN(Score), MAX(Score) FROM probe_rows WHERE Id <= 961", {{1,961}}, "MinMax", 65)
                Verify("SELECT MIN(Score), MAX(Score) FROM probe_rows WHERE Id <= 960", {{1,960}}, "MinMax", 65, TRUE)
                Verify("SELECT MAX(Score) FROM probe_rows WHERE Id < 1", {{NULL}}, "MinMax", 64, TRUE)
                Verify("SELECT (SELECT MAX(Score) FROM probe_rows WHERE Id < 1023) AS Hi FROM probe_rows p WHERE p.Id = 512", ;
                    {{1022}}, "MinMax", 3)
                Verify("SELECT (SELECT MIN(Score) FROM probe_rows WHERE Id >= 65) AS Lo FROM probe_rows p WHERE p.Id = 512", ;
                    {{64}}, "MinMax", 64, TRUE)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD VisibilityAndDirection(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                DbGoTo(1)
                FieldPut(2, NULL)
                DbGoTo(2)
                DbDelete()
                DbGoTo(3)
                FieldPut(3, NULL)
                DbGoTo(512)
                SET DELETED ON
                FOREACH VAR isDesc IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("byscore",, isDesc)
                    OrdSetFocus(0)
                    Verify("SELECT TOP 2 Id FROM probe_rows WHERE Bucket >= 0 ORDER BY Score", {{1}, {4}}, "Top", 4)
                    Verify("SELECT TOP 1 Id FROM probe_rows WHERE Id <= 1022 ORDER BY Score DESC", {{1022}}, "Top", 4)
                    Verify("SELECT MIN(Score), MAX(Score) FROM probe_rows WHERE Bucket >= 0", {{4,1024}}, "MinMax", 4)
                    Verify("SELECT MAX(Score), MIN(Score) FROM probe_rows WHERE Id <= 2", {{NULL,NULL}}, "MinMax", 64, TRUE)
                    Verify("SELECT TOP 2 Score, Bucket FROM probe_rows WHERE Id <= 3 ORDER BY Score DESC", ;
                        {{3,NULL}, {NULL,2}}, "Top", 16, TRUE)
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SourceSizeAndReplacement(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                Verify("SELECT TOP 1 Id FROM probe_rows WHERE Id > 0 ORDER BY Score", {{1}}, "Top")
                Verify("SELECT MAX(Score) FROM probe_rows WHERE Id > 0", {{1023}}, "MinMax")
            }, 1023)
            WithRows(disabled, { =>
                VAR plans := SqlOptimizationCount("AdaptiveTopPlans")
                CREATE CURSOR probe_out (OldId I)
                SELECT TOP 1 Id FROM probe_rows WHERE Id > 0 ORDER BY Score INTO CURSOR probe_out
                VerifyTable(1, "Existing output", TRUE, {{1}})
                SELECT TOP 1 Id FROM probe_rows WHERE Id > 0 ORDER BY Score INTO CURSOR probe_rows
                VerifyTable(1, "Self replacement", TRUE, {{1}})
                Check.Equal(plans, SqlOptimizationCount("AdaptiveTopPlans"))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IneligibleQueries(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                Verify("SELECT TOP 1 Id FROM probe_rows WHERE Id = 23 ORDER BY Score", {{23}}, "Top")
                Verify("SELECT MAX(Score) FROM probe_rows WHERE Id = 23", {{23}}, "MinMax")
                Verify("SELECT TOP 1 Id FROM probe_rows WHERE Id > 0 AND SqlVolatileProbe(Id) > 2 ORDER BY Score", {{3}}, "Top")
                Verify("SELECT MIN(Score) FROM probe_rows WHERE Id > 0 AND SqlVolatileProbe(Id) > 2", {{3}}, "MinMax")
                Verify("SELECT TOP 1 Id FROM probe_rows WHERE Id >= 12 ORDER BY Id", {{12}}, "Top")
                OrdSetFocus("byid")
                Verify("SELECT MIN(Score) FROM probe_rows WHERE Id > 1", {{2}}, "MinMax")
                OrdSetFocus(0)
                SET OPTIMIZE OFF
                Verify("SELECT TOP 1 Id FROM probe_rows WHERE Id > 1 ORDER BY Score", {{2}}, "Top")
                Verify("SELECT MIN(Score) FROM probe_rows WHERE Id > 1", {{2}}, "MinMax")
            })
            RETURN
    END CLASS
END NAMESPACE
