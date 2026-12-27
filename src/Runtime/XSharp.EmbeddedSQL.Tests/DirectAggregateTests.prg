USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS DirectAggregateTests
        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, countPlan := "" AS STRING, ;
                extrema := FALSE AS LOGIC, saved := 0 AS INT) AS VOID
            VAR records := SqlOptimizationCount("RecordCountPlans")
            VAR bitmaps := SqlOptimizationCount("BitmapCountPlans")
            VAR ranges := SqlOptimizationCount("RangeCountPlans")
            VAR grouped := SqlOptimizationCount("GroupedCountPlans")
            VAR endpoints := SqlOptimizationCount("IndexMinMaxPlans")
            VAR states := SqlOptimizationCount("SharedAggregateStates")
            BroadRangeTests.VerifyRows(sql, expected)
            VAR active := RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.True(SqlOptimizationCount("RecordCountPlans") - records == IIF(active .AND. countPlan == "RecordCountPlans", 1, 0), sql)
            Check.True(SqlOptimizationCount("BitmapCountPlans") - bitmaps == IIF(active .AND. countPlan == "BitmapCountPlans", 1, 0), sql)
            Check.True(SqlOptimizationCount("RangeCountPlans") - ranges == IIF(active .AND. countPlan == "RangeCountPlans", 1, 0), sql)
            Check.True(SqlOptimizationCount("GroupedCountPlans") - grouped == IIF(active .AND. countPlan == "GroupedCountPlans", 1, 0), sql)
            Check.True(SqlOptimizationCount("IndexMinMaxPlans") - endpoints == IIF(active .AND. extrema, 1, 0), sql)
            Check.True(SqlOptimizationCount("SharedAggregateStates") - states == IIF(active, saved, 0), sql)
            RETURN

        PRIVATE STATIC METHOD VerifyJoinCount(sql AS STRING, expected AS ARRAY, plan := "" AS STRING, spans := 0 AS INT) AS VOID
            VAR counts := SqlOptimizationCount("JoinCountPlans")
            VAR ranked := SqlOptimizationCount("JoinSpanCounts")
            VAR joins := IIF(plan == "", 0, SqlOptimizationCount(plan))
            BroadRangeTests.VerifyRows(sql, expected)
            VAR active := RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            Check.True(SqlOptimizationCount("JoinCountPlans") - counts == IIF(active .AND. plan != "", 1, 0), sql)
            Check.True(SqlOptimizationCount("JoinSpanCounts") - ranked == IIF(active, spans, 0), sql)
            IF plan != ""
                VerifySqlOptimization(plan, joins)
            ENDIF
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DirectAndGroupedInputs(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                BroadRangeTests.VerifyRows("SELECT COUNT(*), MIN(Id), MAX(Id) FROM broad_rows WHERE Id BETWEEN 2 AND 5", ;
                    {{4,2,5}})
                BroadRangeTests.VerifyRows("SELECT Extra, COUNT(Id), SUM(Id), AVG(Id), MIN(Id), MAX(Id) " + ;
                    "FROM broad_rows WHERE Id BETWEEN 2 AND 5 GROUP BY Extra ORDER BY Extra", ;
                    {{0,2,6,3,2,4},{1,2,8,4,3,5}})
                BroadRangeTests.VerifyRows("SELECT COUNT(*), MIN(Id), MAX(Id) FROM broad_rows WHERE Id>2000", ;
                    {{0,NULL,NULL}})
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD JoinCountHash(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                INSERT INTO broad_rows (Id, MaybeId) VALUES (1, 7)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (2, .NULL.)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (1, 8)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (9, 9)
                CREATE CURSOR count_keys (Id I, Seq I NULL)
                DbSelectArea("broad_rows")
                DbGoTo(2)
                VAR source := " FROM broad_rows b INNER JOIN count_keys k ON b.Id = k.Id"
                VAR sql := "SELECT COUNT(*)" + source
                VerifyJoinCount(sql, {{0}})
                INSERT INTO count_keys VALUES (1, 7)
                INSERT INTO count_keys VALUES (1, 7)
                INSERT INTO count_keys VALUES (1, 8)
                INSERT INTO count_keys VALUES (2, .NULL.)
                DbSelectArea("broad_rows")
                VerifyJoinCount(sql, {{7}}) // 16 pairs still use nested loops.
                INSERT INTO count_keys VALUES (2, 8)
                DbSelectArea("broad_rows")
                VerifyJoinCount("SELECT COUNT(*), CNT(*)" + source, {{8, 8}}, "HashJoins")
                VerifyJoinCount("SELECT COUNT(1), CNT((-2)), COUNT(k.Id)" + source, {{8, 8, 8}}, "HashJoins")
                VerifyJoinCount("SELECT CNT(*) FROM broad_rows b, count_keys k WHERE k.Id = b.Id", {{8}}, "HashJoins")
                VerifyJoinCount(sql + " AND k.Seq = b.MaybeId", {{3}}, "HashJoins")
                VerifyJoinCount("SELECT COUNT(*) FROM broad_rows b JOIN count_keys k ON b.Rev = k.Id", {{0}}, "HashJoins")

                VAR leftBuilds := SqlOptimizationCount("LeftBuildHashJoins")
                VerifyJoinCount("SELECT COUNT(b.Id), CNT(k.Id), COUNT(*)" + source + " AND k.Seq = b.MaybeId", ;
                    {{3, 3, 3}}, "HashJoins")
                VerifySqlOptimization("LeftBuildHashJoins", leftBuilds)
                leftBuilds := SqlOptimizationCount("LeftBuildHashJoins")
                VerifyJoinCount("SELECT COUNT(k.Id) FROM count_keys k JOIN broad_rows b ON k.Id == b.Id", {{8}}, "HashJoins")
                Check.Equal(leftBuilds, SqlOptimizationCount("LeftBuildHashJoins"))

                VAR bySeq := "SELECT COUNT(*) FROM broad_rows b JOIN count_keys k ON ((Seq)) = (MaybeId)"
                VerifyJoinCount(bySeq, {{4}}, "HashJoins")
                VerifyJoinCount(bySeq + " AND (b.Id) == ((k.Id))", {{3}}, "HashJoins")
                VerifyJoinCount("SELECT CNT(*) FROM broad_rows b, count_keys k WHERE MaybeId == Seq", {{4}}, "HashJoins")
                // Only the first of the two matches for 8 satisfies the residual.
                VerifyJoinCount(bySeq + " AND k.Id <= b.Id", {{3}})

                VerifyJoinCount("SELECT COUNT(k.Seq)" + source, {{7}})
                VerifyJoinCount("SELECT COUNT(*), COUNT(k.Seq)" + source, {{8, 7}})
                VerifyJoinCount("SELECT COUNT(k.Id + 1)" + source, {{8}})
                VerifyJoinCount("SELECT COUNT(DISTINCT 1)" + source, {{1}})
                VerifyJoinCount("SELECT COUNT(DISTINCT b.Id)" + source, {{2}})
                VerifyJoinCount("SELECT COUNT(*), SUM(k.Id)" + source, {{8, 10}})
                VerifyJoinCount("SELECT b.Id, COUNT(*)" + source + " GROUP BY b.Id ORDER BY b.Id", {{1, 6}, {2, 2}})
                VerifyJoinCount(sql + " WHERE k.Seq = 7", {{4}})
                VerifyJoinCount(sql + " AND b.MaybeId < k.Seq", {{1}})
                VerifyJoinCount("SELECT COUNT(*) FROM broad_rows b JOIN count_keys k ON b.Qty = k.Id", {{0}})
                VerifyJoinCount("SELECT COUNT(*) FROM broad_rows b LEFT JOIN count_keys k ON b.Id = k.Id", {{9}})
            }, 0)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD JoinCountIndex(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                CREATE CURSOR count_keys (Id I)
                FOREACH VAR key IN <INT>{2, 1, 2, -1}
                    DbAppend()
                    FieldPut(1, key)
                NEXT
                DbGoTo(3)
                DbSelectArea("broad_rows")
                VAR sql := "SELECT COUNT(*) FROM count_keys k JOIN broad_rows b ON k.Id = b."
                VerifyJoinCount(sql + "Id", {{3}}, "IndexJoins")
                VerifyJoinCount(sql + "Twin", {{1079}}, "IndexJoins", 1) // 65 + 949 + 65, then a miss.
                VAR source := " FROM count_keys k JOIN broad_rows b ON k.Id = b.Twin"
                VerifyJoinCount("SELECT COUNT(b.Id), CNT(k.Id), COUNT(*)" + source, {{1079, 1079, 1079}}, "IndexJoins", 1)
                VerifyJoinCount("SELECT CNT(0)" + source, {{1079}}, "IndexJoins", 1)
                VerifyJoinCount("SELECT COUNT(b.MaybeId)" + source, {{1079}})
                VerifyJoinCount(sql + "Twin WHERE b.Id <= 12", {{4}})
                // The CDX covers only Twin. Extra rejects every even Id and both runs for key 2.
                VerifyJoinCount(sql + "Twin AND k.Id = b.Extra", {{474}})
                VAR byTwin := "SELECT COUNT(*) FROM count_keys k JOIN broad_rows b ON ((Twin)) == (k.Id)"
                VerifyJoinCount(byTwin, {{1079}}, "IndexJoins", 1)
                VerifyJoinCount(byTwin + " AND (k.Id) = Extra", {{474}})
                DbSelectArea("count_keys")
                Check.Equal(3, (INT)RecNo())
                DbSelectArea("broad_rows")
                DbSetFilter("Id = 2")
                VerifyJoinCount(sql + "Id", {{3}})
                DbClearFilter()
                OrdSetFocus("byid")
                VerifyJoinCount(sql + "Id", {{3}})
                OrdSetFocus(0)
                CREATE CURSOR count_child (Id I)
                INSERT INTO count_child VALUES (1)
                INDEX ON Id TAG keyid
                DbSelectArea("broad_rows")
                Check.True(DbSetRelation("count_child", {|| 1}, "1"))
                VerifyJoinCount(sql + "Id", {{3}})
                DbClearRelation()
                DbGoTo(1023)
                DbDelete()
                DbGoTo(512)
                SET DELETED ON
                VerifyJoinCount(sql + "Id", {{1}})
                SET DELETED OFF
                VerifyJoinCount(sql + "Id", {{3}}, "IndexJoins")
                Check.True(MakeTransactable())
                BEGIN TRANSACTION
                TRY
                    VerifyJoinCount(sql + "Id", {{3}})
                FINALLY
                    ROLLBACK
                END TRY
                SET OPTIMIZE OFF
                VerifyJoinCount(sql + "Id", {{3}})
                VerifyJoinCount(sql + "Twin", {{1079}})
            })
            RETURN

        PRIVATE STATIC METHOD AddJoinRun(key AS INT, length AS INT) AS VOID
            FOR VAR n := 1 TO length
                DbAppend()
                FieldPut(1, key)
            NEXT
            RETURN

        [Fact];
        PUBLIC METHOD JoinCountRuns() AS VOID
            BroadRangeTests.WithRows(FALSE, { =>
                // Unsorted probes repeat the 66 and 4097 runs, then miss on an absent key and NULL.
                FOREACH VAR key IN <INT>{System.Int32.MaxValue, 0, 9, -7, System.Int32.MinValue, 9, System.Int32.MaxValue}
                    DbAppend()
                    FieldPut(4, key)
                NEXT
                DbAppend()
                FieldPut(4, -6)
                DbAppend()
                FieldPut(4, NULL)
                DbGoTo(3)
                CREATE CURSOR count_runs (Id I)
                AddJoinRun(System.Int32.MinValue, 4096)
                AddJoinRun(-7, 64)
                AddJoinRun(0, 65)
                AddJoinRun(9, 66)
                AddJoinRun(System.Int32.MaxValue, 4097)
                VAR sql := "SELECT COUNT(k.Id) FROM broad_rows b JOIN count_runs k ON b.MaybeId = k.Id"
                DbSelectArea("broad_rows")
                VerifyJoinCount(sql, {{12551}}, "HashJoins")
                DbSelectArea("count_runs")
                INDEX ON Id TAG byid
                OrdSetFocus(0)
                DbGoTo(4000)
                DbSelectArea("broad_rows")
                VAR hits := SqlOptimizationCount("IndexJoinCacheHits")
                VerifyJoinCount(sql, {{12551}}, "IndexJoins", 3)
                Check.Equal(hits + 2, SqlOptimizationCount("IndexJoinCacheHits"))
                DbSelectArea("count_runs")
                Check.Equal(4000, (INT)RecNo())
                Check.Equal(0, (INT)IndexOrd())
            }, 0)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD FieldCounts(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                Verify("SELECT COUNT(Extra) FROM broad_rows", {{1024}}, "RecordCountPlans")
                Verify("SELECT COUNT(1), CNT(ALL 0), COUNT(*), COUNT(((+3))), COUNT(-2147483647) FROM broad_rows", ;
                    {{1024, 1024, 1024, 1024, 1024}}, "RecordCountPlans", FALSE, 4)
                Verify("SELECT COUNT(1) FROM broad_rows WHERE Twin = 2", {{2}}, "BitmapCountPlans")
                Verify("SELECT CNT(-1), MIN(Id), MAX(Id) FROM broad_rows WHERE Id > 65", {{959, 66, 1024}}, "RangeCountPlans", TRUE)
                Verify("SELECT (SELECT COUNT(1) FROM broad_rows WHERE Id > 65) AS Hits FROM broad_rows b WHERE b.Id = 7", ;
                    {{959}}, "RangeCountPlans")
                Verify("SELECT COUNT(1), CNT(CAST(.NULL. AS I)) FROM broad_rows", {{1024, 0}})
                Verify("SELECT COUNT(DISTINCT 1) FROM broad_rows", {{1}})
                Verify("SELECT COUNT(1.0) FROM broad_rows", {{1024}})
                Verify("SELECT COUNT(*), CNT(*), COUNT(Id), CNT(b.Id), COUNT(b.Rev) FROM broad_rows b", ;
                    {{1024, 1024, 1024, 1024, 1024}}, "RecordCountPlans", FALSE, 2)
                Verify("SELECT CNT(Id), COUNT(*), COUNT(Qty) FROM broad_rows WHERE Twin = 2", ;
                    {{2, 2, 2}}, "BitmapCountPlans")
                Verify("SELECT COUNT(Extra), COUNT(Rev) FROM broad_rows WHERE Id IN (7, 7, 12, .NULL.)", ;
                    {{2, 2}}, "BitmapCountPlans")
                Verify("SELECT COUNT(Id), COUNT(*), CNT(DayKey) FROM broad_rows WHERE Rev > 65", ;
                    {{959, 959, 959}}, "RangeCountPlans")
                Verify("SELECT (SELECT COUNT(Id) FROM broad_rows WHERE Id > 65) AS Hits FROM broad_rows b WHERE b.Id = 7", ;
                    {{959}}, "RangeCountPlans")
                Verify("SELECT (SELECT COUNT(MaybeId) FROM broad_rows) AS Hits FROM broad_rows b WHERE b.Id = 7", {{1023}})
                Verify("SELECT COUNT(MaybeId), COUNT(*), COUNT(Id) FROM broad_rows", {{1023, 1024, 1024}})
                Verify("SELECT COUNT(*), COUNT(Id + 1) FROM broad_rows WHERE Id = 7", {{1, 1}})
                Verify("SELECT COUNT(DISTINCT Twin), COUNT(Twin) FROM broad_rows", {{1022, 1024}})
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DuplicateKeyCounts(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithPointRows(disabled, { =>
                FOREACH VAR descending IN <LOGIC>{FALSE, TRUE}
                    OrdDescend("bytwin",, descending)
                    OrdDescend("byqty",, descending)
                    OrdDescend("bydate",, descending)
                    OrdSetFocus(0)
                    DbGoTo(0)
                    VAR sql := "SELECT COUNT(*) FROM broad_rows WHERE "
                    Verify(sql + "Twin = -1", {{0}}, "BitmapCountPlans")
                    Verify(sql + "DayKey = {^2024-01-01}", {{63}}, "BitmapCountPlans")
                    Verify(sql + "Qty = 1.25", {{64}}, "BitmapCountPlans")
                    Verify(sql + "2 == Twin", {{65}}, "RangeCountPlans")
                    Verify(sql + "Twin = 1", {{949}}, "RangeCountPlans")
                    Verify(sql + "Qty = -2.50", {{960}}, "RangeCountPlans")
                    Verify(sql + "DayKey = {^2024-03-01}", {{959}}, "RangeCountPlans")
                NEXT
                Verify("SELECT CNT(*), COUNT(Id), COUNT(Rev) FROM broad_rows WHERE Twin = 2", ;
                    {{65, 65, 65}}, "RangeCountPlans")
                Verify("SELECT COUNT(MaybeId) FROM broad_rows WHERE Twin = 2", {{65}})
                Verify("SELECT COUNT(*), SUM(Id) FROM broad_rows WHERE Twin = 2", {{65, 2795}})
                Verify("SELECT COUNT(*) FROM broad_rows WHERE Twin IN (1, 1, .NULL.)", {{949}}, "RangeCountPlans")
                UPDATE broad_rows SET Twin = 1
                Verify("SELECT COUNT(*) FROM broad_rows WHERE Twin = 1", {{1024}}, "RangeCountPlans")
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ResidualCounts(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                Verify("SELECT COUNT(Id), CNT(*) FROM broad_rows WHERE Extra = 2", {{0, 0}})
                VAR partial := SqlOptimizationCount("PartialBitmapPlans")
                Verify("SELECT COUNT(*), CNT(Id), COUNT(Rev) FROM broad_rows WHERE Id <= 63 AND Extra = 1", {{32, 32, 32}})
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("PartialBitmapPlans") - partial)
                // Every Id matches the index range. Both scans still need the unindexed predicate.
                VAR sql := "SELECT COUNT(*) FROM broad_rows WHERE Id > 0 AND Extra = 1"
                Verify(sql, {{512}})
                Verify("SELECT (" + sql + ") AS Hits FROM broad_rows b WHERE b.Id = 7", {{512}})
                Verify("SELECT COUNT(MaybeId), COUNT(DISTINCT Extra), COUNT(*) FROM broad_rows WHERE Extra = 1", {{511, 1, 512}})
                SqlExpressionEvaluationCount := 0
                Verify("SELECT COUNT(CountSqlExpression(Id)) FROM broad_rows WHERE Id <= 15 AND Extra = 1", {{8}})
                Check.Equal(2 + 8, SqlExpressionEvaluationCount)
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD FieldCountTypes(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR savedOptimize := RuntimeState.Optimize
                TRY
                    SET OPTIMIZE ON
                    SET DELETED OFF
                    CREATE CURSOR broad_rows (Label C(10), Flag L, Amount Y, Stamp T, Note M)
                    DbAppend()
                    INSERT INTO broad_rows VALUES ("A", .T., 17.50, {^2024-01-02 12:00:00}, "text")
                    Verify("SELECT COUNT(Label), CNT(Flag), COUNT(Amount), COUNT(Stamp) FROM broad_rows", ;
                        {{2, 2, 2, 2}}, "RecordCountPlans")
                    Verify("SELECT COUNT(Note), COUNT(*) FROM broad_rows", {{2, 2}})
                    Verify("SELECT Flag, CNT(Flag) FROM broad_rows GROUP BY Flag ORDER BY Flag", ;
                        {{FALSE, 1}, {TRUE, 1}}, "GroupedCountPlans")
                    Verify("SELECT COUNT(Label) FROM broad_rows GROUP BY Flag", {{1}, {1}})
                    SELECT COUNT(*) AS Hits, CNT(*) AS RowsSeen, SUM(Amount) AS Total, SUM(Amount) AS Repeated, ;
                        AVG(Amount) AS Mean FROM broad_rows INTO CURSOR broad_out
                    VerifyFieldType("broad_out", "Total", "Y:0", "Currency after a repeated count")
                    VerifyFieldType("broad_out", "Repeated", "Y:0", "Repeated currency projection")
                    VerifyFieldType("broad_out", "Mean", "Y:0", "Currency after a repeated sum")
                    VerifyTable(1, "Repeated aggregates retain output types and aliases", TRUE, {{2, 2, 17.50, 17.50, 8.75}})
                FINALLY
                    RuntimeState.Optimize := savedOptimize
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MixedEndpoints(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                OrdDescend("byrev",, TRUE)
                OrdSetFocus(0)
                DbGoTop()
                DbSkip(-1)
                Verify("SELECT MIN(DayKey), MAX(Rev), MIN(Rev), MAX(Qty) FROM broad_rows", ;
                    {{{^2024-01-01}, 1024, 1, 1024}}, "", TRUE)
                Verify("SELECT MAX(Id), COUNT(*), MIN(Rev), MIN(Id), MAX(b.Id), CNT(Extra) FROM broad_rows b", ;
                    {{1024, 1024, 1, 1, 1024, 1024}}, "RecordCountPlans", TRUE, 1)
                DbGoTo(0)
                Verify("SELECT MAX(Id), CNT(Rev), MIN(Id), COUNT(*) FROM broad_rows WHERE Id BETWEEN 129 AND 896", ;
                    {{896, 768, 129, 768}}, "RangeCountPlans", TRUE)
                Verify("SELECT COUNT(*), MIN(Rev), MAX(Rev) FROM broad_rows WHERE Id > 65", ;
                    {{959, 1, 959}}, "BitmapCountPlans", TRUE)
                Verify("SELECT MIN(Id), COUNT(Qty), MAX(Rev) FROM broad_rows WHERE Id > 64 AND Rev > 64", ;
                    {{65, 896, 960}}, "BitmapCountPlans", TRUE)
                // A missing tag, a nullable count or a sparse bitmap requires a complete scan of the candidates.
                Verify("SELECT COUNT(*), MIN(Id), MAX(Extra) FROM broad_rows", {{1024, 1, 1}})
                Verify("SELECT MIN(Id), COUNT(MaybeId), MAX(Rev) FROM broad_rows", {{1, 1023, 1024}})
                Verify("SELECT COUNT(*), MAX(Rev) FROM broad_rows WHERE Id > 990", {{34, 34}})
                VAR exact := SqlOptimizationCount("ExactBitmapPlans")
                Verify("SELECT COUNT(*), MIN(Id), MAX(Id) FROM broad_rows WHERE Id > 1023", {{1, 1024, 1024}})
                Verify("SELECT COUNT(Id), MAX(Id) FROM broad_rows WHERE Id = 42", {{1, 42}})
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("ExactBitmapPlans") - exact)
                // A zero boundary on the second tag requires a scan, even after the first tag succeeded.
                DbGoTo(1)
                FieldPut(5, 0)
                DbGoTo(512)
                Verify("SELECT MIN(Id), COUNT(*), MAX(Qty), MIN(Qty) FROM broad_rows", {{1, 1024, 1023, 0}})
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD EmptyAndNullInputs(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                VAR sql := "SELECT COUNT(Id), MIN(MaybeId), MAX(DayVal), COUNT(*) FROM broad_rows"
                Verify(sql, {{0, NULL, NULL, 0}}, "RecordCountPlans", TRUE)
                Verify("SELECT COUNT(1) FROM broad_rows", {{0}}, "RecordCountPlans")
                Verify("SELECT COUNT(DISTINCT 1) FROM broad_rows", {{0}})
                INSERT INTO broad_rows (Id, MaybeId, DayVal) VALUES (7, .NULL., .NULL.)
                Verify(sql, {{1, NULL, NULL, 1}}, "RecordCountPlans", TRUE)
                Verify("SELECT COUNT(MaybeId), MAX(DayVal), COUNT(*) FROM broad_rows", {{0, NULL, 1}})
                INSERT INTO broad_rows (Id, MaybeId, DayVal) VALUES (8, .NULL., {^2024-02-29})
                Verify(sql, {{2, NULL, {^2024-02-29}, 2}}, "RecordCountPlans", TRUE)
            }, 0)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD GroupedRowCounts(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                VAR source := " FROM broad_rows GROUP BY MaybeId"
                VAR sql := "SELECT MaybeId, COUNT(*) AS Hits, CNT(*) AS RowsSeen, COUNT(*) + 1 AS NextHit" + ;
                    source + " ORDER BY Hits DESC"
                Verify(sql, {}, "GroupedCountPlans", FALSE, 2)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (1, 9)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (2, .NULL.)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (3, 7)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (4, .NULL.)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (5, 7)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (6, .NULL.)
                BroadRangeTests.VerifyRows(sql, {{NULL, 3, 3, 4}, {7, 2, 2, 3}, {9, 1, 1, 2}})
                BroadRangeTests.VerifyRows("SELECT MaybeId" + source + " HAVING CNT(*) > 1 ORDER BY COUNT(*)", {{7}, {NULL}})
                VAR counts := "SELECT MaybeId, COUNT(1) AS Hits, CNT((Id)) AS Ids" + source
                Verify(counts + " HAVING COUNT(+0) > 1 ORDER BY COUNT(Rev)", {{7, 2, 2}, {NULL, 3, 3}}, "GroupedCountPlans", FALSE, 1)
                Verify(counts + " HAVING COUNT(MaybeId) > 0 ORDER BY Hits", {{9, 1, 1}, {7, 2, 2}})
                // SUM takes over the Id slot, so the shared state still needs the actual field values.
                Verify(counts + " ORDER BY SUM(Id)", {{9, 1, 1}, {7, 2, 2}, {NULL, 3, 3}}, "", FALSE, 1)
                Verify("SELECT COUNT(DISTINCT 1)" + source, {{1}, {1}, {1}})
                Verify("SELECT COUNT(Id + 1)" + source + " ORDER BY 1", {{1}, {2}, {3}})
                Check.ThrowsAny<System.OverflowException>({ => __SqlSelect("SELECT COUNT(1), COUNT(CAST(Id + 2147483646 AS I))" + ;
                    source + " INTO CURSOR broad_out") })
                Check.False(Used("broad_out"))
                __SqlSelect(counts + " ORDER BY Hits INTO CURSOR broad_out")
                VAR schema := DbStruct()
                VerifySchemaColumn(schema, 2, "N", 10, 0, FALSE)
                VerifySchemaColumn(schema, 3, "N", 10, 0, FALSE)
                VerifyTable(3, counts, TRUE, {{9, 1, 1}, {7, 2, 2}, {NULL, 3, 3}})
                DbSelectArea("broad_rows")
                SET OPTIMIZE OFF
                Verify(counts + " ORDER BY Hits", {{9, 1, 1}, {7, 2, 2}, {NULL, 3, 3}})
            }, 0)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD GroupedCountGuards(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                CREATE CURSOR count_keys (Id I, Seq I NULL)
                INSERT INTO count_keys VALUES (1, 7)
                INSERT INTO count_keys VALUES (1, 7)
                INSERT INTO count_keys VALUES (1, .NULL.)
                INSERT INTO count_keys VALUES (2, 40)
                DbSelectArea("broad_rows")
                VAR source := " FROM broad_rows b LEFT JOIN count_keys k ON b.Id = k.Id GROUP BY b.Id"
                VAR sql := "SELECT b.Id, COUNT(*)" + source
                BroadRangeTests.VerifyRows(sql + " ORDER BY b.Id", {{1, 3}, {2, 1}, {3, 1}})
                // k.Id is nonnullable in the table but NULL for the unmatched left row.
                Verify("SELECT b.Id, COUNT(1), CNT(k.Id)" + source + " ORDER BY b.Id", {{1, 3, 3}, {2, 1, 1}, {3, 1, 0}})
                BroadRangeTests.VerifyRows("SELECT b.Id, COUNT(*), COUNT(k.Seq), COUNT(DISTINCT k.Seq)" + ;
                    source + " ORDER BY b.Id", {{1, 3, 2, 1}, {2, 1, 1, 1}, {3, 1, 0, 0}})
                BroadRangeTests.VerifyRows(sql + " HAVING SUM(k.Seq) > 10 ORDER BY SUM(k.Seq) DESC", {{2, 1}, {1, 3}})
                VAR failure := Check.ThrowsAny<Error>({ => __SqlSelect(sql + " HAVING SUM(*) > 0 INTO CURSOR broad_out") })
                Check.Contains("Only COUNT(*)", failure:Message)
                Check.False(Used("broad_out"))
            }, 3)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RepeatedAggregates(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                Verify("SELECT COUNT(DISTINCT b.Twin), COUNT(DISTINCT Twin), SUM(Twin), SUM(DISTINCT b.Twin), " + ;
                    "SUM(DISTINCT Twin) FROM broad_rows b", {{1022, 1022, 524800, 523775, 523775}}, "", FALSE, 2)
                Verify("SELECT Extra, SUM(b.Id), SUM(Id) FROM broad_rows b GROUP BY Extra " + ;
                    "HAVING SUM(Id) > 0 ORDER BY SUM(b.Id) DESC", ;
                    {{0, 262656, 262656}, {1, 262144, 262144}}, "", FALSE, 3)
                Verify("SELECT SUM(Id + 1), SUM(Id + 1) FROM broad_rows WHERE Id <= 3", {{9, 9}})
                SqlExpressionEvaluationCount := 0
                Verify("SELECT SUM(CountSqlExpression(Id)), SUM(CountSqlExpression(Id)) FROM broad_rows WHERE Id <= 3", {{6, 6}})
                Check.Equal(2 * (2 + 3), SqlExpressionEvaluationCount)
                // Both Id fields have ordinal 1 but belong to different sources.
                CREATE CURSOR agg_other (Id I)
                INSERT INTO agg_other VALUES (10)
                DbSelectArea("broad_rows")
                Verify("SELECT SUM(b.Id), SUM(x.Id), SUM(b.Id), SUM(x.Id) FROM broad_rows b, agg_other x WHERE b.Id <= 2", ;
                    {{3, 20, 3, 20}}, "", FALSE, 2)
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SharedTotals(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                VAR sql := "SELECT AVG(MaybeId), SUM(MaybeId), COUNT(MaybeId) FROM broad_rows"
                Verify(sql, {{NULL, NULL, 0}}, "", FALSE, 2)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (1, -2)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (1, -2)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (1, -7)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (1, .NULL.)
                INSERT INTO broad_rows (Id, MaybeId) VALUES (2, .NULL.)
                Verify(sql, {{-3, -11, 3}}, "", FALSE, 2)
                Verify("SELECT Id, CNT(b.MaybeId), AVG(MaybeId), SUM(b.MaybeId), COUNT(*), " + ;
                    "SUM(DISTINCT MaybeId), COUNT(DISTINCT b.MaybeId), AVG(DISTINCT MaybeId) " + ;
                    "FROM broad_rows b GROUP BY Id ORDER BY Id", ;
                    {{1,3,-3,-11,4,-9,2,-4}, {2,0,NULL,NULL,1,NULL,0,NULL}}, "", FALSE, 4)
                Verify("SELECT COUNT(MaybeId), SUM(Id), SUM(MaybeId), AVG(MaybeId) FROM broad_rows", ;
                    {{3, 6, -11, -3}}, "", FALSE, 1)
                Verify("SELECT Id, SUM(MaybeId) FROM broad_rows GROUP BY Id " + ;
                    "HAVING COUNT(MaybeId) = 3 ORDER BY AVG(MaybeId)", {{1, -11}}, "", FALSE, 2)

                CREATE CURSOR amounts (amt Y)
                DbAppend()
                FieldPut(1, (CURRENCY)0.0001m)
                DbAppend()
                FieldPut(1, (CURRENCY)0.0002m)
                DbSelectArea("broad_rows")
                Verify("SELECT COUNT(amt), SUM(amt), AVG(amt) FROM amounts", ;
                    {{2, (CURRENCY)0.0003m, (CURRENCY)0.0002m}}, "", FALSE, 2)
            }, 0)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD VisibilityGuards(disabled AS LOGIC) AS VOID
            BroadRangeTests.WithRows(disabled, { =>
                VAR sql := "SELECT COUNT(Id), MAX(Id) FROM broad_rows"
                DbSetFilter("Id <= 3")
                Verify(sql, {{1024, 1024}})
                DbClearFilter()
                OrdSetFocus("byid")
                Verify(sql, {{1024, 1024}})
                OrdSetFocus(0)
                DbGoTo(1)
                DbDelete()
                DbGoTo(512)
                SET DELETED ON
                Verify(sql, {{1023, 1023}})
                SET DELETED OFF
                Verify(sql, {{1024, 1024}}, "RecordCountPlans", TRUE)
                SET OPTIMIZE OFF
                Verify(sql, {{1024, 1024}})
                Verify("SELECT COUNT(1) FROM broad_rows", {{1024}})
            }, 1024)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SharedSource(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR savedOptimize := RuntimeState.Optimize
                TRY
                    SET OPTIMIZE ON
                    CREATE TABLE broad_rows FREE (Id I)
                    INSERT INTO broad_rows VALUES (7)
                    VAR path := DBF()
                    DbCloseArea()
                    Check.True(DbUseArea(TRUE, "DBFVFP", path, "broad_rows", TRUE, FALSE))
                    Verify("SELECT COUNT(Id), CNT(b.Id), SUM(Id), SUM(b.Id) FROM broad_rows b", {{1, 1, 7, 7}})
                    Verify("SELECT COUNT(*), CNT(*) FROM broad_rows", {{1, 1}})
                    Verify("SELECT Id, COUNT(Id) FROM broad_rows GROUP BY Id", {{7, 1}})
                    CREATE CURSOR count_keys (Id I)
                    FOR VAR n := 1 TO 17
                        DbAppend()
                        FieldPut(1, n)
                    NEXT
                    DbSelectArea("broad_rows")
                    VerifyJoinCount("SELECT COUNT(*) FROM broad_rows b JOIN count_keys k ON b.Id = k.Id", {{1}})
                FINALLY
                    RuntimeState.Optimize := savedOptimize
                END TRY
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
