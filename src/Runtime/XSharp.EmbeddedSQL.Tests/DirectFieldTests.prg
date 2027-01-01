USING System
USING XSharp.RDD
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS DirectFieldTests
        PRIVATE STATIC METHOD WithRows(disabled AS LOGIC, work AS Action) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR saved := RuntimeState.Optimize
                TRY
                    SET OPTIMIZE ON
                    CREATE CURSOR bind_rows (Id I, Label C(6), Qty N(8,2) NULL)
                    INSERT INTO bind_rows VALUES (2, "alpha", .NULL.)
                    INSERT INTO bind_rows VALUES (1, "beta", 3.25)
                    DbGoTo(1)
                    work()
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD Verify(sql AS STRING, expected AS ARRAY, bindings AS INT) AS VOID
            VAR before := SqlOptimizationCount("DirectFieldBindings")
            __SqlSelect(sql + " INTO CURSOR bind_out")
            VerifyBindings(sql, before, bindings)
            Check.Equal((INT)expected:Count, (INT)_TALLY)
            VerifyTable((DWORD)expected:Count, sql, TRUE, expected)
            RETURN

        PRIVATE STATIC METHOD VerifyDml(sql AS STRING, affected AS INT, bindings AS INT, deleting := FALSE AS LOGIC) AS VOID
            VAR before := SqlOptimizationCount("DirectFieldBindings")
            IF deleting
                __SqlDelete(sql)
            ELSE
                __SqlUpdate(sql)
            ENDIF
            VerifyBindings(sql, before, bindings)
            Check.Equal(affected, (INT)_TALLY)
            RETURN

        PRIVATE STATIC METHOD VerifyBindings(sql AS STRING, before AS INT, bindings AS INT) AS VOID
            VAR actual := SqlOptimizationCount("DirectFieldBindings") - before
            IF !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
                bindings := 0
            ENDIF
            Check.True(actual == bindings, i"{sql} expected {bindings} field bindings, got {actual}")
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BoundOuterColumnReplay(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                CREATE CURSOR bind_side (Id I, k I)
                INSERT INTO bind_side VALUES (1, 7)
                SELECT a.Id, b.k, COUNT(*) AS n FROM bind_rows a LEFT JOIN bind_side b ON a.Id=b.Id ;
                    GROUP BY a.Id, b.k ORDER BY a.Id INTO CURSOR bind_groups
                SELECT Id, NVL(k,-1) AS k, n FROM bind_groups ORDER BY Id INTO CURSOR bind_out
                VerifyTable(2, "Unmatched slot stays NULL after group replay", TRUE, {{1,7,1},{2,-1,1}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NestedStringCalls(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                FOREACH VAR fox2 IN <LOGIC>{FALSE, TRUE}
                    RunWithFoxParenArrayAccess({ =>
                        SELECT RIGHT(LEFT(Label,Qty),1), PADL(STR(Id,1),3,"0"), LEFT(PADR(Label,7),3), ;
                            RIGHT(REPLICATE(Label,2),5), PADC(SPACE(Id),4,".") FROM bind_rows INTO CURSOR bind_out
                        VerifyTable(2, "Nested strings", TRUE, {{NULL,"002","alp","lpha",".  ."}, ;
                            {"t","001","bet","eta",". .."}})
                        VAR sql := "SELECT Id FROM bind_rows WHERE RIGHT(LEFT(Label,Qty),1)=='t'"
                        Verify(sql, {{1}}, 3)
                        SET OPTIMIZE OFF
                        Verify(sql, {{1}}, 3)
                        SET OPTIMIZE ON
                    }, fox2)
                NEXT
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NestedStringBoundaries(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                SELECT RIGHT(LEFT(Label,Id),Id), LEFT(STR(Qty,5,2),5), RIGHT(LEFT(Label,Id+1),1), ;
                    LEFT(IIF(Id=1,RIGHT(Label,1),"z"),1) FROM bind_rows INTO CURSOR bind_out
                VerifyTable(2, "Separate SQL operands", TRUE, {{"al",NULL,"p","z"},{"b"," 3.25","e",""}})
                Check.Equal(1908u, Check.ThrowsAny<Error>({ =>
                    SELECT Id FROM bind_rows WHERE ISNULL(LEFT(STR(Qty,-1),1)) INTO CURSOR bind_out
                }):SubCode)
                VAR calls := System.Collections.Generic.List<INT>{}
                DifferentialTests.Calls := calls
                TRY
                    SELECT Id FROM bind_rows WHERE RIGHT(LEFT(Label,SqlParityProbe(Id)), ;
                        SqlParityProbe(Id+1))=="al" INTO CURSOR bind_out
                    VerifyTable(1, "Nested callback order", TRUE, {{2}})
                    Check.Equal("2,3,1,2", String.Join(",", calls))
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY

                PRIVATE Label := "orange"
                CREATE CURSOR m (Label C(6))
                INSERT INTO m VALUES ("alpha")
                SELECT RIGHT(LEFT(m.Label,2),1) FROM m INTO CURSOR bind_out
                VerifyTable(1, "Physical M uses the memory variable", TRUE, {{"r"}})
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RepeatedBinding(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                VAR sql := "SELECT Id FROM bind_rows WHERE Qty IS NULL"
                Verify(sql, {{2}}, 2)
                DbSelectArea("bind_rows")
                DbSetFilter("Id = 1")
                Verify(sql, {{2}}, 0)
                DbSelectArea("bind_rows")
                DbClearFilter()
                SET OPTIMIZE OFF
                Verify(sql, {{2}}, 0)
                SET OPTIMIZE ON
                Verify(sql, {{2}}, 2)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ProjectionAndOrdering(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                Verify("SELECT p.* FROM bind_rows p ORDER BY 1", {{1,"beta",3.25}, {2,"alpha",NULL}}, 3)
                Verify("SELECT (p.Id) AS RowId, p.Id + 10 AS PlusTen FROM bind_rows p ORDER BY RowId", ;
                    {{1,11}, {2,12}}, 1)
                // VFP sorts by the source Label, even when the projection reuses its name.
                Verify("SELECT (p.Id) AS Label, p.Id + 10 AS PlusTen FROM bind_rows p ORDER BY Label", ;
                    {{2,12}, {1,11}}, 2)
                Verify("SELECT Label FROM bind_rows ORDER BY Id", {{"beta"}, {"alpha"}}, 2)
                Verify("SELECT 17 AS Hit FROM bind_rows WHERE Qty BETWEEN 3 AND 4", {{17}}, 1)
                Verify("SELECT Id FROM bind_rows WHERE Qty IS NULL", {{2}}, 2)
                Verify("SELECT Label FROM bind_rows HAVING Id = 1", {{"beta"}}, 2)
                DbSelectArea("bind_rows")
                Check.Equal(1, (INT)RecNo())
                CREATE CURSOR bind_types (DayVal D, Moment T, Amount Y, Ratio B, Price F(10,2), Active L NULL, Note M)
                VAR stamp := System.DateTime{2024, 1, 2, 12, 34, 56}
                INSERT INTO bind_types VALUES ({^2024-01-02}, m.stamp, $1.125, -2.25, 1.75, .NULL., "memo")
                Verify("SELECT * FROM bind_types", {{{^2024-01-02}, stamp, $1.125, -2.25, 1.75, NULL, "memo"}}, 6)
                INSERT INTO bind_types (Price, Active) VALUES (9.50, .T.)
                INSERT INTO bind_types (Price, Active) VALUES (8.50, .F.)
                Verify("SELECT Price FROM bind_types WHERE Active", {{9.50}}, 2)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NamesAndJoins(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                PRIVATE Id := 77
                Verify("SELECT p.Id, m.Id AS SavedId FROM bind_rows p ORDER BY 1", {{1,77}, {2,77}}, 1)
                Verify("SELECT m.Id FROM bind_rows m ORDER BY 1", {{1}, {2}}, 1)
                CREATE CURSOR bind_detail (Detail C(8), Id I, Qty I)
                INSERT INTO bind_detail VALUES ("one", 1, 7)
                INSERT INTO bind_detail VALUES ("two", 2, 2)
                DbGoTo(2)
                Verify("SELECT bind_detail.Detail FROM bind_rows", {{"two"}, {"two"}}, 0)
                Verify("SELECT p.Label, Detail FROM bind_rows p JOIN bind_detail d ON p.Id = d.Id ORDER BY d.Id", ;
                    {{"beta","one"}, {"alpha","two"}}, 5)
                // The two Qty columns have the same ordinal in different work areas.
                Verify("SELECT SUM(p.Qty), SUM(d.Qty), COUNT(p.Qty), MAX(d.Qty) FROM bind_rows p, bind_detail d WHERE p.Id = d.Id", ;
                    {{3.25,9,1,7}}, 6)
                Verify("SELECT p.Id, d.Id FROM bind_rows p JOIN bind_rows d ON p.Id < d.Id", {{1,2}}, 4)
                VAR failure := Check.ThrowsAny<Error>({ =>
                    __SqlSelect("SELECT Id FROM bind_rows p JOIN bind_detail d ON p.Id = d.Id INTO CURSOR bind_out")
                })
                Check.Contains("Ambiguous field reference", failure:Message)
                Check.False(Used("bind_out"))
                DbCloseArea("bind_detail")
                CREATE CURSOR bind_detail (Id I, Detail C(8))
                INSERT INTO bind_detail VALUES (1, "new")
                Verify("SELECT p.Label, Detail FROM bind_rows p JOIN bind_detail d ON p.Id = d.Id ORDER BY d.Id", ;
                    {{"beta","new"}}, 5)
                CREATE CURSOR m (Id I)
                INSERT INTO m VALUES (42)
                Verify("SELECT Id FROM m", {{77}}, 0)
                MemVarPut("Id", .NULL.)
                Verify("SELECT COUNT(Id), COUNT(*) FROM m", {{0,1}}, 0)
            })
            RETURN

        PRIVATE STATIC METHOD AddJoinRows() AS VOID
            // Three by six pairs exceed the small nested-loop limit.
            INSERT INTO bind_rows VALUES (3, "gamma", 0)
            CREATE CURSOR bind_detail (Id I, Seq I, Qty N(8,2) NULL)
            INSERT INTO bind_detail VALUES (1, 11, 3.25)
            INSERT INTO bind_detail VALUES (2, 22, .NULL.)
            INSERT INTO bind_detail VALUES (1, 12, 4)
            INSERT INTO bind_detail VALUES (3, 33, 0)
            INSERT INTO bind_detail VALUES (4, 44, 5)
            INSERT INTO bind_detail VALUES (5, 55, 6)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD JoinLookupKeys(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                AddJoinRows()
                VAR leftBuild := SqlOptimizationCount("LeftBuildHashJoins")
                Verify("SELECT p.Id, d.Seq FROM bind_rows p JOIN bind_detail d ON p.Id = d.Id AND p.Qty = d.Qty", ;
                    {{1,11}, {3,33}}, 8)
                VerifySqlOptimization("LeftBuildHashJoins", leftBuild)
                VAR hashes := SqlOptimizationCount("HashJoins")
                Verify("SELECT d.Seq, p.Label FROM bind_detail d, bind_rows p WHERE p.Id = d.Id AND d.Qty = p.Qty", ;
                    {{11,"beta"}, {33,"gamma"}}, 8)
                VerifySqlOptimization("HashJoins", hashes)
                Verify("SELECT a.Seq, b.Seq FROM bind_detail a JOIN bind_detail b ON a.Id = b.Id AND a.Seq < b.Seq", ;
                    {{11,12}}, 7)
                // Zero needs a scan, NULL must not match, and 3.25 can use a seek.
                DbSelectArea("bind_detail")
                INDEX ON Qty TAG byqty
                OrdSetFocus(0)
                VAR indexes := SqlOptimizationCount("IndexJoins")
                Verify("SELECT p.Id, d.Seq FROM bind_rows p JOIN bind_detail d ON p.Qty = d.Qty ORDER BY 1", ;
                    {{1,11}, {3,33}}, 6)
                VerifySqlOptimization("IndexJoins", indexes)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD TypedJoinKeys(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                CREATE CURSOR bind_flags (DayVal D, Label C(6), Active L NULL)
                INSERT INTO bind_flags VALUES ({^2024-01-02}, "beta", .T.)
                INSERT INTO bind_flags VALUES ({^2024-01-01}, "alpha", .F.)
                INSERT INTO bind_flags VALUES ({^2024-01-02}, "beta", .NULL.)
                CREATE CURSOR bind_days (DayVal D)
                INSERT INTO bind_days VALUES ({^2024-01-01})
                INSERT INTO bind_days VALUES ({^2024-01-02})
                VAR sql := "SELECT p.Id, f.Active FROM bind_rows p JOIN bind_flags f ON p.Label = f.Label " + ;
                    "JOIN bind_days d ON f.DayVal = d.DayVal WHERE f.Active = .T."
                Verify(sql, {{1,TRUE}}, 9)
                DbSelectArea("bind_flags")
                INDEX ON DayVal TAG byday
                Verify(sql, {{1,TRUE}}, 9)
                DbSelectArea("bind_flags")
                Check.Equal(1, (INT)IndexOrd())
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD FlatJoinFields(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                AddJoinRows()
                CREATE CURSOR bind_meta (Seq I, SortKey I, Qty N(8,2) NULL)
                INSERT INTO bind_meta VALUES (11, 4, 10)
                INSERT INTO bind_meta VALUES (12, 2, .NULL.)
                INSERT INTO bind_meta VALUES (22, 1, 7)
                INSERT INTO bind_meta VALUES (33, 3, 1)
                VAR joins := " FROM bind_rows p JOIN bind_detail d ON p.Id = d.Id JOIN bind_meta t ON d.Seq = t.Seq"
                VAR streams := SqlOptimizationCount("StreamingMultiTableJoins")
                VAR hashes := SqlOptimizationCount("HashJoins")
                Verify("SELECT p.Label, d.Qty, t.Qty" + joins + " ORDER BY t.SortKey", ;
                    {{"alpha",NULL,7}, {"beta",4,NULL}, {"gamma",0,1}, {"beta",3.25,10}}, 10)
                VerifySqlOptimization("StreamingMultiTableJoins", streams)
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("HashJoins") - hashes)

                // Seq is unique in the first pair but ambiguous in the complete FROM list.
                VAR failure := Check.ThrowsAny<Error>({ =>
                    __SqlSelect("SELECT p.Id FROM bind_rows p JOIN bind_detail d ON (Seq) = p.Id " + ;
                        "JOIN bind_meta t ON t.SortKey = d.Id INTO CURSOR bind_out")
                })
                Check.Contains("Ambiguous field reference", failure:Message)
                Check.False(Used("bind_out"))
                // The inner Id shadows p.Id. Only the WHERE comparison refers to the outer row.
                SELECT p.Id, (SELECT COUNT(*) FROM bind_detail d JOIN bind_meta t ON ((Id)) = (SortKey) ;
                    WHERE d.Id > p.Id) AS hits FROM bind_rows p ORDER BY 1 INTO CURSOR bind_out
                VerifyTable(3, "Local join key in a correlated query", TRUE, {{1,3}, {2,2}, {3,1}})

                // Replacing bind_out buffers the join. All three Qty fields have ordinal 3.
                CREATE CURSOR bind_out (Id I)
                streams := SqlOptimizationCount("StreamingMultiTableJoins")
                VAR states := SqlOptimizationCount("SharedAggregateStates")
                Verify("SELECT p.Id, SUM(p.Qty), SUM(d.Qty), SUM(t.Qty), SUM(p.Qty), SUM(d.Qty)" + joins + ;
                    " GROUP BY p.Id ORDER BY 1", {{1,6.50,7.25,10,6.50,7.25}, {2,NULL,NULL,7,NULL,NULL}, {3,0,0,1,0,0}}, 12)
                Check.Equal(streams, SqlOptimizationCount("StreamingMultiTableJoins"))
                Check.Equal(IIF(disabled, 0, 2), SqlOptimizationCount("SharedAggregateStates") - states)
                Verify("SELECT p.Id, d.Seq, t.SortKey FROM bind_rows p CROSS JOIN bind_detail d CROSS JOIN bind_meta t " + ;
                    "WHERE p.Id = 3 AND d.Seq = 22 AND t.SortKey = 2", {{3,22,2}}, 6)

                DbSelectArea("bind_meta")
                INDEX ON Seq TAG byseq
                OrdSetFocus(0)
                CREATE CURSOR bind_tail (SortKey I, Val I)
                INSERT INTO bind_tail VALUES (2, 20)
                INSERT INTO bind_tail VALUES (4, 40)
                VAR indexes := SqlOptimizationCount("IndexJoins")
                Verify("SELECT p.Label, d.Seq, t.SortKey, e.Val FROM bind_rows p, bind_detail d, bind_meta t, bind_tail e " + ;
                    "WHERE p.Id = d.Id AND d.Seq = t.Seq AND t.SortKey = e.SortKey ORDER BY 2", ;
                    {{"beta",11,4,40}, {"beta",12,2,20}}, 14)
                VerifySqlOptimization("IndexJoins", indexes)
                VerifySqlOptimization("StreamingMultiTableJoins", streams)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SubqueryFields(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                AddJoinRows()
                DbGoTo(4)
                VAR sql := "SELECT p.Id FROM bind_rows p WHERE "
                // The inner alias shadows the outer one. Only the local fields should bind.
                Verify(sql + "p.Id IN (SELECT p.Id FROM bind_detail p WHERE p.Seq > 20)", {{2}, {3}}, 2)
                VAR scans := SqlOptimizationCount("InMemoryValueListExecutions")
                Verify(sql + "p.Id IN (SELECT Id FROM bind_detail d WHERE d.Id <= p.Id)", {{2}, {1}, {3}}, 2)
                Check.Equal(IIF(disabled, 0, 3), SqlOptimizationCount("InMemoryValueListExecutions") - scans)
                Verify(sql + "p.Id < (SELECT MAX(d.Seq) FROM bind_detail d WHERE d.Id < p.Id)", {{2}, {3}}, 2)
                Verify(sql + "EXISTS (SELECT d.Seq FROM bind_detail d WHERE d.Id > p.Id)", {{2}, {1}, {3}}, 1)
                DbSelectArea("bind_detail")
                Check.Equal(4, (INT)RecNo())
                // The next statement reuses the alias with different field ordinals.
                DbCloseArea()
                CREATE CURSOR bind_detail (Seq I, Id I)
                INSERT INTO bind_detail VALUES (40, 1)
                Verify(sql + "p.Id IN (SELECT p.Id FROM bind_detail p WHERE p.Seq > 20)", {{1}}, 2)
                SET OPTIMIZE OFF
                Verify(sql + "p.Id IN (SELECT d.Id FROM bind_detail d WHERE d.Id <= p.Id)", {{1}}, 0)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD CorrelationFields(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                AddJoinRows()
                VAR sql := "SELECT p.Id FROM bind_rows p WHERE "
                VAR byId := " FROM bind_detail d WHERE d.Id = p.Id"
                // The scan already reads inner equality keys and IN values by ordinal.
                Verify(sql + "EXISTS (SELECT d.Id" + byId + " AND d.Qty IS NULL)", {{2}}, 2)
                Verify(sql + "p.Id IN (SELECT d.Id" + byId + " AND d.Seq >= 22)", {{2}, {3}}, 2)
                Verify(sql + "p.Id < ANY (SELECT d.Seq" + byId + " AND d.Seq < 30)", {{2}, {1}}, 2)
                Verify(sql + "22 < (SELECT SUM(d.Seq)" + byId + " AND d.Seq <= 22)", {{1}}, 3)
                Verify(sql + "12 = (SELECT d.Seq" + byId + " AND d.Seq = 12)", {{1}}, 3)
                Verify(sql + "EXISTS (SELECT d.Id" + byId + " AND d.Qty = p.Qty)", {{1}, {3}}, 2)
                INSERT INTO bind_rows VALUES (1, "again", 0)
                VAR hits := SqlOptimizationCount("CorrelatedScalarCacheHits")
                Verify(sql + "3 = (SELECT COUNT(*) + 1" + byId + ")", {{1}, {1}}, 2)
                Check.Equal(IIF(disabled, 0, 1), SqlOptimizationCount("CorrelatedScalarCacheHits") - hits)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DmlFields(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                CREATE CURSOR bind_move (Id I, Src N(8,2) NULL, Dst I NULL, Seen I NULL)
                INSERT INTO bind_move VALUES (1, -3.75, 8, 7)
                INSERT INTO bind_move VALUES (2, .NULL., 9, 10)
                INSERT INTO bind_move VALUES (3, 17, 11, 12)
                // The second assignment reads the converted value staged by the first.
                VerifyDml("UPDATE p SET Dst = ((p.Src)), Seen = Dst FROM bind_move p WHERE (p.Id) BETWEEN 1 AND 2", 2, 3)
                Check.Equal(3, (INT)RecNo())
                VerifyTable(3, "Sequential assignments", FALSE, {{1,-3.75,-3,-3}, {2,NULL,NULL,NULL}, {3,17,11,12}})
                SET DELETED ON
                VerifyDml("DELETE p FROM bind_move p WHERE p.Dst IS NULL OR (p.Seen) == -3", 2, 2, TRUE)
                Check.Equal(3, (INT)RecNo())
                FOR VAR n := 1 TO 3
                    DbGoTo(n)
                    Check.Equal(n < 3, Deleted())
                NEXT
                VerifyDml("UPDATE bind_move SET Dst = Id WHERE Dst IS NULL", 0, 2)
                DbGoTo(2)
                Check.True(IsNull(FieldGet(3)))
                _TALLY := 77
                VAR failure := Check.ThrowsAny<Error>({ => __SqlUpdate("UPDATE bind_rows SET Id = Qty WHERE Qty IS NULL") })
                Check.Equal(1581u, failure:SubCode)
                Check.Equal(77, (INT)_TALLY)
                DbSelectArea("bind_rows")
                Check.Equal(2, (INT)FieldGet(1))
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD DmlFallbacks(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                PRIVATE Id := 77
                VerifyDml("UPDATE bind_rows SET Qty = m.Id", 2, 0)
                Check.Equal(77, (INT)FieldGet(3))
                VerifyDml("UPDATE bind_rows SET Qty = SqlVolatileProbe(Id) WHERE Id = 1", 1, 0)
                VerifyDml("DELETE FROM bind_rows WHERE Id = 2 AND SqlVolatileProbe(Id) = 1", 0, 0, TRUE)
                DbSetFilter("Id = 1")
                VerifyDml("UPDATE bind_rows SET Qty = Id WHERE Id = 2", 1, 0)
                DbClearFilter()
                VerifyTable(2, "Unbound assignments", FALSE, {{2,"alpha",2}, {1,"beta",1}})
                SET OPTIMIZE OFF
                VerifyDml("UPDATE bind_rows SET Qty = Id WHERE Id = 1", 1, 0)
                VerifyDml("DELETE FROM bind_rows WHERE Id = 2", 1, 0, TRUE)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SubqueryGuards(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                AddJoinRows()
                VAR sql := "SELECT p.Id FROM bind_rows p WHERE "
                VAR values := "p.Id IN (SELECT d.Id FROM bind_detail d WHERE d.Seq > 20)"
                Verify(sql + "SqlVolatileProbe(p.Id) > 0 AND " + values, {{2}, {3}}, 0)
                Verify(sql + "p.Id IN (SELECT d.Id FROM bind_detail d WHERE SqlVolatileProbe(d.Seq) > 20)", {{2}, {3}}, 0)
                VerifyDml("UPDATE bind_rows SET Qty = d.Seq FROM bind_detail d WHERE bind_rows.Id = d.Id", 3, 0)
                VerifyDml("UPDATE bind_rows SET Label = Label, Qty = " + ;
                    "(SELECT MAX(d.Seq) FROM bind_detail d WHERE d.Id = bind_rows.Id) WHERE Id > 0", 3, 0)
                VerifyDml("DELETE FROM bind_rows WHERE Id IN (SELECT d.Id FROM bind_detail d WHERE d.Seq = 22)", 1, 0, TRUE)

                // A custom driver can override field access.
                CREATE TABLE bind_custom FREE (Id I)
                INSERT INTO bind_custom VALUES (1)
                VAR path := DBF()
                DbCloseArea()
                Check.True(CoreDb.UseArea(TRUE, TYPEOF(ReadFaultRdd), path, "bind_custom", FALSE, FALSE))
                VerifyDml("UPDATE bind_custom SET Id = Id WHERE Id = 1", 1, 0)
                Verify(sql + "p.Id IN (SELECT Id FROM bind_custom)", {{1}}, 0)
                PRIVATE Id := 1
                CREATE CURSOR m (Id I)
                INSERT INTO m VALUES (3)
                Verify(sql + "p.Id IN (SELECT Id FROM m)", {{1}}, 0)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD Fallbacks(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                CREATE CURSOR bind_child (Id I)
                INSERT INTO bind_child VALUES (1)
                Verify("SELECT p.Id, c.Id FROM bind_rows p LEFT JOIN bind_child c ON p.Id = c.Id ORDER BY 1", ;
                    {{1,1}, {2,NULL}}, 0)
                CREATE CURSOR bind_more (Id I)
                INSERT INTO bind_more VALUES (1)
                VAR sql := "SELECT p.Id, t.Id FROM bind_rows p JOIN bind_child c ON p.Id = c.Id JOIN bind_more t ON c.Id = t.Id"
                DbSelectArea("bind_rows")
                DbGoTo(2)
                // The ON expression refers to a work area outside this comma group.
                Verify("SELECT c.Id, t.Id FROM bind_rows p, bind_child c JOIN bind_more t ON p.Id = t.Id " + ;
                    "WHERE p.Id = 1", {{1,1}}, 0)
                Verify("SELECT p.Id, t.Id FROM bind_rows p, bind_child c LEFT JOIN bind_more t " + ;
                    "ON ((p.Id)) = (t.Id) ORDER BY 1", {{1,1}, {2,1}}, 0)
                Verify(sql + " WHERE SqlVolatileProbe(p.Id) = 1", {{1,1}}, 0)
                Verify("SELECT p.Id, t.Id FROM bind_rows p JOIN (bind_child c JOIN bind_more t ON c.Id = t.Id) ON p.Id = c.Id", ;
                    {{1,1}}, 0)
                Verify("SELECT p.Id, t.Id FROM bind_rows p LEFT JOIN bind_child c ON p.Id = c.Id " + ;
                    "LEFT JOIN bind_more t ON c.Id = t.Id ORDER BY 1", {{1,1}, {2,NULL}}, 0)
                Verify("SELECT p.Id FROM bind_rows p LEFT JOIN bind_child c ON p.Id = c.Id " + ;
                    "WHERE NOT EXISTS (SELECT t.Id FROM bind_more t WHERE t.Id = c.Id)", {{2}}, 0)
                Verify("SELECT Id FROM bind_rows WHERE Id IN (SELECT Id FROM bind_child)", {{1}}, 1)
                Verify("SELECT Id FROM bind_rows WHERE SqlVolatileProbe(Id) = 2", {{2}}, 0)
                VAR nested := "SELECT Id FROM bind_more WHERE Id IN (SELECT Id FROM bind_rows)"
                DbSelectArea("bind_child")
                INDEX ON Id TAG byid
                DbSelectArea("bind_rows")
                Check.True(DbSetRelation("bind_child", {|| 1}, "1"))
                Verify("SELECT Id FROM bind_rows", {{2}, {1}}, 0)
                Verify(sql, {{1,1}}, 0)
                Verify(nested, {{1}}, 0)
                DbSelectArea("bind_rows")
                DbClearRelation()
                DbSetFilter("Id = 1")
                Verify("SELECT Id FROM bind_rows", {{2}, {1}}, 0)
                Verify(sql, {{1,1}}, 0)
                Verify(nested, {{1}}, 0)
                DbSelectArea("bind_rows")
                DbClearFilter()
                SET OPTIMIZE OFF
                Verify("SELECT Id FROM bind_rows ORDER BY Label", {{2}, {1}}, 0)
                Verify(sql, {{1,1}}, 0)
            })
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SharedAndTransactionalSources(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                CREATE TABLE bind_disk FREE (Id I)
                INSERT INTO bind_disk VALUES (1)
                VAR path := DBF()
                DbCloseArea()
                Check.True(DbUseArea(TRUE, "DBFVFP", path, "bind_disk", TRUE, FALSE))
                VerifyDml("UPDATE bind_disk SET Id = Id WHERE Id = 1", 1, 0)
                Verify("SELECT Id FROM bind_disk", {{1}}, 1)
                CREATE CURSOR bind_ids (Id I)
                INSERT INTO bind_ids VALUES (1)
                INSERT INTO bind_ids VALUES (2)
                VAR sql := "SELECT p.Label FROM bind_rows p JOIN bind_ids i ON p.Id = i.Id JOIN bind_disk d ON i.Id = d.Id"
                Verify(sql, {{"beta"}}, 7)
                DbSelectArea("bind_disk")
                Check.True(MakeTransactable())
                BEGIN TRANSACTION
                VerifyDml("UPDATE bind_rows SET Qty = Id WHERE Id = 0", 0, 0)
                UPDATE bind_disk SET Id = 2
                Verify("SELECT Id FROM bind_disk", {{2}}, 0)
                Verify(sql, {{"alpha"}}, 0)
                Verify("SELECT Id FROM bind_rows WHERE Id IN (SELECT Id FROM bind_disk)", {{2}}, 0)
                ROLLBACK
                Verify("SELECT Id FROM bind_disk", {{1}}, 1)
                Verify(sql, {{"beta"}}, 7)
            })
            RETURN
    END CLASS
END NAMESPACE
