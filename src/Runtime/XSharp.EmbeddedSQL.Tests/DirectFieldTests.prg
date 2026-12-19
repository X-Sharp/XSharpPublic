USING System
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
            VAR actual := SqlOptimizationCount("DirectFieldBindings") - before
            IF !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
                bindings := 0
            ENDIF
            Check.True(actual == bindings, i"{sql} expected {bindings} field bindings, got {actual}")
            Check.Equal((INT)expected:Count, (INT)_TALLY)
            VerifyTable((DWORD)expected:Count, sql, TRUE, expected)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ProjectionAndOrdering(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                Verify("SELECT p.* FROM bind_rows p ORDER BY 1", {{1,"beta",3.25}, {2,"alpha",NULL}}, 3)
                Verify("SELECT (p.Id) AS Label, p.Id + 10 AS PlusTen FROM bind_rows p ORDER BY Label", ;
                    {{1,11}, {2,12}}, 1)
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

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD Fallbacks(disabled AS LOGIC) AS VOID
            WithRows(disabled, { =>
                CREATE CURSOR bind_child (Id I)
                INSERT INTO bind_child VALUES (1)
                Verify("SELECT p.Id, c.Id FROM bind_rows p LEFT JOIN bind_child c ON p.Id = c.Id ORDER BY 1", ;
                    {{1,1}, {2,NULL}}, 0)
                Verify("SELECT Id FROM bind_rows WHERE Id IN (SELECT Id FROM bind_child)", {{1}}, 0)
                Verify("SELECT Id FROM bind_rows WHERE SqlVolatileProbe(Id) = 2", {{2}}, 0)
                DbSelectArea("bind_child")
                INDEX ON Id TAG byid
                DbSelectArea("bind_rows")
                Check.True(DbSetRelation("bind_child", {|| 1}, "1"))
                Verify("SELECT Id FROM bind_rows", {{2}, {1}}, 0)
                DbSelectArea("bind_rows")
                DbClearRelation()
                DbSetFilter("Id = 1")
                Verify("SELECT Id FROM bind_rows", {{1}}, 0)
                DbSelectArea("bind_rows")
                DbClearFilter()
                SET OPTIMIZE OFF
                Verify("SELECT Id FROM bind_rows ORDER BY Label", {{2}, {1}}, 0)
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
                Verify("SELECT Id FROM bind_disk", {{1}}, 1)
                DbSelectArea("bind_disk")
                Check.True(MakeTransactable())
                BEGIN TRANSACTION
                UPDATE bind_disk SET Id = 2
                Verify("SELECT Id FROM bind_disk", {{2}}, 0)
                ROLLBACK
                Verify("SELECT Id FROM bind_disk", {{1}}, 1)
            })
            RETURN
    END CLASS
END NAMESPACE
