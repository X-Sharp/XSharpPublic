USING System
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SourceBindingTests
        PRIVATE STATIC METHOD VerifySources(expected AS FoxSelectContext, actual AS FoxSelectContext) AS VOID
            Check.Equal(expected:TargetCursor, actual:TargetCursor)
            Check.Equal(expected:TableList:Count, actual:TableList:Count)
            Check.Equal(expected:SourceAliases:Count, actual:SourceAliases:Count)
            Check.Equal(expected:TableAliases:Count, actual:TableAliases:Count)
            FOR VAR i := 0 TO expected:TableList:Count - 1
                VAR name := expected:SourceAliases[i]
                Check.Equal(name, actual:SourceAliases[i])
                Check.Equal(expected:TableList[i], actual:TableList[i])
                Check.Equal(expected:TableAliases[name], actual:TableAliases[name])
            NEXT
            Check.Equal(expected:Joins:Count, actual:Joins:Count)
            FOR VAR i := 0 TO expected:Joins:Count - 1
                Check.Equal(expected:Joins[i]:TableName, actual:Joins[i]:TableName)
                Check.Equal(expected:Joins[i]:Alias, actual:Joins[i]:Alias)
            NEXT
            Check.Equal(expected:DerivedTables:Count, actual:DerivedTables:Count)
            FOREACH VAR entry IN expected:DerivedTables
                VerifySources(entry:Value, actual:DerivedTables[entry:Key])
            NEXT
            RETURN

        [Theory, InlineData(TRUE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(FALSE, FALSE)];
        PUBLIC METHOD ReuseAfterFailure(disabled AS LOGIC, grouped AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR bind_src (Id I, Grp I, Qty I)
                INSERT INTO bind_src VALUES (1, 1, 10)
                INSERT INTO bind_src VALUES (2, 2, 20)
                DbGoTo(1)
                VAR caller := RuntimeState.Workareas:CurrentWorkarea
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                VAR derived := "(SELECT Id FROM bind_src) d ON d.Id = b.Id"
                VAR sql := "SELECT a.Id, d.Id AS CopyId, (SELECT c.Qty FROM bind_src c WHERE c.Grp = a.Grp) AS Amount " + ;
                    "FROM bind_src a JOIN " + IIF(grouped, "(bind_src b JOIN " + derived + ") ON a.Id = b.Id", ;
                    "bind_src b ON a.Id = b.Id JOIN " + derived) + " ORDER BY a.Id INTO CURSOR bind_out"
                VAR expected := FoxEmbeddedSQL.ParseSqlSelect(sql)
                VAR query := FoxEmbeddedSQL.ParseSqlSelect(sql)
                Check.Equal(grouped, query:HasNestedJoinGroups)
                FOR VAR pass := 1 TO 3
                    IF pass == 2
                        // Force a scalar cardinality error while both temporary sources are open.
                        VAR failure := Check.ThrowsAny<Error>({ => FoxEmbeddedSQL.ExecuteSelect(query) })
                        Check.Contains("more than one record", failure:Message)
                    ELSE
                        FoxEmbeddedSQL.ExecuteSelect(query)
                        VerifyTable(2, sql, TRUE, {{1,1,10}, {2,2,IIF(pass == 1, 20, 30)}})
                        DbSelectArea("bind_src")
                    ENDIF
                    Check.False(Used("bind_out"))
                    Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                    Check.Same(caller, RuntimeState.Workareas:CurrentWorkarea)
                    Check.Equal(1, (INT)RecNo())
                    VerifySources(expected, query)
                    VerifySources(((SqlSubqueryExpressionContext)expected:SelectList[2]):Subquery, ;
                        ((SqlSubqueryExpressionContext)query:SelectList[2]):Subquery)
                    IF pass < 3
                        DbGoTo(2)
                        FieldPut(2, pass)
                        FieldPut(3, 30)
                        DbGoTo(1)
                    ENDIF
                NEXT
            }, disabled)
            RETURN

        [ThreadStatic];
        INTERNAL STATIC SwitchSession AS Action

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD SessionChangedOnSecondRow(disabled AS LOGIC, replaceSource AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE bind_auto FREE (id I)
                INSERT INTO bind_auto VALUES (1)
                INSERT INTO bind_auto VALUES (2)
                DbCloseArea()
                CREATE CURSOR bind_caller (id I)
                VAR owner := RuntimeState.DataSession
                VAR caller := owner:CurrentWorkarea
                VAR observer := DataSession{"SQL callback"}
                VAR target := IIF(replaceSource, "bind_auto", "bind_result")
                VAR sql := "SELECT id FROM bind_auto WHERE SqlBindingRow(id) > 0 INTO CURSOR " + target
                VAR query := FoxEmbeddedSQL.ParseSqlSelect(sql)
                VAR expected := FoxEmbeddedSQL.ParseSqlSelect(sql)
                TRY
                    RuntimeState.SetDataSession(observer)
                    CREATE CURSOR bind_other (id I)
                    INSERT INTO bind_other VALUES (77)
                    VAR observerRdd := observer:CurrentWorkarea
                    RuntimeState.SetDataSession(owner)
                    VAR failure := InvalidOperationException{"SQL callback changed sessions"}
                    SwitchSession := { =>
                        // Both sessions now have the same alias in the same slot.
                        VAR slot := owner:FindAlias(target)
                        RuntimeState.SetDataSession(observer)
                        Check.True(observer:MoveArea(observerRdd, slot, target))
                        THROW failure
                    }
                    _TALLY := 87
                    Check.Same(failure, Check.ThrowsAny<InvalidOperationException>({ => FoxEmbeddedSQL.ExecuteSelect(query) }))
                    Check.Same(owner, RuntimeState.DataSession)
                    Check.Same(caller, owner:CurrentWorkarea)
                    Check.Equal(87, (INT)_TALLY)
                    Check.Equal(1, owner:OpenAliases:Count)
                    Check.Same(observerRdd, observer:GetRDD(observer:FindAlias(target)))
                    Check.Equal(77, (INT)observerRdd:GetValue(1))
                    VerifySources(expected, query)

                    SwitchSession := NULL
                    FoxEmbeddedSQL.ExecuteSelect(query)
                    VerifyTable(2, sql, TRUE, {{1}, {2}})
                    Check.Equal(1, owner:OpenAliases:Count)
                    Check.Same(observerRdd, observer:GetRDD(observer:FindAlias(target)))
                    VerifySources(expected, query)
                FINALLY
                    SwitchSession := NULL
                    RuntimeState.SetDataSession(owner)
                    DataSession.Close(observer)
                END TRY
            }, disabled)
            RETURN

        [Fact];
        PUBLIC METHOD WildcardViewAcquisitionFailure() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE bind_db
                CREATE TABLE bind_open (Id I)
                VAR original := RuntimeState.Workareas:CurrentWorkarea
                CREATE TABLE bind_auto (NextId I)
                DbCloseArea()
                CREATE CURSOR bind_caller (Id I)
                VAR caller := RuntimeState.Workareas:CurrentWorkarea
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                VAR sql := "CREATE SQL VIEW bind_view AS SELECT a.*, b.NextId, c.Qty FROM bind_open a " + ;
                    "JOIN bind_auto b ON b.NextId = a.Id JOIN bind_missing c ON c.Id = a.Id"
                VAR failure := Check.ThrowsAny<Error>({ => __SqlCreateView(sql) })
                Check.Contains("bind_missing", failure:Message, StringComparison.OrdinalIgnoreCase)
                Check.Null(DbcManager.ActiveDatabase:FindView("bind_view"))
                Check.False(Used("bind_auto"))
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                Check.Same(caller, RuntimeState.Workareas:CurrentWorkarea)
                Check.Same(original, RuntimeState.Workareas:GetRDD(original:Area))

                CREATE TABLE bind_missing (Id I, Qty I)
                DbCloseArea()
                DbSelectArea("bind_caller")
                Check.True(__SqlCreateView(sql))
                Check.Equal(3, DbcManager.ActiveDatabase:FindView("bind_view"):Fields:Count)
                Check.False(Used("bind_auto"))
                Check.False(Used("bind_missing"))
                Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                Check.Same(caller, RuntimeState.Workareas:CurrentWorkarea)
                Check.Same(original, RuntimeState.Workareas:GetRDD(original:Area))
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE

FUNCTION SqlBindingRow(id AS INT) AS INT
    IF id == 2
        XSharp.EmbeddedSQL.Tests.SourceBindingTests.SwitchSession?:Invoke()
    ENDIF
    RETURN id
