USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.TestSupport
USING XSharp.VFP
USING Xunit
USING Check := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    INTERNAL SEALED CLASS SqlCloseFaultSession INHERIT DataSession
        INTERNAL BeforeClose AS Action<DWORD>

        INTERNAL CONSTRUCTOR()
            SUPER("SQL cleanup")

        PROTECTED OVERRIDE METHOD CanClose(area AS DWORD) AS LOGIC
            SELF:BeforeClose?:Invoke(area)
            RETURN SUPER:CanClose(area)
    END CLASS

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

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ReuseGroupedBranch(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR reuse_src (id I, grp I)
                INSERT INTO reuse_src VALUES (1, 1)
                INSERT INTO reuse_src VALUES (2, 1)
                VAR sql := "SELECT TOP 1 grp, COUNT(*) AS hits FROM reuse_src WHERE id > 0 " + ;
                    "GROUP BY grp HAVING COUNT(*) > 1 ORDER BY hits DESC INTO CURSOR reuse_out"
                VAR query := FoxEmbeddedSQL.ParseSqlSelect(sql)
                FOR VAR pass := 1 TO 3
                    DbSelectArea("reuse_src")
                    DbGoTo(2)
                    FieldPut(2, IIF(pass == 2, 2, 1))
                    FoxEmbeddedSQL.ExecuteSelect(query)
                    VerifyTable(IIF(pass == 2, 0u, 1u), sql, TRUE, IIF(pass == 2, {}, {{1,2}}))
                    DbSelectArea("reuse_src")
                    Check.Equal(2, (INT)RecNo())
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ReuseJoinAfterScalarFailure(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR jr_left (id I)
                INSERT INTO jr_left VALUES (1)
                INSERT INTO jr_left VALUES (2)
                CREATE CURSOR jr_right (id I)
                INSERT INTO jr_right VALUES (1)
                INSERT INTO jr_right VALUES (1)
                CREATE CURSOR jr_lookup (id I)
                INSERT INTO jr_lookup VALUES (2)
                INSERT INTO jr_lookup VALUES (2)
                VAR sql := "SELECT a.id, b.id AS matched, (SELECT c.id FROM jr_lookup c WHERE c.id=a.id) AS val " + ;
                    "FROM jr_left a LEFT JOIN jr_right b ON a.id=b.id ORDER BY a.id INTO CURSOR jr_out"
                VAR query := FoxEmbeddedSQL.ParseSqlSelect(sql)
                VAR expected := FoxEmbeddedSQL.ParseSqlSelect(sql)
                Check.ThrowsAny<Error>({ => FoxEmbeddedSQL.ExecuteSelect(query) })
                Check.False(Used("jr_out"))
                VerifySources(expected, query)
                DbSelectArea("jr_lookup")
                DbGoTo(2)
                FieldPut(1, 3)
                FoxEmbeddedSQL.ExecuteSelect(query)
                VerifyTable(3u, sql, TRUE, {{1,1,NULL},{1,1,NULL},{2,NULL,2}})
                VerifySources(expected, query)
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ReuseGroupedScalarAfterFailure(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR rg_parent (grp I)
                INSERT INTO rg_parent VALUES (1)
                INSERT INTO rg_parent VALUES (1)
                INSERT INTO rg_parent VALUES (2)
                CREATE CURSOR rg_child (code I, qty I)
                INSERT INTO rg_child VALUES (1, 10)
                INSERT INTO rg_child VALUES (2, 20)
                VAR sql := "SELECT p.grp, (SELECT c.qty FROM rg_child c WHERE c.code=p.grp) AS amount " + ;
                    "FROM rg_parent p GROUP BY p.grp HAVING amount>0 ORDER BY amount DESC INTO CURSOR rg_out"
                VAR query := FoxEmbeddedSQL.ParseSqlSelect(sql)
                VAR expected := FoxEmbeddedSQL.ParseSqlSelect(sql)
                FOR VAR pass := 1 TO 3
                    DbSelectArea("rg_child")
                    DbGoTo(2)
                    FieldPut(1, IIF(pass == 2, 1, 2))
                    FieldPut(2, IIF(pass == 3, 0, 20))
                    IF pass == 2
                        VAR failure := Check.ThrowsAny<Error>({ => FoxEmbeddedSQL.ExecuteSelect(query) })
                        Check.Contains("more than one record", failure:Message)
                    ELSE
                        FoxEmbeddedSQL.ExecuteSelect(query)
                        VerifyTable(IIF(pass == 1, 2u, 1u), sql, TRUE, IIF(pass == 1, {{2,20},{1,10}}, {{1,10}}))
                    ENDIF
                    Check.False(Used("rg_out"))
                    VerifySources(expected, query)
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ReuseNestedBranches(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR nb_src (id I)
                INSERT INTO nb_src VALUES (1)
                VAR sql := "SELECT d.id FROM (SELECT id FROM nb_src) d UNION ALL " + ;
                    "SELECT e.id FROM (SELECT id FROM nb_src) e INTO CURSOR nb_out"
                VAR expected := FoxEmbeddedSQL.ParseSqlSelect(sql)
                VAR query := FoxEmbeddedSQL.ParseSqlSelect(sql)
                VAR count := RuntimeState.Workareas:OpenAliases:Count
                FOR VAR pass := 1 TO 2
                    FoxEmbeddedSQL.ExecuteSelect(query)
                    VerifyTable(2, sql, TRUE, {{pass},{pass}})
                    VerifySources(expected, query)
                    VerifySources(expected:UnionBranches[0], query:UnionBranches[0])
                    Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
                    DbSelectArea("nb_src")
                    DbGoTo(1)
                    FieldPut(1, 2)
                NEXT
            }, disabled)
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

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD UnionBranchCloseFailure(disabled AS LOGIC, failOutput AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR session := SqlCloseFaultSession{}
                VAR previous := RuntimeState.SetDataSession(session)
                TRY
                    CREATE CURSOR close_src (id I)
                    INSERT INTO close_src VALUES (1)
                    VAR caller := session:CurrentWorkarea
                    VAR sql := "SELECT id FROM close_src UNION ALL SELECT id FROM close_src " + ;
                        "UNION ALL SELECT id FROM close_src INTO CURSOR close_result"
                    VAR branches := List<IRdd>{}
                    VAR primary := IOException{"Result creation failed"}
                    VAR last := IOException{"Last close failed"}
                    VAR middle := IOException{"Middle close failed"}
                    LOCAL observe := { sender, args =>
                        IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileCreate
                            IF !String.Equals(sender:Alias, "close_result", StringComparison.OrdinalIgnoreCase)
                                branches:Add(sender)
                            ELSEIF failOutput
                                THROW primary
                            ENDIF
                        ENDIF
                    } AS XSharp.DbNotifyEventHandler
                    session:BeforeClose := { area =>
                        IF branches:Count == 3
                            IF area == branches[2]:Area
                                THROW last
                            ELSEIF failOutput .AND. area == branches[1]:Area
                                THROW middle
                            ENDIF
                        ENDIF
                    }
                    CoreDb.Notify += observe
                    TRY
                        _TALLY := 87
                        VAR caught := Check.ThrowsAny<Exception>({ => __SqlSelect(sql) })
                        IF failOutput
                            VAR errors := Check.IsType<AggregateException>(caught):InnerExceptions
                            Check.Equal(3, errors:Count)
                            Check.Same(primary, errors[0])
                            Check.Same(last, errors[1])
                            Check.Same(middle, errors[2])
                        ELSE
                            Check.Same(last, caught)
                        ENDIF
                    FINALLY
                        CoreDb.Notify -= observe
                        session:BeforeClose := NULL
                    END TRY
                    Check.Equal(87, (INT)_TALLY)
                    Check.Same(caller, session:CurrentWorkarea)
                    Check.False(Used("close_result"))
                    Check.Null(session:GetRDD(branches[0]:Area))
                    Check.Equal(IIF(failOutput, 3, 2), session:OpenAliases:Count)
                    FOR VAR i := IIF(failOutput, 1, 2) TO 2
                        Check.True(session:CloseArea(branches[i]:Area))
                    NEXT
                    __SqlSelect(sql)
                    VerifyTable(3, sql, TRUE, {{1}, {1}, {1}})
                    Check.Equal(1, session:OpenAliases:Count)
                FINALLY
                    RuntimeState.SetDataSession(previous)
                    DataSession.Close(session)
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
