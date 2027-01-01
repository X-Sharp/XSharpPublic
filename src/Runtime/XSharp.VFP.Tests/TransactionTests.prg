USING XSharp.TestSupport
// TransactionTests.prg
//
// Comprehensive VFP 9-compatible transaction tests.

USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

    [Xunit.Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS TransactionTests

        PRIVATE STATIC METHOD ExpectErrorCode(expectedCode AS DWORD, work AS Action) AS Error
            TRY
                work()
            CATCH ex AS Error
                XunitAssert.Equal(expectedCode, ex:SubCode)
                RETURN ex
            END TRY
            THROW Exception{"Expected Error with SubCode " + expectedCode:ToString()}

        PRIVATE STATIC METHOD ExpectRddErrorCode(expectedCode AS DWORD, operation AS Func<LOGIC>) AS VOID
            RuntimeState.LastRddError := NULL
            TRY
                VAR ok := operation()
                IF ok
                    THROW Exception{"Expected RDD failure with SubCode " + expectedCode:ToString()}
                ENDIF
                VAR err := RuntimeState.LastRddError ASTYPE Error
                XunitAssert.NotNull(err)
                XunitAssert.Equal(expectedCode, err:SubCode)
            CATCH ex AS Error
                XunitAssert.Equal(expectedCode, ex:SubCode)
            END TRY
            RETURN

        PRIVATE STATIC METHOD OpenTestDbc(name AS STRING) AS STRING
            VAR dbPath := Path.Combine(SetDefault(), name + ".dbc")
            XunitAssert.True(Dbc.Create(dbPath))
            XunitAssert.True(Dbc.Open(dbPath, FALSE, FALSE, FALSE))
            Dbc.Select(name)
            RETURN dbPath

        [Fact];
        PUBLIC METHOD LifecycleNestingAndErrors() AS VOID
            RunInEmbeddedSqlScope({ =>
                XunitAssert.Equal(0, TxnLevel())
                ExpectErrorCode(1591u, { =>
                    END TRANSACTION
                })
                ExpectErrorCode(1592u, { =>
                    ROLLBACK
                })
                XunitAssert.Equal(0, TxnLevel())

                FOR LOCAL level := 1 AS INT TO 5
                    BEGIN TRANSACTION
                    XunitAssert.Equal(level, TxnLevel())
                NEXT
                ExpectErrorCode(1590u, { =>
                    BEGIN TRANSACTION
                })
                XunitAssert.Equal(5, TxnLevel())

                END TRANSACTION
                XunitAssert.Equal(4, TxnLevel())
                ROLLBACK
                XunitAssert.Equal(3, TxnLevel())
                DO WHILE TxnLevel() > 0
                    ROLLBACK
                ENDDO
                XunitAssert.Equal(0, TxnLevel())
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD LocalScopesRespectManualParentsAndProtectTheirLevels() AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("scope_db")
                CREATE TABLE scope_tbl (id I, note M)
                INSERT INTO scope_tbl VALUES (1, "original")
                BEGIN TRANSACTION
                BEGIN USING VAR scope := DbTransactionManager.BeginScope()
                    XunitAssert.Equal(2, TxnLevel())
                    UPDATE scope_tbl SET note = "inner"
                    ExpectErrorCode(1593u, { =>
                        BEGIN TRANSACTION
                    })
                    ExpectErrorCode(1593u, { =>
                        END TRANSACTION
                    })
                    ExpectErrorCode(1593u, { =>
                        ROLLBACK
                    })
                    scope:Commit()
                END USING
                XunitAssert.Equal(1, TxnLevel())
                SELECT note FROM scope_tbl INTO CURSOR merged
                VerifyTable(1, "Scope merged", TRUE, {{"inner"}})
                ROLLBACK
                SELECT note FROM scope_tbl INTO CURSOR restored
                VerifyTable(1, "Parent rollback", TRUE, {{"original"}})

                BEGIN USING VAR outer := DbTransactionManager.BeginScope()
                    INSERT INTO scope_tbl VALUES (2, "kept")
                    TRY
                        BEGIN USING VAR inner := DbTransactionManager.BeginScope()
                            DELETE FROM scope_tbl WHERE id = 1
                            UPDATE scope_tbl SET note = "discarded" WHERE id = 2
                            THROW InvalidOperationException{"abort child"}
                        END USING
                    CATCH failure AS InvalidOperationException
                        XunitAssert.Equal("abort child", failure:Message)
                    END TRY
                    XunitAssert.Equal(1, TxnLevel())
                    outer:Commit()
                END USING
                XunitAssert.Equal(0, TxnLevel())
                SELECT id, note, Deleted() AS gone FROM scope_tbl ORDER BY id INTO CURSOR checked_rows
                VerifyTable(2, "Local commit", TRUE, {{1, "original", FALSE}, {2, "kept", FALSE}})
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD NestedCommitAndRollbackSemantics() AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("nest_db")
                CREATE TABLE nest_t (id I, val C(12), note M NULL)
                INSERT INTO nest_t VALUES (1, "orig", "m0")

                // Inner commit + outer rollback reverts inner changes too.
                BEGIN TRANSACTION
                    UPDATE nest_t SET val = "outer1", note = "m1" WHERE id = 1
                    INSERT INTO nest_t VALUES (2, "row2", "m2")
                    BEGIN TRANSACTION
                        UPDATE nest_t SET val = "inner1", note = .NULL. WHERE id = 1
                        INSERT INTO nest_t VALUES (3, "row3", "m3")
                    END TRANSACTION
                    XunitAssert.Equal(1, TxnLevel())
                    XunitAssert.Equal(3, (INT)RecCount("nest_t"))
                ROLLBACK

                XunitAssert.Equal(0, TxnLevel())
                SELECT id, val, note FROM nest_t ORDER BY id INTO CURSOR chk1
                VerifyTable(1, "Outer ROLLBACK must revert nested committed changes", TRUE, {{1, "orig", "m0"}})

                // Inner rollback + outer commit preserves outer changes only.
                BEGIN TRANSACTION
                    UPDATE nest_t SET val = "outer_ok", note = "m_ok" WHERE id = 1
                    INSERT INTO nest_t VALUES (2, "outer_row2", "m2_ok")
                    BEGIN TRANSACTION
                        UPDATE nest_t SET val = "inner_bad", note = "m_bad" WHERE id = 1
                        INSERT INTO nest_t VALUES (3, "inner_row3", "m3_bad")
                        DELETE FROM nest_t WHERE id = 2
                    ROLLBACK
                    XunitAssert.Equal(1, TxnLevel())
                    SELECT id, val, note, Deleted() AS is_del FROM nest_t ORDER BY id INTO CURSOR chk_mid
                    VerifyTable(2, "Inner ROLLBACK must keep outer writes", TRUE, ;
                        {{1, "outer_ok", "m_ok", FALSE}, {2, "outer_row2", "m2_ok", FALSE}})
                END TRANSACTION

                XunitAssert.Equal(0, TxnLevel())
                SELECT id, val, note FROM nest_t ORDER BY id INTO CURSOR chk2
                VerifyTable(2, "Outer END TRANSACTION commits surviving outer writes", TRUE, ;
                    {{1, "outer_ok", "m_ok"}, {2, "outer_row2", "m2_ok"}})
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD DeepFiveLevelPartialRollbacks() AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("deep5")
                CREATE TABLE d5 (id I, lvl I, note M)
                INSERT INTO d5 VALUES (1, 0, "lvl0")

                BEGIN TRANSACTION
                    UPDATE d5 SET lvl = 1, note = "lvl1" WHERE id = 1
                    BEGIN TRANSACTION
                        UPDATE d5 SET lvl = 2, note = "lvl2" WHERE id = 1
                        BEGIN TRANSACTION
                            UPDATE d5 SET lvl = 3, note = "lvl3" WHERE id = 1
                            BEGIN TRANSACTION
                                UPDATE d5 SET lvl = 4, note = "lvl4" WHERE id = 1
                                BEGIN TRANSACTION
                                    UPDATE d5 SET lvl = 5, note = "lvl5" WHERE id = 1
                                    INSERT INTO d5 VALUES (5, 5, "r5")
                                ROLLBACK
                                XunitAssert.Equal(4, TxnLevel())
                                DbSelectArea("d5")
                                DbGoTo(1)
                                XunitAssert.Equal(4, (INT)FieldGet(2))
                                XunitAssert.Equal("lvl4", (STRING)FieldGet(3))
                                XunitAssert.Equal(1, (INT)RecCount("d5"))
                            END TRANSACTION
                            XunitAssert.Equal(3, TxnLevel())
                            INSERT INTO d5 VALUES (4, 4, "r4")
                        ROLLBACK
                        XunitAssert.Equal(2, TxnLevel())
                        DbSelectArea("d5")
                        DbGoTo(1)
                        XunitAssert.Equal(2, (INT)FieldGet(2))
                        XunitAssert.Equal("lvl2", (STRING)FieldGet(3))
                        XunitAssert.Equal(1, (INT)RecCount("d5"))
                    END TRANSACTION
                END TRANSACTION

                DbSelectArea("d5")
                DbGoTo(1)
                XunitAssert.Equal(2, (INT)FieldGet(2))
                XunitAssert.Equal("lvl2", (STRING)FieldGet(3))
                XunitAssert.Equal(1, (INT)RecCount("d5"))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD IsTransactableAndMakeTransactableSemantics() AS VOID
            RunInEmbeddedSqlScope({ =>
                XunitAssert.False(IsTransactable())
                XunitAssert.True(MakeTransactable())
                ExpectErrorCode(13u, { => IsTransactable("no_such_alias") })
                ExpectErrorCode(13u, { => MakeTransactable("no_such_alias") })

                OpenTestDbc("tx_meta")
                CREATE TABLE dbc_tbl (id I, val C(10))
                XunitAssert.True(IsTransactable("dbc_tbl"))
                XunitAssert.True(IsTransactable())

                CREATE CURSOR tx_cur (id I, val C(10))
                INSERT INTO tx_cur VALUES (1, "c1")
                XunitAssert.False(IsTransactable("tx_cur"))
                XunitAssert.True(MakeTransactable("tx_cur"))
                XunitAssert.True(IsTransactable("tx_cur"))

                BEGIN TRANSACTION
                    UPDATE tx_cur SET val = "c1_tx" WHERE id = 1
                    INSERT INTO tx_cur VALUES (2, "c2_tx")
                ROLLBACK
                DbSelectArea("tx_cur")
                XunitAssert.Equal(1, (INT)RecCount("tx_cur"))
                DbGoTo(1)
                XunitAssert.Equal("c1", AllTrim((STRING)FieldGet(2)))

                SET MULTILOCKS ON
                // Table buffering rejects MAKETRANSACTABLE with Error 1579.
                CREATE CURSOR buf_cur (id I)
                XunitAssert.True(CursorSetProp("Buffering", 5, "buf_cur"))
                ExpectErrorCode(1579u, { => MakeTransactable("buf_cur") })
                DbCloseArea("buf_cur")

                // Free table: non-transactable by default, propagates across USE AGAIN, resets after close.
                CREATE TABLE free_tbl FREE (id I, val C(10), note M)
                INSERT INTO free_tbl VALUES (1, "orig", "m0")
                XunitAssert.False(IsTransactable("free_tbl"))

                BEGIN TRANSACTION
                    UPDATE free_tbl SET val = "persisted", note = "m1" WHERE id = 1
                ROLLBACK
                DbSelectArea("free_tbl")
                DbGoTo(1)
                XunitAssert.Equal("persisted", AllTrim((STRING)FieldGet(2)))
                XunitAssert.Equal("m1", (STRING)FieldGet(3))

                VAR freePath := (STRING)DbInfo(DBI_FULLPATH)
                DbCloseArea("free_tbl")
                DbUseArea(TRUE, "DBFVFP", freePath, "free_tbl", TRUE, FALSE)
                DbUseArea(TRUE, "DBFVFP", freePath, "free_again", TRUE, FALSE)
                XunitAssert.False(IsTransactable("free_again"))
                XunitAssert.True(MakeTransactable("free_tbl"))
                XunitAssert.True(IsTransactable("free_tbl"))
                XunitAssert.True(IsTransactable("free_again"))

                // Mid-transaction MAKETRANSACTABLE: writes before persist, writes after roll back.
                DbCloseArea("free_again")
                DbCloseArea("free_tbl")
                DbUseArea(TRUE, "DBFVFP", freePath, "free_tbl", TRUE, FALSE)
                XunitAssert.False(IsTransactable("free_tbl"))

                BEGIN TRANSACTION
                    UPDATE free_tbl SET val = "before_mt" WHERE id = 1
                    XunitAssert.True(MakeTransactable("free_tbl"))
                    UPDATE free_tbl SET val = "after_mt" WHERE id = 1
                    INSERT INTO free_tbl VALUES (2, "new_after", "m2")
                ROLLBACK
                DbSelectArea("free_tbl")
                XunitAssert.Equal(1, (INT)RecCount("free_tbl"))
                DbGoTo(1)
                XunitAssert.Equal("before_mt", AllTrim((STRING)FieldGet(2)))

                // NOUPDATE read-only alias allows MAKETRANSACTABLE.
                DbCloseArea("free_tbl")
                DbUseArea(TRUE, "DBFVFP", freePath, "free_ro", TRUE, TRUE)
                XunitAssert.True(MakeTransactable("free_ro"))
                XunitAssert.True(IsTransactable("free_ro"))
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DmlTypesMemosAndNulls(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("dml_db")
                CREATE TABLE dml_t (id I, code V(12) NULL, price Y NULL, ts T NULL, ;
                    dt D NULL, note M NULL, flag L NULL)
                INSERT INTO dml_t VALUES (1, "init", $12.34, DateTime{2026, 1, 2, 3, 4, 5}, ;
                    SToD("20260102"), "memo_init", TRUE)

                BEGIN TRANSACTION
                    // SQL INSERT variants
                    INSERT INTO dml_t (id, code, price, ts, dt, note, flag) ;
                        VALUES (2, "ins_val", $99.50, .NULL., SToD("20260203"), "memo_2", FALSE)

                    PRIVATE id := 3
                    PRIVATE code := "memvar"
                    PRIVATE note := "memo_3"
                    INSERT INTO dml_t FROM MEMVAR

                    LOCAL oRow := CREATEOBJECT("Empty") AS OBJECT
                    AddProperty(oRow, "id", 4)
                    AddProperty(oRow, "code", "name_obj")
                    AddProperty(oRow, "note", "memo_4")
                    INSERT INTO dml_t FROM NAME oRow

                    DIMENSION aRow[1, 7]
                    aRow[1, 1] := 5
                    aRow[1, 2] := "arr_row"
                    aRow[1, 3] := $5.00
                    aRow[1, 4] := DateTime{2026, 6, 7, 8, 9, 10}
                    aRow[1, 5] := SToD("20260607")
                    aRow[1, 6] := "memo_5"
                    aRow[1, 7] := TRUE
                    INSERT INTO dml_t FROM ARRAY aRow

                    // xBase APPEND BLANK + REPLACE + DELETE + RECALL + UPDATE + DELETE FROM
                    DbSelectArea("dml_t")
                    APPEND BLANK
                    REPLACE id WITH 6, code WITH "xbase", note WITH "memo_6"
                    DELETE FROM dml_t WHERE id = 4
                    UPDATE dml_t SET code = "updated1", note = .NULL., price = 44.44 WHERE id = 1
                    DbGoTo(5)
                    DELETE
                    RECALL

                    DbSelectArea("dml_t")
                    DbGoTo(1)
                    XunitAssert.Equal("updated1", (STRING)FieldGet(2))
                    XunitAssert.Equal($44.44, (CURRENCY)FieldGet(3))
                    XunitAssert.True(IsNull(FieldGet(6)))
                    XunitAssert.Equal(6, (INT)RecCount("dml_t"))
                    SELECT id, price, note FROM dml_t WHERE !Deleted() ORDER BY id INTO CURSOR tx_view
                    XunitAssert.Equal(5, (INT)_TALLY)
                    VerifyTable(5, "Uncommitted DML view mismatch", TRUE, { ;
                        {1, $44.44, DBNull.Value}, ;
                        {2, $99.50, "memo_2"}, ;
                        {3, $0.00, "memo_3"}, ;
                        {5, $5.00, "memo_5"}, ;
                        {6, $0.00, "memo_6"}})
                    DbSelectArea("dml_t")
                    DbGoTo(5)
                ROLLBACK

                // Verify rolled-back record pointer lands at EOF if previously beyond committed RecCount.
                DbSelectArea("dml_t")
                XunitAssert.Equal(1, (INT)RecCount("dml_t"))
                XunitAssert.Equal(2, (INT)RecNo("dml_t"))
                XunitAssert.True(Eof("dml_t"))
                DbGoTo(1)
                XunitAssert.Equal("init", (STRING)FieldGet(2))
                XunitAssert.Equal($12.34, (CURRENCY)FieldGet(3))
                XunitAssert.Equal("memo_init", (STRING)FieldGet(6))
                XunitAssert.True((LOGIC)FieldGet(7))

                // Commit path
                BEGIN TRANSACTION
                    UPDATE dml_t SET note = "memo_committed", flag = FALSE WHERE id = 1
                    INSERT INTO dml_t (id, code, note) VALUES (2, "committed2", "memo_c2")
                END TRANSACTION
                SELECT id, note FROM dml_t ORDER BY id INTO CURSOR committed_view
                VerifyTable(2, "Committed DML + memo mismatch", TRUE, ;
                    {{1, "memo_committed"}, {2, "memo_c2"}})
                DbSelectArea("dml_t")
                DbGoTo(1)
                XunitAssert.Equal("init", (STRING)FieldGet(2))
                XunitAssert.False((LOGIC)FieldGet(7))
                DbGoTo(2)
                XunitAssert.Equal("committed2", (STRING)FieldGet(2))
            }, disableOptimizations)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD IndexesOptimizerConstraintsAutoIncAndRi(disableOptimizations AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("idx_db")
                CREATE TABLE parents (pid I PRIMARY KEY, code C(6) UNIQUE, tag_num I AUTOINC NEXTVALUE 10 STEP 2, ;
                    score I CHECK score >= 0 ERROR "Negative score", label C(12) DEFAULT "def_lbl")
                INSERT INTO parents (pid, code, score) VALUES (1, "A", 100)
                INDEX ON score TAG score_desc DESCENDING
                INDEX ON Upper(code) TAG ucode FOR score > 10

                CREATE TABLE children (cid I PRIMARY KEY, pid I REFERENCES parents)
                INSERT INTO children VALUES (10, 1)
                VAR childMeta := DbcManager.ActiveDatabase:FindTable("children")
                VAR childPath := Path.Combine(Path.GetDirectoryName(Dbc()), childMeta:Path)
                DbCloseArea("children")
                childMeta:Relations[0]:RIInfo := "RRR"
                childMeta:Properties:Add(DatabasePropertyType.InsertTrigger, "__ri_insert_children()")
                childMeta:Properties:Add(DatabasePropertyType.UpdateTrigger, "__ri_update_children()")
                childMeta:Properties:Add(DatabasePropertyType.DeleteTrigger, "__ri_delete_children()")
                DbUseArea(TRUE, "DBFVFP", childPath, "children", TRUE, FALSE)

                VAR parentMeta := DbcManager.ActiveDatabase:FindTable("parents")
                VAR parentPath := Path.Combine(Path.GetDirectoryName(Dbc()), parentMeta:Path)
                DbCloseArea("parents")
                parentMeta:Properties:Add(DatabasePropertyType.UpdateTrigger, "__ri_update_parents()")
                parentMeta:Properties:Add(DatabasePropertyType.DeleteTrigger, "__ri_delete_parents()")
                DbUseArea(TRUE, "DBFVFP", parentPath, "parents", TRUE, FALSE)

                // Transaction with CDX, Rushmore SELECT, PK/CHECK/RI errors, and rollback.
                BEGIN TRANSACTION
                    INSERT INTO parents (pid, code, score) VALUES (2, "B", 250)
                    // Uncommitted parent key 2 is visible to RI insert inside the same transaction!
                    INSERT INTO children VALUES (20, 2)
                    // Uncommitted child deletion unblocks RI delete of parent 1 inside the same transaction!
                    DELETE FROM children WHERE cid = 10
                    DELETE FROM parents WHERE pid = 1

                    XunitAssert.True(Seek(2, "parents", "pid"))
                    XunitAssert.True(Seek("B     ", "parents", "ucode"))
                    SELECT pid, label FROM parents WHERE score = 250 AND !Deleted() INTO CURSOR opt_chk
                    VerifyTable(1, "Rushmore/SELECT should see uncommitted CDX keys", TRUE, {{2, "def_lbl"}})

                    // Candidate/PK violation (1884) and CHECK violation (1582) must NOT abort the transaction.
                    ExpectErrorCode(1884u, { =>
                        INSERT INTO parents (pid, code, score) VALUES (2, "C", 50)
                    })
                    ExpectErrorCode(1582u, { =>
                        INSERT INTO parents (pid, code, score) VALUES (3, "C", -5)
                    })
                    XunitAssert.Equal(1, TxnLevel())
                    XunitAssert.Equal(2, (INT)RecCount("parents"))
                ROLLBACK

                // Rolled-back keys vanish from CDX/SELECT, AUTOINC did NOT roll back, and PK/code "B"/2 are reusable!
                XunitAssert.False(Seek(2, "parents", "pid"))
                XunitAssert.False(Seek("B     ", "parents", "ucode"))
                SELECT pid FROM parents ORDER BY pid INTO CURSOR after_rb
                VerifyTable(1, "Rolled-back parent delete and insert should both revert", TRUE, {{1}})
                SELECT cid FROM children ORDER BY cid INTO CURSOR after_rb_c
                VerifyTable(1, "Rolled-back child delete and insert should both revert", TRUE, {{10}})

                // Next AUTOINC after rolled-back row (12) and failed CHECK row (14? exhausted/advanced on insert attempt) must be >= 14.
                INSERT INTO parents (pid, code, score) VALUES (2, "B", 200)
                DbSelectArea("parents")
                XunitAssert.True((INT)FieldGet(3) >= 14)

                // RI restrict still blocks orphan child insert and deleting parent 1 while child 10 exists.
                ExpectErrorCode(1539u, { =>
                    INSERT INTO children VALUES (99, 999)
                })
                DbSelectArea("parents")
                DbGoTo(1)
                XunitAssert.Throws<XSharp.RDD.RddError>({ => DbDelete() })
            }, disableOptimizations)
            RETURN

        INTERNAL STATIC METHOD CreateRiPair(name := "commit_ri" AS STRING) AS STRING
            VAR database := OpenTestDbc(name)
            CREATE TABLE ri_parent (id C(8) PRIMARY KEY)
            INSERT INTO ri_parent VALUES ("one")
            INSERT INTO ri_parent VALUES ("two")
            CREATE TABLE ri_child (id I PRIMARY KEY, parent_id C(5) NULL REFERENCES ri_parent)
            CLOSE TABLES
            VAR child := DbcManager.ActiveDatabase:FindTable("ri_child")
            child:Relations[0]:RIInfo := "RRR"
            child:Properties:Add(DatabasePropertyType.InsertTrigger, "__ri_insert_ri_child()")
            child:Properties:Add(DatabasePropertyType.UpdateTrigger, "__ri_update_ri_child()")
            VAR parent := DbcManager.ActiveDatabase:FindTable("ri_parent")
            parent:Properties:Add(DatabasePropertyType.UpdateTrigger, "__ri_update_ri_parent()")
            parent:Properties:Add(DatabasePropertyType.DeleteTrigger, "__ri_delete_ri_parent()")
            RETURN Path.GetDirectoryName(database)

        PRIVATE STATIC METHOD OpenRiTable(directory AS STRING, name AS STRING) AS VOID
            XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(directory, name + ".dbf"), name, TRUE, FALSE))
            RETURN

        PRIVATE STATIC METHOD StageRiParentChange(editing AS LOGIC) AS VOID
            IF editing
                UPDATE ri_parent SET id = "three" WHERE id = "one"
            ELSE
                DELETE FROM ri_parent WHERE id = "one"
            ENDIF
            RETURN

        PRIVATE STATIC METHOD ExpectRiParentFailure(work AS Action, editing AS LOGIC) AS VOID
            VAR failure := XunitAssert.ThrowsAny<Exception>(work)
            XunitAssert.Contains(IIF(editing, "Update restrict", "Delete restrict"), failure:ToString())
            RETURN

        [Theory, InlineData(FALSE, FALSE, "RRR"), InlineData(TRUE, FALSE, "RRR"), InlineData(FALSE, TRUE, "RRR"), InlineData(TRUE, TRUE, "RRR"), ;
            InlineData(FALSE, FALSE, "CCR"), InlineData(TRUE, FALSE, "CCR"), InlineData(FALSE, TRUE, "CCR"), InlineData(TRUE, TRUE, "CCR")];
        PUBLIC METHOD ConcurrentRiCommitsRejectTheSecondWriter(childFirst AS LOGIC, editing AS LOGIC, policy AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR directory := CreateRiPair()
                DbcManager.ActiveDatabase:FindTable("ri_child"):Relations[0]:RIInfo := policy
                VAR parentWriter := RuntimeState.DataSession
                VAR childWriter := DataSession{"RI child writer"}
                OpenRiTable(directory, "ri_parent")
                OpenRiTable(directory, "ri_child")
                DbSelectArea("ri_parent")
                TRY
                    BEGIN TRANSACTION
                        StageRiParentChange(editing)
                    RuntimeState.SetDataSession(childWriter)
                    OpenRiTable(directory, "ri_child")
                    BEGIN TRANSACTION
                    BEGIN TRANSACTION
                        INSERT INTO ri_child VALUES (1, "one")
                    END TRANSACTION
                    IF childFirst
                        END TRANSACTION
                        RuntimeState.SetDataSession(parentWriter)
                        ExpectRiParentFailure({ =>
                            END TRANSACTION
                        }, editing)
                    ELSE
                        RuntimeState.SetDataSession(parentWriter)
                        END TRANSACTION
                        RuntimeState.SetDataSession(childWriter)
                        ExpectErrorCode(1539u, { =>
                            END TRANSACTION
                        })
                    ENDIF
                    XunitAssert.Equal(0, TxnLevel())
                    RuntimeState.SetDataSession(childWriter)
                    XunitAssert.Equal(IIF(childFirst, 1, 0), (INT)RecCount("ri_child"))
                    // A second insert must be able to acquire both bags after failure.
                    INSERT INTO ri_child VALUES (2, "two")
                    RuntimeState.SetDataSession(parentWriter)
                    XunitAssert.Equal(0, TxnLevel())
                    DbSelectArea("ri_parent")
                    DbGoTo(1)
                    XunitAssert.Equal(!childFirst .AND. !editing, Deleted())
                    XunitAssert.Equal(IIF(!childFirst .AND. editing, "three", "one"), AllTrim((STRING)FieldGet(1)))
                FINALLY
                    RuntimeState.SetDataSession(childWriter)
                    childWriter:CloseAll()
                    RuntimeState.SetDataSession(parentWriter)
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RiHotDeleteRechecksAfterAnotherThreadInsertsChild(transactionalChild AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR directory := CreateRiPair()
                OpenRiTable(directory, "ri_parent")
                DbGoTo(1)
                XunitAssert.True(DbRLock())
                XunitAssert.True(DbDelete())
                VAR childWriter := DataSession{"RI concurrent insert"}
                VAR worker := System.Threading.Tasks.Task.Run({ =>
                    VAR previous := RuntimeState.SetDataSession(childWriter)
                    TRY
                        OpenRiTable(directory, "ri_child")
                        IF transactionalChild
                            BEGIN TRANSACTION
                        ENDIF
                        INSERT INTO ri_child VALUES (1, "one")
                        IF transactionalChild
                            END TRANSACTION
                        ENDIF
                    FINALLY
                        childWriter:CloseAll()
                        RuntimeState.SetDataSession(previous)
                    END TRY
                })
                XunitAssert.True(worker:Wait(10000))
                ExpectRddErrorCode(Subcodes.ERDD_DATATYPE, { => DbCommit() })
                XunitAssert.Contains("Delete restrict", RuntimeState.LastRddError:ToString())
                DbGoTo(1)
                XunitAssert.False(Deleted())
                OpenRiTable(directory, "ri_child")
                XunitAssert.Equal(1, (INT)RecCount("ri_child"))
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD TryPublishRiSession(session AS DataSession, ready AS System.Threading.Barrier, autoOpen AS LOGIC) AS Exception
            VAR previous := RuntimeState.SetDataSession(session)
            VAR previousAutoOpen := RuntimeState.AutoOpen
            RuntimeState.AutoOpen := autoOpen
            LOCAL result := NULL AS Exception
            TRY
                XunitAssert.Equal(1, TxnLevel())
                XunitAssert.True(ready:SignalAndWait(10000))
                TRY
                    END TRANSACTION
                CATCH failure AS Exception
                    result := failure
                END TRY
            FINALLY
                RuntimeState.AutoOpen := previousAutoOpen
                RuntimeState.SetDataSession(previous)
            END TRY
            RETURN result

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RiCommitFindsChildThroughEarlyOpenedIndex(autoOpen AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR previousAutoOpen := RuntimeState.AutoOpen
                VAR directory := CreateRiPair()
                VAR parentWriter := RuntimeState.DataSession
                VAR childWriter := DataSession{"RI early index child"}
                TRY
                    RuntimeState.AutoOpen := autoOpen
                    OpenRiTable(directory, "ri_parent")
                    BEGIN TRANSACTION
                        StageRiParentChange(FALSE)
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(directory, "ri_child.dbf"), "ri_child", TRUE, TRUE))
                    VAR childLookup := (DBFVFP)RuntimeState.DataSession:CurrentWorkarea
                    IF !autoOpen
                        XunitAssert.True(childLookup:OrderListAdd(DbOrderInfo{}{BagName := Path.Combine(directory, "ri_child.cdx")}))
                    ENDIF
                    XunitAssert.True(childLookup:OrderListFocus(DbOrderInfo{}{Order := "parent_id"}))
                    XunitAssert.Equal(0, (INT)RecCount("ri_child"))
                    RuntimeState.SetDataSession(childWriter)
                    RuntimeState.AutoOpen := autoOpen
                    OpenRiTable(directory, "ri_child")
                    BEGIN TRANSACTION
                        INSERT INTO ri_child VALUES (1, "one")
                    END TRANSACTION
                    RuntimeState.SetDataSession(parentWriter)
                    ExpectRiParentFailure({ =>
                        END TRANSACTION
                    }, FALSE)
                    DbSelectArea("ri_parent")
                    DbGoTo(1)
                    XunitAssert.False(Deleted())
                    DbSelectArea("ri_child")
                    XunitAssert.True(Seek("one", "ri_child", "parent_id"))
                    XunitAssert.Equal(1, (INT)RecCount("ri_child"))
                FINALLY
                    RuntimeState.SetDataSession(childWriter)
                    childWriter:CloseAll()
                    RuntimeState.SetDataSession(parentWriter)
                    RuntimeState.AutoOpen := previousAutoOpen
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ConcurrentRiPublishersSerializeOnRelatedIndexes(autoOpen AS LOGIC) AS VOID
            FOR VAR trial := 1 TO IIF(autoOpen, 1, 16)
                RunConcurrentRiPublishersOnce(autoOpen)
            NEXT
            RETURN

        PRIVATE STATIC METHOD RunConcurrentRiPublishersOnce(autoOpen AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR directory := CreateRiPair()
                VAR parentWriter := RuntimeState.DataSession
                VAR childWriter := DataSession{"RI parallel child"}
                OpenRiTable(directory, "ri_parent")
                BEGIN TRANSACTION
                    StageRiParentChange(FALSE)
                TRY
                    RuntimeState.SetDataSession(childWriter)
                    OpenRiTable(directory, "ri_child")
                    BEGIN TRANSACTION
                        INSERT INTO ri_child VALUES (1, "one")
                    RuntimeState.SetDataSession(parentWriter)
                    USING VAR ready := System.Threading.Barrier{2}
                    VAR parent := System.Threading.Tasks.Task.Run<Exception>({ => TryPublishRiSession(parentWriter, ready, autoOpen) })
                    VAR child := System.Threading.Tasks.Task.Run<Exception>({ => TryPublishRiSession(childWriter, ready, autoOpen) })
                    XunitAssert.True(System.Threading.Tasks.Task.WaitAll(<System.Threading.Tasks.Task>{parent, child}, 20000))
                    DbSelectArea("ri_parent")
                    DbGoTo(1)
                    VAR isRemoved := Deleted()
                    RuntimeState.SetDataSession(childWriter)
                    VAR childCount := (INT)RecCount("ri_child")
                    RuntimeState.SetDataSession(parentWriter)
                    XunitAssert.True(parent:Result != NULL .OR. child:Result != NULL, i"Both returned success, parent deleted {isRemoved}, child count {childCount}")
                    IF parent:Result == NULL
                        VAR rejected := XunitAssert.IsAssignableFrom<Error>(child:Result)
                        XunitAssert.Equal(1539u, rejected:SubCode)
                    ELSE
                        XunitAssert.Null(child:Result)
                        XunitAssert.Contains("Delete restrict", parent:Result:ToString())
                    ENDIF
                    XunitAssert.Equal(0, TxnLevel())
                    DbSelectArea("ri_parent")
                    DbGoTo(1)
                    XunitAssert.Equal(parent:Result == NULL, Deleted())
                    RuntimeState.SetDataSession(childWriter)
                    XunitAssert.Equal(0, TxnLevel())
                    XunitAssert.Equal(IIF(parent:Result == NULL, 0, 1), (INT)RecCount("ri_child"))
                FINALLY
                    RuntimeState.SetDataSession(childWriter)
                    childWriter:CloseAll()
                    RuntimeState.SetDataSession(parentWriter)
                END TRY
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RiCommitValidatesSurvivingChangesOnly() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR directory := CreateRiPair()
                VAR writer := RuntimeState.DataSession
                VAR parentWriter := DataSession{"RI ordinary delete"}
                OpenRiTable(directory, "ri_child")
                INSERT INTO ri_child VALUES (1, "two")
                TRY
                    BEGIN TRANSACTION
                        ExpectErrorCode(1539u, { =>
                            INSERT INTO ri_child VALUES (2, NULL)
                        })
                        UPDATE ri_child SET parent_id = "one" WHERE id = 1
                        UPDATE ri_child SET parent_id = "two" WHERE id = 1
                        INSERT INTO ri_child VALUES (3, "one")
                        DELETE FROM ri_child WHERE id = 3
                    RuntimeState.SetDataSession(parentWriter)
                    OpenRiTable(directory, "ri_parent")
                    DELETE FROM ri_parent WHERE id = "one"
                    RuntimeState.SetDataSession(writer)
                    END TRANSACTION
                    DbSelectArea("ri_child")
                    DbGoTo(1)
                    XunitAssert.Equal("two", AllTrim((STRING)FieldGet(2)))
                    XunitAssert.True(Seek(3, "ri_child", "id"))
                    XunitAssert.True(Deleted())
                    ExpectErrorCode(1539u, { =>
                        INSERT INTO ri_child VALUES (4, "one")
                    })
                FINALLY
                    RuntimeState.SetDataSession(parentWriter)
                    parentWriter:CloseAll()
                    RuntimeState.SetDataSession(writer)
                END TRY
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD ReadCdxVersion(path AS STRING) AS INT
            USING VAR stream := File.Open(path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite)
            stream:Position := 8
            USING VAR reader := BinaryReader{stream}
            RETURN System.Net.IPAddress.NetworkToHostOrder(reader:ReadInt32())

        [Fact];
        PUBLIC METHOD RiCommitRecoveryReleasesHiddenDependency() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR directory := CreateRiPair()
                OpenRiTable(directory, "ri_child")
                VAR indexPath := Path.Combine(directory, "ri_child.cdx")
                VAR version := ReadCdxVersion(indexPath)
                VAR session := RuntimeState.DataSession
                VAR openCount := session:OpenAliases:Count
                BEGIN TRANSACTION
                    INSERT INTO ri_child VALUES (1, "two")
                VAR fault := (Action<STRING, STRING>){operation, fileName =>
                    IF operation == "capture" .AND. String.Equals(Path.GetFileName(fileName), "ri_child.cdx", StringComparison.OrdinalIgnoreCase)
                        THROW IOException{"Injected RI publication failure"}
                    ENDIF
                }
                TRY
                    TransactionFault.Install(fault)
                    VAR failure := XunitAssert.Throws<IOException>({ =>
                        END TRANSACTION
                    })
                    XunitAssert.Contains("Injected RI publication failure", failure:Message)
                FINALLY
                    TransactionFault.Install(NULL)
                END TRY
                XunitAssert.Equal(0, TxnLevel())
                XunitAssert.Equal(openCount, session:OpenAliases:Count)
                XunitAssert.Equal(version, ReadCdxVersion(indexPath))
                XunitAssert.Equal(0, (INT)RecCount("ri_child"))
                BEGIN TRANSACTION
                    INSERT INTO ri_child VALUES (1, "two")
                END TRANSACTION
                XunitAssert.True(Seek(1, "ri_child", "id"))
                XunitAssert.Equal(version + 1, ReadCdxVersion(indexPath))
                BEGIN TRANSACTION
                    UPDATE ri_child SET parent_id = "one" WHERE id = 1
                END TRANSACTION
                XunitAssert.Equal(version + 2, ReadCdxVersion(indexPath))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD MultiDataSessionIsolationLocksAndConcurrentCdxCommit() AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("iso_db")
                CREATE TABLE iso_t (id I PRIMARY KEY, val C(12), note M)
                INSERT INTO iso_t VALUES (1, "one", "m1")
                INSERT INTO iso_t VALUES (2, "two", "m2")
                INDEX ON id TAG manualid CUSTOM
                INDEX ON id TAG highkeys FOR id >= 10
                VAR tablePath := Path.Combine(Path.GetDirectoryName(Dbc()), "iso_t.dbf")
                DbCloseArea("iso_t")

                DbUseArea(TRUE, "DBFVFP", tablePath, "iso1", TRUE, FALSE)
                DbUseArea(TRUE, "DBFVFP", tablePath, "iso1_b", TRUE, FALSE)

                VAR ds1 := RuntimeState.DataSession
                VAR ds2 := DataSession{"DS2"}
                VAR previousTries := RuntimeState.LockTries
                RuntimeState.LockTries := 1
                TRY
                    RuntimeState.SetDataSession(ds2)
                    DbUseArea(TRUE, "DBFVFP", tablePath, "iso2", TRUE, FALSE)
                    RuntimeState.SetDataSession(ds1)

                    // 1. DS1 updates rec 1 and appends rec 3 inside transaction.
                    BEGIN TRANSACTION
                        XunitAssert.Equal(1, TxnLevel())
                        UPDATE iso1 SET val = "one_tx", note = "m1_tx" WHERE id = 1
                        INSERT INTO iso1 VALUES (3, "three_tx", "m3_tx")

                        // Same-session alias sees uncommitted DBF, memo, and CDX key.
                        DbSelectArea("iso1_b")
                        XunitAssert.Equal(3, (INT)RecCount("iso1_b"))
                        DbGoTo(1)
                        XunitAssert.Equal("one_tx", AllTrim((STRING)FieldGet(2)))
                        XunitAssert.Equal("m1_tx", (STRING)FieldGet(3))
                        XunitAssert.True(Seek(3, "iso1_b", "id"))

                        // DS2 has independent TXNLEVEL == 0, sees committed DBF/memo/CDX/RECCOUNT,
                        // cannot lock rec 1 or append, CAN update unmodified rec 2.
                        RuntimeState.SetDataSession(ds2)
                        XunitAssert.Equal(0, TxnLevel())
                        XunitAssert.Equal(2, (INT)RecCount("iso2"))
                        DbSelectArea("iso2")
                        DbGoTo(1)
                        XunitAssert.Equal("one", AllTrim((STRING)FieldGet(2)))
                        XunitAssert.Equal("m1", (STRING)FieldGet(3))
                        XunitAssert.False(Seek(3, "iso2", "id"))
                        XunitAssert.False(DbRLock(1))
                        RuntimeState.LastRddError := NULL
                        XunitAssert.False(DbAppend())
                        DbGoTo(2)
                        XunitAssert.True(DbRLock(2))
                        REPLACE val WITH "two_ds2"
                        DbUnlock()

                        RuntimeState.SetDataSession(ds1)
                    ROLLBACK

                    // After ROLLBACK, DS2 can lock rec 1 and append, and sees rec 2's committed DS2 edit.
                    RuntimeState.SetDataSession(ds2)
                    XunitAssert.Equal(2, (INT)RecCount("iso2"))
                    XunitAssert.True(DbRLock(1))
                    DbUnlock()
                    DbGoTo(2)
                    XunitAssert.Equal("two_ds2", AllTrim((STRING)FieldGet(2)))
                    RuntimeState.SetDataSession(ds1)

                    // 2. Concurrent CDX commit-time logical replay (DS1 updates rec 1, DS2 appends rec 3).
                    BEGIN TRANSACTION
                        UPDATE iso1 SET id = 10, val = "ten_ds1" WHERE id = 1
                        RuntimeState.SetDataSession(ds2)
                        INSERT INTO iso2 VALUES (3, "three_ds2", "m3_ds2")
                        RuntimeState.SetDataSession(ds1)
                        XunitAssert.True(Seek(10, "iso1", "id"))
                        XunitAssert.True(Seek(3, "iso1", "id"), "Committed key 3 on writer alias")
                        VAR foundOnAlias := Seek(3, "iso1_b", "id")
                        VAR aliasCount := RecCount("iso1_b")
                        VAR aliasRecord := RecNo("iso1_b")
                        VAR aliasEof := Eof("iso1_b")
                        VAR aliasKey := ("iso1_b")->FieldGet(1)
                        XunitAssert.True(foundOnAlias, i"Committed key 3 on second alias. Count {aliasCount}, recno {aliasRecord}, EOF {aliasEof}, key {aliasKey}, error {RuntimeState.LastRddError}")
                        XunitAssert.True(Seek(10, "iso1_b", "highkeys"))
                        XunitAssert.False(Seek(1, "iso1", "id"))
                        XunitAssert.Equal(1, TxnLevel())
                    END TRANSACTION

                    XunitAssert.True(Seek(10, "iso1", "id"))
                    XunitAssert.False(Seek(1, "iso1", "id"))
                    XunitAssert.True(Seek(3, "iso1", "id"))
                    RuntimeState.SetDataSession(ds2)
                    XunitAssert.True(Seek(10, "iso2", "id"))
                    XunitAssert.False(Seek(1, "iso2", "id"))
                    XunitAssert.True(Seek(3, "iso2", "id"))
                    RuntimeState.SetDataSession(ds1)

                    BEGIN TRANSACTION
                        UPDATE iso1 SET id = 30 WHERE id = 3
                        BEGIN TRANSACTION
                            UPDATE iso1 SET id = 31 WHERE id = 30
                            RuntimeState.SetDataSession(ds2)
                            INSERT INTO iso2 VALUES (4, "four_ds2", "m4_ds2")
                            FOR VAR recordIndex := 1 TO 600
                                INSERT INTO iso2 VALUES (1000 + recordIndex * 100, "split", "memo")
                            NEXT
                            RuntimeState.SetDataSession(ds1)
                            XunitAssert.True(Seek(31, "iso1_b", "id"))
                            XunitAssert.True(Seek(4, "iso1", "id"))
                            XunitAssert.True(Seek(61000, "iso1_b", "highkeys"))
                        ROLLBACK
                        XunitAssert.True(Seek(30, "iso1", "id"))
                        XunitAssert.False(Seek(31, "iso1_b", "id"))
                        XunitAssert.True(Seek(4, "iso1_b", "id"))
                    END TRANSACTION
                    XunitAssert.True(Seek(30, "iso1", "id"))

                    BEGIN TRANSACTION
                        XunitAssert.True(Seek(30, "iso1", "id"))
                        DbSelectArea("iso1")
                        XunitAssert.True((LOGIC)OrdKeyAdd("manualid"))
                        RuntimeState.SetDataSession(ds2)
                        INSERT INTO iso2 VALUES (7, "seven_ds2", "m7_ds2")
                        RuntimeState.SetDataSession(ds1)
                        XunitAssert.True(Seek(30, "iso1", "manualid"))
                        XunitAssert.True(Seek(7, "iso1_b", "id"))
                    END TRANSACTION
                    XunitAssert.True(Seek(30, "iso1_b", "manualid"))

                    BEGIN TRANSACTION
                        UPDATE iso1 SET id = 80 WHERE id = 10
                        UPDATE iso1 SET id = 81 WHERE id = 80
                        RuntimeState.SetDataSession(ds2)
                        INSERT INTO iso2 VALUES (80, "other_writer", "m80")
                        RuntimeState.SetDataSession(ds1)
                        XunitAssert.True(Seek(81, "iso1", "id"))
                        XunitAssert.True(Seek(80, "iso1", "id"))
                    ROLLBACK
                    XunitAssert.True(Seek(10, "iso1", "id"))

                    // 3. Concurrent candidate key conflict detected at PrepareCommit (Error 1884) ends the transaction.
                    BEGIN TRANSACTION
                        UPDATE iso1 SET id = 20 WHERE id = 10
                        RuntimeState.SetDataSession(ds2)
                        INSERT INTO iso2 VALUES (20, "conflict", "mc")
                        RuntimeState.SetDataSession(ds1)
                        ExpectErrorCode(1884u, { => Seek(20, "iso1", "id") })
                        XunitAssert.Equal(1, TxnLevel())
                        ExpectErrorCode(1884u, { =>
                            END TRANSACTION
                        })
                    XunitAssert.Equal(0, TxnLevel())
                    XunitAssert.True(Seek(10, "iso1", "id"))
                    XunitAssert.True(Seek(20, "iso1", "id"))
                FINALLY
                    RuntimeState.LockTries := previousTries
                    RuntimeState.SetDataSession(ds2)
                    ds2:CloseAll()
                    RuntimeState.SetDataSession(ds1)
                END TRY
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD LaterTagFailurePreservesEarlierStagedKeys() AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("rebase_failure")
                CREATE TABLE rebase_failure_rows (id I PRIMARY KEY)
                INSERT INTO rebase_failure_rows VALUES (1)
                INSERT INTO rebase_failure_rows VALUES (2)
                INDEX ON 100 / (9 - id) TAG checked
                BEGIN TRANSACTION
                    UPDATE rebase_failure_rows SET id = 4 WHERE id = 1
                    LOCAL failed := FALSE AS LOGIC
                    TRY
                        UPDATE rebase_failure_rows SET id = 9 WHERE id = 2
                    CATCH AS Error
                        failed := TRUE
                    END TRY
                    XunitAssert.True(failed)
                    XunitAssert.True(Seek(4, "rebase_failure_rows", "id"))
                    XunitAssert.True(Seek(2, "rebase_failure_rows", "id"))
                    XunitAssert.False(Seek(9, "rebase_failure_rows", "id"))
                END TRANSACTION
                XunitAssert.True(Seek(4, "rebase_failure_rows", "id"))
                XunitAssert.True(Seek(2, "rebase_failure_rows", "id"))
                XunitAssert.False(Seek(9, "rebase_failure_rows", "id"))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD OtherSessionCannotReadPartiallyPublishedTable() AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("publication_db")
                CREATE TABLE first_publish (id I PRIMARY KEY, note M)
                CREATE TABLE second_publish (id I)
                INSERT INTO first_publish VALUES (1, "original")
                INSERT INTO second_publish VALUES (1)
                CLOSE TABLES
                VAR firstPath := Path.Combine(SetDefault(), "first_publish.dbf")
                VAR secondPath := Path.Combine(SetDefault(), "second_publish.dbf")
                DbUseArea(TRUE, "DBFVFP", firstPath, "first_publish", TRUE, FALSE)
                DbUseArea(TRUE, "DBFVFP", secondPath, "second_publish", TRUE, FALSE)
                VAR writer := RuntimeState.DataSession
                VAR observer := DataSession{"publication observer"}
                TRY
                    RuntimeState.SetDataSession(observer)
                    DbUseArea(TRUE, "DBFVFP", firstPath, "observer", TRUE, TRUE)
                    DbGoTo(1)
                    XunitAssert.Equal("original", (STRING)FieldGet(2))
                    RuntimeState.SetDataSession(writer)
                    BEGIN TRANSACTION
                        UPDATE first_publish SET id = 2, note = "replacement" WHERE id = 1
                        UPDATE second_publish SET id = 2 WHERE id = 1
                    LOCAL didObserve := FALSE AS LOGIC
                    VAR inspect := (Action<STRING, STRING>){operation, fileName =>
                        IF operation == "capture" .AND. !didObserve .AND. String.Equals(Path.GetFileName(fileName), ;
                            "second_publish.dbf", StringComparison.OrdinalIgnoreCase)
                            VAR worker := System.Threading.Tasks.Task.Run<LOGIC>({ =>
                                VAR previous := RuntimeState.SetDataSession(observer)
                                TRY
                                    VAR rdd := observer:CurrentWorkarea
                                    // Synchronizing an unchanged alias must not read the publishing table.
                                    XunitAssert.True(((IDbTransactableRdd)rdd):FlushPendingTransactionRecord())
                                    VAR value := rdd:GetValue(2)
                                    RETURN value == NULL .AND. RuntimeState.LastRddError != NULL
                                FINALLY
                                    RuntimeState.SetDataSession(previous)
                                END TRY
                            })
                            XunitAssert.True(worker:Wait(5000))
                            didObserve := worker:Result
                        ENDIF
                    }
                    TransactionFault.Install(inspect)
                    END TRANSACTION
                    XunitAssert.True(didObserve)
                    RuntimeState.SetDataSession(observer)
                    XunitAssert.True(Seek(2, "observer", "id"))
                    XunitAssert.Equal("replacement", (STRING)FieldGet(2))
                FINALLY
                    TransactionFault.Install(NULL)
                    RuntimeState.SetDataSession(observer)
                    observer:CloseAll()
                    RuntimeState.SetDataSession(writer)
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD FailedCommitRestoresEarlierTableAndIndex(failRecovery AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("failed_commit_db")
                CREATE TABLE first_table (id I PRIMARY KEY, note M)
                CREATE TABLE second_table (id I)
                INSERT INTO first_table VALUES (1, "original")
                INSERT INTO second_table VALUES (1)
                BEGIN TRANSACTION
                    UPDATE first_table SET id = 2, note = "replacement" WHERE id = 1
                    INSERT INTO first_table VALUES (3, "new")
                    UPDATE second_table SET id = 2 WHERE id = 1
                VAR fault := (Action<STRING, STRING>){operation, fileName =>
                    IF operation == "restore" .AND. failRecovery
                        THROW IOException{"Injected restoration failure"}
                    ENDIF
                    IF operation == "capture" .AND. String.Equals(Path.GetFileName(fileName), "second_table.dbf", StringComparison.OrdinalIgnoreCase)
                        THROW IOException{"Injected second-table publication failure"}
                    ENDIF
                }
                TransactionFault.Install(fault)
                TRY
                    IF failRecovery
                        XunitAssert.Throws<AggregateException>({ =>
                            END TRANSACTION
                        })
                        XunitAssert.Equal(1, TxnLevel())
                        XunitAssert.False(DbCloseArea("first_table"))
                    ELSE
                        XunitAssert.Throws<IOException>({ =>
                            END TRANSACTION
                        })
                    ENDIF
                FINALLY
                    TransactionFault.Install(NULL)
                END TRY
                IF failRecovery
                    ROLLBACK
                ENDIF
                XunitAssert.Equal(0, TxnLevel())
                CLOSE TABLES
                DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "first_table.dbf"), "first_table", FALSE, FALSE)
                XunitAssert.Equal(1, (INT)RecCount())
                XunitAssert.False(Seek(2, "first_table", "id"))
                XunitAssert.False(Seek(3, "first_table", "id"))
                XunitAssert.True(Seek(1, "first_table", "id"))
                XunitAssert.Equal("original", (STRING)FieldGet(2))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD ExclusiveHotCloseCommitsWithoutReopen() AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("hot_close_db")
                CREATE TABLE hot_close (id I, name C(12))
                INSERT INTO hot_close VALUES (1, "original")
                DbSelectArea("hot_close")
                VAR tablePath := (STRING)DbInfo(DBI_FULLPATH)
                DbCloseArea("hot_close")
                DbUseArea(TRUE, "DBFVFP", tablePath, "hot_close", FALSE, FALSE)
                DbGoTo(1)
                BEGIN TRANSACTION
                    FieldPut(2, "committed")
                    XunitAssert.True(DbCloseArea("hot_close"))
                END TRANSACTION
                DbUseArea(TRUE, "DBFVFP", tablePath, "hot_close", FALSE, FALSE)
                DbGoTo(1)
                XunitAssert.Equal("committed", AllTrim((STRING)FieldGet(2)))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD FailedMemoImportPreservesCommittedMemo() AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("memo_failure_db")
                CREATE TABLE memo_failure (id I, note M)
                INSERT INTO memo_failure VALUES (1, "original")
                DbSelectArea("memo_failure")
                DbGoTo(1)
                BEGIN TRANSACTION
                    VAR source := Path.Combine(SetDefault(), "missing_memo_source.txt")
                    XunitAssert.False(RuntimeState.DataSession:CurrentWorkarea:PutValueFile(2, source))
                END TRANSACTION
                VAR tablePath := (STRING)DbInfo(DBI_FULLPATH)
                DbCloseArea("memo_failure")
                DbUseArea(TRUE, "DBFVFP", tablePath, "memo_failure", FALSE, FALSE)
                DbGoTo(1)
                XunitAssert.Equal("original", (STRING)FieldGet(2))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD CloseAndReopenMidTransaction() AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("close_db")
                CREATE TABLE close_t (id I PRIMARY KEY, val C(12), note M)
                INSERT INTO close_t VALUES (1, "orig", "m0")
                VAR tablePath := Path.Combine(Path.GetDirectoryName(Dbc()), "close_t.dbf")

                // Close & reopen then ROLLBACK reverts disk state.
                BEGIN TRANSACTION
                    UPDATE close_t SET val = "dirty", note = "m_dirty" WHERE id = 1
                    INSERT INTO close_t VALUES (2, "dirty2", "m_dirty2")
                    USE IN close_t
                    XunitAssert.False(Used("close_t"))
                    DbUseArea(TRUE, "DBFVFP", tablePath, "close_t", TRUE, FALSE)
                    XunitAssert.Equal(2, (INT)RecCount("close_t"))
                    XunitAssert.True(Seek(2, "close_t", "id"))
                    CLOSE TABLES
                ROLLBACK

                DbUseArea(TRUE, "DBFVFP", tablePath, "close_t", TRUE, FALSE)
                XunitAssert.Equal(1, (INT)RecCount("close_t"))
                XunitAssert.False(Seek(2, "close_t", "id"))
                DbGoTo(1)
                XunitAssert.Equal("orig", AllTrim((STRING)FieldGet(2)))
                XunitAssert.Equal("m0", (STRING)FieldGet(3))

                // Close then END TRANSACTION commits staged state to disk.
                BEGIN TRANSACTION
                    UPDATE close_t SET val = "committed", note = "m_comm" WHERE id = 1
                    INSERT INTO close_t VALUES (2, "comm2", "m_comm2")
                    USE IN close_t
                END TRANSACTION

                DbUseArea(TRUE, "DBFVFP", tablePath, "close_t", TRUE, FALSE)
                XunitAssert.Equal(2, (INT)RecCount("close_t"))
                XunitAssert.True(Seek(2, "close_t", "id"))
                DbGoTo(1)
                XunitAssert.Equal("committed", AllTrim((STRING)FieldGet(2)))
                XunitAssert.Equal("m_comm", (STRING)FieldGet(3))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD DisallowedAndAllowedCommandsInsideTransaction() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR dbcPath := OpenTestDbc("cmd_db")
                CREATE TABLE cmd_t (id I PRIMARY KEY, val C(10))
                INSERT INTO cmd_t VALUES (1, "one")
                CREATE SQL VIEW cmd_v AS SELECT * FROM cmd_t
                CREATE TABLE cmd_free FREE (id I, val C(10))
                INSERT INTO cmd_free VALUES (1, "f1")
                VAR freePath := (STRING)("cmd_free")->DbInfo(DBI_FULLPATH)

                BEGIN TRANSACTION
                    // Disallowed on transactable / DBC targets (1593).
                    DbSelectArea("cmd_t")
                    ExpectRddErrorCode(1593u, { => DbPack() })
                    ExpectRddErrorCode(1593u, { => DbZap() })
                    ExpectRddErrorCode(1593u, { => DbCreateOrder("valtag",, "val") })
                    ExpectRddErrorCode(1593u, { => DbDeleteOrder("id") })

                    ExpectErrorCode(1593u, { =>
                        ALTER TABLE cmd_t ADD COLUMN extra I
                    })
                    ExpectErrorCode(1593u, { =>
                        DROP TABLE cmd_t
                    })
                    ExpectErrorCode(1593u, { =>
                        CREATE TABLE cmd_new (a I)
                    })
                    ExpectErrorCode(1593u, { =>
                        ADD TABLE (freePath)
                    })
                    ExpectErrorCode(1593u, { =>
                        REMOVE TABLE cmd_t
                    })
                    ExpectErrorCode(1593u, { =>
                        RENAME TABLE cmd_t TO cmd_t2
                    })
                    ExpectErrorCode(1593u, { =>
                        CREATE SQL VIEW cmd_v2 AS SELECT * FROM cmd_t
                    })
                    ExpectErrorCode(1593u, { =>
                        DROP VIEW cmd_v
                    })
                    ExpectErrorCode(1593u, { =>
                        CREATE DATABASE extra_db
                    })
                    ExpectErrorCode(1593u, { =>
                        DELETE DATABASE (dbcPath)
                    })

                    // Allowed inside transactions: CREATE CURSOR (even UNIQUE), CREATE TABLE FREE,
                    // and maintenance on non-transactable free tables.
                    CREATE CURSOR cur_in_tx (id I UNIQUE, val C(10))
                    INSERT INTO cur_in_tx VALUES (1, "ok")
                    DbCloseArea("cur_in_tx")

                    CREATE TABLE free_in_tx FREE (a I)
                    DbCloseArea("free_in_tx")

                    DbSelectArea("cmd_free")
                    XunitAssert.True(DbCreateOrder("idtag",, "id"))
                    ALTER TABLE cmd_free ADD COLUMN extra I
                    DbSelectArea("cmd_free")
                    DbDelete()
                    XunitAssert.True(DbPack())
                    XunitAssert.True(DbZap())
                ROLLBACK
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD ReindexStagesAllBagsAndSurvivesNestedRollback() AS VOID
            RunInEmbeddedSqlScope({ =>
                OpenTestDbc("reindex_db")
                CREATE TABLE rebuild_rows (id I PRIMARY KEY, weight I)
                INSERT INTO rebuild_rows VALUES (1, 10)
                INSERT INTO rebuild_rows VALUES (2, 20)
                INDEX ON weight TAG weight OF weights.cdx
                VAR tablePath := Path.Combine(SetDefault(), "rebuild_rows.dbf")
                BEGIN TRANSACTION
                    UPDATE rebuild_rows SET id = 4, weight = 40 WHERE id = 1
                    BEGIN TRANSACTION
                        UPDATE rebuild_rows SET id = 5, weight = 50 WHERE id = 4
                        DbSelectArea("rebuild_rows")
                        XunitAssert.True(OrdListRebuild())
                        XunitAssert.True(Seek(50, "rebuild_rows", "weight"))
                        USE (tablePath) AGAIN IN 0 ALIAS staged NOUPDATE
                        XunitAssert.True(Seek(5, "staged", "id"))
                        XunitAssert.True(Seek(50, "staged", "weight"))
                    ROLLBACK
                    XunitAssert.True(Seek(4, "staged", "id"))
                    XunitAssert.True(Seek(40, "staged", "weight"))
                    XunitAssert.False(Seek(50, "staged", "weight"))
                    DbCloseArea("staged")
                    DbSelectArea("rebuild_rows")
                    XunitAssert.False(Seek(50, "rebuild_rows", "weight"))
                    XunitAssert.True(Seek(40, "rebuild_rows", "weight"))
                    XunitAssert.True(OrdListRebuild())
                    UPDATE rebuild_rows SET weight = 41 WHERE id = 4
                END TRANSACTION
                DbCloseArea("rebuild_rows")
                DbUseArea(TRUE, "DBFVFP", tablePath, "rebuild_rows", FALSE, FALSE)
                XunitAssert.True(Seek(4, "rebuild_rows", "id"))
                XunitAssert.True(OrdListAdd(Path.Combine(SetDefault(), "weights.cdx")))
                XunitAssert.True(Seek(41, "rebuild_rows", "weight"))
                XunitAssert.False(Seek(50, "rebuild_rows", "weight"))
                BEGIN TRANSACTION
                    UPDATE rebuild_rows SET id = 6, weight = 60 WHERE id = 4
                    XunitAssert.True(OrdListRebuild())
                    USE (tablePath) AGAIN IN 0 ALIAS staged NOUPDATE
                    XunitAssert.True(DbCloseArea("rebuild_rows"))
                    XunitAssert.True(Seek(6, "staged", "id"))
                    XunitAssert.True(Seek(60, "staged", "weight"))
                TransactionFault.Install({ operation, fileName =>
                    IF operation == "capture" .AND. String.Equals(Path.GetFileName(fileName), "weights.cdx", StringComparison.OrdinalIgnoreCase)
                        THROW IOException{"Injected nonstructural CDX publication failure"}
                    ENDIF
                })
                TRY
                    XunitAssert.Throws<IOException>({ =>
                        END TRANSACTION
                    })
                FINALLY
                    TransactionFault.Install(NULL)
                END TRY
                XunitAssert.Equal(0, TxnLevel())
                XunitAssert.True(Seek(4, "staged", "id"))
                XunitAssert.True(Seek(41, "staged", "weight"))
                XunitAssert.False(Seek(6, "staged", "id"))
                XunitAssert.False(Seek(60, "staged", "weight"))
                DbCloseArea("staged")
                DbUseArea(TRUE, "DBFVFP", tablePath, "rebuild_rows", FALSE, FALSE)
                XunitAssert.True(OrdListAdd(Path.Combine(SetDefault(), "weights.cdx")))
                XunitAssert.True(Seek(4, "rebuild_rows", "id"))
                XunitAssert.True(Seek(41, "rebuild_rows", "weight"))
                XunitAssert.False(Seek(6, "rebuild_rows", "id"))
                XunitAssert.False(Seek(60, "rebuild_rows", "weight"))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD NonVfpRddIsUnaffectedByTransactions() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR cdxPath := Path.Combine(SetDefault(), "cdx_legacy.dbf")
                XunitAssert.True(DbCreate(cdxPath, {{"ID", "N", 5, 0}, {"NAME", "C", 10, 0}}, "DBFCDX", TRUE, "cdx_legacy"))
                DbAppend()
                FieldPut(1, 1)
                FieldPut(2, "orig")
                DbCommit()
                XunitAssert.False(IsTransactable("cdx_legacy"))

                BEGIN TRANSACTION
                    DbSelectArea("cdx_legacy")
                    DbGoTo(1)
                    FieldPut(2, "changed")
                    DbCommit()
                ROLLBACK

                DbSelectArea("cdx_legacy")
                DbGoTo(1)
                XunitAssert.Equal("changed", AllTrim((STRING)FieldGet(2)))
            }, FALSE)
            RETURN

    END CLASS

END NAMESPACE
