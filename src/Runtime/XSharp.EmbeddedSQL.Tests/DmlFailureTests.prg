USING XSharp.TestSupport
USING System
USING System.Threading
USING XSharp.RDD
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests

    PUBLIC CLASS DmlFailureTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AssignmentModes(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR assign_src (k I, txt C(3))
                INSERT INTO assign_src VALUES (1, "Yes")
                INSERT INTO assign_src VALUES (2, "yes")
                CREATE CURSOR assign_dst (id I, flag L)
                INSERT INTO assign_dst (flag, id) SELECT txt, k FROM assign_src
                LOCAL oneRow := {3, " T"} AS ARRAY
                INSERT INTO assign_dst FROM ARRAY oneRow
                VAR invalid := XunitAssert.ThrowsAny<Error>({ => __SqlInsertValues("assign_dst", {"flag","id"}, {"Yes",4}) })
                XunitAssert.Equal(9u, invalid:SubCode)
                invalid := XunitAssert.ThrowsAny<Error>({ =>
                    UPDATE assign_dst SET flag="Yes" WHERE id=2
                })
                XunitAssert.Equal(9u, invalid:SubCode)
                UPDATE assign_dst SET flag=.T. WHERE id=3
                SELECT id, flag FROM assign_dst ORDER BY id INTO CURSOR assign_check
                VerifyTable(3, "Batch conversion and strict writes", TRUE, {{1,TRUE},{2,FALSE},{3,TRUE}})
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD FoxWriteEntryPoints(disable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE targetrows FREE (id I, qty I)
                INSERT INTO targetrows VALUES (1, 10)
                USE IN targetrows
                CREATE CURSOR callerrows (id I)
                _TALLY := 7
                RuntimeState.Tally := 19
                XunitAssert.True(__SqlInsertValues("targetrows", {"qty", "id"}, {22, 2}))
                XunitAssert.Equal(7, (INT)_TALLY)
                XunitAssert.Equal(19, (INT)RuntimeState.Tally)
                XunitAssert.True(Used("targetrows"))
                XunitAssert.True(__SqlUpdate("UPDATE targetrows SET qty = qty + 1 WHERE id = 2"))
                XunitAssert.Equal(1, (INT)_TALLY)
                XunitAssert.Equal(1, (INT)RuntimeState.Tally)
                _TALLY := 8
                RuntimeState.Tally := 21
                XunitAssert.ThrowsAny<Error>({ => __SqlDelete("DELETE FROM missingrows") })
                XunitAssert.Equal(8, (INT)_TALLY)
                XunitAssert.Equal(21, (INT)RuntimeState.Tally)
                XunitAssert.True(__SqlInsertFromSQL("", "callerrows", {"id"}, "SELECT qty FROM targetrows"))
                XunitAssert.Equal(2, (INT)_TALLY)
                XunitAssert.Equal(2, (INT)RuntimeState.Tally)
                XunitAssert.True(__SqlDelete("DELETE FROM targetrows WHERE qty = 23"))
                XunitAssert.Equal(1, (INT)_TALLY)
                XunitAssert.Equal(1, (INT)RuntimeState.Tally)
                XunitAssert.Equal("CALLERROWS", Alias())
                XunitAssert.Equal(23, (INT)FieldGet(1))
            }, disable)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertFailure(disable AS LOGIC) AS VOID
            FOR VAR duplicate := 1 TO 3
                FOR VAR mode := 0 TO 2
                    FOR VAR variant := 0 TO 1
                        RunInEmbeddedSqlScope({ => CheckInsertFailure(duplicate, mode, variant == 1) }, disable)
                    NEXT
                NEXT
            NEXT
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD UpdateFailure(disable AS LOGIC) AS VOID
            FOR VAR mode := 0 TO 2
                FOR VAR variant := 0 TO 1
                    RunInEmbeddedSqlScope({ => CheckUpdateFailure(mode, variant == 1) }, disable)
                NEXT
            NEXT
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD LockedSecondRow(disable AS LOGIC) AS VOID
            FOR VAR mode := 0 TO 1
                FOR VAR variant := 0 TO 1
                    RunInEmbeddedSqlScope({ => CheckLockedRow(mode == 1, variant == 1) }, disable)
                NEXT
            NEXT
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CascadeFailure(disable AS LOGIC) AS VOID
            FOR VAR mode := 0 TO 2
                FOR VAR variant := 0 TO 1
                    RunInEmbeddedSqlScope({ => CheckCascadeFailure(mode, variant == 1) }, disable)
                NEXT
            NEXT
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ExpressionFailure(disable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR rawrows (id I, qty I NULL, flag I)
                INSERT INTO rawrows VALUES (1, 10, 0)
                INSERT INTO rawrows VALUES (2, .NULL., 0)
                INSERT INTO rawrows VALUES (3, 30, 0)
                VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                    UPDATE rawrows SET flag = 1, id = CAST(qty AS I NOT NULL)
                })
                XunitAssert.Equal(2159u, failure:SubCode)
                XunitAssert.Equal(2, (INT)RecNo())
                XunitAssert.Equal(2, (INT)FieldGet(1))
                XunitAssert.Equal(0, (INT)FieldGet(3))
                GO 1
                XunitAssert.Equal(10, (INT)FieldGet(1))
                XunitAssert.Equal(1, (INT)FieldGet(3))
                GO 3
                XunitAssert.Equal(0, (INT)FieldGet(3))
            }, disable)
            RETURN

        [Theory, InlineData("cursor"), InlineData("table"), InlineData("reader")];
        PUBLIC METHOD ReadOnlyMemoTarget(mode AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR feed (id I, note M)
                INSERT INTO feed VALUES (1, "original")
                IF mode == "cursor"
                    SELECT * FROM feed INTO CURSOR destrows
                ELSE
                    CREATE TABLE writer FREE (id I, note M)
                    INSERT INTO writer SELECT * FROM feed
                    VAR tablePath := DBF()
                    IF mode == "reader"
                        XunitAssert.True(MakeTransactable())
                        USE (tablePath) AGAIN IN 0 ALIAS destrows NOUPDATE
                        DbSelectArea("destrows")
                        XunitAssert.True(IsTransactable())
                    ELSE
                        USE IN writer
                        XunitAssert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "destrows", FALSE, TRUE))
                    ENDIF
                ENDIF
                XunitAssert.True(IsReadOnly())
                VAR memo := (System.IO.FileStream)DbInfo(DBI_MEMOSTREAM)
                VAR length := memo:Length
                BEGIN TRANSACTION
                VAR updateError := XunitAssert.ThrowsAny<Error>({ =>
                    UPDATE destrows SET note = "changed"
                })
                XunitAssert.Equal((DWORD)Gencode.EG_READONLY, updateError:GenCode)
                VAR insertError := XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO destrows SELECT * FROM feed
                })
                XunitAssert.Equal((DWORD)Gencode.EG_READONLY, insertError:GenCode)
                XunitAssert.Equal(length, memo:Length)
                XunitAssert.Equal(1, (INT)RecCount())
                GO TOP
                XunitAssert.Equal("original", (STRING)FieldGet(2))
                XunitAssert.Equal(1, TxnLevel())
                XunitAssert.False(DbTransactionManager.CurrentSession:TryGetParticipant(DBF(), OUT VAR _))
                IF mode == "reader"
                    INSERT INTO writer SELECT * FROM feed
                    XunitAssert.Equal(2, (INT)RecCount())
                ENDIF
                ROLLBACK
                XunitAssert.Equal(1, (INT)RecCount())
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertSelectCleanup(disable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE batches (id I PRIMARY KEY, note M, CHECK id <> 2)
                CREATE CURSOR feed (id I, note M)
                INSERT INTO feed VALUES (1, "one")
                INSERT INTO feed VALUES (2, "two")
                INSERT INTO feed VALUES (3, "three")
                VAR areas := RuntimeState.DataSession:OpenAliases:Count
                FOR VAR attempt := 1 TO 3
                    BEGIN TRANSACTION
                    SELECT feed
                    TRY
                        INSERT INTO batches SELECT * FROM feed ORDER BY id
                        XunitAssert.True(FALSE, "Expected record rule rejection")
                    CATCH ex AS Error
                        XunitAssert.Equal(1583u, ex:SubCode)
                        XunitAssert.Equal(1, (INT)_TALLY)
                    END TRY
                    XunitAssert.Equal("FEED", Alias():ToUpperInvariant())
                    XunitAssert.Equal(areas, RuntimeState.DataSession:OpenAliases:Count)
                    SELECT batches
                    XunitAssert.Equal(1, (INT)RecCount())
                    XunitAssert.Equal("one", (STRING)FieldGet(2))
                    ROLLBACK
                    XunitAssert.Equal(0, (INT)RecCount())
                NEXT
            }, disable)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertSelectRejection(disabled AS LOGIC) AS VOID
            FOREACH VAR code IN <DWORD>{1884u, 1582u, 1583u}
                FOR VAR rejected := 1 TO 2
                    RunInEmbeddedSqlScope({ => CheckInsertRejection(code, rejected) }, disabled)
                NEXT
            NEXT
            RETURN

        PRIVATE STATIC METHOD CheckInsertRejection(code AS DWORD, rejected AS INT) AS VOID
            CREATE CURSOR destrows (id I UNIQUE, qty I CHECK qty <> 27, CHECK qty <> 28)
            INSERT INTO destrows VALUES (6,111)
            INSERT INTO destrows VALUES (9,112)
            INSERT INTO destrows VALUES (4,113)
            XunitAssert.True(MakeTransactable())
            DbGoTo(1)
            VAR dest := RuntimeState.DataSession:CurrentWorkarea
            CREATE CURSOR feed (seq I, id I, qty I)
            VAR badId := IIF(code == 1884u, 9, 8)
            VAR badQty := IIF(code == 1582u, 27, IIF(code == 1583u, 28, 29))
            INSERT INTO feed VALUES (rejected, badId, badQty)
            INSERT INTO feed VALUES (3-rejected, 7, 26)
            VAR areas := RuntimeState.DataSession:OpenAliases:Count
            BEGIN TRANSACTION
            TRY
                INSERT INTO destrows SELECT id, qty FROM feed ORDER BY seq
                XunitAssert.True(FALSE, "Expected INSERT SELECT rejection")
            CATCH ex AS Error
                XunitAssert.Equal(code, ex:SubCode)
            END TRY
            XunitAssert.Equal(rejected - 1, (INT)_TALLY)
            XunitAssert.Equal(rejected - 1, (INT)RuntimeState.Tally)
            XunitAssert.Equal("FEED", Alias())
            XunitAssert.Equal(areas, RuntimeState.DataSession:OpenAliases:Count)
            XunitAssert.Equal(1, TxnLevel())
            XunitAssert.Equal(2 + rejected, (INT)dest:RecCount)
            XunitAssert.Equal(2 + rejected, (INT)dest:RecNo)
            SELECT destrows
            XunitAssert.Equal(IIF(rejected == 1, 4, 7), (INT)FieldGet(1))
            ROLLBACK
            XunitAssert.Equal(3, (INT)RecCount())
            RETURN

        // VFP 9.0.7423 checks target names before running SELECT and counts its result on 2119.
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InvalidInsertSelectColumns(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR destrows (id I, qty I, seq I AUTOINC NEXTVALUE 10 STEP 2)
                INSERT INTO destrows (id,qty) VALUES (6,111)
                INSERT INTO destrows (id,qty) VALUES (9,112)
                XunitAssert.True(MakeTransactable())
                DbGoTo(1)
                VAR dest := RuntimeState.DataSession:CurrentWorkarea
                dest:Found := TRUE
                CREATE CURSOR feed (k I, v I NULL, grp I)
                INSERT INTO feed VALUES (1,.NULL.,101)
                INSERT INTO feed VALUES (2,25,102)
                INSERT INTO feed VALUES (3,50,102)
                DbGoTo(2)
                VAR source := RuntimeState.DataSession:CurrentWorkarea
                source:Found := TRUE
                CREATE CURSOR callerrows (marker I)
                VAR calls := System.Collections.Generic.List<INT>{}
                DifferentialTests.Calls := calls
                BEGIN TRANSACTION
                TRY
                    CheckInvalidInsert({ =>
                        INSERT INTO destrows (bogus) SELECT SqlParityProbe(k) AS n FROM feed
                    }, 12u)
                    CheckInvalidInsert({ =>
                        INSERT INTO destrows (id,bogus) SELECT SqlParityProbe(k) AS n FROM feed
                    }, 12u)
                    XunitAssert.Empty(calls)
                    CheckInvalidInsert({ =>
                        INSERT INTO destrows (bogus) SELECT CAST(v AS I NOT NULL) AS n FROM feed
                    }, 12u)
                    CheckInvalidInsert({ =>
                        INSERT INTO destrows (id,qty) SELECT CAST(v AS I NOT NULL) AS n FROM feed
                    }, 2159u)
                    CheckInvalidInsert({ =>
                        INSERT INTO destrows (id) SELECT SqlParityProbe(k) AS n,grp FROM feed
                    }, 2119u, 3)
                    XunitAssert.NotEmpty(calls)
                    CheckInvalidInsert({ =>
                        INSERT INTO destrows SELECT k FROM feed WHERE k < 0
                    }, 2119u, 0)
                    CheckInvalidInsert({ =>
                        INSERT INTO destrows SELECT k,v,grp,k+1 AS extra FROM feed
                    }, 2119u, 3)
                    CheckInvalidInsert({ =>
                        INSERT INTO destrows (id,qty) SELECT DISTINCT grp FROM feed
                    }, 2119u, 2)
                    CheckInvalidInsert({ =>
                        INSERT INTO destrows (id,qty) SELECT TOP 1 k FROM feed ORDER BY k
                    }, 2119u, 1)
                    CheckInvalidInsert({ =>
                        INSERT INTO destrows (id,qty) SELECT COUNT(*) AS n FROM feed WHERE k < 0
                    }, 2119u, 1)
                    CheckInvalidInsert({ =>
                        INSERT INTO destrows (id,qty) SELECT k FROM feed WHERE k=1 UNION ALL SELECT k FROM feed WHERE k>1
                    }, 2119u, 3)
                    CheckInvalidInsert({ =>
                        INSERT INTO destrows (id) SELECT id,qty FROM destrows
                    }, 2119u, 2)
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY
                XunitAssert.Equal(1, (INT)dest:RecNo)
                XunitAssert.True(dest:Found)
                XunitAssert.Equal(2, (INT)dest:RecCount)
                XunitAssert.Equal(2, (INT)source:RecNo)
                XunitAssert.True(source:Found)
                XunitAssert.Equal(1, TxnLevel())
                LOCAL idColumn := "id" AS STRING
                PRIVATE qtyColumn := "qty"
                INSERT INTO destrows ((idColumn), &qtyColumn) SELECT MAX(k),MAX(v) FROM feed WHERE k=2
                XunitAssert.Equal(1, (INT)_TALLY)
                XunitAssert.Equal(1, (INT)RuntimeState.Tally)
                SELECT destrows
                XunitAssert.Equal(2, (INT)FieldGet(FieldPos(idColumn)))
                XunitAssert.Equal(25, (INT)FieldGet(2))
                XunitAssert.Equal(14, (INT)FieldGet(3))
                ROLLBACK
                XunitAssert.Equal(2, (INT)RecCount())
            }, disabled)
            RETURN

        PRIVATE STATIC METHOD CheckInvalidInsert(statement AS Action, code AS DWORD, count := -1 AS INT) AS VOID
            VAR areas := RuntimeState.DataSession:OpenAliases:Count
            VAR caller := RuntimeState.CurrentWorkarea
            _TALLY := 5
            RuntimeState.Tally := 9
            VAR failure := XunitAssert.ThrowsAny<Error>(statement)
            XunitAssert.Equal(code, failure:SubCode)
            XunitAssert.Equal(IIF(count < 0, 5, count), (INT)_TALLY)
            XunitAssert.Equal(IIF(count < 0, 9, count), (INT)RuntimeState.Tally)
            XunitAssert.Equal(caller, RuntimeState.CurrentWorkarea)
            XunitAssert.Equal(areas, RuntimeState.DataSession:OpenAliases:Count)
            RETURN

        [Fact];
        PUBLIC METHOD InsertSelectClosedTarget() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR closedrows (id I)
                CREATE CURSOR feed (k I)
                INSERT INTO feed VALUES (1)
                VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO closedrows SELECT SqlCloseInsertTarget(k) AS n FROM feed
                })
                XunitAssert.Contains("INSERT target changed", failure:Message)
                XunitAssert.False(Used("closedrows"))
                XunitAssert.Equal("FEED", Alias())
            }, FALSE)
            RETURN

        // VFP 9.0.7423 reserves counters for bad assignments, but not for binding errors.
        [Theory, InlineData(1), InlineData(2), InlineData(3)];
        PUBLIC METHOD SingleInsertValidation(mode AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR destrows (seq I AUTOINC NEXTVALUE 10 STEP 2, qty I, note C(5) DEFAULT "ok")
                INSERT INTO destrows (qty) VALUES (7)
                VAR dest := RuntimeState.DataSession:CurrentWorkarea
                XunitAssert.True(MakeTransactable())
                CREATE CURSOR callerrows (marker I)
                PRIVATE qty
                BEGIN TRANSACTION
                FOR VAR attempt := 1 TO 5
                    DO CASE
                    CASE attempt == 1
                        qty := "42"
                    CASE attempt == 2
                        qty := "abc"
                    CASE attempt == 3
                        qty := TRUE
                    CASE attempt == 4
                        qty := .NULL.
                    OTHERWISE
                        qty := -12.6
                    ENDCASE
                    VAR item := CreateObject("Empty")
                    AddProperty(item, "qty", qty)
                    dest:GoTo(1)
                    dest:Found := TRUE
                    _TALLY := 5
                    RuntimeState.Tally := 9
                    TRY
                        DO CASE
                        CASE mode == 1
                            INSERT INTO destrows (qty) VALUES (m.qty)
                        CASE mode == 2
                            INSERT INTO destrows FROM MEMVAR
                        OTHERWISE
                            INSERT INTO destrows FROM NAME item
                        ENDCASE
                        XunitAssert.Equal(5, attempt)
                    CATCH ex AS Error
                        XunitAssert.True(attempt < 5)
                        XunitAssert.Equal((DWORD)IIF(attempt == 4, 1581u, 9u), ex:SubCode)
                        XunitAssert.Equal(1, (INT)dest:RecCount)
                        XunitAssert.True(dest:EoF)
                        XunitAssert.False(dest:Found)
                    END TRY
                    XunitAssert.Equal(2, (INT)dest:RecNo)
                    XunitAssert.Equal(5, (INT)_TALLY)
                    XunitAssert.Equal(9, (INT)RuntimeState.Tally)
                    XunitAssert.Equal("CALLERROWS", Alias())
                    XunitAssert.Equal(1, TxnLevel())
                NEXT
                SELECT destrows
                XunitAssert.Equal(20, (INT)FieldGet(1))
                XunitAssert.Equal(-12, (INT)FieldGet(2))
                XunitAssert.Equal("ok", AllTrim((STRING)FieldGet(3)))
                ROLLBACK
                XunitAssert.Equal(1, (INT)RecCount())
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD InsertValuesBinding() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR destrows (seq I AUTOINC, qty I)
                INSERT INTO destrows (qty) VALUES (1)
                INSERT INTO destrows (qty) VALUES (2)
                DbGoTo(1)
                VAR dest := RuntimeState.DataSession:CurrentWorkarea
                dest:Found := TRUE
                XunitAssert.Equal(12u, XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO destrows (bogus) VALUES (2,3)
                }):SubCode)
                XunitAssert.Equal(94u, XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO destrows VALUES (1)
                }):SubCode)
                XunitAssert.Equal(1230u, XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO destrows (qty) VALUES (1,2)
                }):SubCode)
                XunitAssert.Equal(1, (INT)RecNo())
                XunitAssert.True(dest:Found)
                INSERT INTO destrows (qty,QTY) VALUES ("bad", 3.9)
                XunitAssert.Equal(3, (INT)FieldGet(1))
                XunitAssert.Equal(3, (INT)FieldGet(2))
                XunitAssert.Equal(9u, XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO destrows (qty,QTY) VALUES (3, "bad")
                }):SubCode)
                XunitAssert.Equal(3, (INT)RecCount())
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD InsertValueTypes() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR destrows (qty N(8,2), flag L, stamp T, born D, label C(4), note M NULL, price Y)
                FOREACH VAR name IN <STRING>{"qty","flag","stamp","born","label","note","price"}
                    VAR bad := IIF(name == "label" .OR. name == "note", (USUAL)123, (USUAL)"12")
                    VAR failure := XunitAssert.ThrowsAny<Error>({ => __SqlInsertValues("destrows", {name}, {bad}) })
                    XunitAssert.Equal(9u, failure:SubCode)
                    XunitAssert.Equal(0, (INT)RecCount())
                    XunitAssert.True(BoF() .AND. EoF())
                NEXT
                VAR dt := DateTime{2025,12,31,14,30,0}
                INSERT INTO destrows VALUES (1.25, TRUE, DATE{dt}, dt, "abcdef", .NULL., 4.5)
                XunitAssert.Equal(dt:Date, (DateTime)FieldGet(3))
                XunitAssert.Equal(DATE{dt}, (DATE)FieldGet(4))
                XunitAssert.Equal("abcd", (STRING)FieldGet(5))
                XunitAssert.True(IsNull(FieldGet(6)))
                XunitAssert.Equal(4.5m, (DECIMAL)(CURRENCY)FieldGet(7))
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BatchLogicalSources(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR feed (txt C(8) NOCPTRANS, vtxt V(8), note M, rawval Q(8), flag L, num I, amt Y, dayval D, stamp T)
                INSERT INTO feed VALUES ("Try", "Yup", "True", "Y", TRUE, 1, 1, Date(), DateTime())
                CREATE CURSOR flags (a L, b L, c L, d L, e L, f L, g L, h L, i L, j L)
                INSERT INTO flags SELECT txt, vtxt, note, rawval, flag, num, amt, dayval, stamp, CAST(note AS C(4)) FROM feed
                LOCAL oneRow := {"T", "YES", ".T.", 1, TRUE, -1, 1.5, Date(), DateTime(), "True"} AS ARRAY
                INSERT INTO flags FROM ARRAY oneRow
                XunitAssert.Equal(2, (INT)RecCount())
                FOR VAR row := 1 TO 2
                    DbGoTo(row)
                    FOR VAR col := 1 TO 10
                        XunitAssert.Equal(col <= 2 .OR. col == 5 .OR. col == 10, (LOGIC)FieldGet(col))
                    NEXT
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData("DBFVFP"), InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX")];
        PUBLIC METHOD BatchLogicalText(driver AS STRING) AS VOID
            RunInEmbeddedSqlScope({ => CheckLogicalText(driver) }, FALSE)
            RETURN

        PRIVATE STATIC METHOD CheckLogicalText(driver AS STRING) AS VOID
            CREATE CURSOR feed (k I, txt C(8) NULL)
            LOCAL samples := {"T","Y","True","Y0","T ","t","yes","y","true"," T",Chr(9)+"Y","","1",".T."} AS ARRAY
            VAR sampleCount := (INT)ALen(samples)
            DIMENSION batch[(DWORD)(sampleCount + 1),1]
            FOR VAR j := 1 TO sampleCount
                batch[j,1] := samples[j]
                INSERT INTO feed VALUES (j, batch[j,1])
            NEXT
            batch[sampleCount+1,1] := .NULL.
            INSERT INTO feed VALUES (99, .NULL.)
            XunitAssert.True(DbCreate("flags.dbf", {{"flag","L",1,0}}, driver, TRUE, "flags"))
            FOR VAR mode := 1 TO 2
                VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                    IF mode == 1
                        INSERT INTO flags SELECT txt FROM feed ORDER BY k
                    ELSE
                        INSERT INTO flags FROM ARRAY batch
                    ENDIF
                })
                XunitAssert.Equal(1581u, failure:SubCode)
                XunitAssert.Equal(sampleCount, (INT)_TALLY)
                XunitAssert.Equal(sampleCount, (INT)RuntimeState.Tally)
                XunitAssert.Equal(mode * sampleCount, (INT)RecCount())
                FOR VAR j := 1 TO sampleCount
                    DbGoTo((mode - 1) * sampleCount + j)
                    XunitAssert.Equal(j <= 5, (LOGIC)FieldGet(1))
                NEXT
            NEXT
            LOCAL nested := {{FALSE},{"Yup"},{".T."},{1}} AS ARRAY
            INSERT INTO flags FROM ARRAY nested
            FOR VAR j := 1 TO 4
                DbGoTo(2 * sampleCount + j)
                XunitAssert.Equal(j == 2, (LOGIC)FieldGet(1))
            NEXT
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertNumericText(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR oldPoint := SetDecimalSep((DWORD)c'.')
                TRY
                    CREATE CURSOR feed (k I, qty N(12,4), price F(10,3), dbl B(4), missing I NULL)
                    INSERT INTO feed VALUES (12345678, 12.3456, -1.265, 0.125, .NULL.)
                    INSERT INTO feed VALUES (-12345678, 9.9999, 0, -0.125, 7)
                    CREATE CURSOR labels (smallval C(3), sci C(6), wide V(7), rounded C(5), carry C(4), ;
                        fraction V(3), tiny C(2), signedval C(5), fullval V(9), opt C(2) NULL, projected C(8))
                    FOR VAR mode := 1 TO 2
                        VAR point := IIF(mode == 1, ".", ",")
                        Set(Set.Point, point)
                        INSERT INTO labels SELECT k,k,k,qty,qty,dbl,dbl,price,qty,missing,CAST(qty AS N(10,2)) FROM feed ORDER BY k DESC
                        XunitAssert.Equal(2, (INT)_TALLY)
                        XunitAssert.Equal(2, (INT)RuntimeState.Tally)
                        DbSelectArea("labels")
                        DbGoTo(mode * 2 - 1)
                        XunitAssert.Equal("***", (STRING)FieldGet(1))
                        XunitAssert.Equal(" 1" + point + "E+7", (STRING)FieldGet(2))
                        XunitAssert.Equal(" 1" + point + "2E+7", (STRING)FieldGet(3))
                        XunitAssert.Equal("12" + point + "35", (STRING)FieldGet(4))
                        XunitAssert.Equal("12" + point + "3", (STRING)FieldGet(5))
                        XunitAssert.Equal(point + "13", (STRING)FieldGet(6))
                        XunitAssert.Equal(point + "1", (STRING)FieldGet(7))
                        XunitAssert.Equal("-1" + point + "27", (STRING)FieldGet(8))
                        XunitAssert.Equal("  12" + point + "3456", (STRING)FieldGet(9))
                        XunitAssert.True(IsNull(FieldGet(10)))
                        XunitAssert.Equal("   12" + point + "35", (STRING)FieldGet(11))
                        DbSkip()
                        XunitAssert.Equal("-1" + point + "2E+7", (STRING)FieldGet(3))
                        XunitAssert.Equal("10" + point + "00", (STRING)FieldGet(4))
                        XunitAssert.Equal("10" + point + "0", (STRING)FieldGet(5))
                        XunitAssert.Equal("-" + point + "1", (STRING)FieldGet(6))
                        XunitAssert.Equal(" 0", (STRING)FieldGet(7))
                        XunitAssert.Equal("0" + point + "000", (STRING)FieldGet(8))
                        XunitAssert.Equal(" 7", (STRING)FieldGet(10))
                    NEXT
                FINALLY
                    SetDecimalSep(oldPoint)
                END TRY
            }, disabled)
            RETURN

        [Theory, InlineData("DBFVFP"), InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX")];
        PUBLIC METHOD InsertNumericTextDrivers(driver AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR feed (k I, qty I NULL)
                INSERT INTO feed VALUES (1, 42)
                INSERT INTO feed VALUES (2, 12345)
                INSERT INTO feed VALUES (3, .NULL.)
                XunitAssert.True(DbCreate("labels.dbf", {{"txt","C",3,0}}, driver, TRUE, "labels"))
                VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO labels SELECT qty FROM feed ORDER BY k
                })
                XunitAssert.Equal(1581u, failure:SubCode)
                XunitAssert.Equal(2, (INT)_TALLY)
                XunitAssert.Equal(2, (INT)RuntimeState.Tally)
                XunitAssert.Equal(2, (INT)RecCount())
                DbGoTop()
                XunitAssert.Equal(" 42", (STRING)FieldGet(1))
                DbSkip()
                XunitAssert.Equal("***", (STRING)FieldGet(1))
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BatchCurrencyText(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR amount := (CURRENCY)12.3456m
                VAR debit := (CURRENCY)-0.0001m
                VAR peak := (CURRENCY)922337203685477.5807m
                CREATE CURSOR feed (amt Y, debitval Y, peakval Y, missing Y NULL)
                DbAppend()
                FieldPut(1, amount)
                FieldPut(2, debit)
                FieldPut(3, peak)
                FieldPut(4, .NULL.)
                CREATE CURSOR labels (txt C(12), narrow V(5), neg C(8), wide V(25), opt V(12) NULL)
                VAR oldPoint := SetDecimalSep((DWORD)c',')
                TRY
                    INSERT INTO labels SELECT amt, amt, debitval, peakval, missing FROM feed
                    LOCAL oneRow := {amount, amount, debit, peak, .NULL.} AS ARRAY
                    INSERT INTO labels FROM ARRAY oneRow
                    DbSelectArea("labels")
                    XunitAssert.Equal(2, (INT)RecCount())
                    FOR VAR row := 1 TO 2
                        DbGoTo(row)
                        XunitAssert.Equal("12.3456     ", (STRING)FieldGet(1))
                        XunitAssert.Equal("12.34", (STRING)FieldGet(2))
                        XunitAssert.Equal("-0.0001 ", (STRING)FieldGet(3))
                        XunitAssert.Equal("922337203685477.5807", (STRING)FieldGet(4))
                        XunitAssert.True(IsNull(FieldGet(5)))
                    NEXT
                FINALLY
                    SetDecimalSep(oldPoint)
                END TRY
            }, disabled)
            RETURN

        [Fact];
        PUBLIC METHOD InsertArrayNumericText() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR labels (txt C(6), narrow C(3), fraction V(5), wide V(12), opt C(6) NULL)
                LOCAL rows := {{42, 12345, 12.349, -12.5, .NULL.}, ;
                               {0, -1234, -1.239, 0.125, 7}} AS ARRAY
                VAR oldPoint := SetDecimalSep((DWORD)c',')
                TRY
                    INSERT INTO labels FROM ARRAY rows
                    XunitAssert.Equal(2, (INT)_TALLY)
                    XunitAssert.Equal(2, (INT)RuntimeState.Tally)
                    DbGoTop()
                    XunitAssert.Equal("42    ", (STRING)FieldGet(1))
                    XunitAssert.Equal("123", (STRING)FieldGet(2))
                    XunitAssert.Equal("12.34", (STRING)FieldGet(3))
                    XunitAssert.Equal("-12.5", (STRING)FieldGet(4))
                    XunitAssert.True(IsNull(FieldGet(5)))
                    DbSkip()
                    XunitAssert.Equal("0     ", (STRING)FieldGet(1))
                    XunitAssert.Equal("-12", (STRING)FieldGet(2))
                    XunitAssert.Equal("-1.23", (STRING)FieldGet(3))
                    XunitAssert.Equal("0.125", (STRING)FieldGet(4))
                    XunitAssert.Equal("7     ", (STRING)FieldGet(5))
                FINALLY
                    SetDecimalSep(oldPoint)
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BatchDateText(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ => CheckDateText() }, disabled)
            RETURN

        PRIVATE STATIC METHOD CheckDateText() AS VOID
            VAR oldFormat := SetDateFormat("DD/MM/YYYY")
            VAR oldEpoch := SetEpoch(1950)
            VAR oldCulture := Thread.CurrentThread:CurrentCulture
            TRY
                Thread.CurrentThread:CurrentCulture := System.Globalization.CultureInfo{"en-US"}
                CREATE CURSOR feed (txt C(32))
                INSERT INTO feed VALUES ("")
                CREATE CURSOR dates (dayval D, stamp T)
                VAR leap := DateTime{2024,2,29}
                VAR blank := DateTime.MinValue
                CheckDateInput("02/03/2024", DateTime{2024,3,2}, DateTime{2024,3,2})
                CheckDateInput(" 29.2.24 ", leap, leap)
                CheckDateInput("29-2-2024 1:02:03 pm", blank, DateTime{2024,2,29,13,2,3})
                CheckDateInput("02/29/2024", blank, blank)
                CheckDateInput("29/02/2023", blank, blank)
                CheckDateInput("31/04/2024", blank, blank)
                CheckDateInput("29/02/24 24:00", blank, blank)
                CheckDateInput("29/02/24 23:59:60", blank, blank)
                CheckDateInput("13:44:55", blank, DateTime{1899,12,30,13,44,55})
                CheckDateInput("12:30 AM", blank, DateTime{1899,12,30,0,30,0})
                CheckDateInput("12:30 PM", blank, DateTime{1899,12,30,12,30,0})
                CheckDateInput("", blank, blank)
                CheckDateInput("Feb 29 2024", blank, blank)
                CheckDateFormats(FALSE)
                CheckDateInput("1/2/49", DateTime{2049,2,1}, DateTime{2049,2,1})
                CheckDateInput("1/2/50", DateTime{1950,2,1}, DateTime{1950,2,1})
                SetEpoch(1910)
                SetDateFormat("MM/DD/YY")
                CheckDateFormats(FALSE)
                CheckDateInput("02/03/2024", DateTime{2024,2,3}, DateTime{2024,2,3})
                CheckDateInput("1/2/24", DateTime{1924,1,2}, DateTime{1924,1,2})
                CheckDateInput("2/3/", DateTime{DateTime.Today:Year,2,3}, DateTime{DateTime.Today:Year,2,3})
                SetDateFormat("YYYY.MM.DD")
                CheckDateFormats(TRUE)
                CheckDateInput("2024/2/29", leap, leap)
                CheckDateInput("09.2.3", DateTime{2009,2,3}, DateTime{2009,2,3})
                CheckDateInput("2024-02-29 12:34", blank, DateTime{2024,2,29,12,34,0})
                CheckDateInput("02/03/2024", blank, blank)
            FINALLY
                Thread.CurrentThread:CurrentCulture := oldCulture
                SetDateFormat(oldFormat)
                SetEpoch(oldEpoch)
            END TRY
            RETURN

        PRIVATE STATIC METHOD CheckDateFormats(yearFirst AS LOGIC) AS VOID
            VAR blank := DateTime.MinValue
            VAR leap := DateTime{2024,2,29}
            VAR dayValue := IIF(yearFirst, leap, blank)
            VAR stamp := IIF(yearFirst, DateTime{2024,2,29,12,34,56}, blank)
            CheckDateInput("^2024/2/29", leap, leap)
            CheckDateInput("^2024-02-29", leap, leap)
            CheckDateInput("2024-02-29", dayValue, dayValue)
            CheckDateInput("2024.02.29", dayValue, dayValue)
            CheckDateInput("2024-02-29T12:34:56", blank, stamp)
            CheckDateInput("2024-02-29 12:34:56", blank, stamp)
            CheckDateInput("{^2024-02-29}", blank, blank)
            CheckDateInput("{^2024-02-29 12:34:56}", blank, blank)
            CheckDateInput("20240229", blank, blank)
            CheckDateInput("202402291234", blank, blank)
            CheckDateInput("20240229123456", blank, blank)
            CheckDateInput("20240229T123456", blank, blank)
            CheckDateInput("20240229123456123", blank, blank)
            CheckDateInput("20240229T123456123", blank, blank)
            RETURN

        PRIVATE STATIC METHOD CheckDateInput(inputText AS STRING, expectedDay AS DateTime, expectedStamp AS DateTime) AS VOID
            SELECT feed
            FieldPut(1, inputText)
            SELECT dates
            INSERT INTO dates SELECT txt,txt FROM feed
            LOCAL oneRow := {inputText,inputText} AS ARRAY
            INSERT INTO dates FROM ARRAY oneRow
            FOR VAR j := 1 TO 2
                DbGoTo((INT)RecCount() - 2 + j)
                XunitAssert.Equal(DATE{expectedDay}, (DATE)FieldGet(1))
                XunitAssert.Equal(expectedStamp, (DateTime)FieldGet(2))
            NEXT
            RETURN

        [Fact];
        PUBLIC METHOD BatchDateSources() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR dt := DateTime{2024,2,29,12,34,56}
                CREATE CURSOR feed (dval D, tval T, txt V(10), rawtxt C(10) NOCPTRANS, note M, binval Q(10), num I, flag L)
                INSERT INTO feed VALUES (DATE{dt}, dt, "^2024/2/29", "^2024/2/29", "^2024/2/29", "^2024/2/29", 20240229, TRUE)
                CREATE CURSOR dates (stamp T, dayval D, vday D, rawday D, mday D, binday D, numtime T, flagtime T, castday D)
                INSERT INTO dates SELECT dval,tval,txt,rawtxt,note,binval,num,flag,CAST(note AS C(10)) FROM feed
                LOCAL nested := {{DATE{dt},dt,"^2024/2/29","^2024/2/29","",FALSE,20240229,TRUE,"^2024/2/29"}} AS ARRAY
                INSERT INTO dates FROM ARRAY nested
                FOR VAR j := 1 TO 2
                    DbGoTo(j)
                    XunitAssert.Equal(dt:Date, (DateTime)FieldGet(1))
                    FOR VAR col := 2 TO 4
                        XunitAssert.Equal(DATE{dt}, (DATE)FieldGet(col))
                    NEXT
                    XunitAssert.True(Empty(FieldGet(5)))
                    XunitAssert.True(Empty(FieldGet(6)))
                    XunitAssert.Equal(DateTime.MinValue, (DateTime)FieldGet(7))
                    XunitAssert.Equal(DateTime.MinValue, (DateTime)FieldGet(8))
                    XunitAssert.Equal(DATE{dt}, (DATE)FieldGet(9))
                NEXT
            }, FALSE)
            RETURN

        [Theory, InlineData("DBFVFP"), InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX")];
        PUBLIC METHOD BatchDateNull(driver AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR feed (k I, txt C(10) NULL)
                INSERT INTO feed VALUES (1, "^2024/2/29")
                INSERT INTO feed VALUES (2, .NULL.)
                DIMENSION batch[2,1]
                batch[1,1] := "^2024/2/29"
                batch[2,1] := .NULL.
                XunitAssert.True(DbCreate("dates.dbf", {{"dayval","D",8,0}}, driver, TRUE, "dates"))
                FOR VAR mode := 1 TO 2
                    VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                        IF mode == 1
                            INSERT INTO dates SELECT txt FROM feed ORDER BY k
                        ELSE
                            INSERT INTO dates FROM ARRAY batch
                        ENDIF
                    })
                    XunitAssert.Equal(1581u, failure:SubCode)
                    XunitAssert.Equal(1, (INT)_TALLY)
                    XunitAssert.Equal(1, (INT)RuntimeState.Tally)
                    XunitAssert.Equal(mode, (INT)RecCount())
                    XunitAssert.Equal(mode == 2, EoF())
                    DbGoTo(mode)
                    XunitAssert.Equal(SToD("20240229"), (DATE)FieldGet(1))
                NEXT
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BatchDateDefaults(fromArray AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR feed (k I, txt C(10) NULL)
                INSERT INTO feed VALUES (1, .NULL.)
                INSERT INTO feed VALUES (2, "invalid")
                CREATE CURSOR dates (dayval D NULL DEFAULT {^2020-01-02}, stamp T NULL, fallback D DEFAULT {^2020-01-02})
                IF fromArray
                    LOCAL rows := {{.NULL.,.NULL.},{"invalid","invalid"}} AS ARRAY
                    INSERT INTO dates FROM ARRAY rows
                ELSE
                    INSERT INTO dates (dayval,stamp) SELECT txt,txt FROM feed ORDER BY k
                ENDIF
                XunitAssert.Equal(2, (INT)_TALLY)
                DbGoTop()
                XunitAssert.True(IsNull(FieldGet(1)))
                XunitAssert.True(IsNull(FieldGet(2)))
                XunitAssert.Equal(SToD("20200102"), (DATE)FieldGet(3))
                DbSkip()
                XunitAssert.False(IsNull(FieldGet(1)))
                XunitAssert.True(Empty(FieldGet(1)))
                XunitAssert.Equal(SToD("20200102"), (DATE)FieldGet(3))
                // Check the typed empty values independently of nullable DateTime storage.
                CREATE CURSOR requiredrows (dayval D, stamp T)
                LOCAL emptyRow := {DateTime.MinValue, SToD("")} AS ARRAY
                INSERT INTO requiredrows FROM ARRAY emptyRow
                XunitAssert.True(Empty(FieldGet(1)))
                XunitAssert.Equal(DateTime.MinValue, (DateTime)FieldGet(2))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD EmptyArrayBatch() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR destrows (id I, qty I DEFAULT 42, seq I AUTOINC NEXTVALUE 10 STEP 2)
                INSERT INTO destrows (id) VALUES (10)
                INSERT INTO destrows (id) VALUES (20)
                DbGoTop()
                VAR dest := RuntimeState.DataSession:CurrentWorkarea
                dest:Found := TRUE
                CREATE CURSOR callerrows (marker I)
                LOCAL emptyRows := __Array{0u, TRUE} AS ARRAY
                _TALLY := 5
                RuntimeState.Tally := 9
                INSERT INTO destrows FROM ARRAY emptyRows
                XunitAssert.Equal(0, (INT)_TALLY)
                XunitAssert.Equal(0, (INT)RuntimeState.Tally)
                RuntimeState.Tally := 9
                XunitAssert.ThrowsAny<Error>({ => __SqlInsertFromArrayCommon("destrows", NULL_ARRAY) })
                XunitAssert.ThrowsAny<Error>({ => __SqlInsertFromArrayCommon("missingrows", emptyRows) })
                XunitAssert.Equal(9, (INT)RuntimeState.Tally)
                XunitAssert.True(__SqlInsertFromArrayCommon("destrows", emptyRows))
                XunitAssert.Equal(0, (INT)RuntimeState.Tally)
                XunitAssert.Equal("CALLERROWS", Alias())
                XunitAssert.Equal(2, (INT)dest:RecCount)
                XunitAssert.Equal(1, (INT)dest:RecNo)
                XunitAssert.True(dest:Found)

                DIMENSION batch[1,2]
                batch[1,1] := 30
                batch[1,2] := 40
                INSERT INTO destrows FROM ARRAY batch
                XunitAssert.Equal(1, (INT)_TALLY)
                SELECT destrows
                XunitAssert.Equal(30, (INT)FieldGet(1))
                XunitAssert.Equal(40, (INT)FieldGet(2))
                XunitAssert.Equal(14, (INT)FieldGet(3))
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD EmptyNestedRow(first AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR destrows (id I, qty I DEFAULT 42, seq I AUTOINC NEXTVALUE 10 STEP 2)
                CREATE CURSOR callerrows (marker I)
                LOCAL batch := {{1,9},{2},{3},{4}} AS ARRAY
                batch[IIF(first, 1, 3)] := __Array{0u, TRUE}
                _TALLY := 5
                RuntimeState.Tally := 9
                XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO destrows FROM ARRAY batch
                })
                XunitAssert.Equal(IIF(first, 5, 2), (INT)_TALLY)
                XunitAssert.Equal(IIF(first, 9, 2), (INT)RuntimeState.Tally)
                XunitAssert.Equal("CALLERROWS", Alias())
                SELECT destrows
                XunitAssert.Equal(IIF(first, 0, 2), (INT)RecCount())
                IF !first
                    DbGoTop()
                    XunitAssert.Equal(1, (INT)FieldGet(1))
                    XunitAssert.Equal(9, (INT)FieldGet(2))
                    DbSkip()
                    XunitAssert.Equal(2, (INT)FieldGet(1))
                    XunitAssert.Equal(42, (INT)FieldGet(2))
                ENDIF
                LOCAL oneRow := {5} AS ARRAY
                INSERT INTO destrows FROM ARRAY oneRow
                XunitAssert.Equal(1, (INT)_TALLY)
                XunitAssert.Equal(IIF(first, 10, 14), (INT)FieldGet(3))
            }, FALSE)
            RETURN

        // VFP 9.0.7423 counts successful rows for error 1581 in both forms.
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BatchInsertNull(disabled AS LOGIC) AS VOID
            FOR VAR rejected := 1 TO 3
                FOR VAR mode := 1 TO 3
                    RunInEmbeddedSqlScope({ => CheckBatchNull(rejected, mode) }, disabled)
                NEXT
            NEXT
            RETURN

        PRIVATE STATIC METHOD CheckBatchNull(rejected AS INT, mode AS INT) AS VOID
            CREATE CURSOR destrows (id I, qty I DEFAULT 42, seq I AUTOINC NEXTVALUE 10 STEP 2)
            INSERT INTO destrows (id) VALUES (10)
            INSERT INTO destrows (id) VALUES (20)
            XunitAssert.True(MakeTransactable())
            DbGoTo(1)
            VAR dest := RuntimeState.DataSession:CurrentWorkarea
            dest:Found := TRUE
            CREATE CURSOR feed (k I, v I NULL)
            DIMENSION batch[3,2]
            LOCAL nested := {{1,10},{2,20},{3,30}} AS ARRAY
            FOR VAR j := 1 TO 3
                batch[j,1] := j
                batch[j,2] := IIF(j == rejected, (USUAL).NULL., (USUAL)(j * 10))
                INSERT INTO feed VALUES (j, batch[j,2])
            NEXT
            nested[rejected] := {rejected, .NULL.}
            DbGoTo(2)
            VAR source := RuntimeState.DataSession:CurrentWorkarea
            source:Found := TRUE
            CREATE CURSOR callerrows (marker I)
            VAR areas := RuntimeState.DataSession:OpenAliases:Count
            BEGIN TRANSACTION
            _TALLY := 5
            RuntimeState.Tally := 9
            VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                DO CASE
                CASE mode == 1
                    INSERT INTO destrows (id,qty) SELECT k,v FROM feed ORDER BY k
                CASE mode == 2
                    INSERT INTO destrows FROM ARRAY batch
                OTHERWISE
                    INSERT INTO destrows FROM ARRAY nested
                ENDCASE
            })
            VAR completed := rejected - 1
            VAR fromArray := mode != 1
            XunitAssert.Equal(1581u, failure:SubCode)
            XunitAssert.Equal(completed, (INT)_TALLY)
            XunitAssert.Equal(completed, (INT)RuntimeState.Tally)
            XunitAssert.Equal(2 + completed, (INT)dest:RecCount)
            XunitAssert.Equal(2 + completed + IIF(fromArray, 1, 0), (INT)dest:RecNo)
            XunitAssert.Equal(fromArray, dest:EoF)
            XunitAssert.Equal(!fromArray, dest:Found)
            XunitAssert.Equal(2, (INT)source:RecNo)
            XunitAssert.True(source:Found)
            XunitAssert.Equal("CALLERROWS", Alias())
            XunitAssert.Equal(areas, RuntimeState.DataSession:OpenAliases:Count)
            XunitAssert.Equal(1, TxnLevel())
            SELECT destrows
            FOR VAR j := 1 TO completed
                DbGoTo(2 + j)
                XunitAssert.Equal(j * 10, (INT)FieldGet(2))
            NEXT
            INSERT INTO destrows (id) VALUES (30)
            XunitAssert.Equal(42, (INT)FieldGet(2))
            XunitAssert.Equal(14 + 2 * IIF(fromArray, rejected, completed), (INT)FieldGet(3))
            ROLLBACK
            XunitAssert.Equal(2, (INT)RecCount())
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BatchInsertDefaults(fromArray AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR feed (val N(8,2), txt C(5) NULL, flag L NULL, note M NULL)
                INSERT INTO feed VALUES (12.6, .NULL., .NULL., .NULL.)
                INSERT INTO feed VALUES (-12.6, .NULL., .NULL., .NULL.)
                CREATE CURSOR destrows (id I, txt C(5) NULL DEFAULT "x", flag L NULL DEFAULT TRUE, ;
                    note M NULL DEFAULT "memo", qty I DEFAULT 42)
                IF fromArray
                    LOCAL batch := {{12.6,.NULL.,.NULL.,.NULL.},{-12.6,.NULL.,.NULL.,.NULL.}} AS ARRAY
                    INSERT INTO destrows FROM ARRAY batch
                ELSE
                    INSERT INTO destrows (id,txt,flag,note) SELECT * FROM feed ORDER BY val DESC
                ENDIF
                XunitAssert.Equal(2, (INT)_TALLY)
                FOR VAR j := 1 TO 2
                    DbGoTo(j)
                    XunitAssert.Equal((INT)IIF(j == 1, 13, -13), (INT)FieldGet(1))
                    FOR VAR col := 2 TO 4
                        XunitAssert.True(IsNull(FieldGet(col)))
                    NEXT
                    XunitAssert.Equal(42, (INT)FieldGet(5))
                NEXT
                CREATE CURSOR requiredrows (id I, txt C(5) DEFAULT "x")
                VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                    IF fromArray
                        LOCAL oneRow := {1, .NULL.} AS ARRAY
                        INSERT INTO requiredrows FROM ARRAY oneRow
                    ELSE
                        INSERT INTO requiredrows SELECT val,txt FROM feed
                    ENDIF
                })
                XunitAssert.Equal(1581u, failure:SubCode)
                XunitAssert.Equal(0, (INT)_TALLY)
                XunitAssert.Equal(0, (INT)RecCount())
                XunitAssert.True(BoF() .AND. EoF())
            }, FALSE)
            RETURN

        [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX")];
        PUBLIC METHOD LegacyInsertValidation(driver AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                XunitAssert.True(DbCreate("legacy.dbf", {{"id","N",8,0},{"label","C",8,0}}, driver, TRUE, "legacy"))
                XunitAssert.Equal(9u, XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO legacy VALUES (1, 123)
                }):SubCode)
                XunitAssert.Equal(0, (INT)RecCount())
                LOCAL oneRow := {1, .NULL.} AS ARRAY
                XunitAssert.Equal(1581u, XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO legacy FROM ARRAY oneRow
                }):SubCode)
                XunitAssert.Equal(0, (INT)RecCount())
                CREATE CURSOR feed (k I, txt C(8) NULL)
                INSERT INTO feed VALUES (1, .NULL.)
                XunitAssert.Equal(1581u, XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO legacy SELECT * FROM feed
                }):SubCode)
                SELECT legacy
                XunitAssert.Equal(0, (INT)RecCount())
                INSERT INTO legacy VALUES (1, "valid")
                XunitAssert.Equal(1, (INT)RecCount())
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD SingleInsertFailure() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR dest (id I UNIQUE, qty I)
                INSERT INTO dest VALUES (1, 10)
                PRIVATE id := 1
                PRIVATE qty := 20
                LOCAL item := CreateObject("Empty") AS OBJECT
                AddProperty(item, "id", 1)
                AddProperty(item, "qty", 20)
                CREATE CURSOR callerrows (marker I)
                INSERT INTO callerrows VALUES (42)
                FOR VAR mode := 1 TO 3
                    SELECT callerrows
                    RuntimeState.Tally := 11
                    _TALLY := 7
                    TRY
                        DO CASE
                        CASE mode == 1
                            INSERT INTO dest VALUES (1, 20)
                        CASE mode == 2
                            INSERT INTO dest FROM MEMVAR
                        OTHERWISE
                            INSERT INTO dest FROM NAME item
                        ENDCASE
                        XunitAssert.True(FALSE, "Expected candidate rejection")
                    CATCH ex AS Error
                        XunitAssert.Equal(1884u, ex:SubCode)
                        XunitAssert.Equal(7, (INT)_TALLY)
                    END TRY
                    XunitAssert.Equal("CALLERROWS", Alias())
                    XunitAssert.Equal(11, (INT)RuntimeState.Tally)
                    SELECT dest
                    XunitAssert.Equal(1, (INT)RecCount())
                    XunitAssert.True(Eof())
                    GO 1
                NEXT
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD FailedDeleteIsNotRetried(disable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE batches (id I PRIMARY KEY)
                INSERT INTO batches VALUES (1)
                INSERT INTO batches VALUES (2)
                INSERT INTO batches VALUES (3)
                BEGIN TRANSACTION
                USING VAR fault := TransactionFault{"stage.record", "", 1, 1}
                XunitAssert.ThrowsAny<Exception>({ =>
                    DELETE FROM batches WHERE id >= 1
                })
                XunitAssert.Equal(2, (INT)RecNo())
                END TRANSACTION
                GO 1
                XunitAssert.True(Deleted())
                GO 2
                XunitAssert.False(Deleted())
                GO 3
                XunitAssert.False(Deleted())
            }, disable)
            RETURN

        [Theory, InlineData("stage.record"), InlineData("stage.memo"), InlineData("stage.key")];
        PUBLIC METHOD StagingFailure(operation AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE batches (id I PRIMARY KEY, note M)
                INSERT INTO batches VALUES (1, "one")
                INSERT INTO batches VALUES (2, "two")
                INSERT INTO batches VALUES (3, "three")
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                BEGIN TRANSACTION
                USING VAR fault := TransactionFault{operation, "", 1, 1}
                XunitAssert.ThrowsAny<Exception>({ =>
                    UPDATE batches SET id = id + 10, note = "replacement"
                })
                XunitAssert.Equal(1, TxnLevel())
                XunitAssert.Equal(2, (INT)RecNo())
                END TRANSACTION
                USE IN batches
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "batches", FALSE, FALSE))
                XunitAssert.True(Seek(11, "batches", "id"))
                XunitAssert.Equal("replacement", (STRING)FieldGet(2))
                XunitAssert.False(Seek(1, "batches", "id"))
                XunitAssert.False(Seek(12, "batches", "id"))
                XunitAssert.True(Seek(2, "batches", "id"))
                XunitAssert.Equal("two", (STRING)FieldGet(2))
                XunitAssert.True(Seek(3, "batches", "id"))
                XunitAssert.Equal("three", (STRING)FieldGet(2))
                UPDATE batches SET id = 12 WHERE id = 2
                XunitAssert.True(Seek(12, "batches", "id"))
            }, FALSE)
            RETURN

        [Theory, InlineData("record"), InlineData("cdx.pages"), InlineData("memo.flush"), InlineData("dbf.flush")];
        PUBLIC METHOD PublicationFailure(operation AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE batches (id I PRIMARY KEY, note M)
                INSERT INTO batches VALUES (1, "one")
                INSERT INTO batches VALUES (2, "two")
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                BEGIN TRANSACTION
                UPDATE batches SET id = id + 10, note = "replacement"
                USING VAR fault := TransactionFault{operation, "", 1, IIF(operation == "record", 1, 0)}
                XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.EndTransaction() })
                XunitAssert.Equal(0, TxnLevel())
                USE IN batches
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "batches", FALSE, FALSE))
                FOR VAR row := 1 TO 2
                    XunitAssert.True(Seek(row, "batches", "id"))
                    XunitAssert.Equal(IIF(row == 1, "one", "two"), (STRING)FieldGet(2))
                    XunitAssert.False(Seek(row + 10, "batches", "id"))
                NEXT
                UPDATE batches SET note = "retry"
                XunitAssert.Equal(2, (INT)_TALLY)
            }, FALSE)
            RETURN

        PRIVATE STATIC INITONLY InitialPredicates := <STRING>{"id=1 OR id=.T.", "id=1 OR CAST(qty AS I NOT NULL)=0", ;
            "id=1 OR CAST(id AS D)={^2020-01-01}", "id=1 OR id LIKE 'x'"} AS STRING[]
        PRIVATE STATIC INITONLY InitialCodes := <DWORD>{107u,2159u,1532u,11u} AS DWORD[]

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InitialPredicateErrors(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR df_rows (id I, qty I NULL, hit I)
                XunitAssert.Equal(107u, XunitAssert.ThrowsAny<Error>({ => __SqlDelete("DELETE FROM df_rows WHERE id=.T.") }):SubCode)
                INSERT INTO df_rows VALUES (1,2,0)
                INSERT INTO df_rows VALUES (2,.NULL.,0)
                INSERT INTO df_rows VALUES (3,4,0)
                FOR VAR pass := 1 TO 2
                    DbSelectArea("df_rows")
                    IF pass == 2
                        INDEX ON id TAG byid
                    ENDIF
                    FOR VAR n := 1 TO InitialPredicates:Length
                        DbGoTo(2)
                        _TALLY := 77
                        VAR failure := XunitAssert.ThrowsAny<Error>({ => __SqlUpdate("UPDATE df_rows SET hit=9 WHERE " + InitialPredicates[n]) })
                        XunitAssert.Equal(InitialCodes[n], failure:SubCode)
                        XunitAssert.Equal(77, (INT)_TALLY)
                        DbGoTo(2)
                        failure := XunitAssert.ThrowsAny<Error>({ => __SqlDelete("DELETE FROM df_rows WHERE " + InitialPredicates[n]) })
                        XunitAssert.Equal(InitialCodes[n], failure:SubCode)
                        XunitAssert.Equal(77, (INT)_TALLY)
                    NEXT
                    SELECT id,hit,DELETED() AS gone FROM df_rows ORDER BY id INTO CURSOR df_out
                    VerifyTable(3, "Initial failure precedes all writes", TRUE, {{1,0,FALSE},{2,0,FALSE},{3,0,FALSE}})
                NEXT
                CREATE CURSOR df_keys (kid I)
                INSERT INTO df_keys VALUES (1)
                INSERT INTO df_keys VALUES (2)
                DbSelectArea("df_rows")
                DbGoTo(2)
                XunitAssert.Equal(107u, XunitAssert.ThrowsAny<Error>({ =>
                    UPDATE df_rows SET hit=8 FROM df_rows,df_keys WHERE id=kid AND (id=1 OR id=.T.)
                }):SubCode)
                DbGoTo(1)
                XunitAssert.Equal(0, (INT)FieldGet(3))
                XunitAssert.Equal(107u, XunitAssert.ThrowsAny<Error>({ => __SqlUpdate("UPDATE df_rows SET hit=1 WHERE " + InitialPredicates[1]) }):SubCode)
                DbGoTo(1)
                XunitAssert.Equal(1, (INT)FieldGet(3))
                DbGoBottom()
                DbSkip()
                XunitAssert.Equal(107u, XunitAssert.ThrowsAny<Error>({ => __SqlUpdate("UPDATE df_rows SET hit=9 WHERE " + InitialPredicates[1]) }):SubCode)
                DbGoTo(1)
                XunitAssert.Equal(1, (INT)FieldGet(3))
                DifferentialTests.Calls := System.Collections.Generic.List<INT>{}
                TRY
                    UPDATE df_rows SET hit=0 WHERE SqlParityProbe(id)<0
                    XunitAssert.Equal("1,2,3", String.Join(",", DifferentialTests.Calls))
                    DifferentialTests.Calls:Clear()
                    DbGoTo(1)
                    DELETE FROM df_rows WHERE id<>1 AND SqlParityProbe(id)<0
                    XunitAssert.Equal("2,3", String.Join(",", DifferentialTests.Calls))
                    XunitAssert.Equal(0, (INT)_TALLY)
                FINALLY
                    DifferentialTests.Calls := NULL
                END TRY
                DbGoTo(3)
                XunitAssert.Equal(107u, XunitAssert.ThrowsAny<Error>({ => __SqlDelete("DELETE FROM df_rows WHERE id=1 OR id=3 OR id=.T.") }):SubCode)
                DbGoTo(1)
                XunitAssert.True(Deleted())
                DbGoTo(2)
                XunitAssert.False(Deleted())
                XunitAssert.Equal(2159u, XunitAssert.ThrowsAny<Error>({ => __SqlUpdate("UPDATE df_rows SET hit=CAST(qty AS I NOT NULL)") }):SubCode)
                DbGoTo(1)
                XunitAssert.Equal(2, (INT)FieldGet(3))
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE

FUNCTION CheckInsertFailure(duplicate AS INT, mode AS INT, fromArray AS LOGIC) AS VOID
    CreateRiCatalog()
    CREATE TABLE dstrows (id I PRIMARY KEY, qty I)
    INSERT INTO dstrows VALUES (duplicate, 99)
    CREATE CURSOR srcrows (id I, qty I)
    INSERT INTO srcrows VALUES (1, 10)
    INSERT INTO srcrows VALUES (2, 20)
    INSERT INTO srcrows VALUES (3, 30)
    LOCAL batch := {{1,10},{2,20},{3,30}} AS ARRAY
    IF mode > 0
        BEGIN TRANSACTION
    ENDIF
    TRY
        IF fromArray
            INSERT INTO dstrows FROM ARRAY batch
        ELSE
            INSERT INTO dstrows SELECT * FROM srcrows ORDER BY id
        ENDIF
        XunitAssert.True(FALSE, "Expected duplicate key")
    CATCH ex AS Error
        XunitAssert.Equal(1884u, ex:SubCode)
        XunitAssert.Equal(IIF(fromArray, duplicate, duplicate - 1), (INT)_TALLY)
    END TRY
    XunitAssert.Equal("SRCROWS", Alias())
    XunitAssert.Equal(IIF(fromArray, duplicate, duplicate - 1), (INT)RuntimeState.Tally)
    XunitAssert.Equal(IIF(mode > 0, 1, 0), TxnLevel())
    SELECT dstrows
    XunitAssert.Equal(duplicate, (INT)RecCount())
    XunitAssert.Equal(duplicate + IIF(fromArray, 1, 0), (INT)RecNo())
    IF mode == 1
        ROLLBACK
    ELSEIF mode == 2
        END TRANSACTION
    ENDIF
    XunitAssert.Equal(IIF(mode == 1, 1, duplicate), (INT)RecCount())
    XunitAssert.True(Seek(duplicate, "dstrows", "id"))
    XunitAssert.Equal(99, (INT)FieldGet(2))
    RETURN

FUNCTION CheckUpdateFailure(mode AS INT, joined AS LOGIC) AS VOID
    CreateRiCatalog()
    CREATE TABLE dstrows (id I PRIMARY KEY, qty I CHECK qty <> 21, note M)
    INSERT INTO dstrows VALUES (1, 10, "one")
    INSERT INTO dstrows VALUES (2, 20, "two")
    INSERT INTO dstrows VALUES (3, 30, "three")
    CREATE CURSOR srcrows (sid I)
    INSERT INTO srcrows VALUES (1)
    INSERT INTO srcrows VALUES (2)
    INSERT INTO srcrows VALUES (3)
    IF mode > 0
        BEGIN TRANSACTION
        UPDATE dstrows SET note = "prior" WHERE id = 3
        BEGIN TRANSACTION
    ENDIF
    SELECT srcrows
    UPDATE srcrows SET sid = sid
    _TALLY := 17
    TRY
        IF joined
            UPDATE dstrows SET note = "changed", qty = qty+1 FROM srcrows WHERE dstrows.id = srcrows.sid AND dstrows.id <= 2
        ELSE
            UPDATE dstrows SET note = "changed", qty = qty+1 WHERE id >= 1
        ENDIF
        XunitAssert.True(FALSE, "Expected CHECK rejection")
    CATCH ex AS Error
        XunitAssert.Equal(1582u, ex:SubCode)
        XunitAssert.Equal(17, (INT)_TALLY)
        XunitAssert.Equal(3, RuntimeState.Tally)
        XunitAssert.Equal("SRCROWS", Alias():ToUpperInvariant())
    END TRY
    SELECT dstrows
    XunitAssert.Equal(2, (INT)RecNo())
    XunitAssert.Equal("two", (STRING)FieldGet(3))
    XunitAssert.Equal(20, (INT)FieldGet(2))
    GO 1
    XunitAssert.Equal("changed", (STRING)FieldGet(3))
    IF mode > 0
        XunitAssert.Equal(2, TxnLevel())
        IF mode == 1
            ROLLBACK
        ELSE
            END TRANSACTION
        ENDIF
        END TRANSACTION
    ENDIF
    GO 1
    XunitAssert.Equal(IIF(mode == 1, 10, 11), (INT)FieldGet(2))
    GO 3
    XunitAssert.Equal(IIF(mode == 0, "three", "prior"), (STRING)FieldGet(3))
    RETURN

FUNCTION CheckLockedRow(transactional AS LOGIC, deleting AS LOGIC) AS VOID
    CREATE TABLE shared_rows FREE (id I, note M)
    INDEX ON id TAG id CANDIDATE
    INSERT INTO shared_rows VALUES (1, "one")
    INSERT INTO shared_rows VALUES (2, "two")
    INSERT INTO shared_rows VALUES (3, "three")
    VAR path := (STRING)DbInfo(DBI_FULLPATH)
    CLOSE TABLES
    VAR signal := "XSharp" + Guid.NewGuid():ToString("N")
    USING VAR startCommit := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
    USING VAR worker := TransactionWorker{"writer2", signal}
    worker:WaitReady()
    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "shared_rows", TRUE, FALSE))
    VAR tries := RuntimeState.LockTries
    TRY
        RuntimeState.LockTries := 1
        GO 3
        XunitAssert.True(DbRLock())
        IF transactional
            MakeTransactable()
            BEGIN TRANSACTION
        ENDIF
        UPDATE shared_rows SET note = "three" WHERE id = 3
        TRY
            IF deleting
                DELETE FROM shared_rows WHERE id >= 1
            ELSE
                UPDATE shared_rows SET note = "changed" WHERE id >= 1
            ENDIF
            XunitAssert.True(FALSE, "Expected worker lock conflict")
        CATCH ex AS Error
            XunitAssert.Equal(130u, ex:SubCode)
            XunitAssert.Equal(1, (INT)_TALLY)
        END TRY
        XunitAssert.Equal(2, (INT)RecNo())
        XunitAssert.False(Deleted())
        XunitAssert.Equal("two", (STRING)FieldGet(2))
        GO 1
        XunitAssert.Equal(deleting, Deleted())
        XunitAssert.Equal(IIF(deleting, "one", "changed"), (STRING)FieldGet(2))
        IF transactional
            ROLLBACK
        ENDIF
        XunitAssert.Equal(1, (INT)ALen(DbRLockList()))
        DbUnlock()
    FINALLY
        RuntimeState.LockTries := tries
        startCommit:Set()
    END TRY
    XunitAssert.Equal(0, worker:Finish())
    RETURN

FUNCTION CheckCascadeFailure(mode AS INT, transactional AS LOGIC) AS VOID
    CreateRiCatalog()
    CREATE TABLE masters (id I PRIMARY KEY)
    INSERT INTO masters VALUES (1)
    INSERT INTO masters VALUES (2)
    INSERT INTO masters VALUES (3)
    CREATE TABLE children (pid I REFERENCES masters, note M)
    INSERT INTO children VALUES (1, "one")
    INSERT INTO children VALUES (2, "two")
    CREATE TABLE guards (pid I REFERENCES masters)
    INSERT INTO guards VALUES (2)
    VAR database := DbcManager.ActiveDatabase
    database:FindTable("children"):Relations[0]:RIInfo := "CCR"
    database:FindTable("guards"):Relations[0]:RIInfo := "RRR"
    SELECT masters
    EnableRiTable("masters")
    CREATE CURSOR wanted (sid I)
    INSERT INTO wanted VALUES (1)
    INSERT INTO wanted VALUES (2)
    INSERT INTO wanted VALUES (3)
    IF transactional
        BEGIN TRANSACTION
    ENDIF
    _TALLY := 7
    TRY
        DO CASE
        CASE mode == 0
            DELETE FROM masters WHERE id >= 1
        CASE mode == 1
            DELETE masters FROM wanted WHERE masters.id = wanted.sid
        OTHERWISE
            DELETE FROM masters WHERE EXISTS (SELECT w.sid FROM wanted w WHERE w.sid = masters.id)
        ENDCASE
        XunitAssert.True(FALSE, "Expected downstream restriction")
    CATCH ex AS Error
        XunitAssert.Contains("restrict", ex:Message)
        XunitAssert.Equal(7, (INT)_TALLY)
    END TRY
    SELECT masters
    XunitAssert.Equal(2, (INT)RecNo())
    XunitAssert.False(Deleted())
    GO 3
    XunitAssert.False(Deleted())
    GO 1
    XunitAssert.True(Deleted())
    SELECT children
    GO 1
    XunitAssert.True(Deleted())
    GO 2
    XunitAssert.False(Deleted())
    XunitAssert.Equal("two", (STRING)FieldGet(2))
    IF transactional
        ROLLBACK
        GO 1
        XunitAssert.False(Deleted())
        SELECT masters
        GO 1
        XunitAssert.False(Deleted())
    ENDIF
    RETURN

FUNCTION SqlCloseInsertTarget(id AS INT) AS INT
    IF Used("closedrows")
        DbCloseArea("closedrows")
    ENDIF
    RETURN id
