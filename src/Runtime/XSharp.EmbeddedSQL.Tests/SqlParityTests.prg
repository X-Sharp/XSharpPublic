USING XSharp.TestSupport
USING System
USING System.Collections.Generic
USING System.Globalization
USING System.IO
USING System.Text
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlParityTests
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ExpressionNullFilters(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                FOR VAR start := 1 TO 4 STEP 3
                    CREATE CURSOR nullrows (id I, amount N(6,2) NULL, txt C(3) NULL, hit I)
                    INSERT INTO nullrows VALUES (1,1.25,"a",0)
                    INSERT INTO nullrows VALUES (2,-1.50,"b",0)
                    INSERT INTO nullrows VALUES (3,0,"",0)
                    INSERT INTO nullrows VALUES (4,.NULL.,.NULL.,0)
                    DbGoTo(start)
                    SELECT id FROM nullrows WHERE amount+1 IS NULL AND ISNULL(amount>1) AND ISNULL(txt+'a') INTO CURSOR hits
                    VerifyTable(1,"Expression NULL tests use the current row",TRUE,{{4}})
                    DbSelectArea("nullrows")
                    DbGoTo(start)
                    UPDATE nullrows SET hit=1 WHERE amount+1 IS NULL
                    XunitAssert.Equal(1,(INT)_TALLY)
                    DbGoTo(start)
                    DELETE FROM nullrows WHERE amount+1 IS NOT NULL
                    XunitAssert.Equal(3,(INT)_TALLY)
                    FOR VAR i := 1 TO 4
                        DbGoTo(i)
                        XunitAssert.Equal(i<4,Deleted())
                        XunitAssert.Equal(IIF(i==4,1,0),(INT)FieldGet(4))
                    NEXT
                    DbCloseArea()
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ExtendedSelectSyntax(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR extrows (id I, grp I, txt C(4), flag L)
                INSERT INTO extrows VALUES (1,1,"abc",.T.)
                INSERT INTO extrows VALUES (2,1,"bc",.F.)
                INSERT INTO extrows VALUES (3,2,"a",.T.)
                CREATE CURSOR extkeys (kid I)
                INSERT INTO extkeys VALUES (2)
                SELECT id IN (1,2) AS memberval, txt LIKE 'a%' AS matched, id BETWEEN 2 AND 3 AS inrange ;
                    FROM extrows ORDER BY id INTO CURSOR hits
                VerifyTable(3,"Projected predicates",TRUE,{{TRUE,TRUE,FALSE},{TRUE,FALSE,TRUE},{FALSE,TRUE,TRUE}})
                SELECT grp,COUNT(*) AS cnt FROM extrows GROUP BY grp ORDER BY COUNT(*) INTO CURSOR hits
                VerifyTable(2,"Grouped aggregate ordering",TRUE,{{2,1},{1,2}})
                SELECT grp,COUNT(*) AS cnt FROM extrows GROUP BY grp ORDER BY grp+0 INTO CURSOR hits
                VerifyTable(2,"Grouped expression ordering",TRUE,{{1,2},{2,1}})
                FOREACH VAR predicate IN <STRING>{"grp IN (SELECT kid FROM extkeys)", ;
                    "EXISTS (SELECT kid FROM extkeys WHERE kid=extrows.grp)", "MIN(flag)"}
                    __SqlSelect(i"SELECT grp,COUNT(*) AS cnt FROM extrows GROUP BY grp HAVING {predicate} INTO CURSOR hits")
                    VerifyTable(1,"Extended HAVING",TRUE,{{2,1}})
                NEXT
            }, disabled)
            RETURN

        // VFP 9.0.7423 preserves the caller and only counts ARRAY and SELECT inserts.
        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertState(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR destrows (id I, qty I)
                VAR dest := RuntimeState.DataSession:CurrentWorkarea
                CREATE CURSOR srcrows (id I, qty I)
                INSERT INTO srcrows VALUES (7,27)
                INSERT INTO srcrows VALUES (8,28)
                DbGoTo(1)
                VAR src := RuntimeState.DataSession:CurrentWorkarea
                CREATE CURSOR callerrows (marker I)
                INSERT INTO callerrows VALUES (42)
                VAR caller := RuntimeState.DataSession:CurrentWorkarea
                PRIVATE id := 5
                PRIVATE qty := 25
                VAR item := CreateObject("Empty")
                AddProperty(item, "id", 6)
                AddProperty(item, "qty", 26)
                LOCAL batch := {{7,27},{8,28}} AS ARRAY
                FOR VAR area := 1 TO 3
                    DO CASE
                    CASE area == 1
                        SELECT destrows
                    CASE area == 2
                        SELECT callerrows
                    OTHERWISE
                        DbSelectArea(0)
                    ENDCASE
                    VAR original := RuntimeState.CurrentWorkarea
                    FOR VAR mode := 1 TO 5
                        VAR before := (INT)dest:RecCount
                        _TALLY := 5
                        RuntimeState.Tally := 9
                        DO CASE
                        CASE mode == 1
                            INSERT INTO destrows VALUES (1,2)
                        CASE mode == 2
                            INSERT INTO destrows FROM MEMVAR
                        CASE mode == 3
                            INSERT INTO destrows FROM NAME item
                        CASE mode == 4
                            INSERT INTO destrows FROM ARRAY batch
                        OTHERWISE
                            INSERT INTO destrows SELECT * FROM srcrows
                        ENDCASE
                        XunitAssert.Equal(original, RuntimeState.CurrentWorkarea)
                        XunitAssert.Equal(IIF(mode <= 3, 5, 2), (INT)_TALLY)
                        XunitAssert.Equal(IIF(mode <= 3, 9, 2), (INT)RuntimeState.Tally)
                        XunitAssert.Equal(before + IIF(mode <= 3, 1, 2), (INT)dest:RecCount)
                        XunitAssert.Equal((INT)dest:RecCount, (INT)dest:RecNo)
                        XunitAssert.Equal(1, (INT)src:RecNo)
                        XunitAssert.Equal(1, (INT)caller:RecNo)
                    NEXT
                NEXT
            }, disabled)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD InsertSelectPosition(disabled AS LOGIC) AS VOID
            FOREACH VAR scenario IN <STRING>{"plain", "noSource", "empty", "deleted", "allDeleted", "filtered", "derived", "union", ;
                    "ascending", "descending", "bof", "eof", "seek", "miss", "self"}
                RunInEmbeddedSqlScope({ => CheckInsertSelectPosition(scenario) }, disabled)
            NEXT
            RETURN

        PRIVATE STATIC METHOD CheckInsertSelectPosition(scenario AS STRING) AS VOID
            SetDeleted(TRUE)
            CREATE CURSOR feed (id I, qty I)
            VAR source := RuntimeState.DataSession:CurrentWorkarea
            IF scenario != "noSource"
                INSERT INTO feed VALUES (7,27)
                INSERT INTO feed VALUES (8,28)
                INDEX ON id TAG feedid
                XunitAssert.True(Seek(7))
            ENDIF
            CREATE CURSOR destrows (id I, qty I)
            VAR dest := RuntimeState.DataSession:CurrentWorkarea
            IF scenario != "empty"
                INSERT INTO destrows VALUES (6,111)
                INSERT INTO destrows VALUES (9,112)
                INSERT INTO destrows VALUES (4,113)
                IF scenario == "deleted"
                    DbDelete()
                ELSEIF scenario == "allDeleted"
                    DELETE FROM destrows
                ENDIF
                DbGoTo(1)
                DO CASE
                CASE scenario == "filtered"
                    DbSetFilter("id = 6")
                CASE scenario == "bof"
                    DbSkip(-1)
                    XunitAssert.True(Bof())
                CASE scenario == "eof"
                    DbGoTo(0)
                CASE scenario == "ascending" .OR. scenario == "descending"
                    INDEX ON id TAG byid
                    OrdDescend("byid",, scenario == "descending")
                    DbGoTo(1)
                CASE scenario == "seek" .OR. scenario == "self" .OR. scenario == "miss"
                    INDEX ON id TAG byid
                    XunitAssert.Equal(scenario != "miss", Seek(IIF(scenario == "miss", 123, 6)))
                ENDCASE
            ENDIF
            VAR oldOrder := (STRING)OrdName()
            VAR oldFilter := DbFilter()
            VAR wasFound := dest:Found
            SELECT feed
            VAR areas := RuntimeState.DataSession:OpenAliases:Count
            _TALLY := 5
            RuntimeState.Tally := 9
            IF scenario == "self"
                INSERT INTO destrows SELECT * FROM destrows WHERE id < 0
            ELSEIF scenario == "derived"
                INSERT INTO destrows SELECT d.id, d.qty FROM (SELECT * FROM feed WHERE id = 123) d
            ELSEIF scenario == "union"
                INSERT INTO destrows SELECT * FROM destrows WHERE id < 0 UNION ALL SELECT * FROM feed WHERE id = 123
            ELSEIF scenario == "noSource"
                INSERT INTO destrows SELECT * FROM feed
            ELSE
                INSERT INTO destrows (qty) SELECT qty FROM feed WHERE id = 123
            ENDIF
            XunitAssert.Equal(0, (INT)_TALLY)
            XunitAssert.Equal(0, (INT)RuntimeState.Tally)
            XunitAssert.Equal(areas, RuntimeState.DataSession:OpenAliases:Count)
            XunitAssert.Same(source, RuntimeState.DataSession:CurrentWorkarea)
            XunitAssert.Equal(1, (INT)source:RecNo)
            XunitAssert.Equal(scenario != "noSource", source:Found)
            XunitAssert.Equal(IIF(scenario == "empty", "1BE", "3"), AreaState(dest))
            XunitAssert.Equal(wasFound, dest:Found)
            XunitAssert.Equal(IIF(scenario == "empty", 0, 3), (INT)dest:RecCount)
            SELECT destrows
            XunitAssert.Equal(oldOrder, (STRING)OrdName())
            XunitAssert.Equal(oldFilter, DbFilter())
            IF scenario != "empty"
                XunitAssert.Equal(4, (INT)FieldGet(1))
                XunitAssert.Equal(113, (INT)FieldGet(2))
                XunitAssert.Equal(scenario == "deleted" .OR. scenario == "allDeleted", Deleted())
            ENDIF
            IF scenario == "self"
                INSERT INTO destrows (id, qty) SELECT id+100 AS newid, qty FROM destrows WHERE id = 9
                XunitAssert.Equal(1, (INT)_TALLY)
                XunitAssert.Equal("4", AreaState(dest))
                XunitAssert.True(dest:Found)
                XunitAssert.Equal(109, (INT)FieldGet(1))
            ENDIF
            RETURN

        [Fact];
        PUBLIC METHOD InsertOpensTargetByPath() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE diskrows FREE (id I)
                VAR fileName := Path.Combine(SetDefault(), "diskrows.dbf")
                DbCloseArea()
                XunitAssert.True(File.Exists(fileName))
                CREATE CURSOR callerrows (marker I)
                INSERT INTO callerrows VALUES (42)
                VAR original := RuntimeState.CurrentWorkarea
                _TALLY := 5
                RuntimeState.Tally := 9
                INSERT INTO (fileName) VALUES (FieldGet(1))
                XunitAssert.Equal(original, RuntimeState.CurrentWorkarea)
                XunitAssert.True(Used("diskrows"))
                TRY
                    INSERT INTO (fileName) (bogus) VALUES (99)
                    XunitAssert.True(FALSE, "Expected invalid INSERT column")
                CATCH AS Error
                    XunitAssert.Equal(original, RuntimeState.CurrentWorkarea)
                END TRY
                XunitAssert.Equal(5, (INT)_TALLY)
                XunitAssert.Equal(9, (INT)RuntimeState.Tally)
                DbCloseArea("diskrows")
                SELECT callerrows
                VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO (fileName) (bogus) SELECT MAX(marker) AS n FROM callerrows
                })
                XunitAssert.Equal(12u, failure:SubCode)
                XunitAssert.Equal(original, RuntimeState.CurrentWorkarea)
                XunitAssert.True(Used("diskrows"))
                XunitAssert.Equal(5, (INT)_TALLY)
                XunitAssert.Equal(9, (INT)RuntimeState.Tally)
                PRIVATE targetName := "diskrows"
                failure := XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO &targetName (id) SELECT MIN(marker) AS lowval, MAX(marker) AS highval FROM callerrows
                })
                XunitAssert.Equal(2119u, failure:SubCode)
                XunitAssert.Equal(1, (INT)_TALLY)
                XunitAssert.Equal(1, (INT)RuntimeState.Tally)
                XunitAssert.Equal(original, RuntimeState.CurrentWorkarea)
                DbCloseArea("diskrows")
                INSERT INTO (fileName) SELECT marker FROM callerrows
                XunitAssert.Equal(original, RuntimeState.CurrentWorkarea)
                XunitAssert.Equal(1, (INT)_TALLY)
                XunitAssert.Equal(1, (INT)RuntimeState.Tally)
                SELECT diskrows
                XunitAssert.Equal(2, (INT)RecCount())
                XunitAssert.Equal(2, (INT)RecNo())
                XunitAssert.Equal(42, (INT)FieldGet(1))
                DbGoTo(1)
                XunitAssert.Equal(42, (INT)FieldGet(1))
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE, TRUE), InlineData(TRUE, TRUE), InlineData(FALSE, FALSE)];
        PUBLIC METHOD DmlReplay(disabled AS LOGIC, optimize AS LOGIC) AS VOID
            VAR lines := File.ReadAllLines(Path.Combine(AppDomain.CurrentDomain:BaseDirectory, "Vfp9Dml.tsv"))
            XunitAssert.StartsWith("Visual FoxPro 09.", lines[1])
            XunitAssert.Equal(79, lines:Length)
            VAR failures := List<STRING>{}
            FOR VAR n := 2 TO lines:Length
                VAR parts := lines[n]:Split((CHAR)9)
                IF !optimize .AND. !parts[1]:StartsWith("idx")
                    LOOP
                ENDIF
                VAR forcedScan := disabled .OR. !optimize
                VAR expected := parts[3]
                IF forcedScan .AND. parts[1]:StartsWith("idx")
                    // Forced scans visit all three rows even when VFP uses a tag.
                    VAR fields := expected:Split(c'|')
                    fields[3] := "3"
                    expected := String.Join("|", fields)
                ENDIF
                RunInEmbeddedSqlScope({ =>
                    VAR previousOptimize := RuntimeState.Optimize
                    VAR seeks := QueryOptimizerIndexSeekCount()
                    LOCAL observed AS STRING
                    TRY
                        RuntimeState.Optimize := optimize
                        observed := ObserveDml(parts[1], parts[2])
                    FINALLY
                        RuntimeState.Optimize := previousOptimize
                    END TRY
                    IF forcedScan
                        XunitAssert.Equal(seeks, QueryOptimizerIndexSeekCount())
                    ENDIF
                    IF observed != expected
                        failures:Add(i"{parts[1]} {parts[2]} expected {expected} got {observed}")
                    ENDIF
                }, disabled)
            NEXT
            XunitAssert.True(failures:Count == 0, String.Join(Environment.NewLine, failures))
            RETURN

        PRIVATE STATIC METHOD AreaState(rdd AS IRdd) AS STRING
            RETURN rdd:RecNo:ToString() + IIF(rdd:BoF, "B", "") + IIF(rdd:EoF, "E", "")

        PRIVATE STATIC METHOD ObserveDml(scenario AS STRING, sql AS STRING) AS STRING
            SetDeleted(TRUE)
            CREATE CURSOR destrows (id I, qty I)
            VAR dest := RuntimeState.DataSession:CurrentWorkarea
            IF scenario != "emptyTarget" .AND. scenario != "scanEmpty"
                INSERT INTO destrows VALUES (1,0)
                INSERT INTO destrows VALUES (2,0)
                INSERT INTO destrows VALUES (3,0)
                IF scenario == "idxResidual"
                    DbGoTo(2)
                    FieldPut(2, 5)
                ENDIF
                IF scenario == "idxDeleted"
                    DbGoTo(2)
                    DbDelete()
                ELSEIF scenario == "deleted" .OR. scenario == "scanDeleted"
                    DbDelete()
                ENDIF
                IF scenario == "indexed" .OR. scenario:StartsWith("idx")
                    XunitAssert.True(DbCreateOrder("byid",, "id"))
                    OrdDescend("byid",, scenario != "idxBof")
                ENDIF
                DbGoTo(1)
                DO CASE
                CASE scenario == "scanBof" .OR. scenario == "idxBof"
                    DbGoTop()
                    DbSkip(-1)
                    XunitAssert.True(dest:BoF)
                CASE scenario == "scanEof" .OR. scenario == "idxEof"
                    DbGoBottom()
                    DbSkip()
                CASE scenario == "scanFilter"
                    DbSetFilter("id = 1")
                ENDCASE
            ENDIF
            CREATE CURSOR extras (id I)
            VAR extra := RuntimeState.DataSession:CurrentWorkarea
            INSERT INTO extras VALUES (2)
            INSERT INTO extras VALUES (4)
            DbGoTo(2)
            CREATE CURSOR srcrows (id I, delta I)
            VAR src := RuntimeState.DataSession:CurrentWorkarea
            IF scenario != "emptySource" .AND. scenario != "idxEmpty"
                INSERT INTO srcrows VALUES (2,5)
                INSERT INTO srcrows VALUES (2,9)
                INSERT INTO srcrows VALUES (4,3)
                DbGoTo(2)
                DO CASE
                CASE scenario == "bof"
                    DbGoTop()
                    DbSkip(-1)
                CASE scenario == "eof"
                    DbGoBottom()
                    DbSkip()
                CASE scenario == "indexed"
                    XunitAssert.True(DbCreateOrder("bydelta",, "delta"))
                    OrdDescend("bydelta",, TRUE)
                    DbGoTo(3)
                    DbSelectArea("destrows")
                ENDCASE
            ENDIF
            VAR hashBefore := SqlOptimizationCount("HashJoins")
            IF sql:StartsWith("UPDATE")
                __SqlUpdate(sql)
            ELSE
                __SqlDelete(sql)
            ENDIF
            VAR tally := (INT)_TALLY
            VAR state := i"{tally}|{Alias():ToUpperInvariant()}|{AreaState(dest)}|{AreaState(src)}|{AreaState(extra)}"
            IF scenario == "duplicate"
                // Three targets and three source rows fit the nested-loop threshold.
                XunitAssert.Equal(hashBefore, SqlOptimizationCount("HashJoins"))
            ENDIF
            DbSelectArea("destrows")
            FOR VAR n := 1 TO (INT)RecCount()
                DbGoTo(n)
                state += "|" + ((INT)FieldGet(IIF(scenario == "idxKey", 1, 2))):ToString() + IIF(Deleted(), "D", "")
            NEXT
            RETURN state

        PRIVATE STATIC METHOD SelectSample(sql AS STRING) AS VOID
            __SqlSelect(sql)
            RETURN

        PRIVATE STATIC METHOD PrepareSamples() AS VOID
            CREATE CURSOR precisionrows (id I, amt N(20,4), price Y)
            INSERT INTO precisionrows VALUES (1,90000000000000.0000,1.0000)
            INSERT INTO precisionrows VALUES (2,0.0010,1.0001)
            INSERT INTO precisionrows VALUES (3,-90000000000000.0000,0)
            INSERT INTO precisionrows VALUES (4,0,-1.0000)
            INSERT INTO precisionrows VALUES (5,0,-1.0001)
            CREATE CURSOR samples (id I, txt C(4), amount N(10,2) NULL, cashval Y NULL, whole N(6), realval F(10,2), dblval B(4))
            INSERT INTO samples VALUES (1,"AB",1.25,1.2345,1,1.25,1.125)
            INSERT INTO samples VALUES (2,"ABC",-1.25,-1.2345,2,2.25,2.125)
            INSERT INTO samples VALUES (3,"ab",.NULL.,.NULL.,3,3.25,3.125)
            INSERT INTO samples VALUES (4,"AB ",2.55,0.0001,4,4.25,4.125)
            INSERT INTO samples VALUES (5,Chr(233),0.01,0.0002,5,5.25,5.125)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD NativeReplay(disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR exact := RuntimeState.GetValue<LOGIC>(Set.Exact)
                VAR ansi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                VAR collate := RuntimeState.GetValue<STRING>(Set.CollateFox)
                VAR cp := RuntimeState.WinCodePage
                VAR places := RuntimeState.Decimals
                VAR failures := List<STRING>{}
                TRY
                    RuntimeState.SetValue(Set.Exact, FALSE)
                    RuntimeState.WinCodePage := 1252
                    RuntimeState.Decimals := 2u
                    PrepareSamples()
                    VAR lines := File.ReadAllLines(Path.Combine(AppDomain.CurrentDomain:BaseDirectory, "Vfp9.tsv"))
                    XunitAssert.StartsWith("v2 Visual FoxPro 09.", lines[1])
                    XunitAssert.Equal(188, lines:Length)
                    FOR VAR n := 2 TO lines:Length
                        VAR parts := lines[n]:Split((CHAR)9)
                        RuntimeState.SetValue(Set.SqlAnsi, parts[1] == "ON")
                        RuntimeState.SetValue(Set.CollateFox, IIF(parts[1] == "GENERAL", "GENERAL", "MACHINE"))
                        DbSelectArea("samples")
                        DbGoTop()
                        LOCAL observed AS STRING
                        TRY
                            SelectSample(parts[2])
                            VAR tally := (INT)_TALLY
                            VAR info := DbStruct()[1]
                            VAR kind := ((STRING)info[2]):Substring(0,1)
                            VAR scale := (INT)info[4]
                            observed := i"{tally}|{kind}:{(INT)info[3]}:{scale}"
                            DbGoTop()
                            DO WHILE !Eof()
                                VAR cell := FieldGet(1)
                                IF IsNull(cell)
                                    observed += "|NULL"
                                ELSEIF IsString(cell)
                                    observed += "|" + BitConverter.ToString(Encoding.GetEncoding(1252):GetBytes((STRING)cell)):Replace("-", "")
                                ELSE
                                    observed += "|" + ((System.Decimal)cell):ToString("F12", CultureInfo.InvariantCulture)
                                ENDIF
                                DbSkip()
                            ENDDO
                        CATCH failure AS Error
                            observed := IIF(failure:SubCode == 0, failure:Message, "ERR" + failure:SubCode:ToString())
                        CATCH failure AS Exception
                            observed := failure:GetType():Name
                        FINALLY
                            IF Used("actual")
                                DbCloseArea("actual")
                            ENDIF
                        END TRY
                        // VFP can store overflow markers. A typed X# result cannot represent those cells.
                        IF parts[3]:EndsWith("|******************************")
                            IF parts[2]:StartsWith("select 1/0 ")
                                XunitAssert.Equal("DivideByZeroException", observed)
                            ELSE
                                XunitAssert.Equal("OverflowException", observed)
                            ENDIF
                        ELSEIF observed != parts[3]
                            failures:Add(i"{n} {parts[2]} expected {parts[3]} got {observed}")
                        ENDIF
                    NEXT
                FINALLY
                    RuntimeState.SetValue(Set.Exact, exact)
                    RuntimeState.SetValue(Set.SqlAnsi, ansi)
                    RuntimeState.SetValue(Set.CollateFox, collate)
                    RuntimeState.WinCodePage := cp
                    RuntimeState.Decimals := places
                END TRY
                XunitAssert.True(failures:Count == 0, String.Join(Environment.NewLine, failures))
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
