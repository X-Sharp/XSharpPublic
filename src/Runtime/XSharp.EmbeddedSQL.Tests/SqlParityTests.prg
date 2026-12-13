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
                VAR failures := List<STRING>{}
                TRY
                    RuntimeState.SetValue(Set.Exact, FALSE)
                    RuntimeState.WinCodePage := 1252
                    PrepareSamples()
                    VAR lines := File.ReadAllLines(Path.Combine(AppDomain.CurrentDomain:BaseDirectory, "Vfp9.tsv"))
                    XunitAssert.StartsWith("v2 Visual FoxPro 09.", lines[1])
                    XunitAssert.Equal(104, lines:Length)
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
                END TRY
                XunitAssert.True(failures:Count == 0, String.Join(Environment.NewLine, failures))
            }, disabled)
            RETURN
    END CLASS
END NAMESPACE
