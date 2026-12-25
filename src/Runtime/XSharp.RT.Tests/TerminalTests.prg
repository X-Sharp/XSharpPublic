//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.Linq
USING System.Text
USING XUnit
USING System.Globalization


BEGIN NAMESPACE XSharp.RT.Tests

CLASS TerminalTests

    [Fact, Trait("Category", "Terminal")];
    METHOD TextToFileTests() AS VOID
        var lConsole := SetConsole()
        var lAlte    := SetAlternate()
        SetConsole(FALSE)
        SetAlternate(FALSE)
        TEXT TO FILE TextToFileTests.Txt
        a
        b
        c
        ENDTEXT
        SetConsole(lConsole)
        SetAlternate(lAlte)
        var cText := MemoRead("TextToFileTests.txt")
        var nCount := MLCount(cText)
        Assert.Equal(nCount, 4U)
        Assert.Equal("a", MLine(cText,2):Trim())
        Assert.Equal("b", MLine(cText,3):Trim())
        Assert.Equal("c", MLine(cText,4):Trim())

    [Theory, InlineData(TRUE), InlineData(FALSE), Trait("Category", "Terminal")];
    METHOD RedirectedOutputIsThreadLocal(textOutput AS LOGIC) AS VOID
        VAR parentFile := System.IO.Path.GetTempFileName()
        VAR workerFile := System.IO.Path.GetTempFileName()
        VAR consoleEnabled := SetConsole(FALSE)
        VAR alternateEnabled := SetAlternate(FALSE)
        LOCAL failure := NULL AS Exception
        LOCAL redirect := { path, additive =>
            IF textOutput
                SetTextFile(path, additive)
            ELSE
                SetAltFile(path, additive)
            ENDIF
        } AS Action<STRING, LOGIC>
        TRY
            System.IO.File.WriteAllText(parentFile, "existing")
            redirect(parentFile, TRUE)
            QQOut("parent")
            VAR worker := System.Threading.Thread{System.Threading.ThreadStart{ { =>
                TRY
                    SetConsole(FALSE)
                    QOut()
                    QQOut("outside")
                    redirect(workerFile, FALSE)
                    TRY
                        QQOut("worker")
                    FINALLY
                        redirect("", FALSE)
                    END TRY
                CATCH ex AS Exception
                    failure := ex
                END TRY
            }}}
            worker:Start()
            Assert.True(worker:Join(10000))
            Assert.Null(failure)
            QOut("tail")
            redirect("", FALSE)
            Assert.Equal("existingparent" + Environment.NewLine + "tail", System.IO.File.ReadAllText(parentFile))
            Assert.Equal("worker", System.IO.File.ReadAllText(workerFile))
        FINALLY
            redirect("", FALSE)
            SetAlternate(alternateEnabled)
            SetConsole(consoleEnabled)
            System.IO.File.Delete(parentFile)
            System.IO.File.Delete(workerFile)
        END TRY
    RETURN

    [Fact, Trait("Category", "Terminal")];
    METHOD TextFileSwitchAndFailedOpen() AS VOID
        VAR first := System.IO.Path.GetTempFileName()
        VAR second := System.IO.Path.GetTempFileName()
        VAR consoleEnabled := SetConsole(FALSE)
        VAR alternateEnabled := SetAlternate(FALSE)
        TRY
            SetTextFile(first)
            QQOut("first")
            SetTextOutPut(FALSE)
            QQOut("ignored")
            SetTextFile(second)
            QQOut("second")
            Assert.ThrowsAny<Exception>({ => SetTextFile(System.IO.Path.Combine(first, "bad.txt")) })
            QQOut("outside")
            Assert.False(SetTextOutPut())
            Assert.True(String.IsNullOrEmpty(SetTextFile()))
            Assert.Equal("first", System.IO.File.ReadAllText(first))
            Assert.Equal("second", System.IO.File.ReadAllText(second))
        FINALLY
            SetTextFile("")
            SetAlternate(alternateEnabled)
            SetConsole(consoleEnabled)
            System.IO.File.Delete(first)
            System.IO.File.Delete(second)
        END TRY
    RETURN

END CLASS
END NAMESPACE

