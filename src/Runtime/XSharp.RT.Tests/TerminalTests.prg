//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Threading
USING XUnit

BEGIN NAMESPACE XSharp.RT.Tests

// Other test collections use ? and ?? while testing unrelated features.
[CollectionDefinition("Terminal output", DisableParallelization := TRUE)];
CLASS TerminalOutputCollection
END CLASS

[Collection("Terminal output")];
CLASS TerminalTests IMPLEMENTS IDisposable
    PRIVATE INITONLY first := System.IO.Path.GetTempFileName() AS STRING
    PRIVATE INITONLY second := System.IO.Path.GetTempFileName() AS STRING
    PRIVATE INITONLY consoleEnabled := SetConsole(FALSE) AS LOGIC
    PRIVATE INITONLY alternateEnabled := SetAlternate(FALSE) AS LOGIC
    PRIVATE INITONLY textEnabled := SetTextOutPut(FALSE) AS LOGIC

    PUBLIC METHOD Dispose() AS VOID
        SetTextFile("")
        SetAltFile("")
        SetTextOutPut(SELF:textEnabled)
        SetAlternate(SELF:alternateEnabled)
        SetConsole(SELF:consoleEnabled)
        System.IO.File.Delete(SELF:first)
        System.IO.File.Delete(SELF:second)
    RETURN

    PRIVATE STATIC METHOD Redirect(textOutput AS LOGIC, path AS STRING, additive := FALSE AS LOGIC) AS STRING
        IF textOutput
            RETURN SetTextFile(path, additive)
        ENDIF
        RETURN SetAltFile(path, additive)

    PRIVATE STATIC METHOD RunWorker(work AS Action, concurrent := NULL AS Action) AS VOID
        LOCAL failure := NULL AS Exception
        VAR worker := Thread{ThreadStart{ { =>
            TRY
                SetConsole(FALSE)
                work()
            CATCH ex AS Exception
                failure := ex
            END TRY
        }}}
        worker:Start()
        TRY
            IF concurrent != NULL
                concurrent()
            ENDIF
        FINALLY
            Assert.True(worker:Join(10000))
        END TRY
        Assert.Null(failure)
    RETURN

    [Fact, Trait("Category", "Terminal")];
    METHOD TextToFileTests() AS VOID
        TEXT TO FILE (SELF:first)
        a
        b
        c
        ENDTEXT
        VAR cText := MemoRead(SELF:first)
        Assert.Equal(4U, MLCount(cText))
        Assert.Equal("a", MLine(cText,2):Trim())
        Assert.Equal("b", MLine(cText,3):Trim())
        Assert.Equal("c", MLine(cText,4):Trim())

    [Theory, InlineData(TRUE), InlineData(FALSE), Trait("Category", "Terminal")];
    METHOD ExistingWorkerSeesRedirect(textOutput AS LOGIC) AS VOID
        System.IO.File.WriteAllText(SELF:first, "existing")
        USING VAR ready := Barrier{2}
        RunWorker({ =>
            SetAlternate(!textOutput)
            VAR oldAltFile := SetAltFile()
            Assert.True(ready:SignalAndWait(10000))
            Assert.True(ready:SignalAndWait(10000))
            QOut("worker")
            IF textOutput
                Assert.Equal(SELF:first, SetTextFile())
                Assert.True(SetTextOutPut(FALSE))
            ELSE
                Assert.Equal(oldAltFile, (STRING) Set(_SET_ALTFILE))
                Assert.True((LOGIC) Set(_SET_ALTERNATE, "OFF"))
                Assert.False(SetAlternate())
            ENDIF
            QOut("ignored")
        }, { =>
            Assert.True(ready:SignalAndWait(10000))
            Redirect(textOutput, SELF:first, TRUE)
            Assert.True(ready:SignalAndWait(10000))
        })
        IF textOutput
            Assert.False(SetTextOutPut(TRUE))
        ELSE
            Assert.True(SetAlternate())
            Assert.Equal(SELF:first, SetAltFile())
        ENDIF
        QQOut("tail")
        Assert.Equal(SELF:first, Redirect(textOutput, ""))
        Assert.Equal("existing" + Environment.NewLine + "workertail", System.IO.File.ReadAllText(SELF:first))
    RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE), Trait("Category", "Terminal")];
    METHOD WorkerSwitchesAndClosesSharedFile(textOutput AS LOGIC) AS VOID
        Redirect(textOutput, SELF:first)
        QQOut("first")
        RunWorker({ =>
            VAR previous := IIF(textOutput, SELF:first, SetAltFile())
            Assert.Equal(previous, Redirect(textOutput, SELF:second))
            QQOut("worker")
        })
        IF textOutput
            Assert.Equal(SELF:second, SetTextFile())
        ELSE
            Assert.Equal(SELF:first, (STRING) Set(_SET_ALTFILE))
        ENDIF
        QQOut("parent")
        RunWorker({ => Redirect(textOutput, "") })
        QOut("after close")
        Assert.Equal("first", System.IO.File.ReadAllText(SELF:first))
        Assert.Equal("workerparent", System.IO.File.ReadAllText(SELF:second))
        Redirect(textOutput, "")
    RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE), Trait("Category", "Terminal")];
    METHOD FailedRedirectReleasesFileAndAllowsRetry(textOutput AS LOGIC) AS VOID
        Redirect(textOutput, SELF:first)
        QQOut("first")
        VAR invalid := System.IO.Path.Combine(SELF:first, "bad.txt")
        Assert.ThrowsAny<Exception>({ => Redirect(textOutput, invalid) })
        Assert.False(IIF(textOutput, SetTextOutPut(), SetAlternate()))
        Assert.True(String.IsNullOrEmpty(IIF(textOutput, SetTextFile(), SetAltFile())))
        QQOut("outside")
        Assert.Equal("first", System.IO.File.ReadAllText(SELF:first))
        Redirect(textOutput, SELF:first, TRUE)
        QQOut("retry")
        Redirect(textOutput, "")
        Assert.Equal("firstretry", System.IO.File.ReadAllText(SELF:first))
    RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE), Trait("Category", "Terminal")];
    METHOD ConcurrentWritesSurviveFileSwitches(textOutput AS LOGIC) AS VOID
        Redirect(textOutput, SELF:first)
        USING VAR ready := Barrier{2}
        RunWorker({ =>
            SetAlternate(!textOutput)
            Assert.True(ready:SignalAndWait(10000))
            FOR VAR i := 1 TO 500
                QQOut("ab")
            NEXT
        }, { =>
            Assert.True(ready:SignalAndWait(10000))
            FOR VAR i := 1 TO 20
                Redirect(textOutput, IIF(i % 2 == 0, SELF:first, SELF:second), TRUE)
                QQOut("ab")
            NEXT
        })
        Redirect(textOutput, "")
        VAR output := System.IO.File.ReadAllText(SELF:first) + System.IO.File.ReadAllText(SELF:second)
        Assert.Equal(1040, output:Length)
        Assert.Empty(output:Replace("ab", ""))
    RETURN

END CLASS
END NAMESPACE

