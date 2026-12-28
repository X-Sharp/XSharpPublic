USING System
USING Xunit
USING XSharp
USING XSharp.Internal

BEGIN NAMESPACE XSharp.EmbeddedSql.DialectTests
PUBLIC CLASS LocalAccessTests
    [Theory, InlineData(7), InlineData(0)];
    PUBLIC METHOD CallerLocalsAndParameters(inputValue AS INT) AS VOID
        LOCAL callerValue := inputValue + 1 AS INT
        Assert.False(XSharp.MemVar.TryGet("callerValue", OUT VAR _))
        Assert.Equal(inputValue, ReadAndChangeLocal("inputValue"))
        Assert.Equal(inputValue + 1, ReadAndChangeLocal("callerValue"))
        Assert.Equal(inputValue + 1, callerValue)
        MemVarPut("callerValue", 42)
        Assert.Equal(42, callerValue)
        Assert.Equal(42, (INT)MemVarGet("callerValue"))
        Assert.False(XSharp.MemVar.TryGet("callerValue", OUT VAR _))
        RETURN

    [Fact];
    PUBLIC METHOD DisabledMemVarsHideCallerLocals() AS VOID
        LOCAL callerValue := 17 AS INT
        #pragma options("memvar", off)
        Assert.False(HasCallerValue())
        #pragma options("memvar", default)
        Assert.True(HasCallerValue())
        Assert.Equal(17, callerValue)
        RETURN

    [Fact];
    PUBLIC METHOD LocalShadowsPrivate() AS VOID
        PRIVATE callerValue := 20
        Assert.Equal(42, UpdateShadowingLocal())
        Assert.Equal(20, (INT)MemVarGet("callerValue"))
        RETURN

    [Fact];
    PUBLIC METHOD EmptyLevelInheritsOuterPrivate() AS VOID
        PRIVATE outerPrivate := 17
        VAR level := __MemVarInit()
        TRY
            Assert.False(XSharp.MemVar.PrivatesEnum(TRUE):MoveNext())
            Assert.Equal(0, XSharp.MemVar.PrivatesCount(TRUE))
            Assert.Equal(17, (INT)XSharp.MemVar.Get("outerPrivate"))
            XSharp.MemVar.Add("outerPrivate", TRUE)
            XSharp.MemVar.Put("outerPrivate", 42)
            Assert.Equal(1, XSharp.MemVar.PrivatesCount(TRUE))
            Assert.Equal(42, (INT)XSharp.MemVar.Get("OUTERPRIVATE"))
            XSharp.MemVar.Release("outerPrivate")
            Assert.Equal(17, (INT)XSharp.MemVar.Get("outerPrivate"))
        FINALLY
            __MemVarRelease(level)
        END TRY
        RETURN

    [Fact];
    PUBLIC METHOD UnusedScopePreservesParentSession() AS VOID
        VAR original := RuntimeState.DataSession
        VAR owner := SessionOwner{}
        TRY
            VAR parent := __MemVarInit(owner)
            TRY
                VAR child := __MemVarInit()
                __MemVarRelease(child)
                Assert.Same(owner:DataSession, RuntimeState.DataSession)
            FINALLY
                __MemVarRelease(parent)
            END TRY
            Assert.Same(original, RuntimeState.DataSession)
        FINALLY
            XSharp.RDD.DataSession.Close(owner:DataSession)
        END TRY
        RETURN

    [Fact];
    PUBLIC METHOD FailingCallClearsLocals() AS VOID
        LOCAL callerValue := 17 AS INT
        TRY
            FailWithLocal()
            Assert.Fail("Expected the helper to throw")
        CATCH ex AS InvalidOperationException
            Assert.Equal(callerValue:ToString(), ex:Message)
        END TRY
        Assert.False(XSharp.MemVar.TryGet("callerValue", OUT VAR _))
        RETURN

    [Fact];
    PUBLIC METHOD OnlyMarkedOverloadSeesLocals() AS VOID
        VAR callerValue := 23
        Assert.False(HasCallerValue(1))
        Assert.True(HasCallerValue())
        Assert.False(HasCallerValue(2))
        Assert.Equal(23, callerValue)
        RETURN

    PRIVATE STATIC METHOD HasCallerValue(unused AS INT) AS LOGIC
        RETURN XSharp.MemVar.TryGet("callerValue", OUT VAR _)

    [Fact];
    PUBLIC METHOD LiveWriteSurvivesFailure() AS VOID
        VAR callerValue := 17
        TRY
            WriteAndFail({ => callerValue })
            Assert.Fail("Expected the helper to throw")
        CATCH ex AS InvalidOperationException
            Assert.Equal("42", ex:Message)
        END TRY
        Assert.Equal(42, callerValue)
        Assert.False(XSharp.MemVar.TryGet("callerValue", OUT VAR _))
        RETURN

    [NeedsAccessToLocals(TRUE)];
    PRIVATE STATIC METHOD WriteAndFail(readBack AS Func<INT>) AS VOID
        XSharp.MemVar.Put("CALLERVALUE", 42)
        THROW InvalidOperationException{readBack():ToString()}

    [Fact];
    PUBLIC METHOD NestedCallerRestoresOuterScope() AS VOID
        LOCAL callerValue := 5 AS INT
        CheckNested()
        Assert.Equal(7, callerValue)
        RETURN

    [NeedsAccessToLocals(TRUE)];
    PRIVATE STATIC METHOD CheckNested() AS VOID
        LOCAL callerValue := 99 AS INT
        Assert.Equal(5, (INT)XSharp.MemVar.Get("callerValue"))
        Assert.Equal(99, ReadAndChangeLocal("callerValue"))
        Assert.Equal(99, callerValue)
        Assert.Equal(5, (INT)XSharp.MemVar.Get("callerValue"))
        XSharp.MemVar.Put("callerValue", 7)
        RETURN

    [Fact];
    PUBLIC METHOD MarkedCallInExpressionLambda() AS VOID
        LOCAL callerValue := 17 AS INT
        LOCAL readBack AS Func<USUAL>
        readBack := { => MemVarGet("callerValue") }
        Assert.Equal(callerValue, (INT)readBack())
        callerValue := 23
        Assert.Equal(callerValue, (INT)readBack())
        RETURN

    [Fact];
    PUBLIC METHOD SharedLayoutKeepsInvocationsIndependent() AS VOID
        System.Threading.Tasks.Parallel.For(0, 32, { n AS INT => CheckInvocation(n, 2) })
        RETURN

    PRIVATE STATIC METHOD CheckInvocation(seed AS INT, depth AS INT) AS VOID
        LOCAL callerValue := seed AS INT
        MemVarPut("callerValue", seed + depth)
        IF depth > 0
            CheckInvocation(seed + 10, depth - 1)
        ENDIF
        Assert.Equal(seed + depth, (INT)MemVarGet("CALLERVALUE"))
        Assert.Equal(seed + depth, callerValue)
        RETURN

    [Fact];
    PUBLIC METHOD LiveLoopAndReceiver() AS VOID
        LOCAL callerValue := 1 AS INT
        FOR VAR indexValue := 1 TO 3
            Assert.Equal(indexValue, (INT)MemVarGet("indexValue"))
            MemVarPut("callerValue", callerValue + indexValue)
        NEXT
        Assert.Equal(7, callerValue)
        Assert.Same(SELF, (OBJECT)MemVarGet("THIS"))
        Assert.Same(SELF, (OBJECT)MemVarGet("SELF"))
        RETURN

    [Fact];
    PUBLIC METHOD RefParameterUsesSnapshot() AS VOID
        LOCAL inputValue := 1 AS INT
        WithReference(REF inputValue)
        Assert.Equal(42, inputValue)
        RETURN

    PRIVATE STATIC METHOD WithReference(inputValue REF INT) AS VOID
        LOCAL callerValue := 17 AS INT
        TRY
            WriteAndFail({ => callerValue })
            Assert.Fail("Expected the helper to throw")
        CATCH ex AS InvalidOperationException
            Assert.Equal("17", ex:Message)
        END TRY
        Assert.Equal(17, callerValue)
        MemVarPut("inputValue", 42)
        RETURN

    [Fact];
    PUBLIC METHOD CallbackChangesAreVisibleByName() AS VOID
        LOCAL callerValue := 17 AS INT
        ChangeDuringRead({ => callerValue := 23 })
        Assert.Equal(23, callerValue)
        RETURN

    [NeedsAccessToLocals(FALSE)];
    PRIVATE STATIC METHOD ChangeDuringRead(change AS Action) AS VOID
        Assert.Equal(17, (INT)XSharp.MemVar.Get("callerValue"))
        change()
        Assert.Equal(23, (INT)XSharp.MemVar.Get("callerValue"))
        RETURN

    PRIVATE STATIC METHOD UpdateShadowingLocal() AS INT
        LOCAL callerValue := 17 AS INT
        Assert.Equal(17, (INT)MemVarGet("callerValue"))
        MemVarPut("callerValue", 42)
        RETURN callerValue

    [NeedsAccessToLocals(FALSE)];
    PRIVATE STATIC METHOD HasCallerValue() AS LOGIC
        RETURN XSharp.MemVar.TryGet("callerValue", OUT VAR _)

    [NeedsAccessToLocals(FALSE)];
    PRIVATE STATIC METHOD ReadAndChangeLocal(variableName AS STRING) AS INT
        Assert.True(XSharp.MemVar.TryGet(variableName, OUT VAR original))
        XSharp.MemVar.Put(variableName, -1)
        Assert.Equal(-1, (INT)XSharp.MemVar.Get(variableName))
        RETURN (INT)original

    [NeedsAccessToLocals(FALSE)];
    PRIVATE STATIC METHOD FailWithLocal() AS VOID
        Assert.True(XSharp.MemVar.TryGet("callerValue", OUT VAR value))
        THROW InvalidOperationException{value:ToString()}
END CLASS

INTERNAL SEALED CLASS SessionOwner IMPLEMENTS XSharp.IDataSession
    PUBLIC PROPERTY DataSession AS XSharp.RDD.DataSession AUTO := XSharp.RDD.DataSession{"Local access test"}
END CLASS
END NAMESPACE
