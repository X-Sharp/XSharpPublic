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
END NAMESPACE
