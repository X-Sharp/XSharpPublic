USING System.Text
USING Xunit

BEGIN NAMESPACE XSharp.VFP.Tests

CLASS FoxFieldResolutionTests
    #pragma options("fox3", on)
    #pragma options("undeclared", on)

    [Fact];
    METHOD LocalReads() AS VOID
        RunInEmbeddedSqlScope({ =>
            LOCAL qty := 10 AS INT64
            LOCAL bonus := "local"
            CREATE CURSOR fieldrows (qty I, bonus I NULL)
            INSERT INTO fieldrows VALUES (20, .NULL.)
            Assert.Equal((INT64)20, FoxFieldResolutionTests.TypedRead(qty))
            Assert.Equal((INT64)10, m.qty)
            Assert.True(IsNull(bonus))
            Assert.Equal("local", (STRING)m.bonus)
            INSERT INTO fieldrows VALUES (30, 40)
            GO BOTTOM
            Assert.Equal(40, (INT)bonus)
            CREATE CURSOR otherrows (other I)
            Assert.Equal((INT64)10, FoxFieldResolutionTests.TypedRead(qty))
            Assert.Equal("local", (STRING)bonus)
        }, FALSE)

    // The field's I value must be converted to the declared INT64 before overload selection.
    PRIVATE STATIC METHOD TypedRead(arg AS INT64) AS INT64 => arg
    PRIVATE STATIC METHOD TypedRead(arg AS USUAL) AS INT64 => -1

    [Fact];
    METHOD RoutineParameters() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR fieldrows (qty I)
            INSERT INTO fieldrows VALUES (20)
            SELF:CheckParameter(11)
            SELF:CheckLParameter(12)
            SELF:CheckPrivateParameter(13)
        }, FALSE)

    PRIVATE METHOD CheckParameter(qty AS INT) AS VOID
        Assert.Equal(20, qty)
        Assert.Equal(11, m.qty)
        qty := qty + 1
        Assert.Equal(21, m.qty)
        Assert.Equal(20, qty)

    PRIVATE METHOD CheckLParameter()
        LPARAMETERS qty
        Assert.Equal(20, (INT)qty)
        Assert.Equal(12, (INT)m.qty)
        RETURN NIL

    PRIVATE METHOD CheckPrivateParameter()
        PARAMETERS qty
        Assert.Equal(20, (INT)qty)
        Assert.Equal(13, (INT)m.qty)
        qty := qty + 2
        Assert.Equal(22, (INT)m.qty)
        Assert.Equal(20, (INT)qty)
        RETURN NIL

    [Fact];
    METHOD CapturedLocalFollowsSelectedArea() AS VOID
        RunInEmbeddedSqlScope({ =>
            LOCAL qty := 10 AS INT
            VAR marker := 4
            LOCAL readRow := {|delta| qty + marker + delta } AS CODEBLOCK
            CREATE CURSOR firstrows (qty I, marker I, delta I)
            INSERT INTO firstrows VALUES (20, 60, 70)
            Assert.Equal(27, (INT)Eval(readRow, 3))
            CREATE CURSOR nextrows (qty I)
            INSERT INTO nextrows VALUES (40)
            Assert.Equal(47, (INT)Eval(readRow, 3))
            SELECT 0
            Assert.Equal(17, (INT)Eval(readRow, 3))
            SELECT firstrows
            Assert.Equal(27, (INT)Eval(readRow, 3))
        }, FALSE)

    [Fact];
    METHOD LocalWriteTargets() AS VOID
        RunInEmbeddedSqlScope({ =>
            LOCAL qty := 10 AS INT
            CREATE CURSOR fieldrows (qty I)
            INSERT INTO fieldrows VALUES (20)
            qty := qty + 1
            Assert.Equal(21, m.qty)
            STORE qty + 2 TO qty
            Assert.Equal(22, m.qty)
            FoxFieldResolutionTests.Increment(REF qty)
            Assert.Equal(23, m.qty)
            #pragma options("vo7", on)
            #pragma warnings (9071, off)
            FoxFieldResolutionTests.Increment(qty)
            #pragma warnings (9071, default)
            #pragma options("vo7", default)
            Assert.Equal(24, m.qty)
            Assert.Equal(20, (INT)FieldGet(1))
        }, FALSE)

    PRIVATE STATIC METHOD Increment(arg REF INT) AS VOID
        arg := arg + 1

    [Fact];
    METHOD ExplicitAccessAndReceivers() AS VOID
        RunInEmbeddedSqlScope({ =>
            LOCAL srcrows := StringBuilder{"local"} AS StringBuilder
            LOCAL qty := 1 AS INT
            LOCAL ARRAY values[2]
            values[1] := "local"
            values[2] := "field"
            CREATE CURSOR srcrows (length I, srcrows I, qty I, values I)
            INSERT INTO srcrows VALUES (20, 70, 2, 80)
            Assert.Equal(20, (INT)srcrows.Length)
            Assert.Equal(5, (INT)srcrows:Length)
            Assert.Equal(5, (INT)m.srcrows.Length)
            Assert.Equal("field", (STRING)values[qty])
            Assert.Equal("local", (STRING)values(m.qty))
            Assert.Equal("qty", NameOf(qty))
            qty += 4
            qty++
            Assert.Equal(6, m.qty)
            VAR visits := 0
            FOR qty := 1 TO 3
                visits++
                Assert.Equal(2, qty)
                Assert.True(visits <= 3)
            NEXT
            Assert.Equal(3, visits)
            Assert.Equal(4, m.qty)
            Assert.Equal(2, (INT)srcrows->qty)
        }, FALSE)

    #pragma warnings (9073, off) // Deliberately undeclared variables
    [Fact];
    METHOD UndeclaredWriteTargets() AS VOID
        RunInEmbeddedSqlScope({ =>
            FIELD declaredqty
            CREATE CURSOR fieldrows (wrqty I, declaredqty I)
            INSERT INTO fieldrows VALUES (20, 1)
            declaredqty := 2
            Assert.Equal(2, (INT)FieldGet(2))
            wrqty = wrqty + 1
            Assert.Equal(20, (INT)FieldGet(1))
            Assert.Equal(21, (INT)m.wrqty)
            STORE wrqty + 2 TO wrqty
            Assert.Equal(22, (INT)m.wrqty)
            wrqty := 23
            Assert.Equal(23, (INT)m.wrqty)
            Assert.Equal(20, (INT)wrqty)
            REPLACE wrqty WITH m.wrqty
            Assert.Equal(23, (INT)FieldGet(1))
            fieldrows->wrqty := 24
            Assert.Equal(24, (INT)wrqty)
            Assert.Equal(23, (INT)m.wrqty)
            wrqty += 2
            wrqty++
            Assert.Equal(26, (INT)m.wrqty)
            FoxFieldResolutionTests.IncrementArgument(@wrqty)
            Assert.Equal(27, (INT)m.wrqty)
            Assert.Equal(24, (INT)wrqty)
            VAR visits := 0
            FOR wrqty := 1 TO 3
                visits++
                Assert.Equal(24, (INT)wrqty)
                Assert.True(visits <= 3)
            NEXT
            Assert.Equal(3, visits)
            Assert.Equal(4, (INT)m.wrqty)
            SELECT 0
            Assert.Equal(4, (INT)wrqty)
            wrqty := 25
            Assert.Equal(25, (INT)m.wrqty)
        }, FALSE)
    #pragma warnings (9073, default)

    PRIVATE STATIC METHOD IncrementArgument(arg)
        arg := arg + 1
        RETURN NIL

    #pragma options("undeclared", off)

    [Fact];
    METHOD DottedAccessWithoutUndeclared() AS VOID
        RunInEmbeddedSqlScope({ =>
            LOCAL srcrows := StringBuilder{"local"} AS StringBuilder
            VAR varrows := StringBuilder{"variable"}
            LOCAL qty := 10 AS INT
            CREATE CURSOR srcrows (length I)
            INSERT INTO srcrows VALUES (20)
            CREATE CURSOR varrows (length I, qty I)
            INSERT INTO varrows VALUES (30, 40)
            Assert.Equal(10, qty)
            Assert.Equal(20, (INT)srcrows.Length)
            Assert.Equal(5, (INT)m.srcrows.Length)
            Assert.Equal(8, varrows.Length)
            srcrows.Length := 21
            Assert.Equal(21, (INT)srcrows->length)
            Assert.Equal(5, (INT)srcrows:Length)
            USE IN srcrows
            Assert.Equal(5, (INT)srcrows.Length)
        }, FALSE)

    #pragma options("fox3", off)
    #pragma options("undeclared", on)

    [Fact];
    METHOD LocalWithoutFox3() AS VOID
        RunInEmbeddedSqlScope({ =>
            LOCAL qty := 10 AS INT
            CREATE CURSOR fieldrows (qty I, wrqty I)
            INSERT INTO fieldrows VALUES (20, 30)
            Assert.Equal(10, qty)
            #pragma warnings (9073, off)
            wrqty := 31
            Assert.Equal(31, (INT)FieldGet(2))
            #pragma warnings (9073, default)
        }, FALSE)

    #pragma options("undeclared", default)
    #pragma options("fox3", default)
END CLASS

END NAMESPACE
