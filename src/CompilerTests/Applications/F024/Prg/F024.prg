// F024. FoxPro method calls with []: oCollection.Item[1] is the same as oCollection.Item(1).
// Late bound and typed, in an expression and as a statement. Array elements still work.
// Also: arguments of late bound calls with () or [] can have any type, not only whole numbers.
// The values are the same as in VFP 9.
USING XSharp.VFP
FUNCTION Start() AS VOID
    LateBound()
    Typed()
    TypedFox3()
    RETURN

FUNCTION LateBound() AS VOID
    LOCAL o, c, u, n
    o = CREATEOBJECT("F024Test")
    c = CREATEOBJECT("Collection")
    c.Add("a", "ka")
    c.Add("b", "kb")
    c.Add("c", "kc")
    o.oSub = c

    xAssert( o.M1[5] == 5 )
    xAssert( o.M1[5] + 1 == 6 )
    xAssert( o.M1["x"] == "x" )
    xAssert( o.M2[5,6] == "5-6/2" )
    xAssert( o.M2["a","b"] == "a-b/2" )
    xAssert( o.M3[1,2,3] == 6 )
    xAssert( c.Item[2] == "b" )
    xAssert( c.Item["kb"] == "b" )
    xAssert( c.GetKey[1] == "ka" )
    xAssert( o.oSub.Item[1] == "a" )
    xAssert( o.oSub[2] == "b" )
    xAssert( o.GetSub[1].Item[2] == "b" )
    xAssert( o.M1[c.Item[2]] == "b" )
    n = c.Item[1]
    xAssert( n == "a" )
    DO CASE
    CASE o.M1[5] == 5
        n = "case"
    ENDCASE
    xAssert( n == "case" )

    // the type of the arguments, also with ()
    u = "kb"
    xAssert( c.Item[m.u] == "b" )
    xAssert( c.Item(m.u) == "b" )
    xAssert( o.M2[1, m.u] == "1-kb/2" )
    xAssert( o.M2(1, m.u) == "1-kb/2" )
    xAssert( o.M1(c.Item(2)) == "b" )
    u = 2.5
    xAssert( o.M1[m.u] == 2.5 )
    xAssert( o.M1(m.u) == 2.5 )
    xAssert( o.M1(2.5) == 2.5 )
    u = 2
    xAssert( c.Item[m.u] == "b" )

    // by reference
    n = 5
    o.ByRef[@n]
    xAssert( n == 6 )
    u = o.ByRef[@n]
    xAssert( n == 7 )
    u = o.ByRef(@n)
    xAssert( n == 8 )

    // statements
    o.M2[5,6]
    =o.M1[5]
    c.Remove[2]
    xAssert( c.Count == 2 )
    c.Remove["kc"]
    xAssert( c.Count == 1 )
    WITH c
        .Remove[1]
    ENDWITH
    xAssert( c.Count == 0 )

    // array elements
    o.uArr = o.MakeArr()
    xAssert( o.uArr[2] == 22 )
    o.uArr[2] = 77
    xAssert( o.uArr[2] == 77 )
    o.uArr[2] += 5
    xAssert( o.uArr[2] == 82 )
    o.uArr[2] ++
    xAssert( o.uArr[2] == 83 )

    // an open cursor with the same name is not used
    LOCAL curF024
    curF024 = o
    CREATE CURSOR curF024 (M1 C(3))
    INSERT INTO curF024 VALUES ("fld")
    xAssert( curF024.M1[7] == 7 )
    USE
    RETURN

FUNCTION Typed() AS VOID
    LOCAL o AS F024Test
    LOCAL c AS Collection
    LOCAL n
    o = CREATEOBJECT("F024Test")
    c = CREATEOBJECT("Collection")
    c.Add("a", "ka")
    c.Add("b", "kb")
    xAssert( o.M1[5] == 5 )
    xAssert( o.M1["x"] == "x" )
    xAssert( o.M2[5,6] == "5-6/2" )
    xAssert( c.Item[2] == "b" )
    xAssert( TRANSFORM(c.GetKey["kb"]) == "2" )
    n = 5
    o.ByRef[@n]
    xAssert( n == 6 )
    c.Remove[1]
    xAssert( c.Count == 1 )
    o.uArr = o.MakeArr()
    o.uArr[2] = 77
    xAssert( o.uArr[2] == 77 )
    xAssert( o.CallThis(9) == 9 )
    RETURN

#pragma options("fox3", on)
FUNCTION TypedFox3() AS VOID
    LOCAL o AS F024Test
    LOCAL c AS Collection
    LOCAL u
    o = CREATEOBJECT("F024Test")
    c = CREATEOBJECT("Collection")
    c.Add("a", "ka")
    c.Add("b", "kb")
    u = o
    xAssert( o.M1[5] == 5 )
    xAssert( u.M1[5] == 5 )
    xAssert( c.Item["kb"] == "b" )
    c.Remove[1]
    xAssert( c.Count == 1 )
    o.uArr = o.MakeArr()
    xAssert( o.uArr[2] == 22 )
    xAssert( u.uArr[2] == 22 )
    RETURN
#pragma options("fox3", default)

DEFINE CLASS F024Test AS Custom
    oSub = NULL
    uArr = NULL
    FUNCTION M1(x)
        RETURN x
    FUNCTION M2(x, y)
        RETURN TRANSFORM(x) + "-" + TRANSFORM(y) + "/" + TRANSFORM(PCOUNT())
    FUNCTION M3(x, y, z)
        RETURN x + y + z
    FUNCTION ByRef(x)
        x = x + 1
        RETURN .T.
    FUNCTION GetSub(n)
        RETURN THIS.oSub
    FUNCTION CallThis(n)
        RETURN THIS.M1[n]
    FUNCTION MakeArr()
        LOCAL ARRAY a[3]
        a[2] = 22
        RETURN a
ENDDEFINE

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
