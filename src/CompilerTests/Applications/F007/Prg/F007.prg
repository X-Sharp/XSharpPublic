// F007. FoxPro old style assignments whose value contains AND, OR, NOT or a comparison.
// '=' has the precedence of the relational operators, so x = a AND b is parsed as (x = a) AND b,
// x = 1 > 0 as (x = 1) > 0 and x = y = z as (x = y) = z; the statement must still assign the whole
// value to x (expected values from VFP 9, SET EXACT OFF)

FUNCTION Start() AS VOID
    LOCAL x, o, cA
    LOCAL la[3]
    PRIVATE y
    SET EXACT OFF
    x = .T. AND .F.
    xAssert( x == .F. )
    x = .F. OR .T.
    xAssert( x == .T. )
    x = .T. .AND. .T. AND .F.
    xAssert( x == .F. )
    x = 1 > 0
    xAssert( x == .T. )
    x = 2 < 1 OR 3 > 2
    xAssert( x == .T. )
    x = NOT .F. AND .T.
    xAssert( x == .T. )
    cA = "ab"
    x = cA = "a"
    xAssert( x == .T. )
    x = "a" $ "abc"
    xAssert( x == .T. )
    x = 1 + 2 * 3 >= 7
    xAssert( x == .T. )
    m.y = .T. AND .T.
    xAssert( m.y == .T. )
    o = CREATEOBJECT("Empty")
    ADDPROPERTY(o, "p", .T.)
    o.p = .T. AND .F.
    xAssert( o.p == .F. )
    la[2] = 5 > 3
    xAssert( la[2] == .T. )
    x = (1 = 1) AND .T.
    xAssert( x == .T. )
    x = 1 = 1 = .T.
    xAssert( x == .T. )
    x = .F. OR .F. OR .T. AND .F.
    xAssert( x == .F. )
    RETURN

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
