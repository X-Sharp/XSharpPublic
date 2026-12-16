// F009. (o.Prop) AND (x) is a logical AND, not a cast of a function call AND(x) to the type o.Prop.
// The parser looked at the token after ')' to decide between a cast and a parenthesized expression;
// the xBase operators AND, OR, XOR, .AND., .OR., .XOR. were not in its list (&& and || were).
CLASS Foo
    PROPERTY P AS LOGIC AUTO
    PROPERTY N AS INT AUTO
    METHOD Both() AS LOGIC
        LOCAL o := SELF AS Foo
        RETURN (o.P) AND (o.N = 1)
    METHOD Either() AS LOGIC
        LOCAL o := SELF AS Foo
        RETURN (o.P) OR (o.N = 1)
    METHOD BothNot() AS LOGIC
        LOCAL o := SELF AS Foo
        RETURN (o.P) AND ;
               (NOT o.N = 2) AND ;
               (o.N > 0)
    METHOD Dotted() AS LOGIC
        LOCAL o := SELF AS Foo
        RETURN (o.P) .AND. (o.N = 1) .OR. (o.N = 5)
    METHOD Twice() AS INT
        RETURN SELF:N * 2
END CLASS

FUNCTION Start() AS VOID
    LOCAL o AS Foo
    LOCAL u AS OBJECT
    LOCAL l AS LOGIC
    o = Foo{}
    o.P = .T.
    o.N = 1
    xAssert( o.Both() )
    xAssert( o.Either() )
    xAssert( o.BothNot() )
    xAssert( o.Dotted() )
    l = (o.P) AND (o.N = 2)
    xAssert( l == .F. )
    l = (o.P) OR (o.N = 2)
    xAssert( l == .T. )
    o.P = .F.
    xAssert( ! o.Both() )
    xAssert( o.Either() )
    o.N = 5
    xAssert( o.Dotted() )
    // real casts still work
    u = o
    xAssert( ((Foo) u):Twice() == 10 )
    xAssert( (INT) 7.9 == 7 )
    l = (LOGIC) .T. AND (o.N = 5)
    xAssert( l )
    RETURN

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
