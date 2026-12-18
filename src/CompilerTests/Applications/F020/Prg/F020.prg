// F020. FoxPro: like VFP, a #DEFINE is also replaced before and after a dot, and inside [ ] strings
// (as whole words; not inside ' or " strings, also not inside quotes in a [ ] string).
// Defines without a value (such as /define:DEBUG) are still not replaced next to a dot.
// The values are what VFP 9 gives.
#DEFINE REFVAR  _oRefF020
#DEFINE KEYNAME  abc
#DEFINE NUM 42
#DEFINE TWOWORDS Hello  World
#DEFINE CHAIN KEYNAME
FUNCTION Start() AS VOID
    LOCAL o
    PUBLIC REFVAR
    STORE CREATEOBJECT("Collection") TO ([REFVAR])
    xAssert( VARTYPE(_oRefF020) == "O" )
    REFVAR.ADD(1, "a")
    xAssert( REFVAR.COUNT == 1 )
    xAssert( m.REFVAR.COUNT == 1 )
    o := Foo{}
    xAssert( o.KEYNAME == "prop abc" )
    xAssert( [KEYNAME] == "abc" )
    xAssert( [the KEYNAME here] == "the abc here" )
    xAssert( [ KEYNAME ] == " abc " )
    xAssert( [xKEYNAMEx] == "xKEYNAMEx" )
    xAssert( [KEYNAME_1] == "KEYNAME_1" )
    xAssert( [KEYNAME-1] == "abc-1" )
    xAssert( [KEYNAME,KEYNAME] == "abc,abc" )
    xAssert( [a.KEYNAME] == "a.abc" )
    xAssert( [NUM] == "42" )
    xAssert( ['KEYNAME'] == "'KEYNAME'" )
    xAssert( 'x[KEYNAME]' == "x[KEYNAME]" )
    xAssert( "KEYNAME" == "KEY" + "NAME" )
    xAssert( [TWOWORDS] == "Hello  World" )
    xAssert( [CHAIN] == "abc" )
    xAssert( System.String.Concat("a", "b") == "ab" )
    RETURN

CLASS Foo
    PROPERTY abc AS STRING AUTO := "prop abc"
END CLASS

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
