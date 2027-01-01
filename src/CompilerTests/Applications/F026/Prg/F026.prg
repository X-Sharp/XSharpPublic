// F026. FoxPro: a class property that is declared and gets its value on separate lines, such as
//    PROTECTED Name
//    Name = "value"
// must have that initial value. Before the value was lost and the property started as NIL.
// The expected values were produced with VFP 9
USING XSharp.VFP

FUNCTION Start() AS VOID
    LOCAL o AS InitValues
    o := InitValues{}
    xAssert( o:Check() )
    xAssert( o.Pub1 == "pub1" )
    xAssert( o.Pub2 == "pub2" )
    xAssert( InitValuesChild{}:CheckChild() )
    ? "All tests passed"
RETURN

DEFINE CLASS InitValues AS Custom
    // declaration first
    PROTECTED Prot1
    Prot1 = "prot1"
    HIDDEN Hid1
    Hid1 = "hid1"
    PUBLIC Pub1
    Pub1 = "pub1"
    // value first
    Prot2 = "prot2"
    PROTECTED Prot2
    // no separate declaration
    Pub2 = "pub2"
    // more than one name, not all have a value
    PROTECTED List1, List2, List3
    List1 = "list1"
    List3 = 3
    // case insensitive
    PROTECTED mixedCase
    MIXEDCASE = "mixed"
    // expression, logic and null
    PROTECTED Expr1
    Expr1 = 2 * 21
    PROTECTED Logic1
    Logic1 = .T.
    PROTECTED Null1
    Null1 = .NULL.
    // typed
    PROTECTED Typed1 AS INT
    Typed1 = 42
    // a field
    PROTECTED FIELD Field1
    Field1 = "field1"
    // the last value is used
    PROTECTED Twice
    Twice = "first"
    Twice = "second"
    // the value is available in Init
    PROTECTED Init1
    Init1 = "class"

    PROCEDURE Init
        THIS.Init1 = THIS.Init1 + "+init"
    ENDPROC

    FUNCTION Check() AS LOGIC
        xAssert( THIS.Prot1 == "prot1" )
        xAssert( THIS.Hid1 == "hid1" )
        xAssert( THIS.Prot2 == "prot2" )
        xAssert( THIS.List1 == "list1" )
        xAssert( THIS.List3 == 3 )
        xAssert( THIS.MixedCase == "mixed" )
        xAssert( THIS.Expr1 == 42 )
        xAssert( THIS.Logic1 )
        xAssert( ISNULL(THIS.Null1) )
        xAssert( THIS.Typed1 == 42 )
        xAssert( THIS.Field1 == "field1" )
        xAssert( THIS.Twice == "second" )
        xAssert( THIS.Init1 == "class+init" )
        RETURN TRUE
    ENDFUNC
ENDDEFINE

DEFINE CLASS InitValuesChild AS InitValues
    PROTECTED Own1
    Own1 = "own1"
    FUNCTION CheckChild() AS LOGIC
        xAssert( THIS.Own1 == "own1" )
        xAssert( THIS.Prot1 == "prot1" )
        xAssert( THIS.Init1 == "class+init" )
        RETURN TRUE
    ENDFUNC
ENDDEFINE

PROC xAssert(l AS LOGIC) AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    END IF
    ? "Assertion passed"
RETURN
