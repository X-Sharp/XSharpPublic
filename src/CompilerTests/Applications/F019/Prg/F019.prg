// F019. FoxPro: PARAMETERS() returns the number of parameters passed to the routine, like PCOUNT().
// In a routine without the CLIPPER calling convention it is the number of declared parameters (0 for FUNCTION f()).
// Before, the runtime function PARAMETERS() was called, which is not supported and returns NIL.
// The values are what VFP 9 gives.
FUNCTION Start() AS VOID
    LOCAL o
    xAssert( P0() == 0 )
    xAssert( P2(1, 2) == 2 )
    xAssert( P5(1, 2, 3) == 3 )
    xAssert( PLp(1, 2) == 2 )
    xAssert( PStmt(1, 2) == 2 )
    xAssert( plower(1) == 1 )
    xAssert( PSpace(1, 2) == 2 )
    xAssert( PTyped(1, 2) == 2 )
    o = Foo{}
    xAssert( o.M(1) == 1 )
    xAssert( o.T(5, 6) == 2 )
    RETURN

FUNCTION P0()
RETURN PARAMETERS()

FUNCTION P2(a, b)
RETURN PARAMETERS()

FUNCTION P5(a, b, c, d, e)
RETURN PARAMETERS()

FUNCTION PLp
LPARAMETERS a, b, c
RETURN PARAMETERS()

FUNCTION PStmt
PARAMETERS a, b, c
RETURN PARAMETERS()

FUNCTION plower(a)
RETURN parameters()

FUNCTION PSpace(a, b, c)
RETURN PARAMETERS ( )

FUNCTION PTyped(a AS INT, b AS INT) AS INT
RETURN PARAMETERS()

CLASS Foo
    METHOD M(a, b) AS USUAL CLIPPER
        RETURN PARAMETERS()
    METHOD T(a AS INT, b AS INT) AS INT
        RETURN PARAMETERS()
END CLASS

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
