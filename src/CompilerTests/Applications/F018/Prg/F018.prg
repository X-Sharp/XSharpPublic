// F018. FoxPro: a procedure that changes its parameter with m.x = ..., STORE ... TO m.x, DO ... WITH m.x,
// DO ... WITH x or @m.x copies the new value back to the variable that the caller passed by reference.
// Before, only x = ... and x := ... were copied back. The values below are what VFP 9 gives.
FUNCTION Start() AS VOID
    LOCAL a
    a = 1
    DO SetA WITH a
    xAssert( a == 42 )
    a = 1
    DO SetB WITH a
    xAssert( a == 43 )
    a = 1
    =SetA(@a)
    xAssert( a == 42 )
    // passed by value: no change
    a = 1
    =SetA(a)
    xAssert( a == 1 )
    a = 1
    DO SetD WITH a
    xAssert( a == 44 )
    // the procedure passes its own parameter on, by reference
    a = 1
    DO SetE WITH a
    xAssert( a == 42 )
    a = 1
    DO SetE2 WITH a
    xAssert( a == 42 )
    a = 1
    DO SetF WITH a
    xAssert( a == 42 )
    // other local changed, or the parameter only read: no change
    a = 1
    DO SetH WITH a
    xAssert( a == 1 )
    a = 1
    DO SetI WITH a
    xAssert( a == 1 )
    a = "abc"
    DO SetJ WITH a
    xAssert( a == "abcdef" )
    RETURN

PROCEDURE SetA(x)
    m.x = 42
ENDPROC

PROCEDURE SetB
    LPARAMETERS x
    m.x = 43
ENDPROC

PROCEDURE SetD(x)
    STORE 44 TO m.x
ENDPROC

PROCEDURE SetE(x)
    DO SetA WITH m.x
ENDPROC

PROCEDURE SetE2(x)
    DO SetA WITH x
ENDPROC

PROCEDURE SetF(x)
    =SetA(@m.x)
ENDPROC

PROCEDURE SetH(x)
    LOCAL y
    m.y = 46
ENDPROC

PROCEDURE SetI(x)
    LOCAL y
    y = m.x + 1
ENDPROC

PROCEDURE SetJ(x)
    m.x = m.x + "def"
ENDPROC

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
