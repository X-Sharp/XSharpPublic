// 999. FoxPro FOR EACH: the FOXOBJECT clause (VFP 9) and an m. prefix on the loop variable
// (ReportOutput: FOR EACH m.loForm IN _SCREEN.Forms FOXOBJECT)

#pragma options("allowdot", enable)
#pragma options("memvar", enable)
#pragma options("undeclared", enable)
#pragma options("vo15", enable)

FUNCTION Start() AS VOID
    LOCAL aValues, loItem, nTotal
    aValues := {1, 2, 3}
    nTotal := 0
    FOR EACH m.loItem IN aValues FOXOBJECT
        nTotal += m.loItem
    ENDFOR
    xAssert( nTotal == 6 )
    FOR EACH loItem IN aValues foxobject
        nTotal += loItem
    NEXT
    xAssert( nTotal == 12 )
    FOR EACH M.loItem IN aValues
        nTotal += loItem
    NEXT
    xAssert( nTotal == 18 )
    FOR EACH loItem IN aValues
        nTotal += loItem
    NEXT
    xAssert( nTotal == 24 )

PROC xAssert( l AS LOGIC ) AS VOID
    IF .NOT. l
        THROW Exception{ "Incorrect result in line " + System.Diagnostics.StackTrace{ TRUE }:GetFrame( 1 ):GetFileLineNumber():ToString() }
    ENDIF
    ? "Assertion passed"
