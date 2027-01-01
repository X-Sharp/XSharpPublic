// F013. FoxPro: STORE <value> TO (<cName>) evaluates the name expression at run time, like VFP 9:
// THIS.<prop>, a LOCAL, a PRIVATE, obj.prop, obj.child.prop, m.<var>; an unknown name creates a variable.
// Before: STORE x TO (lcName) assigned lcName itself, and STORE x TO ("THIS."+cProp) did not compile (XS0131).
FUNCTION Start() AS VOID
    LOCAL lnA, lcN, loO
    PRIVATE pnPriv
    lnA := 1
    pnPriv := 1
    lcN := "lnA"
    STORE 3 TO (lcN)
    xAssert( lnA == 3 .AND. lcN == "lnA" )
    STORE 4 TO ("pnPriv")
    xAssert( pnPriv == 4 )
    STORE 5 TO ("m.lnA")
    xAssert( lnA == 5 )
    STORE 6 TO ("  lnA  ")
    xAssert( lnA == 6 )
    loO := F013Test{}
    xAssert( loO:Run() == 3 )
    STORE 7 TO ("loO.nVal")
    xAssert( loO:nVal == 7 )
    STORE 8 TO ("loO.oChild.nVal")
    xAssert( loO:oChild:nVal == 8 )
    STORE 9 TO ("pnNewVar")
    xAssert( MemVarGet("pnNewVar") == 9 )
    STORE 10 TO lnA
    xAssert( lnA == 10 )
    LOCAL lOk := FALSE AS LOGIC
    TRY
        STORE 12 TO ("loO.nNoSuch")
    CATCH
        lOk := TRUE
    END TRY
    xAssert( lOk )
    RETURN

DEFINE CLASS F013Test AS XSharp.VFP.Custom
    nVal = 0
    oChild = .NULL.
    PROCEDURE Init
        This.oChild = CREATEOBJECT("Custom")
        This.oChild.AddProperty("nVal", 0)
        RETURN .T.
    ENDPROC
    PROCEDURE Run
        LOCAL lcName
        lcName = "nVal"
        STORE 3 TO ("THIS." + lcName)
        RETURN This.nVal
    ENDPROC
ENDDEFINE

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
