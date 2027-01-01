// F011. FoxPro EXIT inside TRY or CATCH leaves the TRY structure (FINALLY runs), not the enclosing loop, like VFP 9.
// Before: without a loop around it did not compile (XS0139); with a loop around it left the loop.
// Expected traces were produced with VFP 9.
GLOBAL cTrace AS STRING

FUNCTION Start() AS VOID
    LOCAL i AS INT
    // 1: EXIT in CATCH, no loop
    cTrace := ""
    TRY
        W("try")
        THROW Exception{"boom"}
    CATCH
        W("catch")
        EXIT
        W("not reached")
    FINALLY
        W("finally")
    ENDTRY
    W("after")
    xAssert( cTrace == "try,catch,finally,after," )
    // 2: EXIT in TRY body, no loop
    cTrace := ""
    TRY
        W("try")
        EXIT
        W("not reached")
    CATCH
        W("catch")
    FINALLY
        W("finally")
    ENDTRY
    W("after")
    xAssert( cTrace == "try,finally,after," )
    // 3: TRY inside a FOR loop: EXIT leaves the TRY, the loop goes on
    cTrace := ""
    FOR i := 1 TO 3
        TRY
            IF i == 2
                EXIT
            ENDIF
            W("t" + i:ToString())
        FINALLY
            W("f" + i:ToString())
        ENDTRY
        W("e" + i:ToString())
    NEXT
    xAssert( cTrace == "t1,f1,e1,f2,e2,t3,f3,e3," )
    xAssert( i == 4 )
    // 4: EXIT in CATCH inside a FOR loop
    cTrace := ""
    FOR i := 1 TO 3
        TRY
            IF i == 2
                THROW Exception{"boom"}
            ENDIF
            W("t" + i:ToString())
        CATCH
            W("c" + i:ToString())
            EXIT
        END TRY
        W("e" + i:ToString())
    NEXT
    xAssert( cTrace == "t1,e1,c2,e2,t3,e3," )
    // 5: a loop inside TRY: EXIT leaves the loop (unchanged)
    cTrace := ""
    TRY
        FOR i := 1 TO 3
            IF i == 2
                EXIT
            ENDIF
            W("l" + i:ToString())
        NEXT
        W("after loop")
    CATCH
        W("catch")
    ENDTRY
    xAssert( cTrace == "l1,after loop," )
    // 6: nested TRY: EXIT leaves the inner one only
    cTrace := ""
    TRY
        TRY
            W("inner")
            EXIT
        FINALLY
            W("inner finally")
        ENDTRY
        W("after inner")
    FINALLY
        W("outer finally")
    ENDTRY
    xAssert( cTrace == "inner,inner finally,after inner,outer finally," )
    // 7: DO WHILE inside TRY inside FOR
    cTrace := ""
    FOR i := 1 TO 2
        TRY
            DO WHILE .T.
                W("w" + i:ToString())
                EXIT
            ENDDO
            W("a" + i:ToString())
            EXIT
        CATCH
            W("catch")
        ENDTRY
        W("e" + i:ToString())
    NEXT
    xAssert( cTrace == "w1,a1,e1,w2,a2,e2," )
    xAssert( i == 3 )
    RETURN

PROCEDURE W(c AS STRING) AS VOID
    cTrace += c + ","
RETURN

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
