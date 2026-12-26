// F025. FoxPro: warning XS9221 for an EXIT inside TRY or CATCH when there is a loop around the TRY.
// As in VFP such an EXIT leaves the TRY statement and not the loop. Code written with the C# meaning in mind expects
// that it leaves the loop. The markers at the end of the lines are checked by the test program.
FUNCTION Start() AS VOID
    xAssert( ForLoop() == "1,2,3," )
    xAssert( WhileLoop() == "1,2,3," )
    xAssert( ForEachLoop() == "1,2,3," )
    xAssert( RepeatLoop() == "1,2,3," )
    xAssert( InCatch() == "1,2,3," )
    xAssert( NestedTry() == "1,2,3," )
    xAssert( InsideIf() == "1,2,3," )
    xAssert( InLoopInCodeblock() == "1,2,3," )
    xAssert( LoopInsideTry() == "1,after," )
    xAssert( NoLoop() == "try,after," )
    xAssert( CodeblockInLoop() == "1,2,3," )
    xAssert( PragmaOff() == "1,2,3," )
    xAssert( LoopStatement() == "1,3," )
    ? "All tests passed"
RETURN

FUNCTION ForLoop() AS STRING
    LOCAL cResult := "" AS STRING
    LOCAL i AS INT
    FOR i := 1 TO 3
        cResult += i:ToString() + ","
        TRY
            EXIT        // $WARNING XS9221
        CATCH
            NOP
        END TRY
    NEXT
RETURN cResult

FUNCTION WhileLoop() AS STRING
    LOCAL cResult := "" AS STRING
    LOCAL i := 0 AS INT
    DO WHILE i < 3
        i += 1
        cResult += i:ToString() + ","
        TRY
            EXIT        // $WARNING XS9221
        CATCH
            NOP
        END TRY
    ENDDO
RETURN cResult

FUNCTION ForEachLoop() AS STRING
    LOCAL cResult := "" AS STRING
    FOREACH i AS INT IN <INT>{1, 2, 3}
        cResult += i:ToString() + ","
        TRY
            EXIT        // $WARNING XS9221
        CATCH
            NOP
        END TRY
    NEXT
RETURN cResult

FUNCTION RepeatLoop() AS STRING
    LOCAL cResult := "" AS STRING
    LOCAL i := 0 AS INT
    REPEAT
        i += 1
        cResult += i:ToString() + ","
        TRY
            EXIT        // $WARNING XS9221
        CATCH
            NOP
        END TRY
    UNTIL i == 3
RETURN cResult

FUNCTION InCatch() AS STRING
    LOCAL cResult := "" AS STRING
    LOCAL i AS INT
    FOR i := 1 TO 3
        cResult += i:ToString() + ","
        TRY
            THROW Exception{"boom"}
        CATCH
            EXIT        // $WARNING XS9221
        FINALLY
            NOP
        END TRY
    NEXT
RETURN cResult

FUNCTION NestedTry() AS STRING
    LOCAL cResult := "" AS STRING
    LOCAL i AS INT
    FOR i := 1 TO 3
        TRY
            TRY
                EXIT    // $WARNING XS9221
            CATCH
                NOP
            END TRY
            cResult += i:ToString() + ","
        CATCH
            NOP
        END TRY
    NEXT
RETURN cResult

FUNCTION InsideIf() AS STRING
    LOCAL cResult := "" AS STRING
    LOCAL i AS INT
    FOR i := 1 TO 3
        cResult += i:ToString() + ","
        IF i > 0
            TRY
                IF i > 1
                    EXIT    // $WARNING XS9221
                ENDIF
            CATCH
                NOP
            END TRY
        ENDIF
    NEXT
RETURN cResult

// the loop is in the same codeblock as the TRY
FUNCTION InLoopInCodeblock() AS STRING
    LOCAL cResult := "" AS STRING
    LOCAL oAction AS System.Action
    oAction := { =>
        LOCAL i AS INT
        FOR i := 1 TO 3
            cResult += i:ToString() + ","
            TRY
                EXIT    // $WARNING XS9221
            CATCH
                NOP
            END TRY
        NEXT
    }
    oAction:Invoke()
RETURN cResult

// The functions below must not report the warning

// EXIT leaves the loop inside the TRY
FUNCTION LoopInsideTry() AS STRING
    LOCAL cResult := "" AS STRING
    LOCAL i, j AS INT
    FOR j := 1 TO 1
        TRY
            FOR i := 1 TO 3
                cResult += i:ToString() + ","
                EXIT
            NEXT
            cResult += "after,"
        CATCH
            NOP
        END TRY
    NEXT
RETURN cResult

// no loop
FUNCTION NoLoop() AS STRING
    LOCAL cResult := "" AS STRING
    TRY
        cResult += "try,"
        IF cResult:Length > 0
            EXIT
        ENDIF
        cResult += "not reached,"
    CATCH
        NOP
    END TRY
    cResult += "after,"
RETURN cResult

// the loop is outside the codeblock
FUNCTION CodeblockInLoop() AS STRING
    LOCAL cResult := "" AS STRING
    LOCAL i AS INT
    LOCAL oAction AS System.Action
    FOR i := 1 TO 3
        oAction := { =>
            TRY
                cResult += i:ToString() + ","
                EXIT
            CATCH
                NOP
            END TRY
        }
        oAction:Invoke()
    NEXT
RETURN cResult

// the warning can be switched off
FUNCTION PragmaOff() AS STRING
    LOCAL cResult := "" AS STRING
    LOCAL i AS INT
    FOR i := 1 TO 3
        cResult += i:ToString() + ","
        TRY
            #pragma warnings(9221, off)
            EXIT
            #pragma warnings(9221, on)
        CATCH
            NOP
        END TRY
    NEXT
RETURN cResult

// LOOP inside a TRY goes to the next iteration
FUNCTION LoopStatement() AS STRING
    LOCAL cResult := "" AS STRING
    LOCAL i AS INT
    FOR i := 1 TO 3
        TRY
            IF i == 2
                LOOP
            ENDIF
            cResult += i:ToString() + ","
        CATCH
            NOP
        END TRY
    NEXT
RETURN cResult

PROC xAssert(l AS LOGIC) AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    END IF
    ? "Assertion passed"
RETURN
