// dialect: Core
USING System.Collections.Generic

FUNCTION Jumps(n AS INT) AS INT
    LOCAL total := 0 AS INT
    FOR VAR i := 1 TO n
        IF i == 2
            LOOP
        ENDIF
        IF i == 5
            EXIT
        ENDIF
        total += i
    NEXT
    DO WHILE TRUE
        DO CASE
        CASE total > 100
            EXIT
        OTHERWISE
            LOOP
        ENDCASE
        FOREACH VAR c IN "abc"
            IF c == 'b'
                LOOP
            ENDIF
            EXIT
        NEXT
        EXIT
    ENDDO
    EXIT
    RETURN total

FUNCTION Outputs(oErr AS OBJECT) AS VOID
    ? "start", 1
    ?? "x"
    ?
    NOP
    NOP()
    BREAK
    BREAK oErr
    THROW
    THROW Exception{"x"}
    RETURN

CLASS Walker
    METHOD Items(n AS INT) AS IEnumerable<INT>
        FOR VAR i := 1 TO n
            YIELD RETURN i
            IF i == 2
                YIELD BREAK
            ENDIF
            YIELD EXIT
        NEXT
        YIELD RETURN
        RETURN NULL

    METHOD Run() AS VOID
        DO WHILE TRUE
            ? "tick"
            WHILE FALSE
                LOOP
            END
            EXIT
        ENDDO
        NOP
        THROW Exception{"stop"}

    METHOD Fail(e AS Exception) AS VOID
        ? e:Message
        THROW e
END CLASS
