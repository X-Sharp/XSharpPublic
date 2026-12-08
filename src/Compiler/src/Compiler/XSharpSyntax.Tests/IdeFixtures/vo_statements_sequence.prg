// dialect: VO
FUNCTION Guarded(cFile AS STRING) AS LOGIC
    LOCAL lOk AS LOGIC
    LOCAL oErr AS USUAL
    BEGIN SEQUENCE
        lOk := File(cFile)
    RECOVER USING oErr
        lOk := FALSE
    END SEQUENCE
    BEGIN SEQUENCE
        lOk := !lOk
    FINALLY
        lOk := TRUE
    END
    BEGIN SEQUENCE
        BREAK
    END SEQUENCE
    RETURN lOk

FUNCTION Looping(n AS INT) AS INT
    LOCAL i, total AS INT
    FOR i := 1 TO n
        BEGIN SEQUENCE
            total += i
        RECOVER
            EXIT
        END
    NEXT
    REPEAT
        total--
        IF total > 100
            LOOP
        ENDIF
    UNTIL total < 10
    RETURN total

PROCEDURE Work(x AS USUAL)
    LOCAL e AS USUAL
    BEGIN SEQUENCE
        x := x + 1
    RECOVER USING e
        x := NIL
    FINALLY
        x := e
    END SEQUENCE
    TRY
        x := 2
    CATCH ex AS Exception
        x := ex
    END TRY
    RETURN
