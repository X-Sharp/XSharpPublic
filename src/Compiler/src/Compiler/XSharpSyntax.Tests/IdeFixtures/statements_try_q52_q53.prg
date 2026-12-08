// dialect: Core
FUNCTION Lost(n AS INT) AS INT
    IF n > 0
        n--
    ELSE
        TRY
            n := 1
        CATCH e AS Exception
            n := 2
        END TRY
    ENDIF
    FOREACH VAR c IN "ab"
        TRY
            n += 1
        CATCH x AS Exception
            n := 0
        END TRY
    NEXT
    RETURN n

CLASS OldCatch
    METHOD Bare() AS VOID
        TRY
            NOP
        CATCH TO oErr
            ? oErr
        FINALLY
            NOP
        END TRY
        RETURN
END CLASS
