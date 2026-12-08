// dialect: Core
FUNCTION Pump(n AS INT) AS INT
    LOCAL total := 0 AS INT
    WHILE total < n
        LOCAL FUNCTION Step(m AS INT) AS INT
            RETURN m + 1
        END FUNCTION
        total := Step(total)
        IF total > 5
            LOOP
        ENDIF
        EXIT
    ENDDO
    RETURN total

CLASS Holder
    PROPERTY Amount AS INT
        GET
            LOCAL FUNCTION Seed() AS INT
                RETURN 2
            END FUNCTION
            RETURN Seed()
        END GET
    END PROPERTY

    METHOD Stop() AS VOID
        RETURN
END CLASS
