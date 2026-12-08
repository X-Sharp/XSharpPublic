// dialect: Core
// OI-130 Q83: XsParser clears its block stack at every entity start and end (XsParser.prg:329, :360), so the blocks open
// around a LOCAL FUNCTION lose their later children. Q14c: FOR LOCAL opens no block, so its LOOP is a child of the
// enclosing DO WHILE.
CLASS Holder
    METHOD Run(aItems AS ARRAY) AS LOGIC
        LOCAL lOk := TRUE AS LOGIC
        TRY
            IF ALen(aItems) > 0
                LOCAL FUNCTION IsEmpty(u AS USUAL) AS LOGIC
                    RETURN u == NIL
                END FUNCTION
                lOk := ! IsEmpty(aItems[1])
            ELSE
                lOk := FALSE
            ENDIF
        CATCH e AS Exception
            lOk := FALSE
        END TRY
        FOREACH VAR u IN aItems
            LOCAL FUNCTION Show(x AS USUAL) AS VOID
                ? x
            END FUNCTION
            Show(u)
        NEXT
        RETURN lOk

    METHOD Count(n AS INT) AS INT
        LOCAL nTotal := 0 AS INT
        DO WHILE n > 0
            FOR LOCAL i := 1 AS INT UPTO n
                IF i == 2
                    LOOP
                ENDIF
                nTotal += i
            NEXT
            n -= 1
        ENDDO
        RETURN nTotal
END CLASS
