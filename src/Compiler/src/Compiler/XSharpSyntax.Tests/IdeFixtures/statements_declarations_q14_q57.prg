// dialect: Core
FUNCTION Counters(n AS INT) AS INT
    LOCAL total := 0 AS INT
    FOR LOCAL a := 1 AS INT UPTO 10
        total += a
    NEXT
    FOR IMPLIED d := 1 TO n STEP 2
        total += d
    NEXT
    FOR LOCAL e := n DOWNTO 1
        total -= e
    NEXT
    FOR LOCAL IMPLIED h := 1 TO n
        total += h
    NEXT
    RETURN total

FUNCTION Negated(o AS OBJECT) AS INT
    IF o IS NOT System.IO.StringReader VAR r
        RETURN 0
    ENDIF
    RETURN r:Peek()

CLASS Counter
    PRIVATE _n AS INT

    METHOD Run() AS VOID
        FOR LOCAL p := 0 AS INT UPTO 3
            _n += p
        NEXT
        RETURN
END CLASS
