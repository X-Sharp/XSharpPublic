// dialect: Core
FUNCTION Blocks(n AS INT) AS INT
    LOCAL total := 0 AS INT
    IF n > 10
        total := 1
    ELSEIF n > 5
        total := 2
    ELSE
        total := 3
    ENDIF
    DO WHILE total < 100
        total += n
    ENDDO
    FOR VAR i := 1 TO n
        total += i
    NEXT
    FOREACH VAR c IN "abc"
        total += (INT) c
    NEXT
    DO CASE
    CASE n == 1
        total := 0
    CASE n == 2
        total := 1
    OTHERWISE
        total := 2
    ENDCASE
    RETURN total
