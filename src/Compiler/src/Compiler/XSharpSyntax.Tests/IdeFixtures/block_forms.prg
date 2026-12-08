// dialect: Core
#region Forms
FUNCTION BlockForms(n AS INT) AS INT
    LOCAL total := 0 AS INT
    IF n > 1
        total := 1
    END IF
    IF n > 2
        total := 2
    ELSE
        total := 3
    END
    DO WHILE total < 100
        IF total == 5
            EXIT
        ENDIF
        total += 1
        LOOP
    END DO
    WHILE total < 200
        total += 1
    END WHILE
    FOR i := 1 TO n
        total += i
    NEXT i
    FOREACH c AS CHAR IN "abc"
        total += (INT) c
    NEXT
    DO CASE
    CASE n == 1
        total := 0
    OTHERWISE
        total := 2
    END CASE
#ifndef NOTDEFINED
    total += 1
#else
    total += 2
#endif
#if 1
    total += 3
#endif
    RETURN total
#endregion
