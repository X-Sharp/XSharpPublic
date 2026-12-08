// dialect: VO
VOSTRUCT Foo
    MEMBER n AS INT

FUNCTION UseLocals() AS VOID
    LOCAL x AS INT
    LOCAL y IS Foo
    VAR z := 1
    LOCAL a[10]
    LOCAL i := 1, j := 2 AS INT
    LOCAL s1, s2 AS STRING
    x := z + i + j
    RETURN

CLASS Holder
    METHOD Work() AS INT
        LOCAL total := 0 AS INT
        VAR text := "abc"
        RETURN total + text:Length
END CLASS
