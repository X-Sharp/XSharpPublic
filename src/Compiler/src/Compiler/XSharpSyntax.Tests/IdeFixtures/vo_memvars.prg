// dialect: VO
FUNCTION Start() AS VOID
    MEMVAR a, b
    PARAMETERS p1, p2
    PRIVATE x := 1, aArr[3]
    PUBLIC cName, nCount := 0
    FIELD f1, f2 IN Customer
    FIELD f3
    LOCAL n := 1 AS INT
    ? x, n
    RETURN

FUNCTION Last() AS VOID
    field->NAME := "x"
    RETURN

CLASS Customer
    EXPORT cName AS STRING
    METHOD Load() AS VOID
        FIELD CUSTNO, NAME IN Customer
        MEMVAR m1
        LOCAL lOk AS LOGIC
        RETURN
    PRIVATE pOne
    PUBLIC pTwo := 2
    METHOD Save() AS VOID
        PRIVATE pThree
    PROPERTY Name AS STRING
        GET
            FIELD NAME
            RETURN NAME
        END GET
    END PROPERTY
END CLASS
