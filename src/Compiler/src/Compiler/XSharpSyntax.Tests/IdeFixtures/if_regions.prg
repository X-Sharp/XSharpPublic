// dialect: Core
#define USE_NEW

#ifdef NOTDEFINED
FUNCTION Pick(a AS INT) AS INT
#else
FUNCTION Pick() AS INT
#endif
    RETURN 1

CLASS Shape
    PROPERTY Name AS STRING AUTO
#ifdef NOTDEFINED
    METHOD Hidden() AS VOID
        RETURN
#endif
#ifdef USE_NEW
    METHOD Shown() AS INT
        RETURN 2
#endif
END CLASS

FUNCTION Compute() AS INT
    LOCAL total AS INT
#ifdef NOTDEFINED
    LOCAL unused AS STRING
    unused := "x"
#else
    total := 3
#endif
    IF total > 0
        RETURN total
    ENDIF
    RETURN 0
