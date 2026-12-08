// dialect: VO
FUNCTION Helper(n AS INT) AS INT
    LOCAL FUNCTION Half(m AS INT) AS INT
        RETURN m / 2
    END FUNCTION
    RETURN Half(n)

CLASS Box
    EXPORT nWidth AS INT

METHOD Volume() AS INT CLASS Box
    LOCAL FUNCTION Cube(n AS INT) AS INT
        RETURN n * n * n
    END FUNCTION
    RETURN Cube(SELF:nWidth)

METHOD Area() AS INT CLASS Box
    LOCAL nResult AS INT
    LOCAL FUNCTION Square(n AS INT) AS INT
        IF n < 0
            RETURN 0
        ENDIF
        RETURN n * n
    END FUNCTION
    nResult := Square(SELF:nWidth)
    RETURN nResult

METHOD Describe() AS STRING CLASS Box
    LOCAL PROCEDURE Trace(c AS STRING)
        ? c
    END PROCEDURE
    Trace("describe")
    RETURN "box"

METHOD Width() AS INT CLASS Box
    RETURN SELF:nWidth

FUNCTION Report(o AS Box) AS VOID
    ? o:Width()
    RETURN
