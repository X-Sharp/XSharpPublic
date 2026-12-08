// dialect: Core
FUNCTION Load(cName AS STRING) AS STRING
    LOCAL cResult AS STRING
    LOCAL FUNCTION Clean(c AS STRING) AS STRING
        LOCAL cTrim := c:Trim() AS STRING
        FOREACH VAR ch IN cTrim
            NOP
        NEXT
        RETURN cTrim
    END FUNCTION
    cResult := Clean(cName)
    RETURN cResult
END FUNCTION

FUNCTION Make() AS OBJECT
    LOCAL FUNCTION Create<T>(x AS T) AS T WHERE T IS NEW()
        RETURN x
    END FUNCTION
    RETURN Create(1)

BEGIN NAMESPACE Fixture.Locals
    CLASS Holder
        METHOD Run() AS INT
            LOCAL FUNCTION Twice(n AS INT) AS INT
                RETURN n * 2
            END FUNCTION
            RETURN Twice(1)
        METHOD Stop() AS VOID
            RETURN
    END CLASS
END NAMESPACE

FUNCTION Tail(n AS INT) AS INT
    LOCAL nTotal := n AS INT
    LOCAL PROCEDURE Accumulate(m AS INT)
        LOCAL nStep := m AS INT
        nTotal += nStep
    END PROCEDURE
    Accumulate(1)
    RETURN nTotal
