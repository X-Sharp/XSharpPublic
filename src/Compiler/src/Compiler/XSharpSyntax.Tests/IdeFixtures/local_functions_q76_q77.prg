// dialect: Core
CLASS Holder
    METHOD Plain() AS INT
        LOCAL FUNCTION Once() AS INT
            RETURN 1
        END FUNCTION
        RETURN Once()
    METHOD @@Exit() AS INT
        LOCAL FUNCTION Twice(n AS INT) AS INT
            RETURN n * 2
        END FUNCTION
        RETURN Twice(1)
    PROPERTY Value AS INT
        GET
            LOCAL FUNCTION Seed() AS INT
                RETURN 2
            END FUNCTION
            RETURN Seed()
        END GET
    END PROPERTY
    EXPORT cName AS STRING
END CLASS

FUNCTION Deep() AS INT
    LOCAL FUNCTION One() AS INT
        LOCAL FUNCTION Two() AS INT
            LOCAL FUNCTION Three() AS INT
                RETURN 3
            END FUNCTION
            RETURN Three()
        END FUNCTION
        RETURN Two()
    END FUNCTION
    RETURN One()

FUNCTION Shallow() AS INT
    LOCAL FUNCTION First() AS INT
        LOCAL FUNCTION Second() AS INT
            RETURN 2
        END FUNCTION
        RETURN Second()
    END FUNCTION
    RETURN First()

FUNCTION After() AS VOID
    RETURN
