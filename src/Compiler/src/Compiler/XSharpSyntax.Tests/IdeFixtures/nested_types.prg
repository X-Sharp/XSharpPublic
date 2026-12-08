// dialect: Core
USING System

BEGIN NAMESPACE Fixture.Nested

    CLASS Outer<T>
        PROTECT value AS T

        CLASS Inner
            EXPORT count AS INT

            CLASS Deep
                METHOD Probe() AS LOGIC
                    RETURN TRUE
            END CLASS

            METHOD Touch() AS VOID
                count++
                RETURN
        END CLASS

        STRUCTURE Pair
            EXPORT Left AS INT
            EXPORT Right AS INT
        END STRUCTURE

        INTERFACE IVisitor
            METHOD Visit(o AS Outer<T>) AS VOID
        END INTERFACE

        RECORD CLASS Snapshot
            PROPERTY Taken AS DateTime AUTO
        END RECORD

        METHOD Get() AS T
            RETURN value
    END CLASS

    CLASS Shapes.Holder
        STRUCTURE Point
            EXPORT X AS INT
        END STRUCTURE
    END CLASS

END NAMESPACE

STRUCTURE Matrix
    STRUCTURE Row
        EXPORT Cells AS INT[]
    END STRUCTURE
    EXPORT Rows AS Row[]
END STRUCTURE

CLASS Plain
    DELEGATE Callback(x AS INT) AS VOID
    EXPORT last AS INT
    ENUM Mode
        On
        Off := 2
    END ENUM
END CLASS

FUNCTION Start() AS VOID
    RETURN
