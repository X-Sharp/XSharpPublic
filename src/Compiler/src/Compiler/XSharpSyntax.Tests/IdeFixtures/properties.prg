// dialect: Core
USING System
USING System.Collections.Generic

BEGIN NAMESPACE Fixture.Properties

    INTERFACE ITest
        PROPERTY MyProp AS INT GET
        PROPERTY Name AS STRING
            GET
            SET
        END PROPERTY
    END INTERFACE

    CLASS TestClass IMPLEMENTS ITest
        PRIVATE _p AS INT
        PRIVATE _b AS BYTE
        PRIVATE _x AS LONG
        PRIVATE _a AS List<STRING>
        PRIVATE _name AS STRING

        PROPERTY P AS INT
            GET
                LOCAL n := _p AS INT
                RETURN n
            END GET
            SET
                LOCAL old := _p AS INT
                IF value != old
                    _p := value
                ENDIF
            END SET
        END PROPERTY

        PROPERTY Arrow AS INT
            GET => _p
            SET => _p := value
        END PROPERTY

        PROPERTY SELF[i AS INT] AS STRING
            GET
                RETURN _a[i]
            END GET
            SET
                _a[i] := value
            END SET
        END PROPERTY

        PROPERTY Item(i AS INT, j AS INT) AS STRING GET _a[i + j]

        PROPERTY ITest.MyProp AS INT GET 1

        PROPERTY ITest.Name AS STRING
            GET
                RETURN _name
            END GET
            PRIVATE SET
                _name := value
            END SET
        END PROPERTY

        PROPERTY Auto1 AS STRING AUTO GET PRIVATE SET := ""

        PROPERTY Auto2 AS INT AUTO GET INIT

        PROPERTY Bits AS BYTE GET _b ;
            SET _b := value, Notify()

        PROPERTY Answer AS INT => 42

        PROPERTY Wide AS LONG GET _x SET _x := (LONG) value

        PROPERTY Started AS LOGIC
            [System.Diagnostics.DebuggerStepThrough] GET
                RETURN TRUE
            END
            INIT => _x := (LONG) value
        END

        METHOD Notify() AS VOID
            RETURN
    END CLASS

    CLASS VoStyle
        PRIVATE _v AS INT

        PROPERTY First AS INT
            GET
                RETURN _v
            SET
                FOR VAR k := 1 TO 3
                    _v := value + k
                NEXT

        METHOD Between() AS VOID
            RETURN

        PROPERTY Last AS INT
            GET
                LOCAL r := _v AS INT
                RETURN r
    END CLASS

END NAMESPACE
