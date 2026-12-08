// dialect: Core
USING System

FUNCTION Twice(n AS INT) AS INT
    RETURN n * 2

PROCEDURE Hello()
    RETURN

BEGIN NAMESPACE Fixture.Entities

    CLASS Person
        PRIVATE _name AS STRING
        EXPORT Age AS INT
        STATIC PROTECT counter := 0 AS INT

        CONSTRUCTOR(name AS STRING)
            _name := name
            RETURN

        METHOD Greet() AS STRING
            RETURN "Hello " + _name

        ACCESS Name AS STRING
            RETURN _name

        ASSIGN Name(value AS STRING)
            _name := value

        PROPERTY Title AS STRING AUTO
        PROPERTY Upper AS STRING GET _name:ToUpper()
    END CLASS

END NAMESPACE
