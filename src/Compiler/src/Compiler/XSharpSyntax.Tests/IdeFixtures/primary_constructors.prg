// dialect: Core
// OI-136: XsParser adds a constructor member for the primary-constructor parameters of a type (outside the entity list)
BEGIN NAMESPACE Fixture.Primary

    CLASS Point(X AS INT, Y AS INT)
    END CLASS

    PUBLIC SEALED CLASS Labeled(Name AS STRING, Count := 1 AS INT) INHERIT Object
        METHOD Text() AS STRING
            RETURN Name
    END CLASS

    CLASS Holder<T>(Value AS T) IMPLEMENTS IDisposable WHERE T IS CLASS
        METHOD Dispose() AS VOID
    END CLASS

    CLASS Commented(Id AS INT) // the id
    END CLASS

    CLASS NoParameters()
    END CLASS

    INTERNAL STRUCTURE Pair(A AS INT, B AS INT)
    END STRUCTURE

    RECORD Money(Amount AS DECIMAL, Currency AS STRING)
    END RECORD

END NAMESPACE
