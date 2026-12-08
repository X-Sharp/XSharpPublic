// dialect: VO
CLASS Customer
    EXPORT Name AS STRING

CLASS Order INHERIT Customer
    EXPORT Total AS FLOAT

METHOD Add(nAmount) CLASS Order
    SELF:Total += nAmount
    RETURN NIL

CLASS Empty

FUNCTION Report() AS VOID
    RETURN

CLASS AfterFunction
    EXPORT Flag AS LOGIC

STRUCTURE Position
    EXPORT Row AS INT
END STRUCTURE

INTERFACE IPrintable
    METHOD Print() AS VOID
END INTERFACE

ENUM Level
    Low
    High
END ENUM

CLASS Last
    EXPORT Done AS LOGIC
