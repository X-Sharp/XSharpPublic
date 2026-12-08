// dialect: VO
CLASS Customer
    EXPORT Name AS STRING
    PROTECT nId AS INT
    DELEGATE Notify(c AS Customer) AS VOID
    EXPORT Flag AS LOGIC

METHOD Init(cName) CLASS Customer
    SELF:Name := cName
    RETURN SELF

ACCESS Id CLASS Customer
    RETURN SELF:nId

FUNCTION Report() AS VOID
    RETURN
