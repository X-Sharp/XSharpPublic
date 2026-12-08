// dialect: VO
GLOBAL gCount AS INT
DEFINE MAX_ITEMS := 100

_DLL FUNCTION GetTickCount() AS DWORD PASCAL:KERNEL32.GetTickCount

VOSTRUCT Point
    MEMBER x AS INT
    MEMBER y AS INT

UNION Value
    MEMBER n AS INT
    MEMBER r AS REAL8

CLASS Customer
    EXPORT cName AS STRING

METHOD Init(cName) CLASS Customer
    SELF:cName := cName
    RETURN SELF

ACCESS Name CLASS Customer
    RETURN SELF:cName

ASSIGN Name(cValue) CLASS Customer
    SELF:cName := cValue

FUNCTION Start() AS VOID
    LOCAL o AS Customer
    o := Customer{"x"}
    RETURN
