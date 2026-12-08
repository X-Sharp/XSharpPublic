// dialect: VO
// W5 Task 7 (decision D2 a+): UDC lines checked against the first match words of the #command / #translate rules
#command GETSTATE <t> <s> => RETURN RuntimeState.GetValue<<t>>(<s>)
#command PROPERTY <n> AS <t> GETSET <v> => PRIVATE <v> AS <t>
#xtranslate WITH <expr> {<v1>[, <vN>]} => {<expr>:<v1> [, <expr>:<vN>]}

FUNCTION Start() AS VOID
    LOCAL cVar AS STRING
    LOCAL arr AS ARRAY
    SET DELETED ON
    COUNT TO n FOR lActive
    TEXT TO cVar
    some text (
    ENDTEXT
    arr := WITH Example() {A, B}
    ? cVar
    RETURN

FUNCTION GetCpu() AS DWORD
    GETSTATE DWORD Set.Cpu

FUNCTION Unknown() AS VOID
    LOCAL n AS INT
    FOOBAR x y
    n := 1
    RETURN

CLASS TestClass
    PROPERTY testprop2 AS INT GETSET _n2
    CONSTRUCTOR()
        RETURN
END CLASS

FUNCTION Example() AS TestClass
    RETURN TestClass{}

PROCEDURE CopyStructure()
    COPY STRUCTURE TO x FIELDS a
    RETURN
