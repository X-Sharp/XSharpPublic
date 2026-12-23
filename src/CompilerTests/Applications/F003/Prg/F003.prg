// F003. [..] strings that the lexer read as an index (FoxPro code, ReportOutput):
// - a #DEFINE whose value continues on the next lines with [..] strings after an operator
// - STORE [..] TO <var> (STORE[1] without a space stays an array index)

#DEFINE CAPTION_LOC   [Done: ] + ;
                      [TRANSFORM(42,"999")+ ] + ;
                      ["%"]
#DEFINE CHARS_LOC     [?*<>|]
#DEFINE LIST_LOC      "a" + [,] + [b]

FUNCTION Start() AS VOID
    LOCAL lcDelim1 AS USUAL
    LOCAL lcDelim2 AS USUAL
    LOCAL lcText AS USUAL
    LOCAL store AS USUAL
    LOCAL a[3] AS ARRAY
    xAssert( CAPTION_LOC == [Done: TRANSFORM(42,"999")+ "%"] )
    xAssert( CHARS_LOC == "?*<>|" )
    xAssert( LIST_LOC == "a,b" )
    STORE ["] TO lcDelim1
    STORE ['] TO lcDelim2
    store [x y] TO lcText
    xAssert( lcDelim1 == '"' )
    xAssert( lcDelim2 == "'" )
    xAssert( lcText == "x y" )
    a[2] := 5
    xAssert( a[2] == 5 )
    store := {1,2}
    STORE[1] := 7
    xAssert( store[1] == 7 .AND. store[2] == 2 )
    RETURN

PROC xAssert( l AS LOGIC ) AS VOID
    IF .NOT. l
        THROW Exception{ "Incorrect result in line " + System.Diagnostics.StackTrace{ TRUE }:GetFrame( 1 ):GetFileLineNumber():ToString() }
    ENDIF
    ? "Assertion passed"
