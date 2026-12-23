// 997. Preprocessor, FoxPro code (VFP's reportlisteners.h):
// - a [..] string as the value of a #define was read as an index bracket: #DEFINE CHARS [?*"<>|]
// - #IF on a define whose value is another define (#DEFINE MODE RAW) did not expand RAW
#DEFINE CHARS1  [?*<>|]
#DEFINE CHARS2  [?*"<>|]
#DEFINE CHARS3  "?*<>|"
#DEFINE RAW     0
#DEFINE DOM     1
#DEFINE MODE    RAW
#DEFINE MODE2   MODE

FUNCTION Start() AS VOID
    LOCAL aIndex := {0, 0, 0} AS ARRAY
    LOCAL nMode AS INT
    xAssert( CHARS1 == "?*<>|" )
    xAssert( CHARS2 == '?*"<>|' )
    xAssert( CHARS3 == "?*<>|" )
    // brackets after a name in code are still an index
    aIndex[2] := 5
    xAssert( aIndex[2] == 5 )
    nMode := -1
#IF MODE = RAW
    nMode := 0
#ENDIF
#IF MODE = DOM
    nMode := 1
#ENDIF
    xAssert( nMode == 0 )
#IF MODE2 = DOM
    nMode := 1
#ELSE
    nMode := 2
#ENDIF
    xAssert( nMode == 2 )

PROC xAssert( l AS LOGIC ) AS VOID
    IF .NOT. l
        THROW Exception{ "Incorrect result in line " + System.Diagnostics.StackTrace{ TRUE }:GetFrame( 1 ):GetFileLineNumber():ToString() }
    ENDIF
    ? "Assertion passed"
