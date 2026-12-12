// 996. Preprocessor: an optional token inside a repeated optional group, such as [TO] in
// SET RELATION [TO <key1> INTO <(alias1)> [, [TO] <keyn> INTO <(aliasn)>]]
// "TO a INTO b, c INTO d" only matched when the second TO was written.
#command ZRELATION [TO <key1> INTO <(alias1)> [, [TO] <keyn> INTO <(aliasn)>]] => ;
    cResult := <"key1"> + ">" + <(alias1)> [ + "," + <"keyn"> + ">" + <(aliasn)>]
#command ZOTHER X [TO <key1> INTO <(alias1)> [, [TO] <keyn> INTO <(aliasn)>]] => ;
    cResult := "X:" + <"key1"> + ">" + <(alias1)> [ + "," + <"keyn"> + ">" + <(aliasn)>]

FUNCTION Start() AS VOID
    LOCAL cResult := "" AS STRING
    ZRELATION TO a INTO flds
    xAssert( cResult == "a>flds" )
    ZRELATION TO a INTO flds, TO b INTO rels
    xAssert( cResult == "a>flds,b>rels" )
    ZRELATION TO a INTO flds, b INTO rels
    xAssert( cResult == "a>flds,b>rels" )
    ZRELATION TO a INTO flds, b INTO rels, TO c INTO x3
    xAssert( cResult == "a>flds,b>rels,c>x3" )
    ZRELATION TO a INTO flds, b INTO rels, c INTO x3
    xAssert( cResult == "a>flds,b>rels,c>x3" )
    ZOTHER X TO a INTO flds, b INTO rels
    xAssert( cResult == "X:a>flds,b>rels" )

PROC xAssert( l AS LOGIC ) AS VOID
    IF .NOT. l
        THROW Exception{ "Incorrect result in line " + System.Diagnostics.StackTrace{ TRUE }:GetFrame( 1 ):GetFileLineNumber():ToString() }
    ENDIF
    ? "Assertion passed"
