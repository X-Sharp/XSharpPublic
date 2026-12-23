// F010. FoxPro CATCH TO x when x already exists (LOCAL, typed LOCAL, PRIVATE, with or without M.):
// the exception is stored in that variable, which keeps it after ENDTRY, like in VFP.
// Before, catch (Exception x) declared a second x: XS0136. An undeclared x is still declared by the CATCH.
FUNCTION Start() AS VOID
    LOCAL m.err AS USUAL
    LOCAL oPlain
    LOCAL oTyped AS Exception
    PRIVATE pErr
    TRY
        THROW Exception{"one"}
    CATCH TO m.err
        xAssert( m.err.Message == "one" )
    ENDTRY
    xAssert( m.err.Message == "one" )
    // declared with M., used without
    TRY
        THROW Exception{"two"}
    CATCH TO err
        xAssert( err.Message == "two" )
    ENDTRY
    xAssert( m.err.Message == "two" )
    // declared without M., used with
    TRY
        THROW Exception{"three"}
    CATCH TO m.oPlain
        xAssert( oPlain.Message == "three" )
    ENDTRY
    xAssert( oPlain.Message == "three" )
    TRY
        THROW Exception{"typed"}
    CATCH TO oTyped
        xAssert( oTyped:Message == "typed" )
    ENDTRY
    xAssert( oTyped:Message == "typed" )
    TRY
        THROW Exception{"private"}
    CATCH TO pErr
        xAssert( pErr.Message == "private" )
    ENDTRY
    xAssert( pErr.Message == "private" )
    // not declared: declared by the CATCH, as before
    TRY
        THROW Exception{"new"}
    CATCH TO oNew
        xAssert( oNew.Message == "new" )
    ENDTRY
    // nested blocks with the same variable
    TRY
        TRY
            THROW Exception{"inner"}
        CATCH TO m.err
            xAssert( m.err.Message == "inner" )
            THROW Exception{"outer"}
        ENDTRY
    CATCH TO m.err
        xAssert( m.err.Message == "outer" )
    ENDTRY
    xAssert( m.err.Message == "outer" )
    RETURN

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
