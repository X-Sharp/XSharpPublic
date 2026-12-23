// F023. FoxPro CATCH TO oErr stores a FoxPro Exception object: Class and BaseClass are "Exception", ErrorNo is the
// FoxPro error number and Details the name of the variable, class etc. The .NET exception is the InnerException.
// CATCH TO oErr WHEN also works for a variable that already exists. CATCH oErr AS Exception is the .NET exception.
// The values are the same as in VFP 9.
#pragma options("fox3", on)
FUNCTION Start() AS VOID
    LOCAL oErr, x
    TRY
        x = notHereF023 + 1
    CATCH TO oErr
        xAssert( oErr.Class == "Exception" )
        xAssert( oErr.BaseClass == "Exception" )
        xAssert( oErr.ErrorNo == 12 )
    ENDTRY
    // keeps the exception after ENDTRY
    xAssert( oErr.Details == "NOTHEREF023" )
    xAssert( ! EMPTY(oErr.Message) )
    xAssert( oErr.Procedure == "start" )
    xAssert( oErr.UserValue == "" )
    xAssert( oErr.InnerException != NULL )
    xAssert( VARTYPE(oErr) == "O" )

    // not declared: declared by the CATCH
    TRY
        x = 5
        x = SUBSTR(x, 1)
    CATCH TO oNew
        xAssert( oNew.ErrorNo == 11 )
        xAssert( oNew.Details == "" )
        // the type is also a .NET exception
        xAssert( oNew:StackTrace:Length > 0 )
    ENDTRY

    // WHEN, declared
    oErr = NULL
    TRY
        x = notHereF023 + 1
    CATCH TO oErr WHEN oErr.ErrorNo == 1
        xAssert( .F. )
    CATCH TO oErr WHEN oErr.ErrorNo == 12
        xAssert( oErr.Details == "NOTHEREF023" )
    ENDTRY
    xAssert( oErr.ErrorNo == 12 )

    // WHEN, not declared
    TRY
        x = notHereF023 + 1
    CATCH TO oWhen WHEN oWhen.ErrorNo == 1
        xAssert( .F. )
    CATCH TO oWhen WHEN oWhen.ErrorNo == 12
        xAssert( oWhen.Details == "NOTHEREF023" )
    ENDTRY

    // WHEN with a memory variable
    PRIVATE pErr
    TRY
        x = notHereF023 + 1
    CATCH TO pErr WHEN pErr.ErrorNo == 12
        xAssert( pErr.ErrorNo == 12 )
    ENDTRY
    xAssert( pErr.ErrorNo == 12 )

    // the original exception is thrown again
    TRY
        TRY
            x = notHereF023 + 1
        CATCH TO oErr
            THROW
        ENDTRY
    CATCH TO oErr
        xAssert( oErr.ErrorNo == 12 )
    ENDTRY

    // no FoxPro number
    TRY
        THROW Exception{"mine"}
    CATCH TO oErr
        xAssert( oErr.ErrorNo == 1098 )
        xAssert( oErr.Message == "mine" )
    ENDTRY

    // CREATEOBJECT()
    oErr = CREATEOBJECT("Exception")
    xAssert( oErr.Class == "Exception" )
    xAssert( oErr.ErrorNo == 0 )
    oErr.Message = "created"
    oErr.ErrorNo = 77
    oErr.UserValue = 3
    ADDPROPERTY(oErr, "Extra", 5)
    xAssert( oErr.Extra == 5 )
    TRY
        THROW oErr
    CATCH TO oNew
        xAssert( oNew.Message == "created" )
        xAssert( oNew.ErrorNo == 77 )
    ENDTRY

    // .NET syntax: the .NET exception
    TRY
        THROW System.InvalidOperationException{"typed"}
    CATCH oNet AS System.InvalidOperationException
        xAssert( oNet:Message == "typed" )
    ENDTRY
    TRY
        THROW System.InvalidOperationException{"no TO"}
    CATCH oNet
        xAssert( oNet:GetType() == TYPEOF(System.InvalidOperationException) )
    ENDTRY
    RETURN

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
