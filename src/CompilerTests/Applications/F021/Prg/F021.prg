// F021. FoxPro with /fox3: PUBLIC, PRIVATE or PARAMETERS name after name.member in the same routine.
// name.member registers name as a possible cursor alias; the later declaration reported XS9075
// "A MEMVAR or FIELD with the name ... has already been defined". VFP allows it (VFP 9: 0 / O / 0 / U).
#pragma options("fox3", on)
FUNCTION Start() AS VOID
    xAssert( TPub() == 0 )
    xAssert( VARTYPE(oPubF021) == "O" )
    xAssert( TPub() == 0 )
    xAssert( TPri() == 0 )
    xAssert( VARTYPE(oPriF021) == "U" )
    xAssert( TPar(5) == 1 )
    xAssert( TAlias() == 7 )
    RETURN

FUNCTION TPub()
    IF VARTYPE(oPubF021) # "O" OR NOT (oPubF021.Class == "Collection")
        PUBLIC oPubF021
        oPubF021 = CREATEOBJECT("Collection")
    ENDIF
    RETURN oPubF021.Count

FUNCTION TPri()
    IF VARTYPE(oPriF021) # "O" OR NOT (oPriF021.Class == "Collection")
        PRIVATE oPriF021
        oPriF021 = CREATEOBJECT("Collection")
    ENDIF
    RETURN oPriF021.Count

FUNCTION TPar
    IF VARTYPE(oParF021) = "O"
        ? oParF021.Class
    ENDIF
    PARAMETERS oParF021
    RETURN PCOUNT()

FUNCTION TAlias()
    // name.member is still a cursor field when there is no declaration
    CREATE CURSOR curF021 (f1 N(3))
    INSERT INTO curF021 VALUES (7)
    RETURN curF021.f1

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
