// F005. FoxPro dialect: a field named like a type (Type, Double, String, File, Version) used as a value
// must be read as the field (VFP: field, then memory variable), not bound to the type (XS0119 today).
// Compile: /dialect:FoxPro /memvar+ /undeclared+ /allowdot+ /allowoldstyleassignments+ /lb+ /vo3+ /vo9+ /vo15+ (refs XSharp.Core, RT, RDD, VFP)
USING System
USING System.IO
USING XSharp.VFP

FUNCTION Start() AS VOID
    LOCAL nCount, cResult, nValue
    CREATE CURSOR F005 (Type N(2), Double L, String C(10), File C(10), Version N(3))
    INSERT INTO F005 VALUES (1, .F., "one",   "a.txt", 10)
    INSERT INTO F005 VALUES (2, .T., "two",   "b.txt", 20)
    INSERT INTO F005 VALUES (3, .T., "three", "c.txt", 30)
//    FIELD Type, Double, String, Version, File
    // FOR clauses of commands
    LOCATE FOR Type = 2
    xAssert( FOUND() .AND. RECNO() == 2 )
    LOCATE FOR Double AND String = "three"
    xAssert( FOUND() .AND. RECNO() == 3 )
    COUNT FOR Double TO nCount
    xAssert( nCount == 2 )

    // SCAN FOR, and the fields read in the body of the loop
    cResult = ""
    SCAN FOR Version > 10
        cResult = cResult + TRANSFORM(Type) + ALLTRIM(File) + ";"
    ENDSCAN
    xAssert( cResult == "2b.txt;3c.txt;" )

    // a field used in an assignment and in an IF
    GO 1
    nValue = Type * 10 + Version
    xAssert( nValue == 20 )
    IF String = "one" AND NOT Double
        nValue = 1
    ELSE
        nValue = 0
    ENDIF
    xAssert( nValue == 1 )

    // where a type is expected, the name is still the type
    LOCAL oType AS Type
    oType := TYPEOF(System.String)
    xAssert( oType:Name == "String" )
    xAssert( Path.GetExtension("x.txt") == ".txt" )
    xAssert( String.IsNullOrEmpty("") )
    USE
    RETURN

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN

