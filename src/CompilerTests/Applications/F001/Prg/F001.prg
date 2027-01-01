// F001. FoxPro INSERT [BEFORE] BLANK (records move down, with memos and deleted flag; errors when shared or
// indexed) and TEXT with its clauses before TO. Expected values from VFP 9.

#pragma options("allowdot", enable)
#pragma options("lb", enable)
#pragma options("memvar", enable)
#pragma options("undeclared", enable)
#pragma options("vo15", enable)
#pragma options("allowoldstyleassignments", enable)

FUNCTION Start() AS VOID
    LOCAL i, cList, lError, nSubCode, cXml, cName
    RddSetDefault("DBFVFP")
    FErase("F001.cdx")
    DbCreate("F001", {{"N","N",3,0},{"C","C",5,0},{"M","M",4,0}})
    USE F001 EXCLUSIVE
    FOR i := 1 TO 4
        APPEND BLANK
        REPLACE N WITH i, C WITH "r" + Str(i,1), M WITH "memo" + Str(i,1)
    NEXT
    GO 2
    DELETE
    GO 2
    INSERT BLANK
    xAssert( RecNo() == 3 .AND. RecCount() == 5 )
    REPLACE N WITH 99
    GO 4
    INSERT BEFORE BLANK
    xAssert( RecNo() == 4 .AND. RecCount() == 6 )
    REPLACE N WITH 88
    xAssert( List() == "1,r1,memo1,F;2,r2,memo2,T;99,,,F;88,,,F;3,r3,memo3,F;4,r4,memo4,F;" )

    // at EOF the record is appended; BEFORE on the first record puts it first
    GO BOTTOM
    SKIP
    INSERT BLANK
    xAssert( RecNo() == 7 .AND. RecCount() == 7 )
    GO TOP
    INSERT BEFORE BLANK
    xAssert( RecNo() == 1 .AND. RecCount() == 8 )
    GO 2
    xAssert( N == 1 .AND. AllTrim(M) == "memo1" )

    // not allowed with an open index
    INDEX ON N TAG N
    lError := FALSE
    TRY
        INSERT BLANK
    CATCH
        lError := TRUE
    END TRY
    xAssert( lError .AND. RecCount() == 8 )
    USE

    // not allowed on a shared table (VFP error 110)
    USE F001 SHARED
    SET ORDER TO 0
    GO 2
    lError := FALSE
    nSubCode := 0
    TRY
        INSERT BLANK
    CATCH e AS XSharp.Error
        lError := TRUE
        nSubCode := e:SubCode
    END TRY
    xAssert( lError .AND. nSubCode == 110 .AND. RecCount() == 8 )
    USE

    // empty table
    DbCreate("F001b", {{"N","N",3,0}})
    USE F001b EXCLUSIVE
    INSERT BLANK
    xAssert( RecNo() == 1 .AND. RecCount() == 1 )
    USE

    // TEXT: NOSHOW, TEXTMERGE, ADDITIVE before or after TO (X# keeps a CRLF after the last line, VFP does not:
    // not what this test is about, so the line breaks are removed before comparing)
    cName := "World"
    TEXT NOSHOW TO cXml
<a/>
    ENDTEXT
    xAssert( NoCrLf(cXml) == "<a/>" )
    TEXT TO cXml NOSHOW
<b/>
    ENDTEXT
    xAssert( NoCrLf(cXml) == "<b/>" )
    TEXT TEXTMERGE NOSHOW TO cXml
Hello <<cName>>
    ENDTEXT
    xAssert( NoCrLf(cXml) == "Hello World" )
    TEXT NOSHOW TO cXml ADDITIVE
!
    ENDTEXT
    xAssert( NoCrLf(cXml) == "Hello World!" )
    RETURN

FUNCTION NoCrLf(c AS STRING) AS STRING
    RETURN StrTran(c, CRLF, "")

FUNCTION List() AS STRING
    LOCAL cList := "" AS STRING
    SCAN
        cList += AllTrim(Str(N)) + "," + AllTrim(C) + "," + AllTrim(M) + "," + IIF(Deleted(), "T", "F") + ";"
    ENDSCAN
    RETURN cList

PROC xAssert( l AS LOGIC ) AS VOID
    IF .NOT. l
        THROW Exception{ "Incorrect result in line " + System.Diagnostics.StackTrace{ TRUE }:GetFrame( 1 ):GetFileLineNumber():ToString() }
    ENDIF
    ? "Assertion passed"
