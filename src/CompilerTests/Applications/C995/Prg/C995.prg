// 995. FoxPro commands from FoxProCmd.xh and FoxProSet.xh:
// - TEXT .. ENDTEXT without TO, and SET TEXTMERGE TO MEMVAR VarName [ADDITIVE] [NOSHOW]
// - ERASE / DELETE FILE with RECYCLE, NORECYCLE, a macro clause (ERASE (cFile) &cClause) and wildcards
// - SCATTER with the FIELDS, BLANK and MEMO clauses before and after NAME, TO and MEMVAR
//   (SCATTER MEMO BLANK NAME .. FIELDS EXCEPT .. also crashed in __ScatterObject)

#pragma options("allowdot", enable)
#pragma options("lb", enable)
#pragma options("memvar", enable)
#pragma options("undeclared", enable)
#pragma options("vo15", enable)
#pragma options("allowoldstyleassignments", enable)

FUNCTION Start() AS VOID
    LOCAL m.lcResult, lcName, lcClause, lcFile, i, loData, loData2, loData3
    LOCAL ARRAY aData[3]
    // TEXT without TO, into a LOCAL
    lcName := "World"
    SET TEXTMERGE TO MEMVAR m.lcResult NOSHOW
    SET TEXTMERGE ON
    TEXT
Hello <<lcName>>
second line
    ENDTEXT
    SET TEXTMERGE OFF
    SET TEXTMERGE TO
    xAssert( lcResult == "Hello World" + CRLF + "second line" + CRLF )
    // ADDITIVE keeps the contents, TEXTMERGE OFF does not merge
    SET TEXTMERGE TO MEMVAR m.lcResult ADDITIVE NOSHOW
    TEXT
plain <<lcName>>
    ENDTEXT
    SET TEXTMERGE TO
    xAssert( lcResult == "Hello World" + CRLF + "second line" + CRLF + "plain <<lcName>>" + CRLF )
    // after SET TEXTMERGE TO the variable no longer receives the output
    TEXT NOSHOW
not in the variable
    ENDTEXT
    xAssert( lcResult == "Hello World" + CRLF + "second line" + CRLF + "plain <<lcName>>" + CRLF )

    // ERASE and DELETE FILE (the RECYCLE tests delete for good, they do not use the Recycle Bin)
    FOR i := 1 TO 6
        StrToFile("x", "C995_" + Str(i,1) + ".tmp")
    NEXT
    ERASE ("C995_1.tmp") NORECYCLE
    xAssert( ! File("C995_1.tmp") )
    lcFile := "C995_2.tmp"
    lcClause := ""
    ERASE (m.lcFile) &lcClause
    xAssert( ! File("C995_2.tmp") )
    lcFile := "C995_3.tmp"
    lcClause := "NORECYCLE"
    DELETE FILE (lcFile) &lcClause
    xAssert( ! File("C995_3.tmp") )
    DELETE FILE C995_4.tmp NORECYCLE
    xAssert( ! File("C995_4.tmp") )
    ERASE C995_*.tmp
    xAssert( ! File("C995_5.tmp") .AND. ! File("C995_6.tmp") )

    // SCATTER
    CREATE CURSOR C995 (FRXRecno I, cName C(10), mNotes M)
    INSERT INTO C995 VALUES (1, "abc", "memo text")
    SCATTER MEMO NAME loData
    xAssert( loData.mNotes == "memo text" )
    SCATTER MEMO BLANK NAME loData2 FIELDS EXCEPT FRXRecno
    xAssert( loData2.cName == Space(10) .AND. ! PEMSTATUS(loData2, "FRXRecno", 5) )
    SCATTER NAME loData3 BLANK MEMO
    xAssert( loData3.mNotes == "" .AND. loData3.FRXRecno == 0 )
    SCATTER TO aData MEMO
    xAssert( aData[3] == "memo text" )
    SCATTER MEMVAR MEMO
    xAssert( m.mNotes == "memo text" )
    USE

PROC xAssert( l AS LOGIC ) AS VOID
    IF .NOT. l
        THROW Exception{ "Incorrect result in line " + System.Diagnostics.StackTrace{ TRUE }:GetFrame( 1 ):GetFileLineNumber():ToString() }
    ENDIF
    ? "Assertion passed"
