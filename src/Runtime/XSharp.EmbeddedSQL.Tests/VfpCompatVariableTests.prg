// VfpCompatVariableTests.prg
//
// Variables in SQL statements, and errors raised for a missing table.
// VFP programs use LOCAL variables as well as PRIVATE/PUBLIC memory variables
// in SQL statements, so both are tested.
// The sample data is described in VfpCompatData.prg.
//
USING System
USING XSharp.VFP

#include "FoxProSql.xh"

// SQL UDC references are invisible to compile-time variable usage analysis.
#pragma warnings disable: 9073, 219

FUNCTION TestVfpCompatInsertLocalVariables() AS VOID
    VfpCompatCreateContacts()
    LOCAL nId := 97, cLast := "ParamTest", cFirst := "Tester", cCity := "TestCity", ;
        cCountry := "Paramland", nScore := 66.5, lActive := .T.
    _TALLY := 5
    INSERT INTO Contacts (id, lastname, firstname, city, country, score, active) ;
        VALUES (nId, cLast, cFirst, cCity, cCountry, nScore, lActive)
    IF _TALLY != 5
        THROW Exception{"INSERT with variables should preserve _TALLY, got " + _TALLY:ToString()}
    ENDIF
    SELECT id, lastname, score, active FROM Contacts WHERE id = 97 INTO CURSOR pIns
    VerifyTable(1, "Row inserted from LOCAL variables", TRUE, { {97, "ParamTest", 66.5, .T.} })
    RETURN

FUNCTION TestVfpCompatSelectWhereLocalVariable() AS VOID
    VfpCompatCreateContacts()
    LOCAL nId := 1
    SELECT id, lastname FROM Contacts WHERE id = nId INTO CURSOR pSel
    VerifyTable(1, "SELECT WHERE id = <LOCAL>", TRUE, { {1, "Lorem"} })
    RETURN

FUNCTION TestVfpCompatUpdateLocalVariables() AS VOID
    VfpCompatCreateContacts()
    LOCAL cCity := "ParamCity", nId := 2
    UPDATE Contacts SET city = cCity WHERE id = nId
    IF _TALLY != 1
        THROW Exception{"UPDATE with LOCAL variables should set _TALLY to 1, got " + _TALLY:ToString()}
    ENDIF
    SELECT city FROM Contacts WHERE id = 2 INTO CURSOR pUpd
    VerifyTable(1, "UPDATE SET city = <LOCAL> WHERE id = <LOCAL>", TRUE, { {"ParamCity"} })
    RETURN

FUNCTION TestVfpCompatDeleteLocalVariable() AS VOID
    VfpCompatCreateContacts()
    LOCAL nId := 3
    DELETE FROM Contacts WHERE id = nId
    IF _TALLY != 1
        THROW Exception{"DELETE WHERE id = <LOCAL> should set _TALLY to 1, got " + _TALLY:ToString()}
    ENDIF
    DbSelectArea("Contacts")
    VfpCompatVerifyCount(1, {|| Deleted() .AND. Id == 3}, "Row 3 is marked deleted")
    RETURN

FUNCTION TestVfpCompatUpdateMemoryVariables() AS VOID
    VfpCompatCreateContacts()
    PRIVATE pcCity, pnId
    pcCity := "ParamCity"
    pnId := 2
    UPDATE Contacts SET city = pcCity WHERE id = pnId
    IF _TALLY != 1
        THROW Exception{"UPDATE with PRIVATE variables should set _TALLY to 1, got " + _TALLY:ToString()}
    ENDIF
    SELECT city FROM Contacts WHERE id = 2 INTO CURSOR pUpdMem
    VerifyTable(1, "UPDATE SET city = <PRIVATE> WHERE id = <PRIVATE>", TRUE, { {"ParamCity"} })
    RETURN

FUNCTION TestVfpCompatDeleteMemoryVariable() AS VOID
    VfpCompatCreateContacts()
    PRIVATE pnId
    pnId := 3
    DELETE FROM Contacts WHERE id = pnId
    IF _TALLY != 1
        THROW Exception{"DELETE WHERE id = <PRIVATE> should set _TALLY to 1, got " + _TALLY:ToString()}
    ENDIF
    DbSelectArea("Contacts")
    VfpCompatVerifyCount(1, {|| Deleted() .AND. Id == 3}, "Row 3 is marked deleted")
    RETURN

// Throws unless the action raises an error.
FUNCTION VfpCompatVerifyRaisesError(action AS Action, message AS STRING) AS VOID
    LOCAL raised := FALSE AS LOGIC
    TRY
        action()
    CATCH
        raised := TRUE
    END TRY
    IF !raised
        THROW Exception{message + " (no error was raised)"}
    ENDIF
    RETURN

// VFP raises "File 'nosuchtable.dbf' does not exist." (error 1) for each of these.
FUNCTION TestVfpCompatMissingTableRaisesError() AS VOID
    VfpCompatVerifyRaisesError({ => __VfpCompatSelectMissing() }, "SELECT FROM a missing table")
    VfpCompatVerifyRaisesError({ => __VfpCompatUpdateMissing() }, "UPDATE of a missing table")
    VfpCompatVerifyRaisesError({ => __VfpCompatDeleteMissing() }, "DELETE FROM a missing table")
    RETURN

FUNCTION TestVfpCompatInsertMissingTableRaisesError() AS VOID
    VfpCompatVerifyRaisesError({ => __VfpCompatInsertMissing() }, "INSERT INTO a missing table")
    RETURN

FUNCTION __VfpCompatSelectMissing() AS VOID
    SELECT * FROM NoSuchTable INTO CURSOR cErrMissing
    RETURN

FUNCTION __VfpCompatInsertMissing() AS VOID
    INSERT INTO NoSuchTable (name) VALUES ('x')
    RETURN

FUNCTION __VfpCompatUpdateMissing() AS VOID
    UPDATE NoSuchTable SET name = 'x'
    RETURN

FUNCTION __VfpCompatDeleteMissing() AS VOID
    DELETE FROM NoSuchTable
    RETURN
