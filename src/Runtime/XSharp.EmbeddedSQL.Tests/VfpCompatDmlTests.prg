// VfpCompatDmlTests.prg
//
// INSERT / UPDATE / DELETE on a DBF table, including date literals, and the
// row counts reported in _TALLY.
// Each scenario starts from fresh data.
// The sample data is described in VfpCompatData.prg.
//
USING System
USING XSharp.VFP

#include "FoxProSql.xh"

// The SQL UDC binds field names at runtime, outside the compiler's local scope analysis.
#pragma warnings disable: 9073

FUNCTION TestVfpCompatInsertColumnList() AS VOID
    VfpCompatCreateContacts()
    _TALLY := 5
    INSERT INTO Contacts (id, lastname, firstname, city, country, active) ;
        VALUES (99, 'Test', 'Insert', 'TestCity', 'Testland', .T.)
    IF _TALLY != 5
        THROW Exception{"INSERT VALUES should preserve _TALLY, got " + _TALLY:ToString()}
    ENDIF
    DbSelectArea("Contacts")
    VerifyTable(11, "INSERT should add one row")
    VfpCompatVerifyCount(1, {|| Id == 99 .AND. AllTrim(LastName) == "Test" .AND. AllTrim(Country) == "Testland" .AND. Active}, "Inserted row")
    RETURN

// Columns left out of the column list get their blank value.
FUNCTION TestVfpCompatInsertNumericAndLogical() AS VOID
    VfpCompatCreateContacts()
    INSERT INTO Contacts (id, lastname, score, active) VALUES (98, 'TypeTest', 55.5, .F.)
    DbSelectArea("Contacts")
    VfpCompatVerifyCount(1, {|| Id == 98 .AND. Score == 55.5 .AND. !Active .AND. Empty(City)}, "Inserted row with N and L values")
    RETURN

FUNCTION TestVfpCompatInsertDateLiteral() AS VOID
    VfpCompatCreateContacts()
    INSERT INTO Contacts (id, lastname, birthdate) VALUES (97, 'DateTest', {^2021-06-15})
    DbSelectArea("Contacts")
    VfpCompatVerifyCount(1, {|| Id == 97 .AND. BirthDate == {^2021-06-15}}, "Inserted row with a date literal")
    RETURN

FUNCTION TestVfpCompatUpdateWhere() AS VOID
    VfpCompatCreateContacts()
    UPDATE Contacts SET city = 'Updated' WHERE id = 1
    IF _TALLY != 1
        THROW Exception{"UPDATE WHERE id = 1 should set _TALLY to 1, got " + _TALLY:ToString()}
    ENDIF
    DbSelectArea("Contacts")
    VfpCompatVerifyCount(1, {|| AllTrim(City) == "Updated"}, "Only row 1 is updated")
    VfpCompatVerifyCount(1, {|| Id == 1 .AND. AllTrim(City) == "Updated"}, "Row 1 is updated")
    RETURN

FUNCTION TestAliasArrowFieldReferences() AS VOID
    VfpCompatCreateContacts()
    SELECT Contacts->id FROM Contacts WHERE Contacts->id = 1 INTO CURSOR ArrowResult
    VerifyTable(1, "SELECT should accept alias->field in projection and WHERE", TRUE, {{1}})

    UPDATE Contacts SET city = IIF(Contacts->id = 1, 'ArrowUpdated', 'Unexpected') WHERE Contacts->id = 1
    IF _TALLY != 1
        THROW Exception{"UPDATE should accept alias->field in WHERE, got _TALLY " + _TALLY:ToString()}
    ENDIF
    DbSelectArea("Contacts")
    VfpCompatVerifyCount(1, {|| Id == 1 .AND. AllTrim(City) == "ArrowUpdated"}, "UPDATE alias->field predicate")

    DELETE FROM Contacts WHERE Contacts->id = 2
    IF _TALLY != 1
        THROW Exception{"DELETE should accept alias->field in WHERE, got _TALLY " + _TALLY:ToString()}
    ENDIF
    VfpCompatVerifyCount(1, {|| Deleted() .AND. Id == 2}, "DELETE alias->field predicate")
    RETURN

FUNCTION TestVfpCompatUpdateDateLiteral() AS VOID
    VfpCompatCreateContacts()
    UPDATE Contacts SET birthdate = {^1999-12-31} WHERE id = 1
    DbSelectArea("Contacts")
    VfpCompatVerifyCount(1, {|| Id == 1 .AND. BirthDate == {^1999-12-31}}, "Row 1 gets the new date")
    RETURN

FUNCTION TestVfpCompatUpdateAllRows() AS VOID
    VfpCompatCreateContacts()
    UPDATE Contacts SET country = 'World'
    IF _TALLY != 10
        THROW Exception{"UPDATE without WHERE should set _TALLY to 10, got " + _TALLY:ToString()}
    ENDIF
    DbSelectArea("Contacts")
    VfpCompatVerifyCount(10, {|| AllTrim(Country) == "World"}, "Every row is updated")
    RETURN

// DELETE marks rows as deleted; they stay in the file until PACK.
FUNCTION TestVfpCompatDeleteWhere() AS VOID
    VfpCompatCreateContacts()
    INSERT INTO Contacts (id, lastname) VALUES (99, 'ToDelete')
    DELETE FROM Contacts WHERE id = 99
    IF _TALLY != 1
        THROW Exception{"DELETE WHERE id = 99 should set _TALLY to 1, got " + _TALLY:ToString()}
    ENDIF
    DbSelectArea("Contacts")
    VfpCompatVerifyCount(1, {|| Deleted()}, "Exactly one row is marked deleted")
    VfpCompatVerifyCount(1, {|| Deleted() .AND. Id == 99}, "Row 99 is marked deleted")
    RETURN

FUNCTION TestVfpCompatDeleteAllRows() AS VOID
    VfpCompatCreateContacts()
    DELETE FROM Contacts
    IF _TALLY != 10
        THROW Exception{"DELETE without WHERE should set _TALLY to 10, got " + _TALLY:ToString()}
    ENDIF
    DbSelectArea("Contacts")
    VfpCompatVerifyCount(10, {|| Deleted()}, "Every row is marked deleted")
    RETURN
