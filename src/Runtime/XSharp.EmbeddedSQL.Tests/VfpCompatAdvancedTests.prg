// VfpCompatAdvancedTests.prg
//
// INTO TABLE (with and without DATABASE ... NAME), INTO CURSOR READWRITE, and
// derived tables (a SELECT in the FROM clause).
// The sample data is described in VfpCompatData.prg.
//
USING System
USING XSharp.VFP

#include "FoxProSql.xh"

// INTO TABLE writes a DBF file and leaves it open under its name.
FUNCTION TestVfpCompatIntoTable() AS VOID
    VfpCompatCreateContacts()
    SELECT id, lastname, country FROM Contacts INTO TABLE ContactsOut
    IF !Used("ContactsOut")
        THROW Exception{"INTO TABLE ContactsOut should leave ContactsOut open"}
    ENDIF
    DbSelectArea("ContactsOut")
    VerifyTable(10, "INTO TABLE should write every row", TRUE, ;
        { {1, "Lorem", "UK"}, {2}, {3}, {4}, {5}, {6}, {7}, {8}, {9}, {10, "Tempor", "Austria"} })
    RETURN

// The table written by INTO TABLE can be reopened from disk.
FUNCTION TestVfpCompatIntoTableReopen() AS VOID
    VfpCompatCreateContacts()
    SELECT id, lastname FROM Contacts WHERE country = 'UK' INTO TABLE UKContacts
    LOCAL fileName := (STRING) ("UKContacts")->DbInfo(DBI_FULLPATH) AS STRING
    DbCloseArea("UKContacts")
    IF !System.IO.File.Exists(fileName)
        THROW Exception{"INTO TABLE should create " + fileName}
    ENDIF
    DbUseArea(TRUE, "DBFVFP", fileName, "UKContacts2", TRUE, FALSE)
    VerifyTable(2, "Reopened INTO TABLE result", TRUE, { {1, "Lorem"}, {8, "Scing"} })
    RETURN

FUNCTION TestVfpCompatIntoCursorReadWrite() AS VOID
    VfpCompatCreateContacts()
    SELECT id, lastname FROM Contacts WHERE country = 'UK' INTO CURSOR rwResult READWRITE
    IF !Used("rwResult")
        THROW Exception{"INTO CURSOR rwResult READWRITE should leave rwResult open"}
    ENDIF
    DbSelectArea("rwResult")
    VerifyTable(2, "READWRITE cursor before the append")
    DbAppend()
    FieldPut(1, 50)
    VerifyTable(3, "A READWRITE cursor accepts new rows", TRUE, { {1}, {8}, {50} })
    RETURN

// INTO TABLE ... DATABASE adds the new table to an existing database, under the
// long name given by NAME.
FUNCTION TestVfpCompatIntoTableDatabaseName() AS VOID
    VfpCompatCreateContacts()
    CREATE DATABASE MyDb
    SELECT id, lastname FROM Contacts WHERE active = .T. INTO TABLE DbNameOut DATABASE MyDb NAME MyLongTableName
    IF XSharp.RDD.DbcManager.ActiveDatabase:FindTable("MyLongTableName") == NULL
        THROW Exception{"INTO TABLE ... DATABASE MyDb NAME MyLongTableName should add MyLongTableName to MyDb"}
    ENDIF
    VerifyTable(6, "INTO TABLE ... DATABASE ... NAME should write the 6 active contacts", TRUE)
    RETURN

FUNCTION TestVfpCompatDerivedTable() AS VOID
    VfpCompatCreateContacts()
    SELECT * FROM (SELECT * FROM contacts WHERE active = .T.) sub INTO CURSOR sqbasic
    VerifyTable(6, "SELECT * FROM (SELECT ... WHERE active) sub", TRUE, ;
        { {1}, {2}, {4}, {6}, {8}, {10} })
    RETURN

FUNCTION TestVfpCompatDerivedTableOrderBy() AS VOID
    VfpCompatCreateContacts()
    SELECT firstname FROM (SELECT firstname, score FROM contacts WHERE score > 80) sub ORDER BY firstname
    VerifyTable(3, "Derived table with ORDER BY", TRUE, { {"Alice"}, {"David"}, {"Frank"} })
    RETURN

FUNCTION TestVfpCompatDerivedTableOuterWhere() AS VOID
    VfpCompatCreateContacts()
    SELECT * FROM (SELECT * FROM contacts WHERE country = 'UK') sub WHERE score > 50
    VerifyTable(2, "Derived table with an outer WHERE", TRUE, { {1}, {8} })
    RETURN

// ORDER BY a derived-table column that is not in the outer SELECT list.
FUNCTION TestVfpCompatDerivedTableTop() AS VOID
    VfpCompatCreateContacts()
    SELECT TOP 2 firstname FROM (SELECT * FROM contacts) sub ORDER BY score DESC
    VerifyTable(2, "TOP 2 from a derived table", TRUE, { {"Alice"}, {"Frank"} })
    RETURN

// CREATE DATABASE creates the database, opens it and makes it current;
// OPEN DATABASE opens it and makes it current. A following CREATE TABLE then
// adds the table to that database, with its long field names.
FUNCTION TestVfpCompatCreateAndOpenDatabaseMakeItCurrent() AS VOID
    CREATE DATABASE CompatNewDb
    IF XSharp.RDD.DbcManager.ActiveDatabase == NULL
        THROW Exception{"CREATE DATABASE should open the new database and make it current"}
    ENDIF
    CLOSE DATABASES
    OPEN DATABASE CompatNewDb
    IF XSharp.RDD.DbcManager.ActiveDatabase == NULL
        THROW Exception{"OPEN DATABASE should make the database current"}
    ENDIF
    CREATE TABLE LongNamesTable (CustomerFirstName C(30))
    IF FieldPos("CustomerFirstName") == 0
        THROW Exception{"CREATE TABLE in the current database should keep the long field name"}
    ENDIF
    RETURN

// Cursors accept long field names, like database tables.
FUNCTION TestVfpCompatCreateCursorLongFieldName() AS VOID
    CREATE CURSOR cLongNames (VeryLongFieldName C(10))
    IF FieldPos("VeryLongFieldName") == 0
        THROW Exception{"CREATE CURSOR should keep the long field name VeryLongFieldName (got " + FieldName(1) + ")"}
    ENDIF
    RETURN
