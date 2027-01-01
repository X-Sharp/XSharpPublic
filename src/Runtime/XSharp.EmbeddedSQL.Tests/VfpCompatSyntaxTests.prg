// VfpCompatSyntaxTests.prg
//
// Statement forms found in VFP code: INSERT without a column list, array
// elements and name expressions in INSERT, LIKE in WHERE/HAVING (also in
// UPDATE, DELETE and JOINs), a WHERE that reads the current record of another
// cursor, &macro substitution, name expressions for the source table and the
// result cursor, NOFILTER, INTO ARRAY, long field names of a DBC table.
// The sample data is described in VfpCompatData.prg.
//
USING System
USING XSharp.VFP

#include "FoxProSql.xh"

// SQL UDC references are invisible to compile-time variable usage analysis.
#pragma warnings disable: 9073, 219

CLASS VfpCompatNameHolder
    PUBLIC cAlias := "" AS STRING
    PUBLIC cResultAlias := "" AS STRING
END CLASS

FUNCTION TestVfpCompatKeywordColumns() AS VOID
    CREATE CURSOR kwsource (Error I, Key I, Order I)
    INSERT INTO kwsource (Order, Error, Key) VALUES (9, 3, 7)
    INSERT INTO kwsource VALUES (6, 8, 2)
    INSERT INTO kwsource VALUES (4, 9, 2)
    CREATE CURSOR kwcopy (Key I, Order I, Error I)
    INSERT INTO kwcopy (Error, Key, Order) SELECT Error, Key, Order FROM kwsource
    Xunit.Assert.Equal(3, (INT)_TALLY)

    SELECT Order, Error, Key FROM kwcopy ORDER BY Order, Key INTO CURSOR kwout
    Xunit.Assert.Equal("ORDER", FieldName(1))
    VerifyFieldType("kwout", "Error", "I", "Keyword projection preserves field metadata")
    VerifyTable(3, "ORDER BY keyword fields", TRUE, {{2, 6, 8}, {2, 4, 9}, {9, 3, 7}})

    SELECT Order, SUM(Error) AS Key FROM kwcopy GROUP BY Order ;
        HAVING SUM(Error) > 3 ORDER BY Order INTO CURSOR kwout
    Xunit.Assert.Equal("KEY", FieldName(2))
    VerifyTable(1, "Keyword fields in GROUP BY and HAVING", TRUE, {{2, 10}})

    SELECT a->Key Error, b.Error AS Order FROM kwsource a JOIN kwcopy b ON a.Key = b.Key ;
        WHERE a.Key IN (SELECT Key FROM kwcopy WHERE Order = 9) INTO CURSOR kwout
    Xunit.Assert.Equal("ERROR", FieldName(1))
    Xunit.Assert.Equal("ORDER", FieldName(2))
    VerifyTable(1, "Qualified keyword fields in JOIN and subquery", TRUE, {{7, 3}})

    CREATE CURSOR kwreserved (From I, Where I, Into I, To I, Null I, Not I, Top I, Distinct I, Union I, And I, Or I)
    INSERT INTO kwreserved VALUES (1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11)
    UPDATE kwreserved SET kwreserved.Null = kwreserved.Not + kwreserved.And WHERE kwreserved.Or = 11
    SELECT Where, From, Into, To, r.Null, r.Not, Top, Distinct, Union, r.And, r.Or ;
        FROM kwreserved r WHERE Where = 2 AND r.Null IS NOT NULL INTO CURSOR kwout
    VerifyTable(1, "Clause names and qualified fields", TRUE, {{2, 1, 3, 4, 16, 6, 7, 8, 9, 10, 11}})
    RETURN

FUNCTION TestVfpCompatKeywordWrites() AS VOID
    CREATE CURSOR kwdata (Error I CHECK Error >= 0 ERROR 'bad', Key I, Order I, Join I)
    INSERT INTO kwdata VALUES (3, 1, 4, 7)
    INSERT INTO kwdata VALUES (9, 2, 6, 8)
    VAR violation := Xunit.Assert.ThrowsAny<Error>({ =>
        INSERT INTO kwdata (Error) VALUES (-1)
    })
    Xunit.Assert.Equal(1582u, violation:SubCode)
    Xunit.Assert.Contains("bad", violation:Message)

    UPDATE kwdata SET kwdata->Order = Order + 1, Error = Error + 3 WHERE Key = 1
    Xunit.Assert.Equal(1, (INT)_TALLY)
    UPDATE k SET k.Order = k.Error + 1 FROM kwdata k WHERE k.Key = 2
    Xunit.Assert.Equal(1, (INT)_TALLY)

    // VFP requires qualification for Order and the qualifier must name the UPDATE target.
    VAR syntaxError := Xunit.Assert.ThrowsAny<Error>({ =>
        UPDATE kwdata SET Order = 99
    })
    Xunit.Assert.Equal(10u, syntaxError:SubCode)
    VAR mismatch := Xunit.Assert.ThrowsAny<Error>({ =>
        UPDATE k SET Key = 99, kwdata.Order = 99 FROM kwdata k
    })
    Xunit.Assert.Equal(2149u, mismatch:SubCode)
    Xunit.Assert.Equal(1, (INT)_TALLY)
    VerifyTable(2, "Rejected writes leave keyword columns unchanged", FALSE, {{6, 1, 5, 7}, {9, 2, 10, 8}})

    Xunit.Assert.ThrowsAny<Error>({ =>
        DELETE FROM kwdata JOIN kwdata b ON kwdata.Key = b.Key
    })
    DELETE FROM kwdata WHERE Key IN (SELECT Join FROM kwdata)
    Xunit.Assert.Equal(0, (INT)_TALLY)
    DELETE FROM kwdata WHERE kwdata.Join = 7
    Xunit.Assert.Equal(1, (INT)_TALLY)
    DbGoTo(1)
    Xunit.Assert.True(Deleted())
    DbGoTo(2)
    Xunit.Assert.False(Deleted())
    RETURN

// ----------------------------------------------------------------------------
// INSERT
// ----------------------------------------------------------------------------

// Without a column list, the values fill the fields in table order.
FUNCTION TestVfpCompatInsertWithoutColumnList() AS VOID
    VfpCompatCreateContacts()
    INSERT INTO Contacts VALUES ;
        (95, 'NoColLast', 'NoColFirst', 'Lille', 'France', 42.50, .T., ;
         {^2021-06-15}, 'no-col notes', 99.99, 3.3)
    SELECT * FROM Contacts WHERE id = 95 INTO CURSOR cVfyNoColIns
    VerifyTable(1, "INSERT without a column list", TRUE, ;
        { {95, "NoColLast", "NoColFirst", "Lille", "France", 42.50, .T., {^2021-06-15}, "no-col notes", 99.99, 3.3} })
    RETURN

// Fewer values than fields, without a column list: an error, and no row is added.
FUNCTION TestVfpCompatInsertWithoutColumnListTooFewValues() AS VOID
    VfpCompatCreateContacts()
    VfpCompatVerifyRaisesError({ => __VfpCompatInsertTooFewValues() }, "INSERT INTO Contacts VALUES (96, 'TooFew')")
    SELECT id FROM Contacts WHERE id = 96 INTO CURSOR cVfyNoColBad
    VerifyTable(0, "No row should be added when the INSERT fails", TRUE)
    RETURN

FUNCTION __VfpCompatInsertTooFewValues() AS VOID
    INSERT INTO Contacts VALUES (96, 'TooFew')
    RETURN

FUNCTION TestVfpCompatInsertArrayElementValue() AS VOID
    VfpCompatCreateContacts()
    LOCAL aCities := {"Zurich", "Geneva"} AS ARRAY
    LOCAL nIdx := 1 AS INT
    INSERT INTO Contacts (id, lastname, city, country, active) ;
        VALUES (89, 'ArrIdx', aCities[nIdx], 'Switzerland', .T.)
    SELECT city FROM Contacts WHERE id = 89 INTO CURSOR cVfyArrIns
    VerifyTable(1, "INSERT with an array element as value", TRUE, { {"Zurich"} })
    RETURN

// INSERT INTO (cExpr) (fields) VALUES (...): the name expression is evaluated.
FUNCTION TestVfpCompatInsertNameExpressionWithColumns() AS VOID
    VfpCompatCreateContacts()
    LOCAL oHolder := VfpCompatNameHolder{} AS VfpCompatNameHolder
    oHolder.cAlias := "Contacts"
    INSERT INTO (oHolder.cAlias) (id, lastname, city, country, active) ;
        VALUES (90, 'CompTbl', 'Lyon', 'France', .T.)
    SELECT lastname FROM Contacts WHERE id = 90 INTO CURSOR cVfyCompIns
    VerifyTable(1, "INSERT INTO (name expression) (fields)", TRUE, { {"CompTbl"} })
    RETURN

// database!table names a table of a database.
FUNCTION TestVfpCompatInsertDatabaseQualifiedTable() AS VOID
    VfpCompatCreateCustomers()
    DbCloseArea("Customers")
    CREATE CURSOR dbcCaller (marker I)
    INSERT INTO dbcCaller VALUES (99)
    _TALLY := 5
    RuntimeState.Tally := 7
    INSERT INTO CompatDb!Customers (CustomerID, CustomerFirstName, IsActive) ;
        VALUES (FieldGet(1), 'DbcBang', .T.)
    Xunit.Assert.Equal("DBCCALLER", Alias())
    Xunit.Assert.Equal(5, (INT)_TALLY)
    Xunit.Assert.Equal(7, (INT)RuntimeState.Tally)
    SELECT CustomerFirstName, IsActive FROM Customers WHERE CustomerID = 99 INTO CURSOR cVfyBangIns
    VerifyTable(1, "INSERT INTO database!table", TRUE, { {"DbcBang", .T.} })

// ----------------------------------------------------------------------------
// LIKE
// ----------------------------------------------------------------------------

// LIKE with a function call on the left side and a LOCAL holding the pattern.
// Notes containing "dolor": rows 1, 4 ("dolore"), 8.
FUNCTION TestVfpCompatWhereLikeFunctionCall() AS VOID
    VfpCompatCreateContacts()
    LOCAL cPattern := "%dolor%" AS STRING
    SELECT * FROM Contacts WHERE AllTrim(Notes) LIKE cPattern INTO CURSOR cUdcW1
    VerifyTable(3, "AllTrim(Notes) LIKE '%dolor%'", TRUE, { {1}, {4}, {8} })
    RETURN

FUNCTION TestVfpCompatWhereLikePrefix() AS VOID
    VfpCompatCreateContacts()
    LOCAL myPattern := "Lorem%" AS STRING
    SELECT * FROM Contacts WHERE AllTrim(Notes) LIKE myPattern INTO CURSOR cUdcW2
    VerifyTable(1, "AllTrim(Notes) LIKE 'Lorem%'", TRUE, { {1} })
    RETURN

FUNCTION TestVfpCompatUpdateWhereLike() AS VOID
    VfpCompatCreateContacts()
    UPDATE Contacts SET city = 'UdcLikeCity' WHERE AllTrim(Notes) LIKE "%ipsum%"
    IF _TALLY != 1
        THROW Exception{"UPDATE WHERE LIKE should set _TALLY to 1, got " + _TALLY:ToString()}
    ENDIF
    SELECT id FROM Contacts WHERE city = 'UdcLikeCity' INTO CURSOR cVfyULike
    VerifyTable(1, "UPDATE WHERE AllTrim(Notes) LIKE '%ipsum%'", TRUE, { {1} })
    RETURN

FUNCTION TestVfpCompatDeleteWhereLike() AS VOID
    VfpCompatCreateContacts()
    DELETE FROM Contacts WHERE AllTrim(Notes) LIKE "%Consectetur%"
    IF _TALLY != 1
        THROW Exception{"DELETE WHERE LIKE should set _TALLY to 1, got " + _TALLY:ToString()}
    ENDIF
    DbSelectArea("Contacts")
    VfpCompatVerifyCount(1, {|| Deleted() .AND. Id == 2}, "Row 2 is marked deleted")
    RETURN

FUNCTION TestVfpCompatHavingLike() AS VOID
    VfpCompatCreateContacts()
    SELECT country, COUNT(*) AS n FROM Contacts ;
        GROUP BY country HAVING AllTrim(country) LIKE "%land%" ;
        INTO CURSOR rHav
    VerifyTable(1, "HAVING AllTrim(country) LIKE '%land%'", TRUE, { {"Holland", 1} })
    RETURN

FUNCTION TestVfpCompatJoinWhereLike() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT c.LASTNAME, o.PRODUCT ;
        FROM Contacts c INNER JOIN Orders o ON c.ID = o.CONTACTID ;
        WHERE lastname LIKE 'L%' ;
        INTO CURSOR jWLike
    VerifyTable(2, "JOIN WHERE lastname LIKE 'L%'")
    VfpCompatVerifyCount(2, {|| AllTrim(LastName) == "Lorem"}, "Both rows are Lorem's orders")
    DbCloseArea()
    RETURN

FUNCTION TestVfpCompatJoinWhereFunctionCall() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT c.LASTNAME, o.PRODUCT ;
        FROM Contacts c INNER JOIN Orders o ON c.ID = o.CONTACTID ;
        WHERE AllTrim(city) = 'London' ;
        INTO CURSOR jWFunc
    VerifyTable(2, "JOIN WHERE AllTrim(city) = 'London'")
    VfpCompatVerifyCount(2, {|| AllTrim(LastName) == "Lorem"}, "Both rows are Lorem's orders")
    DbCloseArea()
    RETURN

// ----------------------------------------------------------------------------
// WHERE reading the current record of another cursor
// ----------------------------------------------------------------------------

// CurEligible holds contacts 1 and 8, positioned on 1: CurEligible.ID is 1.
FUNCTION TestVfpCompatJoinWhereOtherCursorField() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT id FROM Contacts WHERE country = 'UK' INTO CURSOR CurEligible
    GO TOP
    SELECT c.LASTNAME, o.PRODUCT ;
        FROM Contacts c ;
        LEFT OUTER JOIN Orders o ON c.ID = o.CONTACTID ;
        WHERE ID = CurEligible.ID ;
        INTO CURSOR jJoinCursorWhere
    VerifyTable(2, "WHERE ID = CurEligible.ID")
    VfpCompatVerifyCount(2, {|| AllTrim(LastName) == "Lorem"}, "Both rows are contact 1's orders")
    DbCloseArea()
    RETURN

FUNCTION TestVfpCompatJoinWhereQualifiedOtherCursorField() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT id FROM Contacts WHERE country = 'UK' INTO CURSOR CurEligible
    GO TOP
    SELECT cont.LASTNAME, ord.PRODUCT ;
        FROM Contacts cont ;
        LEFT OUTER JOIN Orders ord ON cont.ID = ord.CONTACTID ;
        WHERE cont.ID = CurEligible.ID ;
        INTO CURSOR jAliasQualified
    VerifyTable(2, "WHERE cont.ID = CurEligible.ID")
    VfpCompatVerifyCount(2, {|| AllTrim(LastName) == "Lorem"}, "Both rows are contact 1's orders")
    DbCloseArea()
    RETURN

// ----------------------------------------------------------------------------
// &macro substitution and name expressions
// ----------------------------------------------------------------------------

FUNCTION TestVfpCompatMacroColumnList() AS VOID
    VfpCompatCreateContacts()
    PRIVATE lcFields
    lcFields := "id, lastname"
    SELECT &lcFields FROM Contacts INTO CURSOR cUdcMacro
    VfpCompatVerifyFieldCount(2, "&lcFields should expand to id, lastname")
    VerifyTable(10, "SELECT &lcFields", TRUE, { {1, "Lorem"}, {2, "Ipsum"}, {3}, {4}, {5}, {6}, {7}, {8}, {9}, {10, "Tempor"} })
    RETURN

FUNCTION TestVfpCompatMacroUndefinedVariable() AS VOID
    VfpCompatCreateContacts()
    VfpCompatVerifyRaisesError({ => __VfpCompatMacroUndefined() }, "SELECT &cNoSuchVar")
    RETURN

FUNCTION __VfpCompatMacroUndefined() AS VOID
    SELECT &cNoSuchVar FROM Contacts INTO CURSOR cUdcMacroBad
    RETURN

FUNCTION TestVfpCompatFromNameExpression() AS VOID
    VfpCompatCreateContacts()
    LOCAL oHolder := VfpCompatNameHolder{} AS VfpCompatNameHolder
    oHolder.cAlias := "Contacts"
    SELECT * FROM (oHolder.cAlias) INTO CURSOR cUdcFrom1
    VerifyTable(10, "FROM (name expression)", TRUE)
    RETURN

FUNCTION TestVfpCompatIntoCursorNameExpression() AS VOID
    VfpCompatCreateContacts()
    LOCAL oHolder := VfpCompatNameHolder{} AS VfpCompatNameHolder
    oHolder.cResultAlias := "cUdcCursor1"
    SELECT * FROM Contacts WHERE active = .T. INTO CURSOR (oHolder.cResultAlias)
    IF !Used("cUdcCursor1")
        THROW Exception{"INTO CURSOR (name expression) should create cUdcCursor1"}
    ENDIF
    DbSelectArea("cUdcCursor1")
    VerifyTable(6, "INTO CURSOR (name expression)", TRUE)
    RETURN

FUNCTION TestVfpCompatNameExpressionsWithNoFilter() AS VOID
    VfpCompatCreateContacts()
    LOCAL oHolder := VfpCompatNameHolder{} AS VfpCompatNameHolder
    oHolder.cAlias       := "Contacts"
    oHolder.cResultAlias := "cUdcBoth1"
    SELECT id, lastname FROM (oHolder.cAlias) ;
        WHERE !EMPTY(lastname) AND (country = "UK" OR country = "France") ;
        INTO CURSOR (oHolder.cResultAlias) NOFILTER
    IF !Used("cUdcBoth1")
        THROW Exception{"INTO CURSOR (name expression) NOFILTER should create cUdcBoth1"}
    ENDIF
    DbSelectArea("cUdcBoth1")
    VerifyTable(4, "FROM (expr) WHERE ... INTO CURSOR (expr) NOFILTER", TRUE, { {1}, {2}, {8}, {9} })
    RETURN

FUNCTION TestVfpCompatIntoCursorNoFilter() AS VOID
    VfpCompatCreateContacts()
    SELECT * FROM Contacts INTO CURSOR cUdcNoFilter1 NOFILTER
    VerifyTable(10, "INTO CURSOR ... NOFILTER", TRUE)
    RETURN

// ----------------------------------------------------------------------------
// INTO ARRAY
// ----------------------------------------------------------------------------

FUNCTION TestVfpCompatIntoArraySingleColumn() AS VOID
    VfpCompatCreateContacts()
    LOCAL aCities AS ARRAY
    SELECT city FROM Contacts WHERE active = .T. INTO ARRAY aCities
    Xunit.Assert.Equal(6, (INT) ALen(aCities))
    Xunit.Assert.Equal("London", AllTrim(aCities[1]))
    Xunit.Assert.Equal("Vienna", AllTrim(aCities[6]))
    RETURN

FUNCTION TestVfpCompatIntoArrayTwoColumns() AS VOID
    VfpCompatCreateContacts()
    LOCAL aData AS ARRAY
    SELECT id, city FROM Contacts WHERE active = .T. INTO ARRAY aData
    Xunit.Assert.Equal(12, (INT) ALen(aData))
    Xunit.Assert.Equal(6, (INT) ALen((XSharp.__FoxArray) aData, 1))
    Xunit.Assert.Equal(2, (INT) ALen((XSharp.__FoxArray) aData, 2))
    Xunit.Assert.Equal(1, (INT) aData[1, 1])
    Xunit.Assert.Equal("London", AllTrim(aData[1, 2]))
    Xunit.Assert.Equal(10, (INT) aData[6, 1])
    RETURN

// No row: the array is not created or changed.
FUNCTION TestVfpCompatIntoArrayNoRowLeavesArray() AS VOID
    VfpCompatCreateContacts()
    LOCAL aSentinel AS ARRAY
    aSentinel := {"sentinel"}
    SELECT city FROM Contacts WHERE id = 9999 INTO ARRAY aSentinel
    Xunit.Assert.Equal(0, (INT) _TALLY)
    Xunit.Assert.Equal(1, (INT) ALen(aSentinel))
    Xunit.Assert.Equal("sentinel", (STRING) aSentinel[1])
    RETURN

FUNCTION TestVfpCompatIntoArrayOrderByTop() AS VOID
    VfpCompatCreateContacts()
    LOCAL aTop AS ARRAY
    SELECT TOP 3 score FROM Contacts ORDER BY score DESC INTO ARRAY aTop
    Xunit.Assert.Equal(3, (INT) ALen(aTop))
    Xunit.Assert.True(ValueSame(aTop[1], 92.50), "rank 1")
    Xunit.Assert.True(ValueSame(aTop[2], 91.00), "rank 2")
    Xunit.Assert.True(ValueSame(aTop[3], 88.00), "rank 3")
    RETURN

FUNCTION TestVfpCompatIntoArrayWhereLike() AS VOID
    VfpCompatCreateContacts()
    LOCAL aNames AS ARRAY
    SELECT lastname FROM Contacts WHERE lastname LIKE "Lo%" INTO ARRAY aNames
    Xunit.Assert.Equal(1, (INT) ALen(aNames))
    Xunit.Assert.Equal("Lorem", AllTrim(aNames[1]))
    RETURN

FUNCTION TestVfpCompatIntoArrayWhereLocalVariable() AS VOID
    VfpCompatCreateContacts()
    LOCAL aUk AS ARRAY
    LOCAL cCountry := "UK" AS STRING
    SELECT city FROM Contacts WHERE country = cCountry INTO ARRAY aUk
    Xunit.Assert.Equal(2, (INT) ALen(aUk))
    RETURN

// ----------------------------------------------------------------------------
// Long field names of a database table
// ----------------------------------------------------------------------------

// The result cursor keeps the long field names of the source table.
FUNCTION TestVfpCompatDatabaseLongFieldNamesInCursor() AS VOID
    VfpCompatCreateCustomers()
    IF ("Customers")->FieldPos("CustomerFirstName") == 0
        THROW Exception{"Setup: the database table should expose CustomerFirstName"}
    ENDIF
    SELECT CustomerID, CustomerFirstName, IsActive FROM Customers INTO CURSOR myDestCursor
    IF FieldPos("CustomerFirstName") == 0
        THROW Exception{"The result cursor should have a field CustomerFirstName"}
    ENDIF
    // alias->field: alias.field outside SQL needs the /fox3 compiler option,
    // which the test project does not use.
    IF !(AllTrim(myDestCursor->CustomerFirstName) == "Alice")
        THROW Exception{"myDestCursor->CustomerFirstName should be Alice"}
    ENDIF
    VerifyTable(5, "SELECT long field names INTO CURSOR", TRUE, ;
        { {1, "Alice", .T.}, {2, "Bob", .T.}, {3, "Charlie", .F.}, {4, "Diana", .T.}, {5, "Eve", .F.} })
    RETURN
