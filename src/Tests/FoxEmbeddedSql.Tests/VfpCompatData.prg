// VfpCompatData.prg
//
// Shared sample data for the VfpCompat*Tests scenarios.
//
// The VfpCompat*Tests scenarios describe SQL commands and syntax that existing
// VFP code uses against DBF tables, so the embedded SQL should support them.
//
// Every scenario builds its tables with these functions, in the temporary
// SET DEFAULT folder that RunInEmbeddedSqlScope creates. The tables are DBF
// files (not cursors).
//
//   Contacts : 10 rows, one column of each common VFP type (I C N L D M Y B)
//   Orders   :  7 rows, one order (ContactId 99) has no matching contact
//
USING System
USING XSharp.VFP

#include "FoxProSql.xh"

FUNCTION VfpCompatCreateContacts() AS VOID
    CREATE TABLE Contacts FREE ;
        (Id I, LastName C(20), FirstName C(15), City C(20), Country C(15), ;
         Score N(7,2), Active L, BirthDate D, Notes M, Amount Y, Rating B)

    INSERT INTO Contacts VALUES ( 1, "Lorem",  "Alice", "London",    "UK",      92.50, .T., {^1985-03-12}, "Lorem ipsum dolor sit amet.",          1250.00, 9.5)
    INSERT INTO Contacts VALUES ( 2, "Ipsum",  "Bob",   "Paris",     "France",  77.00, .T., {^1990-11-20}, "Consectetur adipiscing elit.",          980.75, 7.8)
    INSERT INTO Contacts VALUES ( 3, "Dolor",  "Carol", "Berlin",    "Germany", 55.25, .F., {^1975-06-01}, "",                                     2100.00, 5.5)
    INSERT INTO Contacts VALUES ( 4, "Amet",   "David", "Madrid",    "Spain",   88.00, .T., {^1988-04-15}, "Ut labore et dolore magna aliqua.",     1750.50, 8.0)
    INSERT INTO Contacts VALUES ( 5, "Sit",    "Eve",   "Rome",      "Italy",   63.75, .F., {^1995-07-30}, "Ut enim ad minim veniam.",               540.25, 6.2)
    INSERT INTO Contacts VALUES ( 6, "Conse",  "Frank", "Brussels",  "Belgium", 91.00, .T., {^1982-02-05}, "Quis nostrud exercitation ullamco.",    3200.00, 9.1)
    INSERT INTO Contacts VALUES ( 7, "Adipi",  "Grace", "Amsterdam", "Holland", 45.50, .F., {^2000-09-18}, "",                                      320.00, 4.5)
    INSERT INTO Contacts VALUES ( 8, "Scing",  "Henry", "London",    "UK",      79.00, .T., {^1993-03-10}, "Duis aute irure dolor in repreh.",      1100.00, 7.9)
    INSERT INTO Contacts VALUES ( 9, "Elit",   "Iris",  "Paris",     "France",  33.00, .F., {^1970-08-22}, "Sunt in culpa qui officia deserunt.",    210.50, 3.3)
    INSERT INTO Contacts VALUES (10, "Tempor", "Jack",  "Vienna",    "Austria", 70.00, .T., {^1987-12-12}, "Excepteur sint occaecat cupidatat.",    1600.00, 7.0)

    VerifyTable(10, "VfpCompat setup: Contacts should hold 10 rows")
    RETURN

FUNCTION VfpCompatCreateOrders() AS VOID
    CREATE TABLE Orders FREE ;
        (OrderId I, ContactId I, Product C(30), Amount N(9,2), Shipped L)

    INSERT INTO Orders VALUES (1,  1, "Widget A",   150.00, .T.)
    INSERT INTO Orders VALUES (2,  2, "Widget B",   230.50, .F.)
    INSERT INTO Orders VALUES (3,  1, "Gadget Pro", 899.99, .T.)
    INSERT INTO Orders VALUES (4,  4, "Gizmo X",    340.00, .F.)
    INSERT INTO Orders VALUES (5,  5, "Widget A",   120.00, .T.)
    INSERT INTO Orders VALUES (6,  3, "Super Tool", 560.00, .T.)
    INSERT INTO Orders VALUES (7, 99, "Ghost Item",  75.00, .F.)

    VerifyTable(7, "VfpCompat setup: Orders should hold 7 rows")
    RETURN

// Customers: a table of database CompatDb with long field names (> 10 chars).
// 5 rows, CustomerId 1..5. The database stays open (current) on return.
FUNCTION VfpCompatCreateCustomers() AS VOID
    CREATE DATABASE CompatDb
    // In VFP, CREATE DATABASE also opens the database and makes it current, and
    // so does OPEN DATABASE. In X# (FoxProCmd.xh) CREATE DATABASE only creates
    // it and OPEN DATABASE does not make it current, so do both steps explicitly.
    OPEN DATABASE CompatDb
    SET DATABASE TO CompatDb
    IF XSharp.RDD.DbcManager.ActiveDatabase == NULL
        THROW Exception{"VfpCompat setup: database CompatDb should be open and current"}
    ENDIF
    CREATE TABLE Customers ;
        (CustomerID I, CustomerFirstName C(30), CustomerLastName C(30), ;
         CustomerEmail C(50), CustomerCity C(20), IsActive L)

    INSERT INTO Customers VALUES (1, "Alice",   "Wonderland", "alice@example.com",   "London",    .T.)
    INSERT INTO Customers VALUES (2, "Bob",     "Builder",    "bob@example.com",     "Paris",     .T.)
    INSERT INTO Customers VALUES (3, "Charlie", "Chaplin",    "charlie@example.com", "Berlin",    .F.)
    INSERT INTO Customers VALUES (4, "Diana",   "Prince",     "diana@example.com",   "Madrid",    .T.)
    INSERT INTO Customers VALUES (5, "Eve",     "Online",     "eve@example.com",     "Amsterdam", .F.)

    VerifyTable(5, "VfpCompat setup: Customers should hold 5 rows")
    RETURN

// Number of rows of the current work area for which the condition is true.
// Leaves the record pointer at the top. Used where the row order of a result
// is not defined (for example JOIN results without ORDER BY).
FUNCTION VfpCompatCountRows(condition AS CODEBLOCK) AS INT
    LOCAL count := 0 AS INT
    GO TOP
    DO WHILE !EOF()
        IF Eval(condition)
            count++
        ENDIF
        SKIP
    ENDDO
    GO TOP
    RETURN count

FUNCTION VfpCompatVerifyCount(expected AS INT, condition AS CODEBLOCK, message AS STRING) AS VOID
    LOCAL actual := VfpCompatCountRows(condition) AS INT
    IF actual != expected
        THROW Exception{message + " (Expected rows: " + expected:ToString() + ", Got: " + actual:ToString() + ")"}
    ENDIF
    RETURN

// Throws when the current work area does not have the expected field count.
FUNCTION VfpCompatVerifyFieldCount(expected AS DWORD, message AS STRING) AS VOID
    IF FCount() != expected
        THROW Exception{message + " (Expected fields: " + expected:ToString() + ", Got: " + FCount():ToString() + ")"}
    ENDIF
    RETURN
