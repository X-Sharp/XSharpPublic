// VfpCompatSelectTests.prg
//
// Basic SELECT on a DBF table: projections, WHERE, ORDER BY, TOP, TOP PERCENT,
// DISTINCT, INTO CURSOR.
// The sample data is described in VfpCompatData.prg.
//
USING System
USING XSharp.VFP

#include "FoxProSql.xh"

FUNCTION TestVfpCompatSelectStar() AS VOID
    VfpCompatCreateContacts()
    SELECT * FROM Contacts INTO CURSOR cTest
    VfpCompatVerifyFieldCount(11, "SELECT * should return every column")
    VerifyTable(10, "SELECT * should return every row", TRUE, ;
        { {1, "Lorem", "Alice", "London", "UK", 92.50, .T., {^1985-03-12}, "Lorem ipsum dolor sit amet.", 1250.00, 9.5}, ;
          {2}, {3}, {4}, {5}, {6}, {7}, {8}, {9}, ;
          {10, "Tempor", "Jack", "Vienna", "Austria", 70.00, .T., {^1987-12-12}, "Excepteur sint occaecat cupidatat.", 1600.00, 7.0} })
    RETURN

FUNCTION TestVfpCompatSelectFields() AS VOID
    VfpCompatCreateContacts()
    SELECT id, lastname, city FROM Contacts INTO CURSOR cFlds
    VfpCompatVerifyFieldCount(3, "SELECT id, lastname, city should return 3 columns")
    VerifyTable(10, "SELECT specific fields should return every row", TRUE, ;
        { {1, "Lorem", "London"}, {2, "Ipsum", "Paris"}, {3, "Dolor", "Berlin"}, ;
          {4, "Amet", "Madrid"}, {5, "Sit", "Rome"}, {6, "Conse", "Brussels"}, ;
          {7, "Adipi", "Amsterdam"}, {8, "Scing", "London"}, {9, "Elit", "Paris"}, ;
          {10, "Tempor", "Vienna"} })
    RETURN

FUNCTION TestVfpCompatSelectWhereLogical() AS VOID
    VfpCompatCreateContacts()
    SELECT * FROM Contacts WHERE active = .T. INTO CURSOR cActive
    VerifyTable(6, "WHERE active = .T. should return the 6 active contacts", TRUE, ;
        { {1}, {2}, {4}, {6}, {8}, {10} })
    RETURN

FUNCTION TestVfpCompatSelectWhereString() AS VOID
    VfpCompatCreateContacts()
    SELECT * FROM Contacts WHERE city = 'London' INTO CURSOR cLondon
    VerifyTable(2, "WHERE city = 'London' should return 2 rows", TRUE, ;
        { {1, "Lorem"}, {8, "Scing"} })
    RETURN

FUNCTION TestVfpCompatSelectWhereNumeric() AS VOID
    VfpCompatCreateContacts()
    SELECT * FROM Contacts WHERE score > 80 INTO CURSOR cHigh
    VerifyTable(3, "WHERE score > 80 should return 3 rows", TRUE, ;
        { {1}, {4}, {6} })
    RETURN

// The minus sign belongs to the literal: score = -88 must not match score 88.
FUNCTION TestVfpCompatSelectWhereNegativeNumber() AS VOID
    VfpCompatCreateContacts()
    SELECT * FROM Contacts WHERE score = -88 INTO CURSOR cNegScore
    VerifyTable(0, "WHERE score = -88 should match no row", TRUE)
    RETURN

FUNCTION TestVfpCompatSelectWhereAnd() AS VOID
    VfpCompatCreateContacts()
    SELECT * FROM Contacts WHERE active = .T. AND country = 'UK' INTO CURSOR cUkActive
    VerifyTable(2, "WHERE active AND country = 'UK' should return 2 rows", TRUE, ;
        { {1}, {8} })
    RETURN

FUNCTION TestVfpCompatSelectWhereOr() AS VOID
    VfpCompatCreateContacts()
    SELECT * FROM Contacts WHERE city = 'Paris' OR city = 'Rome' INTO CURSOR cParisRome
    VerifyTable(3, "WHERE city = 'Paris' OR city = 'Rome' should return 3 rows", TRUE, ;
        { {2}, {5}, {9} })
    RETURN

FUNCTION TestVfpCompatSelectOrderByAsc() AS VOID
    VfpCompatCreateContacts()
    SELECT id, score FROM Contacts ORDER BY score ASC INTO CURSOR cAsc
    VerifyTable(10, "ORDER BY score ASC", TRUE, ;
        { {9, 33.00}, {7, 45.50}, {3, 55.25}, {5, 63.75}, {10, 70.00}, ;
          {2, 77.00}, {8, 79.00}, {4, 88.00}, {6, 91.00}, {1, 92.50} })
    RETURN

FUNCTION TestVfpCompatSelectOrderByDesc() AS VOID
    VfpCompatCreateContacts()
    SELECT id, score FROM Contacts ORDER BY score DESC INTO CURSOR cDesc
    VerifyTable(10, "ORDER BY score DESC", TRUE, ;
        { {1, 92.50}, {6, 91.00}, {4, 88.00}, {8, 79.00}, {2, 77.00}, ;
          {10, 70.00}, {5, 63.75}, {3, 55.25}, {7, 45.50}, {9, 33.00} })
    RETURN

// VFP 9 requires ORDER BY with TOP (error 1867 without it).
FUNCTION TestVfpCompatSelectTopN() AS VOID
    VfpCompatCreateContacts()
    SELECT TOP 3 * FROM Contacts ORDER BY id INTO CURSOR cTop3
    VerifyTable(3, "TOP 3 should return 3 rows", TRUE, ;
        { {1}, {2}, {3} })
    RETURN

// UK and France appear twice: 8 distinct countries.
FUNCTION TestVfpCompatSelectDistinct() AS VOID
    VfpCompatCreateContacts()
    SELECT DISTINCT country FROM Contacts INTO CURSOR cCountries
    VerifyTable(8, "DISTINCT country should return 8 rows", TRUE)
    RETURN

FUNCTION TestVfpCompatSelectIntoCursor() AS VOID
    VfpCompatCreateContacts()
    SELECT lastname, firstname FROM Contacts WHERE id = 1 INTO CURSOR cOne
    IF !Used("cOne") .OR. !(Alias() == "CONE")
        THROW Exception{"INTO CURSOR cOne should open cOne and select it (current alias: " + Alias() + ")"}
    ENDIF
    VerifyTable(1, "INTO CURSOR with WHERE id = 1", TRUE, ;
        { {"Lorem", "Alice"} })
    RETURN

// Country ascending, then score descending inside each country (France, UK).
FUNCTION TestVfpCompatOrderByAscDesc() AS VOID
    VfpCompatCreateContacts()
    SELECT country, score FROM Contacts ORDER BY country ASC, score DESC INTO CURSOR cObMulti
    VerifyTable(10, "ORDER BY country ASC, score DESC", TRUE, ;
        { {"Austria", 70.00}, {"Belgium", 91.00}, {"France", 77.00}, {"France", 33.00}, ;
          {"Germany", 55.25}, {"Holland", 45.50}, {"Italy", 63.75}, {"Spain", 88.00}, ;
          {"UK", 92.50}, {"UK", 79.00} })
    RETURN

// 20 PERCENT of 10 rows = 2 rows.
FUNCTION TestVfpCompatTopPercent() AS VOID
    VfpCompatCreateContacts()
    SELECT TOP 20 PERCENT * FROM Contacts ORDER BY id INTO CURSOR cTopPct
    VerifyTable(2, "TOP 20 PERCENT of 10 rows should return 2 rows", TRUE, ;
        { {1}, {2} })
    RETURN

// 30 PERCENT of 10 rows = 3 rows, highest scores first (no ties at the cutoff).
FUNCTION TestVfpCompatTopPercentOrdered() AS VOID
    VfpCompatCreateContacts()
    SELECT TOP 30 PERCENT id, score FROM Contacts ORDER BY score DESC INTO CURSOR cTopPctOrd
    VerifyTable(3, "TOP 30 PERCENT ORDER BY score DESC", TRUE, ;
        { {1, 92.50}, {6, 91.00}, {4, 88.00} })
    RETURN
