// VfpCompatAggregateTests.prg
//
// Aggregates on a DBF table: COUNT/SUM/AVG/MIN/MAX, GROUP BY (columns, and
// expression columns by alias or position), HAVING (aggregates, function calls,
// negative literals).
// The sample data is described in VfpCompatData.prg.
//
// GROUP BY without ORDER BY: the expected rows are listed in ascending order of
// the group key, which is the order VFP 9 and X# both produce for these keys.
//
USING System
USING XSharp.VFP

#include "FoxProSql.xh"

FUNCTION TestVfpCompatAggCountStar() AS VOID
    VfpCompatCreateContacts()
    SELECT COUNT(*) AS total FROM Contacts INTO CURSOR cCnt
    VerifyTable(1, "COUNT(*) without GROUP BY", TRUE, { {10} })
    RETURN

// 92.5+77+55.25+88+63.75+91+45.5+79+33+70 = 695
FUNCTION TestVfpCompatAggSum() AS VOID
    VfpCompatCreateContacts()
    SELECT SUM(score) AS total FROM Contacts INTO CURSOR cSum
    VerifyTable(1, "SUM(score)", TRUE, { {695.00} })
    RETURN

FUNCTION TestVfpCompatAggAvg() AS VOID
    VfpCompatCreateContacts()
    SELECT AVG(score) AS avg FROM Contacts INTO CURSOR cAvg
    VerifyTable(1, "AVG(score)", TRUE, { {69.50} })
    RETURN

FUNCTION TestVfpCompatAggMinMax() AS VOID
    VfpCompatCreateContacts()
    SELECT MIN(score) AS lo, MAX(score) AS hi FROM Contacts INTO CURSOR cMinMax
    VerifyTable(1, "MIN(score), MAX(score)", TRUE, { {33.00, 92.50} })
    RETURN

FUNCTION TestVfpCompatAggGroupByCount() AS VOID
    VfpCompatCreateContacts()
    SELECT country, COUNT(*) AS n FROM Contacts GROUP BY country INTO CURSOR cGrpCnt
    VerifyTable(8, "COUNT(*) GROUP BY country", TRUE, ;
        { {"Austria", 1}, {"Belgium", 1}, {"France", 2}, {"Germany", 1}, ;
          {"Holland", 1}, {"Italy", 1}, {"Spain", 1}, {"UK", 2} })
    RETURN

// ContactId 99 has no contact; it is still a group of Orders.
FUNCTION TestVfpCompatAggGroupBySum() AS VOID
    VfpCompatCreateOrders()
    SELECT contactid, SUM(amount) AS total FROM Orders GROUP BY contactid INTO CURSOR cGrpSum
    VerifyTable(6, "SUM(amount) GROUP BY contactid", TRUE, ;
        { {1, 1049.99}, {2, 230.50}, {3, 560.00}, {4, 340.00}, {5, 120.00}, {99, 75.00} })
    RETURN

FUNCTION TestVfpCompatHavingCountStar() AS VOID
    VfpCompatCreateContacts()
    SELECT country, COUNT(*) AS n FROM Contacts GROUP BY country HAVING COUNT(*) > 1 INTO CURSOR cHavCnt
    VerifyTable(2, "HAVING COUNT(*) > 1", TRUE, ;
        { {"France", 2}, {"UK", 2} })
    RETURN

FUNCTION TestVfpCompatHavingSumAmount() AS VOID
    VfpCompatCreateOrders()
    SELECT contactid, SUM(amount) AS total FROM Orders GROUP BY contactid HAVING SUM(amount) > 500 INTO CURSOR cHavSum
    VerifyTable(2, "HAVING SUM(amount) > 500", TRUE, ;
        { {1, 1049.99}, {3, 560.00} })
    RETURN

// France has one active and one inactive contact: 9 (country, active) groups.
FUNCTION TestVfpCompatGroupByTwoColumns() AS VOID
    VfpCompatCreateContacts()
    SELECT country, active, COUNT(*) AS cnt FROM Contacts GROUP BY country, active INTO CURSOR cGb2
    VerifyTable(9, "GROUP BY country, active", TRUE, ;
        { {"Austria", .T., 1}, {"Belgium", .T., 1}, {"France", .F., 1}, {"France", .T., 1}, ;
          {"Germany", .F., 1}, {"Holland", .F., 1}, {"Italy", .F., 1}, {"Spain", .T., 1}, ;
          {"UK", .T., 2} })
    RETURN

FUNCTION TestVfpCompatGroupByTwoColumnsHaving() AS VOID
    VfpCompatCreateContacts()
    SELECT country, active, COUNT(*) AS cnt FROM Contacts GROUP BY country, active HAVING COUNT(*) > 1 INTO CURSOR cGb2Hav
    VerifyTable(1, "GROUP BY country, active HAVING COUNT(*) > 1", TRUE, ;
        { {"UK", .T., 2} })
    RETURN

// GROUP BY an expression column, by its alias. VFP 9 does not accept the
// expression itself in GROUP BY (error 1806).
FUNCTION TestVfpCompatGroupByExpressionAlias() AS VOID
    VfpCompatCreateContacts()
    SELECT AllTrim(country) AS c, COUNT(*) AS n FROM Contacts GROUP BY c INTO CURSOR cGbExpr1
    VerifyTable(8, "GROUP BY c (AllTrim(country) AS c)", TRUE, ;
        { {"Austria", 1}, {"Belgium", 1}, {"France", 2}, {"Germany", 1}, ;
          {"Holland", 1}, {"Italy", 1}, {"Spain", 1}, {"UK", 2} })
    RETURN

// GROUP BY an expression column, by its position.
FUNCTION TestVfpCompatGroupByExpressionPosition() AS VOID
    VfpCompatCreateContacts()
    SELECT AllTrim(country) AS c, SUM(score) AS s FROM Contacts GROUP BY 1 INTO CURSOR cGbExpr2
    VerifyTable(8, "SUM(score) GROUP BY 1 (AllTrim(country))", TRUE, ;
        { {"Austria", 70.00}, {"Belgium", 91.00}, {"France", 110.00}, {"Germany", 55.25}, ;
          {"Holland", 45.50}, {"Italy", 63.75}, {"Spain", 88.00}, {"UK", 171.50} })
    RETURN

// HAVING on a non-aggregate function call that is also a SELECT column.
FUNCTION TestVfpCompatHavingFunctionCall() AS VOID
    VfpCompatCreateContacts()
    SELECT UPPER(city) AS c, COUNT(*) AS n FROM Contacts GROUP BY city HAVING UPPER(city) = 'LONDON' INTO CURSOR cHavFn
    VerifyTable(1, "HAVING UPPER(city) = 'LONDON'", TRUE, ;
        { {"LONDON", 2} })
    RETURN

// The minus sign belongs to the literal: COUNT(*) > -1 keeps every group.
FUNCTION TestVfpCompatHavingNegativeNumber() AS VOID
    VfpCompatCreateContacts()
    SELECT country, COUNT(*) AS n FROM Contacts GROUP BY country HAVING COUNT(*) > -1 INTO CURSOR cHavNeg
    VerifyTable(8, "HAVING COUNT(*) > -1 should keep all 8 groups", TRUE)
    RETURN
