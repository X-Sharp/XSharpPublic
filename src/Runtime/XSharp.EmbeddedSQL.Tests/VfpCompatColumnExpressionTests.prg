// VfpCompatColumnExpressionTests.prg
//
// Expressions in the SELECT list (function calls, nested calls, arithmetic with
// and without parentheses), and expression columns in ORDER BY.
// The sample data is described in VfpCompatData.prg.
//
USING System
USING XSharp.VFP

#include "FoxProSql.xh"

FUNCTION TestVfpCompatColumnFunctionCall() AS VOID
    VfpCompatCreateContacts()
    SELECT AllTrim(lastname) AS n FROM Contacts WHERE id = 1 INTO CURSOR cExpr1
    VerifyTable(1, "AllTrim(lastname) AS n", TRUE, { {"Lorem"} })
    RETURN

// The AS name becomes the cursor field name.
FUNCTION TestVfpCompatColumnExpressionAlias() AS VOID
    VfpCompatCreateContacts()
    SELECT AllTrim(city) AS loc FROM Contacts WHERE id = 1 INTO CURSOR cExpr2
    VfpCompatVerifyFieldCount(1, "AllTrim(city) AS loc")
    IF !(Upper(FieldName(1)) == "LOC")
        THROW Exception{"AllTrim(city) AS loc should create field LOC, got " + FieldName(1)}
    ENDIF
    VerifyTable(1, "AllTrim(city) AS loc", TRUE, { {"London"} })
    RETURN

// An expression column can take the name of a source field (city).
FUNCTION TestVfpCompatColumnPlainAndExpression() AS VOID
    VfpCompatCreateContacts()
    SELECT id, AllTrim(city) AS city FROM Contacts WHERE id = 1 INTO CURSOR cExpr3
    VfpCompatVerifyFieldCount(2, "id, AllTrim(city) AS city")
    VerifyTable(1, "id, AllTrim(city) AS city", TRUE, { {1, "London"} })
    RETURN

FUNCTION TestVfpCompatColumnNestedFunctionCalls() AS VOID
    VfpCompatCreateContacts()
    SELECT Left(AllTrim(lastname), 3) AS abbr FROM Contacts WHERE id = 1 INTO CURSOR cExpr4
    VerifyTable(1, "Left(AllTrim(lastname), 3)", TRUE, { {"Lor"} })
    RETURN

FUNCTION TestVfpCompatColumnExpressionWithWhere() AS VOID
    VfpCompatCreateContacts()
    SELECT AllTrim(country) AS ctry FROM Contacts WHERE country = 'UK' INTO CURSOR cExpr5
    VerifyTable(2, "AllTrim(country) WHERE country = 'UK'", TRUE, { {"UK"}, {"UK"} })
    RETURN

FUNCTION TestVfpCompatColumnExpressionWithOrderBy() AS VOID
    VfpCompatCreateContacts()
    SELECT AllTrim(lastname) AS n, score FROM Contacts ORDER BY score ASC INTO CURSOR cExpr6
    VerifyTable(10, "AllTrim(lastname), score ORDER BY score", TRUE, ;
        { {"Elit", 33.00}, {"Adipi", 45.50}, {"Dolor", 55.25}, {"Sit", 63.75}, {"Tempor", 70.00}, ;
          {"Ipsum", 77.00}, {"Scing", 79.00}, {"Amet", 88.00}, {"Conse", 91.00}, {"Lorem", 92.50} })
    RETURN

FUNCTION TestVfpCompatColumnArithmeticParenthesized() AS VOID
    VfpCompatCreateContacts()
    SELECT (score * 2) AS DblScore FROM Contacts WHERE id = 1 INTO CURSOR cExpr7
    VerifyTable(1, "(score * 2)", TRUE, { {185.00} })
    RETURN

FUNCTION TestVfpCompatColumnArithmeticBare() AS VOID
    VfpCompatCreateContacts()
    SELECT score * 2 AS DblScore FROM Contacts WHERE id = 1 INTO CURSOR cExpr8
    VerifyTable(1, "score * 2", TRUE, { {185.00} })
    RETURN

// Amount is a Currency (Y) field.
FUNCTION TestVfpCompatColumnArithmeticSubtract() AS VOID
    VfpCompatCreateContacts()
    SELECT (amount - 50) AS AdjAmount FROM Contacts WHERE id = 1 INTO CURSOR cExpr9
    VerifyTable(1, "(amount - 50)", TRUE, { {1200.00} })
    RETURN

FUNCTION TestVfpCompatColumnArithmeticDivide() AS VOID
    VfpCompatCreateContacts()
    SELECT (amount / 2) AS HalfAmount FROM Contacts WHERE id = 1 INTO CURSOR cExpr10
    VerifyTable(1, "(amount / 2)", TRUE, { {625.00} })
    RETURN

// ORDER BY an expression column, by its alias or its position. VFP 9 accepts
// only result columns in ORDER BY, not the expression itself (error 1808).
FUNCTION TestVfpCompatOrderByExpressionAlias() AS VOID
    VfpCompatCreateContacts()
    SELECT id, AllTrim(lastname) AS n FROM Contacts ORDER BY n ASC INTO CURSOR cObExpr1
    VerifyTable(10, "ORDER BY n ASC (AllTrim(lastname) AS n)", TRUE, ;
        { {7}, {4}, {6}, {3}, {9}, {2}, {1}, {8}, {5}, {10} })
    RETURN

FUNCTION TestVfpCompatOrderByExpressionPositionDesc() AS VOID
    VfpCompatCreateContacts()
    SELECT id, AllTrim(lastname) AS n FROM Contacts ORDER BY 2 DESC INTO CURSOR cObExpr2
    VerifyTable(10, "ORDER BY 2 DESC (AllTrim(lastname) AS n)", TRUE, ;
        { {10}, {5}, {8}, {1}, {2}, {9}, {3}, {6}, {4}, {7} })
    RETURN

FUNCTION TestVfpCompatOrderByExpressionAliasDesc() AS VOID
    VfpCompatCreateContacts()
    SELECT AllTrim(lastname) AS n FROM Contacts ORDER BY n DESC INTO CURSOR cObExpr3
    VfpCompatVerifyFieldCount(1, "ORDER BY a SELECT column adds no column")
    VerifyTable(10, "ORDER BY n DESC (AllTrim(lastname) AS n)", TRUE, ;
        { {"Tempor"}, {"Sit"}, {"Scing"}, {"Lorem"}, {"Ipsum"}, {"Elit"}, {"Dolor"}, {"Conse"}, {"Amet"}, {"Adipi"} })
    RETURN

// object.property of a LOCAL in a SELECT expression: the name is a variable,
// not an alias, so the dot is a property access.
FUNCTION TestVfpCompatColumnObjectPropertyOfLocal() AS VOID
    VfpCompatCreateContacts()
    LOCAL oHolder := VfpCompatMultiplierHolder{} AS VfpCompatMultiplierHolder
    oHolder.Multiplier := 3
    SELECT id, (score * oHolder.Multiplier) AS x FROM Contacts WHERE id = 1 INTO CURSOR cObjProp
    VerifyTable(1, "(score * oHolder.Multiplier)", TRUE, { {1, 277.50} })
    RETURN
