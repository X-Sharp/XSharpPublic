// VfpCompatWhereTests.prg
//
// WHERE predicates on a DBF table: IS [NOT] NULL, [NOT] IN, [NOT] BETWEEN,
// date literals, parenthesized AND/OR groups.
// The sample data is described in VfpCompatData.prg.
//
USING System
USING XSharp.VFP

#include "FoxProSql.xh"

// Notes is a non-nullable memo, and rows 3 and 7 hold an empty memo.
// A non-nullable field is never NULL in VFP: an empty memo is not NULL.
FUNCTION TestVfpCompatWhereIsNull() AS VOID
    VfpCompatCreateContacts()
    SELECT id, firstname FROM Contacts WHERE notes IS NULL INTO CURSOR cNullNotes
    VerifyTable(0, "An empty memo in a non-nullable field is not NULL", TRUE)
    RETURN

FUNCTION TestVfpCompatWhereIsNotNull() AS VOID
    VfpCompatCreateContacts()
    SELECT id, firstname FROM Contacts WHERE notes IS NOT NULL INTO CURSOR cNotNullNotes
    VerifyTable(10, "Every row of a non-nullable field is NOT NULL", TRUE)
    RETURN

FUNCTION TestVfpCompatWhereIn() AS VOID
    VfpCompatCreateContacts()
    SELECT id, country FROM Contacts WHERE country IN ('UK','France','Spain') INTO CURSOR cIn
    VerifyTable(5, "IN ('UK','France','Spain')", TRUE, ;
        { {1, "UK"}, {2, "France"}, {4, "Spain"}, {8, "UK"}, {9, "France"} })
    RETURN

FUNCTION TestVfpCompatWhereNotIn() AS VOID
    VfpCompatCreateContacts()
    SELECT id, country FROM Contacts WHERE country NOT IN ('UK','France','Spain') INTO CURSOR cNotIn
    VerifyTable(5, "NOT IN ('UK','France','Spain')", TRUE, ;
        { {3, "Germany"}, {5, "Italy"}, {6, "Belgium"}, {7, "Holland"}, {10, "Austria"} })
    RETURN

// BETWEEN includes both bounds (score 70.00 is in).
FUNCTION TestVfpCompatWhereBetween() AS VOID
    VfpCompatCreateContacts()
    SELECT id, score FROM Contacts WHERE score BETWEEN 70 AND 92 INTO CURSOR cBetween
    VerifyTable(5, "BETWEEN 70 AND 92", TRUE, ;
        { {2, 77.00}, {4, 88.00}, {6, 91.00}, {8, 79.00}, {10, 70.00} })
    RETURN

FUNCTION TestVfpCompatWhereNotBetween() AS VOID
    VfpCompatCreateContacts()
    SELECT id, score FROM Contacts WHERE score NOT BETWEEN 70 AND 92 INTO CURSOR cNotBetween
    VerifyTable(5, "NOT BETWEEN 70 AND 92", TRUE, ;
        { {1, 92.50}, {3, 55.25}, {5, 63.75}, {7, 45.50}, {9, 33.00} })
    RETURN

FUNCTION TestVfpCompatWhereDateGreaterOrEqual() AS VOID
    VfpCompatCreateContacts()
    SELECT id, lastname FROM Contacts WHERE birthdate >= {^1990-01-01} INTO CURSOR cDateGe
    VerifyTable(4, "birthdate >= {^1990-01-01}", TRUE, ;
        { {2, "Ipsum"}, {5, "Sit"}, {7, "Adipi"}, {8, "Scing"} })
    RETURN

FUNCTION TestVfpCompatWhereDateBetween() AS VOID
    VfpCompatCreateContacts()
    SELECT id, lastname FROM Contacts WHERE birthdate BETWEEN {^1980-01-01} AND {^1990-12-31} INTO CURSOR cDateBetween
    VerifyTable(5, "birthdate BETWEEN {^1980-01-01} AND {^1990-12-31}", TRUE, ;
        { {1, "Lorem"}, {2, "Ipsum"}, {4, "Amet"}, {6, "Conse"}, {10, "Tempor"} })
    RETURN

FUNCTION TestVfpCompatWhereGroupedOrThenAnd() AS VOID
    VfpCompatCreateContacts()
    SELECT id FROM Contacts WHERE (country = 'UK' OR country = 'France') AND active = .T. INTO CURSOR grp1
    VerifyTable(3, "(UK OR France) AND active", TRUE, { {1}, {2}, {8} })
    RETURN

FUNCTION TestVfpCompatWhereAndThenGroupedOr() AS VOID
    VfpCompatCreateContacts()
    SELECT id FROM Contacts WHERE active = .T. AND (score > 80 OR country = 'UK') INTO CURSOR grp2
    VerifyTable(4, "active AND (score > 80 OR UK)", TRUE, { {1}, {4}, {6}, {8} })
    RETURN

FUNCTION TestVfpCompatWhereNestedGroups() AS VOID
    VfpCompatCreateContacts()
    SELECT id FROM Contacts WHERE (country = 'UK' OR (score > 85 AND active = .T.)) INTO CURSOR grp3
    VerifyTable(4, "(UK OR (score > 85 AND active))", TRUE, { {1}, {4}, {6}, {8} })
    RETURN
