// VfpCompatJoinTests.prg
//
// JOINs between DBF tables: INNER, LEFT/RIGHT OUTER, self-join, chains of three
// tables, expression columns over joined tables, JOIN results INTO CURSOR.
// The sample data is described in VfpCompatData.prg. Contacts 6..10 have no
// order, and order 7 (ContactId 99) has no contact.
//
// JOIN results without ORDER BY have no defined row order, so these scenarios
// check the row count and count rows by condition (VfpCompatVerifyCount).
//
USING System
USING XSharp.VFP

#include "FoxProSql.xh"

// The SQL UDC binds field names at runtime, outside the compiler's local scope analysis.
#pragma warnings disable: 9073

CLASS VfpCompatMultiplierHolder
    PUBLIC Multiplier := 1 AS INT
END CLASS

FUNCTION TestVfpCompatInnerJoin() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT * FROM Contacts c INNER JOIN Orders o ON c.ID = o.CONTACTID INTO CURSOR jResult
    VerifyTable(6, "INNER JOIN should return one row per matched order")
    VfpCompatVerifyCount(2, {|| ContactId == 1}, "Contact 1 has 2 orders")
    VfpCompatVerifyCount(0, {|| ContactId == 99}, "Order 7 has no contact")
    DbCloseArea()
    RETURN

FUNCTION TestVfpCompatInnerJoinWhere() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT * FROM Contacts c INNER JOIN Orders o ON c.ID = o.CONTACTID WHERE o.SHIPPED = .T. INTO CURSOR jResult2
    VerifyTable(4, "INNER JOIN WHERE o.SHIPPED = .T.")
    VfpCompatVerifyCount(4, {|| OrderId == 1 .OR. OrderId == 3 .OR. OrderId == 5 .OR. OrderId == 6}, "Shipped orders are 1, 3, 5, 6")
    DbCloseArea()
    RETURN

FUNCTION TestVfpCompatInnerJoinFields() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT c.LASTNAME, c.FIRSTNAME, o.PRODUCT FROM Contacts c INNER JOIN Orders o ON c.ID = o.CONTACTID INTO CURSOR jResult3
    VfpCompatVerifyFieldCount(3, "INNER JOIN with 3 qualified columns")
    VerifyTable(6, "INNER JOIN with qualified columns")
    VfpCompatVerifyCount(1, {|| AllTrim(LastName) == "Lorem" .AND. AllTrim(Product) == "Gadget Pro"}, "Lorem / Gadget Pro")
    VfpCompatVerifyCount(1, {|| AllTrim(LastName) == "Dolor" .AND. AllTrim(Product) == "Super Tool"}, "Dolor / Super Tool")
    DbCloseArea()
    RETURN

// Every contact is kept; contacts 6..10 have no order and get NULL order columns.
FUNCTION TestVfpCompatLeftOuterJoin() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT c.ID, c.LASTNAME, o.ORDERID FROM Contacts c LEFT OUTER JOIN Orders o ON c.ID = o.CONTACTID INTO CURSOR ljResult
    VerifyTable(11, "LEFT OUTER JOIN: 6 matched rows + 5 contacts without order")
    VfpCompatVerifyCount(5, {|| IsNull(OrderId) .AND. Id >= 6}, "Contacts 6..10 should have a NULL OrderId")
    DbCloseArea()
    RETURN

// Every order is kept; order 7 (ContactId 99) gets a NULL LastName.
FUNCTION TestVfpCompatRightOuterJoin() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT c.LASTNAME, o.ORDERID, o.CONTACTID FROM Contacts c RIGHT OUTER JOIN Orders o ON c.ID = o.CONTACTID INTO CURSOR rjResult
    VerifyTable(7, "RIGHT OUTER JOIN should return every order")
    VfpCompatVerifyCount(1, {|| IsNull(LastName)}, "Exactly one order has no contact")
    VfpCompatVerifyCount(1, {|| IsNull(LastName) .AND. OrderId == 7 .AND. ContactId == 99}, "The order without contact is order 7")
    DbCloseArea()
    RETURN

FUNCTION TestVfpCompatJoinOrderByTwoColumns() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT o.contactid, o.amount FROM Orders o INNER JOIN Contacts c ON o.contactid = c.id ;
        ORDER BY o.contactid ASC, o.amount DESC INTO CURSOR cObJoinMulti
    VerifyTable(6, "JOIN ORDER BY o.contactid ASC, o.amount DESC", TRUE, ;
        { {1, 899.99}, {1, 150.00}, {2, 230.50}, {3, 560.00}, {4, 340.00}, {5, 120.00} })
    RETURN

// The same table joined twice under two aliases is scanned independently:
// contact 1 has 2 orders, so 2 x 2 = 4 rows.
FUNCTION TestVfpCompatSelfJoin() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT c.LASTNAME, o.PRODUCT, o2.PRODUCT AS PRODUCT2 ;
        FROM Contacts c ;
        LEFT OUTER JOIN Orders o  ON c.ID = o.CONTACTID ;
        LEFT OUTER JOIN Orders o2 ON c.ID = o2.CONTACTID ;
        WHERE c.ID = 1 INTO CURSOR jSelfJoin
    VerifyTable(4, "Orders joined twice: 2 x 2 rows for contact 1")
    VfpCompatVerifyCount(1, {|| AllTrim(Product) == "Widget A" .AND. AllTrim(Product2) == "Gadget Pro"}, "Widget A / Gadget Pro")
    VfpCompatVerifyCount(1, {|| AllTrim(Product) == "Gadget Pro" .AND. AllTrim(Product2) == "Widget A"}, "Gadget Pro / Widget A")
    DbCloseArea()
    RETURN

// The second ON clause refers to the first joined table (o), not to the FROM table.
FUNCTION TestVfpCompatChainedJoinThreeTables() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    VfpCompatCreateCustomers()
    SELECT c.LASTNAME, o.PRODUCT, cu.ISACTIVE ;
        FROM Contacts c ;
        INNER JOIN Orders o ON c.ID = o.CONTACTID ;
        INNER JOIN Customers cu ON o.CONTACTID = cu.CUSTOMERID ;
        WHERE c.ID = 1 INTO CURSOR jChain3
    VerifyTable(2, "3 chained tables: 2 orders x 1 customer for contact 1")
    VfpCompatVerifyCount(2, {|| AllTrim(LastName) == "Lorem" .AND. IsActive}, "Both rows come from active customer 1")
    DbCloseArea()
    RETURN

FUNCTION TestVfpCompatInnerJoinArithmeticColumn() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT Orders.orderid, (Orders.amount * 2) AS DblAmount ;
        FROM Orders INNER JOIN Contacts ON Orders.contactid = Contacts.id ;
        WHERE Orders.orderid = 1
    VerifyTable(1, "INNER JOIN with (Orders.amount * 2)", TRUE, { {1, 300.00} })
    RETURN

FUNCTION TestVfpCompatLeftOuterJoinArithmeticMatched() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT Contacts.id, (Orders.amount * 2) AS DblAmount ;
        FROM Contacts LEFT OUTER JOIN Orders ON Contacts.id = Orders.contactid ;
        WHERE Contacts.id = 2
    VerifyTable(1, "LEFT OUTER JOIN, matched row, (Orders.amount * 2)", TRUE, { {2, 461.00} })
    RETURN

// The expression over the missing side is NULL, not a value read from a record
// the outer table happens to be positioned on.
FUNCTION TestVfpCompatLeftOuterJoinArithmeticUnmatched() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT Contacts.id, (Orders.amount * 2) AS DblAmount ;
        FROM Contacts LEFT OUTER JOIN Orders ON Contacts.id = Orders.contactid ;
        WHERE Contacts.id = 6
    VerifyTable(1, "LEFT OUTER JOIN, unmatched row, (Orders.amount * 2) is NULL", TRUE, { {6, .NULL.} })
    RETURN

FUNCTION TestVfpCompatRightOuterJoinArithmeticColumn() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT Contacts.lastname, (Orders.amount * 2) AS DblAmount ;
        FROM Contacts RIGHT OUTER JOIN Orders ON Contacts.id = Orders.contactid
    VerifyTable(7, "RIGHT OUTER JOIN with an expression column should return every order")
    VfpCompatVerifyCount(1, {|| IsNull(LastName) .AND. DblAmount == 150.00}, "Order 7: no contact, 75.00 * 2")
    VfpCompatVerifyCount(1, {|| AllTrim(LastName) == "Dolor" .AND. DblAmount == 1120.00}, "Order 6: Dolor, 560.00 * 2")
    DbCloseArea()
    RETURN

// object.property of a memory variable inside an expression, next to
// table.field references: the dot must not be taken as alias.field.
FUNCTION TestVfpCompatJoinObjectPropertyInExpression() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    PUBLIC gVfpCompatHolder
    gVfpCompatHolder := VfpCompatMultiplierHolder{}
    gVfpCompatHolder.Multiplier := 3
    TRY
        SELECT Orders.orderid, (Orders.amount * gVfpCompatHolder.Multiplier) AS Combined ;
            FROM Orders INNER JOIN Contacts ON Orders.contactid = Contacts.id ;
            WHERE Orders.orderid = 1
        VerifyTable(1, "(Orders.amount * gVfpCompatHolder.Multiplier)", TRUE, { {1, 450.00} })
    FINALLY
        RELEASE gVfpCompatHolder
    END TRY
    RETURN

// Plain columns of a JOIN keep their source types in the result cursor.
FUNCTION TestVfpCompatJoinIntoCursorNumericColumns() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT Orders.orderid, Orders.amount ;
        FROM Orders INNER JOIN Contacts ON Orders.contactid = Contacts.id ;
        WHERE Orders.orderid = 1 INTO CURSOR cJoinNumTest
    VerifyFieldType("cJoinNumTest", "orderid", "I", "Orders.orderid should stay Integer")
    VerifyFieldType("cJoinNumTest", "amount", "N", "Orders.amount should stay Numeric")
    VerifyTable(1, "JOIN INTO CURSOR with numeric columns", TRUE, { {1, 150.00} })
    RETURN

FUNCTION TestVfpCompatJoinIntoCursorArithmeticColumn() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    SELECT Orders.orderid, (Orders.amount * 2) AS DblAmount ;
        FROM Orders INNER JOIN Contacts ON Orders.contactid = Contacts.id ;
        WHERE Orders.orderid = 1 INTO CURSOR cJoinArithTest
    VerifyFieldType("cJoinArithTest", "DblAmount", "N", "(Orders.amount * 2) should be Numeric")
    VerifyTable(1, "JOIN INTO CURSOR with an arithmetic column", TRUE, { {1, 300.00} })
    RETURN

// RIGHT OUTER JOIN followed by a LEFT OUTER JOIN: order 7 has neither a contact
// nor a customer (CustomerId 1..5); every other order has both.
FUNCTION TestVfpCompatRightOuterThenLeftOuter() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    VfpCompatCreateCustomers()
    SELECT Orders.orderid, Contacts.lastname, Customers.isactive ;
        FROM Contacts RIGHT OUTER JOIN Orders ON Contacts.id = Orders.contactid ;
        LEFT OUTER JOIN Customers ON Orders.contactid = Customers.customerid
    VerifyTable(7, "RIGHT OUTER + LEFT OUTER should return every order")
    VfpCompatVerifyCount(1, {|| OrderId == 7 .AND. IsNull(LastName) .AND. IsNull(IsActive)}, "Order 7: NULL contact and customer")
    VfpCompatVerifyCount(6, {|| !IsNull(LastName) .AND. !IsNull(IsActive)}, "Other orders: matched contact and customer")
    DbCloseArea()
    RETURN

// RIGHT OUTER JOIN followed by an INNER JOIN: the INNER JOIN removes order 7.
FUNCTION TestVfpCompatRightOuterThenInner() AS VOID
    VfpCompatCreateContacts()
    VfpCompatCreateOrders()
    VfpCompatCreateCustomers()
    SELECT Orders.orderid ;
        FROM Contacts RIGHT OUTER JOIN Orders ON Contacts.id = Orders.contactid ;
        INNER JOIN Customers ON Orders.contactid = Customers.customerid
    VerifyTable(6, "RIGHT OUTER + INNER should drop order 7")
    VfpCompatVerifyCount(0, {|| OrderId == 7}, "Order 7 has no customer")
    DbCloseArea()
    RETURN
