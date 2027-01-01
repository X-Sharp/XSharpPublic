USING System

// Only a writable copy changes. The stock in products remains available
// for repeatable comparisons throughout the rest of the walkthrough.
FUNCTION UpdateExamples() AS VOID
    SELECT prodid, stock FROM products WHERE prodid <= 5 INTO CURSOR inventory READWRITE
    ShowRows("Starting stock")
    CREATE CURSOR deliveries (prodid I, qty I)
    INSERT INTO deliveries VALUES (1, 10)
    INSERT INTO deliveries VALUES (2, 20)
    ShowRows("Incoming deliveries")

    UPDATE i SET stock = i.stock + d.qty FROM inventory i INNER JOIN deliveries d ON i.prodid = d.prodid
    Require(SqlRowCount() == 2, "received stock")
    Console.WriteLine("Applied deliveries to {0} products.", SqlRowCount())
    UPDATE inventory SET stock = 6 WHERE stock < 6
    Require(SqlRowCount() == 3, "minimum stock")
    Console.WriteLine("Raised {0} products to the minimum stock level.", SqlRowCount())
    ShowRows("Adjusted stock", "inventory")
    SELECT SUM(stock) AS units FROM inventory INTO CURSOR onhand
    Require((INT)FIELD->units == 51, "adjusted inventory")
    ShowRows("Total units on hand")
    DbCloseArea("onhand")

    // A multi-source DELETE names its target before FROM.
    DELETE d FROM deliveries d, inventory i WHERE d.prodid = i.prodid AND i.stock > 20
    Require(SqlRowCount() == 1, "matched delivery")
    ShowRemainingDeliveries(1)
    DELETE FROM deliveries WHERE prodid = 1
    Require(SqlRowCount() == 1, "remaining delivery")
    ShowRemainingDeliveries(0)
    DbCloseArea("deliveries")
    DbCloseArea("inventory")
    RETURN

STATIC FUNCTION ShowRemainingDeliveries(expected AS INT) AS VOID
    Console.WriteLine("Deleted {0} delivery.", SqlRowCount())
    // DELETE marks DBF records. Exclude marked records from this result.
    SELECT prodid, qty FROM deliveries WHERE NOT DELETED() INTO CURSOR remaining
    Require(SqlRowCount() == expected, "visible deliveries")
    ShowRows("Remaining deliveries")
    DbCloseArea()
    RETURN
