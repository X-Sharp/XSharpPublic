USING System
USING XSharp

// Each form populates the same two-column receiving list.
FUNCTION InsertExamples() AS VOID
    CREATE CURSOR arrivals (prodid I, qty I)

    // A numeric field rejects text. Handle the SQL error before importing.
    TRY
        INSERT INTO arrivals VALUES (1, "ten")
        THROW Exception{"Expected a type mismatch"}
    CATCH failure AS Error
        Require(failure:SubCode == 9 .AND. RecCount() == 0, "invalid quantity")
        Console.WriteLine("Rejected text in a numeric quantity field (error 9). No row was added.")
    END TRY
    INSERT INTO arrivals VALUES (1, 10)
    INSERT INTO arrivals (qty, prodid) VALUES (20, 2)

    VAR batch := DeliveryBatch()
    INSERT INTO arrivals FROM ARRAY batch
    Require(SqlRowCount() == 2, "batch insert")
    Console.WriteLine("Added {0} rows from the delivery array.", SqlRowCount())

    // NAME and MEMVAR match by field name and preserve the previous tally.
    VAR delivery := NewDelivery(5, 50)
    INSERT INTO arrivals FROM NAME delivery
    ReceiveItem(6, 60)
    Require(SqlRowCount() == 2, "single-row tally")

    INSERT INTO arrivals (prodid, qty) SELECT prodid, 10 FROM products WHERE prodid BETWEEN 7 AND 9
    Require(SqlRowCount() == 3, "insert from query")
    Console.WriteLine("Added {0} rows from the product query.", SqlRowCount())
    SELECT SUM(qty) AS units FROM arrivals INTO CURSOR received
    Require((INT)FIELD->units == 240, "total received")
    ShowRows("Arrivals from VALUES, ARRAY, NAME, MEMVAR and SELECT", "arrivals")
    ShowRows("Total units received")
    DbCloseArea("received")
    DbCloseArea("arrivals")
    RETURN

STATIC FUNCTION ReceiveItem(prodid AS INT, qty AS INT) AS VOID
    INSERT INTO arrivals FROM MEMVAR
    RETURN
