USING System

FUNCTION DestinationExamples(sequence AS INT) AS VOID
    // An implicit result selects the read-only QUERY work area.
    SELECT DISTINCT city FROM customers ORDER BY city
    Require(Alias():ToUpperInvariant() == "QUERY" .AND. SqlRowCount() == 5, "sales territories")
    ShowRows("Sales territories in the default QUERY cursor")
    DbCloseArea()

    // An empty result leaves the previous array contents intact.
    VAR shortlist := NewShortlist()
    SELECT prodid, item FROM products WHERE prodid <= 3 ORDER BY prodid INTO ARRAY shortlist
    Require(SqlRowCount() == 3 .AND. (INT)shortlist[3, 1] == 3, "shortlist")
    ShowShortlist(shortlist, SqlRowCount())
    SELECT prodid, item FROM products WHERE prodid < 0 INTO ARRAY shortlist
    Require(SqlRowCount() == 0 .AND. (INT)shortlist[3, 1] == 3, "empty shortlist")
    Console.WriteLine("The second query returned 0 rows and left the shortlist intact.")

    // Persist a small export. Reopen it with ordinary xBase navigation.
    // Each run owns a new table, even when the previous export is kept.
    VAR exportName := IIF(sequence == 1, "reorder", "reorder" + sequence:ToString())
    SELECT prodid, item, price FROM products WHERE stock = 0 INTO TABLE (exportName)
    DbCloseArea()
    OpenReorderTable(exportName)
    ShowRows("Out-of-stock products saved in " + exportName + ".dbf")
    Require(RecCount() == ExpectedSales:OutOfStock, "out-of-stock export")
    DbCloseArea()
    RETURN
