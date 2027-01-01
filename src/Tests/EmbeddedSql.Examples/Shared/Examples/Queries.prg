// The parenthesized name supplies a trusted alias. The m. qualifier
// resolves the price threshold as a caller variable, even if a field has that name.
FUNCTION QueryExamples(sourceName AS STRING, limitCents AS INT) AS VOID
    SELECT TOP 5 prodid, item, price, IIF(stock = 0, "Out", "Available") AS supply ;
        FROM (sourceName) WHERE price > m.limitCents AND category IN ("Chair", "Shelf") ;
        ORDER BY price DESC, prodid INTO CURSOR premium
    Require(SqlRowCount() == 5, "premium products")
    ShowRows("Five highest-priced chairs and shelves above the threshold")
    DbCloseArea()

    // Pair alternatives once. Reversing the product IDs would duplicate each pair.
    SELECT a.item AS original, b.item AS substitute FROM products a ;
        INNER JOIN products b ON a.category = b.category AND a.prodid < b.prodid ;
        WHERE a.stock = 0 AND b.stock > 0 INTO CURSOR substitutes
    Require(SqlRowCount() > 0, "self join")
    ShowRows("In-stock substitutes for sold-out products")
    DbCloseArea()

    // Look up the three items on one order. The subquery supplies a set
    // of product IDs, so a repeated item would appear only once.
    SELECT item, price FROM products WHERE prodid IN ;
        (SELECT prodid FROM orderlines WHERE orderid = 42) ORDER BY item INTO CURSOR basket
    Require(SqlRowCount() == 3, "order contents")
    ShowRows("Items in order 42")
    DbCloseArea()
    RETURN
