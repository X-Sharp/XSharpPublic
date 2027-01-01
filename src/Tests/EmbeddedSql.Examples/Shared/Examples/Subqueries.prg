// The same category appears many times. Its average can be reused.
FUNCTION AboveAverage() AS VOID
    SELECT p.prodid, p.item, p.price FROM products p ;
        WHERE p.price > (SELECT AVG(q.price) FROM products q WHERE q.category = p.category) ;
        ORDER BY p.prodid INTO CURSOR report
    RETURN

// Check the last eight products, including the four reserved for this example.
FUNCTION UnsoldProducts(firstProduct AS INT) AS VOID
    SELECT p.prodid, p.item FROM ;
        (SELECT prodid, item FROM products WHERE prodid >= m.firstProduct) p ;
        WHERE NOT EXISTS (SELECT l.orderid FROM orderlines l WHERE l.prodid = p.prodid) ;
        ORDER BY p.prodid INTO CURSOR report
    RETURN
