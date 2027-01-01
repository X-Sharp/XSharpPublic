FUNCTION OpenOrders() AS VOID
    // The date tag narrows the range. Status still needs to be checked.
    SELECT orderid, ordered, custid FROM orders ;
        WHERE ordered BETWEEN {^2024-12-01} AND {^2024-12-31} AND status = "Open" ;
        ORDER BY ordered, orderid INTO CURSOR report
    RETURN

FUNCTION LatestOrders() AS VOID
    // The order ID tag can satisfy both the sort and the early stop.
    SELECT TOP 10 orderid, custid FROM orders ORDER BY orderid DESC INTO CURSOR report
    RETURN

FUNCTION OrderCount() AS VOID
    // No residual predicate here. An exact span can supply the count.
    SELECT COUNT(*) AS ordersin FROM orders WHERE orderid BETWEEN 101 AND 200 INTO CURSOR report
    RETURN
