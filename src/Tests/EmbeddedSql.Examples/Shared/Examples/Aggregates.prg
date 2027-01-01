// Cross-check the full year's sales and receipts in cents before sampling.
FUNCTION VerifyAnnualTotals(showTotals AS LOGIC) AS VOID
    SELECT SUM(qty * price - discount) AS sales FROM orderlines INTO CURSOR invoiced
    Require((INT64)FIELD->sales == ExpectedSales:Invoiced, "annual sales")
    IF showTotals
        ShowRows("Annual invoiced sales")
    ENDIF
    DbCloseArea()
    SELECT SUM(paid) AS receipts FROM payments INTO CURSOR collected
    Require((INT64)FIELD->receipts == ExpectedSales:Received, "annual receipts")
    IF showTotals
        ShowRows("Annual receipts")
    ENDIF
    DbCloseArea()
    RETURN

// Sum each order before averaging so the average measures orders, not lines.
FUNCTION MonthlySales() AS VOID
    SELECT MONTH(o.ordered) AS period, SUM(s.amount) AS revenue, AVG(s.amount) AS avgorder, ;
        SUM(IIF(s.amount >= 20000, 1, 0)) AS largecount ;
        FROM sampleord o INNER JOIN ;
            (SELECT orderid, SUM(qty * price - discount) AS amount FROM sampleln GROUP BY orderid) s ;
            ON o.orderid = s.orderid ;
        GROUP BY MONTH(o.ordered) HAVING COUNT(*) > 1 ORDER BY period INTO CURSOR report
    RETURN

FUNCTION BestSellers() AS VOID
    // TOP 5 includes every tie at the cutoff. Order the ten returned
    // products by ID within each tie without changing the cutoff itself.
    SELECT prodid, units FROM ;
        (SELECT TOP 5 prodid, SUM(qty) AS units FROM orderlines ;
            GROUP BY prodid ORDER BY units DESC) leaders ;
        ORDER BY units DESC, prodid INTO CURSOR report
    RETURN
