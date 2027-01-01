USING System

// Each band covers $10. The generated orders have at most 12 units at $50.
FUNCTION TemporaryIndexExamples(diagnostics AS LOGIC) AS VOID
    LOCAL bandCount := 64 AS INT
    CREATE CURSOR bands (lo I, hi I)
    TRY
        FOR VAR lo := 0 TO (bandCount - 1) * 1000 STEP 1000
            INSERT INTO bands VALUES (lo, lo + 1000)
        NEXT

        // Compute once, outside the timer. No persistent tag covers this sum.
        SELECT orderid, SUM(qty * price - discount) AS amount FROM orderlines ;
            GROUP BY orderid INTO CURSOR invoices
        TRY
            // Count occupied bands independently of the range predicates below.
            SELECT DISTINCT INT(amount / 1000) AS band FROM invoices INTO CURSOR occupied
            VAR emptyCount := bandCount - (INT)RecCount()
            DbCloseArea("occupied")
            Console.WriteLine("{0:N0} invoices across {1} possible $10 bands.", SalesOrderCount, bandCount)
            VAR comparison := ReportComparison{diagnostics, TRUE}
            comparison:Compare("Orders by value band", bandCount, { => OrdersByBand() })
            comparison:Compare("Empty value bands", emptyCount, { => EmptyBands() })
        FINALLY
            DbCloseArea("invoices")
        END TRY
    FINALLY
        DbCloseArea("bands")
    END TRY
    RETURN

// Find all invoices in each half-open interval, including bands with zero sales.
FUNCTION OrdersByBand() AS VOID
    SELECT b.lo, b.hi, COUNT(i.orderid) AS ordersin FROM bands b ;
        LEFT JOIN invoices i ON i.amount >= b.lo AND i.amount < b.hi ;
        GROUP BY b.lo, b.hi ORDER BY b.lo INTO CURSOR report
    RETURN

// An empty band requires ruling out every invoice unless an index can seek it.
FUNCTION EmptyBands() AS VOID
    SELECT b.lo, b.hi FROM bands b ;
        WHERE NOT EXISTS (SELECT i.orderid FROM invoices i ;
            WHERE i.amount >= b.lo AND i.amount < b.hi) ;
        ORDER BY b.lo INTO CURSOR report
    RETURN
