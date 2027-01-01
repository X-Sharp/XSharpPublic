// Count a customer once even when they bought in both months.
FUNCTION SeasonalCustomers() AS VOID
    SELECT custid FROM orders WHERE ordered < {^2024-02-01} ;
        UNION SELECT custid FROM orders WHERE ordered >= {^2024-12-01} ;
        ORDER BY 1 INTO CURSOR report
    RETURN

// UNION ALL keeps every event. The two halves cover the whole year.
FUNCTION OrderActivity() AS VOID
    SELECT orderid, custid, "H1" AS period FROM orders WHERE ordered < {^2024-07-01} ;
        UNION ALL SELECT orderid, custid, "H2" FROM orders WHERE ordered >= {^2024-07-01} ;
        ORDER BY 1 INTO CURSOR report
    RETURN
