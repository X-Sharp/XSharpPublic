// First aggregate sales per customer. A correlated comparison keeps
// joint leaders when two customers in the same city spend equally.
FUNCTION CityLeaders() AS VOID
    SELECT c.city, c.company, c.custid, s.spent FROM customers c ;
        INNER JOIN (SELECT o.custid, SUM(l.qty * l.price - l.discount) AS spent ;
            FROM sampleord o INNER JOIN sampleln l ON o.orderid = l.orderid ;
            GROUP BY o.custid) s ON c.custid = s.custid INTO CURSOR spending
    SELECT a.city, a.company, a.spent FROM spending a ;
        WHERE a.spent >= ALL (SELECT b.spent FROM spending b WHERE b.city = a.city) ;
        ORDER BY a.city, a.custid INTO CURSOR report
    DbCloseArea("spending")
    RETURN

// Aggregate before joining so a payment isn't counted once per line.
// Keep paid nullable to distinguish missing payments from deposits.
FUNCTION UnpaidBalances() AS VOID
    SELECT s.orderid, p.paid, s.amount - NVL(p.paid, 0) AS balance ;
        FROM (SELECT orderid, SUM(qty * price - discount) AS amount ;
              FROM sampleln GROUP BY orderid) s ;
        LEFT JOIN samplepay p ON s.orderid = p.orderid ;
        WHERE s.amount > NVL(p.paid, 0) ORDER BY s.orderid INTO CURSOR report
    RETURN
