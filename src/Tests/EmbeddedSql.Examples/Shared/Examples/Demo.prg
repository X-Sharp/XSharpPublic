// Run with --demo. Each run starts in a fresh folder. Prices are whole dollars.
FUNCTION CoffeeShopDemo() AS VOID
    CREATE TABLE drinks FREE (drinkid N(3), drink C(16), price N(4))
    CREATE TABLE waiters FREE (waiterid N(3), waiter C(16))
    CREATE TABLE dayorders FREE (ticket N(3), ordered D, waiterid N(3))
    CREATE TABLE sales FREE (ticket N(3), drinkid N(3), qty N(3))

    INSERT INTO drinks VALUES (1, "Espresso", 2)
    INSERT INTO drinks VALUES (2, "Latte",    4)
    INSERT INTO drinks VALUES (3, "Tea",      3)
    INSERT INTO drinks VALUES (4, "Cocoa",    5)

    INSERT INTO waiters VALUES (1, "Nikos")
    INSERT INTO waiters VALUES (2, "Chris")
    INSERT INTO waiters VALUES (3, "Robert")
    INSERT INTO waiters VALUES (4, "Fabrice")
    INSERT INTO waiters VALUES (5, "Irwin")

    // One order per ticket. The date and waiter apply to all its drink lines.
    INSERT INTO dayorders VALUES (101, SToD("20260601"), 1)
    INSERT INTO dayorders VALUES (102, SToD("20260601"), 2)
    INSERT INTO dayorders VALUES (103, SToD("20260601"), 3)
    INSERT INTO dayorders VALUES (104, SToD("20260601"), 1)
    INSERT INTO dayorders VALUES (105, SToD("20260602"), 4)
    INSERT INTO dayorders VALUES (106, SToD("20260602"), 5)
    INSERT INTO dayorders VALUES (107, SToD("20260602"), 2)
    INSERT INTO dayorders VALUES (108, SToD("20260602"), 3)

    INSERT INTO sales VALUES (101, 1, 2)
    INSERT INTO sales VALUES (101, 2, 1)
    INSERT INTO sales VALUES (102, 3, 2)
    INSERT INTO sales VALUES (103, 2, 2)
    INSERT INTO sales VALUES (104, 3, 1)
    INSERT INTO sales VALUES (105, 2, 2)
    INSERT INTO sales VALUES (105, 1, 1)
    INSERT INTO sales VALUES (106, 3, 3)
    INSERT INTO sales VALUES (107, 1, 5)
    INSERT INTO sales VALUES (108, 2, 1)
    INSERT INTO sales VALUES (108, 3, 1)

    // Change the X# variable and rerun. The m. prefix binds it in SQL.
    LOCAL maxPrice := 3 AS INT
    SELECT drink, price FROM drinks WHERE price <= m.maxPrice ;
        ORDER BY price, drink INTO CURSOR affordable
    ShowRows("Drinks up to $" + maxPrice:ToString())

    SELECT o.ordered, o.ticket, w.waiter, d.drink, s.qty, d.price, s.qty * d.price AS subtotal ;
        FROM dayorders o INNER JOIN waiters w ON o.waiterid = w.waiterid ;
        INNER JOIN sales s ON o.ticket = s.ticket ;
        INNER JOIN drinks d ON s.drinkid = d.drinkid ;
        ORDER BY o.ordered, o.ticket, d.drinkid INTO CURSOR receipts
    ShowRows("Ticket details")

    // Try INNER JOIN here instead. What happens to Cocoa?
    SELECT d.drink, SUM(NVL(s.qty, 0)) AS cups, SUM(NVL(s.qty, 0) * d.price) AS revenue ;
        FROM drinks d LEFT JOIN sales s ON d.drinkid = s.drinkid ;
        GROUP BY d.drink ORDER BY revenue DESC, d.drink INTO CURSOR totals
    ShowRows("Sales by drink")

    // Count each ticket once, even when it contains several drinks.
    SELECT ordered, waiter, COUNT(DISTINCT ticket) AS tickets, SUM(subtotal) AS revenue ;
        FROM receipts GROUP BY ordered, waiter ;
        ORDER BY ordered, revenue DESC, waiter INTO CURSOR daily
    ShowRows("Daily sales by waiter")

    // Compare each waiter with the best revenue on that same day. Keep ties.
    SELECT a.ordered, a.waiter, a.revenue FROM daily a ;
        WHERE a.revenue = (SELECT MAX(b.revenue) FROM daily b WHERE b.ordered = a.ordered) ;
        ORDER BY a.ordered, a.waiter INTO CURSOR leaders
    ShowRows("Top waiters each day")
    RETURN
