USING System
USING System.Collections.Generic
USING System.Linq

// Shared defaults for VO and VFP. Override with --orders and --products.
GLOBAL SalesOrderCount := 5000 AS INT
GLOBAL SalesProductCount := 100 AS INT
GLOBAL ExpectedSales AS SalesChecks

// Accumulate independent checks while generating the rows, outside report timings.
CLASS SalesChecks
    PUBLIC Invoiced AS INT64
    PUBLIC Received AS INT64
    PUBLIC OpenCount AS INT
    PUBLIC DecemberOpen AS INT
    PUBLIC Seasonal := HashSet<INT>{} AS HashSet<INT>
    PUBLIC OutOfStock AS INT
    PUBLIC AboveAverageCount AS INT
    PUBLIC BestSellerCount AS INT
    PUBLIC UnsoldCount AS INT
    PUBLIC LeaderCount AS INT
END CLASS

// Both applications generate the same sales data. Amounts are in integer
// cents so the two dialects can reproduce the totals exactly.
FUNCTION LoadSalesData() AS VOID
    ExpectedSales := SalesChecks{}
    VAR towns := List<STRING>{<STRING>{ "Athens", "Bucharest", "Sofia", "Lisbon", "Madrid" }}
    VAR stores := List<STRING>{<STRING>{ "Harbor", "North", "Cedar", "Summit", "Lake", "Central" }}
    VAR items := List<STRING>{<STRING>{ "Notebook", "Pen", "Lamp", "Chair", "Shelf" }}
    VAR firstDay := SToD("20240101")

    DbSelectArea("customers")
    FOR VAR id := 1 TO 500
        DbAppend()
        FIELD->custid  := id
        FIELD->company := stores[id % stores:Count] + " Office " + id:ToString()
        FIELD->city    := towns[id % towns:Count]
        FIELD->tier    := IIF(id % 7 == 0, "Trade", "Retail")
    NEXT
    CheckRows(500)

    VAR prices := List<INT>[]{items:Count}
    FOR VAR category := 1 TO items:Count
        prices[category] := List<INT>{}
    NEXT
    DbSelectArea("products")
    FOR VAR id := 1 TO SalesProductCount
        VAR price := 125 * (1 + id % 40)
        prices[1 + id % items:Count]:Add(price)
        IF id % 23 == 0
            ExpectedSales:OutOfStock++
        ENDIF
        DbAppend()
        FIELD->prodid   := id
        FIELD->item     := items[id % items:Count] + " " + id:ToString()
        FIELD->category := items[id % items:Count]
        FIELD->price    := price
        FIELD->stock    := id % 23
    NEXT
    CheckRows(SalesProductCount)
    FOREACH VAR groupPrices IN prices
        VAR average := groupPrices:Average()
        ExpectedSales:AboveAverageCount += groupPrices:Count({ p => p > average })
    NEXT

    // Twenty customers have no orders. A handful of regulars buy more often.
    DbSelectArea("orders")
    VAR sampleCustomers := List<INT>{}
    FOR VAR id := 1 TO SalesOrderCount
        VAR customer := 1 + IIF(id % 11 == 0, id % 8, id % 480)
        VAR dayOffset := (id * 17) % 366
        IF id <= 120
            sampleCustomers:Add(customer)
        ENDIF
        IF dayOffset < 31 .OR. dayOffset >= 335
            ExpectedSales:Seasonal:Add(customer)
        ENDIF
        IF id % 5 == 0
            ExpectedSales:OpenCount++
            IF dayOffset >= 335
                ExpectedSales:DecemberOpen++
            ENDIF
        ENDIF
        DbAppend()
        FIELD->orderid := id
        FIELD->custid  := customer
        FIELD->ordered := firstDay + dayOffset
        FIELD->status  := IIF(id % 5 == 0, "Open", "Shipped")
    NEXT
    CheckRows(SalesOrderCount)

    // Reserve the last four products. Avoid skipping IDs when 7 divides the range.
    VAR available := SalesProductCount - 4
    VAR stride := IIF(available % 7 == 0, 1, 7)
    VAR unitsSold := INT[]{SalesProductCount}
    VAR sampleSpend := Dictionary<INT, INT>{}
    VAR totals := List<INT>{SalesOrderCount}
    DbSelectArea("orderlines")
    FOR VAR id := 1 TO SalesOrderCount
        VAR total := 0
        FOR VAR line := 1 TO 3
            VAR product := 1 + (id * stride + line * 13) % available
            VAR units := 1 + (id + line) % 5
            unitsSold[product] += units
            VAR price := 125 * (1 + product % 40)
            VAR discount := IIF(id % 7 == 0, 100, 0)
            total += units * price - discount
            DbAppend()
            FIELD->orderid  := id
            FIELD->prodid   := product
            FIELD->qty      := units
            FIELD->price    := price
            FIELD->discount := discount
        NEXT
        totals:Add(total)
        ExpectedSales:Invoiced += total
        IF id <= sampleCustomers:Count
            VAR customer := sampleCustomers[id - 1]
            sampleSpend:TryGetValue(customer, OUT VAR spent)
            sampleSpend[customer] := spent + total
        ENDIF
    NEXT
    CheckRows(3 * SalesOrderCount)
    // Include all ties in the TOP 5 and city leader reports.
    VAR cutoff := unitsSold:OrderByDescending({ n => n }):ElementAt(4)
    ExpectedSales:BestSellerCount := unitsSold:Count({ n => n >= cutoff })
    ExpectedSales:UnsoldCount := unitsSold:Skip(SalesProductCount - 8):Count({ n => n == 0 })
    FOREACH VAR city IN sampleSpend:GroupBy({ pair => pair:Key % towns:Count })
        VAR highest := city:Max({ pair => pair:Value })
        ExpectedSales:LeaderCount += city:Count({ pair => pair:Value == highest })
    NEXT

    // Some shipments received a deposit. Open orders have no payment.
    DbSelectArea("payments")
    FOR VAR id := 1 TO SalesOrderCount
        IF id % 5 != 0
            VAR paid := IIF(id % 3 == 0, 100, totals[id - 1])
            ExpectedSales:Received += paid
            DbAppend()
            FIELD->orderid := id
            FIELD->paid    := paid
        ENDIF
    NEXT
    CheckRows(SalesOrderCount - ExpectedSales:OpenCount)
    RETURN

STATIC FUNCTION CheckRows(expected AS INT) AS VOID
    DbCommit()
    IF RecCount() != expected
        THROW Exception{"Unexpected row count in " + Alias()}
    ENDIF
    OrdSetFocus(0)
    DbGoTop()
    RETURN
