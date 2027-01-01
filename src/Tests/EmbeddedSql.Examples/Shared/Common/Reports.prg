USING System

ENUM ReportGroup
    MEMBER Indexed
    MEMBER Aggregates
    MEMBER Joins
    MEMBER Subqueries
    MEMBER Sets
    MEMBER Comparison
END ENUM

// Each report has one query and one expected row count for both modes.
FUNCTION RunReports(group AS ReportGroup, diagnostics := FALSE AS LOGIC) AS VOID
    VAR comparing := group == ReportGroup.Comparison
    IF comparing .OR. group == ReportGroup.Aggregates
        VerifyAnnualTotals(!comparing)
    ENDIF
    VAR sample := comparing .OR. group == ReportGroup.Aggregates .OR. group == ReportGroup.Joins
    IF sample
        IF !comparing
            Console.WriteLine("Monthly sales, city leaders and unpaid balances use the first 120 orders.")
        ENDIF
        PrepareReportSample()
    ENDIF
    TRY
        LOCAL runReport AS Action<STRING, INT, Action>
        IF comparing
            VAR reports := ReportComparison{diagnostics}
            runReport := { title, expected, query => reports:Compare(title, expected, query) }
        ELSE
            runReport := { title, expected, query => ShowReport(title, expected, query) }
        ENDIF

        IF comparing .OR. group == ReportGroup.Indexed
            runReport:Invoke("Open December orders", ExpectedSales:DecemberOpen, { => OpenOrders() })
            runReport:Invoke("Latest order IDs", 10, { => LatestOrders() })
            runReport:Invoke("Order count", 1, { => OrderCount() })
        ENDIF
        IF comparing .OR. group == ReportGroup.Aggregates
            runReport:Invoke("Monthly sales", 12, { => MonthlySales() })
            runReport:Invoke("Best sellers", ExpectedSales:BestSellerCount, { => BestSellers() })
        ENDIF
        IF comparing .OR. group == ReportGroup.Joins
            runReport:Invoke("Top customer by city", ExpectedSales:LeaderCount, { => CityLeaders() })
            runReport:Invoke("Unpaid balances", 56, { => UnpaidBalances() })
        ENDIF
        IF comparing .OR. group == ReportGroup.Subqueries
            runReport:Invoke("Above category average", ExpectedSales:AboveAverageCount, { => AboveAverage() })
            runReport:Invoke("Unsold products", ExpectedSales:UnsoldCount, { => UnsoldProducts(SalesProductCount - 7) })
        ENDIF
        IF comparing .OR. group == ReportGroup.Sets
            runReport:Invoke("Seasonal customers", ExpectedSales:Seasonal:Count, { => SeasonalCustomers() })
            runReport:Invoke("Order activity", SalesOrderCount, { => OrderActivity() })
        ENDIF
    FINALLY
        IF sample
            DbCloseArea("sampleord")
            DbCloseArea("sampleln")
            DbCloseArea("samplepay")
        ENDIF
    END TRY
    RETURN

STATIC FUNCTION ShowReport(title AS STRING, expected AS INT, query AS Action) AS VOID
    query:Invoke()
    TRY
        Require(SqlRowCount() == expected .AND. RecCount() == expected, title)
        ShowRows(title)
    FINALLY
        DbCloseArea("report")
    END TRY
    RETURN

STATIC FUNCTION PrepareReportSample() AS VOID
    // Keep nested loops affordable when the optimizer is off. Only the
    // monthly, city and balance reports use this sample of the first 120 orders.
    SELECT orderid, custid, ordered FROM orders WHERE orderid <= 120 INTO CURSOR sampleord
    SELECT orderid, prodid, qty, price, discount FROM orderlines WHERE orderid <= 120 INTO CURSOR sampleln
    SELECT orderid, paid FROM payments WHERE orderid <= 120 INTO CURSOR samplepay
    RETURN
