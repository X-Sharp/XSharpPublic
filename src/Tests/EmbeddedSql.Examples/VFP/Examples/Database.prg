USING System
USING XSharp
USING XSharp.VFP

FUNCTION DatabaseExamples() AS VOID
    CREATE SQL VIEW pending AS SELECT orderid, custid FROM orders WHERE status = "Open"
    SELECT COUNT(*) AS waiting FROM pending INTO CURSOR backlog
    Require((INT)FIELD->waiting == ExpectedSales:OpenCount, "open orders view")
    ShowRows("Open orders in the pending view")
    USE IN backlog
    DROP VIEW pending

    // A DBC table participates automatically. Keep DDL outside transactions.
    CREATE TABLE dispatch (ticket I AUTOINC, orderid I UNIQUE, note C(20) NULL)
    TRY
        BEGIN TRANSACTION
        INSERT INTO sales!dispatch (orderid, note) VALUES (5, .NULL.)
        END TRANSACTION
        ShowRows("Committed dispatch ticket", "dispatch")

        // Parse once, then observe the same row before and after rollback.
        VAR query := FoxEmbeddedSQL.ParseSqlSelect("SELECT note FROM dispatch WHERE orderid = 5 INTO CURSOR receipt")
        BEGIN TRANSACTION
        UPDATE dispatch SET note = "Sent" WHERE orderid = 5
        FoxEmbeddedSQL.ExecuteSelect(query)
        Require(AllTrim((STRING)FIELD->note) == "Sent", "staged dispatch")
        ShowRows("Dispatch note inside the transaction")
        USE IN receipt
        ROLLBACK
        FoxEmbeddedSQL.ExecuteSelect(query)
        Require(_TALLY == 1 .AND. IsNull(FIELD->note), "rolled back dispatch")
        ShowRows("Dispatch note after rollback")
        USE IN receipt
    FINALLY
        IF TxnLevel() > 0
            ROLLBACK
        ENDIF
    END TRY
    DROP TABLE dispatch
    RETURN
