USING XSharp.VFP

DEFINE ExampleDialect := "Fox" AS STRING
DEFINE SalesDriver := "DBFVFP" AS STRING

FUNCTION CloseSalesDatabase() AS VOID
    CLOSE DATABASES
    RETURN

FUNCTION OpenReorderTable(tableName AS STRING) AS VOID
    SELECT 0
    USE (tableName)
    RETURN

FUNCTION SqlRowCount() AS LONG
    RETURN _TALLY

// SELECT INTO ARRAY resizes the existing FoxPro array in place.
FUNCTION NewShortlist() AS ARRAY
    LOCAL ARRAY shortlist[1]
    RETURN shortlist

FUNCTION DeliveryBatch() AS ARRAY
    LOCAL ARRAY batch[2, 2]
    batch[1, 1] := 3
    batch[1, 2] := 30
    batch[2, 1] := 4
    batch[2, 2] := 40
    RETURN batch

FUNCTION NewDelivery(product AS INT, quantity AS INT) AS OBJECT
    VAR delivery := CreateObject("Empty")
    AddProperty(delivery, "prodid", product)
    AddProperty(delivery, "qty", quantity)
    RETURN delivery
