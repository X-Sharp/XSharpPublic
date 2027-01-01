USING XSharp

DEFINE ExampleDialect := "VO" AS STRING
DEFINE SalesDriver := "DBFCDX" AS STRING

FUNCTION CloseSalesDatabase() AS VOID
    DbCloseAll()
    RETURN

FUNCTION OpenReorderTable(tableName AS STRING) AS VOID
    USE (tableName) NEW
    RETURN

FUNCTION SqlRowCount() AS LONG
    RETURN RuntimeState.Tally

// SELECT INTO ARRAY assigns an X# array of rows to the caller local.
FUNCTION NewShortlist() AS ARRAY
    RETURN NULL_ARRAY

FUNCTION DeliveryBatch() AS ARRAY
    RETURN {{3, 30}, {4, 40}}

PUBLIC CLASS Delivery
    PUBLIC PROPERTY ProdId AS INT AUTO
    PUBLIC PROPERTY Qty AS INT AUTO
END CLASS

FUNCTION NewDelivery(product AS INT, quantity AS INT) AS Delivery
    RETURN Delivery{}{ProdId := product, Qty := quantity}
