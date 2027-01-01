USING System
USING XSharp

// VO creates free tables in the default RDD's native format. Use classic
// DBF field types and physical names of at most ten characters.
FUNCTION CreateSalesDatabase() AS VOID
    CREATE TABLE customers FREE (custid N(6), company C(32), city C(16), tier C(8))
    CREATE TABLE products FREE (prodid N(6), item C(24), category C(12), price N(8), stock N(6))
    CREATE TABLE orders FREE (orderid N(8), custid N(6), ordered D, status C(8))
    CREATE TABLE orderlines FREE (orderid N(8), prodid N(6), qty N(4), price N(8), discount N(6))
    CREATE TABLE payments FREE (orderid N(8), paid N(10))
    RETURN

FUNCTION CreateSalesIndexes() AS VOID
    // Build structural tags after loading. Return to natural order so
    // navigation does not impose an order on the optimizer.
    DbSelectArea("customers")
    AddTag("custid")
    DbSelectArea("products")
    AddTag("prodid")
    DbSelectArea("orders")
    AddTag("orderid")
    AddTag("custid")
    AddTag("ordered")
    DbSelectArea("orderlines")
    AddTag("orderid")
    AddTag("prodid")
    DbSelectArea("payments")
    AddTag("orderid")
    RETURN

STATIC FUNCTION AddTag(column AS STRING) AS VOID
    VAR position := FieldPos(column)
    IF !OrdCreate("", column, column, {|| FieldGet(position)}, FALSE)
        THROW Exception{"Cannot index " + Alias() + "." + column}
    ENDIF
    OrdSetFocus(0)
    RETURN

// ALTER and DROP require VFP-format storage. SQL temporary cursors already
// use it. Switch drivers only while creating the disposable free table.
FUNCTION SchemaExamples() AS VOID
    LOCAL layout := {{"prodid", "N", 6, 0}, {"qty", "N", 4, 0}} AS ARRAY
    CREATE CURSOR receiving FROM ARRAY layout
    ShowSchema("Receiving cursor from the field array")
    ALTER TABLE receiving ADD COLUMN arrived D NULL
    Require(FCount() == ALen(layout) + 1, "receiving schema")
    LOCAL fields := DbStruct() AS ARRAY
    VAR previous := RddSetDefault()
    TRY
        RddSetDefault("DBFVFP")
        CREATE TABLE shipment FREE FROM ARRAY fields
        Require(FCount() == ALen(fields), "cloned schema")
        ShowSchema("Shipment cloned after adding the arrival date")
        DROP TABLE shipment
        Console.WriteLine("Dropped the temporary shipment table.")
    FINALLY
        RddSetDefault(previous)
    END TRY
    DbCloseArea("receiving")
    RETURN
