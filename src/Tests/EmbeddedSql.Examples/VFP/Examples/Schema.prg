USING System
USING XSharp
USING XSharp.VFP

// Creating tables in an active database gives them persistent keys and
// relationships. REFERENCES records the relationship without installing RI rules.
FUNCTION CreateSalesDatabase() AS VOID
    CREATE DATABASE sales
    CREATE TABLE customers (custid I PRIMARY KEY, company C(32), city C(16), tier C(8))
    CREATE TABLE products (prodid I PRIMARY KEY, item C(24), category C(12), price I, stock I)
    CREATE TABLE orders (orderid I PRIMARY KEY, custid I REFERENCES customers, ordered D, status C(8))
    CREATE TABLE orderlines (orderid I REFERENCES orders, prodid I REFERENCES products, ;
        qty I, price I, discount I)
    CREATE TABLE payments (orderid I REFERENCES orders, paid I)
    RETURN

FUNCTION CreateSalesIndexes() AS VOID
    // Primary and foreign keys already have tags. Leave status unindexed.
    DbSelectArea("orders")
    INDEX ON ordered TAG bydate
    OrdSetFocus(0)
    RETURN

// Build a temporary receiving list and clone its layout in the DBC.
// AFields includes the CHECK rule, which needs a cursor or a database table.
FUNCTION SchemaExamples() AS VOID
    CREATE CURSOR receiving (prodid I UNIQUE, qty I DEFAULT 1 CHECK qty > 0)
    ShowSchema("Receiving cursor with a default quantity")
    INSERT INTO receiving (prodid) VALUES (9)
    DbGoTop()
    Require((INT)FIELD->qty == 1, "default quantity")
    ShowRows("Receipt using the default quantity")
    TRY
        INSERT INTO receiving VALUES (9, 2)
        THROW Exception{"Expected a duplicate product to be rejected"}
    CATCH failure AS Error
        Require(failure:SubCode == 1884 .AND. RecCount() == 1, "candidate key")
        Console.WriteLine("Rejected duplicate product 9 (error 1884).")
    END TRY
    LOCAL ARRAY layout[1]
    AFields(layout)
    CREATE TABLE shipment FROM ARRAY layout
    ALTER TABLE shipment ADD COLUMN arrived D NULL
    Require(FCount() == 3, "shipment schema")
    ShowSchema("Shipment after adding the arrival date")
    DROP TABLE shipment
    Console.WriteLine("Dropped the temporary shipment table.")
    USE IN receiving
    RETURN
