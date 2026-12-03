USING System
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

FUNCTION TestCreate() AS VOID
    TRY
    CREATE TABLE Salesman ;
        (SalesID c(6) PRIMARY KEY, ;
        SaleName Character(20) )

    IF Used()
        INSERT INTO Salesman VALUES ("1", "Robert")
        INSERT INTO Salesman VALUES ("2", "Fabrice")
        INSERT INTO Salesman VALUES ("3", "Chris")
        INSERT INTO Salesman VALUES ("4", "Nikos")

        // Verify data was inserted
        GO TOP
        IF Alias() != "SALESMAN"
            THROW Exception{"Failed: Expected alias SALESMAN"}
        ENDIF
        VerifyTable(4, "Failed: Expected 4 records in Salesman table", TRUE)
    ELSE
        THROW Exception{"Failed: Table not open"}
    ENDIF

    CREATE CURSOR employee ;
        (EmpID N(5), Name Character(20), DOB D, Address c( 30 ) , City c(30), ;
        PostalCode c(10), OfficeNo c(8) NULL, Salary Numeric(10 , 2 ),  Specialty Memo)

    IF Used()
        INSERT INTO Employee(EmpId, Name) VALUES (1, "Nikos")
        m.Address = "Zuukerweg"
        m.EmpId = 10
        m.Name  = "Robert"
        INSERT INTO employee FROM Memvar

        LOCAL obj as object
        OBJ = CREATEOBJECT("Empty")
        = AddProperty(obj,"EmpId", 42)
        = AddProperty(obj,"Name", "Fabrice")
        INSERT INTO employee FROM NAME obj

        Dimension values[3]
        values[1] = 100
        values[2] = "Chris"
        values[3] = ToDay()
        INSERT INTO employee FROM ARRAY values

        // Verify data
        GO TOP
        IF Alias() != "EMPLOYEE"
            THROW Exception{"Failed: Expected alias EMPLOYEE"}
        ENDIF
        VerifyTable(4, "Failed: Expected 4 records in Employee table", TRUE)
    ELSE
        THROW Exception{"Failed: Table not open"}
    ENDIF

    FINALLY
        CleanupSalesmanTable()
    END TRY

    RETURN

FUNCTION CleanupSalesmanTable() AS VOID
    IF Used("SALESMAN")
        DbCloseArea("SALESMAN")
    ENDIF

    LOCAL tablePath := "Salesman.DBF" AS STRING
    LOCAL defaultPath := SetDefault() AS STRING
    IF !String.IsNullOrEmpty(defaultPath)
        tablePath := System.IO.Path.Combine(defaultPath, tablePath)
    ENDIF
    tablePath := System.IO.Path.GetFullPath(tablePath)

    FOREACH VAR extension IN <STRING>{".DBF", ".FPT", ".CDX"}
        VAR filePath := System.IO.Path.ChangeExtension(tablePath, extension)
        IF System.IO.File.Exists(filePath)
            System.IO.File.Delete(filePath)
        ENDIF
    NEXT
    RETURN

FUNCTION TestCreateTables() AS VOID
    CREATE TABLE Customers (CustId I PRIMARY KEY, CustName C(20))
    INSERT INTO Customers VALUES (1, "Microsoft")
    INSERT INTO Customers VALUES (2, "Google")

    CREATE TABLE Orders (OrderId I PRIMARY KEY, CustId I, OrderAmt Y, OrderQty I, OrderCode C(8))
    INSERT INTO Orders VALUES (1, 1, 100, 10, "19010101")
    INSERT INTO Orders VALUES (2, 1, 200, 20, "19010202")
    INSERT INTO Orders VALUES (3, 2, 200, 20, "19010202")

    UPDATE Orders SET OrderAmt = OrderAmt * 1.1 FROM Customers ;
        WHERE Orders.CustId = Customers.CustId AND Customers.CustName = "Microsoft"

    SELECT OrderId, OrderAmt FROM Orders ORDER BY OrderId INTO CURSOR revised_orders
    VerifyTable(3, "UPDATE FROM should change only the matching customer's orders", TRUE, ;
        {{1, 110.00}, {2, 220.00}, {3, 200.00}})

    ALTER TABLE Orders ADD OrderDate D NULL
    ALTER TABLE Orders ADD COLUMN DeliveryDt T
    ALTER TABLE Orders DROP COLUMN OrderAmt
    ALTER TABLE Orders ALTER COLUMN OrderCode C(5)

    VerifyFieldType("Orders", "OrderDate", "D:0", "ALTER ADD should create a date field")
    VerifyFieldNullability("Orders", "OrderDate", TRUE, "ALTER ADD should preserve NULL")
    VerifyFieldType("Orders", "DeliveryDt", "T", "ALTER ADD should create a datetime field")
    XunitAssert.Equal(0, (INT)("Orders")->FieldPos("OrderAmt"))
    VAR codePosition := ("Orders")->FieldPos("OrderCode")
    XunitAssert.Equal(5, (INT)("Orders")->DbStruct()[codePosition][3])

    SELECT OrderId, CustId, OrderQty, OrderCode FROM Orders ORDER BY OrderId INTO CURSOR altered_orders
    VerifyTable(3, "ALTER TABLE should preserve retained data and truncate the resized field", TRUE, ;
        {{1, 1, 10, "19010"}, {2, 1, 20, "19010"}, {3, 2, 20, "19010"}})
    RETURN
