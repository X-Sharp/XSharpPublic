USING System
USING System.Collections.Generic
USING XSharp

FUNCTION RunExamples(keep AS LOGIC, diagnostics AS LOGIC, runAll AS LOGIC, demo AS LOGIC) AS VOID
    VAR folder := System.IO.Path.Combine(System.IO.Path.GetTempPath(), ExampleDialect + "Sales-" + Guid.NewGuid():ToString("N"))
    VAR previousFolder := SetDefault()
    VAR previousDirectory := Environment.CurrentDirectory
    VAR previousDriver := RddSetDefault()
    VAR previousError := ErrorBlock()
    VAR previousOpen := RuntimeState.GetValue<LOGIC>(Set.AutoOpen)
    System.IO.Directory.CreateDirectory(folder)
    TRY
        SetDefault(folder)
        ErrorBlock({|err| RaiseSqlError(err)})
        RddSetDefault(SalesDriver)
        RuntimeState.SetValue(Set.AutoOpen, TRUE)
        IF demo
            CoffeeShopDemo()
            RETURN
        ENDIF
        CreateSalesDatabase()
        LoadSalesData()
        CreateSalesIndexes()
        ShowMenu(diagnostics, runAll)
    FINALLY
        TRY
            CloseSalesDatabase()
        FINALLY
            RuntimeState.SetValue(Set.AutoOpen, previousOpen)
            ErrorBlock(previousError)
            RddSetDefault(previousDriver)
            SetDefault(previousFolder)
            Environment.CurrentDirectory := previousDirectory
            IF keep
                Console.WriteLine("Database saved in " + folder)
            ELSE
                System.IO.Directory.Delete(folder, TRUE)
            ENDIF
        END TRY
    END TRY
    RETURN

STATIC FUNCTION RaiseSqlError(err AS OBJECT) AS USUAL
    IF err IS Exception VAR failure
        THROW failure
    ENDIF
    THROW Exception{err:ToString()}

FUNCTION Require(condition AS LOGIC, description AS STRING) AS VOID
    IF !condition
        THROW Exception{"Unexpected result for " + description}
    ENDIF
    RETURN
