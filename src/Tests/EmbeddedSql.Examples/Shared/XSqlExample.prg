USING System
USING System.Collections.Generic

FUNCTION Start(args AS STRING[]) AS VOID
    TRY
        VAR options := List<STRING>{args}
        SalesOrderCount := ReadCount(options, "--orders", SalesOrderCount, 120, 99999999)
        SalesProductCount := ReadCount(options, "--products", SalesProductCount, 40, 999999)
        RunExamples(options:Contains("--keep"), options:Contains("--diagnostics"), ;
            options:Contains("--all"), options:Contains("--demo"))
    CATCH failure AS Exception
        Console.Error:WriteLine(failure:ToString())
        Environment.ExitCode := 1
    END TRY
    RETURN

// The examples use a 120-order sample and a full 40-product pricing cycle.
// The upper bounds match the VO orderid and prodid field widths.
STATIC FUNCTION ReadCount(options AS List<STRING>, flag AS STRING, fallback AS INT, minimum AS INT, maximum AS INT) AS INT
    VAR index := options:IndexOf(flag)
    VAR result := fallback
    IF index >= 0
        IF index + 1 >= options:Count .OR. !Int32.TryParse(options[index + 1], OUT result)
            THROW ArgumentException{flag + " requires an integer."}
        ENDIF
    ENDIF
    IF result < minimum .OR. result > maximum
        THROW ArgumentException{String.Format("{0} must be between {1} and {2}.", flag, minimum, maximum)}
    ENDIF
    RETURN result
