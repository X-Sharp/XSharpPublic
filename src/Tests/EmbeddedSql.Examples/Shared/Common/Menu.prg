USING System
USING System.Collections.Generic
USING XSharp
USING Topic := System.Collections.Generic.KeyValuePair<STRING, System.Action>

FUNCTION ShowMenu(diagnostics AS LOGIC, runAll AS LOGIC) AS VOID
    VAR topics := List<Topic>{}
    VAR exports := 0
    topics:Add(Topic{"Schema creation and modification", { => SchemaExamples() }})
    topics:Add(Topic{"Inserting records", { => InsertExamples() }})
    topics:Add(Topic{"Query result destinations", { => DestinationExamples(++exports) }})
    topics:Add(Topic{"Filtering and basic queries", { => QueryExamples("products", 2500) }})
    topics:Add(Topic{"Updating and deleting records", { => UpdateExamples() }})
    topics:Add(Topic{"Indexed queries and ordered results", { => RunReports(ReportGroup.Indexed) }})
    topics:Add(Topic{"Aggregates and grouping", { => RunReports(ReportGroup.Aggregates) }})
    topics:Add(Topic{"Joins and outstanding balances", { => RunReports(ReportGroup.Joins) }})
    topics:Add(Topic{"Correlated subqueries", { => RunReports(ReportGroup.Subqueries) }})
    topics:Add(Topic{"UNION and UNION ALL", { => RunReports(ReportGroup.Sets) }})
    topics:Add(Topic{"Optimizer comparison", { => RunReports(ReportGroup.Comparison, diagnostics) }})
    topics:Add(Topic{"Temporary indexes for range lookups", { => TemporaryIndexExamples(diagnostics) }})
#ifdef __DIALECT_FOXPRO__
    topics:Add(Topic{"Database views and transactions", { => DatabaseExamples() }})
    topics:Add(Topic{"Table buffering and SQL visibility", { => BufferingExamples() }})
#endif

    Console.WriteLine("X# Embedded SQL - " + ExampleDialect + " (" + SalesDriver + ")")
    Console.WriteLine("Sales database with {0:N0} orders and {1:N0} products. Monetary amounts are in cents.", ;
        SalesOrderCount, SalesProductCount)
    DO WHILE TRUE
        VAR choice := "A"
        IF !runAll
            Console.WriteLine()
            FOR VAR i := 0 TO topics:Count - 1
                Console.WriteLine("{0,3}. {1}", i + 1, topics[i]:Key)
            NEXT
            Console.WriteLine("  A. Run all examples")
            Console.WriteLine("  0. Exit")
            Console.Write("Select an example: ")
            choice := Console.ReadLine()
            IF Object.ReferenceEquals(choice, NULL)
                EXIT
            ENDIF
            choice := choice:Trim()
        ENDIF

        IF String.Equals(choice, "A", StringComparison.OrdinalIgnoreCase)
            FOREACH VAR item IN topics
                RunTopic(item)
            NEXT
            Console.WriteLine(ExampleDialect + " sales examples passed")
            IF runAll
                EXIT
            ENDIF
        ELSEIF choice == "0"
            EXIT
        ELSEIF Int32.TryParse(choice, OUT VAR number) .AND. number >= 1 .AND. number <= topics:Count
            RunTopic(topics[number - 1])
        ELSE
            Console.WriteLine("Choose a listed number or A.")
        ENDIF
    ENDDO
    RETURN

STATIC FUNCTION RunTopic(item AS Topic) AS VOID
    Console.WriteLine()
    Console.WriteLine("=== " + item:Key + " ===")
    VAR area := RuntimeState.CurrentWorkarea
    TRY
        item:Value:Invoke()
    FINALLY
        DbSelectArea(area)
    END TRY
    RETURN
