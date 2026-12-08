// dialect: Core
USING System
USING System.Threading.Tasks

FUNCTION Outer(a AS INT) AS INT
    LOCAL result AS INT
    LOCAL FUNCTION Inner(b AS INT) AS INT
        LOCAL FUNCTION Deepest(c AS INT) AS INT
            RETURN c + 1
        END FUNCTION
        RETURN Deepest(b) * 2
    END FUNCTION
    LOCAL PROCEDURE Note(s AS STRING) STRICT
        ? s
    END PROCEDURE
    result := Inner(a)
    Note("done")
    RETURN result
END FUNCTION

PROCEDURE Middle(n AS INT)
    local function lower(x as int) as int
        return x - 1
    end function
    ? lower(n)

CLASS Calculator
    CONSTRUCTOR()
        LOCAL PROCEDURE Setup()
            ? "setup"
        END PROCEDURE
        Setup()

    METHOD Compute(x AS INT) AS INT
        LOCAL total := 0 AS INT
        LOCAL FUNCTION Twice(n AS INT) AS INT
            IF n > 100
                RETURN 200
            ENDIF
            RETURN n * 2
        END FUNCTION
        total := Twice(x)
        IF total > 10
            total -= 1
        ENDIF
        RETURN total

    METHOD Report(cText AS STRING) AS VOID
        LOCAL PROCEDURE Show(s AS STRING)
            Console.WriteLine(s)
        END PROCEDURE
        Show(cText)
        RETURN

    ASYNC METHOD RunAsync() AS Task
        ASYNC LOCAL FUNCTION Pause(ms AS INT) AS Task
            Task.Delay(ms):Wait()
        END FUNCTION
        Pause(1):Wait()
        RETURN

    METHOD Make() AS STRING
        LOCAL FUNCTION Create<T>(x AS T) AS T
            RETURN x
        END FUNCTION
        UNSAFE LOCAL FUNCTION Raw(p AS INT PTR) AS INT
            RETURN p[1]
        END FUNCTION
        LOCAL FUNCTION Inc(n AS INT) AS INT => n + 1
        END FUNCTION
        RETURN Create("x")

END CLASS
