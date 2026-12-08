// dialect: Core
USING System.IO

FUNCTION Loops(n AS INT) AS INT
    LOCAL k := 0 AS INT
    REPEAT
        k++
        TRY
            k += n
        FINALLY
            k--
        END TRY
    UNTIL k > n
    RETURN k

CLASS Guard
    METHOD Run(path AS STRING) AS INT
        LOCAL result := 0 AS INT
        TRY
            result := File.ReadAllText(path):Length
        CATCH e AS FileNotFoundException
            result := -1
        CATCH e AS IOException WHEN e:HResult == 1
            result := -2
        CATCH
            result := -3
        FINALLY
            result += 10
        END TRY
        RETURN result

    METHOD Bare() AS VOID
        TRY
            THROW Exception{"x"}
        CATCH e
            ? e:Message
        END
        TRY
            NOP
        FINALLY
            NOP
        END TRY
        RETURN

    METHOD Nested(n AS INT) AS INT
        LOCAL total := 0 AS INT
        IF n > 0
            TRY
                total := 100 / n
            CATCH ex AS DivideByZeroException
                total := 0
            END TRY
        ENDIF
        FOR VAR i := 1 TO n
            REPEAT
                total += i
                IF total > 50
                    EXIT
                ENDIF
                IF total < 5
                    LOOP
                ENDIF
            UNTIL total > 10
        NEXT
        RETURN total
END CLASS
