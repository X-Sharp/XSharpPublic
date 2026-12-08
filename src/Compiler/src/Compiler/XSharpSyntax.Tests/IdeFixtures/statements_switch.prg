// dialect: Core
USING System.IO
USING System.Text

FUNCTION Pick(n AS INT, o AS OBJECT, lFlag AS LOGIC) AS STRING
    LOCAL result := "" AS STRING
    SWITCH n
    CASE 1
        result := "one"
    CASE 2 WHEN lFlag
        result := "two"
    OTHERWISE
        result := "many"
    END SWITCH
    BEGIN SWITCH o
    CASE s AS STRING
        result := s
    CASE i AS INT WHEN i > 0
        result := i:ToString()
    OTHERWISE
        NOP
    END
    FOR VAR k := 1 TO n
        DO SWITCH k
        CASE 3
            DO CASE
            CASE lFlag
                result += "x"
            CASE k > 2
                EXIT
            OTHERWISE
                result += "y"
            ENDCASE
        OTHERWISE
            LOOP
        END SWITCH
    NEXT
    RETURN result

CLASS Blocks
    PRIVATE _n AS INT

    METHOD Run(o AS OBJECT, a AS INT, oStream AS Stream) AS VOID
        BEGIN LOCK o
            a++
        END LOCK
        BEGIN USING oStream
            oStream:Flush()
        END USING
        BEGIN USING StreamReader{"y"}
            NOP
        END
        BEGIN SCOPE
            LOCAL x := 1 AS INT
            a += x
        END SCOPE
        BEGIN CHECKED
            a := a * 2
        END CHECKED
        BEGIN UNCHECKED
            a := a * 3
        END
        RETURN

    METHOD Pin(a AS INT) AS VOID
        BEGIN UNSAFE
            BEGIN CHECKED
                a++
            END
        END UNSAFE
        RETURN

    METHOD Fill(sb AS StringBuilder) AS VOID
        WITH sb
            :Length := 0
            :Append("a")
            ? .Length
        END WITH
        RETURN

    PROPERTY Kind AS STRING
        GET
            SWITCH _n
            CASE 1
                RETURN "one"
            END
            BEGIN LOCK SELF
                NOP
            END
            RETURN "other"
        END GET
    END PROPERTY
END CLASS
