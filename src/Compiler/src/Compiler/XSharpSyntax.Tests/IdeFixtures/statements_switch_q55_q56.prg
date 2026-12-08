// dialect: Core
USING System.IO

FUNCTION Fill(o AS OBJECT, lFlag AS LOGIC) AS VOID
    IF lFlag
        WITH o
            :Name := 1
        END
    ENDIF
    RETURN

CLASS Res
    METHOD Run(a AS INT) AS VOID
        BEGIN USING VAR f := StreamReader{"x"}
            ? f:ReadLine()
        END USING
        BEGIN USING LOCAL r := StreamReader{"y"} AS StreamReader
            ? r:ReadLine()
        END
        BEGIN FIXED LOCAL p := @a AS INT PTR
            p[1] := 2
        END FIXED
        BEGIN USING LOCAL IMPLIED g := StreamReader{"z"}
            NOP
        END USING
        RETURN
END CLASS
