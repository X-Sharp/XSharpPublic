// dialect: Core
FUNCTION Typed() AS VOID
    LOCAL g := { =>
        RETURN 2
    } AS Func<INT>
    LOCAL c := {|x|
        RETURN x
    } AS CODEBLOCK
    RETURN

CLASS Holder
    PRIVATE f := { =>
        RETURN 1
    } AS Func<INT>
    METHOD M() AS VOID
        RETURN
END CLASS
