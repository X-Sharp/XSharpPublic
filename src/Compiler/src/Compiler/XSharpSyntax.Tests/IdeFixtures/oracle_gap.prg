// dialect: Core
// Oracle C1 gap: ANTLR accepts the prefix range ..expr (XSharp.g4 expression 918) in an index, the new parser (Compiler mode) does not support it (not planned in W5)
FUNCTION Gap() AS INT
    RETURN 1

FUNCTION Gap2() AS VOID
    ? a[..2]
    RETURN
