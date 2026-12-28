// H000 - Syntax error at the end of an include file: the compiler must report it and may not crash (exit code 35)
// H000.xh ends inside an expression and has no line break at the end. Keep it that way: the end of statement token
// at the end of such a file has no width.
FUNCTION Start() AS VOID
    LOCAL a AS INT
#include "H000.xh"

RETURN
