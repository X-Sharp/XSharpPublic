// D009 - Error for PCount() and _GetMParam() inside an interpolated string
// VO dialect
// Must report error XS9010 for each of the functions, at the location of the function name inside the string.
// The compiler crashed (exit code 35, no message) because the tokens inside the string had an invalid position.

FUNCTION Start( ) AS VOID
    ? "Must report error"
RETURN

FUNCTION FirstToken() AS VOID
    ? i"{PCount()}"                                 // column 10
RETURN

FUNCTION FirstTokenGetMParam() AS VOID
    ? i"{_GetMParam(1)}"                            // column 10
RETURN

FUNCTION NotTheFirstToken() AS VOID
    ? i"{1 + PCount()}"                             // column 14
RETURN

FUNCTION SecondExpression() AS VOID
    ? i"abc {1} def {PCount()} x"                   // column 22
RETURN

FUNCTION DoubledQuotes() AS VOID
    ? i"a "" b {PCount()}"                          // column 17
RETURN

FUNCTION ExtendedString() AS VOID
    ? ei"a\tb \"c\" {1 + PCount()}"                 // column 26
RETURN
