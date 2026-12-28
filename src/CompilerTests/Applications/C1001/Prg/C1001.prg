// C1001 - /doc and a CLIPPER function without parentheses: XS1569 (Error writing to XML documentation file)

/// <summary>No parentheses</summary>
FUNCTION NoParentheses CLIPPER
    RETURN NIL

/// <summary>Empty parameter list</summary>
FUNCTION NoParameters() CLIPPER
    RETURN NIL

/// <summary>Two parameters</summary>
FUNCTION TwoParameters(a, b) CLIPPER
    RETURN a + b

/// <summary>Start</summary>
FUNCTION Start() AS VOID
    ? NoParentheses(), NoParameters(), TwoParameters(1, 2)
    RETURN
