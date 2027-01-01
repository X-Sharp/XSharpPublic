// H003 - An expression in an interpolated string that is followed by other text must be reported
// The compiler used the first part of the expression (1 in this example) and ignored the rest of the text.
FUNCTION Start() AS VOID
    LOCAL s AS STRING
    s := i"{1 +}"
    System.Console.WriteLine(s)
    RETURN
