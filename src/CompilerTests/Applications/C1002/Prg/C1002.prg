// C1002 - An error in an expression in an interpolated string must be reported
// This test is compiled with /nostddefs. Do not add a directive: the error was lost in files that are not preprocessed.
FUNCTION Start() AS VOID
    LOCAL s AS STRING
    s := i"{(1}"
    System.Console.WriteLine(s)
    RETURN
