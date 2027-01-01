// H004 - The name of the class with the static functions of a file must not depend on the compiler process
// The compiler used String.GetHashCode() of the file name. That value differs between the runtimes,
// and on .NET it differs each time the compiler runs, so the same source gave different assemblies.
// Now it is the FNV-1a hash of the file name.
FUNCTION Start() AS VOID
    LOCAL hash := 2166136261 AS DWORD
    FOREACH ch AS CHAR IN __FILE__
        hash := UNCHECKED((DWORD) ((hash ~ (DWORD) ch) * (UINT64) 16777619))
    NEXT
    LOCAL expected := "Functions$H004_" + hash:ToString("X8") + "$" AS STRING
    LOCAL found := "" AS STRING
    FOREACH type AS System.Type IN System.Reflection.Assembly.GetExecutingAssembly():GetTypes()
        IF type:Name:Contains("$H004_")
            found := type:Name
        ENDIF
    NEXT
    System.Console.WriteLine(found)
    IF ! found:EndsWith(expected)
        THROW System.Exception{"Expected " + expected + " but found " + found}
    ENDIF
    IF StaticFunction() != 42
        THROW System.Exception{"Wrong result of the static function"}
    ENDIF
    RETURN

STATIC FUNCTION StaticFunction() AS INT
    RETURN 42
