#ifdef NET8_0_OR_GREATER
// The .NET test SDK requests an executable and only generates an entry
// point for C#, VB and F#. The actual tests run through vstest.
FUNCTION Start() AS INT STRICT
    System.Console.Error:WriteLine("Run the SQL suite through dotnet vstest.")
    RETURN 1
#endif
