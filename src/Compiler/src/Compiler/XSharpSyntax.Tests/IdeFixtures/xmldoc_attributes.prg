// dialect: Core
USING System
USING System.Reflection

[assembly: AssemblyTitle("Fixture")]

/// <summary>A documented class.</summary>
CLASS Documented
    /// <summary>Does it.</summary>
    /// <param name="x">The value.</param>
    [Obsolete("old")];
    METHOD DoIt(x AS INT) AS VOID
        RETURN

    [Obsolete]
    METHOD Other() AS VOID
        RETURN
END CLASS
