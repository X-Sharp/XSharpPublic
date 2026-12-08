// dialect: Core
/// <summary>A documented function.</summary>
FUNCTION Helper() AS INT
    RETURN 1

/// <summary>A documented class.</summary>
/// <remarks>Second line.</remarks>
CLASS Documented
    /// <summary>The value.</summary>
    EXPORT Value AS INT

    /// <summary>Does it.</summary>
    /// <param name="x">The value.</param>
    METHOD DoIt(x AS INT) AS VOID
        RETURN

    METHOD Plain() AS VOID
        RETURN

    /// <summary>A property.</summary>
    PROPERTY Name AS STRING AUTO
END CLASS
