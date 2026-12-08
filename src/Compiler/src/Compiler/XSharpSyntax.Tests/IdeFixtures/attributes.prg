// dialect: Core
USING System
[Serializable];
FUNCTION AfterUsing() AS VOID
    RETURN

[assembly: AssemblyTitle("Attributes")]

[Serializable][Obsolete("old")];
CLASS Attributed<[Foo] T>
    [NonSerialized] PRIVATE _value AS INT

    [Obsolete];
    CONSTRUCTOR()
        RETURN

    /// <summary>Does it.</summary>
    [Obsolete("old")];
    METHOD DoIt([CallerMemberName] name := "" AS STRING) AS VOID
        RETURN

    [Browsable(FALSE)] PROPERTY Value AS INT GET _value

    METHOD Plain() AS VOID
        RETURN

    [Obsolete]
    METHOD Other() AS VOID
        RETURN
    [Conditional("DEBUG")]
END CLASS

ENUM Colors
    [Description("Red")];
    Red
    Green
END ENUM

// the entry point
[STAThread]FUNCTION Start() AS VOID
    RETURN
