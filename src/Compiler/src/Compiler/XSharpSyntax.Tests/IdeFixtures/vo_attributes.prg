// dialect: VO
USING System
[Serializable];
FUNCTION AfterUsing() AS VOID
    RETURN

[assembly: AssemblyTitle("VoAttributes")]

[Serializable];
CLASS Attributed
    [NonSerialized] PRIVATE _value AS INT

    /// <summary>Does it.</summary>
    [Obsolete("old")];
    METHOD DoIt(name := "" AS STRING) AS VOID
        RETURN

    METHOD Plain() AS VOID
        RETURN

    [Obsolete]
    METHOD Other() AS VOID
        RETURN

[Obsolete];
METHOD Init() CLASS Attributed
    RETURN SELF

// the entry point
[STAThread]FUNCTION Start() AS VOID
    RETURN
