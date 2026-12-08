// dialect: Core
// Entities with their own END line: an entity that another entity follows directly ends at the EOS of its END line
CLASS Lines
    METHOD First() AS VOID
        RETURN
    END METHOD
    METHOD Second() AS VOID
        RETURN
    END METHOD

    /// <summary>A documented method.</summary>
    METHOD Third() AS VOID
        RETURN
    END METHOD
    CONSTRUCTOR()
        RETURN
    END CONSTRUCTOR
#define LINES_X 1
    METHOD Fourth() AS VOID
        RETURN
    END METHOD
    METHOD Fifth() AS VOID
        RETURN
    END METHOD
END CLASS

CLASS Empty
END CLASS
FUNCTION Uno() AS VOID
    RETURN
END FUNCTION
FUNCTION Dos() AS VOID
    RETURN
END FUNCTION
FUNCTION Tres() AS VOID
    RETURN
END FUNCTION
USING System.Text
FUNCTION Cuatro() AS VOID
    RETURN
END FUNCTION
BEGIN NAMESPACE Fixture.EndLines
END NAMESPACE

PROCEDURE Last()
    RETURN
