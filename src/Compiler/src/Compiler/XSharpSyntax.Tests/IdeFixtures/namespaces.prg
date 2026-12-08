// dialect: Core
USING System
USING STATIC System.Math
USING Coll := System.Collections.Generic
GLOBAL USING System.Text
USING STATIC UNSAFE System.Runtime.InteropServices
#using System.IO

BEGIN NAMESPACE Fixture.Outer
    USING System.Linq

    CLASS First
    END CLASS

    BEGIN NAMESPACE Inner
        CLASS Second
            EXPORT n AS INT
        END CLASS
    END NAMESPACE

    CLASS Third
    END CLASS
END NAMESPACE

FUNCTION Between() AS VOID
    RETURN

BEGIN NAMESPACE Fixture.Popped
    FUNCTION Inside() AS VOID
        RETURN

    CLASS AfterPop
    END CLASS
END NAMESPACE

BEGIN NAMESPACE Fixture.Open
    CLASS Last
        METHOD M() AS VOID
            RETURN
    END CLASS
