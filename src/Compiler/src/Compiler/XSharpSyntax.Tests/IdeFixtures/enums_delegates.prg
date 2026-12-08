// dialect: Core
USING System

BEGIN NAMESPACE Fixture.Enums

    ENUM Color AS BYTE
        MEMBER Red := 1
        Green

        Blue := Red + 2
    END ENUM

    PUBLIC ENUM Access INHERIT DWORD
        None := 0
        Read := 1 << 0
        Write := 1 << 1
    END ENUM

    DELEGATE Handler(sender AS OBJECT, e AS EventArgs) AS VOID

    INTERNAL DELEGATE Fn<T>(x AS T) AS LOGIC WHERE T IS CLASS

    DELEGATE NoArgs AS INT

    CLASS Holder
        ENUM Kind
            One
            Two := 5
        END ENUM
        DELEGATE Callback(k AS Kind) AS VOID
        EXPORT current AS Kind
    END CLASS

END NAMESPACE

ENUM Shapes.Corner
    TopLeft
    BottomRight
END ENUM

FUNCTION Start() AS VOID
    RETURN
