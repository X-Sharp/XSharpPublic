// dialect: Core
USING System
USING System.Collections
USING System.Collections.Generic

BEGIN NAMESPACE Fixture.Signatures

    INTERFACE IFoo
        PROPERTY Bar AS INT GET
    END INTERFACE

    CLASS Store<T> IMPLEMENTS IEnumerable<T>, IFoo
        PRIVATE items AS List<T>

        CONSTRUCTOR(capacity AS INT) AS VOID
            items := List<T>{capacity}
            RETURN

        CONSTRUCTOR() => Init()

        METHOD Init() AS VOID
            items := List<T>{}
            RETURN

        METHOD GetValue<TValue>(key AS STRING) AS TValue WHERE TValue IS NEW()
            LOCAL a := 1 AS INT
            LOCAL b := 2 AS INT
            IF a < b
                RETURN TValue{}
            ENDIF
            RETURN TValue{}

        METHOD IEnumerable.GetEnumerator() AS IEnumerator
            LOCAL e AS IEnumerator
            e := items:GetEnumerator()
            RETURN e

        ACCESS IFoo.Bar AS INT
            RETURN items:Count

        METHOD Fill(an PARAMS CONST INT[], b AS CONST LOGIC) AS VOID
            RETURN

        METHOD Collect(n AS INT, ...) AS INT
            RETURN n

        METHOD FindForm() AS OBJECT => SELF

        METHOD FindOwner AS OBJECT => SELF

    END CLASS

    STATIC CLASS StringExtensions
        STATIC METHOD Ext(SELF s AS STRING, n AS INT) AS INT
            RETURN s:Length + n
    END CLASS

    CLASS VoStore

    METHOD Lookup<TValue>(key AS STRING) AS TValue WHERE TValue IS NEW() CLASS VoStore
        LOCAL found AS TValue
        RETURN found

    METHOD IDisposable.Dispose() AS VOID CLASS VoStore
        RETURN

    METHOD FindOwner AS OBJECT => SELF CLASS VoStore

    ACCESS IFoo.Bar AS INT CLASS VoStore
        RETURN 0

    METHOD Fill(an PARAMS CONST INT[], b AS CONST LOGIC) AS VOID CLASS VoStore
        RETURN

    STATIC METHOD Ext(SELF s AS STRING, n AS INT) AS INT CLASS VoStore
        RETURN n

    METHOD Twice(a AS INT) AS INT => a * 2 CLASS VoStore

    METHOD Sum(n AS INT, ...) AS INT CLASS VoStore
        RETURN n

    CONSTRUCTOR(a AS INT) AS VOID CLASS VoStore
        RETURN

    CONSTRUCTOR() CLASS VoStore => SELF:Fill(NULL, TRUE)

    FUNCTION AEval<T>(a AS T[], b AS Action<T>) AS VOID WHERE T IS CLASS
        FOREACH x AS T IN a
            b(x)
        NEXT
        RETURN

    FUNCTION Count(n AS INT, ...) AS INT
        RETURN n

    FUNCTION Low(a AS WORD) AS DWORD STRICT => (DWORD) a

END NAMESPACE
