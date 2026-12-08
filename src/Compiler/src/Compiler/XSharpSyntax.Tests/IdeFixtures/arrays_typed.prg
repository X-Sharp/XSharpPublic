// dialect: Core
// W5 Task 2: typed literal arrays <T>{...}, STACKALLOC, array creation with an array type, the x][y dimensions (arraysub)
USING System.Collections.Generic

DEFINE Primes := <INT>{2, 3, 5, 7}
GLOBAL Blanks := <CHAR>{ ' ' } AS CHAR[]
GLOBAL DIM Grid[2][3] AS INT

FUNCTION Arrays(x AS INT, y AS INT) AS VOID
    LOCAL e := <STRING>{} AS STRING[]
    LOCAL DIM z[2][3] AS INT
    Use(<INT>{1}, <OBJECT>{ x, y })
    IF x < y .AND. y > x
        ? x < y
    ENDIF
    Use(x < y, y > x)
    THROW <OBJECT>{ x }

FUNCTION VoStyle()
    LOCAL t := <INT>{ 1, 2 }
    LOCAL u := INT[]{2}
    LOCAL w := t[1] < u[1]
    RETURN <OBJECT>{ t, u }

UNSAFE FUNCTION Stack() AS VOID
    VAR p := STACKALLOC <DWORD>{1, 2}
    VAR q := STACKALLOC DWORD[]{10}
    LOCAL stackalloc := 1 AS INT
    ? stackalloc + 1
    RETURN

CLASS Holder
    EXPORT DIM m[2][3] AS INT
    PRIVATE items := <STRING>{ "a", "b" } AS STRING[]

    METHOD Make() AS OBJECT[]
        LOCAL a := <INT>{1, 2} AS INT[]
        VAR l := <List<INT>>{ List<INT>{} }
        VAR d := DWORD[]{10}
        VAR g := List<INT>[]{2}
        VAR o := ARRAY OF INT {5} { 1, 2, 3, 4, 5 }
        RETURN <OBJECT>{ a, l }
END CLASS
