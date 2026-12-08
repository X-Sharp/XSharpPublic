// dialect: Core
// W5 Task 4: casts with keyword-like operands, double casts, parenthesized lists, tuple expressions, deconstruction, discards
// (tuple types and designations, which XsParser does not read: casts_tuples_q69.prg)
USING System.Collections.Generic

FUNCTION Casts(n AS LONG, nDword AS DWORD, u AS USUAL, element AS OBJECT, r AS OBJECT) AS DWORD
    LOCAL b := (BYTE) IIF(n == 0, 0, 1) AS BYTE
    LOCAL a := (ARRAY) u AS ARRAY
    VAR o := (System.Object) (OBJECT) element
    VAR i := (INT) (DWORD) n
    VAR p := (INT) SELECT()
    LOCAL s := (STRING) element AS STRING
    Use((T) element, (OBJECT) @r, (_winSIZE PTR) @r:Right)
    RETURN (DWORD) nInt * nDword

FUNCTION Parens(a AS INT, b AS INT, n AS INT) AS INT
    LOCAL x := (a) - b AS INT
    VAR y := (a) + b
    ? (n):ToString()
    x := (a := b, n)
    VAR z := (INT) n++
    RETURN (x := 1, y := 2, x + y)

FUNCTION Tuples(t AS OBJECT, c AS INT, d AS STRING) AS OBJECT
    VAR t3 := TUPLE{ i1 := 1, i2 := TRUE }
    VAR t4 := Tuple{123, "abc"}
    LOCAL t5 := TUPLE(c, d) AS OBJECT
    (c, d) := t
    {c, d} := t
    RETURN TUPLE{c, d, 3}

FUNCTION Discards(o AS Foo) AS VOID
    o:TryGet(OUT _)
    o:TryGet(OUT VAR _)
    o:TryGet(OUT VAR found)
    RETURN

CLASS Foo
    PROPERTY Value AS INT AUTO

    METHOD TryGet(n OUT INT) AS LOGIC
        n := (INT) SELF:Value
        RETURN TRUE
END CLASS
