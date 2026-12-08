// dialect: Core
USING System.IO
USING System.Collections.Generic

FUNCTION Loops(n AS INT, c AS List<STRING>) AS INT
    LOCAL total := 0 AS INT
    LOCAL i AS INT
    FOR VAR b := 1 TO n
        total += b
    NEXT
    FOR i := 1 TO n
        total += i
    NEXT
    FOREACH VAR x IN c
        total += x:Length
    NEXT
    FOREACH s AS STRING IN c
        total += s:Length
    NEXT
    FOREACH IMPLIED y IN c
        total += y:Length
    NEXT
    FOREACH s2 IN c
        total += 1
    NEXT
    FOREACH AWAIT VAR w IN c
        total += 1
    NEXT
    RETURN total

FUNCTION Patterns(o AS OBJECT, s AS STRING) AS INT
    LOCAL x AS OBJECT
    LOCAL k AS INT
    IF o IS StringReader VAR f .AND. f:Peek() > 1
        k := 1
    ELSEIF o IS StreamReader VAR g
        k := g:Peek()
    ENDIF
    IF o IS Stream
        k := 2
    ENDIF
    IF o IS NULL
        k := 3
    ENDIF
    IF o IS NOT NULL
        k := 4
    ENDIF
    x := o ASTYPE Stream
    DO CASE
    CASE o IS TextReader VAR t
        k := t:Peek()
    OTHERWISE
        k := 5
    ENDCASE
    Int32.TryParse(s, OUT VAR n)
    Int32.TryParse(s, OUT m AS INT)
    Int32.TryParse(s, OUT VAR _)
    Int32.TryParse(s, OUT k)
    Swap(REF k, REF n)
    Probe(OUT NULL)
    RETURN n + m + k

FUNCTION Swap(a REF INT, b REF INT) AS VOID
    RETURN

FUNCTION Probe(o OUT OBJECT) AS VOID
    o := NULL
    RETURN

CLASS Decls
    PRIVATE _n AS INT

    METHOD Read(o AS OBJECT, c AS List<STRING>) AS INT
        USING VAR r := StringReader{"a"}
        USING IMPLIED r2 := StringReader{"b"}
        USING LOCAL IMPLIED r3 := StringReader{"c"}
        USING STATIC VAR r4 := StringReader{"d"}
        FOR VAR p := 0 TO 3
            _n += p
        NEXT
        FOREACH VAR z IN c
            _n += z:Length
        NEXT
        IF o IS StringReader VAR h
            _n += h:Peek()
        ENDIF
        Int32.TryParse("1", OUT VAR q)
        RETURN _n + q

    METHOD Mixed(c AS List<STRING>) AS VOID
        FOREACH t AS STRING IN c
            IF Int32.TryParse(t, OUT VAR v)
                _n += v
            ENDIF
        NEXT
        RETURN
END CLASS
