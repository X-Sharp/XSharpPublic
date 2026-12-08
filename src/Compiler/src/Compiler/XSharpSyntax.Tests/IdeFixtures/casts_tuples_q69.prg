// dialect: Core
// W5 Task 4, Q69: tuple types (XSharp.g4 datatype #tupleDatatype) and designations (localdecl #varLocalDesignation /
// #typeLocalDesignation), which XsParser does not read: it takes the type up to its first token and declares one nameless local
// for a designation line. The adapter keeps the tuple type and declares the designated variables, as the compiler does.

FUNCTION Tuples(t2 AS Tuple(INT, STRING)) AS (INT, LOGIC, INT)
    LOCAL t AS (INT, STRING)
    LOCAL named AS (i1 AS INT, i2 AS LOGIC)
    VAR (c, d) := t2
    LOCAL (e AS INT, f AS STRING) := t2
    RETURN TUPLE{t2:Item1, named:i2, 3}

CLASS Holder
    PROPERTY Pair AS (INT, STRING) AUTO
    EXPORT Named AS TUPLE(a AS INT, b AS INT)

    METHOD Swap(t REF (INT, STRING)) AS (STRING, INT)
        RETURN TUPLE{t:Item2, t:Item1}
END CLASS
