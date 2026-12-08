// dialect: Core
USING System.Collections.Generic

CLASS ValueClass
    PUBLIC valueFloat AS REAL8
END CLASS

CLASS Person
    PUBLIC Name AS STRING
    PUBLIC Age AS INT

    METHOD Make() AS Func<INT, INT>
        VAR f := { n AS INT =>
            LOCAL m := n * 2 AS INT
            IF m > 10
                m := 10
            ENDIF
            RETURN m
        }
        RETURN f

    METHOD Next() AS INT
        LOCAL q := 1 AS INT
        RETURN q
END CLASS

FUNCTION Inits() AS VOID
    VAR l := List<INT>{} {1, 2, 3}
    LOCAL IMPLIED a := List<INT>{}{1,2,3}
    VAR o := Person{}{ Name := "x", Age := 3 }
    VAR n := List<ValueClass>{} { ValueClass{} { valueFloat := 1.1 } }
    VAR d := Dictionary<STRING,INT>{}{ {"a", 1}, {"b", 2} }
    VAR t := CLASS{ Name := "x", Count := l:Count }
    VAR u := CLASS{ o, n }
    LOCAL arr := { 1, 2 } AS ARRAY
    RETURN

FUNCTION Lambdas(list AS List<INT>) AS INT
    VAR f := { =>
        LOCAL x := 1 AS INT
        RETURN x
    }
    VAR g := {|a|
        LOCAL y := a AS INT
        RETURN y * 2
    }
    VAR h := {|a, b| =>
        VAR s := a + b
        RETURN s
    }
    list:ForEach({ i =>
        VAR z := i + 1
        FOR VAR j := 1 TO z
            ? j
        NEXT
    })
    VAR k := { =>
        VAR inner := { p AS INT =>
            DO WHILE p > 0
                p--
            ENDDO
            RETURN p
        }
        RETURN inner(3)
    }
    LOCAL after := 2 AS INT
    RETURN f() + g(1) + after

FUNCTION Returns() AS Func<INT, INT>
    RETURN { i AS INT =>
        LOCAL r := i AS INT
        RETURN r
    }

FUNCTION After() AS INT
    LOCAL w := 2 AS INT
    RETURN w
