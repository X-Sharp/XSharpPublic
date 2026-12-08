// dialect: VO
// W5 Task 2 in VO: typed literal arrays, the x][y dimensions, and the ranks behind '>' that the VO lexer makes one bracketed string
INTERNAL GLOBAL t := <CHAR>{ ' ' } AS CHAR[]
GLOBAL DIM g[2][3] AS INT
DEFINE Ones := <INT>{1, 1}

FUNCTION Typed()
    LOCAL x := <INT>{1, 2} AS INT[]
    LOCAL l := List<INT>[]{2}
    LOCAL DIM m[2][3] AS INT
    IF x[1] < x[2] .AND. x[2] > x[1]
        x := <INT>{}
    ENDIF
    RETURN <OBJECT>{ x, l }

VOSTRUCT Pair ALIGN 4
    MEMBER DIM a[2][3] AS INT
    MEMBER DIM b[2, 3] AS WORD
    MEMBER DIM c[2] [3][4] AS BYTE
END VOSTRUCT
