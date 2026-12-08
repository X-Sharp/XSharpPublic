// dialect: VO
// OI-130 Q89: XsParser declares no locals for a deconstruction VAR (a, b) := ... Q90: keywords used as names (FOREACH field,
// an enum member or a field named abstract or default, a statement starting with event:). Q88: a '>' operator in an
// initializer ends it at the next comma, so the next argument (oWin) is read as a declarator.
USING System.Collections.Generic

ENUM Kinds
    Plain := 1
    abstract := 2
    Other := 3
END ENUM

CLASS Names
    PUBLIC STATIC INITONLY default := Names{} AS Names
    PUBLIC STATIC INITONLY abstract := Names{} AS Names
    PUBLIC STATIC INITONLY Third := Names{} AS Names

    METHOD Split(cText AS STRING) AS STRING
        VAR (cLeft, cRight) := Pair(cText)
        RETURN cLeft + cRight

    METHOD Fields(aNames AS List<STRING>) AS INT
        LOCAL nCount := 0 AS INT
        FOREACH field AS STRING IN aNames
            nCount += SLen(field)
        NEXT
        RETURN nCount

    METHOD Handle(event AS OBJECT, lFirst AS LOGIC) AS VOID
        IF lFirst
            event:Handled := TRUE
        ELSE
            event:Handled := FALSE
        ENDIF
        RETURN

    METHOD Show(oWin AS OBJECT) AS VOID
        VAR oCond := Names{;
            {|n| n > 0},;
            oWin,;
            "text"}
        RETURN

    METHOD Pair(c AS STRING) AS ValueTuple<STRING, STRING>
        RETURN ValueTuple<STRING, STRING>{c, c}

    METHOD Notify(n AS INT, o AS OBJECT, c AS STRING) AS VOID
        RETURN
END CLASS
