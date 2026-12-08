// dialect: VO
// OI-130 statement quirks: Q91 the last top-level function of a file holds a LOCAL FUNCTION; Q16 an expression cut at a comma
// behind a comparison when a comment or a continuation lies in front of the comma; Q50 an expression cut at IS (an
// expression body, a local); Q59 a nested local function's locals; Q64 DELEGATE (...) { ... } AS T; Q71 OUT on a continued
// line, and IS T VAR x on a VAR line.
USING System.Collections.Generic

CLASS Statements
    METHOD Lines(o AS OBJECT) AS VOID
        LOCAL n := 1 AS INT
        VAR det := SELF:Add(1;
            , IIF(n>0, n, 1);
            , 2)
        VAR cp := SELF:Add(1, IIF(n>0, n, 1) /*first*/, ;
            2)
        VAR lOk := o IS NOT NULL
        RETURN

    METHOD IsText(o AS OBJECT) AS LOGIC => o IS STRING

    METHOD Outer() AS VOID
        LOCAL FUNCTION Middle(n AS INT) AS INT
            LOCAL FUNCTION Inner(x AS INT) AS INT
                LOCAL nInner AS INT
                nInner := x * 2
                RETURN nInner
            END FUNCTION
            VAR nMiddle := Inner(n)
            RETURN nMiddle
        END FUNCTION
        ? Middle(1)
        RETURN

    METHOD Handler() AS VOID
        LOCAL hDone := DELEGATE (sender AS OBJECT, e AS EventArgs) {
            ? sender
        } AS EventHandler
        ? hDone
        RETURN

    METHOD Calls(aList AS List<OBJECT>) AS VOID
        LOCAL cOut AS STRING
        VAR lOk := SELF:TryRead(1 ;
            , 2 ;
            , OUT cOut)
        VAR oFirst := aList:Find({ q => q IS STRING VAR cText .and. cText:Length > 0 })
        ? lOk, oFirst
        RETURN

    METHOD Add(a AS USUAL, b := NIL AS USUAL, c := NIL AS USUAL) AS USUAL
        RETURN a

    METHOD TryRead(a AS INT, b AS INT, c OUT STRING) AS LOGIC
        c := ""
        RETURN TRUE
END CLASS

FUNCTION Start AS VOID
    LOCAL cName AS STRING
    VAR nCount := 1
    LOCAL FUNCTION Helper() AS INT
        RETURN nCount
    END FUNCTION
    cName := "start"
    ? Helper()
    RETURN
