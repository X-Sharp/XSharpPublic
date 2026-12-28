// R938 - #command rules with a list marker or a repeat group that matches nothing
// The preprocessor tried to match the list again and again, and the compiler did not end.

// used for the lines that do not match the rules below. The last rule is tried first.
#command LISTREC <*rest*> => Result("other", FALSE)
#command SHOWREC <*rest*> => Result("other", FALSE)
#command DISPREC <*rest*> => Result("other", FALSE)

#command LISTREC [<list,...>] [<p: TO PRINTER>] [WHILE <while>] => Result("list" [+ <"while">], <.p.>)
#command SHOWREC <v1> [<vn,...>] [<p: TO PRINTER>] => Result(<"v1"> [+ <"vn">], <.p.>)
#command DISPREC <v1> [<vn,...> [FOO <xn>]] [<p: TO PRINTER>] => Result(<"v1"> [+ <"vn">], <.p.>)

GLOBAL gcResult AS STRING

FUNCTION Start() AS VOID
    LISTREC A, B TO PRIX WHILE C
    xAssert(gcResult == "other|False")
    LISTREC A, B WHILE C TO PRINTER
    xAssert(gcResult == "listC|True")
    LISTREC TO PRINTER WHILE C
    xAssert(gcResult == "listC|True")
    LISTREC WHILE C
    xAssert(gcResult == "listC|False")
    SHOWREC A TO PRIX
    xAssert(gcResult == "other|False")
    SHOWREC A TO PRINTER
    xAssert(gcResult == "A|True")
    SHOWREC A B TO PRINTER
    xAssert(gcResult == "AB|True")
    DISPREC A TO PRIX
    xAssert(gcResult == "other|False")
    DISPREC A TO PRINTER
    xAssert(gcResult == "A|True")
    DISPREC A B TO PRINTER
    xAssert(gcResult == "AB|True")
    DISPREC A B FOO C TO PRINTER
    xAssert(gcResult == "AB|True")
    RETURN

FUNCTION Result(c AS STRING, l AS LOGIC) AS VOID
    gcResult := c + "|" + l:ToString()
    RETURN

PROC xAssert(l AS LOGIC) AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString() + ": " + gcResult}
    ENDIF
    ? "Assertion passed"
    RETURN
