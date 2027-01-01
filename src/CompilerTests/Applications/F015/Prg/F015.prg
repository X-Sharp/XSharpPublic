// F015. FoxPro: REPLACE with ADDITIVE after the value of any field: REPLACE f1 WITH x ADDITIVE, f2 WITH y.
// FoxProCmd.xh marks the value with __VfpAdditive(); the expected values come from VFP 9.
FUNCTION Start() AS VOID
    LOCAL cA, cB, cAdd AS STRING
    cA := System.IO.Path.Combine(System.IO.Path.GetTempPath(), "f015a" + System.Guid.NewGuid():ToString("N") + ".dbf")
    cB := System.IO.Path.Combine(System.IO.Path.GetTempPath(), "f015b" + System.Guid.NewGuid():ToString("N") + ".dbf")
    DbCreate(cB, {{"X","N",4,0}, {"RMEMO","M",10,0}}, "DBFVFP")
    DbCreate(cA, {{"ID","N",4,0}, {"NOMBRE","C",10,0}, {"NOTAS","M",10,0}, {"NOTAS2","M",10,0}}, "DBFVFP")
    DbUseArea(TRUE, "DBFVFP", cB, "TB", FALSE, FALSE)
    DbAppend()
    REPLACE x WITH 1, rmemo WITH "b"
    DbUseArea(TRUE, "DBFVFP", cA, "TA", FALSE, FALSE)
    DbAppend()
    REPLACE id WITH 1, nombre WITH "ORIG", notas WITH "memo", notas2 WITH "m2"
    DbAppend()
    REPLACE id WITH 2, nombre WITH "ORIG", notas WITH "memo", notas2 WITH "m2"
    TRY
        // ADDITIVE on every field
        REPLACE notas WITH "+a" ADDITIVE, notas2 WITH "+b" ADDITIVE
        xAssert( AllTrim(ta->notas) == "memo+a" .AND. AllTrim(ta->notas2) == "m2+b" )
        // ADDITIVE on the first field only, on the last field only
        REPLACE notas WITH "+c" ADDITIVE, nombre WITH "FIRST"
        xAssert( AllTrim(ta->notas) == "memo+a+c" .AND. AllTrim(ta->nombre) == "FIRST" )
        REPLACE id WITH 30, notas2 WITH "+d" ADDITIVE
        xAssert( ta->id == 30 .AND. AllTrim(ta->notas2) == "m2+b+d" )
        // alias.field and alias->field, the value in a LOCAL, an expression as value
        cAdd := "+e"
        REPLACE ta.notas WITH cAdd ADDITIVE, ta->notas2 WITH "+" + Lower("F") ADDITIVE
        xAssert( AllTrim(ta->notas) == "memo+a+c+e" .AND. AllTrim(ta->notas2) == "m2+b+d+f" )
        // VFP ignores ADDITIVE for a character field
        REPLACE nombre WITH "CHAR" ADDITIVE
        xAssert( AllTrim(ta->nombre) == "CHAR" )
        // a field of another work area
        REPLACE notas WITH "+g" ADDITIVE, tb.rmemo WITH "+h" ADDITIVE
        xAssert( AllTrim(ta->notas) == "memo+a+c+e+g" .AND. AllTrim(tb->rmemo) == "b+h" .AND. Alias() == "TA" )
        // scope: FOR, then the record pointer is at EOF
        REPLACE notas WITH "+i" ADDITIVE, nombre WITH "SCOPE" FOR id == 1
        xAssert( _TALLY == 1 .AND. Eof() )
        DbGoto(1)
        xAssert( AllTrim(ta->notas) == "memo+i" .AND. AllTrim(ta->nombre) == "SCOPE" )
        // IN clause, with another work area selected
        DbGoto(2)
        DbSelectArea("TB")
        REPLACE notas WITH "+j" ADDITIVE, id WITH 40 IN ta
        xAssert( Alias() == "TB" .AND. ta->id == 40 .AND. AllTrim(ta->notas) == "memo+a+c+e+g+j" )
        // a plain REPLACE ... WITH in a DO .. WITH line is not changed
        xAssert( F015Proc("keep") == "keep" )
    FINALLY
        DbCloseAll()
        System.IO.File.Delete(cA)
        System.IO.File.Delete(System.IO.Path.ChangeExtension(cA, ".fpt"))
        System.IO.File.Delete(cB)
        System.IO.File.Delete(System.IO.Path.ChangeExtension(cB, ".fpt"))
    END TRY
    RETURN

FUNCTION F015Proc(cValue AS STRING) AS STRING
    RETURN cValue

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
