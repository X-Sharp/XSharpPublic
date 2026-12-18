// F016. FoxPro: SET(cSetting) returns what VFP 9 returns: "ON" or "OFF" for the on/off settings, the order and
// filter of the selected work area, and VFP's default value for the settings X# does not support.
FUNCTION Start() AS VOID
    LOCAL cTable, cCdx AS STRING
    LOCAL lSafety := (LOGIC) XSharp.RT.Functions.Set(Set.Safety) AS LOGIC
    cTable := System.IO.Path.Combine(System.IO.Path.GetTempPath(), "f016" + System.Guid.NewGuid():ToString("N") + ".dbf")
    cCdx := System.IO.Path.ChangeExtension(cTable, ".cdx"):ToUpperInvariant()
    TRY
        // on/off settings, and a name shortened to 4 letters
        SET SAFETY OFF
        xAssert( SET("SAFETY") == "OFF" )
        SET SAFETY ON
        xAssert( SET("safe") == "ON" )
        // SET TALK is kept for SET("TALK")
        SET TALK OFF
        xAssert( SET("TALK") == "OFF" )
        SET TALK ON
        xAssert( SET("TALK") == "ON" )
        // settings that X# does not support return the VFP default
        xAssert( SET("CLASSLIB") == "" .AND. SET("PROCEDURE") == "" .AND. SET("SKIP") == "" )
        xAssert( SET("NOTIFY") == "ON" .AND. SET("REPORTBEHAVIOR") == 80 )
        // ORDER: TAG name OF the .cdx file, in upper case, and DESCENDING for a descending tag
        DbCreate(cTable, {{"ID","N",4,0}, {"NAME","C",10,0}}, "DBFVFP")
        DbUseArea(TRUE, "DBFVFP", cTable, "T16", FALSE, FALSE)
        xAssert( SET("ORDER") == "" )
        INDEX ON id TAG id
        INDEX ON name TAG name
        xAssert( SET("ORDER") == "TAG NAME OF " + cCdx )
        INDEX ON id TAG iddesc DESCENDING
        xAssert( SET("ORDER") == "TAG IDDESC OF " + cCdx + " DESCENDING" )
        SET FILTER TO id > 1
        xAssert( SET("FILTER") == "id > 1" )
        // an empty work area
        SELECT 0
        xAssert( SET("ORDER") == "" .AND. SET("FILTER") == "" .AND. SET("RELATION") == "" )
    FINALLY
        XSharp.RT.Functions.Set(Set.Safety, lSafety)
        DbCloseAll()
        System.IO.File.Delete(cTable)
        System.IO.File.Delete(System.IO.Path.ChangeExtension(cTable, ".cdx"))
    END TRY
    RETURN

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
