// F014. FoxPro: the BROWSE command (rules in FoxProCmd.xh -> __FoxBrowse -> VfpUIService.Provider:Browse).
// The provider of this test keeps the settings and does not show a window.
#define F014_TITLE "Config table"
FUNCTION Start() AS VOID
    LOCAL cFile AS STRING
    LOCAL oTest AS F014Provider
    LOCAL oGrid, lcTitle
    cFile := System.IO.Path.Combine(System.IO.Path.GetTempPath(), "f014" + System.Guid.NewGuid():ToString("N") + ".dbf")
    oTest := F014Provider{}
    XSharp.VFP.VfpUIService.Provider := oTest
    DbCreate(cFile, {{"ID","N",4,0}, {"NAME","C",10,0}, {"CITY","C",10,0}}, "DBFVFP")
    DbUseArea(TRUE, "DBFVFP", cFile, "CUST", FALSE, FALSE)
    DbAppend()
    TRY
        // no clauses
        BROWSE
        xAssert( oTest:Cfg:Title == "CUST" .AND. oTest:Cfg:Fields:Count == 0 .AND. ! oTest:Cfg:NoWait )
        // the title is an expression, also a LOCAL or a #define
        BROWSE TITLE F014_TITLE
        xAssert( oTest:Cfg:Title == "Config table" )
        lcTitle := "two"
        BROWSE TITLE IIF(lcTitle = "two", "yes " + lcTitle, "no") NOWAIT
        xAssert( oTest:Cfg:Title == "yes two" .AND. oTest:Cfg:NoWait )
        // abbreviated, with clauses that are ignored
        BROW LAST NOMENU
        xAssert( oTest:Cfg:Title == "CUST" )
        BROWSE NORMAL NOLINK WIDTH 20 FONT "Arial", 9 STYLE "B" NOEDIT
        xAssert( oTest:Cfg:NoEdit .AND. ! oTest:Cfg:NoAppend .AND. ! oTest:Cfg:NoDelete )
        BROWSE NOMODIFY NOAPPEND NODELETE TIMEOUT 5
        xAssert( oTest:Cfg:NoEdit .AND. oTest:Cfg:NoAppend .AND. oTest:Cfg:NoDelete .AND. oTest:Cfg:Timeout == 5 )
        // FOR, with a field that is called like a clause
        BROWSE FOR id > 10 .AND. name = "x" TITLE "T"
        xAssert( oTest:Cfg:ForCondition != NULL .AND. oTest:Cfg:Title == "T" )
        xAssert( ! (LOGIC) Eval(oTest:Cfg:ForCondition) )
        // NAME
        oGrid := NIL
        BROWSE NAME oGrid NOWAIT
        xAssert( AsString(oGrid) == "the grid" )
        // FIELDS: the field NAME is not the NAME clause
        BROWSE FIELDS id:R, name NOWAIT
        xAssert( oTest:Names() == "id,name" .AND. oTest:Cfg:Fields[0]:ReadOnly .AND. oTest:Cfg:NoWait )
        BROWSE FIELDS name, id
        xAssert( oTest:Names() == "name,id" )
        BROWSE FIELDS name:H="Full, name":20, init = LEFT(name, 1) + "x", cust.city TITLE "F"
        xAssert( oTest:Names() == "name,init,city" .AND. oTest:Cfg:Title == "F" )
        xAssert( oTest:Cfg:Fields[0]:Caption == "Full, name" .AND. oTest:Cfg:Fields[0]:Width == 20 )
        xAssert( oTest:Cfg:Fields[1]:IsCalculated .AND. ! oTest:Cfg:Fields[2]:IsCalculated )
        // FIELDS and NAME, in both orders
        oGrid := NIL
        BROWSE FIELDS id, city NAME oGrid NOWAIT
        xAssert( AsString(oGrid) == "the grid" .AND. oTest:Names() == "id,city" .AND. oTest:Cfg:NoWait )
        oGrid := NIL
        BROWSE NAME oGrid FIELDS id, city
        xAssert( AsString(oGrid) == "the grid" .AND. oTest:Names() == "id,city" )
        // BROWSE is not a reserved word
        LOCAL browse AS LONG
        browse := 3
        xAssert( browse == 3 )
    FINALLY
        DbCloseAll()
        System.IO.File.Delete(cFile)
    END TRY
    // no table open
    LOCAL lError := FALSE AS LOGIC
    TRY
        BROWSE
    CATCH
        lError := TRUE
    END TRY
    xAssert( lError )
    RETURN

CLASS F014Provider INHERIT XSharp.VFP.HeadlessUIProvider
    EXPORT Cfg AS XSharp.VFP.BrowseSettings
    OVERRIDE METHOD Browse(oSettings AS XSharp.VFP.BrowseSettings) AS OBJECT
        SELF:Cfg := oSettings
        RETURN "the grid"
    METHOD Names() AS STRING
        LOCAL cResult := "" AS STRING
        FOREACH oField AS XSharp.VFP.BrowseField IN SELF:Cfg:Fields
            cResult += IIF(cResult == "", "", ",") + oField:Name
        NEXT
        RETURN cResult
END CLASS

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
