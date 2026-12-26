// F028. FoxPro: member arrays with (): oGroup.Buttons(2), oForm.Controls(1), oGrid.Columns(1), typed and late bound.
// In VFP the first element is 1, also for the collections of Windows Forms that start with 0.
USING System.Collections.Generic
USING System.Windows.Forms

FUNCTION Start() AS VOID
    LOCAL oT AS TestGroup
    LOCAL u, i
    oT := TestGroup{}
    u = oT
    i = 2
    // indexed property, typed. There is also a private field with the same name
    xAssert( oT.Buttons(2) == "Button2" )
    xAssert( oT.Buttons[2] == "Button2" )
    xAssert( oT.Buttons(i) == "Button2" )
    xAssert( oT.Cells(2, 3) == "2-3" )
    // late bound
    xAssert( u.Buttons(2) == "Button2" )
    xAssert( u.Buttons[2] == "Button2" )
    xAssert( u.Buttons(i) == "Button2" )
    xAssert( u.Cells(2, 3) == "2-3" )
    // an error in the property is not hidden
    LOCAL lError := FALSE AS LOGIC
    TRY
        ? u.Buttons(9)
    CATCH AS System.Exception
        lError := TRUE
    END TRY
    xAssert( lError )

    // Windows Forms: Controls(1) is the first control
    LOCAL oPanel AS Panel
    oPanel := Panel{}
    oPanel:Controls:Add( Label{} { Name := "First" } )
    oPanel:Controls:Add( Label{} { Name := "Second" } )
    u = oPanel
    xAssert( oPanel.Controls(1).Name == "First" )
    xAssert( oPanel.Controls(i).Name == "Second" )
    xAssert( oPanel.Controls("Second").Name == "Second" )
    xAssert( u.Controls(1).Name == "First" )
    xAssert( u.Controls[2].Name == "Second" )
    xAssert( u.Controls(i).Name == "Second" )
    // [] on a typed collection is the normal .NET index
    xAssert( oPanel:Controls[0]:Name == "First" )

    LOCAL oGrid AS DataGridView
    oGrid := DataGridView{}
    oGrid:Columns:Add( "ColA", "A" )
    oGrid:Columns:Add( "ColB", "B" )
    u = oGrid
    xAssert( oGrid.Columns(1).Name == "ColA" )
    xAssert( u.Columns(2).Name == "ColB" )

    // Other .NET lists are not changed: they start with 0
    u = oT
    xAssert( oT.Names(0) == "zero" )
    xAssert( u.Names(0) == "zero" )
    xAssert( u.Names(1) == "one" )
    ? "All tests passed"
RETURN

CLASS TestGroup
    PRIVATE buttons AS List<STRING>
    PROPERTY Names AS List<STRING> AUTO
    CONSTRUCTOR()
        SELF:buttons := List<STRING>{} {"Button1", "Button2", "Button3"}
        SELF:Names   := List<STRING>{} {"zero", "one"}
        RETURN
    PROPERTY Buttons[ i AS INT ] AS STRING GET SELF:buttons[ i - 1 ]
    PROPERTY Cells[ nRow AS INT, nCol AS INT ] AS STRING GET nRow:ToString() + "-" + nCol:ToString()
END CLASS

PROC xAssert(l AS LOGIC) AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    END IF
    ? "Assertion passed"
RETURN
