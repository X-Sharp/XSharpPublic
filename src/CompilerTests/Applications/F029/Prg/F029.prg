// F029. FoxPro: DEFINE CLASS with ADD OBJECT .. WITH, and with a base class that is not a Custom, such as Form or CommandButton.
// First all the properties have their values, then the objects are added, and then Init is called: once, with the arguments.
// The expected values were produced with VFP 9
USING XSharp.VFP

GLOBAL cLog := "" AS STRING

FUNCTION Start() AS VOID
    LOCAL o
    // A Custom with objects
    o = CREATEOBJECT("TestOwner", 5)
    xAssert( cLog == "[Child.Init from with 3 F][Child.Init mine 7 F][Owner.Init 5 from with mine]" )
    xAssert( o.oFirst.Name == "OFIRST" )
    xAssert( o.oSecond.Num == 7 )
    // The objects of the parent class come first
    cLog := ""
    o = CREATEOBJECT("TestSubOwner", 6)
    xAssert( cLog == "[Child.Init from with 3 F][Child.Init mine 7 F][Child.Init third 3 F][Owner.Init 6 from with mine]" )
    // An object that is not added to another one
    cLog := ""
    o = CREATEOBJECT("TestChild", 8)
    xAssert( cLog == "[Child.Init mine 3 T]" )

    // A base class that is not a Custom
    cLog := ""
    o = CREATEOBJECT("TestButton", 1, "two")
    xAssert( cLog == "[Button.Init Button 1 two]" )
    xAssert( o.Caption == "Button" )
    xAssert( o.Own == "own" )
    cLog := ""
    o = CREATEOBJECT("TestSubButton", 3, "four")
    xAssert( cLog == "[SubButton.Init Sub][Button.Init Sub 3 four]" )
    // PROCEDURE Click handles the event, and DODEFAULT() does not call it again
    cLog := ""
    xAssert( o.Click() )
    xAssert( cLog == "[Sub.Click][Button.Click]" )
RETURN

DEFINE CLASS TestChild AS Custom
    Text = "mine"
    Num = 3
    PROCEDURE Init
    LPARAMETERS p
        cLog += "[Child.Init " + THIS.Text + " " + THIS.Num.ToString() + " " + IIF( IsNumeric(p), "T", "F" ) + "]"
    ENDPROC
ENDDEFINE

DEFINE CLASS TestOwner AS Custom
    ADD OBJECT oFirst AS TestChild WITH Text = "from with"
    ADD OBJECT oSecond AS TestChild WITH Num = 7
    PROCEDURE Init
    LPARAMETERS p
        cLog += "[Owner.Init " + p.ToString() + " " + THIS.oFirst.Text + " " + THIS.oSecond.Text + "]"
    ENDPROC
ENDDEFINE

DEFINE CLASS TestSubOwner AS TestOwner
    ADD OBJECT oThird AS TestChild WITH Text = "third"
ENDDEFINE

DEFINE CLASS TestButton AS BaseButton
    Caption = "Button"
    Own = "own"
    PROCEDURE Init
    LPARAMETERS p1, p2
        cLog += "[Button.Init " + THIS.Caption + " " + p1.ToString() + " " + p2 + "]"
    ENDPROC
    PROCEDURE Click
        cLog += "[Button.Click]"
    RETURN DODEFAULT()
    ENDPROC
ENDDEFINE

DEFINE CLASS TestSubButton AS TestButton
    Caption = "Sub"
    PROCEDURE Init
    LPARAMETERS p1, p2
        cLog += "[SubButton.Init " + THIS.Caption + "]"
        DODEFAULT(p1, p2)
    ENDPROC
    PROCEDURE Click
        cLog += "[Sub.Click]"
    RETURN DODEFAULT()
    ENDPROC
ENDDEFINE

// The classes in XSharp.VFP.UI have these methods, see DefineClass.xh. The tests cannot use that assembly
CLASS BaseButton
    PRIVATE lSet AS LOGIC
    PROPERTY Caption AS STRING AUTO
    PROPERTY vfpClick AS STRING AUTO
    CONSTRUCTOR()
        SUPER()
    CONSTRUCTOR( args PARAMS USUAL[] )
        SUPER()
    VIRTUAL METHOD Click() AS VOID
        cLog += "[Wrong]"
    PROTECTED VIRTUAL METHOD _InitProperties() AS VOID
        RETURN
    PROTECTED METHOD __FoxBeginCreate() AS VOID
        IF ! SELF:lSet
            SELF:lSet := TRUE
            SELF:_InitProperties()
        ENDIF
    PROTECTED METHOD __FoxAddObject( cName AS STRING, oMember AS OBJECT ) AS VOID
        RETURN
    PROTECTED METHOD __FoxEndCreate( oType AS System.Type, args PARAMS USUAL[] ) AS VOID
        IF SELF:GetType() == oType
            XSharp.VFP.FoxObjectCreator.Created( SELF, args )
        ENDIF
END CLASS

PROC xAssert(l AS LOGIC) AS VOID
    IF .NOT. l
        ? cLog
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    END IF
    ? "Assertion passed"
RETURN
