// F022. FoxPro with /fox3: a VAR local is early bound for the members of its type.
// The VFPXPorter generates VAR thisObject := this. thisObject.Name was late bound (Name could be a field of a cursor
// thisObject), and late binding does not find a PROTECTED property when the object is of a subclass.
// LOCAL name AS Type and unknown members are not changed.
#pragma options("fox3", on)
USING XSharp.VFP
FUNCTION Start() AS VOID
    LOCAL o AS ChildF022
    o := ChildF022{}
    xAssert( o:ReadProt() == 1 )
    xAssert( o:WriteProt() == 5 )
    xAssert( o:AddProt() == 7 )
    xAssert( o:ReadHidden() == "hidden" )
    xAssert( o:ReadChild() == "parent" )
    xAssert( o:InCodeblock() == 7 )
    xAssert( o:Added() == "added" )
    xAssert( TCursorVar() == "property" )
    xAssert( TCursorLocal() == "field" )
    xAssert( TCursorUntyped() == "field" )
    RETURN

CLASS ParentF022 INHERIT Custom
    PROTECTED PROPERTY Prot AS LONG AUTO := 1
    PRIVATE PROPERTY Hid AS STRING AUTO := "hidden"
    PROTECTED PROPERTY oChild AS ParentF022 AUTO
    PROPERTY cInfo AS STRING AUTO := "property"

    METHOD ReadProt() AS USUAL
        VAR thisObject := SELF
        RETURN thisObject.Prot

    METHOD WriteProt() AS USUAL
        VAR thisObject := SELF
        thisObject.Prot = 5
        RETURN thisObject.Prot

    METHOD AddProt() AS USUAL
        VAR thisObject := SELF
        thisObject.Prot += 2
        RETURN thisObject.Prot

    METHOD ReadHidden() AS USUAL
        VAR thisObject := SELF
        RETURN thisObject.Hid

    METHOD ReadChild() AS USUAL
        VAR thisObject := SELF
        thisObject.oChild = ParentF022{}
        thisObject.oChild.cInfo = "parent"
        RETURN thisObject.oChild.cInfo

    METHOD InCodeblock() AS USUAL
        VAR thisObject := SELF
        LOCAL cb = {|| thisObject.Prot }
        RETURN EVAL(cb)

    METHOD Added() AS USUAL
        // not a member of the type: still late bound
        VAR thisObject := SELF
        ADDPROPERTY(thisObject, "cAdded", "added")
        RETURN thisObject.cAdded
END CLASS

CLASS ChildF022 INHERIT ParentF022
END CLASS

FUNCTION TCursorVar()
    // VAR does not exist in FoxPro: the variable wins
    VAR curF022 := ParentF022{}
    CreateCursorF022()
    RETURN curF022.cInfo

FUNCTION TCursorLocal()
    // FoxPro code: the cursor wins, also for a typed local
    LOCAL curF022 AS ParentF022
    curF022 = ParentF022{}
    CreateCursorF022()
    RETURN ALLTRIM(curF022.cInfo)

FUNCTION TCursorUntyped()
    LOCAL curF022
    curF022 = ParentF022{}
    CreateCursorF022()
    RETURN ALLTRIM(curF022.cInfo)

PROCEDURE CreateCursorF022()
    CREATE CURSOR curF022 (cInfo C(10))
    INSERT INTO curF022 VALUES ("field")
    RETURN

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
