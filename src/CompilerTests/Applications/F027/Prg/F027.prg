// F027. FoxPro: "Name = value" in a subclass changes the inherited property, it does not create a second property.
// The methods of the parent class, including Init, must see the new value.
// The expected values were produced with VFP 9
USING XSharp.VFP

FUNCTION Start() AS VOID
    LOCAL oC AS ChildClass
    oC := ChildClass{}
    xAssert( oC:Values() == "child,child guarded,text now,changed list" )
    xAssert( oC.InitSaw == "child,child guarded,text now,changed list" )
    // property of a class in the runtime
    xAssert( ((Custom) oC):Top == 55 )
    // property of the class itself
    xAssert( oC.Own == "own" )
    // a new value is seen by the methods of the parent class as well
    oC:Change()
    xAssert( oC:Values() == "changed,changed guarded,text now,changed list" )
    oC.Pub = "outside"
    xAssert( oC:Values() == "outside,changed guarded,text now,changed list" )
    // more than one level
    LOCAL oG AS GrandChildClass
    oG := GrandChildClass{}
    xAssert( oG:Values() == "child,child guarded,grandchild,changed list" )
    xAssert( oG.InitSaw == "child,child guarded,grandchild,changed list" )
    // the parent class is not changed
    xAssert( ParentClass{}:Values() == "parent,parent guarded,1,list" )
    // redeclared without a value: the value of the parent class
    xAssert( RedeclaredClass{}:Values() == "parent,parent guarded,last,list" )
    // with NEW there is a second property
    LOCAL oN AS NewClass
    oN := NewClass{}
    xAssert( oN.Pub == "new" )
    xAssert( oN:Values() == "parent,parent guarded,1,list" )
    // class that already has the method that sets the initial values
    xAssert( ByHandClass{}:Values() == "parent,by hand,1,list" )
    // the other names of the class are not affected
    xAssert( oC:EvalBlock(41) == 42 )
    ? "All tests passed"
RETURN

DEFINE CLASS ParentClass AS Custom
    Pub = "parent"
    PROTECTED Guarded
    Guarded = "parent guarded"
    Num = 1
    List = "list"
    InitSaw = ""
    PROCEDURE Init
        THIS.InitSaw = THIS.Values()
    ENDPROC
    FUNCTION Values() AS STRING
        RETURN TRANSFORM(THIS.Pub) + "," + TRANSFORM(THIS.Guarded) + "," + TRANSFORM(THIS.Num) + "," + TRANSFORM(THIS.List)
    ENDFUNC
ENDDEFINE

DEFINE CLASS ChildClass AS ParentClass
    PUB = "child"
    PROTECTED Guarded
    Guarded = "child guarded"
    Num = "text now"
    List = "changed" + " list"
    Top = 55
    Own = "own"
    Block = {|x| x + 1}
    PROCEDURE Change() AS VOID
        THIS.Pub = "changed"
        THIS.Guarded = "changed guarded"
    ENDPROC
    FUNCTION EvalBlock(n AS INT) AS INT
        RETURN EVAL(THIS.Block, n)
    ENDFUNC
ENDDEFINE

DEFINE CLASS GrandChildClass AS ChildClass
    Num = "grandchild"
ENDDEFINE

DEFINE CLASS RedeclaredClass AS ParentClass
    PROTECTED Guarded
    Num = "first"
    Num = "last"
ENDDEFINE

DEFINE CLASS NewClass AS ParentClass
    NEW Pub = "new"
ENDDEFINE

DEFINE CLASS ByHandClass AS ParentClass
    PROTECTED OVERRIDE PROCEDURE _InitProperties() AS VOID
        SUPER:_InitProperties()
        THIS.Guarded = "by hand"
    ENDPROC
ENDDEFINE

PROC xAssert(l AS LOGIC) AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    END IF
    ? "Assertion passed"
RETURN
