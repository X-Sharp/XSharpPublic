// F012. FoxPro with /fox2: LOCAL laX[n] / laX(n), with or without AS <type>, declares a VFP array,
// like LOCAL ARRAY laX[n] and like VFP 9 (the type is ignored). https://github.com/X-Sharp/XSharpPublic/issues/1994
// LOCAL DIM laX[n] AS <type> stays a .NET array.
FUNCTION Start() AS VOID
    LOCAL la1[3]
    LOCAL la2[3] AS ARRAY
    LOCAL la3[3] AS STRING
    LOCAL la4(2,4)
    LOCAL DIM la5[3] AS INT
    LOCAL m.x, laX[1], m.y
    xAssert( IsFox(la1) .AND. ALEN(la1) == 3 .AND. ValType(la1[1]) == "L" )
    xAssert( IsFox(la2) .AND. ALEN(la2) == 3 )
    xAssert( IsFox(la3) .AND. ALEN(la3) == 3 )
    la3[1] := 42                        // AS STRING is only a hint, as in VFP
    xAssert( la3[1] == 42 )
    xAssert( IsFox(la4) .AND. ALEN(la4, 1) == 2 .AND. ALEN(la4, 2) == 4 .AND. ALEN(la4) == 8 )
    xAssert( la5:GetType() == typeof(INT[]) .AND. la5:Length == 3 )
    // issue 1994: declared with [1], then resized with DIMENSION
    LOCAL MyArray[1]
    DIMENSION MyArray[3,2]
    MyArray[1,1] := "Matt"
    MyArray[3,2] := "Adams"
    xAssert( ALEN(MyArray) == 6 )
    xAssert( ALEN(MyArray, 1) == 3 )
    xAssert( MyArray[3,2] == "Adams" )
    // in a list with other locals, then STORE TO the whole array
    STORE "x" TO laX
    xAssert( IsFox(laX) .AND. ALEN(laX, 1) == 1 .AND. laX[1] == "x" )
    x := 1
    y := 2
    xAssert( x + y == 3 )
    RETURN

FUNCTION IsFox(o AS OBJECT) AS LOGIC
    RETURN o IS __FoxArray

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
