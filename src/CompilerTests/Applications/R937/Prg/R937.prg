// R937 - /memvar+ and locals with a typed array: XS0029 for a call that accesses the locals
// Calls that access the locals of the caller (/memvar+) in functions with typed array locals, array parameters and
// parameters of a generic type. There is no conversion from USUAL to these types.
// The FoxPro runtime is needed for Eval(), Type(), Evaluate() and MExec() with access to the locals of the caller.

FUNCTION Start() AS VOID
    ReadLocals()
    WriteLocals()
    WriteParameters(INT[]{3}, "x")
    xAssert(Generic<INT>{}:Test(41) == 41)
    xAssert(Generic<STRING>{}:Test("abc") == "abc")
    xAssert(Generic<INT[]>{}:Test(NULL) == NULL)
    RETURN

FUNCTION ReadLocals() AS VOID
    LOCAL aInt AS INT[]
    LOCAL aMulti AS INT[,]
    LOCAL aNull := NULL AS STRING[]
    LOCAL cb AS CODEBLOCK
    aInt := INT[]{2}
    aMulti := INT[,]{2, 3}
    cb := {|x| x + 1}
    xAssert(Eval(cb, 1) == 2)
    xAssert(Type("aInt") != "U")
    xAssert(aInt:Length == 2)
    xAssert(aMulti:Length == 6)
    xAssert(aNull == NULL)
    RETURN

FUNCTION WriteLocals() AS VOID
    LOCAL aInt AS INT[]
    LOCAL aOther AS INT[]
    LOCAL aSaved AS INT[]
    LOCAL aMulti AS INT[,]
    LOCAL aNull := NULL AS STRING[]
    LOCAL n AS INT
    aInt := aSaved := INT[]{2}
    aOther := INT[]{5}
    aMulti := INT[,]{2, 3}
    n := 1
    // another local is changed: the arrays keep their value
    Evaluate("n := 5")
    xAssert(n == 5)
    xAssert((OBJECT) aInt == (OBJECT) aSaved)
    xAssert(aMulti:Length == 6)
    xAssert(aNull == NULL)
    // the array itself is changed
    Evaluate("aInt := aOther")
    xAssert((OBJECT) aInt == (OBJECT) aOther)
    xAssert(aInt:Length == 5)
    RETURN

FUNCTION WriteParameters(aParam AS INT[], cParam AS STRING) AS VOID
    Evaluate("cParam := 'y'")
    xAssert(cParam == "y")
    xAssert(aParam:Length == 3)
    RETURN

CLASS Generic<T>
    METHOD Test(oValue AS T) AS T
        LOCAL n AS INT
        n := 1
        Evaluate("n := 7")
        xAssert(n == 7)
        RETURN oValue
END CLASS

PROC xAssert(l AS LOGIC) AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
    RETURN
