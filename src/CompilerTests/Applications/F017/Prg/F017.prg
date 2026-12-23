// F017. INT64 / UINT64 <-> IntPtr / UIntPtr conversions emit conv.i / conv.u / conv.i8 / conv.u8 (issue #2264).
// Before, they were identity conversions: in a 32-bit process the 8-byte INT64 was used as a 4-byte IntPtr
// (wrong values, AccessViolationException). This test is built for x86 so that the sizes differ.
DEFINE BIGVALUE := 1234567 AS INT64
FUNCTION Start() AS VOID
    LOCAL n := 42 AS INT64
    LOCAL u := 43 AS UINT64
    LOCAL p AS IntPtr
    LOCAL q AS UIntPtr
    // implicit, explicit, expression, DEFINE, parameter
    p := n
    xAssert( p:ToInt64() == 42 )
    p := (IntPtr) (n + 1)
    xAssert( p:ToInt64() == 43 )
    q := u
    xAssert( q:ToUInt64() == 43 )
    p := BIGVALUE
    xAssert( p:ToInt64() == 1234567 )
    xAssert( TakePtr(n) == 42 )
    xAssert( ReturnPtr(n) == IntPtr{42} )
    // back to INT64 / UINT64
    p := IntPtr{99}
    n := p
    xAssert( n == 99 )
    u := q
    xAssert( u == 43 )
    xAssert( ReturnInt64(IntPtr{77}) == 77 )
    // an INT64 file handle passed to the XSharp.Core file functions that take an IntPtr
    LOCAL cFile := System.IO.Path.Combine(System.IO.Path.GetTempPath(), "f017" + System.Guid.NewGuid():ToString("N") + ".txt") AS STRING
    LOCAL h64 := XSharp.Core.Functions.FCreate(cFile) AS INT64
    xAssert( h64 != -1 )
    xAssert( XSharp.Core.Functions.FWrite(h64, "abc") == 3 )
    xAssert( XSharp.Core.Functions.FClose(h64) )
    xAssert( System.IO.File.ReadAllText(cFile) == "abc" )
    System.IO.File.Delete(cFile)
    RETURN
FUNCTION TakePtr(x AS IntPtr) AS INT64
    RETURN x:ToInt64()
FUNCTION ReturnPtr(x AS INT64) AS IntPtr
    RETURN x
FUNCTION ReturnInt64(x AS IntPtr) AS INT64
    RETURN x
PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
