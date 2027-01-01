// F004. FoxPro date and datetime literals in the forms VFP accepts: {^yyyy-mm-dd[,][hh[:mm[:ss]][a|p]]},
// with / or . in the date, and a space, a comma or a T before the time (expected values from VFP 9)

FUNCTION Start() AS VOID
    xAssert( {^2026/12/15} == {^2026-12-15} )
    xAssert( DTOS({^2026/12/15}) == "20261215" )
    xAssert( DTOS({^2026.12.15}) == "20261215" )
    xAssert( ValType({^2026/12/15}) == "D" )
    xAssert( ValType({^2026/12/15 }) == "D" )
    xAssert( ValType({^2026/12/15 09:05:42}) == "T" )
    xAssert( TTOC({^2026/12/15 09:05:42}, 1) == "20261215090542" )
    xAssert( TTOC({^2026/12/15,09:05:42}, 1) == "20261215090542" )
    xAssert( TTOC({^2026-12-15T09:05:42}, 1) == "20261215090542" )
    xAssert( TTOC({^2026/12/15 9:5}, 1) == "20261215090500" )
    xAssert( TTOC({^2026/12/15  10:00}, 1) == "20261215100000" )
    xAssert( TTOC({^2026/12/15 9:05PM}, 1) == "20261215210500" )
    xAssert( TTOC({^2026/12/15 9:05 pm}, 1) == "20261215210500" )
    xAssert( TTOC({^2026-12-15 12:30 am}, 1) == "20261215003000" )
    xAssert( TTOC({^1900-01-01:00:00:00}, 1) == "19000101000000" )
    RETURN

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
