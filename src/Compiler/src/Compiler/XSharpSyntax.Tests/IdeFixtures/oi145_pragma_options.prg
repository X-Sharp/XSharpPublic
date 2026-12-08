// dialect: VO
// OI-145 Task 16: #pragma options shapes (memvar on / off / default, the pop form, other options, malformed lines that only
// report an error), active and inside a false #ifdef (the lex parity gate runs every fixture and compares the memvar table)
FUNCTION PragmaOn() AS VOID
    LOCAL x := 1 AS INT
#pragma options("memvar", on)
    x := 2
#pragma options("MemVar", OFF)
    x := 3
#pragma options ( "memvars" , default )
    x := 4
    RETURN

FUNCTION PragmaPop() AS VOID
    LOCAL y := 1 AS INT
#pragma options(memvar, enable)
    y := 2
#pragma options(pop)
    y := 3
#pragma options on memvar
    y := 4
#pragma options ( POP ) // comment
    y := 5
    RETURN

FUNCTION PragmaInactive() AS VOID
    LOCAL z := 1 AS INT
#ifdef OI145_NOT_DEFINED
#pragma options("memvar", true)
    z := 2
#else
#pragma options("memvar", false)
    z := 3
#endif
    z := 4
    RETURN

FUNCTION PragmaOther() AS VOID
    LOCAL w := 1 AS INT
#pragma options("vo2", on)
#pragma options("all", on)
#pragma options("memvar", maybe)
#pragma options("memvar")
#pragma options(on)
#pragma options memvar on
#pragma options
#pragma warnings(165, off)
#pragma foo("memvar", on)
    w := 2
    RETURN
