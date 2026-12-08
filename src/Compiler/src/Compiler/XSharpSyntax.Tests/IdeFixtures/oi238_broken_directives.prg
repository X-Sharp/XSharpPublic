// dialect: VO
// OI-238 Task 6 (spec G4): broken directive lines. The new path drops only each broken line (a diagnostic on the active ones);
// today's path loses the preprocessing of the whole file. The lex parity gate counts this file under its cause brokendirective.
#define OI238_A
#line
#line 5 "oi238_other.prg"
#pragma warnings ( pop
#include "oi238_broken_include.vh"
#include "oi238_not_there.vh"
#ifdef OI238_NOPE
#pragma warnings ( 123 , off
#line
#endif
FUNCTION BrokenDirectives() AS INT
#ifdef OI238_A
    LOCAL x := 1 AS INT
#else
    LOCAL x := 2 AS INT
#endif
#ifdef OI238_FROM_INCLUDE
    x += 10
#endif
    RETURN x
