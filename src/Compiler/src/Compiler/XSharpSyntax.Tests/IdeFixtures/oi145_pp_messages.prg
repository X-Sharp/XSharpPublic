// dialect: VO
// OI-145 Task 15: #error, #warning, #stdout, #nullable and #line, well-formed and malformed, active and inactive,
// in the file and in an include (the lex parity gate runs every fixture)
#include "oi145_pp_messages.vh"
#warning hi
#warning
#stdout hello
#stdout
#error oops
#error
#nullable enable
#nullable disable warnings
#nullable
#nullable foo
#line 10
#line abc
#line 5 abc
#ifdef NOPE
#error oops
#error
#warning
#stdout
#nullable
#line
#line // c
#line 5 "x.prg"
#endif
FUNCTION PpMessages() AS INT
    LOCAL x := 1 AS INT
    RETURN x
