#define FOO 2
#define BAR 1
function start as Void
local x as long
#if FOO == 2
    x := 42
#elif FOO == BAR
    x := 43
#elif BAR == 1
    x := 44
#else
    x := 46
#endif
? x
RETURN
