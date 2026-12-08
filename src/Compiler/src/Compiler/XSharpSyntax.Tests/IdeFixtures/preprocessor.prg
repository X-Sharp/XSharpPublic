// dialect: Core
#include "fixture.vh"
#define MAX_COUNT 10

#ifdef MAX_COUNT
FUNCTION Limit() AS INT
    RETURN MAX_COUNT + FIXTURE_OFFSET
#endif

FUNCTION Other() AS INT
    RETURN 0
