USING System
USING System.IO
USING System.Threading
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

FUNCTION CheckLockByte(probe AS FileStream, offset AS INT64, held AS LOGIC) AS VOID
    TRY
        probe:Lock(offset, 1)
    CATCH ex AS IOException
        XunitAssert.Equal(33, _AND(ex:HResult, 65535))
        XunitAssert.True(held, "Unexpected lock at " + offset:ToString())
        RETURN
    END TRY
    probe:Unlock(offset, 1)
    XunitAssert.False(held, "Missing lock at " + offset:ToString())
    RETURN
