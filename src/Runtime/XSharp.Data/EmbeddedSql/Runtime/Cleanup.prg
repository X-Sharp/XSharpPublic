//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Runtime.ExceptionServices

BEGIN NAMESPACE XSharp.Data.Query

// Attempt every independent cleanup. Allocate the list only on failure.
INTERNAL STATIC CLASS SqlCleanup
    INTERNAL STATIC METHOD RecordFailure(failures REF List<Exception>, failure AS Exception) AS VOID
        failures ??= List<Exception>{}
        failures:Add(failure)
        RETURN

    INTERNAL STATIC METHOD ThrowFailures(failures AS List<Exception>, statementFailure := NULL AS Exception, ;
        single := FALSE AS LOGIC) AS VOID
        IF failures != NULL
            IF statementFailure != NULL
                failures:Insert(0, statementFailure)
            ELSEIF single .AND. failures:Count == 1
                ExceptionDispatchInfo.Capture(failures[0]):Throw()
            ENDIF
            THROW AggregateException{"SQL cleanup failed", failures}
        ENDIF
        RETURN
END CLASS

END NAMESPACE
