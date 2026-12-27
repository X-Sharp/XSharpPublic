//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System

BEGIN NAMESPACE XSharp.Data.Sql

// Nested SQL operators share the statement budget. A reentrant command owns
// a separate scope even when it runs on the same thread and data session.
INTERNAL SEALED CLASS SqlTemporaryStorage IMPLEMENTS IDisposable
    [ThreadStatic];
    INTERNAL STATIC Current AS SqlTemporaryStorage
    PRIVATE _previous AS SqlTemporaryStorage
    INTERNAL Memory := RuntimeState.SqlTemporaryIndexMemoryLimit AS INT64
    INTERNAL Disk := RuntimeState.SqlTemporaryIndexDiskLimit AS INT64

    INTERNAL STATIC METHOD BeginStatement(nested := FALSE AS LOGIC) AS SqlTemporaryStorage
        IF (nested .AND. Current != NULL) .OR. (Current == NULL .AND. !RuntimeState.SqlOptimizeTemporaryIndexes)
            RETURN NULL
        ENDIF
        Current := SqlTemporaryStorage{}{_previous := Current}
        RETURN Current

    PUBLIC METHOD Dispose() AS VOID
        Current := SELF:_previous
        RETURN
END CLASS
END NAMESPACE
