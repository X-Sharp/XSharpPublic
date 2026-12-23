//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    // Keep cleanup failures visible without losing the statement error.
    // Allocate the error list only on the exceptional path.
    INTERNAL STATIC METHOD ReleaseSqlSources(statementFailure AS Exception, sources AS SqlSourceWorkAreaScope, ;
        derived AS SqlDerivedTableScope, area AS SqlWorkAreaScope, restoreArea := TRUE AS LOGIC, ;
        opened := NULL AS List<IRdd>, reads := NULL AS IDisposable) AS VOID
        LOCAL failures := NULL AS List<Exception>
        IF opened != NULL
            TRY
                SqlTableFiles.CloseSources(opened)
            CATCH failure AS Exception
                RecordCleanupFailure(REF failures, failure)
            END TRY
        ENDIF
        TRY
            sources:Dispose()
        CATCH failure AS Exception
            RecordCleanupFailure(REF failures, failure)
        END TRY
        TRY
            derived:Dispose()
        CATCH failure AS Exception
            RecordCleanupFailure(REF failures, failure)
        END TRY
        IF restoreArea
            TRY
                area:Restore()
            CATCH failure AS Exception
                RecordCleanupFailure(REF failures, failure)
            END TRY
        ENDIF
        TRY
            reads?:Dispose()
        CATCH failure AS Exception
            RecordCleanupFailure(REF failures, failure)
        END TRY
        ThrowCleanupFailures(failures, statementFailure)
        RETURN

    INTERNAL STATIC METHOD ThrowCleanupFailures(failures AS List<Exception>, statementFailure := NULL AS Exception) AS VOID
        IF failures != NULL
            IF statementFailure != NULL
                failures:Insert(0, statementFailure)
            ENDIF
            THROW AggregateException{"SQL source cleanup failed", failures}
        ENDIF
        RETURN

    INTERNAL STATIC METHOD RecordCleanupFailure(failures REF List<Exception>, failure AS Exception) AS VOID
        IF failures == NULL
            failures := List<Exception>{}
        ENDIF
        failures:Add(failure)
        RETURN
END CLASS

END NAMESPACE
