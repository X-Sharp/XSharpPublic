//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    INTERNAL STATIC METHOD ReleaseSqlSources(statementFailure AS Exception, sources AS SqlSourceWorkAreaScope, ;
        derived AS SqlDerivedTableScope, area AS SqlWorkAreaScope, restoreArea := TRUE AS LOGIC, ;
        opened := NULL AS List<SqlOwnedCursor>, reads := NULL AS IDisposable, ;
        storage := NULL AS SqlTemporaryStorage) AS VOID
        LOCAL failures := NULL AS List<Exception>
        TRY
            storage?:Dispose()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        IF opened != NULL
            SqlTableFiles.CloseSources(opened, REF failures)
        ENDIF
        TRY
            sources:Dispose()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        TRY
            derived:Dispose()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        IF restoreArea
            TRY
                area:Restore()
            CATCH failure AS Exception
                SqlCleanup.RecordFailure(REF failures, failure)
            END TRY
        ENDIF
        TRY
            reads?:Dispose()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        SqlCleanup.ThrowFailures(failures, statementFailure)
        RETURN
END CLASS

END NAMESPACE
