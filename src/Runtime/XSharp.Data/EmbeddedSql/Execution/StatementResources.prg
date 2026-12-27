//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

// Source scopes are acquired together. Read scopes and temporary storage are
// attached by the command that owns them, in its existing acquisition order.
INTERNAL STRUCTURE SqlStatementResources
    INTERNAL Area AS SqlWorkAreaScope
    INTERNAL Sources AS SqlSourceWorkAreaScope
    INTERNAL Derived AS SqlDerivedTableScope
    INTERNAL Opened AS List<SqlOwnedCursor>
    INTERNAL Reads AS IDisposable
    INTERNAL Storage AS SqlTemporaryStorage

    INTERNAL CONSTRUCTOR(query AS FoxSelectContext, preservePositions AS LOGIC)
        SELF:Area := SqlWorkAreaScope.Capture()
        SELF:Derived := SqlDerivedTableScope{query}
        SELF:Sources := SqlSourceWorkAreaScope{query, preservePositions}
        SELF:Opened := NULL
        SELF:Reads := NULL
        SELF:Storage := NULL

    INTERNAL METHOD Release(statementFailure AS Exception, restoreArea := TRUE AS LOGIC) AS VOID
        LOCAL failures := NULL AS List<Exception>
        TRY
            SELF:Storage?:Dispose()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        IF SELF:Opened != NULL
            SqlTableFiles.CloseSources(SELF:Opened, REF failures)
        ENDIF
        TRY
            SELF:Sources:Dispose()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        TRY
            SELF:Derived:Dispose()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        IF restoreArea
            TRY
                SELF:Area:Restore()
            CATCH failure AS Exception
                SqlCleanup.RecordFailure(REF failures, failure)
            END TRY
        ENDIF
        TRY
            SELF:Reads?:Dispose()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        SqlCleanup.ThrowFailures(failures, statementFailure)
        RETURN
END STRUCTURE

END NAMESPACE
