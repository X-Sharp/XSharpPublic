//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

// DML consumes tuples. SELECT owns the prepared source until the scan takes it.
INTERNAL STRUCTURE SqlJoinResult
    INTERNAL Tuples AS SqlTupleRows
    INTERNAL Source AS ISqlSelectRowSource

    INTERNAL METHOD Bind(tables AS IList<STRING>, state AS SqlOuterJoinRuntimeState) AS VOID
        IF SELF:Tuples != NULL
            SELF:Source := SqlSelectOuterRows{tables, state, SELF:Tuples}
            SELF:Tuples := NULL
        ELSE
            state:ResetNullState(tables)
        ENDIF
        RETURN

    INTERNAL METHOD TakeSource() AS ISqlSelectRowSource
        VAR source := SELF:Source
        SELF:Source := NULL
        RETURN source

    INTERNAL STATIC METHOD Release(source REF ISqlSelectRowSource, failure := NULL AS Exception) AS VOID
        VAR owner := source ASTYPE IDisposable
        source := NULL
        TRY
            owner?:Dispose()
        CATCH cleanup AS Exception WHEN failure != NULL
            LOCAL errors := NULL AS List<Exception>
            SqlCleanup.RecordFailure(REF errors, cleanup)
            SqlCleanup.ThrowFailures(errors, failure)
        END TRY
        RETURN
END STRUCTURE

END NAMESPACE
