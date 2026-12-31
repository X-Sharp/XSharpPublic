//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Sql
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL STATIC CLASS SqlSourceStability
    // The macro compiler interprets a physical M->field as a memory variable.
    INTERNAL STATIC METHOD IsMemoryVariableAlias(rdd AS IRdd) AS LOGIC
        RETURN String.Equals(rdd:Alias, "M", StringComparison.OrdinalIgnoreCase)

    // Custom drivers can observe individual field reads and record positioning.
    INTERNAL STATIC METHOD HasStableFields(rdd AS IRdd) AS LOGIC
        RETURN rdd != NULL .AND. SqlRddDrivers.Capabilities(rdd):HasFlag(SqlRddCapabilities.StableFields)

    INTERNAL STATIC METHOD CanIndexFields(rdd AS IRdd) AS LOGIC
        RETURN HasStableFields(rdd) .AND. IsStableProbeSource(rdd)

    INTERNAL STATIC METHOD AreStableProbeSources(tables AS IList<STRING>) AS LOGIC
        IF DbTransactionManager.CurrentLevel > 0
            RETURN FALSE
        ENDIF
        FOREACH VAR tableName IN tables
            VAR rdd := SqlWorkarea.TryGetRdd(tableName)
            IF !IsStableProbeSource(rdd)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    INTERNAL STATIC METHOD IsStableProbeSource(rdd AS IRdd) AS LOGIC
        RETURN IsStableFieldSource(rdd) .AND. SqlWorkarea.IsWorkareaUnfilteredUnordered(rdd)

    INTERNAL STATIC METHOD IsStableFieldSource(rdd AS IRdd, requireExclusive := TRUE AS LOGIC) AS LOGIC
        RETURN IsStableRowSource(rdd, requireExclusive) .AND. !IsMemoryVariableAlias(rdd)

    INTERNAL STATIC METHOD IsStableRowSource(rdd AS IRdd, requireExclusive := TRUE AS LOGIC) AS LOGIC
        RETURN !(rdd IS IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1) .AND. ;
            rdd IS Workarea VAR area .AND. (!requireExclusive .OR. area:Exclusive) .AND. ;
            !area:HasRelations .AND. !area:HasActiveFilter .AND. ;
            (rdd:Info(DBI_ISDBF, NULL) IS LOGIC VAR dbf .AND. dbf .OR. HasStableFields(rdd)) .AND. ;
            !(DbTransactionManager.CurrentLevel > 0 .AND. DbTransactionManager.IsRddTransactable(rdd))

    INTERNAL STATIC METHOD CanBindFields(rdd AS IRdd) AS LOGIC
        RETURN HasStableFields(rdd) .AND. IsStableFieldSource(rdd)
END CLASS

END NAMESPACE
