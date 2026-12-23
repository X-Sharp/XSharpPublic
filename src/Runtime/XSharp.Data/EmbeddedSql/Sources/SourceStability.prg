//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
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
    INTERNAL STATIC METHOD IsBuiltinDbf(rdd AS IRdd) AS LOGIC
        RETURN rdd != NULL .AND. (rdd:Driver == "DBFVFP" .OR. rdd:Driver == "DBFCDX" .OR. rdd:Driver == "DBF") .AND. ;
            RegisteredRDD.Find(rdd:Driver)?:RddType == rdd:GetType()

    INTERNAL STATIC METHOD IsStableProbeSource(rdd AS IRdd) AS LOGIC
        RETURN IsStableFieldSource(rdd) .AND. SqlWorkarea.IsWorkareaUnfilteredUnordered(rdd)

    INTERNAL STATIC METHOD IsStableFieldSource(rdd AS IRdd, requireExclusive := TRUE AS LOGIC) AS LOGIC
        RETURN IsStableDbfSource(rdd, requireExclusive) .AND. !IsMemoryVariableAlias(rdd)

    INTERNAL STATIC METHOD IsStableDbfSource(rdd AS IRdd, requireExclusive := TRUE AS LOGIC) AS LOGIC
        RETURN rdd IS Workarea VAR area .AND. (!requireExclusive .OR. area:Exclusive) .AND. ;
            !area:HasRelations .AND. !area:HasActiveFilter .AND. ;
            rdd:Info(DBI_ISDBF, NULL) IS LOGIC VAR dbf .AND. dbf .AND. ;
            !(DbTransactionManager.CurrentLevel > 0 .AND. DbTransactionManager.IsRddTransactable(rdd))
END CLASS

END NAMESPACE
