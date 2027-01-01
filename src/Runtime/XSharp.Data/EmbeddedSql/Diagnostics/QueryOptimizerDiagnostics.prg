//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//


BEGIN NAMESPACE XSharp.Data.Query

INTERNAL STATIC CLASS QueryOptimizerDiagnostics
    INTERNAL STATIC IndependentCrossTableOrPlans AS INT
    INTERNAL STATIC CrossTableOrCandidatePlans AS INT
    INTERNAL STATIC IndexEqualitySeeks AS INT
    INTERNAL STATIC BoundedRangeScans AS INT
    INTERNAL STATIC InListSeeks AS INT
    INTERNAL STATIC LikePrefixSeeks AS INT
    INTERNAL STATIC IndexRangeEntriesScanned AS INT
    INTERNAL STATIC ExpressionIndexSeeks AS INT
    INTERNAL STATIC CompositePrefixSeeks AS INT
    INTERNAL STATIC NullIndexScans AS INT
END CLASS

END NAMESPACE
