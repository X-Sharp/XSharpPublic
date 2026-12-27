//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

// Key enumeration is optional. A spilled partition can prevent a complete traversal.
INTERNAL INTERFACE ISqlKeySource
    PROPERTY SingleKey AS SqlEqualityKeyFieldPair GET
    PROPERTY KeyCount AS INT GET
    PROPERTY CanEnumerate AS LOGIC GET
    PROPERTY CanIntersect AS LOGIC GET
    METHOD TryGetKeys(keys OUT IEnumerable<USUAL[]>) AS LOGIC
    METHOD TryIntersectKeys(later AS ISqlKeySource) AS LOGIC
END INTERFACE

END NAMESPACE
