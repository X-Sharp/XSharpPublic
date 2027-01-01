//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL INTERFACE ISqlKeySource
    PROPERTY SingleKey AS SqlEqualityKeyFieldPair GET
    PROPERTY KeyCount AS INT GET
    PROPERTY Keys AS IEnumerable<USUAL[]> GET
    METHOD TryIntersectKeys(later AS ISqlKeySource) AS LOGIC
END INTERFACE

END NAMESPACE
