//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

/// Holds the active aggregate group during single-compile grouped expression evaluation.
INTERNAL CLASS SqlGroupEvaluationScope
    INTERNAL SelectContext AS FoxSelectContext
    INTERNAL AggregationContext AS SqlSelectAggregationContext
    INTERNAL CurrentGroup AS SqlAggregateGroup
    INTERNAL ResolvingAliases AS HashSet<STRING>

    INTERNAL CONSTRUCTOR(selectContext AS FoxSelectContext, aggregationContext AS SqlSelectAggregationContext)
        SELF:SelectContext := selectContext
        SELF:AggregationContext := aggregationContext
        RETURN
END CLASS

END NAMESPACE
