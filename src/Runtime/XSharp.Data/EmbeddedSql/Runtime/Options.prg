//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System

BEGIN NAMESPACE XSharp.Data.Sql

/// Runtime switches used by the embedded SQL implementation.
INTERNAL STATIC CLASS EmbeddedSqlRuntimeOptions
    PUBLIC CONST DisableOptimizationsSwitch := "XSharp.VFP.EmbeddedSql.DisableOptimizations" AS STRING
    PUBLIC CONST DisableOutOfScopeJoinWorkAreaCompatibilitySwitch := ;
        "XSharp.VFP.EmbeddedSql.DisableOutOfScopeJoinWorkAreaCompatibility" AS STRING

    PUBLIC STATIC METHOD OptimizationsEnabled() AS LOGIC
        AppContext.TryGetSwitch(DisableOptimizationsSwitch, OUT VAR disabled)
        RETURN !disabled

    PUBLIC STATIC METHOD OutOfScopeJoinWorkAreaCompatibilityEnabled() AS LOGIC
        AppContext.TryGetSwitch(DisableOutOfScopeJoinWorkAreaCompatibilitySwitch, OUT VAR disabled)
        RETURN !disabled
END CLASS

END NAMESPACE
