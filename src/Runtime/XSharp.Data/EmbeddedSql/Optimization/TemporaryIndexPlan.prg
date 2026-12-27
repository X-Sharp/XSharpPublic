//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Threading

BEGIN NAMESPACE XSharp.Data.Sql

/// Size a new index only after the store has checked for a reusable index.
INTERNAL STRUCTURE SqlTemporaryIndexPlan
    INTERNAL CONST MinimumProbes := 16 AS INT
    INTERNAL Capacity AS INT
    INTERNAL FixedBytes AS INT64
    INTERNAL Budget AS INT64
    INTERNAL Workspace AS INT64
    INTERNAL Disk AS LOGIC

    INTERNAL STATIC METHOD TryPlan(storage AS SqlTemporaryStorage, count AS INT, width AS INT, ;
        probes AS LONG, ordering AS LOGIC, plan OUT SqlTemporaryIndexPlan) AS LOGIC
        plan := SqlTemporaryIndexPlan{}
        VAR rowBytes := 12 + 40 * width
        IF storage == NULL .OR. count < 64 .OR. (!ordering .AND. ;
           (probes < MinimumProbes .OR. (INT64)probes * count < 4096 .OR. probes < Math.Log(count, 2) * width))
            RETURN FALSE
        ENDIF
        VAR memory := storage:Memory
        VAR disk := CanSpill(storage, count, rowBytes, width, probes, ordering)
        VAR workspace := IIF(disk, Math.Min((INT64)262144, memory / 3), (INT64)0)
        VAR budget := memory - workspace
        VAR capacity := count
        IF (INT64)count * rowBytes > budget
            IF (INT64)count * rowBytes <= memory
                disk := FALSE
                workspace := 0
                budget := memory
            ELSEIF !disk .OR. budget < 2 * rowBytes
                RETURN FALSE
            ELSE
                capacity := (INT)(budget / (2 * rowBytes))
            ENDIF
        ENDIF
        plan:Capacity := capacity
        plan:FixedBytes := (INT64)capacity * rowBytes
        plan:Budget := budget
        plan:Workspace := workspace
        plan:Disk := disk
        RETURN TRUE

    // Compare repeated scans against sorting and buffered merge passes. For
    // TOP the saving is the non-key projections avoided on discarded rows.
    PRIVATE STATIC METHOD CanSpill(storage AS SqlTemporaryStorage, count AS INT, rowBytes AS INT, width AS INT, probes AS LONG, ordering AS LOGIC) AS LOGIC
        IF !RuntimeState.SqlOptimizeTemporaryDiskIndexes
            RETURN FALSE
        ENDIF
        VAR bytes := (INT64)count * rowBytes
        IF storage:Memory < 65536 .OR. storage:Disk < (INT64)count * (4 + width) * 2
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskBudgetRejections)
            RETURN FALSE
        ENDIF
        VAR runs := Math.Max(1.0, (REAL8)bytes * 3 / storage:Memory)
        VAR passes := 1 + Math.Ceiling(Math.Log(runs, 4))
        IF IIF(ordering, probes < 2 + passes, probes < Math.Max(32.0, Math.Log(count, 2) * width + 6 * passes))
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskCostRejections)
            RETURN FALSE
        ENDIF
        RETURN TRUE
END STRUCTURE

END NAMESPACE
