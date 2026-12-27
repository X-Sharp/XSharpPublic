//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

// Keep the physical path usable until the replacement has been built successfully.
INTERNAL SEALED CLASS SqlAdaptiveLookup IMPLEMENTS ISqlCandidateLookup, IDisposable
    PRIVATE _indexLookup AS SqlJoinIndexLookup
    PRIVATE _hashLookup AS SqlJoinHashLookup
    PRIVATE _buildHash AS Func<SqlJoinHashLookup>
    PRIVATE _probeLimit AS LONG
    PRIVATE _remainingCandidates AS INT64
    PRIVATE _previousCount AS INT
    PRIVATE _probes AS LONG
    PRIVATE _cacheHits AS INT64
    PRIVATE _consecutiveMisses AS LONG

    INTERNAL CONSTRUCTOR(physical AS SqlJoinIndexLookup, limit AS LONG, build AS Func<SqlJoinHashLookup>)
        SELF:_indexLookup := physical
        SELF:_probeLimit := limit
        SELF:_remainingCandidates := (INT64)limit * 4
        SELF:_buildHash := build

    PUBLIC METHOD TryFindMatches(matches OUT IReadOnlyList<LONG>) AS LOGIC
        IF SELF:_buildHash == NULL
            IF SELF:_hashLookup != NULL
                RETURN SELF:_hashLookup:TryFindMatches(OUT matches)
            ENDIF
            RETURN SELF:_indexLookup:TryFindMatches(OUT matches)
        ENDIF
        matches := SELF:FindAdaptiveMatches()
        SELF:_previousCount := matches:Count
        RETURN TRUE

    PRIVATE METHOD FindAdaptiveMatches() AS IReadOnlyList<LONG>
        // Even a cached seek can repeatedly return a large run for just one part of a composite key.
        IF SELF:_indexLookup:HasOtherKeys
            SELF:_remainingCandidates -= SELF:_previousCount
            IF SELF:_remainingCandidates <= 0
                RETURN SELF:TryHashMatches() ?? SqlCandidates.Probe(SELF:_indexLookup)
            ENDIF
        ENDIF
        LOCAL matches := SELF:_indexLookup:PrepareLookup(OUT VAR outerKey, OUT VAR normalizedKey, OUT VAR key) AS IReadOnlyList<LONG>
        IF matches != NULL
            // Cached empty results also have a key. NULL and impossible keys cost no lookup.
            IF normalizedKey != NULL
                SELF:_cacheHits++
                SELF:_consecutiveMisses := 0
            ENDIF
            RETURN matches
        ENDIF

        // After a full budget of lookups, two cache capacities of consecutive misses
        // justify switching if at least half the probe budget has been spent.
        IF SELF:_probes == SELF:_probeLimit .OR. ;
           (SELF:_consecutiveMisses >= 2 * SqlJoinIndexLookup.MaxCachedKeys .AND. ;
            SELF:_probes + SELF:_cacheHits >= SELF:_probeLimit .AND. (INT64)SELF:_probes * 2 >= SELF:_probeLimit)
            matches := SELF:TryHashMatches()
        ELSE
            SELF:_probes++
            SELF:_consecutiveMisses++
        ENDIF
        RETURN matches ?? SELF:_indexLookup:ReadMatches(outerKey, normalizedKey, key)

    PRIVATE METHOD TryHashMatches() AS IReadOnlyList<LONG>
        SELF:_hashLookup := SELF:_buildHash()
        SELF:_buildHash := NULL
        IF SELF:_hashLookup != NULL
            SELF:_indexLookup := NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinHashSwitches)
        ELSE
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveHashFallbacks)
        ENDIF
        RETURN SqlCandidates.Probe(SELF:_hashLookup)

    PUBLIC METHOD Dispose() AS VOID
        SELF:_hashLookup?:Dispose()
        RETURN
END CLASS

END NAMESPACE
