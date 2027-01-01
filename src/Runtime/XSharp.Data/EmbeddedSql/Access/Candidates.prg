//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

// Matches are borrowed until the next probe. FALSE requests the original scan.
// A successful empty result is a proven miss. A failed read must propagate.
INTERNAL INTERFACE ISqlCandidateLookup
    METHOD TryFindMatches(matches OUT IReadOnlyList<LONG>) AS LOGIC
END INTERFACE

// NULL and the empty set have different membership results, including for NOT IN.
INTERNAL INTERFACE ISqlMembership
    METHOD Evaluate(candidate AS USUAL, negated AS LOGIC) AS SqlTriState
END INTERFACE

INTERNAL INTERFACE ISqlCountLookup
    METHOD FindCount() AS SqlMatchCount
END INTERFACE

// A sorted lookup can decline a wide span even when no record list was built.
INTERNAL INTERFACE ISqlCandidateSource
    METHOD ScanCount() AS INT
    METHOD ScanAt(position AS INT) AS LONG
END INTERFACE

INTERNAL STRUCTURE SqlCandidates
    PRIVATE INITONLY _matches AS IReadOnlyList<LONG>
    PRIVATE INITONLY _source AS ISqlCandidateSource
    INTERNAL INITONLY Count AS INT
    INTERNAL INITONLY Probed AS LOGIC

    // Callers with an existing bitmap or RDD scan retain that fallback.
    INTERNAL STATIC METHOD Probe(lookup AS ISqlCandidateLookup) AS IReadOnlyList<LONG>
        IF lookup != NULL .AND. lookup:TryFindMatches(OUT VAR matches)
            RETURN matches
        ENDIF
        RETURN NULL

    INTERNAL CONSTRUCTOR(lookup AS ISqlCandidateLookup, records := NULL AS IReadOnlyList<LONG>, tuples := 0 AS INT)
        VAR matches := Probe(lookup)
        SELF:Probed := matches != NULL
        SELF:_matches := matches ?? records
        IF SELF:_matches == NULL
            SELF:_source := lookup ASTYPE ISqlCandidateSource
        ENDIF
        SELF:Count := SELF:_matches?:Count ?? SELF:_source?:ScanCount() ?? tuples

    INTERNAL METHOD At(position AS INT) AS LONG
        IF SELF:_matches != NULL
            RETURN SELF:_matches[position]
        ENDIF
        RETURN IIF(SELF:_source != NULL, SELF:_source:ScanAt(position), position)
END STRUCTURE

END NAMESPACE
