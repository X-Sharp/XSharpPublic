//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

/// ON decides matches before WHERE. The traversal owns and disposes the right-side set.
/// Right identifiers are physical records for leaves and tuple offsets for composite inputs.
INTERNAL STRUCTURE SqlJoinStep
    INTERNAL PreserveLeft AS LOGIC
    INTERNAL PreserveRight AS LOGIC
    INTERNAL MatchedRight AS SqlMatchedRecords
    INTERNAL Cross AS LOGIC
    PRIVATE _predicate AS SqlJoinPredicate
    PRIVATE _bundle AS SqlJoinPredicateBundle
    PRIVATE _matched AS LOGIC

    INTERNAL CONSTRUCTOR(kind AS FoxSelectJoinKind, bundle AS SqlJoinPredicateBundle, index AS INT)
        SELF:PreserveLeft := kind == FoxSelectJoinKind.Left .OR. kind == FoxSelectJoinKind.Full
        SELF:PreserveRight := kind == FoxSelectJoinKind.Right .OR. kind == FoxSelectJoinKind.Full
        SELF:_bundle := bundle
        SELF:_predicate := bundle:Plans[index]
        SELF:Cross := kind == FoxSelectJoinKind.Cross

    INTERNAL PROPERTY UnmatchedLeft AS LOGIC GET SELF:PreserveLeft .AND. !SELF:_matched

    INTERNAL METHOD TrackRight(tuples := -1 AS INT) AS SqlMatchedRecords
        IF SELF:PreserveRight
            SELF:MatchedRight := SqlMatchedRecords{tuples}
        ENDIF
        RETURN SELF:MatchedRight

    INTERNAL METHOD BeginLeft(lookup AS ISqlCandidateLookup, records := NULL AS IReadOnlyList<LONG>, ;
        tuples := 0 AS INT) AS SqlCandidates
        SELF:_matched := FALSE
        RETURN SqlCandidates{lookup, records, tuples}

    INTERNAL METHOD Matches(record AS LONG, ;
        targets := NULL AS List<KeyValuePair<STRING,LONG>>, state := NULL AS SqlOuterJoinRuntimeState) AS LOGIC
        IF !SELF:Cross
            IF targets != NULL
                SqlEngine.ApplyOutOfScopeJoinSnapshotTargets(targets, state)
            ENDIF
            IF !SELF:_predicate:Matches(SELF:_bundle:ChildScope, SELF:_bundle:SubqueryResults)
                RETURN FALSE
            ENDIF
        ENDIF
        SELF:Accept(record)
        RETURN TRUE

    // Streaming eligibility excludes correlated ON refresh and out-of-scope snapshots.
    INTERNAL METHOD MatchesStream(record AS LONG) AS LOGIC
        IF SELF:_predicate != NULL .AND. SELF:_predicate:Plan:Evaluate() != SqlTriState.True
            RETURN FALSE
        ENDIF
        SELF:Accept(record)
        RETURN TRUE

    PRIVATE METHOD Accept(record AS LONG) AS VOID
        SELF:_matched := TRUE
        SELF:MatchedRight?:Add(record)
        RETURN
END STRUCTURE

END NAMESPACE
