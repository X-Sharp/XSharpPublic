//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.VFP

// A successful MoveNext leaves every source positioned on one row combination.
INTERNAL INTERFACE ISqlSelectRowSource
    METHOD MoveNext() AS LOGIC
END INTERFACE

INTERNAL ENUM SqlSelectCandidateStrategy
    MEMBER Unfiltered := 0
    MEMBER MembershipCandidates := 1
    MEMBER SingleTableBitmap := 2
    MEMBER MultiTableCandidates := 3
END ENUM

INTERNAL ENUM SqlSelectAccessFallbackReason
    MEMBER NoFallback := 0
    MEMBER OptimizationsDisabled := 1
    MEMBER NoPredicate := 2
    MEMBER CorrelatedPredicate := 3
    MEMBER VolatilePredicate := 4
    MEMBER AlternativePlan := 5
    MEMBER NoSelectiveCandidates := 6
END ENUM

INTERNAL CLASS SqlSelectAccessPlan
    INTERNAL RowSource AS ISqlSelectRowSource
    INTERNAL PredicateBitmap AS RecordBitmap
    INTERNAL CandidateStrategy AS SqlSelectCandidateStrategy
    INTERNAL FallbackReason AS SqlSelectAccessFallbackReason

    INTERNAL CONSTRUCTOR(rowSource AS ISqlSelectRowSource, predicateBitmap AS RecordBitmap, ;
        candidateStrategy AS SqlSelectCandidateStrategy, ;
        fallbackReason AS SqlSelectAccessFallbackReason)
        SELF:RowSource := rowSource
        SELF:PredicateBitmap := predicateBitmap
        SELF:CandidateStrategy := candidateStrategy
        SELF:FallbackReason := fallbackReason
        RETURN
END CLASS

INTERNAL CLASS SqlSelectScanRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tables AS ARRAY
    PRIVATE _candidates AS Dictionary<STRING,List<LONG>>
    PRIVATE _membership AS LOGIC
    PRIVATE _bitmap AS LOGIC
    PRIVATE _positions AS ARRAY
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(tables AS ARRAY, candidates AS Dictionary<STRING,List<LONG>>, ;
        membership AS LOGIC, bitmap AS LOGIC)
        SELF:_tables := tables
        SELF:_candidates := candidates
        SELF:_membership := membership
        SELF:_bitmap := bitmap
        SELF:_positions := ArrayNew(ALen(tables))
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_finished
            RETURN FALSE
        ENDIF
        IF !SELF:_started
            SELF:_started := TRUE
            FOR LOCAL i := 1 AS DWORD TO ALen(SELF:_tables)
                SELF:_positions[i] := 1
                LOCAL candidates AS List<LONG>
                IF SELF:_candidates != NULL .AND. ;
                   SELF:_candidates:TryGetValue((STRING)SELF:_tables[i], OUT candidates)
                    IF candidates:Count > 0
                        DbGoto(candidates[0], SELF:_tables[i])
                    ELSEIF SELF:_membership
                        (SELF:_tables[i])->DbGoTop()
                    ENDIF
                ELSE
                    (SELF:_tables[i])->DbGoTop()
                ENDIF
            NEXT
            LOCAL available := TRUE AS LOGIC
            FOR LOCAL i := 1 AS DWORD TO ALen(SELF:_tables)
                LOCAL candidates AS List<LONG>
                IF SELF:_candidates != NULL .AND. ;
                   SELF:_candidates:TryGetValue((STRING)SELF:_tables[i], OUT candidates)
                    IF candidates:Count == 0
                        available := FALSE
                        EXIT
                    ENDIF
                ELSEIF (SELF:_tables[i])->Eof()
                    available := FALSE
                    EXIT
                ENDIF
            NEXT
            IF SELF:_bitmap .AND. ALen(SELF:_tables) == 1
                (SELF:_tables[1])->DbGoTop()
            ENDIF
            SELF:_finished := !available
            RETURN available
        ENDIF

        IF SELF:_bitmap .AND. ALen(SELF:_tables) == 1
            (SELF:_tables[1])->DbSkip(1)
            IF (SELF:_tables[1])->Eof()
                (SELF:_tables[1])->DbGoTop()
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
            RETURN TRUE
        ENDIF

        LOCAL position := ALen(SELF:_tables) AS DWORD
        DO WHILE position >= 1
            LOCAL candidates AS List<LONG>
            IF SELF:_candidates != NULL .AND. ;
               SELF:_candidates:TryGetValue((STRING)SELF:_tables[position], OUT candidates)
                SELF:_positions[position]++
                IF SELF:_positions[position] <= candidates:Count
                    DbGoto(candidates[(INT)SELF:_positions[position]-1], SELF:_tables[position])
                ELSE
                    (SELF:_tables[position])->DbGoBottom()
                    (SELF:_tables[position])->DbSkip(1)
                ENDIF
            ELSE
                (SELF:_tables[position])->DbSkip(1)
                SELF:_positions[position]++
            ENDIF
            IF !(SELF:_tables[position])->Eof()
                RETURN TRUE
            ENDIF
            SELF:_positions[position] := 1
            IF SELF:_candidates != NULL .AND. ;
               SELF:_candidates:TryGetValue((STRING)SELF:_tables[position], OUT candidates)
                IF SELF:_membership .AND. ALen(SELF:_tables) == 1
                    (SELF:_tables[position])->DbGoTop()
                ELSE
                    DbGoto(candidates[0], SELF:_tables[position])
                ENDIF
            ELSE
                (SELF:_tables[position])->DbGoTop()
            ENDIF
            position--
        ENDDO
        SELF:_finished := TRUE
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlHashJoinCursor
    PRIVATE _outerTable AS STRING
    PRIVATE _outerKeyCodeBlocks AS IList<CODEBLOCK>
    PRIVATE _keyBuckets AS Dictionary<USUAL[],List<LONG>>
    PRIVATE _currentBucket AS List<LONG>
    PRIVATE _bucketIndex AS INT
    PRIVATE _currentOuterRecNo AS LONG
    PRIVATE _started AS LOGIC

    INTERNAL CONSTRUCTOR(outerTable AS STRING, outerKeyCodeBlocks AS IList<CODEBLOCK>, ;
        keyBuckets AS Dictionary<USUAL[],List<LONG>>)
        SELF:_outerTable := outerTable
        SELF:_outerKeyCodeBlocks := outerKeyCodeBlocks
        SELF:_keyBuckets := keyBuckets
        SELF:_currentBucket := NULL
        SELF:_bucketIndex := 0
        SELF:_currentOuterRecNo := 0
        SELF:_started := FALSE
        RETURN

    INTERNAL METHOD MoveNext(outerRecNo OUT LONG, innerRecNo OUT LONG) AS LOGIC
        outerRecNo := 0
        innerRecNo := 0
        DO WHILE TRUE
            IF SELF:_currentBucket != NULL .AND. SELF:_bucketIndex < SELF:_currentBucket:Count
                outerRecNo := SELF:_currentOuterRecNo
                innerRecNo := SELF:_currentBucket[SELF:_bucketIndex]
                SELF:_bucketIndex++
                RETURN TRUE
            ENDIF

            IF SELF:_started
                (SELF:_outerTable)->DbSkip(1)
            ELSE
                (SELF:_outerTable)->DbGoTop()
                SELF:_started := TRUE
            ENDIF
            IF (SELF:_outerTable)->Eof()
                RETURN FALSE
            ENDIF

            SELF:_currentOuterRecNo := (LONG)(SELF:_outerTable)->RecNo()
            VAR keyValue := USUAL[]{SELF:_outerKeyCodeBlocks:Count}
            SELF:_currentBucket := NULL
            SELF:_bucketIndex := 0
            LOCAL hasNullKey := FALSE AS LOGIC
            FOR LOCAL keyIndex := 1 AS INT TO SELF:_outerKeyCodeBlocks:Count
                keyValue[keyIndex] := (USUAL)SELF:_outerKeyCodeBlocks[keyIndex-1]:Eval()
                IF keyValue[keyIndex]:IsNull
                    hasNullKey := TRUE
                    EXIT
                ENDIF
            NEXT
            IF !hasNullKey
                SELF:_keyBuckets:TryGetValue(keyValue, OUT SELF:_currentBucket)
            ENDIF
        ENDDO
END CLASS

INTERNAL CLASS SqlSelectHashRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tables AS ARRAY
    PRIVATE _initialScan AS SqlSelectScanRows
    PRIVATE _cursor AS SqlHashJoinCursor
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(tables AS ARRAY, candidates AS Dictionary<STRING,List<LONG>>, ;
        membership AS LOGIC, cursor AS SqlHashJoinCursor)
        SELF:_tables := tables
        SELF:_initialScan := SqlSelectScanRows{tables, candidates, membership, FALSE}
        SELF:_cursor := cursor
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_finished
            RETURN FALSE
        ENDIF
        LOCAL first := !SELF:_started AS LOGIC
        IF first
            SELF:_started := TRUE
            IF !SELF:_initialScan:MoveNext()
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
        ENDIF
        LOCAL outerRecNo AS LONG
        LOCAL innerRecNo AS LONG
        IF SELF:_cursor:MoveNext(OUT outerRecNo, OUT innerRecNo)
            DbGoto(outerRecNo, SELF:_tables[1])
            DbGoto(innerRecNo, SELF:_tables[2])
            RETURN TRUE
        ENDIF
        IF !first
            (SELF:_tables[1])->DbGoTop()
            (SELF:_tables[2])->DbGoTop()
        ENDIF
        SELF:_finished := TRUE
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlIndexJoinCursor
    PRIVATE _outerTable AS STRING
    PRIVATE _indexLookup AS SqlJoinIndexLookup
    PRIVATE _outerCandidates AS IList<LONG>
    PRIVATE _outerCandidateIndex AS INT
    PRIVATE _currentMatches AS IList<LONG>
    PRIVATE _matchIndex AS INT
    PRIVATE _currentOuterRecNo AS LONG
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(outerTable AS STRING, outerCandidates AS IList<LONG>, ;
        indexLookup AS SqlJoinIndexLookup)
        SELF:_outerTable := outerTable
        SELF:_indexLookup := indexLookup
        SELF:_outerCandidates := outerCandidates
        SELF:_outerCandidateIndex := 0
        SELF:_currentMatches := NULL
        SELF:_matchIndex := 0
        SELF:_currentOuterRecNo := 0
        SELF:_started := FALSE
        SELF:_finished := FALSE
        RETURN

    INTERNAL METHOD MoveNext(outerRecNo OUT LONG, innerRecNo OUT LONG) AS LOGIC
        outerRecNo := 0
        innerRecNo := 0
        IF SELF:_finished .OR. !SELF:_indexLookup:HasInnerRecords
            SELF:_finished := TRUE
            RETURN FALSE
        ENDIF
        DO WHILE TRUE
            IF SELF:_currentMatches != NULL .AND. SELF:_matchIndex < SELF:_currentMatches:Count
                outerRecNo := SELF:_currentOuterRecNo
                innerRecNo := SELF:_currentMatches[SELF:_matchIndex]
                SELF:_matchIndex++
                RETURN TRUE
            ENDIF

            IF SELF:_outerCandidates != NULL
                IF SELF:_outerCandidateIndex >= SELF:_outerCandidates:Count
                    SELF:_finished := TRUE
                    RETURN FALSE
                ENDIF
                SELF:_currentOuterRecNo := SELF:_outerCandidates[SELF:_outerCandidateIndex]
                SELF:_outerCandidateIndex++
                DbGoto(SELF:_currentOuterRecNo, SELF:_outerTable)
            ELSE
                IF SELF:_started
                    (SELF:_outerTable)->DbSkip(1)
                ELSE
                    (SELF:_outerTable)->DbGoTop()
                    SELF:_started := TRUE
                ENDIF
                IF (SELF:_outerTable)->Eof()
                    SELF:_finished := TRUE
                    RETURN FALSE
                ENDIF
                SELF:_currentOuterRecNo := (LONG)(SELF:_outerTable)->RecNo()
            ENDIF

            SELF:_currentMatches := SELF:_indexLookup:FindMatches()
            SELF:_matchIndex := 0
        ENDDO
END CLASS

INTERNAL CLASS SqlSelectIndexRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tables AS ARRAY
    PRIVATE _initialScan AS SqlSelectScanRows
    PRIVATE _cursor AS SqlIndexJoinCursor
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(tables AS ARRAY, candidates AS Dictionary<STRING,List<LONG>>, ;
        indexLookup AS SqlJoinIndexLookup)
        SELF:_tables := tables
        SELF:_initialScan := SqlSelectScanRows{tables, candidates, FALSE, FALSE}
        LOCAL outerCandidates := NULL AS List<LONG>
        IF candidates != NULL
            candidates:TryGetValue((STRING)tables[1], OUT outerCandidates)
        ENDIF
        SELF:_cursor := SqlIndexJoinCursor{(STRING)tables[1], outerCandidates, indexLookup}
        SELF:_started := FALSE
        SELF:_finished := FALSE
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_finished
            RETURN FALSE
        ENDIF
        LOCAL first := !SELF:_started AS LOGIC
        SELF:_started := TRUE
        IF first .AND. !SELF:_initialScan:MoveNext()
            SELF:_finished := TRUE
            RETURN FALSE
        ENDIF
        LOCAL outerRecNo AS LONG
        LOCAL innerRecNo AS LONG
        IF SELF:_cursor:MoveNext(OUT outerRecNo, OUT innerRecNo)
            DbGoto(outerRecNo, SELF:_tables[1])
            DbGoto(innerRecNo, SELF:_tables[2])
            RETURN TRUE
        ENDIF
        IF !first
            (SELF:_tables[1])->DbGoTop()
            (SELF:_tables[2])->DbGoTop()
        ENDIF
        SELF:_finished := TRUE
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlSelectOuterRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tables AS ARRAY
    PRIVATE _rows AS List<LONG[]>
    PRIVATE _index := 0 AS INT

    INTERNAL CONSTRUCTOR(tables AS ARRAY, rows AS List<LONG[]>)
        SELF:_tables := tables
        SELF:_rows := rows
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_index >= SELF:_rows:Count
            RETURN FALSE
        ENDIF
        FOR LOCAL i := 1 AS DWORD TO ALen(SELF:_tables)
            DbGoto(SELF:_rows[SELF:_index][i], SELF:_tables[i])
        NEXT
        SELF:_index++
        RETURN TRUE
END CLASS

INTERNAL CLASS SqlSelectSourceSet
    INTERNAL TableNames AS ARRAY
    PRIVATE _originalAreas AS ARRAY

    INTERNAL CONSTRUCTOR(tableNames AS ARRAY, originalAreas AS ARRAY)
        SELF:TableNames := tableNames
        SELF:_originalAreas := originalAreas
        RETURN

    // This method is deliberately called only after successful execution.
    // SELECT currently keeps newly opened sources open when execution fails.
    INTERNAL METHOD CloseNewlyOpenedSources() AS VOID
        FOR LOCAL i := 1 AS DWORD TO ALen(SELF:TableNames)
            IF !SELF:_originalAreas[i]
                (SELF:TableNames[i])->DbCloseArea()
            ENDIF
        NEXT
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD PrepareSelectAccessPlan(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        hasCorrelatedWhere AS LOGIC, hasCorrelatedInPlan AS LOGIC, joinPlan AS SqlSelectJoinPlan, ;
        hasLeftOuterJoin AS LOGIC, subqueryResults := NULL AS SqlSubqueryResultStore) AS SqlSelectAccessPlan
        LOCAL hasWhereClause := selectCtx:WhereClause != NULL AS LOGIC
        LOCAL optimizationsEnabled := SqlOptimizationsEnabled() AS LOGIC
        LOCAL predicateBitmap AS RecordBitmap
        LOCAL candidateRows AS Dictionary<STRING,List<LONG>>
        LOCAL usesMembershipCandidates := FALSE AS LOGIC
        LOCAL candidateStrategy := SqlSelectCandidateStrategy.Unfiltered AS SqlSelectCandidateStrategy
        predicateBitmap := NULL
        candidateRows := NULL

        // Prefer a pre-materialized membership set when it can safely reduce
        // the outer scan. The full predicate remains authoritative in execution.
        IF optimizationsEnabled .AND. hasWhereClause .AND. !hasCorrelatedInPlan .AND. ;
           !HasUnsafeCorrelatedCandidate(selectCtx:WhereClause, selectCtx:TableAliases) .AND. ;
           IsSafeMembershipRemainder(selectCtx:WhereClause, selectCtx:TableAliases, ContainsScalarSubquery(selectCtx:WhereClause), subqueryResults) .AND. ;
           tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0
            VAR membershipCandidate := FindMembershipCandidate(selectCtx:WhereClause, selectCtx:TableAliases, (STRING)tableNames[1], subqueryResults)
            IF membershipCandidate != NULL
                VAR membershipRows := BuildMembershipCandidates(membershipCandidate, selectCtx:TableAliases, (STRING)tableNames[1], subqueryResults)
                IF membershipRows != NULL
                    candidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
                    candidateRows[(STRING)tableNames[1]] := membershipRows
                    usesMembershipCandidates := TRUE
                    candidateStrategy := SqlSelectCandidateStrategy.MembershipCandidates
                ENDIF
            ENDIF
        ENDIF

        LOCAL multiTableCandidateShape := optimizationsEnabled .AND. hasWhereClause .AND. ;
            !hasCorrelatedWhere .AND. tableNames:Count > 1 .AND. ;
            joinPlan:HashCursor == NULL .AND. joinPlan:IndexLookup == NULL .AND. ;
            !hasLeftOuterJoin AS LOGIC
        LOCAL hasVolatilePredicate := FALSE AS LOGIC
        IF multiTableCandidateShape
            hasVolatilePredicate := ContainsPotentiallyVolatileExpression(selectCtx:WhereClause)
        ENDIF

        LOCAL singleTableBitmapShape := optimizationsEnabled .AND. hasWhereClause .AND. ;
            !hasCorrelatedWhere .AND. !hasCorrelatedInPlan .AND. candidateRows == NULL .AND. ;
            tableNames:Count == 1 AS LOGIC
        IF singleTableBitmapShape
            // QueryOptimizer returns physical-recno bitmaps. The row source
            // still follows the active RDD order when applying the bitmap.
            LOCAL tableName := (STRING)tableNames[1] AS STRING
            LOCAL workarea := DbSelect() AS DWORD
            (tableName)->DbSelectArea()
            LOCAL recordCount := (LONG)(tableName)->RecCount() AS LONG
            (workarea)->DbSelectArea()

            VAR queryBitmap := QueryOptimizer.OptimizeQuery( ;
                selectCtx:WhereClause, recordCount, selectCtx:TableAliases)
            IF queryBitmap != NULL .AND. !queryBitmap:IsAllMatch()
                predicateBitmap := queryBitmap
                candidateStrategy := SqlSelectCandidateStrategy.SingleTableBitmap
            ENDIF
        ELSEIF multiTableCandidateShape .AND. !hasVolatilePredicate
            // Build conservative per-table candidates for the nested-loop path.
            // Recheck complete WHERE and JOIN ON predicates for each row result.
            LOCAL tableRecordCounts := Dictionary<STRING,LONG>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING,LONG>
            LOCAL workarea := DbSelect() AS DWORD
            FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
                VAR tableName := (STRING)tableNames[tableIdx]
                (tableName)->DbSelectArea()
                tableRecordCounts[tableName] := (LONG)(tableName)->RecCount()
            NEXT
            (workarea)->DbSelectArea()

            VAR multiTablePlan := QueryOptimizer.OptimizeMultiTableQuery( ;
                selectCtx:WhereClause, selectCtx:TableAliases, tableRecordCounts)
            candidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
            FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
                VAR candidateTable := (STRING)tableNames[tableIdx]
                LOCAL candidateBitmap AS RecordBitmap
                IF multiTablePlan:CandidateBitmaps:TryGetValue(candidateTable, OUT candidateBitmap) .AND. ;
                   !candidateBitmap:IsAllMatch()
                    VAR candidateRecNos := List<LONG>{}
                    (tableNames[tableIdx])->DbGoTop()
                    DO WHILE !(tableNames[tableIdx])->Eof()
                        VAR candidateRecNo := (LONG)(tableNames[tableIdx])->RecNo()
                        IF candidateBitmap:GetMatchState(candidateRecNo) == RecordBitmap.RecordMatchState.Match
                            candidateRecNos:Add(candidateRecNo)
                        ENDIF
                        (tableNames[tableIdx])->DbSkip(1)
                    ENDDO
                    candidateRows[candidateTable] := candidateRecNos
                ENDIF
            NEXT
            IF candidateRows:Count > 0
                candidateStrategy := SqlSelectCandidateStrategy.MultiTableCandidates
            ENDIF
        ENDIF

        LOCAL rowSource AS ISqlSelectRowSource
        IF selectCtx:OuterJoinRows != NULL
            rowSource := SqlSelectOuterRows{tableNames, selectCtx:OuterJoinRows}
        ELSEIF joinPlan:HashCursor != NULL
            rowSource := SqlSelectHashRows{tableNames, candidateRows, usesMembershipCandidates, joinPlan:HashCursor}
        ELSEIF joinPlan:IndexLookup != NULL
            rowSource := SqlSelectIndexRows{tableNames, candidateRows, joinPlan:IndexLookup}
        ELSE
            rowSource := SqlSelectScanRows{tableNames, candidateRows, usesMembershipCandidates, predicateBitmap != NULL}
        ENDIF

        LOCAL fallbackReason := SqlSelectAccessFallbackReason.NoFallback AS SqlSelectAccessFallbackReason
        IF candidateStrategy == SqlSelectCandidateStrategy.Unfiltered
            IF !optimizationsEnabled
                fallbackReason := SqlSelectAccessFallbackReason.OptimizationsDisabled
            ELSEIF !hasWhereClause
                fallbackReason := SqlSelectAccessFallbackReason.NoPredicate
            ELSEIF hasCorrelatedInPlan
                fallbackReason := SqlSelectAccessFallbackReason.AlternativePlan
            ELSEIF hasCorrelatedWhere
                fallbackReason := SqlSelectAccessFallbackReason.CorrelatedPredicate
            ELSEIF selectCtx:OuterJoinRows != NULL .OR. joinPlan:HashCursor != NULL .OR. ;
                   joinPlan:IndexLookup != NULL
                fallbackReason := SqlSelectAccessFallbackReason.AlternativePlan
            ELSEIF hasVolatilePredicate
                fallbackReason := SqlSelectAccessFallbackReason.VolatilePredicate
            ELSE
                fallbackReason := SqlSelectAccessFallbackReason.NoSelectiveCandidates
            ENDIF
        ENDIF

        VAR accessPlan := SqlSelectAccessPlan{rowSource, predicateBitmap, candidateStrategy, fallbackReason}
        SqlOptimizationDiagnostics.RecordSelectAccessPlan(accessPlan)
        RETURN accessPlan

    PRIVATE STATIC METHOD PrepareSelectSources(tableList AS IList<STRING>) AS SqlSelectSourceSet
        LOCAL tableNames AS ARRAY
        LOCAL originalAreas AS ARRAY
        tableNames := {}
        originalAreas := {}

        FOREACH VAR tableName IN tableList
            // Selecting an already open source is observable. Keep the same
            // source order and selection side effects as the original loop.
            LOCAL wasAlreadyOpen := Used(tableName) AS LOGIC
            IF wasAlreadyOpen
                DbSelectArea(tableName)
            ENDIF
            AAdd(originalAreas, wasAlreadyOpen)

            IF !wasAlreadyOpen .AND. !OpenArea(tableName)
                THROW Error{"Could not open table: " + tableName}
            ENDIF

            AAdd(tableNames, tableName)
        NEXT

        RETURN SqlSelectSourceSet{tableNames, originalAreas}
END CLASS

END NAMESPACE
