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
    MEMBER NegatedBitmap := 4
    MEMBER IndexedOr := 5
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
    INTERNAL PredicateBitmapIsExact AS LOGIC
    INTERNAL CandidateStrategy AS SqlSelectCandidateStrategy
    INTERNAL FallbackReason AS SqlSelectAccessFallbackReason

    INTERNAL CONSTRUCTOR(rowSource AS ISqlSelectRowSource, predicateBitmap AS RecordBitmap, ;
        candidateStrategy AS SqlSelectCandidateStrategy, ;
        fallbackReason AS SqlSelectAccessFallbackReason, predicateBitmapIsExact AS LOGIC)
        SELF:RowSource := rowSource
        SELF:PredicateBitmap := predicateBitmap
        SELF:PredicateBitmapIsExact := predicateBitmapIsExact
        SELF:CandidateStrategy := candidateStrategy
        SELF:FallbackReason := fallbackReason
        RETURN
END CLASS

INTERNAL CLASS SqlFieldEquality
    INTERNAL FieldName AS STRING
    INTERNAL FieldPosition AS INT
    INTERNAL FieldType AS STRING
    INTERNAL Value AS USUAL
    INTERNAL FieldOnRight AS LOGIC
    INTERNAL NullableField AS LOGIC

    INTERNAL CONSTRUCTOR(fieldName AS STRING, fieldPosition AS INT, fieldType AS STRING, ;
        literalValue AS OBJECT, fieldOnRight AS LOGIC, nullableField AS LOGIC)
        SELF:FieldName := fieldName
        SELF:FieldPosition := fieldPosition
        SELF:FieldType := fieldType
        SELF:Value := (USUAL)literalValue
        SELF:FieldOnRight := fieldOnRight
        SELF:NullableField := nullableField

    INTERNAL METHOD Matches(area AS Workarea) AS LOGIC
        VAR fieldValue := (USUAL)area:GetValue(SELF:FieldPosition)
        IF SELF:FieldOnRight
            RETURN SqlExpressionPlan.CompareValues(SELF:Value, fieldValue, XTokenType.EQ) == SqlTriState.True
        ENDIF
        RETURN SqlExpressionPlan.CompareValues(fieldValue, SELF:Value, XTokenType.EQ) == SqlTriState.True
END CLASS

INTERNAL CLASS SqlSelectOrRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _source AS ISqlSelectRowSource
    PRIVATE _tableName AS STRING
    PRIVATE _trueRows AS RecordBitmap
    PRIVATE _residual AS SqlExpressionPlan

    INTERNAL CONSTRUCTOR(source AS ISqlSelectRowSource, tableName AS STRING, trueRows AS RecordBitmap, residual AS SqlExpressionPlan)
        SELF:_source := source
        SELF:_tableName := tableName
        SELF:_trueRows := trueRows
        SELF:_residual := residual

    PUBLIC METHOD MoveNext() AS LOGIC
        DO WHILE SELF:_source:MoveNext()
            IF SELF:_trueRows:GetMatchState((LONG)(SELF:_tableName)->RecNo()) == RecordBitmap.RecordMatchState.Match
                RETURN TRUE
            ENDIF
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexedOrResidualEvaluations)
            IF SELF:_residual:Evaluate() == SqlTriState.True
                RETURN TRUE
            ENDIF
        ENDDO
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlSelectScanRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tableNames AS STRING[]
    PRIVATE _tableCandidates AS List<LONG>[]
    PRIVATE _positions AS INT[]
    PRIVATE _membership AS LOGIC
    PRIVATE _predicateBitmap AS RecordBitmap
    PRIVATE _useDirectBitmapSkip AS LOGIC
    PRIVATE _nextBitmapRecNo AS LONG
    PRIVATE _respectDeleted AS LOGIC
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(tables AS ARRAY, candidates AS Dictionary<STRING,List<LONG>>, ;
        membership AS LOGIC, predicateBitmap AS RecordBitmap)
        LOCAL tableCount := (INT)ALen(tables) AS INT
        SELF:_tableNames := STRING[]{tableCount}
        SELF:_tableCandidates := List<LONG>[]{tableCount}
        SELF:_positions := INT[]{tableCount}
        FOR LOCAL i := 1 AS INT TO tableCount
            VAR tableName := (STRING)tables[i]
            SELF:_tableNames[i] := tableName
            LOCAL tableCandidateList := NULL AS List<LONG>
            IF candidates != NULL
                candidates:TryGetValue(tableName, OUT tableCandidateList)
            ENDIF
            SELF:_tableCandidates[i] := tableCandidateList
        NEXT
        SELF:_membership := membership
        SELF:_predicateBitmap := predicateBitmap
        SELF:_nextBitmapRecNo := 1
        SELF:_respectDeleted := SetDeleted()
        RETURN

    PRIVATE METHOD AdvanceDirectBitmap(tableName AS STRING) AS LOGIC
        DO WHILE TRUE
            LOCAL recNo := SELF:_predicateBitmap:NextMatch(SELF:_nextBitmapRecNo) AS LONG
            IF recNo <= 0
                (tableName)->DbGoTop()
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
            SELF:_nextBitmapRecNo := recNo + 1
            DbGoto(recNo, tableName)
            IF (tableName)->Eof()
                LOOP
            ENDIF
            IF SELF:_respectDeleted .AND. (tableName)->Deleted()
                LOOP
            ENDIF
            RETURN TRUE
        ENDDO

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_finished
            RETURN FALSE
        ENDIF
        LOCAL tableCount := SELF:_tableNames:Length AS INT
        IF !SELF:_started
            SELF:_started := TRUE
            IF SELF:_predicateBitmap != NULL .AND. tableCount == 1
                VAR firstTable := SELF:_tableNames[1]
                // Fast O(1) short-circuit when the index bitmap has zero matches.
                IF SELF:_predicateBitmap:NextMatch(1) == 0
                    (firstTable)->DbGoTop()
                    SELF:_finished := TRUE
                    RETURN FALSE
                ENDIF
                // When the workarea has no active index order and no active filter,
                // jump directly between matching physical RecNos via DbGoto.
                // When an active order or filter is set, preserve its traversal order.
                LOCAL activeOrder := (LONG)(firstTable)->DbOrderInfo(DBOI_NUMBER, "", NIL) AS LONG
                LOCAL filterText := (STRING)(firstTable)->DbInfo(DBI_DBFILTER) AS STRING
                IF activeOrder == 0 .AND. String.IsNullOrWhiteSpace(filterText)
                    SELF:_useDirectBitmapSkip := TRUE
                    SELF:_nextBitmapRecNo := 1
                    RETURN SELF:AdvanceDirectBitmap(firstTable)
                ENDIF
                (firstTable)->DbGoTop()
                IF (firstTable)->Eof()
                    SELF:_finished := TRUE
                    RETURN FALSE
                ENDIF
                RETURN TRUE
            ENDIF

            FOR LOCAL i := 1 AS INT TO tableCount
                SELF:_positions[i] := 1
                VAR candidates := SELF:_tableCandidates[i]
                VAR tableName := SELF:_tableNames[i]
                IF candidates != NULL
                    IF candidates:Count > 0
                        DbGoto(candidates[0], tableName)
                    ELSEIF SELF:_membership
                        (tableName)->DbGoTop()
                    ENDIF
                ELSE
                    (tableName)->DbGoTop()
                ENDIF
            NEXT
            LOCAL available := TRUE AS LOGIC
            FOR LOCAL i := 1 AS INT TO tableCount
                VAR candidates := SELF:_tableCandidates[i]
                IF candidates != NULL
                    IF candidates:Count == 0
                        available := FALSE
                        EXIT
                    ENDIF
                ELSEIF (SELF:_tableNames[i])->Eof()
                    available := FALSE
                    EXIT
                ENDIF
            NEXT
            SELF:_finished := !available
            RETURN available
        ENDIF

        IF SELF:_predicateBitmap != NULL .AND. tableCount == 1
            VAR firstTable := SELF:_tableNames[1]
            IF SELF:_useDirectBitmapSkip
                RETURN SELF:AdvanceDirectBitmap(firstTable)
            ENDIF
            (firstTable)->DbSkip(1)
            IF (firstTable)->Eof()
                (firstTable)->DbGoTop()
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
            RETURN TRUE
        ENDIF

        LOCAL position := tableCount AS INT
        DO WHILE position >= 1
            VAR tableName := SELF:_tableNames[position]
            VAR candidates := SELF:_tableCandidates[position]
            IF candidates != NULL
                SELF:_positions[position]++
                IF SELF:_positions[position] <= candidates:Count
                    DbGoto(candidates[SELF:_positions[position] - 1], tableName)
                ELSE
                    (tableName)->DbGoBottom()
                    (tableName)->DbSkip(1)
                ENDIF
            ELSE
                (tableName)->DbSkip(1)
                SELF:_positions[position]++
            ENDIF
            IF !(tableName)->Eof()
                RETURN TRUE
            ENDIF
            SELF:_positions[position] := 1
            IF candidates != NULL
                IF SELF:_membership .AND. tableCount == 1
                    (tableName)->DbGoTop()
                ELSE
                    DbGoto(candidates[0], tableName)
                ENDIF
            ELSE
                (tableName)->DbGoTop()
            ENDIF
            position--
        ENDDO
        SELF:_finished := TRUE
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlMultiTableWhereCandidates
    INTERNAL CandidateBitmaps AS Dictionary<STRING, RecordBitmap>
    INTERNAL HasVolatilePredicate AS LOGIC
    PRIVATE _materializedRows AS Dictionary<STRING, List<LONG>>

    INTERNAL CONSTRUCTOR()
        SELF:CandidateBitmaps := Dictionary<STRING, RecordBitmap>{StringComparer.OrdinalIgnoreCase}
        SELF:_materializedRows := Dictionary<STRING, List<LONG>>{StringComparer.OrdinalIgnoreCase}
        RETURN

    INTERNAL METHOD HasSelectiveBitmap(tableName AS STRING) AS LOGIC
        RETURN SELF:CandidateBitmaps:ContainsKey(tableName)

    INTERNAL METHOD TryGetBitmap(tableName AS STRING, bitmap OUT RecordBitmap) AS LOGIC
        RETURN SELF:CandidateBitmaps:TryGetValue(tableName, OUT bitmap)

    INTERNAL METHOD GetEstimatedRowCount(tableName AS STRING) AS LONG
        LOCAL bitmap AS RecordBitmap
        IF SELF:CandidateBitmaps:TryGetValue(tableName, OUT bitmap)
            RETURN bitmap:CountMatches()
        ENDIF
        VAR areaScope := SqlWorkAreaScope.Capture()
        TRY
            (tableName)->DbSelectArea()
            RETURN (LONG)(tableName)->RecCount()
        FINALLY
            areaScope:Restore()
        END TRY

    INTERNAL METHOD GetOrMaterializeRows(tableName AS STRING) AS List<LONG>
        LOCAL cached AS List<LONG>
        IF SELF:_materializedRows:TryGetValue(tableName, OUT cached)
            RETURN cached
        ENDIF
        LOCAL bitmap AS RecordBitmap
        IF !SELF:CandidateBitmaps:TryGetValue(tableName, OUT bitmap)
            RETURN NULL
        ENDIF
        VAR rows := FoxEmbeddedSQL.MaterializeCandidateRecordList(tableName, bitmap, 0)
        SELF:_materializedRows[tableName] := rows
        RETURN rows

    INTERNAL METHOD MaterializeAllRows(tableNames AS ARRAY) AS Dictionary<STRING, List<LONG>>
        VAR result := Dictionary<STRING, List<LONG>>{StringComparer.OrdinalIgnoreCase}
        FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
            VAR tableName := (STRING)tableNames[tableIdx]
            VAR rows := SELF:GetOrMaterializeRows(tableName)
            IF rows != NULL
                result[tableName] := rows
            ENDIF
        NEXT
        RETURN result
END CLASS

INTERNAL CLASS SqlHashJoinCursor
    PRIVATE _outerTable AS STRING
    PRIVATE _outerKeyPlans AS IList<SqlExpressionPlan>
    PRIVATE _keyBuckets AS Dictionary<USUAL[],List<LONG>>
    PRIVATE _outerCandidates AS IList<LONG>
    PRIVATE _outerCandidateIndex AS INT
    PRIVATE _probeKey AS USUAL[]
    PRIVATE _currentBucket AS List<LONG>
    PRIVATE _bucketIndex AS INT
    PRIVATE _currentOuterRecNo AS LONG
    PRIVATE _started AS LOGIC

    INTERNAL CONSTRUCTOR(outerTable AS STRING, outerKeyPlans AS IList<SqlExpressionPlan>, ;
        keyBuckets AS Dictionary<USUAL[],List<LONG>>, outerCandidates := NULL AS IList<LONG>)
        SELF:_outerTable := outerTable
        SELF:_outerKeyPlans := outerKeyPlans
        SELF:_keyBuckets := keyBuckets
        SELF:_outerCandidates := outerCandidates
        SELF:_outerCandidateIndex := 0
        SELF:_probeKey := USUAL[]{outerKeyPlans:Count}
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

            IF SELF:_outerCandidates != NULL
                IF SELF:_outerCandidateIndex >= SELF:_outerCandidates:Count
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
                    RETURN FALSE
                ENDIF
                SELF:_currentOuterRecNo := (LONG)(SELF:_outerTable)->RecNo()
            ENDIF

            SELF:_currentBucket := NULL
            SELF:_bucketIndex := 0
            LOCAL hasNullKey := FALSE AS LOGIC
            FOR LOCAL keyIndex := 1 AS INT TO SELF:_outerKeyPlans:Count
                VAR keyPart := SELF:_outerKeyPlans[keyIndex - 1]:Value()
                SELF:_probeKey[keyIndex] := keyPart
                IF keyPart:IsNull
                    hasNullKey := TRUE
                    EXIT
                ENDIF
            NEXT
            IF !hasNullKey
                SELF:_keyBuckets:TryGetValue(SELF:_probeKey, OUT SELF:_currentBucket)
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
        SELF:_initialScan := SqlSelectScanRows{tables, candidates, membership, NULL}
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
            LOCAL currentOuter := (LONG)(SELF:_tables[1])->RecNo() AS LONG
            IF currentOuter != outerRecNo
                DbGoto(outerRecNo, SELF:_tables[1])
            ENDIF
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
        SELF:_initialScan := SqlSelectScanRows{tables, candidates, FALSE, NULL}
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
            LOCAL currentOuter := (LONG)(SELF:_tables[1])->RecNo() AS LONG
            IF currentOuter != outerRecNo
                DbGoto(outerRecNo, SELF:_tables[1])
            ENDIF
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
    PRIVATE _tables AS STRING[]
    PRIVATE _rows AS List<LONG[]>
    PRIVATE _outerJoinState AS SqlOuterJoinRuntimeState
    PRIVATE _index := 0 AS INT

    INTERNAL CONSTRUCTOR(tables AS ARRAY, outerJoinState AS SqlOuterJoinRuntimeState)
        LOCAL tableCount := (INT)ALen(tables) AS INT
        SELF:_tables := STRING[]{tableCount}
        FOR LOCAL i := 1 AS INT TO tableCount
            SELF:_tables[i] := (STRING)tables[i]
        NEXT
        SELF:_rows := outerJoinState:OuterJoinRows
        SELF:_outerJoinState := outerJoinState
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_index >= SELF:_rows:Count
            RETURN FALSE
        ENDIF
        FoxEmbeddedSQL.PositionJoinSources(SELF:_tables, SELF:_rows[SELF:_index], SELF:_outerJoinState)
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
        wherePlan AS SqlSelectWherePlan, joinPlan AS SqlSelectJoinPlan, ;
        hasLeftOuterJoin AS LOGIC, subqueryResults := NULL AS SqlSubqueryResultStore, ;
        outerJoinState := NULL AS SqlOuterJoinRuntimeState, ;
        multiTableWhereCandidates := NULL AS SqlMultiTableWhereCandidates) AS SqlSelectAccessPlan
        LOCAL hasWhereClause := wherePlan:HasWhereClause AS LOGIC
        LOCAL needsPerRowSubqueryRefresh := wherePlan:NeedsPerRowSubqueryRefresh AS LOGIC
        LOCAL hasDecorrelatedSubquery := wherePlan:HasDecorrelatedSubquery AS LOGIC
        LOCAL safeForOuterBitmapPruning := wherePlan:SafeForOuterBitmapPruning AS LOGIC
        LOCAL optimizationsEnabled := SqlOptimizationsEnabled() AS LOGIC
        LOCAL predicateBitmap := NULL AS RecordBitmap
        LOCAL predicateBitmapIsExact := FALSE AS LOGIC
        LOCAL indexedOrSeed := NULL AS RecordBitmap
        LOCAL candidateRows := NULL AS Dictionary<STRING,List<LONG>>
        LOCAL usesMembershipCandidates := FALSE AS LOGIC
        LOCAL candidateStrategy := SqlSelectCandidateStrategy.Unfiltered AS SqlSelectCandidateStrategy
        LOCAL hasVolatilePredicate := FALSE AS LOGIC
        LOCAL hasOuterJoinRows := outerJoinState != NULL .AND. outerJoinState:OuterJoinRows != NULL AS LOGIC

        IF TryBuildMembershipCandidatePlan(selectCtx, tableNames, optimizationsEnabled, hasWhereClause, ;
            subqueryResults, OUT candidateRows)
            usesMembershipCandidates := TRUE
            candidateStrategy := SqlSelectCandidateStrategy.MembershipCandidates
        ELSEIF optimizationsEnabled .AND. hasWhereClause .AND. !wherePlan:HasCorrelatedWhere .AND. ;
               tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
               TryBuildNegatedBitmap(selectCtx, (STRING)tableNames[1], OUT predicateBitmap, OUT predicateBitmapIsExact)
            candidateStrategy := SqlSelectCandidateStrategy.NegatedBitmap
        ELSE
            IF optimizationsEnabled .AND. tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
               wherePlan:ThreeValueWhere != NULL .AND. wherePlan:ThreeValueWhere:Kind == SqlExpressionPlanKind.OrOp
                indexedOrSeed := TryBuildIndexedOrSeed(selectCtx, (STRING)tableNames[1])
            ENDIF
            IF indexedOrSeed != NULL
                candidateStrategy := SqlSelectCandidateStrategy.IndexedOr
            ELSE
                candidateStrategy := TryBuildBitmapOrMultiTablePlan(selectCtx, tableNames, optimizationsEnabled, ;
                    hasWhereClause, needsPerRowSubqueryRefresh, safeForOuterBitmapPruning, joinPlan, hasLeftOuterJoin, ;
                    multiTableWhereCandidates, OUT predicateBitmap, OUT candidateRows, OUT hasVolatilePredicate)
            ENDIF
        ENDIF

        IF !hasOuterJoinRows .AND. (joinPlan:HashCursor != NULL .OR. joinPlan:IndexLookup != NULL) .AND. ;
           multiTableWhereCandidates != NULL .AND. tableNames:Count >= 1
            LOCAL outerTable := (STRING)tableNames[1] AS STRING
            VAR outerCandidates := multiTableWhereCandidates:GetOrMaterializeRows(outerTable)
            IF outerCandidates != NULL
                candidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
                candidateRows[outerTable] := outerCandidates
            ENDIF
        ENDIF

        LOCAL rowSource AS ISqlSelectRowSource
        IF hasOuterJoinRows
            rowSource := SqlSelectOuterRows{tableNames, outerJoinState}
        ELSEIF joinPlan:HashCursor != NULL
            rowSource := SqlSelectHashRows{tableNames, candidateRows, usesMembershipCandidates, joinPlan:HashCursor}
        ELSEIF joinPlan:IndexLookup != NULL
            rowSource := SqlSelectIndexRows{tableNames, candidateRows, joinPlan:IndexLookup}
        ELSE
            rowSource := SqlSelectScanRows{tableNames, candidateRows, usesMembershipCandidates, predicateBitmap}
        ENDIF

        IF indexedOrSeed != NULL
            rowSource := SqlSelectOrRows{rowSource, (STRING)tableNames[1], indexedOrSeed, wherePlan:ThreeValueWhere:Right}
        ENDIF

        LOCAL fallbackReason := DetermineAccessFallbackReason(candidateStrategy, optimizationsEnabled, ;
            hasWhereClause, hasDecorrelatedSubquery, needsPerRowSubqueryRefresh, hasOuterJoinRows, ;
            joinPlan, hasVolatilePredicate) AS SqlSelectAccessFallbackReason

        VAR accessPlan := SqlSelectAccessPlan{rowSource, predicateBitmap, candidateStrategy, fallbackReason, ;
            predicateBitmapIsExact}
        SqlOptimizationDiagnostics.RecordSelectAccessPlan(accessPlan)
        RETURN accessPlan

    PRIVATE STATIC METHOD TryBuildMembershipCandidatePlan(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        optimizationsEnabled AS LOGIC, hasWhereClause AS LOGIC, ;
        subqueryResults AS SqlSubqueryResultStore, candidateRows OUT Dictionary<STRING,List<LONG>>) AS LOGIC
        candidateRows := NULL
        IF !optimizationsEnabled .OR. !hasWhereClause .OR. ;
           tableNames:Count != 1 .OR. selectCtx:Joins:Count != 0
            RETURN FALSE
        ENDIF
        IF HasUnsafeCorrelatedCandidate(selectCtx:WhereClause, selectCtx:TableAliases) .OR. ;
           !IsSafeMembershipRemainder(selectCtx:WhereClause, selectCtx:TableAliases, ;
               ContainsScalarSubquery(selectCtx:WhereClause), subqueryResults)
            RETURN FALSE
        ENDIF
        LOCAL tableName := (STRING)tableNames[1] AS STRING
        VAR membershipCandidate := FindMembershipCandidate(selectCtx:WhereClause, selectCtx:TableAliases, ;
            tableName, subqueryResults)
        IF membershipCandidate == NULL
            RETURN FALSE
        ENDIF
        VAR membershipRows := BuildMembershipCandidates(membershipCandidate, selectCtx:TableAliases, ;
            tableName, subqueryResults)
        IF membershipRows == NULL
            RETURN FALSE
        ENDIF
        candidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
        candidateRows[tableName] := membershipRows
        RETURN TRUE

    PRIVATE STATIC METHOD TryBuildIndexedOrSeed(selectCtx AS FoxSelectContext, tableName AS STRING) AS RecordBitmap
        LOCAL expression := UnwrapSqlParentheses(selectCtx:WhereClause) AS SqlExpressionContext
        IF !(expression IS SqlLogicExpressionContext VAR disjunction) .OR. disjunction:Op:Type != XTokenType.OR .OR. ;
           !(UnwrapSqlParentheses(disjunction:Left) IS SqlCompareExpressionContext) .OR. ;
           ContainsPotentiallyVolatileExpression(disjunction:Right)
            RETURN NULL
        ENDIF
        // Expressions executed between rows must not invalidate future bitmap entries.
        IF ContainsPotentiallyVolatileExpression(selectCtx:HavingClause)
            RETURN NULL
        ENDIF
        FOREACH VAR projection IN selectCtx:SelectList
            IF ContainsPotentiallyVolatileExpression(projection)
                RETURN NULL
            ENDIF
        NEXT
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            IF ContainsPotentiallyVolatileExpression(orderItem:Expression)
                RETURN NULL
            ENDIF
        NEXT
        FOREACH VAR groupItem IN selectCtx:GroupByItems
            IF ContainsPotentiallyVolatileExpression(groupItem)
                RETURN NULL
            ENDIF
        NEXT

        VAR scope := SqlWorkAreaScope.Capture()
        DbSelectArea(tableName)
        TRY
            IF !String.Equals(RddName(), "DBFVFP", StringComparison.OrdinalIgnoreCase) .OR. ;
               ((LOGIC)DbInfo(DBI_SHARED) .AND. !(LOGIC)DbInfo(DBI_ISTEMPORARY)) .OR. ;
               (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != 0 .OR. ;
               !(DbInfo(DBI_RDD_OBJECT) IS Workarea VAR area) .OR. area:BoF .OR. ;
               (area:FilterInfo != NULL .AND. area:FilterInfo:Active)
                RETURN NULL
            ENDIF
            VAR equalities := List<SqlFieldEquality>{}
            IF !CollectFieldEqualities(disjunction:Left, selectCtx:TableAliases, tableName, equalities)
                RETURN NULL
            ENDIF
            VAR matches := TryBuildFieldEqualityBitmap(tableName, area, equalities[0])
            IF matches != NULL .AND. matches:Length > 0 .AND. (INT64)matches:CountMatches() * 4 >= matches:Length
                RETURN matches
            ENDIF
            RETURN NULL
        CATCH AS Exception
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD TryBuildNegatedBitmap(selectCtx AS FoxSelectContext, tableName AS STRING, ;
        bitmap OUT RecordBitmap, isExact OUT LOGIC) AS LOGIC
        bitmap := NULL
        isExact := FALSE
        IF selectCtx:TopExpression != NULL .OR. !String.IsNullOrEmpty(selectCtx:TopCount)
            RETURN FALSE
        ENDIF
        LOCAL expression := UnwrapSqlParentheses(selectCtx:WhereClause) AS SqlExpressionContext
        IF !(expression IS SqlPrefixExpressionContext VAR negation) .OR. negation:Op:Type != XTokenType.NOT
            RETURN FALSE
        ENDIF

        VAR areaScope := SqlWorkAreaScope.Capture()
        DbSelectArea(tableName)
        TRY
            IF !String.Equals(RddName(), "DBFVFP", StringComparison.OrdinalIgnoreCase) .OR. ;
               ((LOGIC)DbInfo(DBI_SHARED) .AND. !(LOGIC)DbInfo(DBI_ISTEMPORARY)) .OR. ;
               (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != 0 .OR. ;
               !(DbInfo(DBI_RDD_OBJECT) IS Workarea VAR area) .OR. area:BoF .OR. ;
               (area:FilterInfo != NULL .AND. area:FilterInfo:Active)
                RETURN FALSE
            ENDIF
            VAR equalities := List<SqlFieldEquality>{}
            IF area:RecCount == 0 .OR. ;
               !CollectFieldEqualities(negation:Expr, selectCtx:TableAliases, tableName, equalities)
                RETURN FALSE
            ENDIF

            LOCAL savedRecord := area:RecNo AS DWORD
            TRY
                LOCAL innerBitmap := NULL AS RecordBitmap
                LOCAL hasNullableField := FALSE AS LOGIC
                VAR residual := List<SqlFieldEquality>{}
                FOREACH VAR equality IN equalities
                    hasNullableField := hasNullableField .OR. equality:NullableField
                    VAR matches := TryBuildFieldEqualityBitmap(tableName, area, equality)
                    IF matches == NULL
                        residual:Add(equality)
                    ELSEIF innerBitmap == NULL
                        innerBitmap := matches
                    ELSE
                        innerBitmap:And(matches)
                    ENDIF
                NEXT
                IF innerBitmap == NULL .OR. innerBitmap:IsAllMatch()
                    RETURN FALSE
                ENDIF
                LOCAL recNo := innerBitmap:NextMatch(1) AS LONG
                IF recNo == 0
                    RETURN FALSE
                ENDIF

                IF residual:Count > 0
                    DO WHILE recNo != 0
                        IF !area:GoTo((DWORD)recNo) .OR. area:EoF
                            RETURN FALSE
                        ENDIF
                        FOREACH VAR equality IN residual
                            IF !equality:Matches(area)
                                innerBitmap:SetMatchState(recNo, RecordBitmap.RecordMatchState.NoMatch)
                                EXIT
                            ENDIF
                        NEXT
                        recNo := innerBitmap:NextMatch(recNo + 1)
                    ENDDO
                    IF innerBitmap:NextMatch(1) == 0
                        RETURN FALSE
                    ENDIF
                ENDIF

                innerBitmap:Not()
                bitmap := innerBitmap
                // With nullable operands the complement also includes UNKNOWN rows.
                isExact := !hasNullableField
                RETURN TRUE
            FINALLY
                area:GoTo(savedRecord)
            END TRY
        FINALLY
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD CollectFieldEqualities(expression AS SqlExpressionContext, ;
        tableAliases AS Dictionary<STRING, STRING>, tableName AS STRING, equalities AS List<SqlFieldEquality>) AS LOGIC
        expression := UnwrapSqlParentheses(expression)
        IF expression IS SqlLogicExpressionContext VAR conjunction .AND. conjunction:Op:Type == XTokenType.AND
            RETURN CollectFieldEqualities(conjunction:Left, tableAliases, tableName, equalities) .AND. ;
                   CollectFieldEqualities(conjunction:Right, tableAliases, tableName, equalities)
        ENDIF
        IF !(expression IS SqlCompareExpressionContext VAR comparison) .OR. comparison:Op:Type != XTokenType.EQ .OR. ;
           !QueryOptimizer.TryExtractSimpleComparison(comparison, tableAliases, OUT VAR info) .OR. ;
           !(info:FieldExpression IS SqlNameExpressionContext) .OR. ;
           !String.Equals(info:TableName, tableName, StringComparison.OrdinalIgnoreCase) .OR. ;
           !TryGetSqlFieldMetadata(tableName, info:FieldName, OUT VAR fieldType, OUT VAR fieldLength)
            RETURN FALSE
        ENDIF

        LOCAL literal := UnwrapSqlParentheses(info:InvariantExpression) AS SqlExpressionContext
        IF literal IS SqlPrefixExpressionContext VAR prefix
            IF !(UnwrapSqlParentheses(prefix:Expr) IS SqlLiteralExpressionContext)
                RETURN FALSE
            ENDIF
        ELSEIF !(literal IS SqlLiteralExpressionContext)
            RETURN FALSE
        ENDIF
        VAR value := QueryOptimizer.TryEvaluateIndexInvariant(literal)
        IF value == NULL
            RETURN FALSE
        ENDIF
        LOCAL fieldPosition := (INT)FieldPos(info:FieldName) AS INT
        LOCAL flags := (LONG)DbFieldInfo(DBS_FLAGS, fieldPosition) AS LONG
        LOCAL nullableField := (flags & (LONG)DBFFieldFlags.Nullable) != 0 AS LOGIC
        SWITCH fieldType
        CASE "I"
            IF fieldLength != 4 .OR. !(value IS LONG)
                RETURN FALSE
            ENDIF
        CASE "N"
            IF RuntimeState.FloatDelta != 0 .OR. (!(value IS LONG) .AND. !(value IS IFloat))
                RETURN FALSE
            ENDIF
            // CDX distinguishes the two IEEE zero encodings.
            IF Convert.ToDouble(value) == 0
                RETURN FALSE
            ENDIF
        CASE "D"
            // FoxPro strict date literals may arrive from the macro compiler
            // as midnight DateTime values.
            IF value IS IDate VAR dateValue
                IF dateValue:IsEmpty
                    RETURN FALSE
                ENDIF
            ELSEIF !(value IS DateTime VAR dateTimeValue) .OR. ;
                   dateTimeValue == DateTime.MinValue .OR. dateTimeValue:TimeOfDay != TimeSpan.Zero
                RETURN FALSE
            ENDIF
        CASE "C"
            // Fixed width MACHINE keys can represent SQL ANSI padded equality.
            IF nullableField .OR. (flags & (LONG)DBFFieldFlags.Binary) != 0 .OR. ;
               !(value IS STRING VAR keyText) .OR. keyText:Length != fieldLength .OR. ;
               !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) .OR. !IsMachineSqlCollation()
                RETURN FALSE
            ENDIF
            FOREACH VAR character IN keyText
                IF character < c' ' .OR. character > c'~'
                    RETURN FALSE
                ENDIF
            NEXT
        OTHERWISE
            RETURN FALSE
        END SWITCH
        equalities:Add(SqlFieldEquality{info:FieldName, fieldPosition, fieldType, value, info:FieldOnRight, nullableField})
        RETURN TRUE

    // Select a complete tag in the current work area, then restore navigation
    // and deletion visibility before the caller uses the bitmap.
    PRIVATE STATIC METHOD TryBuildFieldEqualityBitmap(tableName AS STRING, area AS Workarea, ;
        equality AS SqlFieldEquality) AS RecordBitmap
        VAR orderNumber := SqlIndexHelper.FindSimpleFieldOrder(tableName, equality:FieldName, TRUE)
        IF orderNumber <= 0
            RETURN NULL
        ENDIF
        IF equality:FieldType == "C" .AND. !SqlIndexHelper.IsMachineTagCollation(orderNumber)
            RETURN NULL
        ENDIF
        LOCAL savedRecord := area:RecNo AS DWORD
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        TRY
            SetDeleted(FALSE)
            DbSetOrder(orderNumber)
            LOCAL recordCount := (LONG)area:RecCount AS LONG
            IF !SqlIndexHelper.HasCompleteKeyCoverage(orderNumber, recordCount)
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            LOCAL refine := NULL AS Func<LOGIC>
            IF equality:FieldType != "I"
                refine := { => equality:Matches(area) }
            ENDIF
            RETURN SqlIndexHelper.TryBuildEqualityBitmap((OBJECT)equality:Value, recordCount, refine)
        CATCH AS Exception
            RETURN NULL
        FINALLY
            SetDeleted(savedDeleted)
            DbSetOrder(0)
            area:GoTo(savedRecord)
        END TRY

    PRIVATE STATIC METHOD UnwrapSqlParentheses(expression AS SqlExpressionContext) AS SqlExpressionContext
        DO WHILE expression IS SqlParenExpressionContext VAR paren
            expression := paren:Expr
        ENDDO
        RETURN expression

    INTERNAL STATIC METHOD MaterializeCandidateRecordList(candidateTable AS STRING, ;
        candidateBitmap AS RecordBitmap, excludedRecNo := 0 AS LONG) AS List<LONG>
        VAR candidateRecNos := List<LONG>{}
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        LOCAL activeOrder := (LONG)(candidateTable)->DbOrderInfo(DBOI_NUMBER, "", NIL) AS LONG
        LOCAL filterText := (STRING)(candidateTable)->DbInfo(DBI_DBFILTER) AS STRING
        IF activeOrder == 0 .AND. String.IsNullOrWhiteSpace(filterText)
            LOCAL nextRec := candidateBitmap:NextMatch(1) AS LONG
            DO WHILE nextRec > 0
                IF nextRec != excludedRecNo
                    DbGoto(nextRec, candidateTable)
                    IF !(candidateTable)->Eof() .AND. (!respectDeleted .OR. !(candidateTable)->Deleted())
                        candidateRecNos:Add(nextRec)
                    ENDIF
                ENDIF
                nextRec := candidateBitmap:NextMatch(nextRec + 1)
            ENDDO
        ELSE
            (candidateTable)->DbGoTop()
            DO WHILE !(candidateTable)->Eof()
                VAR candidateRecNo := (LONG)(candidateTable)->RecNo()
                IF candidateRecNo != excludedRecNo .AND. ;
                   candidateBitmap:GetMatchState(candidateRecNo) == RecordBitmap.RecordMatchState.Match
                    candidateRecNos:Add(candidateRecNo)
                ENDIF
                (candidateTable)->DbSkip(1)
            ENDDO
        ENDIF
        RETURN candidateRecNos

    PRIVATE STATIC METHOD PrepareMultiTableWhereCandidates(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        wherePlan AS SqlSelectWherePlan, hasOuterJoin AS LOGIC, ;
        outerJoinState AS SqlOuterJoinRuntimeState) AS SqlMultiTableWhereCandidates
        IF !SqlOptimizationsEnabled() .OR. tableNames == NULL .OR. tableNames:Count <= 1 .OR. ;
           !wherePlan:HasWhereClause .OR. wherePlan:NeedsPerRowSubqueryRefresh .OR. hasOuterJoin .OR. ;
           (outerJoinState != NULL .AND. outerJoinState:OuterJoinRows != NULL)
            RETURN NULL
        ENDIF

        VAR result := SqlMultiTableWhereCandidates{}
        IF !wherePlan:SafeForOuterBitmapPruning
            result:HasVolatilePredicate := TRUE
            RETURN result
        ENDIF

        VAR tableRecordCounts := Dictionary<STRING,LONG>{StringComparer.OrdinalIgnoreCase}
        VAR areaScope := SqlWorkAreaScope.Capture()
        FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
            VAR tableName := (STRING)tableNames[tableIdx]
            (tableName)->DbSelectArea()
            tableRecordCounts[tableName] := (LONG)(tableName)->RecCount()
        NEXT
        areaScope:Restore()

        VAR multiTablePlan := QueryOptimizer.OptimizeMultiTableQuery( ;
            selectCtx:WhereClause, selectCtx:TableAliases, tableRecordCounts)
        FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
            VAR candidateTable := (STRING)tableNames[tableIdx]
            LOCAL candidateBitmap AS RecordBitmap
            IF multiTablePlan:CandidateBitmaps:TryGetValue(candidateTable, OUT candidateBitmap) .AND. ;
               !candidateBitmap:IsAllMatch()
                result:CandidateBitmaps[candidateTable] := candidateBitmap
            ENDIF
        NEXT
        RETURN result

    PRIVATE STATIC METHOD TryBuildBitmapOrMultiTablePlan(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        optimizationsEnabled AS LOGIC, hasWhereClause AS LOGIC, needsPerRowSubqueryRefresh AS LOGIC, ;
        safeForOuterBitmapPruning AS LOGIC, joinPlan AS SqlSelectJoinPlan, hasLeftOuterJoin AS LOGIC, ;
        multiTableWhereCandidates AS SqlMultiTableWhereCandidates, ;
        predicateBitmap OUT RecordBitmap, candidateRows OUT Dictionary<STRING,List<LONG>>, ;
        hasVolatilePredicate OUT LOGIC) AS SqlSelectCandidateStrategy
        predicateBitmap := NULL
        candidateRows := NULL
        hasVolatilePredicate := FALSE

        IF !optimizationsEnabled .OR. !hasWhereClause .OR. needsPerRowSubqueryRefresh
            RETURN SqlSelectCandidateStrategy.Unfiltered
        ENDIF

        IF tableNames:Count == 1
            IF !safeForOuterBitmapPruning
                hasVolatilePredicate := TRUE
                RETURN SqlSelectCandidateStrategy.Unfiltered
            ENDIF
            LOCAL tableName := (STRING)tableNames[1] AS STRING
            VAR areaScope := SqlWorkAreaScope.Capture()
            (tableName)->DbSelectArea()
            LOCAL recordCount := (LONG)(tableName)->RecCount() AS LONG
            areaScope:Restore()

            // Pass indexOnly=TRUE for single-table queries so unindexed predicates
            // avoid a redundant full-table DbSetFilter scan before row evaluation.
            VAR queryBitmap := QueryOptimizer.OptimizeQuery( ;
                selectCtx:WhereClause, recordCount, selectCtx:TableAliases, TRUE)
            IF queryBitmap != NULL .AND. !queryBitmap:IsAllMatch()
                predicateBitmap := queryBitmap
                RETURN SqlSelectCandidateStrategy.SingleTableBitmap
            ENDIF
            RETURN SqlSelectCandidateStrategy.Unfiltered
        ENDIF

        IF tableNames:Count > 1 .AND. joinPlan:HashCursor == NULL .AND. ;
           joinPlan:IndexLookup == NULL .AND. !hasLeftOuterJoin
            IF multiTableWhereCandidates != NULL
                hasVolatilePredicate := multiTableWhereCandidates:HasVolatilePredicate
                IF hasVolatilePredicate
                    RETURN SqlSelectCandidateStrategy.Unfiltered
                ENDIF
                IF multiTableWhereCandidates:CandidateBitmaps:Count > 0
                    candidateRows := multiTableWhereCandidates:MaterializeAllRows(tableNames)
                    IF candidateRows:Count > 0
                        RETURN SqlSelectCandidateStrategy.MultiTableCandidates
                    ENDIF
                ENDIF
                RETURN SqlSelectCandidateStrategy.Unfiltered
            ENDIF

            hasVolatilePredicate := !safeForOuterBitmapPruning
            IF hasVolatilePredicate
                RETURN SqlSelectCandidateStrategy.Unfiltered
            ENDIF

            VAR tableRecordCounts := Dictionary<STRING,LONG>{StringComparer.OrdinalIgnoreCase}
            VAR areaScope := SqlWorkAreaScope.Capture()
            FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
                VAR tableName := (STRING)tableNames[tableIdx]
                (tableName)->DbSelectArea()
                tableRecordCounts[tableName] := (LONG)(tableName)->RecCount()
            NEXT
            areaScope:Restore()

            VAR multiTablePlan := QueryOptimizer.OptimizeMultiTableQuery( ;
                selectCtx:WhereClause, selectCtx:TableAliases, tableRecordCounts)
            candidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
            FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
                VAR candidateTable := (STRING)tableNames[tableIdx]
                LOCAL candidateBitmap AS RecordBitmap
                IF multiTablePlan:CandidateBitmaps:TryGetValue(candidateTable, OUT candidateBitmap) .AND. ;
                   !candidateBitmap:IsAllMatch()
                    candidateRows[candidateTable] := MaterializeCandidateRecordList(candidateTable, candidateBitmap, 0)
                ENDIF
            NEXT
            IF candidateRows:Count > 0
                RETURN SqlSelectCandidateStrategy.MultiTableCandidates
            ENDIF
        ENDIF

        RETURN SqlSelectCandidateStrategy.Unfiltered

    PRIVATE STATIC METHOD DetermineAccessFallbackReason(candidateStrategy AS SqlSelectCandidateStrategy, ;
        optimizationsEnabled AS LOGIC, hasWhereClause AS LOGIC, hasDecorrelatedSubquery AS LOGIC, ;
        needsPerRowSubqueryRefresh AS LOGIC, hasOuterJoinRows AS LOGIC, joinPlan AS SqlSelectJoinPlan, ;
        hasVolatilePredicate AS LOGIC) AS SqlSelectAccessFallbackReason
        IF candidateStrategy != SqlSelectCandidateStrategy.Unfiltered
            RETURN SqlSelectAccessFallbackReason.NoFallback
        ENDIF
        IF !optimizationsEnabled
            RETURN SqlSelectAccessFallbackReason.OptimizationsDisabled
        ELSEIF !hasWhereClause
            RETURN SqlSelectAccessFallbackReason.NoPredicate
        ELSEIF hasDecorrelatedSubquery
            RETURN SqlSelectAccessFallbackReason.AlternativePlan
        ELSEIF needsPerRowSubqueryRefresh
            RETURN SqlSelectAccessFallbackReason.CorrelatedPredicate
        ELSEIF hasOuterJoinRows .OR. joinPlan:HashCursor != NULL .OR. joinPlan:IndexLookup != NULL
            RETURN SqlSelectAccessFallbackReason.AlternativePlan
        ELSEIF hasVolatilePredicate
            RETURN SqlSelectAccessFallbackReason.VolatilePredicate
        ENDIF
        RETURN SqlSelectAccessFallbackReason.NoSelectiveCandidates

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
