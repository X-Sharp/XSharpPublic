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
    PRIVATE _tableRdd AS IRdd
    PRIVATE _trueRows AS RecordBitmap
    PRIVATE _residual AS SqlExpressionPlan

    INTERNAL CONSTRUCTOR(source AS ISqlSelectRowSource, tableName AS STRING, trueRows AS RecordBitmap, residual AS SqlExpressionPlan)
        SELF:_source := source
        SELF:_tableRdd := SqlWorkarea.GetRddRequired(tableName, "OR row source")
        SELF:_trueRows := trueRows
        SELF:_residual := residual

    PUBLIC METHOD MoveNext() AS LOGIC
        DO WHILE SELF:_source:MoveNext()
            IF SELF:_trueRows:GetMatchState((LONG)SELF:_tableRdd:RecNo) == RecordBitmap.RecordMatchState.Match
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
    PRIVATE _tableRdds AS IRdd[]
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
        SELF:_tableRdds := IRdd[]{tableCount}
        SELF:_tableCandidates := List<LONG>[]{tableCount}
        SELF:_positions := INT[]{tableCount}
        FOR LOCAL i := 1 AS INT TO tableCount
            VAR tableName := (STRING)tables[i]
            SELF:_tableRdds[i] := SqlWorkarea.GetRddRequired(tableName, "SELECT scan source")
            IF candidates != NULL .AND. candidates:TryGetValue(tableName, OUT VAR tableCandidateList)
                SELF:_tableCandidates[i] := tableCandidateList
            ENDIF
        NEXT
        SELF:_membership := membership
        SELF:_predicateBitmap := predicateBitmap
        SELF:_nextBitmapRecNo := 1
        SELF:_respectDeleted := SetDeleted()
        RETURN

    PRIVATE METHOD AdvanceDirectBitmap(tableRdd AS IRdd) AS LOGIC
        DO WHILE TRUE
            LOCAL recNo := SELF:_predicateBitmap:NextMatch(SELF:_nextBitmapRecNo) AS LONG
            IF recNo <= 0
                tableRdd:GoTop()
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
            SELF:_nextBitmapRecNo := recNo + 1
            tableRdd:GoTo((DWORD)recNo)
            IF tableRdd:EoF
                LOOP
            ENDIF
            IF SELF:_respectDeleted .AND. tableRdd:Deleted
                LOOP
            ENDIF
            RETURN TRUE
        ENDDO

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_finished
            RETURN FALSE
        ENDIF
        LOCAL tableCount := SELF:_tableRdds:Length AS INT
        IF !SELF:_started
            SELF:_started := TRUE
            IF SELF:_predicateBitmap != NULL .AND. tableCount == 1
                VAR firstRdd := SELF:_tableRdds[1]
                // Fast O(1) short-circuit when the index bitmap has zero matches.
                IF SELF:_predicateBitmap:NextMatch(1) == 0
                    firstRdd:GoTop()
                    SELF:_finished := TRUE
                    RETURN FALSE
                ENDIF
                // When the workarea has no active index order and no active filter,
                // jump directly between matching physical RecNos via GoTo.
                // When an active order or filter is set, preserve its traversal order.
                IF SqlWorkarea.IsWorkareaUnfilteredUnordered(firstRdd)
                    SELF:_useDirectBitmapSkip := TRUE
                    SELF:_nextBitmapRecNo := 1
                    RETURN SELF:AdvanceDirectBitmap(firstRdd)
                ENDIF
                firstRdd:GoTop()
                IF firstRdd:EoF
                    SELF:_finished := TRUE
                    RETURN FALSE
                ENDIF
                RETURN TRUE
            ENDIF

            FOR LOCAL i := 1 AS INT TO tableCount
                SELF:_positions[i] := 1
                VAR candidates := SELF:_tableCandidates[i]
                VAR tableRdd := SELF:_tableRdds[i]
                IF candidates != NULL
                    IF candidates:Count > 0
                        tableRdd:GoTo((DWORD)candidates[0])
                    ELSEIF SELF:_membership
                        tableRdd:GoTop()
                    ENDIF
                ELSE
                    tableRdd:GoTop()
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
                ELSEIF SELF:_tableRdds[i]:EoF
                    available := FALSE
                    EXIT
                ENDIF
            NEXT
            SELF:_finished := !available
            RETURN available
        ENDIF

        IF SELF:_predicateBitmap != NULL .AND. tableCount == 1
            VAR firstRdd := SELF:_tableRdds[1]
            IF SELF:_useDirectBitmapSkip
                RETURN SELF:AdvanceDirectBitmap(firstRdd)
            ENDIF
            firstRdd:Skip(1)
            IF firstRdd:EoF
                firstRdd:GoTop()
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
            RETURN TRUE
        ENDIF

        LOCAL position := tableCount AS INT
        DO WHILE position >= 1
            VAR tableRdd := SELF:_tableRdds[position]
            VAR candidates := SELF:_tableCandidates[position]
            IF candidates != NULL
                SELF:_positions[position]++
                IF SELF:_positions[position] <= candidates:Count
                    tableRdd:GoTo((DWORD)candidates[SELF:_positions[position] - 1])
                ELSE
                    tableRdd:GoBottom()
                    tableRdd:Skip(1)
                ENDIF
            ELSE
                tableRdd:Skip(1)
                SELF:_positions[position]++
            ENDIF
            IF !tableRdd:EoF
                RETURN TRUE
            ENDIF
            SELF:_positions[position] := 1
            IF candidates != NULL
                IF SELF:_membership .AND. tableCount == 1
                    tableRdd:GoTop()
                ELSE
                    tableRdd:GoTo((DWORD)candidates[0])
                ENDIF
            ELSE
                tableRdd:GoTop()
            ENDIF
            position--
        ENDDO
        SELF:_finished := TRUE
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlSelectIndependentOrRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE INITONLY _left AS IRdd
    PRIVATE INITONLY _right AS IRdd
    PRIVATE INITONLY _leftCandidates AS RecordBitmap
    PRIVATE INITONLY _rightCandidates AS List<LONG>
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC
    PRIVATE _scanRight AS LOGIC
    PRIVATE _rightPosition AS INT

    INTERNAL CONSTRUCTOR(leftRdd AS IRdd, rightRdd AS IRdd, leftCandidates AS RecordBitmap, rightCandidates AS List<LONG>)
        SELF:_left := leftRdd
        SELF:_right := rightRdd
        SELF:_leftCandidates := leftCandidates
        SELF:_rightCandidates := rightCandidates
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_finished
            RETURN FALSE
        ENDIF
        IF !SELF:_started
            SELF:_started := TRUE
            SELF:_left:GoTop()
            SELF:_right:GoTop()
            IF SELF:_right:EoF
                SELF:_finished := TRUE
                RETURN FALSE
            ENDIF
        ELSE
            IF SELF:_scanRight
                SELF:_right:Skip(1)
                IF !SELF:_right:EoF
                    RETURN TRUE
                ENDIF
            ELSEIF SELF:_rightPosition < SELF:_rightCandidates:Count
                SELF:_right:GoTo((DWORD)SELF:_rightCandidates[SELF:_rightPosition])
                SELF:_rightPosition++
                RETURN TRUE
            ENDIF
            SELF:_left:Skip(1)
        ENDIF

        DO WHILE !SELF:_left:EoF
            SELF:_scanRight := SELF:_leftCandidates:GetMatchState((LONG)SELF:_left:RecNo) == RecordBitmap.RecordMatchState.Match
            IF SELF:_scanRight
                SELF:_right:GoTop()
                RETURN TRUE
            ENDIF
            IF SELF:_rightCandidates:Count > 0
                SELF:_right:GoTo((DWORD)SELF:_rightCandidates[0])
                SELF:_rightPosition := 1
                RETURN TRUE
            ENDIF
            SELF:_left:Skip(1)
        ENDDO
        SELF:_left:GoTop()
        SELF:_right:GoTop()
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
        IF SELF:CandidateBitmaps:TryGetValue(tableName, OUT VAR bitmap)
            RETURN bitmap:CountMatches()
        ENDIF
        VAR rdd := SqlWorkarea.TryGetRdd(tableName)
        RETURN IIF(rdd != NULL, (LONG)rdd:RecCount, 0)

    INTERNAL METHOD GetOrMaterializeRows(tableName AS STRING) AS List<LONG>
        IF SELF:_materializedRows:TryGetValue(tableName, OUT VAR cached)
            RETURN cached
        ENDIF
        IF !SELF:CandidateBitmaps:TryGetValue(tableName, OUT VAR bitmap)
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

INTERNAL INTERFACE ISqlTwoTableJoinCursor
    METHOD MoveNext(outerRecNo OUT LONG, innerRecNo OUT LONG) AS LOGIC
END INTERFACE

INTERNAL CLASS SqlHashJoinCursor IMPLEMENTS ISqlTwoTableJoinCursor
    PRIVATE _outerRdd AS IRdd
    PRIVATE _lookup AS SqlJoinHashLookup
    PRIVATE _outerCandidates AS IList<LONG>
    PRIVATE _outerCandidateIndex AS INT
    PRIVATE _currentBucket AS List<LONG>
    PRIVATE _bucketIndex AS INT
    PRIVATE _currentOuterRecNo AS LONG
    PRIVATE _started AS LOGIC

    INTERNAL CONSTRUCTOR(outerTable AS STRING, lookup AS SqlJoinHashLookup, ;
         outerCandidates := NULL AS IList<LONG>)
        SELF:_outerRdd := SqlWorkarea.GetRddRequired(outerTable, "hash join outer table")
        SELF:_lookup := lookup
        SELF:_outerCandidates := outerCandidates
        SELF:_outerCandidateIndex := 0
        SELF:_currentBucket := NULL
        SELF:_bucketIndex := 0
        SELF:_currentOuterRecNo := 0
        SELF:_started := FALSE
        RETURN

    PUBLIC METHOD MoveNext(outerRecNo OUT LONG, innerRecNo OUT LONG) AS LOGIC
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
                SELF:_outerRdd:GoTo((DWORD)SELF:_currentOuterRecNo)
            ELSE
                IF SELF:_started
                    SELF:_outerRdd:Skip(1)
                ELSE
                    SELF:_outerRdd:GoTop()
                    SELF:_started := TRUE
                ENDIF
                IF SELF:_outerRdd:EoF
                    RETURN FALSE
                ENDIF
                SELF:_currentOuterRecNo := (LONG)SELF:_outerRdd:RecNo
            ENDIF

            SELF:_currentBucket := SELF:_lookup:FindMatches()
            SELF:_bucketIndex := 0
        ENDDO
END CLASS

INTERNAL CLASS SqlIndexJoinCursor IMPLEMENTS ISqlTwoTableJoinCursor
    PRIVATE _outerRdd AS IRdd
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
        SELF:_outerRdd := SqlWorkarea.GetRddRequired(outerTable, "index join outer table")
        SELF:_indexLookup := indexLookup
        SELF:_outerCandidates := outerCandidates
        SELF:_outerCandidateIndex := 0
        SELF:_currentMatches := NULL
        SELF:_matchIndex := 0
        SELF:_currentOuterRecNo := 0
        SELF:_started := FALSE
        SELF:_finished := FALSE
        RETURN

    PUBLIC METHOD MoveNext(outerRecNo OUT LONG, innerRecNo OUT LONG) AS LOGIC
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
                SELF:_outerRdd:GoTo((DWORD)SELF:_currentOuterRecNo)
            ELSE
                IF SELF:_started
                    SELF:_outerRdd:Skip(1)
                ELSE
                    SELF:_outerRdd:GoTop()
                    SELF:_started := TRUE
                ENDIF
                IF SELF:_outerRdd:EoF
                    SELF:_finished := TRUE
                    RETURN FALSE
                ENDIF
                SELF:_currentOuterRecNo := (LONG)SELF:_outerRdd:RecNo
            ENDIF

            SELF:_currentMatches := SELF:_indexLookup:FindMatches()
            SELF:_matchIndex := 0
        ENDDO
END CLASS

INTERNAL CLASS SqlSelectTwoTableJoinRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _outerRdd AS IRdd
    PRIVATE _innerRdd AS IRdd
    PRIVATE _initialScan AS SqlSelectScanRows
    PRIVATE _cursor AS ISqlTwoTableJoinCursor
    PRIVATE _started AS LOGIC
    PRIVATE _finished AS LOGIC

    INTERNAL CONSTRUCTOR(tables AS ARRAY, candidates AS Dictionary<STRING,List<LONG>>, ;
        membership AS LOGIC, cursor AS ISqlTwoTableJoinCursor)
        SELF:_outerRdd := SqlWorkarea.GetRddRequired((STRING)tables[1], "two-table join outer source")
        SELF:_innerRdd := SqlWorkarea.GetRddRequired((STRING)tables[2], "two-table join inner source")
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
        IF SELF:_cursor:MoveNext(OUT VAR outerRecNo, OUT VAR innerRecNo)
            IF (LONG)SELF:_outerRdd:RecNo != outerRecNo
                SELF:_outerRdd:GoTo((DWORD)outerRecNo)
            ENDIF
            SELF:_innerRdd:GoTo((DWORD)innerRecNo)
            RETURN TRUE
        ENDIF
        IF !first
            SELF:_outerRdd:GoTop()
            SELF:_innerRdd:GoTop()
        ENDIF
        SELF:_finished := TRUE
        RETURN FALSE
END CLASS

INTERNAL CLASS SqlSelectOuterRows IMPLEMENTS ISqlSelectRowSource
    PRIVATE _tables AS STRING[]
    PRIVATE _tableRdds AS IRdd[]
    PRIVATE _rows AS List<LONG[]>
    PRIVATE _outerJoinState AS SqlOuterJoinRuntimeState
    PRIVATE _index := 0 AS INT

    INTERNAL CONSTRUCTOR(tables AS ARRAY, outerJoinState AS SqlOuterJoinRuntimeState)
        LOCAL tableCount := (INT)ALen(tables) AS INT
        SELF:_tables := STRING[]{tableCount}
        SELF:_tableRdds := IRdd[]{tableCount}
        FOR LOCAL i := 1 AS INT TO tableCount
            VAR tableName := (STRING)tables[i]
            SELF:_tables[i] := tableName
            SELF:_tableRdds[i] := SqlWorkarea.TryGetRdd(tableName)
        NEXT
        SELF:_rows := outerJoinState:OuterJoinRows
        SELF:_outerJoinState := outerJoinState
        RETURN

    PUBLIC METHOD MoveNext() AS LOGIC
        IF SELF:_index >= SELF:_rows:Count
            RETURN FALSE
        ENDIF
        FoxEmbeddedSQL.PositionJoinSources(SELF:_tables, SELF:_tableRdds, SELF:_rows[SELF:_index], SELF:_outerJoinState)
        SELF:_index++
        RETURN TRUE
END CLASS

INTERNAL CLASS SqlSelectSourceSet
    INTERNAL TableNames AS ARRAY
    PRIVATE _openedAreas AS List<IRdd>

    INTERNAL CONSTRUCTOR()
        SELF:TableNames := {}
        SELF:_openedAreas := List<IRdd>{}
        RETURN

    INTERNAL METHOD OpenSource(tableName AS STRING) AS VOID
        IF Used(tableName)
            DbSelectArea(tableName)
        ELSE
            TRY
                IF !FoxEmbeddedSQL.OpenArea(tableName)
                    THROW Error{"Could not open table: " + tableName}
                ENDIF
            FINALLY
                VAR rdd := SqlWorkarea.TryGetRdd(tableName)
                IF rdd != NULL
                    SELF:_openedAreas:Add(rdd)
                ENDIF
            END TRY
        ENDIF
        AAdd(SELF:TableNames, tableName)
        RETURN

    INTERNAL METHOD CloseNewlyOpenedSources() AS VOID
        FOR LOCAL i := SELF:_openedAreas:Count - 1 AS INT DOWNTO 0
            VAR rdd := SELF:_openedAreas[i]
            IF rdd:Area > 0 .AND. Object.ReferenceEquals(RuntimeState.Workareas:GetRDD(rdd:Area), rdd)
                RuntimeState.Workareas:CloseArea(rdd:Area)
            ENDIF
        NEXT
        SELF:_openedAreas:Clear()
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD PrepareSelectAccessPlan(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        wherePlan AS SqlSelectWherePlan, joinPlan AS SqlSelectJoinPlan, ;
        hasLeftOuterJoin AS LOGIC, subqueryResults := NULL AS SqlSubqueryResultStore, ;
        outerJoinState := NULL AS SqlOuterJoinRuntimeState, ;
        multiTableWhereCandidates := NULL AS SqlMultiTableWhereCandidates, ;
        aliasScope := NULL AS IDictionary<STRING,STRING>, ;
        childCorrelationScope := NULL AS SqlCorrelationScope) AS SqlSelectAccessPlan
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
        LOCAL effectiveAliases := IIF(aliasScope != NULL, aliasScope, ;
            (IDictionary<STRING,STRING>)selectCtx:TableAliases) AS IDictionary<STRING,STRING>
        VAR effectiveChildScope := IIF(childCorrelationScope != NULL, childCorrelationScope, ;
            SqlCorrelationScope.Create(selectCtx:TableAliases, outerJoinState?:NullExtendedTables))

        IF TryBuildMembershipCandidatePlan(selectCtx, tableNames, optimizationsEnabled, hasWhereClause, ;
            subqueryResults, effectiveAliases, effectiveChildScope, OUT candidateRows)
            usesMembershipCandidates := TRUE
            candidateStrategy := SqlSelectCandidateStrategy.MembershipCandidates
        ELSEIF optimizationsEnabled .AND. hasWhereClause .AND. !wherePlan:HasCorrelatedWhere .AND. ;
               tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
               TryBuildNegatedBitmap(selectCtx, (STRING)tableNames[1], effectiveAliases, OUT predicateBitmap, OUT predicateBitmapIsExact)
            candidateStrategy := SqlSelectCandidateStrategy.NegatedBitmap
        ELSE
            IF optimizationsEnabled .AND. tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
               wherePlan:ThreeValueWhere != NULL .AND. wherePlan:ThreeValueWhere:Kind == SqlExpressionPlanKind.OrOp
                indexedOrSeed := TryBuildIndexedOrSeed(selectCtx, (STRING)tableNames[1], effectiveAliases)
            ENDIF
            IF indexedOrSeed != NULL
                candidateStrategy := SqlSelectCandidateStrategy.IndexedOr
            ELSE
                candidateStrategy := TryBuildBitmapOrMultiTablePlan(selectCtx, tableNames, optimizationsEnabled, ;
                    hasWhereClause, needsPerRowSubqueryRefresh, safeForOuterBitmapPruning, joinPlan, hasLeftOuterJoin, ;
                    multiTableWhereCandidates, effectiveAliases, OUT predicateBitmap, OUT candidateRows, OUT hasVolatilePredicate)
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
            rowSource := SqlSelectTwoTableJoinRows{tableNames, candidateRows, usesMembershipCandidates, joinPlan:HashCursor}
        ELSEIF joinPlan:IndexLookup != NULL
            LOCAL outerCandidates := IIF(candidateRows != NULL .AND. ;
                candidateRows:TryGetValue((STRING)tableNames[1], OUT VAR foundOuterCandidates), ;
                foundOuterCandidates, NULL) AS List<LONG>
            rowSource := SqlSelectTwoTableJoinRows{tableNames, candidateRows, FALSE, ;
                SqlIndexJoinCursor{(STRING)tableNames[1], outerCandidates, joinPlan:IndexLookup}}
        ELSEIF optimizationsEnabled .AND. safeForOuterBitmapPruning .AND. !needsPerRowSubqueryRefresh .AND. ;
               TryBuildIndependentOrRows(selectCtx, tableNames, effectiveAliases, OUT rowSource)
            candidateStrategy := SqlSelectCandidateStrategy.MultiTableCandidates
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
        subqueryResults AS SqlSubqueryResultStore, aliases AS IDictionary<STRING,STRING>, ;
        childCorrelationScope AS SqlCorrelationScope, ;
        candidateRows OUT Dictionary<STRING,List<LONG>>) AS LOGIC
        candidateRows := NULL
        IF !optimizationsEnabled .OR. !hasWhereClause .OR. ;
           tableNames:Count != 1 .OR. selectCtx:Joins:Count != 0
            RETURN FALSE
        ENDIF
        IF HasUnsafeCorrelatedCandidate(selectCtx:WhereClause, childCorrelationScope) .OR. ;
           !IsSafeMembershipRemainder(selectCtx:WhereClause, childCorrelationScope, ;
               ContainsScalarSubquery(selectCtx:WhereClause), subqueryResults)
            RETURN FALSE
        ENDIF
        LOCAL tableName := (STRING)tableNames[1] AS STRING
        VAR membershipCandidate := FindMembershipCandidate(selectCtx:WhereClause, childCorrelationScope, ;
            tableName, subqueryResults)
        IF membershipCandidate == NULL
            RETURN FALSE
        ENDIF
        VAR membershipRows := BuildMembershipCandidates(membershipCandidate, aliases, ;
            tableName, subqueryResults)
        IF membershipRows == NULL
            RETURN FALSE
        ENDIF
        candidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
        candidateRows[tableName] := membershipRows
        RETURN TRUE

    PRIVATE STATIC METHOD TryBuildIndexedOrSeed(selectCtx AS FoxSelectContext, tableName AS STRING, ;
        aliases AS IDictionary<STRING,STRING>) AS RecordBitmap
        LOCAL expression := UnwrapSqlParentheses(selectCtx:WhereClause) AS SqlExpressionContext
        IF !(expression IS SqlLogicExpressionContext VAR disjunction) .OR. disjunction:Op:Type != XTokenType.OR .OR. ;
           !(UnwrapSqlParentheses(disjunction:Left) IS SqlCompareExpressionContext) .OR. ;
           ContainsPotentiallyVolatileExpression(disjunction:Right)
            RETURN NULL
        ENDIF
        IF ContainsVolatileSelectOutput(selectCtx)
            RETURN NULL
        ENDIF

        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR scope, OUT VAR rdd)
            RETURN NULL
        ENDIF
        TRY
            IF !String.Equals(RddName(), "DBFVFP", StringComparison.OrdinalIgnoreCase) .OR. ;
               ((LOGIC)DbInfo(DBI_SHARED) .AND. !(LOGIC)DbInfo(DBI_ISTEMPORARY)) .OR. ;
               (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != 0 .OR. ;
               !(rdd IS Workarea VAR area) .OR. area:BoF .OR. ;
               (area:FilterInfo != NULL .AND. area:FilterInfo:Active)
                RETURN NULL
            ENDIF
            VAR equalities := List<SqlFieldEquality>{}
            IF !CollectFieldEqualities(disjunction:Left, aliases, tableName, equalities)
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

    PRIVATE STATIC METHOD ContainsVolatileSelectOutput(selectCtx AS FoxSelectContext) AS LOGIC
        // Expressions executed between rows can invalidate future bitmap entries.
        IF ContainsPotentiallyVolatileExpression(selectCtx:HavingClause)
            RETURN TRUE
        ENDIF
        FOREACH VAR projection IN selectCtx:SelectList
            IF ContainsPotentiallyVolatileExpression(projection)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            IF ContainsPotentiallyVolatileExpression(orderItem:Expression)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR groupItem IN selectCtx:GroupByItems
            IF ContainsPotentiallyVolatileExpression(groupItem)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD TryBuildNegatedBitmap(selectCtx AS FoxSelectContext, tableName AS STRING, ;
        aliases AS IDictionary<STRING,STRING>, bitmap OUT RecordBitmap, isExact OUT LOGIC) AS LOGIC
        bitmap := NULL
        isExact := FALSE
        IF selectCtx:TopExpression != NULL .OR. !String.IsNullOrEmpty(selectCtx:TopCount)
            RETURN FALSE
        ENDIF
        LOCAL expression := UnwrapSqlParentheses(selectCtx:WhereClause) AS SqlExpressionContext
        IF !(expression IS SqlPrefixExpressionContext VAR negation) .OR. negation:Op:Type != XTokenType.NOT
            RETURN FALSE
        ENDIF

        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR areaScope, OUT VAR rdd)
            RETURN FALSE
        ENDIF
        TRY
            IF !String.Equals(RddName(), "DBFVFP", StringComparison.OrdinalIgnoreCase) .OR. ;
               ((LOGIC)DbInfo(DBI_SHARED) .AND. !(LOGIC)DbInfo(DBI_ISTEMPORARY)) .OR. ;
               (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != 0 .OR. ;
               !(rdd IS Workarea VAR area) .OR. area:BoF .OR. ;
               (area:FilterInfo != NULL .AND. area:FilterInfo:Active)
                RETURN FALSE
            ENDIF
            VAR equalities := List<SqlFieldEquality>{}
            IF area:RecCount == 0 .OR. ;
               !CollectFieldEqualities(negation:Expr, aliases, tableName, equalities)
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
        tableAliases AS IDictionary<STRING, STRING>, tableName AS STRING, equalities AS List<SqlFieldEquality>) AS LOGIC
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
        candidateBitmap AS RecordBitmap, excludedRecNo := 0 AS LONG, ;
        physicalRecordOrder := FALSE AS LOGIC) AS List<LONG>
        VAR candidateRecNos := List<LONG>{}
        VAR candidateRdd := SqlWorkarea.GetRddRequired(candidateTable, "candidate bitmap materialization")
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        IF physicalRecordOrder .OR. SqlWorkarea.IsWorkareaUnfilteredUnordered(candidateRdd)
            LOCAL nextRec := candidateBitmap:NextMatch(1) AS LONG
            DO WHILE nextRec > 0
                IF nextRec != excludedRecNo
                    candidateRdd:GoTo((DWORD)nextRec)
                    IF !candidateRdd:EoF .AND. (!respectDeleted .OR. !candidateRdd:Deleted)
                        candidateRecNos:Add(nextRec)
                    ENDIF
                ENDIF
                nextRec := candidateBitmap:NextMatch(nextRec + 1)
            ENDDO
        ELSE
            candidateRdd:GoTop()
            DO WHILE !candidateRdd:EoF
                VAR candidateRecNo := (LONG)candidateRdd:RecNo
                IF candidateRecNo != excludedRecNo .AND. ;
                   candidateBitmap:GetMatchState(candidateRecNo) == RecordBitmap.RecordMatchState.Match
                    candidateRecNos:Add(candidateRecNo)
                ENDIF
                candidateRdd:Skip(1)
            ENDDO
        ENDIF
        RETURN candidateRecNos

    PRIVATE STATIC METHOD PrepareMultiTableWhereCandidates(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        wherePlan AS SqlSelectWherePlan, hasOuterJoin AS LOGIC, ;
        outerJoinState AS SqlOuterJoinRuntimeState, ;
        aliasScope := NULL AS IDictionary<STRING,STRING>) AS SqlMultiTableWhereCandidates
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

        LOCAL effectiveAliases := IIF(aliasScope != NULL, aliasScope, ;
            (IDictionary<STRING,STRING>)selectCtx:TableAliases) AS IDictionary<STRING,STRING>
        VAR tableRecordCounts := SqlWorkarea.CollectTableRecordCounts(tableNames)
        VAR multiTablePlan := QueryOptimizer.OptimizeMultiTableQuery( ;
            selectCtx:WhereClause, effectiveAliases, tableRecordCounts, FALSE, CanPruneCrossTableOr(selectCtx))
        FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
            VAR candidateTable := (STRING)tableNames[tableIdx]
            IF multiTablePlan:CandidateBitmaps:TryGetValue(candidateTable, OUT VAR candidateBitmap) .AND. ;
               !candidateBitmap:IsAllMatch()
                result:CandidateBitmaps[candidateTable] := candidateBitmap
            ENDIF
        NEXT
        RETURN result

    PRIVATE STATIC METHOD TryBuildIndependentOrRows(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        aliases AS IDictionary<STRING,STRING>, rowSource OUT ISqlSelectRowSource) AS LOGIC
        rowSource := NULL
        IF tableNames:Count != 2 .OR. selectCtx:Joins:Count != 1 .OR. !selectCtx:Joins[0]:IsCommaSource .OR. ;
           !(UnwrapSqlParentheses(selectCtx:WhereClause) IS SqlLogicExpressionContext VAR disjunction) .OR. ;
           disjunction:Op:Type != XTokenType.OR .OR. !CanPruneCrossTableOr(selectCtx)
            RETURN FALSE
        ENDIF
        VAR leftName := (STRING)tableNames[1]
        VAR rightName := (STRING)tableNames[2]
        VAR leftRdd := SqlWorkarea.GetRddRequired(leftName, "SELECT outer source")
        VAR rightRdd := SqlWorkarea.GetRddRequired(rightName, "SELECT inner source")
        IF Object.ReferenceEquals(leftRdd, rightRdd) .OR. ;
           !SqlWorkarea.IsWorkareaUnfilteredUnordered(leftRdd) .OR. !SqlWorkarea.IsWorkareaUnfilteredUnordered(rightRdd)
            RETURN FALSE
        ENDIF
        IF !QueryOptimizer.TryBuildIndependentOrBitmaps(disjunction, aliases, leftName, rightName, ;
            (LONG)leftRdd:RecCount, (LONG)rightRdd:RecCount, OUT VAR leftBitmap, OUT VAR rightBitmap)
            RETURN FALSE
        ENDIF

        VAR savedRecNo := rightRdd:RecNo
        TRY
            VAR rightCandidates := MaterializeCandidateRecordList(rightName, rightBitmap)
            rowSource := SqlSelectIndependentOrRows{leftRdd, rightRdd, leftBitmap, rightCandidates}
        FINALLY
            rightRdd:GoTo(savedRecNo)
        END TRY
        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndependentCrossTableOrPlans)
        RETURN TRUE

    PRIVATE STATIC METHOD CanPruneCrossTableOr(selectCtx AS FoxSelectContext) AS LOGIC
        IF selectCtx:HasNestedJoinGroups .OR. HasOuterJoin(selectCtx)
            RETURN FALSE
        ENDIF
        VAR whereAnalysis := SqlExpressionAnalysis.Analyze(selectCtx:WhereClause)
        IF whereAnalysis:ContainsSubquery .OR. whereAnalysis:ContainsPotentiallyVolatileOperation
            RETURN FALSE
        ENDIF
        FOREACH VAR joinContext IN selectCtx:Joins
            VAR onAnalysis := SqlExpressionAnalysis.Analyze(joinContext:OnClause)
            IF onAnalysis:ContainsSubquery .OR. onAnalysis:ContainsPotentiallyVolatileOperation
                RETURN FALSE
            ENDIF
        NEXT
        RETURN !ContainsVolatileSelectOutput(selectCtx)

    PRIVATE STATIC METHOD TryBuildBitmapOrMultiTablePlan(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        optimizationsEnabled AS LOGIC, hasWhereClause AS LOGIC, needsPerRowSubqueryRefresh AS LOGIC, ;
        safeForOuterBitmapPruning AS LOGIC, joinPlan AS SqlSelectJoinPlan, hasLeftOuterJoin AS LOGIC, ;
        multiTableWhereCandidates AS SqlMultiTableWhereCandidates, ;
        aliases AS IDictionary<STRING,STRING>, ;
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
            VAR tableRdd := SqlWorkarea.TryGetRdd(tableName)
            LOCAL recordCount := IIF(tableRdd != NULL, (LONG)tableRdd:RecCount, 0) AS LONG

            // Pass indexOnly=TRUE for single-table queries so unindexed predicates
            // avoid a redundant full-table DbSetFilter scan before row evaluation.
            // Pass targetTable so outer-table predicates in correlated subqueries
            // cannot seek an outer index into the inner table's bitmap.
            VAR queryBitmap := QueryOptimizer.OptimizeQuery( ;
                selectCtx:WhereClause, recordCount, aliases, TRUE, tableName)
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

            VAR tableRecordCounts := SqlWorkarea.CollectTableRecordCounts(tableNames)
            VAR multiTablePlan := QueryOptimizer.OptimizeMultiTableQuery( ;
                selectCtx:WhereClause, aliases, tableRecordCounts)
            candidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
            FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
                VAR candidateTable := (STRING)tableNames[tableIdx]
                IF multiTablePlan:CandidateBitmaps:TryGetValue(candidateTable, OUT VAR candidateBitmap) .AND. ;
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
        VAR sources := SqlSelectSourceSet{}
        TRY
            FOREACH VAR tableName IN tableList
                sources:OpenSource(tableName)
            NEXT
            RETURN sources
        CATCH
            sources:CloseNewlyOpenedSources()
            THROW
        END TRY
END CLASS

END NAMESPACE
