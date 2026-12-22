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

INTERNAL ENUM SqlSelectBitmapKind
    MEMBER None
    MEMBER Candidates
    MEMBER Partial
    MEMBER Exact
    MEMBER DirectCount
END ENUM

// Coverage belongs to the whole WHERE, even when only a prefix was indexable.
INTERNAL STRUCTURE SqlSelectBitmapResult
    INTERNAL Kind AS SqlSelectBitmapKind
    INTERNAL Bitmap AS RecordBitmap
    INTERNAL Residual AS SqlExpressionPlan

    INTERNAL CONSTRUCTOR(kind AS SqlSelectBitmapKind, residual AS SqlExpressionPlan, bitmap := NULL AS RecordBitmap)
        SELF:Kind := kind
        SELF:Residual := residual
        SELF:Bitmap := bitmap

    INTERNAL PROPERTY IsExact AS LOGIC GET SELF:Kind == SqlSelectBitmapKind.Exact
END STRUCTURE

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
        VAR fieldValue := SqlValue.FromField(area:GetValue(SELF:FieldPosition))
        IF SELF:FieldOnRight
            RETURN SqlExpressionPlan.CompareValues(SELF:Value, fieldValue, XTokenType.EQ) == SqlTriState.True
        ENDIF
        RETURN SqlExpressionPlan.CompareValues(fieldValue, SELF:Value, XTokenType.EQ) == SqlTriState.True
END CLASS

// Validate the full mapping before pruning. A failed check must leave the compiled tree intact.
INTERNAL STATIC CLASS SqlResidualPredicate
    INTERNAL STATIC METHOD TryReduce(plan AS SqlExpressionPlan, expression AS SqlExpressionContext, ;
        coverage AS SqlPredicateCoverage, prefix AS SqlExpressionContext, residual OUT SqlExpressionPlan) AS LOGIC
        residual := plan
        IF coverage:Count == 0 .OR. plan?:Kind != SqlExpressionPlanKind.AndOp .OR. ;
           (coverage:Conjuncts != NULL .AND. coverage:Conjuncts:Count != coverage:Count)
            RETURN FALSE
        ENDIF
        VAR pos := 0
        IF !Matches(plan, expression, coverage, prefix, REF pos) .OR. pos != coverage:Count
            RETURN FALSE
        ENDIF
        pos := 0
        residual := RemoveExactTerms(plan, coverage, REF pos)
        RETURN TRUE

    PRIVATE STATIC METHOD Matches(plan AS SqlExpressionPlan, expression AS SqlExpressionContext, ;
        coverage AS SqlPredicateCoverage, prefix AS SqlExpressionContext, pos REF INT) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF plan == NULL .OR. expression == NULL .OR. !Object.ReferenceEquals(plan:Source, expression)
            RETURN FALSE
        ENDIF
        IF expression IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
            RETURN plan:Kind == SqlExpressionPlanKind.AndOp .AND. ;
                Matches(plan:Left, pair:Left, coverage, prefix, REF pos) .AND. ;
                Matches(plan:Right, pair:Right, coverage, prefix, REF pos)
        ENDIF
        IF plan:Kind == SqlExpressionPlanKind.AndOp
            RETURN FALSE
        ENDIF
        IF pos == coverage:Count
            // CandidatePrefix may have omitted an unsafe tail. It stays in the residual.
            RETURN prefix != NULL
        ENDIF
        LOCAL source AS SqlExpressionContext
        IF coverage:IndexTerms != NULL
            source := coverage:IndexTerms[pos]:Source
        ELSEIF coverage:Conjuncts != NULL
            source := coverage:Conjuncts[pos]
        ELSEIF pos == 0 .AND. prefix != NULL
            source := SqlExpressionContext.Unwrap(prefix)
        ELSE
            RETURN FALSE
        ENDIF
        pos++
        RETURN Object.ReferenceEquals(expression, source)

    PRIVATE STATIC METHOD RemoveExactTerms(plan AS SqlExpressionPlan, coverage AS SqlPredicateCoverage, pos REF INT) AS SqlExpressionPlan
        IF pos >= coverage:Count
            RETURN plan
        ENDIF
        IF plan:Kind != SqlExpressionPlanKind.AndOp
            VAR exact := coverage:IsExact(pos)
            pos++
            RETURN IIF(exact, NULL, plan)
        ENDIF
        VAR left := RemoveExactTerms(plan:Left, coverage, REF pos)
        VAR right := RemoveExactTerms(plan:Right, coverage, REF pos)
        IF left == NULL .OR. right == NULL
            RETURN left ?? right
        ENDIF
        plan:Left := left
        plan:Right := right
        RETURN plan
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD TryBuildIndexedOrSeed(selectCtx AS FoxSelectContext, tableName AS STRING, ;
        aliases AS IDictionary<STRING,STRING>) AS RecordBitmap
        LOCAL expression := SqlExpressionContext.Unwrap(selectCtx:WhereClause) AS SqlExpressionContext
        IF !(expression IS SqlLogicExpressionContext VAR disjunction) .OR. disjunction:Op:Type != XTokenType.OR .OR. ;
           !(SqlExpressionContext.Unwrap(disjunction:Left) IS SqlCompareExpressionContext) .OR. ;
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
            IF !SqlIndexHelper.SupportsBinaryKeyOptimization(rdd) .OR. ;
               ((LOGIC)DbInfo(DBI_SHARED) .AND. !(LOGIC)DbInfo(DBI_ISTEMPORARY)) .OR. ;
               (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != 0 .OR. ;
               !(rdd IS Workarea VAR area) .OR. area:BoF .OR. area:HasActiveFilter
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
        CATCH ex AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD TryBuildNegatedBitmap(selectCtx AS FoxSelectContext, tableName AS STRING, ;
        aliases AS IDictionary<STRING,STRING>, bitmap OUT RecordBitmap, isExact OUT LOGIC) AS LOGIC
        bitmap := NULL
        isExact := FALSE
        IF selectCtx:TopExpression != NULL .OR. !String.IsNullOrEmpty(selectCtx:TopCount)
            RETURN FALSE
        ENDIF
        LOCAL expression := SqlExpressionContext.Unwrap(selectCtx:WhereClause) AS SqlExpressionContext
        IF !(expression IS SqlPrefixExpressionContext VAR negation) .OR. negation:Op:Type != XTokenType.NOT
            RETURN FALSE
        ENDIF

        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR areaScope, OUT VAR rdd)
            RETURN FALSE
        ENDIF
        TRY
            IF !SqlIndexHelper.SupportsBinaryKeyOptimization(rdd) .OR. ;
               ((LOGIC)DbInfo(DBI_SHARED) .AND. !(LOGIC)DbInfo(DBI_ISTEMPORARY)) .OR. ;
               (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != 0 .OR. ;
               !(rdd IS Workarea VAR area) .OR. area:BoF .OR. area:HasActiveFilter
                RETURN FALSE
            ENDIF
            VAR equalities := List<SqlFieldEquality>{}
            IF area:RecCount == 0 .OR. ;
               !CollectFieldEqualities(negation:Expr, aliases, tableName, equalities)
                RETURN FALSE
            ENDIF

            VAR saved := SqlRecordPosition{area}
            VAR wasFound := area:Found
            LOCAL readFailure := NULL AS Exception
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
                        SqlWorkarea.GoToChecked(area, (DWORD)recNo)
                        IF area:EoF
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
            CATCH failure AS Exception
                readFailure := failure
                THROW
            FINALLY
                VAR focus := SqlOrderScope{}
                focus:RestoreProbe(saved, wasFound, readFailure)
            END TRY
        FINALLY
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD CollectFieldEqualities(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, tableName AS STRING, equalities AS List<SqlFieldEquality>) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLogicExpressionContext VAR conjunction .AND. conjunction:Op:Type == XTokenType.AND
            RETURN CollectFieldEqualities(conjunction:Left, tableAliases, tableName, equalities) .AND. ;
                   CollectFieldEqualities(conjunction:Right, tableAliases, tableName, equalities)
        ENDIF
        IF !(expression IS SqlCompareExpressionContext VAR comparison) .OR. comparison:Op:Type != XTokenType.EQ .OR. ;
           !QueryOptimizer.TryExtractSimpleComparison(comparison, tableAliases, OUT VAR info) .OR. ;
           info:Target == NULL .OR. !info:Target:IsSimpleField .OR. ;
           !String.Equals(info:TableName, tableName, StringComparison.OrdinalIgnoreCase) .OR. ;
           !SqlKeySemantics.TryGetFieldMetadata(tableName, info:FieldName, OUT VAR fieldType, OUT VAR fieldLength)
            RETURN FALSE
        ENDIF

        IF !QueryOptimizer.IsIndexLiteral(info:InvariantExpression)
            RETURN FALSE
        ENDIF
        VAR value := QueryOptimizer.TryEvaluateIndexInvariant(info:InvariantExpression)
        IF value == NULL
            RETURN FALSE
        ENDIF
        VAR rdd := RuntimeState.DataSession:CurrentWorkarea
        LOCAL fieldPosition := IIF(rdd != NULL, rdd:FieldIndex(info:FieldName), (INT)FieldPos(info:FieldName)) AS INT
        IF fieldPosition <= 0
            RETURN FALSE
        ENDIF
        VAR fieldInfo := rdd?:GetField(fieldPosition)
        LOCAL nullableField := fieldInfo != NULL .AND. fieldInfo:Flags:HasFlag(DBFFieldFlags.Nullable) AS LOGIC
        // Reuse QueryOptimizer's binary-CDX seek validation (with exact-length ANSI guard for C).
        IF fieldType == "C"
            IF !(value IS STRING VAR keyText) .OR. keyText:Length != fieldLength .OR. ;
               !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) .OR. !SqlKeySemantics.IsMachineCollation()
                RETURN FALSE
            ENDIF
        ENDIF
        VAR seekStatus := QueryOptimizer.TryPrepareEqualitySeekForField(rdd, fieldPosition, value, 0, FALSE, OUT VAR normalizedValue)
        IF seekStatus != SqlSeekValueStatus.Valid
            RETURN FALSE
        ENDIF
        equalities:Add(SqlFieldEquality{info:FieldName, fieldPosition, fieldType, normalizedValue, info:FieldOnRight, nullableField})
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
        VAR saved := SqlRecordPosition{area}
        VAR wasFound := area:Found
        VAR focus := SqlOrderScope{}
        LOCAL readFailure := NULL AS Exception
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        TRY
            SetDeleted(FALSE)
            IF !focus:TryActivate(area, orderNumber, TRUE)
                RETURN NULL
            ENDIF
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
        CATCH ex AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(ex)
                readFailure := ex
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            SetDeleted(savedDeleted)
            focus:RestoreProbe(saved, wasFound, readFailure)
        END TRY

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
                    IF SqlWorkarea.PositionVisibleRecord(candidateRdd, nextRec, respectDeleted)
                        candidateRecNos:Add(nextRec)
                    ENDIF
                ENDIF
                nextRec := candidateBitmap:NextMatch(nextRec + 1)
            ENDDO
        ELSE
            SqlWorkarea.GoTopChecked(candidateRdd)
            DO WHILE !candidateRdd:EoF
                VAR candidateRecNo := (LONG)candidateRdd:RecNo
                IF candidateRecNo != excludedRecNo .AND. ;
                   candidateBitmap:GetMatchState(candidateRecNo) == RecordBitmap.RecordMatchState.Match
                    candidateRecNos:Add(candidateRecNo)
                ENDIF
                SqlWorkarea.SkipChecked(candidateRdd, 1)
            ENDDO
        ENDIF
        RETURN candidateRecNos

    PRIVATE STATIC METHOD CanUseExactBitmap(query AS FoxSelectContext, aliases AS IDictionary<STRING,STRING>, ;
        rdd AS IRdd, plan := NULL AS SqlSelectWherePlan) AS LOGIC
        RETURN RuntimeState.Optimize .AND. ;
            aliases IS SqlAliasScope VAR scope .AND. scope:Parent == NULL .AND. SqlSourceStability.IsStableDbfSource(rdd) .AND. ;
            SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_NUMBER) == 0 .AND. !HasVolatileOutput(query, plan) .AND. ;
            !HasVolatileTop(query, plan)

    PRIVATE STATIC METHOD SelectBitmap(query AS FoxSelectContext, candidate AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, tableName AS STRING, rdd AS IRdd, predicate AS SqlExpressionPlan, ;
        aggregation := NULL AS SqlSelectAggregationContext, probe := NULL AS SqlOrderedProbe, ;
        points := NULL AS SqlSelectIndexTerm, plan := NULL AS SqlSelectWherePlan) AS SqlSelectBitmapResult
        IF candidate == NULL .OR. SqlSourceStability.IsMemoryVariableAlias(rdd)
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.None, predicate}
        ENDIF
        VAR fullPredicate := candidate == query:WhereClause
        VAR records := (LONG)rdd:RecCount
        VAR canUseExact := points != NULL .OR. CanUseExactBitmap(query, aliases, rdd, plan)
        VAR bitmap := probe?:Candidates
        IF bitmap != NULL
            RETURN ResolveBitmap(bitmap, predicate, canUseExact, SqlPredicateCoverage{}, query:WhereClause)
        ENDIF
        IF fullPredicate .AND. canUseExact .AND. predicate != NULL .AND. !SetDeleted() .AND. SqlBitmapAccess.SupportsCdxProbes(rdd, records)
            VAR result := SelectIndexBitmap(query:WhereClause, aliases, rdd, records, predicate, aggregation, probe, points)
            IF result:Kind != SqlSelectBitmapKind.None
                RETURN result
            ENDIF
        ENDIF

        bitmap := QueryOptimizer.TryEvaluateExpression(candidate, (LONG)rdd:RecCount, ;
            aliases, TRUE, tableName, OUT VAR complete, OUT VAR coverage)
        IF complete .AND. !fullPredicate
            // A single covered leaf has no conjunction coverage array.
            coverage:Terms ??= <SqlTermCoverage>{SqlTermCoverage.Exact}
            complete := FALSE
        ENDIF
        // Only bound index terms already prove the stability of prepared subqueries.
        IF !canUseExact .OR. (!complete .AND. coverage:Terms != NULL .AND. ;
           (plan?:Facts ?? SqlExpressionAnalysis.Analyze(query:WhereClause)):ContainsPotentiallyVolatileOperation)
            coverage := SqlPredicateCoverage{}
        ENDIF
        RETURN ResolveBitmap(bitmap, predicate, canUseExact .AND. complete, coverage, ;
            query:WhereClause, IIF(fullPredicate, NULL, candidate))

    PRIVATE STATIC METHOD ResolveBitmap(bitmap AS RecordBitmap, predicate AS SqlExpressionPlan, ;
        complete AS LOGIC, coverage AS SqlPredicateCoverage, whereClause AS SqlExpressionContext, ;
        prefix := NULL AS SqlExpressionContext) AS SqlSelectBitmapResult
        IF bitmap == NULL
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.None, predicate}
        ENDIF
        IF complete
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.ExactBitmapPlans)
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.Exact, NULL, bitmap}
        ENDIF
        IF coverage:Count > 0 .AND. SqlResidualPredicate.TryReduce(predicate, whereClause, coverage, prefix, OUT VAR residual)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.PartialBitmapPlans)
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.Partial, residual, bitmap}
        ENDIF
        RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.Candidates, predicate, bitmap}

    PRIVATE STATIC METHOD SelectIndexBitmap(whereClause AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        rdd AS IRdd, records AS LONG, predicate AS SqlExpressionPlan, aggregation AS SqlSelectAggregationContext, ;
        probe AS SqlOrderedProbe, points AS SqlSelectIndexTerm) AS SqlSelectBitmapResult
        LOCAL bitmap := NULL AS RecordBitmap
        VAR coverage := SqlPredicateCoverage{}
        VAR complete := TRUE
        // Scalar subqueries enter here without the outer SELECT's OR seed check.
        IF predicate:Kind == SqlExpressionPlanKind.OrOp .AND. aggregation != NULL .AND. aggregation:CountOnly
            points ??= QueryOptimizer.SelectPoints(whereClause, predicate, aliases, rdd)
        ENDIF
        VAR bounds := IIF(probe != NULL, probe:Range, ;
            QueryOptimizer.SelectRange(whereClause, predicate, aliases, rdd, NULL, FALSE, OUT VAR _))
        IF probe?:Terms != NULL
            // Every point lookup already exceeded its limit before the ordered trial.
            IF probe:Terms:Count == 1
                bitmap := SqlBitmapAccess.PointBitmap(rdd, probe:Terms[0]:Probe, records, FALSE, OUT VAR _, FALSE, OUT VAR _, TRUE)
            ELSE
                bitmap := SqlBitmapAccess.CompoundBitmap(rdd, records, probe:Terms, probe:RangeCount, OUT complete, OUT coverage, FALSE, TRUE)
            ENDIF
        ELSEIF bounds != NULL .AND. !bounds:RangeField:Flags:HasFlag(DBFFieldFlags.Nullable)
            VAR allowCount := aggregation != NULL .AND. aggregation:HasCount .AND. ;
                (aggregation:CountOnly .OR. aggregation:MinMaxField?:Ordinal == bounds:RangeField:Ordinal)
            bitmap := SqlBitmapAccess.RangeBitmap(rdd, bounds, records, allowCount, OUT VAR matches)
            IF matches >= 0
                aggregation:RangeCount := matches
                aggregation:RangeRecords := records
                IF !aggregation:CountOnly
                    aggregation:IndexRange := bounds
                ENDIF
            ENDIF
        ELSEIF points != NULL .OR. (predicate:Kind == SqlExpressionPlanKind.InOp .AND. ;
               SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_ORDERCOUNT) > 0) .OR. ;
               (predicate:Kind == SqlExpressionPlanKind.Compare .AND. (predicate:Op == XTokenType.EQ .OR. predicate:Op == XTokenType.EEQ))
            VAR negated := predicate:Kind == SqlExpressionPlanKind.InOp .AND. predicate:Negated
            points ??= QueryOptimizer.SelectPoints(whereClause, predicate, aliases, rdd, negated)
            IF points != NULL
                bitmap := SqlBitmapAccess.PointBitmap(rdd, points, records, TRUE, OUT VAR _, ;
                    aggregation != NULL .AND. aggregation:CountOnly, OUT VAR pointCount, TRUE)
                IF pointCount >= 0
                    aggregation:RangeCount := pointCount
                    aggregation:RangeRecords := records
                ENDIF
                // Only a standalone, NULL-free NOT IN can invert the full set of matches.
                IF negated
                    IF bitmap != NULL
                        bitmap:Not()
                    ELSEIF aggregation != NULL .AND. aggregation:RangeCount >= 0
                        aggregation:RangeCount := records - aggregation:RangeCount
                    ENDIF
                ENDIF
            ENDIF
        ELSEIF predicate:Kind == SqlExpressionPlanKind.OrOp .AND. aggregation != NULL .AND. aggregation:CountOnly
            VAR intervals := QueryOptimizer.SelectIntervals(whereClause, predicate, aliases, rdd, OUT VAR merged)
            IF intervals != NULL .AND. QueryOptimizer.BindSelectRange(intervals[0])
                VAR count := SqlBitmapAccess.IndexedRangeCount(rdd, intervals, records)
                IF count >= 0
                    aggregation:RangeCount := count
                    aggregation:RangeRecords := records
                    IF merged
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.MergedRangePlans)
                    ENDIF
                ENDIF
            ENDIF
        ELSEIF (predicate:Kind == SqlExpressionPlanKind.AndOp .OR. predicate:Kind == SqlExpressionPlanKind.OrOp) .AND. ;
               SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_ORDERCOUNT) > 0
            VAR probes := QueryOptimizer.SelectTerms(whereClause, predicate, aliases, rdd, OUT VAR rangeCount, NULL, TRUE)
            IF probes != NULL
                bitmap := SqlBitmapAccess.CompoundBitmap(rdd, records, probes, rangeCount, OUT complete, OUT coverage)
            ENDIF
        ENDIF
        IF aggregation != NULL .AND. aggregation:RangeCount >= 0
            // The aggregate owns the count and range. A rejected count still needs the original filter.
            RETURN SqlSelectBitmapResult{SqlSelectBitmapKind.DirectCount, predicate}
        ENDIF
        RETURN ResolveBitmap(bitmap, predicate, complete, coverage, whereClause)
END CLASS

END NAMESPACE
