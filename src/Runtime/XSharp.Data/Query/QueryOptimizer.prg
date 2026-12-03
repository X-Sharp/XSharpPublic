//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Parsers
USING XSharp.Data
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL STATIC CLASS QueryOptimizerDiagnostics
    INTERNAL STATIC IndexEqualitySeeks AS INT
    INTERNAL STATIC BoundedRangeScans AS INT
    INTERNAL STATIC InListSeeks AS INT
    INTERNAL STATIC LikePrefixSeeks AS INT
    INTERNAL STATIC IndexRangeEntriesScanned AS INT
END CLASS

INTERNAL CLASS SimpleComparisonInfo
    INTERNAL TableName AS STRING
    INTERNAL FieldExpression AS SqlExpressionContext
    INTERNAL FieldName AS STRING
    INTERNAL InvariantExpression AS SqlExpressionContext
    INTERNAL NormalizedOperator AS XTokenType
    INTERNAL FieldOnRight AS LOGIC
END CLASS

INTERNAL ENUM SqlSeekValueStatus
    MEMBER Unsupported := 0
    MEMBER Valid := 1
    MEMBER Impossible := 2
END ENUM

INTERNAL CLASS SqlIndexFieldMetadata
    INTERNAL FieldName AS STRING
    INTERNAL FieldPosition AS INT
    INTERNAL FieldType AS STRING
    INTERNAL FieldLength AS INT
    INTERNAL Flags AS LONG
    INTERNAL NullableField AS LOGIC
    INTERNAL BinaryField AS LOGIC
END CLASS

INTERNAL CLASS SqlRangeBounds
    INTERNAL TableName AS STRING
    INTERNAL FieldName AS STRING
    INTERNAL HasLower AS LOGIC
    INTERNAL LowerValue AS OBJECT
    INTERNAL LowerInclusive AS LOGIC
    INTERNAL HasUpper AS LOGIC
    INTERNAL UpperValue AS OBJECT
    INTERNAL UpperInclusive AS LOGIC
END CLASS

INTERNAL CLASS SqlOptimizerWorkAreaScope
    INTERNAL TableName AS STRING
    INTERNAL SavedArea AS DWORD
    INTERNAL OpenedByOptimizer AS LOGIC
    INTERNAL SavedFilterActive AS LOGIC
    INTERNAL SavedFilterBlock AS ICodeblock
    INTERNAL SavedFilterText AS STRING
    INTERNAL SavedRecordNumber AS LONG
    INTERNAL SavedOrder AS LONG

    INTERNAL STATIC METHOD TryEnter(tableName AS STRING, scope OUT SqlOptimizerWorkAreaScope) AS LOGIC
        scope := NULL
        LOCAL savedArea := DbSelect() AS DWORD
        LOCAL openedByOptimizer := FALSE AS LOGIC
        IF !DbSelectArea(tableName)
            IF !DbUseArea(TRUE, "DBFVFP", tableName, tableName, TRUE, FALSE)
                IF savedArea > 0
                    DbSelectArea(savedArea)
                ENDIF
                RETURN FALSE
            ENDIF
            openedByOptimizer := TRUE
        ENDIF

        VAR captured := SqlOptimizerWorkAreaScope{}
        captured:TableName := tableName
        captured:SavedArea := savedArea
        captured:OpenedByOptimizer := openedByOptimizer
        captured:SavedRecordNumber := (LONG)(tableName)->RecNo()
        captured:SavedOrder := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL)
        VAR rddObject := DbInfo(DBI_RDD_OBJECT)
        IF rddObject IS Workarea VAR workarea
            IF workarea:FilterInfo != NULL
                captured:SavedFilterActive := workarea:FilterInfo:Active
                captured:SavedFilterBlock := workarea:FilterInfo:FilterBlock
                captured:SavedFilterText := workarea:FilterInfo:FilterText
            ENDIF
        ENDIF
        // Candidate generation evaluates the SQL predicate over the full table,
        // independent of a pre-existing workarea filter. Restore in FINALLY.
        (tableName)->DbSetFilter(NULL)
        scope := captured
        RETURN TRUE

    INTERNAL METHOD Restore() AS VOID
        IF SELF:OpenedByOptimizer
            IF DbSelectArea(SELF:TableName)
                DbCloseArea()
            ENDIF
        ELSE
            IF DbSelectArea(SELF:TableName)
                IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != SELF:SavedOrder
                    DbSetOrder(SELF:SavedOrder)
                ENDIF
                IF SELF:SavedFilterActive
                    (SELF:TableName)->DbSetFilter(SELF:SavedFilterBlock, SELF:SavedFilterText)
                ELSE
                    (SELF:TableName)->DbSetFilter(NULL)
                ENDIF
                IF SELF:SavedRecordNumber > 0
                    (SELF:TableName)->DbGoto(SELF:SavedRecordNumber)
                ENDIF
            ENDIF
        ENDIF
        IF SELF:SavedArea > 0
            DbSelectArea(SELF:SavedArea)
        ENDIF
        RETURN
END CLASS

PUBLIC CLASS QueryOptimizer

    /// <summary>
    /// Builds a candidate bitmap that includes every record that can satisfy the query.
    /// The caller must evaluate the complete predicate on the candidates.
    /// </summary>
    PUBLIC STATIC METHOD OptimizeQuery(query AS SqlExpressionContext, recordCount AS LONG, ;
        tableAliases AS Dictionary<STRING, STRING>, indexOnly := FALSE AS LOGIC) AS RecordBitmap
        VAR candidates := TryEvaluateExpression(query, recordCount, tableAliases, indexOnly)
        IF candidates != NULL
            RETURN candidates
        ENDIF

        VAR allRecords := RecordBitmap{}
        allRecords:Length := recordCount
        allRecords:Fill()
        RETURN allRecords

    PUBLIC STATIC METHOD OptimizeQuery(query AS SqlExpressionContext, recordCount AS LONG) AS RecordBitmap
        LOCAL emptyTableAliases AS Dictionary<STRING, STRING>
        emptyTableAliases := Dictionary<STRING, STRING>{}
        RETURN OptimizeQuery(query, recordCount, emptyTableAliases, FALSE)

    /// <summary>
    /// Builds per-table candidate bitmaps from safe predicates in a multi-table WHERE expression.
    /// The caller must still evaluate the complete expression for every remaining row combination.
    /// </summary>
    PUBLIC STATIC METHOD OptimizeMultiTableQuery(query AS SqlExpressionContext, ;
        tableAliases AS Dictionary<STRING, STRING>, ;
        tableRecordCounts AS Dictionary<STRING, LONG>) AS QueryOptimizationPlan

        LOCAL plan := QueryOptimizationPlan{} AS QueryOptimizationPlan
        IF query != NULL
            VAR groupedConjuncts := Dictionary<STRING, List<SqlExpressionContext>>{StringComparer.OrdinalIgnoreCase}
            CollectTableConjuncts(query, tableAliases, groupedConjuncts)
            FOREACH VAR entry IN groupedConjuncts
                LOCAL recordCount AS LONG
                IF !tableRecordCounts:TryGetValue(entry:Key, OUT recordCount)
                    LOOP
                ENDIF
                VAR candidateBitmap := TryEvaluateConjunction(entry:Value, recordCount, tableAliases, FALSE)
                IF candidateBitmap == NULL
                    LOOP
                ENDIF
                LOCAL existingBitmap AS RecordBitmap
                IF plan:CandidateBitmaps:TryGetValue(entry:Key, OUT existingBitmap)
                    existingBitmap:And(candidateBitmap)
                ELSE
                    plan:CandidateBitmaps[entry:Key] := candidateBitmap
                ENDIF
            NEXT
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD CollectTableConjuncts(expression AS SqlExpressionContext, ;
        tableAliases AS Dictionary<STRING, STRING>, ;
        groupedConjuncts AS Dictionary<STRING, List<SqlExpressionContext>>) AS VOID

        // Parentheses do not change which table domains a safe candidate can constrain.
        IF expression IS SqlParenExpressionContext VAR parenExpr
            CollectTableConjuncts(parenExpr:Expr, tableAliases, groupedConjuncts)
            RETURN
        ENDIF

        IF expression IS SqlLogicExpressionContext VAR logicExpr .AND. logicExpr:Op:Type == XTokenType.AND
            // Always split AND trees so interleaved single-table conjuncts on the same
            // table (e.g. a.X >= 10 AND b.Y = 1 AND a.X <= 20) can be grouped and
            // collapsed into a single bounded range scan.
            CollectTableConjuncts(logicExpr:Left, tableAliases, groupedConjuncts)
            CollectTableConjuncts(logicExpr:Right, tableAliases, groupedConjuncts)
            RETURN
        ENDIF

        IF !IsOptimizable(expression, tableAliases)
            RETURN
        ENDIF

        VAR dependencies := expression:GetTableDependencies(tableAliases)
        IF dependencies:Count != 1
            RETURN
        ENDIF

        LOCAL tableName := dependencies[0] AS STRING
        LOCAL list AS List<SqlExpressionContext>
        IF !groupedConjuncts:TryGetValue(tableName, OUT list)
            list := List<SqlExpressionContext>{}
            groupedConjuncts[tableName] := list
        ENDIF
        list:Add(expression)
        RETURN

    PRIVATE STATIC METHOD IsOptimizable(expression AS SqlExpressionContext, tableAliases AS Dictionary<STRING, STRING>) AS LOGIC
        // An expression is optimizable if it depends on at most one table and uses
        // supported comparison, range, membership, or prefix predicates.
        // Scalar function calls remain residual predicates until a function-specific
        // rewrite can prove candidate generation preserves their NULL semantics.
        IF expression IS SqlFunctionCallExpressionContext
            RETURN FALSE
        ENDIF
        // Literal-only arithmetic is evaluated once as an invariant seek value.
        IF IsInvariantExpression(expression)
            RETURN TRUE
        ENDIF
        IF expression IS SqlNameExpressionContext
            LOCAL dependencies := expression:GetTableDependencies(tableAliases) AS IList<STRING>
            RETURN dependencies:Count == 1
        ENDIF

        // For parenthesized expressions, check the inner expression
        IF expression IS SqlParenExpressionContext VAR parenExpr
            RETURN IsOptimizable(parenExpr:Expr, tableAliases)
        ENDIF

        // For compare and logic expressions, check if both sides are optimizable
        IF expression IS SqlCompareExpressionContext VAR compExpr
            VAR leftInvariant := compExpr:Left:GetTableDependencies(tableAliases):Count == 0
            VAR rightInvariant := compExpr:Right:GetTableDependencies(tableAliases):Count == 0
            VAR leftOpt := IsOptimizable(compExpr:Left, tableAliases)
            VAR rightOpt := IsOptimizable(compExpr:Right, tableAliases)
            VAR dependencies := compExpr:GetTableDependencies(tableAliases)
            RETURN leftOpt .AND. rightOpt .AND. dependencies:Count == 1 .AND. (leftInvariant .OR. rightInvariant)
        ENDIF

        IF expression IS SqlBetweenExpressionContext VAR betweenExpr
            IF betweenExpr:IsNegated .OR. betweenExpr:ValueExpression == NULL .OR. ;
               betweenExpr:LowerExpression == NULL .OR. betweenExpr:UpperExpression == NULL
                RETURN FALSE
            ENDIF
            RETURN UnwrapParentheses(betweenExpr:ValueExpression) IS SqlNameExpressionContext .AND. ;
                   IsInvariantExpression(betweenExpr:LowerExpression) .AND. ;
                   IsInvariantExpression(betweenExpr:UpperExpression) .AND. ;
                   betweenExpr:GetTableDependencies(tableAliases):Count == 1
        ENDIF

        IF expression IS SqlInListExpressionContext VAR inExpr
            IF inExpr:IsNegated .OR. inExpr:ValueExpression == NULL .OR. ;
               inExpr:Items == NULL .OR. inExpr:Items:Count == 0
                RETURN FALSE
            ENDIF
            IF !(UnwrapParentheses(inExpr:ValueExpression) IS SqlNameExpressionContext) .OR. ;
               inExpr:ValueExpression:GetTableDependencies(tableAliases):Count != 1
                RETURN FALSE
            ENDIF
            FOREACH VAR item IN inExpr:Items
                IF !IsInvariantExpression(item)
                    RETURN FALSE
                ENDIF
            NEXT
            RETURN TRUE
        ENDIF

        IF expression IS SqlLikeExpressionContext VAR likeExpr
            IF likeExpr:IsNegated .OR. likeExpr:ValueExpression == NULL .OR. likeExpr:PatternExpression == NULL
                RETURN FALSE
            ENDIF
            RETURN UnwrapParentheses(likeExpr:ValueExpression) IS SqlNameExpressionContext .AND. ;
                   IsInvariantExpression(likeExpr:PatternExpression) .AND. ;
                   likeExpr:GetTableDependencies(tableAliases):Count == 1
        ENDIF

        IF expression IS SqlLogicExpressionContext VAR logicExpr
            VAR leftOpt := IsOptimizable(logicExpr:Left, tableAliases)
            VAR rightOpt := IsOptimizable(logicExpr:Right, tableAliases)

            IF leftOpt .AND. rightOpt
                // A single RecordBitmap indexes one table's record numbers. Combining
                // predicates is safe only when both sides share that same table domain.
                VAR dependencies := logicExpr:GetTableDependencies(tableAliases)
                RETURN dependencies:Count == 1
            ENDIF
            RETURN FALSE
        ENDIF

        IF expression IS SqlPrefixExpressionContext VAR prefixExpr
            RETURN prefixExpr:Op != NULL .AND. prefixExpr:Op:Type != XTokenType.NOT .AND. ;
                IsOptimizable(prefixExpr:Expr, tableAliases)
        ENDIF

        // Default to not optimizable
        RETURN FALSE

    PRIVATE STATIC METHOD TryEvaluateExpression(expression AS SqlExpressionContext, recordCount AS LONG, ;
        tableAliases AS Dictionary<STRING, STRING>, indexOnly AS LOGIC) AS RecordBitmap
        IF expression == NULL
            RETURN NULL
        ENDIF
        TRY
            IF expression IS SqlParenExpressionContext VAR parenExpr
                RETURN TryEvaluateExpression(parenExpr:Expr, recordCount, tableAliases, indexOnly)
            ENDIF

            IF expression IS SqlCompareExpressionContext VAR compExpr
                IF !IsOptimizable(compExpr, tableAliases)
                    RETURN NULL
                ENDIF
                RETURN EvaluateCompareExpression(compExpr, recordCount, tableAliases, indexOnly)
            ENDIF

            IF expression IS SqlBetweenExpressionContext VAR betweenExpr
                RETURN EvaluateBetweenExpression(betweenExpr, recordCount, tableAliases)
            ENDIF

            IF expression IS SqlInListExpressionContext VAR inExpr
                RETURN EvaluateInListExpression(inExpr, recordCount, tableAliases)
            ENDIF

            IF expression IS SqlLikeExpressionContext VAR likeExpr
                RETURN EvaluateLikeExpression(likeExpr, recordCount, tableAliases)
            ENDIF

            IF expression IS SqlLogicExpressionContext VAR logicExpr
                IF logicExpr:Op:Type == XTokenType.AND
                    VAR conjuncts := List<SqlExpressionContext>{}
                    FlattenAndConjuncts(logicExpr, conjuncts)
                    RETURN TryEvaluateConjunction(conjuncts, recordCount, tableAliases, indexOnly)
                ELSEIF logicExpr:Op:Type == XTokenType.OR
                    IF logicExpr:GetTableDependencies(tableAliases):Count != 1
                        RETURN NULL
                    ENDIF
                    VAR leftOr := TryEvaluateExpression(logicExpr:Left, recordCount, tableAliases, indexOnly)
                    IF leftOr == NULL
                        RETURN NULL
                    ENDIF
                    VAR rightOr := TryEvaluateExpression(logicExpr:Right, recordCount, tableAliases, indexOnly)
                    IF rightOr == NULL
                        RETURN NULL
                    ENDIF
                    leftOr:Or(rightOr)
                    RETURN leftOr
                ENDIF
                RETURN NULL
            ENDIF

            // Leave NOT to the SQL evaluator. Complementing a candidate bitmap
            // can exclude valid rows when the inner predicate was only partially evaluated.
            RETURN NULL
        CATCH AS Exception
            RETURN NULL
        END TRY

    PRIVATE STATIC METHOD FlattenAndConjuncts(expression AS SqlExpressionContext, ;
        conjuncts AS List<SqlExpressionContext>) AS VOID
        expression := UnwrapParentheses(expression)
        IF expression IS SqlLogicExpressionContext VAR logicExpr .AND. logicExpr:Op:Type == XTokenType.AND
            FlattenAndConjuncts(logicExpr:Left, conjuncts)
            FlattenAndConjuncts(logicExpr:Right, conjuncts)
            RETURN
        ENDIF
        conjuncts:Add(expression)
        RETURN

    PRIVATE STATIC METHOD TryEvaluateConjunction(conjuncts AS IList<SqlExpressionContext>, ;
        recordCount AS LONG, tableAliases AS Dictionary<STRING, STRING>, indexOnly AS LOGIC) AS RecordBitmap
        IF conjuncts == NULL .OR. conjuncts:Count == 0
            RETURN NULL
        ENDIF
        IF conjuncts:Count == 1
            RETURN TryEvaluateExpression(conjuncts[0], recordCount, tableAliases, indexOnly)
        ENDIF

        // Group same-field range comparisons (<, <=, >, >=) so pairs like
        // (Score >= 1500 AND Score <= 1550) execute a single O(log N + K)
        // bounded range scan instead of two full-tail O(N) scans.
        VAR rangeGroups := Dictionary<STRING, List<INT>>{StringComparer.OrdinalIgnoreCase}
        VAR rangeInfos := Dictionary<INT, SimpleComparisonInfo>{}
        VAR rangeValues := Dictionary<INT, OBJECT>{}
        FOR LOCAL i := 0 AS INT TO conjuncts:Count - 1
            LOCAL unwrapped := UnwrapParentheses(conjuncts[i]) AS SqlExpressionContext
            IF unwrapped IS SqlCompareExpressionContext VAR compareExpr
                LOCAL info AS SimpleComparisonInfo
                IF TryExtractSimpleComparison(compareExpr, tableAliases, OUT info) .AND. ;
                   IsRangeOperator(info:NormalizedOperator) .AND. ;
                   info:FieldExpression IS SqlNameExpressionContext .AND. ;
                   !String.IsNullOrEmpty(info:FieldName)
                    VAR val := TryEvaluateIndexInvariant(info:InvariantExpression)
                    IF val != NULL
                        LOCAL key := info:TableName + "|" + info:FieldName AS STRING
                        LOCAL group AS List<INT>
                        IF !rangeGroups:TryGetValue(key, OUT group)
                            group := List<INT>{}
                            rangeGroups[key] := group
                        ENDIF
                        group:Add(i)
                        rangeInfos[i] := info
                        rangeValues[i] := val
                    ENDIF
                ENDIF
            ENDIF
        NEXT

        LOCAL consumed := LOGIC[]{conjuncts:Count} AS LOGIC[]
        LOCAL combinedBitmap := NULL AS RecordBitmap
        LOCAL combinedTable := NULL AS STRING

        FOREACH VAR groupEntry IN rangeGroups
            VAR indices := groupEntry:Value
            IF indices:Count < 2
                LOOP
            ENDIF
            LOCAL bounds AS SqlRangeBounds
            IF !TryBuildMergedRangeBounds(indices, rangeInfos, rangeValues, OUT bounds)
                LOOP
            ENDIF
            VAR boundedBitmap := EvaluateRangeBoundsWithIndex(bounds, recordCount)
            IF boundedBitmap == NULL
                LOOP
            ENDIF
            IF combinedTable == NULL
                combinedTable := bounds:TableName
            ELSEIF !String.Equals(combinedTable, bounds:TableName, StringComparison.OrdinalIgnoreCase)
                RETURN NULL
            ENDIF
            IF combinedBitmap == NULL
                combinedBitmap := boundedBitmap
            ELSE
                combinedBitmap:And(boundedBitmap)
            ENDIF
            FOREACH VAR idx IN indices
                consumed[idx + 1] := TRUE
            NEXT
        NEXT

        FOR LOCAL i := 0 AS INT TO conjuncts:Count - 1
            IF consumed[i + 1]
                LOOP
            ENDIF
            VAR expr := conjuncts[i]
            VAR deps := expr:GetTableDependencies(tableAliases)
            IF deps:Count != 1
                LOOP
            ENDIF
            VAR bitmap := TryEvaluateExpression(expr, recordCount, tableAliases, indexOnly)
            IF bitmap == NULL
                LOOP
            ENDIF
            IF combinedTable == NULL
                combinedTable := deps[0]
            ELSEIF !String.Equals(combinedTable, deps[0], StringComparison.OrdinalIgnoreCase)
                RETURN NULL
            ENDIF
            IF combinedBitmap == NULL
                combinedBitmap := bitmap
            ELSE
                combinedBitmap:And(bitmap)
            ENDIF
        NEXT

        RETURN combinedBitmap

    PRIVATE STATIC METHOD IsRangeOperator(op AS XTokenType) AS LOGIC
        RETURN op == XTokenType.LT .OR. op == XTokenType.LTE .OR. ;
               op == XTokenType.GT .OR. op == XTokenType.GTE

    PRIVATE STATIC METHOD TryBuildMergedRangeBounds(indices AS List<INT>, ;
        rangeInfos AS Dictionary<INT, SimpleComparisonInfo>, ;
        rangeValues AS Dictionary<INT, OBJECT>, bounds OUT SqlRangeBounds) AS LOGIC
        bounds := NULL
        VAR firstInfo := rangeInfos[indices[0]]
        VAR merged := SqlRangeBounds{}
        merged:TableName := firstInfo:TableName
        merged:FieldName := firstInfo:FieldName

        FOREACH VAR idx IN indices
            VAR info := rangeInfos[idx]
            VAR val := rangeValues[idx]
            LOCAL op := info:NormalizedOperator AS XTokenType
            IF op == XTokenType.GT .OR. op == XTokenType.GTE
                LOCAL isInc := (op == XTokenType.GTE) AS LOGIC
                IF !merged:HasLower
                    merged:HasLower := TRUE
                    merged:LowerValue := val
                    merged:LowerInclusive := isInc
                ELSE
                    LOCAL cmp AS INT
                    IF !TryCompareInvariantValues(merged:LowerValue, val, OUT cmp)
                        RETURN FALSE
                    ENDIF
                    IF cmp < 0
                        merged:LowerValue := val
                        merged:LowerInclusive := isInc
                    ELSEIF cmp == 0
                        merged:LowerInclusive := merged:LowerInclusive .AND. isInc
                    ENDIF
                ENDIF
            ELSEIF op == XTokenType.LT .OR. op == XTokenType.LTE
                LOCAL isInc := (op == XTokenType.LTE) AS LOGIC
                IF !merged:HasUpper
                    merged:HasUpper := TRUE
                    merged:UpperValue := val
                    merged:UpperInclusive := isInc
                ELSE
                    LOCAL cmp AS INT
                    IF !TryCompareInvariantValues(merged:UpperValue, val, OUT cmp)
                        RETURN FALSE
                    ENDIF
                    IF cmp > 0
                        merged:UpperValue := val
                        merged:UpperInclusive := isInc
                    ELSEIF cmp == 0
                        merged:UpperInclusive := merged:UpperInclusive .AND. isInc
                    ENDIF
                ENDIF
            ENDIF
        NEXT

        IF !merged:HasLower .AND. !merged:HasUpper
            RETURN FALSE
        ENDIF
        bounds := merged
        RETURN TRUE

    INTERNAL STATIC METHOD TryExtractSimpleComparison(compareExpr AS SqlCompareExpressionContext, ;
        tableAliases AS Dictionary<STRING, STRING>, info OUT SimpleComparisonInfo) AS LOGIC
        info := NULL
        LOCAL leftDeps := compareExpr:Left:GetTableDependencies(tableAliases) AS IList<STRING>
        LOCAL rightDeps := compareExpr:Right:GetTableDependencies(tableAliases) AS IList<STRING>

        LOCAL fieldExpr := NULL AS SqlExpressionContext
        LOCAL invariantExpr := NULL AS SqlExpressionContext
        LOCAL fieldDeps := NULL AS IList<STRING>
        LOCAL fieldOnRight := FALSE AS LOGIC

        IF leftDeps:Count == 0 .AND. rightDeps:Count > 0 .AND. IsInvariantExpression(compareExpr:Left)
            fieldExpr := compareExpr:Right
            invariantExpr := compareExpr:Left
            fieldDeps := rightDeps
            fieldOnRight := TRUE
        ELSEIF rightDeps:Count == 0 .AND. leftDeps:Count > 0 .AND. IsInvariantExpression(compareExpr:Right)
            fieldExpr := compareExpr:Left
            invariantExpr := compareExpr:Right
            fieldDeps := leftDeps
        ELSE
            RETURN FALSE
        ENDIF

        // Only single-table comparisons are eligible for bitmap optimization.
        LOCAL tableName := fieldDeps[0] AS STRING
        FOR LOCAL depIndex := 1 AS INT TO fieldDeps:Count - 1
            IF !String.Equals(fieldDeps[depIndex], tableName, StringComparison.OrdinalIgnoreCase)
                RETURN FALSE
            ENDIF
        NEXT
        IF String.IsNullOrEmpty(tableName)
            RETURN FALSE
        ENDIF

        LOCAL normalizedOp := compareExpr:Op:Type AS XTokenType
        IF fieldOnRight
            SWITCH normalizedOp
            CASE XTokenType.LT;  normalizedOp := XTokenType.GT
            CASE XTokenType.GT;  normalizedOp := XTokenType.LT
            CASE XTokenType.LTE; normalizedOp := XTokenType.GTE
            CASE XTokenType.GTE; normalizedOp := XTokenType.LTE
            END SWITCH
        ENDIF

        LOCAL unwrappedField := UnwrapParentheses(fieldExpr) AS SqlExpressionContext
        LOCAL fieldName AS STRING
        IF unwrappedField IS SqlNameExpressionContext VAR nameExpression
            fieldName := nameExpression:Name
            fieldExpr := unwrappedField
        ELSE
            fieldName := fieldExpr:ToString()
        ENDIF

        info := SimpleComparisonInfo{}
        info:TableName := tableName
        info:FieldExpression := fieldExpr
        info:FieldName := fieldName
        info:InvariantExpression := invariantExpr
        info:NormalizedOperator := normalizedOp
        info:FieldOnRight := fieldOnRight
        RETURN TRUE

    PRIVATE STATIC METHOD EvaluateCompareExpression(compareExpr AS SqlCompareExpressionContext, ;
        recordCount AS LONG, tableAliases AS Dictionary<STRING, STRING>, indexOnly AS LOGIC) AS RecordBitmap
        LOCAL comparison AS SimpleComparisonInfo
        IF !TryExtractSimpleComparison(compareExpr, tableAliases, OUT comparison)
            RETURN NULL
        ENDIF

        LOCAL tableName := comparison:TableName AS STRING
        LOCAL scope AS SqlOptimizerWorkAreaScope
        IF !SqlOptimizerWorkAreaScope.TryEnter(tableName, OUT scope)
            RETURN NULL
        ENDIF

        TRY
            // Check if any open index tag is eligible for Rushmore optimization.
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount > 0
                TRY
                    VAR bitmap := EvaluateWithIndex(comparison, recordCount, scope:SavedOrder)
                    IF bitmap != NULL
                        RETURN bitmap
                    ENDIF
                CATCH AS Exception
                    // If index-based evaluation fails, fall through safely.
                    NOP
                END TRY
            ENDIF

            // Single-table callers pass indexOnly=TRUE to avoid performing a
            // redundant full-table DbSetFilter scan when no index tag matches.
            IF indexOnly
                RETURN NULL
            ENDIF

            LOCAL opSymbol := "" AS STRING
            SWITCH comparison:NormalizedOperator
            CASE XTokenType.EQ
                opSymbol := "="
            CASE XTokenType.EEQ
                opSymbol := "=="
            CASE XTokenType.NEQ
            CASE XTokenType.POUND
                opSymbol := "<>"
            CASE XTokenType.LT
                opSymbol := "<"
            CASE XTokenType.GT
                opSymbol := ">"
            CASE XTokenType.LTE
                opSymbol := "<="
            CASE XTokenType.GTE
                opSymbol := ">="
            OTHERWISE
                RETURN NULL
            END SWITCH

            // Format invariant value safely using invariant X#/VFP literal syntax.
            LOCAL macroValue := "" AS STRING
            TRY
                VAR cb := MCompile(comparison:InvariantExpression:ToString())
                IF cb != NULL
                    LOCAL val := (USUAL)cb:Eval(NULL) AS USUAL
                    IF !IsNil(val) .AND. !val:IsNull
                        VAR sb := System.Text.StringBuilder{}
                        SqlExpressionContext.AppendLiteralValue(sb, val)
                        macroValue := sb:ToString()
                    ENDIF
                ENDIF
            CATCH AS Exception
                macroValue := comparison:InvariantExpression:ToResolvedString(tableAliases)
            END TRY
            IF String.IsNullOrEmpty(macroValue)
                RETURN NULL
            ENDIF

            LOCAL filterExpr := comparison:FieldName + " " + opSymbol + " " + macroValue AS STRING

            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount

            // Apply filter and scan records
            DbSetFilter(NULL)
            (tableName)->DbSetFilter(filterExpr)
            (tableName)->DbGoTop()

            DO WHILE !(tableName)->Eof()
                VAR recNo := (LONG)(tableName)->RecNo()
                result:SetMatchState(recNo, RecordBitmap.RecordMatchState.Match)
                (tableName)->DbSkip(1)
            ENDDO

            RETURN result
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD EvaluateWithIndex(comparison AS SimpleComparisonInfo, recordCount AS LONG, ;
        savedOrder AS LONG) AS RecordBitmap
        LOCAL opText := comparison:NormalizedOperator AS XTokenType
        IF opText != XTokenType.EQ .AND. opText != XTokenType.EEQ .AND. ;
           opText != XTokenType.LT .AND. opText != XTokenType.LTE .AND. ;
           opText != XTokenType.GT .AND. opText != XTokenType.GTE
            RETURN NULL
        ENDIF
        IF !(comparison:FieldExpression IS SqlNameExpressionContext) .OR. String.IsNullOrEmpty(comparison:FieldName)
            RETURN NULL
        ENDIF

        LOCAL invariantValue := TryEvaluateIndexInvariant(comparison:InvariantExpression) AS OBJECT
        IF invariantValue == NULL
            RETURN NULL
        ENDIF

        LOCAL meta AS SqlIndexFieldMetadata
        IF !TryGetIndexFieldMetadata(comparison:FieldName, OUT meta)
            RETURN NULL
        ENDIF

        // Rushmore multi-tag discovery: find any open non-unique, non-custom,
        // unfiltered, unscoped index tag on this field (preferring the active order).
        LOCAL tableName := comparison:TableName AS STRING
        LOCAL tagOrder := SqlIndexHelper.FindSimpleFieldOrder(tableName, comparison:FieldName, FALSE) AS LONG
        IF tagOrder <= 0
            RETURN NULL
        ENDIF

        LOCAL effectiveInclusive := (opText == XTokenType.LTE .OR. opText == XTokenType.GTE) AS LOGIC
        LOCAL normalizedKey AS OBJECT
        VAR keyStatus := TryPrepareSeekValue(meta, invariantValue, opText, tagOrder, ;
            OUT normalizedKey, REF effectiveInclusive)
        IF keyStatus == SqlSeekValueStatus.Unsupported
            RETURN NULL
        ENDIF

        IF tagOrder != savedOrder
            DbSetOrder(tagOrder)
        ENDIF
        IF !SqlIndexHelper.HasCompleteKeyCoverage(tagOrder, recordCount)
            RETURN NULL
        ENDIF

        LOCAL result := RecordBitmap{} AS RecordBitmap
        result:Length := recordCount

        IF keyStatus == SqlSeekValueStatus.Impossible
            RETURN result
        ENDIF

        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)

        IF opText == XTokenType.EQ .OR. opText == XTokenType.EEQ
            // Collect duplicate run via physical RecNo so bitmaps from different
            // index orders compose cleanly.
            IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(normalizedKey, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                comparison:FieldName)
                RETURN NULL
            ENDIF
            RETURN result
        ENDIF

        LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagOrder) AS LOGIC
        LOCAL hasLower := (opText == XTokenType.GT .OR. opText == XTokenType.GTE) AS LOGIC
        LOCAL hasUpper := (opText == XTokenType.LT .OR. opText == XTokenType.LTE) AS LOGIC
        LOCAL scanned AS LONG
        IF !SqlIndexHelper.TryCollectRangeRecNos( ;
            hasLower, IIF(hasLower, normalizedKey, NULL), IIF(hasLower, effectiveInclusive, FALSE), ;
            hasUpper, IIF(hasUpper, normalizedKey, NULL), IIF(hasUpper, effectiveInclusive, FALSE), ;
            descending, meta:FieldPosition, recordCount, NULL, ;
            { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
            OUT scanned)
            RETURN NULL
        ENDIF
        System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
        RETURN result

    PRIVATE STATIC METHOD EvaluateBetweenExpression(betweenExpr AS SqlBetweenExpressionContext, ;
        recordCount AS LONG, tableAliases AS Dictionary<STRING, STRING>) AS RecordBitmap
        IF betweenExpr == NULL .OR. betweenExpr:IsNegated .OR. ;
           betweenExpr:ValueExpression == NULL .OR. ;
           betweenExpr:LowerExpression == NULL .OR. betweenExpr:UpperExpression == NULL
            RETURN NULL
        ENDIF
        LOCAL tableName AS STRING
        LOCAL fieldName AS STRING
        IF !TryExtractSingleTableField(betweenExpr:ValueExpression, tableAliases, OUT tableName, OUT fieldName)
            RETURN NULL
        ENDIF
        VAR lowerValue := TryEvaluateIndexInvariant(betweenExpr:LowerExpression)
        VAR upperValue := TryEvaluateIndexInvariant(betweenExpr:UpperExpression)
        IF lowerValue == NULL .OR. upperValue == NULL
            RETURN NULL
        ENDIF

        VAR bounds := SqlRangeBounds{}
        bounds:TableName := tableName
        bounds:FieldName := fieldName
        bounds:HasLower := TRUE
        bounds:LowerValue := lowerValue
        bounds:LowerInclusive := TRUE
        bounds:HasUpper := TRUE
        bounds:UpperValue := upperValue
        bounds:UpperInclusive := TRUE
        RETURN EvaluateRangeBoundsWithIndex(bounds, recordCount)

    PRIVATE STATIC METHOD EvaluateRangeBoundsWithIndex(bounds AS SqlRangeBounds, recordCount AS LONG) AS RecordBitmap
        IF bounds == NULL .OR. (!bounds:HasLower .AND. !bounds:HasUpper)
            RETURN NULL
        ENDIF

        LOCAL scope AS SqlOptimizerWorkAreaScope
        IF !SqlOptimizerWorkAreaScope.TryEnter(bounds:TableName, OUT scope)
            RETURN NULL
        ENDIF

        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            LOCAL meta AS SqlIndexFieldMetadata
            IF !TryGetIndexFieldMetadata(bounds:FieldName, OUT meta)
                RETURN NULL
            ENDIF
            LOCAL tagOrder := SqlIndexHelper.FindSimpleFieldOrder(bounds:TableName, bounds:FieldName, FALSE) AS LONG
            IF tagOrder <= 0
                RETURN NULL
            ENDIF

            LOCAL lowerKey := NULL AS OBJECT
            LOCAL lowerInc := bounds:LowerInclusive AS LOGIC
            IF bounds:HasLower
                LOCAL lowerOp := IIF(bounds:LowerInclusive, XTokenType.GTE, XTokenType.GT) AS XTokenType
                VAR lowerStatus := TryPrepareSeekValue(meta, bounds:LowerValue, lowerOp, tagOrder, ;
                    OUT lowerKey, REF lowerInc)
                IF lowerStatus != SqlSeekValueStatus.Valid
                    RETURN NULL
                ENDIF
            ENDIF

            LOCAL upperKey := NULL AS OBJECT
            LOCAL upperInc := bounds:UpperInclusive AS LOGIC
            IF bounds:HasUpper
                LOCAL upperOp := IIF(bounds:UpperInclusive, XTokenType.LTE, XTokenType.LT) AS XTokenType
                VAR upperStatus := TryPrepareSeekValue(meta, bounds:UpperValue, upperOp, tagOrder, ;
                    OUT upperKey, REF upperInc)
                IF upperStatus != SqlSeekValueStatus.Valid
                    RETURN NULL
                ENDIF
            ENDIF

            IF tagOrder != scope:SavedOrder
                DbSetOrder(tagOrder)
            ENDIF
            IF !SqlIndexHelper.HasCompleteKeyCoverage(tagOrder, recordCount)
                RETURN NULL
            ENDIF

            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount

            IF bounds:HasLower .AND. bounds:HasUpper
                LOCAL boundCmp AS INT
                IF !TryCompareNormalizedKeys(meta:FieldType, lowerKey, upperKey, OUT boundCmp)
                    RETURN NULL
                ENDIF
                IF boundCmp > 0 .OR. (boundCmp == 0 .AND. (!lowerInc .OR. !upperInc))
                    // Contradictory or inverted range (e.g. BETWEEN 50 AND 10): 0 matches.
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
                    RETURN result
                ENDIF
                IF boundCmp == 0 .AND. lowerInc .AND. upperInc
                    // Degenerate point range (e.g. BETWEEN 20 AND 20): direct equality seek.
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
                    IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(lowerKey, recordCount, ;
                        { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                        bounds:FieldName)
                        RETURN NULL
                    ENDIF
                    RETURN result
                ENDIF
            ENDIF

            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagOrder) AS LOGIC
            LOCAL fieldType := meta:FieldType AS STRING
            LOCAL compareFunc := BuildFieldToBoundComparer(fieldType) AS Func<USUAL, OBJECT, INT>
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            IF bounds:HasLower .AND. bounds:HasUpper
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
            ENDIF

            LOCAL scanned AS LONG
            IF !SqlIndexHelper.TryCollectRangeRecNos( ;
                bounds:HasLower, lowerKey, lowerInc, ;
                bounds:HasUpper, upperKey, upperInc, ;
                descending, meta:FieldPosition, recordCount, compareFunc, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                OUT scanned)
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
            RETURN result
        CATCH AS Exception
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD EvaluateInListExpression(inExpr AS SqlInListExpressionContext, ;
        recordCount AS LONG, tableAliases AS Dictionary<STRING, STRING>) AS RecordBitmap
        IF inExpr == NULL .OR. inExpr:IsNegated .OR. ;
           inExpr:ValueExpression == NULL .OR. inExpr:Items == NULL .OR. inExpr:Items:Count == 0
            RETURN NULL
        ENDIF

        LOCAL tableName AS STRING
        LOCAL fieldName AS STRING
        IF !TryExtractSingleTableField(inExpr:ValueExpression, tableAliases, OUT tableName, OUT fieldName)
            RETURN NULL
        ENDIF

        VAR rawValues := List<OBJECT>{inExpr:Items:Count}
        FOREACH VAR item IN inExpr:Items
            LOCAL unwrapped := UnwrapParentheses(item) AS SqlExpressionContext
            IF unwrapped IS SqlLiteralExpressionContext VAR literal .AND. ;
               literal:Token != NULL .AND. literal:Token:Type == XTokenType.NULL
                // Positive IN ignores NULL list entries (x = NULL is UNKNOWN, never TRUE).
                LOOP
            ENDIF
            VAR evaluated := TryEvaluateIndexInvariant(unwrapped)
            IF evaluated == NULL
                RETURN NULL
            ENDIF
            rawValues:Add(evaluated)
        NEXT

        LOCAL scope AS SqlOptimizerWorkAreaScope
        IF !SqlOptimizerWorkAreaScope.TryEnter(tableName, OUT scope)
            RETURN NULL
        ENDIF

        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            LOCAL meta AS SqlIndexFieldMetadata
            IF !TryGetIndexFieldMetadata(fieldName, OUT meta)
                RETURN NULL
            ENDIF
            LOCAL tagOrder := SqlIndexHelper.FindSimpleFieldOrder(tableName, fieldName, FALSE) AS LONG
            IF tagOrder <= 0
                RETURN NULL
            ENDIF

            VAR uniqueSeekKeys := List<OBJECT>{rawValues:Count}
            VAR seenCanonical := HashSet<OBJECT>{}
            FOREACH VAR rawVal IN rawValues
                LOCAL unusedInclusive := FALSE AS LOGIC
                LOCAL normalizedKey AS OBJECT
                VAR status := TryPrepareSeekValue(meta, rawVal, XTokenType.EQ, tagOrder, ;
                    OUT normalizedKey, REF unusedInclusive)
                IF status == SqlSeekValueStatus.Unsupported
                    RETURN NULL
                ELSEIF status == SqlSeekValueStatus.Impossible
                    LOOP
                ENDIF
                VAR canonicalKey := BuildCanonicalDedupeKey(meta:FieldType, normalizedKey)
                IF seenCanonical:Add(canonicalKey)
                    uniqueSeekKeys:Add(normalizedKey)
                ENDIF
            NEXT

            IF tagOrder != scope:SavedOrder
                DbSetOrder(tagOrder)
            ENDIF
            IF !SqlIndexHelper.HasCompleteKeyCoverage(tagOrder, recordCount)
                RETURN NULL
            ENDIF

            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount

            FOREACH VAR seekKey IN uniqueSeekKeys
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
                IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(seekKey, recordCount, ;
                    { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                    fieldName)
                    RETURN NULL
                ENDIF
            NEXT

            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.InListSeeks)
            RETURN result
        CATCH AS Exception
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD EvaluateLikeExpression(likeExpr AS SqlLikeExpressionContext, ;
        recordCount AS LONG, tableAliases AS Dictionary<STRING, STRING>) AS RecordBitmap
        IF likeExpr == NULL .OR. likeExpr:IsNegated .OR. ;
           likeExpr:ValueExpression == NULL .OR. likeExpr:PatternExpression == NULL
            RETURN NULL
        ENDIF

        LOCAL tableName AS STRING
        LOCAL fieldName AS STRING
        IF !TryExtractSingleTableField(likeExpr:ValueExpression, tableAliases, OUT tableName, OUT fieldName)
            RETURN NULL
        ENDIF

        VAR patternObj := TryEvaluateIndexInvariant(likeExpr:PatternExpression)
        IF !(patternObj IS STRING VAR pattern)
            RETURN NULL
        ENDIF
        LOCAL prefix AS STRING
        IF !TryExtractLikePrefix(pattern, OUT prefix) .OR. !IsPrintableAscii(prefix)
            RETURN NULL
        ENDIF

        LOCAL scope AS SqlOptimizerWorkAreaScope
        IF !SqlOptimizerWorkAreaScope.TryEnter(tableName, OUT scope)
            RETURN NULL
        ENDIF

        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            LOCAL meta AS SqlIndexFieldMetadata
            IF !TryGetIndexFieldMetadata(fieldName, OUT meta)
                RETURN NULL
            ENDIF
            IF meta:FieldType != "C" .OR. meta:NullableField .OR. meta:BinaryField
                RETURN NULL
            ENDIF

            LOCAL tagOrder := SqlIndexHelper.FindSimpleFieldOrder(tableName, fieldName, FALSE) AS LONG
            IF tagOrder <= 0 .OR. !SqlIndexHelper.IsMachineTagCollation(tagOrder)
                RETURN NULL
            ENDIF

            IF tagOrder != scope:SavedOrder
                DbSetOrder(tagOrder)
            ENDIF
            IF !SqlIndexHelper.HasCompleteKeyCoverage(tagOrder, recordCount)
                RETURN NULL
            ENDIF

            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount

            IF prefix:Length > meta:FieldLength
                // A fixed-width C(FieldLength) column can never start with a longer prefix.
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.LikePrefixSeeks)
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
                RETURN result
            ENDIF

            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.LikePrefixSeeks)
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)

            IF prefix:Length == meta:FieldLength
                IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(prefix, recordCount, ;
                    { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                    fieldName)
                    RETURN NULL
                ENDIF
                RETURN result
            ENDIF

            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagOrder) AS LOGIC
            LOCAL scanned AS LONG
            IF !SqlIndexHelper.TryCollectPrefixRangeRecNos(prefix, meta:FieldLength, ;
                descending, meta:FieldPosition, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                OUT scanned)
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
            RETURN result
        CATCH AS Exception
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD TryExtractSingleTableField(expression AS SqlExpressionContext, ;
        tableAliases AS Dictionary<STRING, STRING>, tableName OUT STRING, fieldName OUT STRING) AS LOGIC
        tableName := NULL
        fieldName := NULL
        LOCAL unwrapped := UnwrapParentheses(expression) AS SqlExpressionContext
        IF !(unwrapped IS SqlNameExpressionContext VAR nameExpr) .OR. String.IsNullOrEmpty(nameExpr:Name)
            RETURN FALSE
        ENDIF
        VAR deps := nameExpr:GetTableDependencies(tableAliases)
        IF deps:Count != 1 .OR. String.IsNullOrEmpty(deps[0])
            RETURN FALSE
        ENDIF
        tableName := deps[0]
        fieldName := nameExpr:Name
        RETURN TRUE

    PRIVATE STATIC METHOD TryGetIndexFieldMetadata(fieldName AS STRING, meta OUT SqlIndexFieldMetadata) AS LOGIC
        meta := NULL
        LOCAL fieldPos := (INT)FieldPos(fieldName) AS INT
        IF fieldPos <= 0
            RETURN FALSE
        ENDIF
        LOCAL descriptor := (STRING)DbFieldInfo(DBS_TYPE, fieldPos) AS STRING
        IF String.IsNullOrEmpty(descriptor)
            RETURN FALSE
        ENDIF
        descriptor := descriptor:ToUpperInvariant()
        LOCAL baseType AS STRING
        IF descriptor:Length == 1
            baseType := descriptor
        ELSEIF descriptor:Length >= 3 .AND. descriptor[1] == c':'
            baseType := descriptor:Substring(0, 1)
        ELSE
            RETURN FALSE
        ENDIF
        LOCAL flags := (LONG)DbFieldInfo(DBS_FLAGS, fieldPos) AS LONG
        LOCAL fieldLength := (INT)DbFieldInfo(DBS_LEN, fieldPos) AS INT
        meta := SqlIndexFieldMetadata{}
        meta:FieldName := fieldName
        meta:FieldPosition := fieldPos
        meta:FieldType := baseType
        meta:FieldLength := fieldLength
        meta:Flags := flags
        meta:NullableField := (flags & (LONG)DBFFieldFlags.Nullable) != 0
        meta:BinaryField := (flags & (LONG)DBFFieldFlags.Binary) != 0
        RETURN TRUE

    PRIVATE STATIC METHOD TryPrepareSeekValue(meta AS SqlIndexFieldMetadata, rawValue AS OBJECT, ;
        op AS XTokenType, tagOrder AS LONG, normalizedKey OUT OBJECT, ;
        effectiveInclusive REF LOGIC) AS SqlSeekValueStatus
        normalizedKey := NULL
        IF meta == NULL .OR. rawValue == NULL
            RETURN SqlSeekValueStatus.Unsupported
        ENDIF

        SWITCH meta:FieldType
        CASE "I"
            // Both nullable and non-nullable 4-byte integer tags encode a 4-byte integer.
            // Reject fractional/non-LONG values so Convert.ToInt32 rounding never shifts boundaries.
            IF meta:FieldLength != 4 .OR. !(rawValue IS LONG)
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            normalizedKey := rawValue
            RETURN SqlSeekValueStatus.Valid

        CASE "N"
        CASE "B"
        CASE "F"
            IF RuntimeState.FloatDelta != 0 .OR. !IsNumericSeekObject(rawValue)
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            // CDX distinguishes the two IEEE zero encodings (+0.0 / -0.0).
            IF Convert.ToDouble(rawValue) == 0
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            normalizedKey := rawValue
            RETURN SqlSeekValueStatus.Valid

        CASE "D"
            IF rawValue IS IDate VAR dateVal
                IF dateVal:IsEmpty
                    RETURN SqlSeekValueStatus.Unsupported
                ENDIF
                normalizedKey := rawValue
                RETURN SqlSeekValueStatus.Valid
            ELSEIF rawValue IS DateTime VAR dtVal
                IF dtVal == DateTime.MinValue .OR. dtVal:TimeOfDay != TimeSpan.Zero
                    RETURN SqlSeekValueStatus.Unsupported
                ENDIF
                normalizedKey := rawValue
                RETURN SqlSeekValueStatus.Valid
            ENDIF
            RETURN SqlSeekValueStatus.Unsupported

        CASE "C"
            IF meta:NullableField .OR. meta:BinaryField .OR. ;
               !SqlIndexHelper.IsMachineTagCollation(tagOrder) .OR. ;
               !(rawValue IS STRING VAR text) .OR. !IsPrintableAscii(text)
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            IF op == XTokenType.EEQ
                IF text:Length != meta:FieldLength
                    RETURN SqlSeekValueStatus.Impossible
                ENDIF
                normalizedKey := text
                RETURN SqlSeekValueStatus.Valid
            ENDIF
            LOCAL ansiOn := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
            IF op == XTokenType.EQ
                IF ansiOn
                    IF text:Length < meta:FieldLength
                        normalizedKey := text:PadRight(meta:FieldLength, c' ')
                        RETURN SqlSeekValueStatus.Valid
                    ELSEIF text:Length > meta:FieldLength
                        FOR LOCAL i := meta:FieldLength AS INT TO text:Length - 1
                            IF text[i] != c' '
                                RETURN SqlSeekValueStatus.Impossible
                            ENDIF
                        NEXT
                        normalizedKey := text:Substring(0, meta:FieldLength)
                        RETURN SqlSeekValueStatus.Valid
                    ENDIF
                    normalizedKey := text
                    RETURN SqlSeekValueStatus.Valid
                ELSE
                    // Under SET ANSI OFF, col = '' matches every non-NULL row.
                    IF text:Length == 0
                        RETURN SqlSeekValueStatus.Unsupported
                    ENDIF
                    IF text:Length > meta:FieldLength
                        normalizedKey := text:Substring(0, meta:FieldLength)
                    ELSE
                        normalizedKey := text
                    ENDIF
                    RETURN SqlSeekValueStatus.Valid
                ENDIF
            ENDIF
            // Range operators (<, <=, >, >=) on fixed-width C columns.
            IF text:Length > meta:FieldLength
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            IF ansiOn
                normalizedKey := text:PadRight(meta:FieldLength, c' ')
                RETURN SqlSeekValueStatus.Valid
            ENDIF
            // Under SET ANSI OFF, widen to sound full-width bounds; ThreeValueWhere rechecks exact boundaries.
            IF op == XTokenType.GT .OR. op == XTokenType.GTE
                normalizedKey := text:PadRight(meta:FieldLength, c'\0')
                effectiveInclusive := TRUE
                RETURN SqlSeekValueStatus.Valid
            ELSEIF op == XTokenType.LT .OR. op == XTokenType.LTE
                normalizedKey := text:PadRight(meta:FieldLength, c' ')
                effectiveInclusive := TRUE
                RETURN SqlSeekValueStatus.Valid
            ENDIF
            RETURN SqlSeekValueStatus.Unsupported

        OTHERWISE
            // Leave T (DateTime drops time in CdxTag._ToString), Y, L, V, M to the SQL evaluator.
            RETURN SqlSeekValueStatus.Unsupported
        END SWITCH

    PRIVATE STATIC METHOD TryExtractLikePrefix(pattern AS STRING, prefix OUT STRING) AS LOGIC
        prefix := ""
        IF String.IsNullOrEmpty(pattern)
            RETURN FALSE
        ENDIF
        LOCAL wildcardPos := pattern:IndexOfAny(<CHAR>{c'%', c'_'}) AS INT
        IF wildcardPos == 0
            RETURN FALSE
        ENDIF
        prefix := IIF(wildcardPos < 0, pattern, pattern:Substring(0, wildcardPos))
        RETURN prefix:Length > 0

    PRIVATE STATIC METHOD IsNumericSeekObject(val AS OBJECT) AS LOGIC
        RETURN val IS LONG .OR. val IS INT64 .OR. val IS IFloat .OR. ;
               val IS REAL8 .OR. val IS REAL4 .OR. val IS DECIMAL .OR. ;
               val IS SHORT .OR. val IS BYTE .OR. val IS WORD .OR. val IS DWORD

    PRIVATE STATIC METHOD IsDateSeekObject(val AS OBJECT) AS LOGIC
        RETURN val IS IDate .OR. val IS DateTime

    PRIVATE STATIC METHOD ToDateKey(val AS OBJECT) AS DateTime
        IF val IS IDate VAR d
            RETURN IIF(d:IsEmpty, DateTime.MinValue, DateTime{d:Year, d:Month, d:Day})
        ELSEIF val IS DateTime VAR dt
            RETURN dt:Date
        ENDIF
        RETURN DateTime.MinValue

    PRIVATE STATIC METHOD IsPrintableAscii(text AS STRING) AS LOGIC
        FOREACH VAR ch IN text
            IF ch < c' ' .OR. ch > c'~'
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD TryCompareInvariantValues(leftVal AS OBJECT, rightVal AS OBJECT, cmp OUT INT) AS LOGIC
        cmp := 0
        IF IsNumericSeekObject(leftVal) .AND. IsNumericSeekObject(rightVal)
            cmp := Convert.ToDouble(leftVal):CompareTo(Convert.ToDouble(rightVal))
            RETURN TRUE
        ELSEIF IsDateSeekObject(leftVal) .AND. IsDateSeekObject(rightVal)
            cmp := ToDateKey(leftVal):CompareTo(ToDateKey(rightVal))
            RETURN TRUE
        ELSEIF leftVal IS STRING VAR leftStr .AND. rightVal IS STRING VAR rightStr
            IF RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
                LOCAL maxLen := Math.Max(leftStr:Length, rightStr:Length) AS INT
                cmp := String.Compare(leftStr:PadRight(maxLen, c' '), rightStr:PadRight(maxLen, c' '), StringComparison.Ordinal)
            ELSE
                cmp := String.Compare(leftStr, rightStr, StringComparison.Ordinal)
            ENDIF
            RETURN TRUE
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD TryCompareNormalizedKeys(fieldType AS STRING, leftKey AS OBJECT, ;
        rightKey AS OBJECT, cmp OUT INT) AS LOGIC
        cmp := 0
        SWITCH fieldType
        CASE "I"
            cmp := ((LONG)leftKey):CompareTo((LONG)rightKey)
            RETURN TRUE
        CASE "N"
        CASE "B"
        CASE "F"
            cmp := Convert.ToDouble(leftKey):CompareTo(Convert.ToDouble(rightKey))
            RETURN TRUE
        CASE "D"
            cmp := ToDateKey(leftKey):CompareTo(ToDateKey(rightKey))
            RETURN TRUE
        CASE "C"
            cmp := String.Compare((STRING)leftKey, (STRING)rightKey, StringComparison.Ordinal)
            RETURN TRUE
        END SWITCH
        RETURN FALSE

    PRIVATE STATIC METHOD BuildFieldToBoundComparer(fieldType AS STRING) AS Func<USUAL, OBJECT, INT>
        SWITCH fieldType
        CASE "I"
            RETURN { currentVal, boundVal => ((LONG)currentVal):CompareTo((LONG)boundVal) }
        CASE "N"
        CASE "B"
        CASE "F"
            RETURN { currentVal, boundVal => ((REAL8)currentVal):CompareTo(Convert.ToDouble(boundVal)) }
        CASE "D"
            RETURN { currentVal, boundVal => ToDateKey((OBJECT)currentVal):CompareTo(ToDateKey(boundVal)) }
        CASE "C"
            RETURN { currentVal, boundVal => String.Compare(currentVal:ToString(), (STRING)boundVal, StringComparison.Ordinal) }
        END SWITCH
        RETURN NULL

    PRIVATE STATIC METHOD BuildCanonicalDedupeKey(fieldType AS STRING, normalizedKey AS OBJECT) AS OBJECT
        SWITCH fieldType
        CASE "I"
            RETURN (LONG)normalizedKey
        CASE "N"
        CASE "B"
        CASE "F"
            RETURN Convert.ToDouble(normalizedKey)
        CASE "D"
            RETURN ToDateKey(normalizedKey)
        CASE "C"
            RETURN (STRING)normalizedKey
        END SWITCH
        RETURN normalizedKey

    PRIVATE STATIC METHOD UnwrapParentheses(expression AS SqlExpressionContext) AS SqlExpressionContext
        DO WHILE expression IS SqlParenExpressionContext VAR paren
            expression := paren:Expr
        ENDDO
        RETURN expression

    INTERNAL STATIC METHOD TryEvaluateIndexInvariant(expression AS SqlExpressionContext) AS OBJECT
        IF !IsInvariantExpression(expression)
            RETURN NULL
        ENDIF
        TRY
            VAR evaluated := Evaluate(expression:ToResolvedString(NULL))
            IF IsNil(evaluated) .OR. ((USUAL)evaluated):IsNull
                RETURN NULL
            ENDIF
            RETURN (OBJECT)evaluated
        CATCH AS Exception
            RETURN NULL
        END TRY

    PRIVATE STATIC METHOD IsInvariantExpression(expression AS SqlExpressionContext) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlLiteralExpressionContext
            RETURN TRUE
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpr
            RETURN IsInvariantExpression(parenExpr:Expr)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpr
            IF binaryExpr:Op == NULL .OR. !binaryExpr:Op:Type:IsArithmeticOperator()
                RETURN FALSE
            ENDIF
            RETURN IsInvariantExpression(binaryExpr:Left) .AND. ;
                   IsInvariantExpression(binaryExpr:Right)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpr
            RETURN prefixExpr:Op != NULL .AND. ;
                   (prefixExpr:Op:Type == XTokenType.PLUS .OR. ;
                    prefixExpr:Op:Type == XTokenType.MINUS) .AND. ;
                   IsInvariantExpression(prefixExpr:Expr)
        ENDIF
        RETURN FALSE

END CLASS

END NAMESPACE
