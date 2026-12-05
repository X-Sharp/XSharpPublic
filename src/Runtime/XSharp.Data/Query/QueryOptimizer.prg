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
    INTERNAL STATIC IndependentCrossTableOrPlans AS INT
    INTERNAL STATIC CrossTableOrCandidatePlans AS INT
    INTERNAL STATIC IndexEqualitySeeks AS INT
    INTERNAL STATIC BoundedRangeScans AS INT
    INTERNAL STATIC InListSeeks AS INT
    INTERNAL STATIC LikePrefixSeeks AS INT
    INTERNAL STATIC IndexRangeEntriesScanned AS INT
    INTERNAL STATIC ExpressionIndexSeeks AS INT
    INTERNAL STATIC CompositePrefixSeeks AS INT
    INTERNAL STATIC NullIndexScans AS INT
END CLASS

INTERNAL CLASS SqlOptimizableTarget
    INTERNAL TableName AS STRING
    INTERNAL CanonicalExpression AS STRING
    INTERNAL IsSimpleField AS LOGIC
    INTERNAL IsDeletedExpression AS LOGIC
    INTERNAL FieldName AS STRING
    INTERNAL BaseFieldName AS STRING
    INTERNAL ExpectedPrefixWidth AS INT
END CLASS

INTERNAL CLASS SimpleComparisonInfo
    INTERNAL TableName AS STRING
    INTERNAL FieldExpression AS SqlExpressionContext
    INTERNAL FieldName AS STRING
    INTERNAL Target AS SqlOptimizableTarget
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
    INTERNAL Target AS SqlOptimizableTarget
    INTERNAL HasLower AS LOGIC
    INTERNAL LowerValue AS OBJECT
    INTERNAL LowerInclusive AS LOGIC
    INTERNAL HasUpper AS LOGIC
    INTERNAL UpperValue AS OBJECT
    INTERNAL UpperInclusive AS LOGIC
END CLASS

INTERNAL CLASS SqlOptimizerWorkAreaScope
    INTERNAL TableName AS STRING
    INTERNAL TargetRdd AS IRdd
    INTERNAL SavedScope AS SqlWorkAreaScope
    INTERNAL OpenedByOptimizer AS LOGIC
    INTERNAL SavedFilterActive AS LOGIC
    INTERNAL SavedFilterBlock AS ICodeblock
    INTERNAL SavedFilterText AS STRING
    INTERNAL SavedRecordNumber AS LONG
    INTERNAL SavedOrder AS LONG

    INTERNAL STATIC METHOD TryEnter(tableName AS STRING, scope OUT SqlOptimizerWorkAreaScope) AS LOGIC
        scope := NULL
        LOCAL savedScope := SqlWorkAreaScope.Capture() AS SqlWorkAreaScope
        LOCAL openedByOptimizer := FALSE AS LOGIC
        LOCAL rdd := SqlWorkarea.TryGetRdd(tableName) AS IRdd
        IF rdd != NULL
            SqlWorkarea.SelectAreaFast(rdd:Area)
        ELSE
            IF !DbUseArea(TRUE, "DBFVFP", tableName, tableName, TRUE, FALSE)
                savedScope:Restore()
                RETURN FALSE
            ENDIF
            openedByOptimizer := TRUE
            rdd := RuntimeState.DataSession:CurrentWorkarea
            IF rdd == NULL
                savedScope:Restore()
                RETURN FALSE
            ENDIF
        ENDIF

        VAR captured := SqlOptimizerWorkAreaScope{}
        captured:TableName := tableName
        captured:TargetRdd := rdd
        captured:SavedScope := savedScope
        captured:OpenedByOptimizer := openedByOptimizer
        captured:SavedRecordNumber := (LONG)rdd:RecNo
        captured:SavedOrder := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL)
        IF rdd IS Workarea VAR workarea
            IF workarea:FilterInfo != NULL
                captured:SavedFilterActive := workarea:FilterInfo:Active
                captured:SavedFilterBlock := workarea:FilterInfo:FilterBlock
                captured:SavedFilterText := workarea:FilterInfo:FilterText
            ENDIF
        ENDIF
        // Candidate generation evaluates the SQL predicate over the full table,
        // independent of a pre-existing workarea filter. Restore in FINALLY.
        DbSetFilter(NULL)
        scope := captured
        RETURN TRUE

    INTERNAL METHOD Restore() AS VOID
        IF SELF:OpenedByOptimizer
            IF SELF:TargetRdd != NULL
                SqlWorkarea.SelectAreaFast(SELF:TargetRdd:Area)
                DbCloseArea()
            ENDIF
        ELSEIF SELF:TargetRdd != NULL
            SqlWorkarea.SelectAreaFast(SELF:TargetRdd:Area)
            IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != SELF:SavedOrder
                DbSetOrder(SELF:SavedOrder)
            ENDIF
            IF SELF:SavedFilterActive
                DbSetFilter(SELF:SavedFilterBlock, SELF:SavedFilterText)
            ELSE
                DbSetFilter(NULL)
            ENDIF
            IF SELF:SavedRecordNumber > 0
                SELF:TargetRdd:GoTo((DWORD)SELF:SavedRecordNumber)
            ENDIF
        ENDIF
        SELF:SavedScope:Restore()
        RETURN
END CLASS

PUBLIC CLASS QueryOptimizer

    /// <summary>
    /// Builds a candidate bitmap that includes every record that can satisfy the query.
    /// The caller must evaluate the complete predicate on the candidates.
    /// </summary>
    PUBLIC STATIC METHOD OptimizeQuery(query AS SqlExpressionContext, recordCount AS LONG, ;
        tableAliases AS IDictionary<STRING, STRING>, indexOnly := FALSE AS LOGIC, ;
        targetTable := NULL AS STRING) AS RecordBitmap
        VAR candidates := TryEvaluateExpression(query, recordCount, tableAliases, indexOnly, targetTable)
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
        tableAliases AS IDictionary<STRING, STRING>, ;
        tableRecordCounts AS Dictionary<STRING, LONG>, ;
        indexOnly := FALSE AS LOGIC) AS QueryOptimizationPlan

        RETURN OptimizeMultiTableQuery(query, tableAliases, tableRecordCounts, indexOnly, FALSE)

    INTERNAL STATIC METHOD OptimizeMultiTableQuery(query AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, tableRecordCounts AS Dictionary<STRING, LONG>, ;
        indexOnly AS LOGIC, allowCrossTableOr AS LOGIC) AS QueryOptimizationPlan

        VAR plan := QueryOptimizationPlan{}
        IF query != NULL
            VAR groupedConjuncts := Dictionary<STRING, List<SqlExpressionContext>>{StringComparer.OrdinalIgnoreCase}
            LOCAL disjunctions := NULL AS List<SqlExpressionContext>
            IF allowCrossTableOr
                disjunctions := List<SqlExpressionContext>{}
            ENDIF
            CollectTableConjuncts(query, tableAliases, groupedConjuncts, disjunctions)
            FOREACH VAR entry IN groupedConjuncts
                IF !tableRecordCounts:TryGetValue(entry:Key, OUT VAR recordCount)
                    LOOP
                ENDIF
                VAR candidateBitmap := TryEvaluateConjunction(entry:Value, recordCount, tableAliases, indexOnly, entry:Key)
                IF candidateBitmap == NULL
                    LOOP
                ENDIF
                plan:CandidateBitmaps[entry:Key] := candidateBitmap
            NEXT
            IF disjunctions != NULL
                LOCAL applied := FALSE AS LOGIC
                FOREACH VAR disjunction IN disjunctions
                    IF AddDisjunctionCandidates(disjunction, tableAliases, tableRecordCounts, plan)
                        applied := TRUE
                    ENDIF
                NEXT
                IF applied
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.CrossTableOrCandidatePlans)
                ENDIF
            ENDIF
        ENDIF
        RETURN plan

    INTERNAL STATIC METHOD TryBuildIndependentOrBitmaps(expression AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING, STRING>, leftTable AS STRING, rightTable AS STRING, ;
        leftCount AS LONG, rightCount AS LONG, leftBitmap OUT RecordBitmap, rightBitmap OUT RecordBitmap) AS LOGIC
        leftBitmap := NULL
        rightBitmap := NULL
        IF !(UnwrapParentheses(expression) IS SqlLogicExpressionContext VAR disjunction) .OR. ;
           disjunction:Op:Type != XTokenType.OR
            RETURN FALSE
        ENDIF

        VAR firstArm := disjunction:Left
        VAR secondArm := disjunction:Right
        VAR firstDependencies := GetEffectiveTableDependencies(firstArm, aliases)
        VAR secondDependencies := GetEffectiveTableDependencies(secondArm, aliases)
        IF firstDependencies:Count != 1 .OR. secondDependencies:Count != 1
            RETURN FALSE
        ENDIF
        IF String.Equals(firstDependencies[0], rightTable, StringComparison.OrdinalIgnoreCase)
            firstArm := disjunction:Right
            secondArm := disjunction:Left
            VAR savedDependencies := firstDependencies
            firstDependencies := secondDependencies
            secondDependencies := savedDependencies
        ENDIF
        IF !String.Equals(firstDependencies[0], leftTable, StringComparison.OrdinalIgnoreCase) .OR. ;
           !String.Equals(secondDependencies[0], rightTable, StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF

        leftBitmap := TryEvaluateExpression(firstArm, leftCount, aliases, TRUE, leftTable)
        rightBitmap := TryEvaluateExpression(secondArm, rightCount, aliases, TRUE, rightTable)
        IF leftBitmap == NULL .OR. rightBitmap == NULL
            RETURN FALSE
        ENDIF
        VAR leftMatches := leftBitmap:CountMatches()
        VAR rightMatches := rightBitmap:CountMatches()
        VAR candidatePairs := (DECIMAL)leftMatches * rightCount + (DECIMAL)(leftCount - leftMatches) * rightMatches
        RETURN candidatePairs * 2 <= (DECIMAL)leftCount * rightCount

    PRIVATE STATIC METHOD AddDisjunctionCandidates(disjunction AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, tableRecordCounts AS Dictionary<STRING, LONG>, ;
        plan AS QueryOptimizationPlan) AS LOGIC
        VAR arms := List<SqlExpressionContext>{}
        FlattenLogicalTerms(disjunction, XTokenType.OR, arms)
        VAR armConjuncts := List<Dictionary<STRING, List<SqlExpressionContext>>>{arms:Count}
        VAR sharedTables := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR arm IN arms
            VAR grouped := Dictionary<STRING, List<SqlExpressionContext>>{StringComparer.OrdinalIgnoreCase}
            CollectTableConjuncts(arm, tableAliases, grouped)
            IF armConjuncts:Count == 0
                sharedTables:UnionWith(grouped:Keys)
            ELSE
                sharedTables:IntersectWith(grouped:Keys)
            ENDIF
            IF sharedTables:Count == 0
                RETURN FALSE
            ENDIF
            armConjuncts:Add(grouped)
        NEXT

        LOCAL applied := FALSE AS LOGIC
        FOREACH VAR tableName IN sharedTables
            IF !tableRecordCounts:TryGetValue(tableName, OUT VAR recordCount)
                LOOP
            ENDIF
            LOCAL unionBitmap := NULL AS RecordBitmap
            FOREACH VAR grouped IN armConjuncts
                // Each arm needs an indexed restriction in this record domain.
                VAR bitmap := TryEvaluateConjunction(grouped[tableName], recordCount, tableAliases, TRUE, tableName)
                IF bitmap == NULL
                    unionBitmap := NULL
                    EXIT
                ENDIF
                IF unionBitmap == NULL
                    unionBitmap := bitmap
                ELSE
                    unionBitmap:Or(bitmap)
                ENDIF
                IF unionBitmap:IsAllMatch()
                    EXIT
                ENDIF
            NEXT
            IF unionBitmap == NULL .OR. unionBitmap:IsAllMatch()
                LOOP
            ENDIF
            IF plan:CandidateBitmaps:TryGetValue(tableName, OUT VAR existingBitmap)
                existingBitmap:And(unionBitmap)
            ELSE
                plan:CandidateBitmaps[tableName] := unionBitmap
            ENDIF
            applied := TRUE
        NEXT
        RETURN applied

    PRIVATE STATIC METHOD CollectTableConjuncts(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, ;
        groupedConjuncts AS Dictionary<STRING, List<SqlExpressionContext>>, ;
        disjunctions := NULL AS List<SqlExpressionContext>) AS VOID

        // Parentheses do not change which table domains a safe candidate can constrain.
        IF expression IS SqlParenExpressionContext VAR parenExpr
            CollectTableConjuncts(parenExpr:Expr, tableAliases, groupedConjuncts, disjunctions)
            RETURN
        ENDIF

        IF expression IS SqlLogicExpressionContext VAR logicExpr .AND. logicExpr:Op:Type == XTokenType.AND
            // Always split AND trees so interleaved single-table conjuncts on the same
            // table (e.g. a.X >= 10 AND b.Y = 1 AND a.X <= 20) can be grouped and
            // collapsed into a single bounded range scan.
            CollectTableConjuncts(logicExpr:Left, tableAliases, groupedConjuncts, disjunctions)
            CollectTableConjuncts(logicExpr:Right, tableAliases, groupedConjuncts, disjunctions)
            RETURN
        ENDIF

        IF disjunctions != NULL .AND. expression IS SqlLogicExpressionContext VAR disjunction .AND. ;
           disjunction:Op:Type == XTokenType.OR .AND. GetEffectiveTableDependencies(disjunction, tableAliases):Count > 1
            disjunctions:Add(disjunction)
            RETURN
        ENDIF

        IF !IsOptimizable(expression, tableAliases)
            RETURN
        ENDIF

        VAR dependencies := GetEffectiveTableDependencies(expression, tableAliases)
        IF dependencies:Count != 1
            RETURN
        ENDIF

        LOCAL tableName := dependencies[0] AS STRING
        IF !groupedConjuncts:TryGetValue(tableName, OUT VAR list)
            list := List<SqlExpressionContext>{}
            groupedConjuncts[tableName] := list
        ENDIF
        list:Add(expression)
        RETURN

    PRIVATE STATIC METHOD IsOptimizable(expression AS SqlExpressionContext, tableAliases AS IDictionary<STRING, STRING>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        // Literal, variable, or pure-function invariant expressions are evaluated once as seek keys.
        IF IsInvariantExpression(expression, tableAliases)
            RETURN TRUE
        ENDIF
        IF expression IS SqlNameExpressionContext
            RETURN GetEffectiveTableDependencies(expression, tableAliases):Count == 1
        ENDIF

        // For parenthesized expressions, check the inner expression
        IF expression IS SqlParenExpressionContext VAR parenExpr
            RETURN IsOptimizable(parenExpr:Expr, tableAliases)
        ENDIF

        // Pure supported expression targets (e.g. UPPER(col), LOWER(col), DTOS(col), LEFT(col, n), DELETED())
        IF expression IS SqlFunctionCallExpressionContext VAR fnCall
            RETURN TryExtractOptimizableTarget(fnCall, tableAliases, OUT VAR _)
        ENDIF

        // Indexed IS NULL predicate on a single-table column
        IF expression IS SqlIsNullExpressionContext VAR isNullExpr
            IF isNullExpr:IsNegated .OR. isNullExpr:Expr == NULL
                RETURN FALSE
            ENDIF
            RETURN TryExtractSingleTableField(isNullExpr:Expr, tableAliases, OUT VAR _, OUT VAR _)
        ENDIF

        // For compare expressions, check if one side is an optimizable target/column and the other is invariant
        IF expression IS SqlCompareExpressionContext VAR compExpr
            VAR leftInvariant := IsInvariantExpression(compExpr:Left, tableAliases)
            VAR rightInvariant := IsInvariantExpression(compExpr:Right, tableAliases)
            IF !(leftInvariant .OR. rightInvariant)
                RETURN FALSE
            ENDIF
            VAR leftOpt := IsOptimizable(compExpr:Left, tableAliases)
            VAR rightOpt := IsOptimizable(compExpr:Right, tableAliases)
            IF !(leftOpt .AND. rightOpt)
                RETURN FALSE
            ENDIF
            VAR valueSide := IIF(leftInvariant, compExpr:Right, compExpr:Left)
            IF TryExtractOptimizableTarget(valueSide, tableAliases, OUT VAR _)
                RETURN TRUE
            ENDIF
            VAR dependencies := GetEffectiveTableDependencies(compExpr, tableAliases)
            RETURN dependencies:Count == 1
        ENDIF

        IF expression IS SqlBetweenExpressionContext VAR betweenExpr
            IF betweenExpr:IsNegated .OR. betweenExpr:ValueExpression == NULL .OR. ;
               betweenExpr:LowerExpression == NULL .OR. betweenExpr:UpperExpression == NULL
                RETURN FALSE
            ENDIF
            RETURN TryExtractOptimizableTarget(betweenExpr:ValueExpression, tableAliases, OUT VAR betweenTarget) .AND. ;
                   !betweenTarget:IsDeletedExpression .AND. ;
                   IsInvariantExpression(betweenExpr:LowerExpression, tableAliases) .AND. ;
                   IsInvariantExpression(betweenExpr:UpperExpression, tableAliases)
        ENDIF

        IF expression IS SqlInListExpressionContext VAR inExpr
            IF inExpr:IsNegated .OR. inExpr:ValueExpression == NULL .OR. ;
               inExpr:Items == NULL .OR. inExpr:Items:Count == 0
                RETURN FALSE
            ENDIF
            IF !TryExtractOptimizableTarget(inExpr:ValueExpression, tableAliases, OUT VAR inTarget) .OR. ;
               inTarget:IsDeletedExpression
                RETURN FALSE
            ENDIF
            FOREACH VAR item IN inExpr:Items
                IF !IsInvariantExpression(item, tableAliases)
                    RETURN FALSE
                ENDIF
            NEXT
            RETURN TRUE
        ENDIF

        IF expression IS SqlLikeExpressionContext VAR likeExpr
            IF likeExpr:IsNegated .OR. likeExpr:ValueExpression == NULL .OR. likeExpr:PatternExpression == NULL
                RETURN FALSE
            ENDIF
            RETURN TryExtractOptimizableTarget(likeExpr:ValueExpression, tableAliases, OUT VAR likeTarget) .AND. ;
                   !likeTarget:IsDeletedExpression .AND. ;
                   IsInvariantExpression(likeExpr:PatternExpression, tableAliases)
        ENDIF

        IF expression IS SqlLogicExpressionContext VAR logicExpr
            VAR leftOpt := IsOptimizable(logicExpr:Left, tableAliases)
            VAR rightOpt := IsOptimizable(logicExpr:Right, tableAliases)

            IF leftOpt .AND. rightOpt
                // A single RecordBitmap indexes one table's record numbers. Combining
                // predicates is safe only when both sides share that same table domain.
                VAR dependencies := GetEffectiveTableDependencies(logicExpr, tableAliases)
                RETURN dependencies:Count == 1
            ENDIF
            RETURN FALSE
        ENDIF

        IF expression IS SqlPrefixExpressionContext VAR prefixExpr
            IF prefixExpr:Op == NULL
                RETURN FALSE
            ENDIF
            IF prefixExpr:Op:Type == XTokenType.NOT .OR. ;
               prefixExpr:Op:Type == XTokenType.EXCLAMATIONMARK .OR. ;
               prefixExpr:Op:Type == XTokenType.LOGIC_NOT
                RETURN TryExtractDeletedTarget(prefixExpr:Expr, tableAliases, OUT VAR _)
            ENDIF
            RETURN IsOptimizable(prefixExpr:Expr, tableAliases)
        ENDIF

        // Default to not optimizable
        RETURN FALSE

    PRIVATE STATIC METHOD MatchesTargetTable(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, targetTable AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(targetTable)
            RETURN TRUE
        ENDIF
        RETURN TryResolveConjunctTable(expression, tableAliases, OUT VAR resolvedTable) .AND. ;
               String.Equals(resolvedTable, targetTable, StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD TryEvaluateExpression(expression AS SqlExpressionContext, recordCount AS LONG, ;
        tableAliases AS IDictionary<STRING, STRING>, indexOnly AS LOGIC, ;
        targetTable := NULL AS STRING) AS RecordBitmap
        IF expression == NULL
            RETURN NULL
        ENDIF
        TRY
            IF expression IS SqlParenExpressionContext VAR parenExpr
                RETURN TryEvaluateExpression(parenExpr:Expr, recordCount, tableAliases, indexOnly, targetTable)
            ENDIF

            IF expression IS SqlLogicExpressionContext VAR logicExpr
                IF logicExpr:Op:Type == XTokenType.AND
                    VAR conjuncts := List<SqlExpressionContext>{}
                    FlattenLogicalTerms(logicExpr, XTokenType.AND, conjuncts)
                    RETURN TryEvaluateConjunction(conjuncts, recordCount, tableAliases, indexOnly, targetTable)
                ELSEIF logicExpr:Op:Type == XTokenType.OR
                    IF GetEffectiveTableDependencies(logicExpr, tableAliases):Count != 1 .OR. ;
                       !MatchesTargetTable(logicExpr, tableAliases, targetTable)
                        RETURN NULL
                    ENDIF
                    VAR leftOr := TryEvaluateExpression(logicExpr:Left, recordCount, tableAliases, indexOnly, targetTable)
                    IF leftOr == NULL
                        RETURN NULL
                    ENDIF
                    VAR rightOr := TryEvaluateExpression(logicExpr:Right, recordCount, tableAliases, indexOnly, targetTable)
                    IF rightOr == NULL
                        RETURN NULL
                    ENDIF
                    leftOr:Or(rightOr)
                    RETURN leftOr
                ENDIF
                RETURN NULL
            ENDIF

            IF !MatchesTargetTable(expression, tableAliases, targetTable)
                RETURN NULL
            ENDIF

            IF expression IS SqlIsNullExpressionContext VAR isNullExpr
                RETURN EvaluateIsNullExpression(isNullExpr, recordCount, tableAliases)
            ENDIF

            IF expression IS SqlFunctionCallExpressionContext VAR fnCall
                IF TryExtractDeletedTarget(fnCall, tableAliases, OUT VAR deletedTarget)
                    RETURN EvaluateDeletedExpression(deletedTarget, TRUE, recordCount)
                ENDIF
                RETURN NULL
            ENDIF

            IF expression IS SqlPrefixExpressionContext VAR prefixExpr
                IF prefixExpr:Op != NULL .AND. ;
                   (prefixExpr:Op:Type == XTokenType.NOT .OR. ;
                    prefixExpr:Op:Type == XTokenType.EXCLAMATIONMARK .OR. ;
                    prefixExpr:Op:Type == XTokenType.LOGIC_NOT)
                    IF TryExtractDeletedTarget(prefixExpr:Expr, tableAliases, OUT VAR deletedTarget)
                        RETURN EvaluateDeletedExpression(deletedTarget, FALSE, recordCount)
                    ENDIF
                ENDIF
                // Leave general NOT to the SQL evaluator. Complementing a candidate bitmap
                // can exclude valid rows when the inner predicate was only partially evaluated.
                RETURN NULL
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

            RETURN NULL
        CATCH AS Exception
            RETURN NULL
        END TRY

    PRIVATE STATIC METHOD FlattenLogicalTerms(expression AS SqlExpressionContext, operatorType AS XTokenType, ;
        terms AS List<SqlExpressionContext>) AS VOID
        expression := UnwrapParentheses(expression)
        IF expression IS SqlLogicExpressionContext VAR logicExpr .AND. logicExpr:Op:Type == operatorType
            FlattenLogicalTerms(logicExpr:Left, operatorType, terms)
            FlattenLogicalTerms(logicExpr:Right, operatorType, terms)
            RETURN
        ENDIF
        terms:Add(expression)
        RETURN

    PRIVATE STATIC METHOD TryEvaluateConjunction(conjuncts AS IList<SqlExpressionContext>, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>, indexOnly AS LOGIC, ;
        targetTable := NULL AS STRING) AS RecordBitmap
        IF conjuncts == NULL .OR. conjuncts:Count == 0
            RETURN NULL
        ENDIF
        IF conjuncts:Count == 1
            RETURN TryEvaluateExpression(conjuncts[0], recordCount, tableAliases, indexOnly, targetTable)
        ENDIF

        // Group same-target range comparisons (<, <=, >, >=) so pairs like
        // (Score >= 1500 AND Score <= 1550) or (UPPER(Name) >= 'A' AND UPPER(Name) <= 'C')
        // execute a single O(log N + K) bounded range scan instead of two full-tail O(N) scans.
        VAR rangeGroups := Dictionary<STRING, List<INT>>{StringComparer.OrdinalIgnoreCase}
        VAR rangeInfos := Dictionary<INT, SimpleComparisonInfo>{}
        VAR rangeValues := Dictionary<INT, OBJECT>{}
        FOR LOCAL i := 0 AS INT TO conjuncts:Count - 1
            LOCAL unwrapped := UnwrapParentheses(conjuncts[i]) AS SqlExpressionContext
            IF unwrapped IS SqlCompareExpressionContext VAR compareExpr
                IF TryExtractSimpleComparison(compareExpr, tableAliases, OUT VAR info) .AND. ;
                   IsRangeOperator(info:NormalizedOperator) .AND. ;
                   info:Target != NULL .AND. !info:Target:IsDeletedExpression .AND. ;
                   (String.IsNullOrEmpty(targetTable) .OR. ;
                    String.Equals(info:TableName, targetTable, StringComparison.OrdinalIgnoreCase))
                    IF TryEvaluateIndexInvariant(info:InvariantExpression, tableAliases, OUT VAR val, OUT VAR isNullVal) .AND. !isNullVal
                        LOCAL key := info:TableName + "|" + info:Target:CanonicalExpression AS STRING
                        IF !rangeGroups:TryGetValue(key, OUT VAR group)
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
            IF !TryBuildMergedRangeBounds(indices, rangeInfos, rangeValues, OUT VAR bounds)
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
            IF !TryResolveConjunctTable(expr, tableAliases, OUT VAR exprTable)
                LOOP
            ENDIF
            IF !String.IsNullOrEmpty(targetTable) .AND. ;
               !String.Equals(exprTable, targetTable, StringComparison.OrdinalIgnoreCase)
                LOOP
            ENDIF
            VAR bitmap := TryEvaluateExpression(expr, recordCount, tableAliases, indexOnly, targetTable)
            IF bitmap == NULL
                LOOP
            ENDIF
            IF combinedTable == NULL
                combinedTable := exprTable
            ELSEIF !String.Equals(combinedTable, exprTable, StringComparison.OrdinalIgnoreCase)
                RETURN NULL
            ENDIF
            IF combinedBitmap == NULL
                combinedBitmap := bitmap
            ELSE
                combinedBitmap:And(bitmap)
            ENDIF
        NEXT

        RETURN combinedBitmap

    PRIVATE STATIC METHOD TryResolveConjunctTable(expr AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, tableName OUT STRING) AS LOGIC
        tableName := NULL
        VAR deps := GetEffectiveTableDependencies(expr, tableAliases)
        IF deps:Count == 1
            tableName := deps[0]
            RETURN TRUE
        ENDIF
        IF deps:Count == 0
            LOCAL unwrapped := UnwrapParentheses(expr) AS SqlExpressionContext
            IF TryExtractDeletedTarget(unwrapped, tableAliases, OUT VAR deletedTarget)
                tableName := deletedTarget:TableName
                RETURN TRUE
            ENDIF
            IF unwrapped IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op != NULL .AND. ;
               (prefix:Op:Type == XTokenType.NOT .OR. prefix:Op:Type == XTokenType.EXCLAMATIONMARK .OR. prefix:Op:Type == XTokenType.LOGIC_NOT) .AND. ;
               TryExtractDeletedTarget(prefix:Expr, tableAliases, OUT VAR negatedDeletedTarget)
                tableName := negatedDeletedTarget:TableName
                RETURN TRUE
            ENDIF
            IF unwrapped IS SqlCompareExpressionContext VAR cmp
                IF TryExtractSimpleComparison(cmp, tableAliases, OUT VAR info) .AND. info:Target != NULL .AND. info:Target:IsDeletedExpression
                    tableName := info:TableName
                    RETURN TRUE
                ENDIF
            ENDIF
        ENDIF
        RETURN FALSE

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
        merged:Target := firstInfo:Target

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
                    IF !TryCompareInvariantValues(merged:LowerValue, val, OUT VAR cmp)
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
                    IF !TryCompareInvariantValues(merged:UpperValue, val, OUT VAR cmp)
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
        tableAliases AS IDictionary<STRING, STRING>, info OUT SimpleComparisonInfo) AS LOGIC
        info := NULL
        LOCAL leftInvariant := IsInvariantExpression(compareExpr:Left, tableAliases) AS LOGIC
        LOCAL rightInvariant := IsInvariantExpression(compareExpr:Right, tableAliases) AS LOGIC

        LOCAL fieldExpr := NULL AS SqlExpressionContext
        LOCAL invariantExpr := NULL AS SqlExpressionContext
        LOCAL fieldOnRight := FALSE AS LOGIC

        IF leftInvariant .AND. !rightInvariant
            fieldExpr := compareExpr:Right
            invariantExpr := compareExpr:Left
            fieldOnRight := TRUE
        ELSEIF rightInvariant .AND. !leftInvariant
            fieldExpr := compareExpr:Left
            invariantExpr := compareExpr:Right
        ELSE
            RETURN FALSE
        ENDIF

        LOCAL tableName := NULL AS STRING
        LOCAL fieldName := NULL AS STRING
        IF TryExtractOptimizableTarget(fieldExpr, tableAliases, OUT VAR target)
            tableName := target:TableName
            fieldName := IIF(target:IsSimpleField, target:FieldName, target:CanonicalExpression)
            fieldExpr := UnwrapParentheses(fieldExpr)
        ELSE
            LOCAL fieldDeps := GetEffectiveTableDependencies(fieldExpr, tableAliases) AS IList<STRING>
            IF fieldDeps:Count != 1 .OR. String.IsNullOrEmpty(fieldDeps[0])
                RETURN FALSE
            ENDIF
            tableName := fieldDeps[0]
            fieldName := fieldExpr:ToString()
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

        info := SimpleComparisonInfo{}
        info:TableName := tableName
        info:FieldExpression := fieldExpr
        info:FieldName := fieldName
        info:Target := target
        info:InvariantExpression := invariantExpr
        info:NormalizedOperator := normalizedOp
        info:FieldOnRight := fieldOnRight
        RETURN TRUE

    PRIVATE STATIC METHOD EvaluateCompareExpression(compareExpr AS SqlCompareExpressionContext, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>, indexOnly AS LOGIC) AS RecordBitmap
        IF !TryExtractSimpleComparison(compareExpr, tableAliases, OUT VAR comparison)
            RETURN NULL
        ENDIF

        LOCAL tableName := comparison:TableName AS STRING
        IF !SqlOptimizerWorkAreaScope.TryEnter(tableName, OUT VAR scope)
            RETURN NULL
        ENDIF

        TRY
            // Check if any open index tag is eligible for Rushmore optimization.
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount > 0
                TRY
                    VAR bitmap := EvaluateWithIndex(comparison, recordCount, scope:SavedOrder, tableAliases)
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
            IF indexOnly .OR. comparison:Target == NULL .OR. !comparison:Target:IsSimpleField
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
                VAR cb := MCompile(comparison:InvariantExpression:ToResolvedString(tableAliases))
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
            VAR targetRdd := scope:TargetRdd
            DbSetFilter(NULL)
            DbSetFilter(filterExpr)
            targetRdd:GoTop()

            DO WHILE !targetRdd:EoF
                result:SetMatchState((LONG)targetRdd:RecNo, RecordBitmap.RecordMatchState.Match)
                targetRdd:Skip(1)
            ENDDO

            RETURN result
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD RecordTagMatchDiagnostic(tagMatch AS SqlIndexTagMatch) AS VOID
        IF tagMatch == NULL
            RETURN
        ENDIF
        IF tagMatch:MatchKind == SqlIndexMatchKind.Expression
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.ExpressionIndexSeeks)
        ELSEIF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.CompositePrefixSeeks)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD BuildTagKeyReader(tagMatch AS SqlIndexTagMatch, meta AS SqlIndexFieldMetadata) AS Func<USUAL>
        IF tagMatch:MatchKind == SqlIndexMatchKind.SimpleField .AND. meta != NULL .AND. meta:FieldPosition > 0
            LOCAL pos := meta:FieldPosition AS INT
            RETURN { => (USUAL)FieldGet(pos) }
        ENDIF
        LOCAL cb := tagMatch:KeyCodeBlock AS ICodeblock
        IF cb != NULL
            RETURN { => (USUAL)cb:EvalBlock() }
        ENDIF
        LOCAL orderNum := tagMatch:OrderNumber AS LONG
        RETURN { => (USUAL)DbOrderInfo(DBOI_KEYVAL, "", orderNum) }

    PRIVATE STATIC METHOD EvaluateDeletedExpression(target AS SqlOptimizableTarget, expectedDeleted AS LOGIC, ;
        recordCount AS LONG) AS RecordBitmap
        IF target == NULL .OR. !target:IsDeletedExpression
            RETURN NULL
        ENDIF
        IF !SqlOptimizerWorkAreaScope.TryEnter(target:TableName, OUT VAR scope)
            RETURN NULL
        ENDIF
        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(target:TableName, "DELETED()", ;
                FALSE, 1, TRUE, FALSE, FALSE) AS SqlIndexTagMatch
            IF tagMatch == NULL
                RETURN NULL
            ENDIF
            IF tagMatch:OrderNumber != scope:SavedOrder
                DbSetOrder(tagMatch:OrderNumber)
            ENDIF
            IF !SqlIndexHelper.HasValidKeyCoverage(tagMatch, recordCount)
                RETURN NULL
            ENDIF
            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            RecordTagMatchDiagnostic(tagMatch)
            IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(expectedDeleted, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) })
                RETURN NULL
            ENDIF
            RETURN result
        CATCH AS Exception
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD EvaluateIsNullExpression(isNullExpr AS SqlIsNullExpressionContext, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>) AS RecordBitmap
        IF isNullExpr == NULL .OR. isNullExpr:IsNegated .OR. isNullExpr:Expr == NULL
            RETURN NULL
        ENDIF
        IF !TryExtractSingleTableField(isNullExpr:Expr, tableAliases, OUT VAR tableName, OUT VAR fieldName)
            RETURN NULL
        ENDIF
        IF !SqlOptimizerWorkAreaScope.TryEnter(tableName, OUT VAR scope)
            RETURN NULL
        ENDIF
        TRY
            IF !TryGetIndexFieldMetadata(fieldName, OUT VAR meta)
                RETURN NULL
            ENDIF
            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount
            // Non-nullable DBF columns can never contain NULL values.
            IF !meta:NullableField
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.NullIndexScans)
                RETURN result
            ENDIF
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(tableName, fieldName:ToUpperInvariant(), ;
                TRUE, 0, FALSE, FALSE, SetDeleted()) AS SqlIndexTagMatch
            IF tagMatch == NULL .OR. tagMatch:MatchKind != SqlIndexMatchKind.SimpleField
                RETURN NULL
            ENDIF
            IF tagMatch:OrderNumber != scope:SavedOrder
                DbSetOrder(tagMatch:OrderNumber)
            ENDIF
            IF !SqlIndexHelper.HasValidKeyCoverage(tagMatch, recordCount)
                RETURN NULL
            ENDIF
            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
            IF !SqlIndexHelper.TryCollectNullRecNos(descending, meta:FieldPosition, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                OUT VAR scanned)
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.NullIndexScans)
            System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
            RETURN result
        CATCH AS Exception
            RETURN NULL
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD EvaluateWithIndex(comparison AS SimpleComparisonInfo, recordCount AS LONG, ;
        savedOrder AS LONG, tableAliases AS IDictionary<STRING, STRING>) AS RecordBitmap
        LOCAL opText := comparison:NormalizedOperator AS XTokenType
        IF opText != XTokenType.EQ .AND. opText != XTokenType.EEQ .AND. ;
           opText != XTokenType.LT .AND. opText != XTokenType.LTE .AND. ;
           opText != XTokenType.GT .AND. opText != XTokenType.GTE
            RETURN NULL
        ENDIF
        LOCAL target := comparison:Target AS SqlOptimizableTarget
        IF target == NULL
            RETURN NULL
        ENDIF
        IF target:IsDeletedExpression .AND. opText != XTokenType.EQ .AND. opText != XTokenType.EEQ
            RETURN NULL
        ENDIF

        IF !TryEvaluateIndexInvariant(comparison:InvariantExpression, tableAliases, OUT VAR invariantValue, OUT VAR isNullValue) .OR. isNullValue
            RETURN NULL
        ENDIF

        IF !TryBuildTargetMetadata(target, OUT VAR meta)
            RETURN NULL
        ENDIF

        // Rushmore multi-tag discovery: find best eligible simple-field, expression,
        // composite-prefix, or FOR !DELETED() (under SET DELETED ON) index tag.
        LOCAL tableName := comparison:TableName AS STRING
        LOCAL allowNotDeleted := !target:IsDeletedExpression .AND. SetDeleted() AS LOGIC
        LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(tableName, target:CanonicalExpression, ;
            target:IsSimpleField, target:ExpectedPrefixWidth, target:IsDeletedExpression, ;
            FALSE, allowNotDeleted) AS SqlIndexTagMatch
        IF tagMatch == NULL
            RETURN NULL
        ENDIF

        LOCAL effectiveInclusive := (opText == XTokenType.LTE .OR. opText == XTokenType.GTE) AS LOGIC
        VAR keyStatus := TryPrepareSeekValue(meta, invariantValue, opText, tagMatch:OrderNumber, ;
            target:IsDeletedExpression, OUT VAR normalizedKey, REF effectiveInclusive)
        IF keyStatus == SqlSeekValueStatus.Unsupported
            RETURN NULL
        ENDIF

        IF tagMatch:OrderNumber != savedOrder
            DbSetOrder(tagMatch:OrderNumber)
        ENDIF
        IF !SqlIndexHelper.HasValidKeyCoverage(tagMatch, recordCount)
            RETURN NULL
        ENDIF

        LOCAL result := RecordBitmap{} AS RecordBitmap
        result:Length := recordCount

        IF keyStatus == SqlSeekValueStatus.Impossible
            RETURN result
        ENDIF

        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
        RecordTagMatchDiagnostic(tagMatch)

        LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
        LOCAL keyReader := BuildTagKeyReader(tagMatch, meta) AS Func<USUAL>

        IF opText == XTokenType.EQ .OR. opText == XTokenType.EEQ
            IF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
                IF !SqlIndexHelper.TryCollectPrefixRangeRecNos((STRING)normalizedKey, tagMatch:KeySize, ;
                    descending, 0, recordCount, ;
                    { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                    OUT VAR prefixScanned, keyReader)
                    RETURN NULL
                ENDIF
                System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, prefixScanned)
                RETURN result
            ENDIF
            // Collect duplicate run via physical RecNo so bitmaps from different
            // index orders compose cleanly.
            LOCAL eqFieldName := IIF(tagMatch:MatchKind == SqlIndexMatchKind.SimpleField, comparison:FieldName, "") AS STRING
            IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(normalizedKey, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                eqFieldName)
                RETURN NULL
            ENDIF
            RETURN result
        ENDIF

        LOCAL hasLower := (opText == XTokenType.GT .OR. opText == XTokenType.GTE) AS LOGIC
        LOCAL hasUpper := (opText == XTokenType.LT .OR. opText == XTokenType.LTE) AS LOGIC
        IF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
            IF !SqlIndexHelper.TryCollectCompositePrefixRangeRecNos( ;
                hasLower, IIF(hasLower, (STRING)normalizedKey, NULL), IIF(hasLower, effectiveInclusive, FALSE), ;
                hasUpper, IIF(hasUpper, (STRING)normalizedKey, NULL), IIF(hasUpper, effectiveInclusive, FALSE), ;
                tagMatch:PrefixWidth, tagMatch:KeySize, descending, recordCount, keyReader, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                OUT VAR compositeScanned)
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, compositeScanned)
            RETURN result
        ENDIF

        IF !SqlIndexHelper.TryCollectRangeRecNos( ;
            hasLower, IIF(hasLower, normalizedKey, NULL), IIF(hasLower, effectiveInclusive, FALSE), ;
            hasUpper, IIF(hasUpper, normalizedKey, NULL), IIF(hasUpper, effectiveInclusive, FALSE), ;
            descending, meta:FieldPosition, recordCount, NULL, ;
            { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
            OUT VAR scanned, IIF(tagMatch:MatchKind == SqlIndexMatchKind.SimpleField, NULL, keyReader))
            RETURN NULL
        ENDIF
        System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, scanned)
        RETURN result

    PRIVATE STATIC METHOD EvaluateBetweenExpression(betweenExpr AS SqlBetweenExpressionContext, ;
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>) AS RecordBitmap
        IF betweenExpr == NULL .OR. betweenExpr:IsNegated .OR. ;
           betweenExpr:ValueExpression == NULL .OR. ;
           betweenExpr:LowerExpression == NULL .OR. betweenExpr:UpperExpression == NULL
            RETURN NULL
        ENDIF
        IF !TryExtractOptimizableTarget(betweenExpr:ValueExpression, tableAliases, OUT VAR target) .OR. target:IsDeletedExpression
            RETURN NULL
        ENDIF
        IF !TryEvaluateIndexInvariant(betweenExpr:LowerExpression, tableAliases, OUT VAR lowerValue, OUT VAR lowerIsNull) .OR. lowerIsNull .OR. ;
           !TryEvaluateIndexInvariant(betweenExpr:UpperExpression, tableAliases, OUT VAR upperValue, OUT VAR upperIsNull) .OR. upperIsNull
            RETURN NULL
        ENDIF

        // Padded comparisons can use the existing character index rules.
        IF !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) .AND. (lowerValue IS STRING .OR. upperValue IS STRING)
            RETURN NULL
        ENDIF

        VAR bounds := SqlRangeBounds{}
        bounds:TableName := target:TableName
        bounds:FieldName := IIF(target:IsSimpleField, target:FieldName, target:CanonicalExpression)
        bounds:Target := target
        bounds:HasLower := TRUE
        bounds:LowerValue := lowerValue
        bounds:LowerInclusive := TRUE
        bounds:HasUpper := TRUE
        bounds:UpperValue := upperValue
        bounds:UpperInclusive := TRUE
        RETURN EvaluateRangeBoundsWithIndex(bounds, recordCount)

    PRIVATE STATIC METHOD EvaluateRangeBoundsWithIndex(bounds AS SqlRangeBounds, recordCount AS LONG) AS RecordBitmap
        IF bounds == NULL .OR. bounds:Target == NULL .OR. (!bounds:HasLower .AND. !bounds:HasUpper)
            RETURN NULL
        ENDIF

        LOCAL target := bounds:Target AS SqlOptimizableTarget
        IF !SqlOptimizerWorkAreaScope.TryEnter(bounds:TableName, OUT VAR scope)
            RETURN NULL
        ENDIF

        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            IF !TryBuildTargetMetadata(target, OUT VAR meta)
                RETURN NULL
            ENDIF
            LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(bounds:TableName, target:CanonicalExpression, ;
                target:IsSimpleField, target:ExpectedPrefixWidth, FALSE, FALSE, SetDeleted()) AS SqlIndexTagMatch
            IF tagMatch == NULL
                RETURN NULL
            ENDIF

            LOCAL lowerKey := NULL AS OBJECT
            LOCAL lowerInc := bounds:LowerInclusive AS LOGIC
            IF bounds:HasLower
                LOCAL lowerOp := IIF(bounds:LowerInclusive, XTokenType.GTE, XTokenType.GT) AS XTokenType
                VAR lowerStatus := TryPrepareSeekValue(meta, bounds:LowerValue, lowerOp, tagMatch:OrderNumber, ;
                    FALSE, OUT lowerKey, REF lowerInc)
                IF lowerStatus != SqlSeekValueStatus.Valid
                    RETURN NULL
                ENDIF
            ENDIF

            LOCAL upperKey := NULL AS OBJECT
            LOCAL upperInc := bounds:UpperInclusive AS LOGIC
            IF bounds:HasUpper
                LOCAL upperOp := IIF(bounds:UpperInclusive, XTokenType.LTE, XTokenType.LT) AS XTokenType
                VAR upperStatus := TryPrepareSeekValue(meta, bounds:UpperValue, upperOp, tagMatch:OrderNumber, ;
                    FALSE, OUT upperKey, REF upperInc)
                IF upperStatus != SqlSeekValueStatus.Valid
                    RETURN NULL
                ENDIF
            ENDIF

            IF tagMatch:OrderNumber != scope:SavedOrder
                DbSetOrder(tagMatch:OrderNumber)
            ENDIF
            IF !SqlIndexHelper.HasValidKeyCoverage(tagMatch, recordCount)
                RETURN NULL
            ENDIF

            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount
            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
            LOCAL keyReader := BuildTagKeyReader(tagMatch, meta) AS Func<USUAL>

            IF bounds:HasLower .AND. bounds:HasUpper
                IF !TryCompareNormalizedKeys(meta:FieldType, lowerKey, upperKey, OUT VAR boundCmp)
                    RETURN NULL
                ENDIF
                IF boundCmp > 0 .OR. (boundCmp == 0 .AND. (!lowerInc .OR. !upperInc))
                    // Contradictory or inverted range (e.g. BETWEEN 50 AND 10): 0 matches.
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
                    RecordTagMatchDiagnostic(tagMatch)
                    RETURN result
                ENDIF
                IF boundCmp == 0 .AND. lowerInc .AND. upperInc
                    // Degenerate point range (e.g. BETWEEN 20 AND 20): direct equality/prefix seek.
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
                    RecordTagMatchDiagnostic(tagMatch)
                    IF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
                        IF !SqlIndexHelper.TryCollectPrefixRangeRecNos((STRING)lowerKey, tagMatch:KeySize, ;
                            descending, 0, recordCount, ;
                            { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                            OUT VAR pointScanned, keyReader)
                            RETURN NULL
                        ENDIF
                        System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, pointScanned)
                        RETURN result
                    ENDIF
                    LOCAL eqField := IIF(tagMatch:MatchKind == SqlIndexMatchKind.SimpleField, bounds:FieldName, "") AS STRING
                    IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(lowerKey, recordCount, ;
                        { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                        eqField)
                        RETURN NULL
                    ENDIF
                    RETURN result
                ENDIF
            ENDIF

            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            RecordTagMatchDiagnostic(tagMatch)
            IF bounds:HasLower .AND. bounds:HasUpper
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
            ENDIF

            IF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
                IF !SqlIndexHelper.TryCollectCompositePrefixRangeRecNos( ;
                    bounds:HasLower, (STRING)lowerKey, lowerInc, ;
                    bounds:HasUpper, (STRING)upperKey, upperInc, ;
                    tagMatch:PrefixWidth, tagMatch:KeySize, descending, recordCount, keyReader, ;
                    { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                    OUT VAR compositeScanned)
                    RETURN NULL
                ENDIF
                System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, compositeScanned)
                RETURN result
            ENDIF

            LOCAL fieldType := meta:FieldType AS STRING
            LOCAL compareFunc := BuildFieldToBoundComparer(fieldType) AS Func<USUAL, OBJECT, INT>
            IF !SqlIndexHelper.TryCollectRangeRecNos( ;
                bounds:HasLower, lowerKey, lowerInc, ;
                bounds:HasUpper, upperKey, upperInc, ;
                descending, meta:FieldPosition, recordCount, compareFunc, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                OUT VAR scanned, IIF(tagMatch:MatchKind == SqlIndexMatchKind.SimpleField, NULL, keyReader))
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
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>) AS RecordBitmap
        IF inExpr == NULL .OR. inExpr:IsNegated .OR. ;
           inExpr:ValueExpression == NULL .OR. inExpr:Items == NULL .OR. inExpr:Items:Count == 0
            RETURN NULL
        ENDIF

        IF !TryExtractOptimizableTarget(inExpr:ValueExpression, tableAliases, OUT VAR target) .OR. target:IsDeletedExpression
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
            IF !TryEvaluateIndexInvariant(unwrapped, tableAliases, OUT VAR evaluated, OUT VAR isNullVal)
                RETURN NULL
            ENDIF
            IF isNullVal
                LOOP
            ENDIF
            rawValues:Add(evaluated)
        NEXT

        IF !SqlOptimizerWorkAreaScope.TryEnter(target:TableName, OUT VAR scope)
            RETURN NULL
        ENDIF

        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            IF !TryBuildTargetMetadata(target, OUT VAR meta)
                RETURN NULL
            ENDIF
            LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(target:TableName, target:CanonicalExpression, ;
                target:IsSimpleField, target:ExpectedPrefixWidth, FALSE, FALSE, SetDeleted()) AS SqlIndexTagMatch
            IF tagMatch == NULL
                RETURN NULL
            ENDIF

            VAR uniqueSeekKeys := List<OBJECT>{rawValues:Count}
            VAR seenCanonical := HashSet<OBJECT>{}
            FOREACH VAR rawVal IN rawValues
                LOCAL unusedInclusive := FALSE AS LOGIC
                VAR status := TryPrepareSeekValue(meta, rawVal, XTokenType.EQ, tagMatch:OrderNumber, ;
                    FALSE, OUT VAR normalizedKey, REF unusedInclusive)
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

            IF tagMatch:OrderNumber != scope:SavedOrder
                DbSetOrder(tagMatch:OrderNumber)
            ENDIF
            IF !SqlIndexHelper.HasValidKeyCoverage(tagMatch, recordCount)
                RETURN NULL
            ENDIF

            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount
            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
            LOCAL keyReader := BuildTagKeyReader(tagMatch, meta) AS Func<USUAL>
            LOCAL eqField := IIF(tagMatch:MatchKind == SqlIndexMatchKind.SimpleField, target:FieldName, "") AS STRING

            FOREACH VAR seekKey IN uniqueSeekKeys
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
                RecordTagMatchDiagnostic(tagMatch)
                IF tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix
                    IF !SqlIndexHelper.TryCollectPrefixRangeRecNos((STRING)seekKey, tagMatch:KeySize, ;
                        descending, 0, recordCount, ;
                        { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                        OUT VAR prefixScanned, keyReader)
                        RETURN NULL
                    ENDIF
                    System.Threading.Interlocked.Add(REF QueryOptimizerDiagnostics.IndexRangeEntriesScanned, prefixScanned)
                ELSEIF !SqlIndexHelper.TryCollectEqualitySeekRecNos(seekKey, recordCount, ;
                    { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                    eqField)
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
        recordCount AS LONG, tableAliases AS IDictionary<STRING, STRING>) AS RecordBitmap
        IF likeExpr == NULL .OR. likeExpr:IsNegated .OR. ;
           likeExpr:ValueExpression == NULL .OR. likeExpr:PatternExpression == NULL
            RETURN NULL
        ENDIF

        IF !TryExtractOptimizableTarget(likeExpr:ValueExpression, tableAliases, OUT VAR target) .OR. target:IsDeletedExpression
            RETURN NULL
        ENDIF

        IF !TryEvaluateIndexInvariant(likeExpr:PatternExpression, tableAliases, OUT VAR patternObj, OUT VAR patternIsNull) .OR. ;
           patternIsNull .OR. !(patternObj IS STRING VAR pattern)
            RETURN NULL
        ENDIF
        IF !TryExtractLikePrefix(pattern, OUT VAR prefix) .OR. !IsPrintableAscii(prefix)
            RETURN NULL
        ENDIF

        IF !SqlOptimizerWorkAreaScope.TryEnter(target:TableName, OUT VAR scope)
            RETURN NULL
        ENDIF

        TRY
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount <= 0
                RETURN NULL
            ENDIF
            IF !TryBuildTargetMetadata(target, OUT VAR meta)
                RETURN NULL
            ENDIF
            IF meta:FieldType != "C" .OR. meta:NullableField .OR. meta:BinaryField
                RETURN NULL
            ENDIF

            LOCAL tagMatch := SqlIndexHelper.FindMatchingOrder(target:TableName, target:CanonicalExpression, ;
                target:IsSimpleField, target:ExpectedPrefixWidth, FALSE, FALSE, SetDeleted()) AS SqlIndexTagMatch
            IF tagMatch == NULL .OR. !SqlIndexHelper.IsMachineTagCollation(tagMatch:OrderNumber)
                RETURN NULL
            ENDIF

            IF tagMatch:OrderNumber != scope:SavedOrder
                DbSetOrder(tagMatch:OrderNumber)
            ENDIF
            IF !SqlIndexHelper.HasValidKeyCoverage(tagMatch, recordCount)
                RETURN NULL
            ENDIF

            LOCAL result := RecordBitmap{} AS RecordBitmap
            result:Length := recordCount

            IF prefix:Length > meta:FieldLength
                // A fixed-width C(FieldLength) value can never start with a longer prefix.
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.LikePrefixSeeks)
                System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
                RecordTagMatchDiagnostic(tagMatch)
                RETURN result
            ENDIF

            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.LikePrefixSeeks)
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.BoundedRangeScans)
            RecordTagMatchDiagnostic(tagMatch)

            LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagMatch:OrderNumber) AS LOGIC
            LOCAL keyReader := BuildTagKeyReader(tagMatch, meta) AS Func<USUAL>

            IF tagMatch:MatchKind != SqlIndexMatchKind.CompositePrefix .AND. prefix:Length == meta:FieldLength
                LOCAL eqField := IIF(tagMatch:MatchKind == SqlIndexMatchKind.SimpleField, target:FieldName, "") AS STRING
                IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(prefix, recordCount, ;
                    { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                    eqField)
                    RETURN NULL
                ENDIF
                RETURN result
            ENDIF

            LOCAL keyLen := IIF(tagMatch:MatchKind == SqlIndexMatchKind.CompositePrefix, tagMatch:KeySize, meta:FieldLength) AS INT
            IF !SqlIndexHelper.TryCollectPrefixRangeRecNos(prefix, keyLen, ;
                descending, meta:FieldPosition, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                OUT VAR scanned, IIF(tagMatch:MatchKind == SqlIndexMatchKind.SimpleField, NULL, keyReader))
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
        tableAliases AS IDictionary<STRING, STRING>, tableName OUT STRING, fieldName OUT STRING) AS LOGIC
        tableName := NULL
        fieldName := NULL
        LOCAL unwrapped := UnwrapParentheses(expression) AS SqlExpressionContext
        IF !(unwrapped IS SqlNameExpressionContext VAR nameExpr) .OR. ;
           nameExpr:IsMemoryVariable(tableAliases) .OR. String.IsNullOrEmpty(nameExpr:Name)
            RETURN FALSE
        ENDIF
        VAR deps := GetEffectiveTableDependencies(nameExpr, tableAliases)
        IF deps:Count != 1 .OR. String.IsNullOrEmpty(deps[0])
            RETURN FALSE
        ENDIF
        tableName := deps[0]
        fieldName := nameExpr:Name
        RETURN TRUE

    PRIVATE STATIC METHOD TryResolveSingleTableFromAliases(tableAliases AS IDictionary<STRING, STRING>, ;
        tableName OUT STRING) AS LOGIC
        tableName := NULL
        IF tableAliases == NULL .OR. tableAliases:Count == 0
            RETURN FALSE
        ENDIF
        FOREACH VAR candidate IN tableAliases:Values
            IF String.IsNullOrEmpty(candidate)
                LOOP
            ENDIF
            IF tableName == NULL
                tableName := candidate
            ELSEIF !String.Equals(tableName, candidate, StringComparison.OrdinalIgnoreCase)
                tableName := NULL
                RETURN FALSE
            ENDIF
        NEXT
        RETURN !String.IsNullOrEmpty(tableName)

    PRIVATE STATIC METHOD TryExtractDeletedTarget(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, target OUT SqlOptimizableTarget) AS LOGIC
        target := NULL
        LOCAL unwrapped := UnwrapParentheses(expression) AS SqlExpressionContext
        IF !(unwrapped IS SqlFunctionCallExpressionContext VAR fnCall) .OR. fnCall:FunctionToken == NULL
            RETURN FALSE
        ENDIF
        LOCAL argCount := IIF(fnCall:Exprs != NULL, fnCall:Exprs:Count, 0) AS INT
        IF argCount != 0 .OR. !String.Equals(fnCall:FunctionToken:Text:Trim(), "DELETED", StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF
        IF !TryResolveSingleTableFromAliases(tableAliases, OUT VAR singleTable)
            RETURN FALSE
        ENDIF
        target := SqlOptimizableTarget{}
        target:TableName := singleTable
        target:CanonicalExpression := "DELETED()"
        target:IsDeletedExpression := TRUE
        target:ExpectedPrefixWidth := 1
        RETURN TRUE

    PRIVATE STATIC METHOD TryExtractPositiveIntLiteral(expression AS SqlExpressionContext, value OUT INT) AS LOGIC
        value := 0
        LOCAL unwrapped := UnwrapParentheses(expression) AS SqlExpressionContext
        IF !(unwrapped IS SqlLiteralExpressionContext VAR literal) .OR. ;
           literal:Token == NULL .OR. literal:Token:Type != XTokenType.NUMERIC_CONST
            RETURN FALSE
        ENDIF
        RETURN Int32.TryParse(literal:Token:Text, System.Globalization.NumberStyles.Integer, ;
            System.Globalization.CultureInfo.InvariantCulture, OUT value) .AND. value > 0

    PRIVATE STATIC METHOD TryExtractOptimizableTarget(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, target OUT SqlOptimizableTarget) AS LOGIC
        target := NULL
        LOCAL unwrapped := UnwrapParentheses(expression) AS SqlExpressionContext
        IF unwrapped == NULL
            RETURN FALSE
        ENDIF

        IF TryExtractSingleTableField(unwrapped, tableAliases, OUT VAR tableName, OUT VAR fieldName)
            target := SqlOptimizableTarget{}
            target:TableName := tableName
            target:CanonicalExpression := fieldName:Trim():ToUpperInvariant()
            target:IsSimpleField := TRUE
            target:FieldName := fieldName
            target:BaseFieldName := fieldName
            RETURN TRUE
        ENDIF

        IF TryExtractDeletedTarget(unwrapped, tableAliases, OUT target)
            RETURN TRUE
        ENDIF

        IF unwrapped IS SqlFunctionCallExpressionContext VAR fnCall .AND. fnCall:FunctionToken != NULL
            LOCAL fnName := fnCall:FunctionToken:Text:Trim():ToUpperInvariant() AS STRING
            LOCAL argCount := IIF(fnCall:Exprs != NULL, fnCall:Exprs:Count, 0) AS INT
            IF (fnName == "UPPER" .OR. fnName == "LOWER" .OR. fnName == "DTOS") .AND. argCount == 1
                IF !TryExtractSingleTableField(fnCall:Exprs[0], tableAliases, OUT VAR fnTable, OUT VAR fnField)
                    RETURN FALSE
                ENDIF
                target := SqlOptimizableTarget{}
                target:TableName := fnTable
                target:CanonicalExpression := fnName + "(" + fnField:Trim():ToUpperInvariant() + ")"
                target:BaseFieldName := fnField
                target:ExpectedPrefixWidth := IIF(fnName == "DTOS", 8, 0)
                RETURN TRUE
            ENDIF
            IF (fnName == "LEFT" .OR. fnName == "PADR") .AND. argCount == 2
                IF !TryExtractSingleTableField(fnCall:Exprs[0], tableAliases, OUT VAR padTable, OUT VAR padField) .OR. ;
                   !TryExtractPositiveIntLiteral(fnCall:Exprs[1], OUT VAR width)
                    RETURN FALSE
                ENDIF
                target := SqlOptimizableTarget{}
                target:TableName := padTable
                target:CanonicalExpression := fnName + "(" + padField:Trim():ToUpperInvariant() + "," + width:ToString() + ")"
                target:BaseFieldName := padField
                target:ExpectedPrefixWidth := width
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD TryBuildTargetMetadata(target AS SqlOptimizableTarget, meta OUT SqlIndexFieldMetadata) AS LOGIC
        meta := NULL
        IF target == NULL
            RETURN FALSE
        ENDIF
        IF target:IsSimpleField
            IF !TryGetIndexFieldMetadata(target:FieldName, OUT meta)
                RETURN FALSE
            ENDIF
            IF meta:FieldType == "C" .AND. !meta:NullableField .AND. !meta:BinaryField
                target:ExpectedPrefixWidth := meta:FieldLength
            ELSE
                target:ExpectedPrefixWidth := 0
            ENDIF
            RETURN TRUE
        ENDIF
        IF target:IsDeletedExpression
            meta := SqlIndexFieldMetadata{}
            meta:FieldName := "DELETED()"
            meta:FieldPosition := 0
            meta:FieldType := "L"
            meta:FieldLength := 1
            RETURN TRUE
        ENDIF
        IF !TryGetIndexFieldMetadata(target:BaseFieldName, OUT VAR baseMeta)
            RETURN FALSE
        ENDIF
        IF baseMeta:NullableField .OR. baseMeta:BinaryField
            RETURN FALSE
        ENDIF
        LOCAL expectedWidth := target:ExpectedPrefixWidth AS INT
        IF target:CanonicalExpression:StartsWith("DTOS(", StringComparison.OrdinalIgnoreCase)
            IF baseMeta:FieldType != "D" .AND. baseMeta:FieldType != "T"
                RETURN FALSE
            ENDIF
            expectedWidth := 8
        ELSE
            IF baseMeta:FieldType != "C"
                RETURN FALSE
            ENDIF
            IF expectedWidth <= 0
                expectedWidth := baseMeta:FieldLength
            ENDIF
        ENDIF
        IF expectedWidth <= 0
            RETURN FALSE
        ENDIF
        target:ExpectedPrefixWidth := expectedWidth
        meta := SqlIndexFieldMetadata{}
        meta:FieldName := target:CanonicalExpression
        meta:FieldPosition := 0
        meta:FieldType := "C"
        meta:FieldLength := expectedWidth
        meta:NullableField := FALSE
        meta:BinaryField := FALSE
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
        op AS XTokenType, tagOrder AS LONG, allowDeletedLogic AS LOGIC, ;
        normalizedKey OUT OBJECT, effectiveInclusive REF LOGIC) AS SqlSeekValueStatus
        normalizedKey := NULL
        IF meta == NULL .OR. rawValue == NULL
            RETURN SqlSeekValueStatus.Unsupported
        ENDIF

        SWITCH meta:FieldType
        CASE "L"
            IF !allowDeletedLogic .OR. !(rawValue IS LOGIC) .OR. (op != XTokenType.EQ .AND. op != XTokenType.EEQ)
                RETURN SqlSeekValueStatus.Unsupported
            ENDIF
            normalizedKey := rawValue
            RETURN SqlSeekValueStatus.Valid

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
                VAR day := dtVal:Date
                IF day == DateTime.MinValue
                    RETURN SqlSeekValueStatus.Unsupported
                ENDIF
                IF dtVal != day
                    // A stored Date represents midnight. A time later that day
                    // moves the lower boundary past it and includes it in the upper boundary.
                    IF op == XTokenType.EQ .OR. op == XTokenType.EEQ
                        RETURN SqlSeekValueStatus.Impossible
                    ENDIF
                    effectiveInclusive := op == XTokenType.LT .OR. op == XTokenType.LTE
                ENDIF
                normalizedKey := day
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

    PRIVATE STATIC METHOD ToComparisonDateTime(val AS OBJECT) AS DateTime
        IF val IS IDate VAR d
            RETURN IIF(d:IsEmpty, DateTime.MinValue, DateTime{d:Year, d:Month, d:Day})
        ELSEIF val IS DateTime VAR dt
            RETURN dt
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
            cmp := ToComparisonDateTime(leftVal):CompareTo(ToComparisonDateTime(rightVal))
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
            cmp := ToComparisonDateTime(leftKey):CompareTo(ToComparisonDateTime(rightKey))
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
            RETURN { currentVal, boundVal => ToComparisonDateTime((OBJECT)currentVal):CompareTo(ToComparisonDateTime(boundVal)) }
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
            RETURN ToComparisonDateTime(normalizedKey)
        CASE "C"
            RETURN (STRING)normalizedKey
        END SWITCH
        RETURN normalizedKey

    PRIVATE STATIC METHOD UnwrapParentheses(expression AS SqlExpressionContext) AS SqlExpressionContext
        DO WHILE expression IS SqlParenExpressionContext VAR paren
            expression := paren:Expr
        ENDDO
        RETURN expression

    PRIVATE STATIC METHOD GetEffectiveTableDependencies(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        CollectEffectiveTableDependencies(expression, tableAliases, result)
        RETURN result

    PRIVATE STATIC METHOD CollectEffectiveTableDependencies(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, result AS List<STRING>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpr
            IF nameExpr:IsMemoryVariable(tableAliases)
                RETURN
            ENDIF
            FOREACH VAR dep IN nameExpr:GetTableDependencies(tableAliases)
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
            RETURN
        ENDIF
        expression:ForEachChild({ child => CollectEffectiveTableDependencies(child, tableAliases, result) })
        RETURN

    INTERNAL STATIC METHOD TryEvaluateIndexInvariant(expression AS SqlExpressionContext) AS OBJECT
        IF TryEvaluateIndexInvariant(expression, NULL, OUT VAR value, OUT VAR isNullValue) .AND. !isNullValue
            RETURN value
        ENDIF
        RETURN NULL

    INTERNAL STATIC METHOD TryEvaluateIndexInvariant(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, value OUT OBJECT, isNullValue OUT LOGIC) AS LOGIC
        value := NULL
        isNullValue := FALSE
        IF !IsInvariantExpression(expression, tableAliases)
            RETURN FALSE
        ENDIF
        TRY
            VAR evaluated := Evaluate(expression:ToResolvedString(tableAliases))
            IF IsNil(evaluated) .OR. ((USUAL)evaluated):IsNull .OR. (OBJECT)evaluated == NULL
                isNullValue := TRUE
                RETURN TRUE
            ENDIF
            value := (OBJECT)evaluated
            RETURN TRUE
        CATCH AS Exception
            RETURN FALSE
        END TRY

    PRIVATE STATIC METHOD IsInvariantExpression(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlLiteralExpressionContext
            RETURN TRUE
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpr
            IF nameExpr:IsMemoryVariable(tableAliases)
                RETURN TRUE
            ENDIF
            IF String.IsNullOrEmpty(nameExpr:Table) .AND. tableAliases != NULL
                RETURN nameExpr:GetTableDependencies(tableAliases):Count == 0
            ENDIF
            RETURN FALSE
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpr
            RETURN IsInvariantExpression(parenExpr:Expr, tableAliases)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpr
            IF binaryExpr:Op == NULL .OR. !binaryExpr:Op:Type:IsArithmeticOperator()
                RETURN FALSE
            ENDIF
            RETURN IsInvariantExpression(binaryExpr:Left, tableAliases) .AND. ;
                   IsInvariantExpression(binaryExpr:Right, tableAliases)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpr
            RETURN prefixExpr:Op != NULL .AND. ;
                   (prefixExpr:Op:Type == XTokenType.PLUS .OR. ;
                    prefixExpr:Op:Type == XTokenType.MINUS) .AND. ;
                   IsInvariantExpression(prefixExpr:Expr, tableAliases)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR fnCall
            IF !SqlFunctionClassification.IsPureFunction(fnCall)
                RETURN FALSE
            ENDIF
            IF fnCall:Exprs != NULL
                FOREACH VAR arg IN fnCall:Exprs
                    IF !IsInvariantExpression(arg, tableAliases)
                        RETURN FALSE
                    ENDIF
                NEXT
            ENDIF
            RETURN TRUE
        ENDIF
        RETURN FALSE

END CLASS

END NAMESPACE
