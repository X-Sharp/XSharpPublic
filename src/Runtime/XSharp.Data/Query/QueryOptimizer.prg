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
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL STATIC CLASS QueryOptimizerDiagnostics
    INTERNAL STATIC IndexEqualitySeeks AS INT
END CLASS

INTERNAL CLASS SimpleComparisonInfo
    INTERNAL TableName AS STRING
    INTERNAL FieldExpression AS SqlExpressionContext
    INTERNAL FieldName AS STRING
    INTERNAL InvariantExpression AS SqlExpressionContext
    INTERNAL NormalizedOperator AS XTokenType
END CLASS

PUBLIC CLASS QueryOptimizer

    PUBLIC STATIC METHOD OptimizeQuery(query AS SqlExpressionContext, recordCount AS LONG, tableAliases AS Dictionary<STRING, STRING>) AS RecordBitmap
        LOCAL result AS RecordBitmap
        result := RecordBitmap{}
        result:Length := recordCount

        // If there's no query filter, all records match
        IF query == NULL
            result:Fill()
            RETURN result
        ENDIF

        // Determine if the expression is optimizable
        IF IsOptimizable(query, tableAliases)
            RETURN EvaluateOptimizableExpression(query, recordCount, tableAliases)
        ELSE
            // If not fully optimizable, return a bitmap with all records marked for evaluation
            result:Fill()
            RETURN result
        ENDIF

    PUBLIC STATIC METHOD OptimizeQuery(query AS SqlExpressionContext, recordCount AS LONG) AS RecordBitmap
        LOCAL emptyTableAliases AS Dictionary<STRING, STRING>
        emptyTableAliases := Dictionary<STRING, STRING>{}
        RETURN OptimizeQuery(query, recordCount, emptyTableAliases)

    /// <summary>
    /// Builds per-table candidate bitmaps from safe predicates in a multi-table WHERE expression.
    /// The caller must still evaluate the complete expression for every remaining row combination.
    /// </summary>
    PUBLIC STATIC METHOD OptimizeMultiTableQuery(query AS SqlExpressionContext, ;
        tableAliases AS Dictionary<STRING, STRING>, ;
        tableRecordCounts AS Dictionary<STRING, LONG>) AS QueryOptimizationPlan

        LOCAL plan := QueryOptimizationPlan{} AS QueryOptimizationPlan
        IF query != NULL
            CollectTableCandidates(query, tableAliases, tableRecordCounts, plan)
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD CollectTableCandidates(expression AS SqlExpressionContext, ;
        tableAliases AS Dictionary<STRING, STRING>, ;
        tableRecordCounts AS Dictionary<STRING, LONG>, ;
        plan AS QueryOptimizationPlan) AS VOID

        // Parentheses do not change which table domains a safe candidate can constrain.
        IF expression IS SqlParenExpressionContext VAR parenExpr
            CollectTableCandidates(parenExpr:Expr, tableAliases, tableRecordCounts, plan)
            RETURN
        ENDIF

        IF expression IS SqlLogicExpressionContext VAR logicExpr
            // A same-table logical subtree has an exact bitmap representation. If an AND
            // spans tables, visit each side independently to extract safe conjuncts.
            IF IsOptimizable(expression, tableAliases)
                AddTableCandidate(expression, tableAliases, tableRecordCounts, plan)
            ELSEIF logicExpr:Op:Type == XTokenType.AND
                CollectTableCandidates(logicExpr:Left, tableAliases, tableRecordCounts, plan)
                CollectTableCandidates(logicExpr:Right, tableAliases, tableRecordCounts, plan)
            ENDIF
            RETURN
        ENDIF

        AddTableCandidate(expression, tableAliases, tableRecordCounts, plan)
        RETURN

    PRIVATE STATIC METHOD AddTableCandidate(expression AS SqlExpressionContext, ;
        tableAliases AS Dictionary<STRING, STRING>, ;
        tableRecordCounts AS Dictionary<STRING, LONG>, ;
        plan AS QueryOptimizationPlan) AS VOID

        IF !IsOptimizable(expression, tableAliases)
            RETURN
        ENDIF

        VAR dependencies := expression:GetTableDependencies(tableAliases)
        IF dependencies:Count != 1
            RETURN
        ENDIF

        LOCAL recordCount AS LONG
        IF !tableRecordCounts:TryGetValue(dependencies[0], OUT recordCount)
            RETURN
        ENDIF

        VAR candidateBitmap := EvaluateOptimizableExpression(expression, recordCount, tableAliases)
        LOCAL existingBitmap AS RecordBitmap
        IF plan:CandidateBitmaps:TryGetValue(dependencies[0], OUT existingBitmap)
            existingBitmap:And(candidateBitmap)
        ELSE
            plan:CandidateBitmaps[dependencies[0]] := candidateBitmap
        ENDIF
        RETURN

    PRIVATE STATIC METHOD IsOptimizable(expression AS SqlExpressionContext, tableAliases AS Dictionary<STRING, STRING>) AS LOGIC
        // An expression is optimizable if it depends on at most one table and contains comparisons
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
            LOCAL dependencies := expression:GetTableDependencies(tableAliases) as IList<STRING>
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

        // For prefix expressions, check the inner expression
        IF expression IS SqlPrefixExpressionContext VAR prefixExpr
            RETURN IsOptimizable(prefixExpr:Expr, tableAliases)
        ENDIF

        // Default to not optimizable
        RETURN FALSE

    PRIVATE STATIC METHOD EvaluateOptimizableExpression(expression AS SqlExpressionContext, recordCount AS LONG, tableAliases AS Dictionary<STRING, STRING>) AS RecordBitmap
        LOCAL result := RecordBitmap{} as RecordBitmap
        result:Length := recordCount

        TRY
            // Handle compare expressions (field = value, field > value, etc.)
            IF expression IS SqlCompareExpressionContext VAR compExpr
                RETURN EvaluateCompareExpression(compExpr, recordCount, tableAliases)
            ENDIF

            // Handle parenthesized expressions
            IF expression IS SqlParenExpressionContext VAR parenExpr
                RETURN EvaluateOptimizableExpression(parenExpr:Expr, recordCount, tableAliases)
            ENDIF

            // Handle logic expressions (AND, OR)
            IF expression IS SqlLogicExpressionContext VAR logicExpr
                RETURN EvaluateLogicExpression(logicExpr, recordCount, tableAliases)
            ENDIF

            // Handle prefix expressions (NOT)
            IF expression IS SqlPrefixExpressionContext VAR prefixExpr
                RETURN EvaluatePrefixExpression(prefixExpr, recordCount, tableAliases)
            ENDIF

            // For other cases, evaluate using codeblock fallback
            result:Fill()
        CATCH AS Exception
            result:Fill()  // On error, include all records (safe fallback)
        END TRY

        RETURN result

    PRIVATE STATIC METHOD TryExtractSimpleComparison(compareExpr AS SqlCompareExpressionContext, ;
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

        LOCAL fieldName AS STRING
        IF fieldExpr IS SqlNameExpressionContext VAR nameExpression
            fieldName := nameExpression:Name
        ELSE
            fieldName := fieldExpr:ToString()
        ENDIF

        info := SimpleComparisonInfo{}
        info:TableName := tableName
        info:FieldExpression := fieldExpr
        info:FieldName := fieldName
        info:InvariantExpression := invariantExpr
        info:NormalizedOperator := normalizedOp
        RETURN TRUE

    PRIVATE STATIC METHOD EvaluateCompareExpression(compareExpr AS SqlCompareExpressionContext, recordCount AS LONG, tableAliases AS Dictionary<STRING, STRING>) AS RecordBitmap
        LOCAL result := RecordBitmap{} AS RecordBitmap
        result:Length := recordCount

        LOCAL comparison AS SimpleComparisonInfo
        IF !TryExtractSimpleComparison(compareExpr, tableAliases, OUT comparison)
            result:Fill()
            RETURN result
        ENDIF

        LOCAL tableName := comparison:TableName AS STRING
        LOCAL savedArea := DbSelect() AS DWORD
        LOCAL openedByOptimizer := FALSE AS LOGIC

        IF !DbSelectArea(tableName)
            IF !DbUseArea(TRUE, "DBFVFP", tableName, tableName, TRUE, FALSE)
                result:Fill()
                RETURN result
            ENDIF
            openedByOptimizer := TRUE
        ENDIF

        LOCAL savedFilterActive := FALSE AS LOGIC
        LOCAL savedFilterBlock := NULL AS ICodeblock
        LOCAL savedFilterText := "" AS STRING
        LOCAL savedRecordNumber := (LONG)(tableName)->RecNo() AS LONG
        VAR rddObject := DbInfo(DBI_RDD_OBJECT)
        IF rddObject IS Workarea VAR workarea
            IF workarea:FilterInfo != NULL
                savedFilterActive := workarea:FilterInfo:Active
                savedFilterBlock := workarea:FilterInfo:FilterBlock
                savedFilterText := workarea:FilterInfo:FilterText
            ENDIF
        ENDIF

        TRY
            // Match the scan fallback below: candidate generation evaluates
            // the SQL predicate over the full table, independent of a
            // pre-existing workarea filter. The original filter is restored
            // in FINALLY after candidate construction.
            (tableName)->DbSetFilter(NULL)

            // Check if there are any orders/indexes available for optimization
            LOCAL orderCount := DbOrderInfo(DBOI_ORDERCOUNT, 0, 0) AS LONG

            IF orderCount > 0
                TRY
                    VAR bitmap := EvaluateWithIndex(comparison, recordCount)
                    IF bitmap != NULL
                        RETURN bitmap
                    ENDIF
                CATCH AS Exception
                    // If index-based evaluation fails, fall back to filter approach
                    NOP
                END TRY
            ENDIF

            LOCAL opSymbol := "" AS STRING
            SWITCH comparison:NormalizedOperator
            CASE XTokenType.EQ
                opSymbol := "="
            CASE XTokenType.EEQ
                opSymbol := "=="
            CASE XTokenType.NEQ
                opSymbol := "<>"
            CASE XTokenType.LT
                opSymbol := "<"
            CASE XTokenType.GT
                opSymbol := ">"
            CASE XTokenType.LTE
                opSymbol := "<="
            CASE XTokenType.GTE
                opSymbol := ">="
            END SWITCH

            // Use MCompile to evaluate the invariant expression and build filter
            LOCAL macroValue := "" AS STRING
            TRY
                VAR cb := MCompile(comparison:InvariantExpression:ToString())
                IF cb != NULL
                    LOCAL val := (OBJECT)cb:Eval(NULL) AS OBJECT
                    IF val != NULL
                        macroValue := IIF(UsualType(val) == __UsualType.String, ;
                            Chr(34) + AllTrim((STRING)val) + Chr(34), val:ToString())
                    ENDIF
                ENDIF
            CATCH AS Exception
                macroValue := comparison:InvariantExpression:ToResolvedString(tableAliases)
            END TRY

            LOCAL filterExpr := comparison:FieldName + " " + opSymbol + " " + macroValue AS STRING

            // Apply filter and scan records
            DbSetFilter(NULL)
            (tableName)->DbSetFilter(filterExpr)
            (tableName)->DbGoTop()

            DO WHILE !(tableName)->Eof()
                VAR recNo := (LONG)(tableName)->RecNo()
                result:SetMatchState(recNo, RecordBitmap.RecordMatchState.Match)
                (tableName)->DbSkip(1)
            ENDDO

        FINALLY
            IF openedByOptimizer
                IF DbSelectArea(tableName)
                    DbCloseArea()
                ENDIF
            ELSE
                // Restore the caller's table filter and record position.
                IF savedFilterActive
                    (tableName)->DbSetFilter(savedFilterBlock, savedFilterText)
                ELSE
                    (tableName)->DbSetFilter(NULL)
                ENDIF

                IF savedRecordNumber > 0
                    (tableName)->DbGoto(savedRecordNumber)
                ENDIF
            ENDIF

            IF savedArea > 0
                DbSelectArea(savedArea)
            ENDIF
        END TRY

        RETURN result

    PRIVATE STATIC METHOD EvaluateLogicExpression(logicExpr AS SqlLogicExpressionContext, recordCount AS LONG, tableAliases AS Dictionary<STRING, STRING>) AS RecordBitmap
        LOCAL leftBitmap := EvaluateOptimizableExpression(logicExpr:Left, recordCount, tableAliases) AS RecordBitmap
        LOCAL rightBitmap := EvaluateOptimizableExpression(logicExpr:Right, recordCount, tableAliases) AS RecordBitmap

        // Apply the logical operator to combine the bitmaps
        SWITCH logicExpr:Op:Type
        CASE XTokenType.AND
            leftBitmap:And(rightBitmap)
        CASE XTokenType.OR
            leftBitmap:Or(rightBitmap)
        OTHERWISE
            leftBitmap:And(rightBitmap)  // Default to AND
        END SWITCH

        RETURN leftBitmap

    PRIVATE STATIC METHOD EvaluatePrefixExpression(prefixExpr AS SqlPrefixExpressionContext, recordCount AS LONG, tableAliases AS Dictionary<STRING, STRING>) AS RecordBitmap
        LOCAL innerBitmap := EvaluateOptimizableExpression(prefixExpr:Expr, recordCount, tableAliases) AS RecordBitmap

        // Apply the prefix operator (currently only NOT is supported)
        SWITCH prefixExpr:Op:Type
        CASE XTokenType.NOT
            innerBitmap:Not()
        OTHERWISE
            NOP
        END SWITCH

        RETURN innerBitmap

    PRIVATE STATIC METHOD EvaluateWithIndex(comparison AS SimpleComparisonInfo, recordCount AS LONG) AS RecordBitmap
        LOCAL opText := comparison:NormalizedOperator AS XTokenType
        IF opText != XTokenType.EQ .AND. opText != XTokenType.LT .AND. ;
           opText != XTokenType.LTE .AND. opText != XTokenType.GT .AND. opText != XTokenType.GTE
            RETURN NULL
        ENDIF
        IF !(comparison:FieldExpression IS SqlNameExpressionContext) .OR. String.IsNullOrEmpty(comparison:FieldName)
            RETURN NULL
        ENDIF

        LOCAL invariantValue := TryEvaluateIndexInvariant(comparison:InvariantExpression) AS OBJECT
        IF invariantValue == NULL
            RETURN NULL
        ENDIF

        // A seek uses the currently selected order. Do not use it unless that
        // order is a plain, unfiltered, unscoped key on this exact field.
        LOCAL tableName := comparison:TableName AS STRING
        IF !SqlIndexHelper.IsActiveSimpleFieldOrder(tableName, comparison:FieldName, FALSE)
            RETURN NULL
        ENDIF
        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)

        LOCAL result := RecordBitmap{} AS RecordBitmap
        result:Length := recordCount

        IF opText == XTokenType.EQ
            // Seek both ends of the duplicate run. The bitmap remains keyed by
            // physical RecNo so results from different index orders compose.
            IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(invariantValue, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) })
                RETURN NULL
            ENDIF
            RETURN result
        ENDIF

        LOCAL descending := (LOGIC)(tableName)->DbOrderInfo(DBOI_ISDESC, "", NIL) AS LOGIC
        LOCAL skipDirection := 1 AS LONG
        LOCAL seekLast := FALSE AS LOGIC
        SWITCH opText
        CASE XTokenType.LT
            seekLast := FALSE
            skipDirection := -1
        CASE XTokenType.LTE
            seekLast := TRUE
            skipDirection := -1
        CASE XTokenType.GT
            seekLast := TRUE
            skipDirection := 1
        CASE XTokenType.GTE
            seekLast := FALSE
            skipDirection := 1
        END SWITCH
        CoreDb.Seek(invariantValue, TRUE, seekLast)
        IF descending
            skipDirection := -skipDirection
        ENDIF
        IF opText == XTokenType.LT .OR. opText == XTokenType.GT
            CoreDb.Skip(skipDirection)
        ENDIF
        DO WHILE !CoreDb.Eof() .AND. !CoreDb.Bof()
            VAR physicalRecNo := (LONG)CoreDb.Recno()
            result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match)
            CoreDb.Skip(skipDirection)
        ENDDO

        RETURN result

    PRIVATE STATIC METHOD TryEvaluateIndexInvariant(expression AS SqlExpressionContext) AS OBJECT
        IF !IsInvariantExpression(expression)
            RETURN NULL
        ENDIF
        TRY
            VAR evaluated := Evaluate(expression:ToString())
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

