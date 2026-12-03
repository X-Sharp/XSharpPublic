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
    INTERNAL FieldOnRight AS LOGIC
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
            // A bitmap can represent a subtree over one table. If the whole AND is
            // ineligible, visit each side independently to extract safe conjuncts.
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

        VAR candidateBitmap := TryEvaluateExpression(expression, recordCount, tableAliases, FALSE)
        IF candidateBitmap == NULL
            RETURN
        ENDIF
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

            IF expression IS SqlLogicExpressionContext VAR logicExpr
                IF logicExpr:Op:Type == XTokenType.AND
                    VAR leftBitmap := TryEvaluateExpression(logicExpr:Left, recordCount, tableAliases, indexOnly)
                    VAR rightBitmap := TryEvaluateExpression(logicExpr:Right, recordCount, tableAliases, indexOnly)
                    IF leftBitmap != NULL .AND. rightBitmap != NULL
                        // Only combine bitmaps from the same single-table domain.
                        IF logicExpr:GetTableDependencies(tableAliases):Count == 1
                            leftBitmap:And(rightBitmap)
                            RETURN leftBitmap
                        ENDIF
                        RETURN NULL
                    ELSEIF leftBitmap != NULL .AND. logicExpr:Left:GetTableDependencies(tableAliases):Count == 1
                        RETURN leftBitmap
                    ELSEIF rightBitmap != NULL .AND. logicExpr:Right:GetTableDependencies(tableAliases):Count == 1
                        RETURN rightBitmap
                    ENDIF
                    RETURN NULL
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
        info:FieldOnRight := fieldOnRight
        RETURN TRUE

    PRIVATE STATIC METHOD EvaluateCompareExpression(compareExpr AS SqlCompareExpressionContext, ;
        recordCount AS LONG, tableAliases AS Dictionary<STRING, STRING>, indexOnly AS LOGIC) AS RecordBitmap
        LOCAL comparison AS SimpleComparisonInfo
        IF !TryExtractSimpleComparison(compareExpr, tableAliases, OUT comparison)
            RETURN NULL
        ENDIF

        LOCAL tableName := comparison:TableName AS STRING
        LOCAL savedArea := DbSelect() AS DWORD
        LOCAL openedByOptimizer := FALSE AS LOGIC

        IF !DbSelectArea(tableName)
            IF !DbUseArea(TRUE, "DBFVFP", tableName, tableName, TRUE, FALSE)
                RETURN NULL
            ENDIF
            openedByOptimizer := TRUE
        ENDIF

        LOCAL savedFilterActive := FALSE AS LOGIC
        LOCAL savedFilterBlock := NULL AS ICodeblock
        LOCAL savedFilterText := "" AS STRING
        LOCAL savedRecordNumber := (LONG)(tableName)->RecNo() AS LONG
        LOCAL savedOrder := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) AS LONG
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

            // Check if any open index tag is eligible for Rushmore optimization.
            LOCAL orderCount := (LONG)DbOrderInfo(DBOI_ORDERCOUNT, "", NIL) AS LONG
            IF orderCount > 0
                TRY
                    VAR bitmap := EvaluateWithIndex(comparison, recordCount, savedOrder)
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
            IF openedByOptimizer
                IF DbSelectArea(tableName)
                    DbCloseArea()
                ENDIF
            ELSE
                IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != savedOrder
                    DbSetOrder(savedOrder)
                ENDIF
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

    PRIVATE STATIC METHOD EvaluateWithIndex(comparison AS SimpleComparisonInfo, recordCount AS LONG, ;
        savedOrder AS LONG) AS RecordBitmap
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

        IF RuntimeState.FloatDelta != 0
            LOCAL descriptor := (STRING)DbFieldInfo(DBS_TYPE, FieldPos(comparison:FieldName)) AS STRING
            IF !String.IsNullOrEmpty(descriptor) .AND. (descriptor[0] == c'N' .OR. ;
                descriptor[0] == c'B' .OR. descriptor[0] == c'F')
                RETURN NULL
            ENDIF
        ENDIF

        // Nullable CDX integer tags encode a four-byte integer after the NULL marker.
        // Leave other value types to the predicate evaluator to preserve range boundaries.
        IF !(invariantValue IS LONG)
            LOCAL fieldType := (STRING)DbFieldInfo(DBS_TYPE, FieldPos(comparison:FieldName)) AS STRING
            IF fieldType != NULL .AND. fieldType:StartsWith("I:0", StringComparison.Ordinal)
                RETURN NULL
            ENDIF
        ENDIF

        // For character index seeks, only optimize under default MACHINE collation.
        IF invariantValue IS STRING
            LOCAL foxCollation := RuntimeState.GetValue<STRING>(Set.CollateFox) AS STRING
            IF !String.IsNullOrEmpty(foxCollation) .AND. ;
               !String.Equals(foxCollation, "MACHINE", StringComparison.OrdinalIgnoreCase)
                RETURN NULL
            ENDIF
        ENDIF

        // Rushmore multi-tag discovery: find any open non-unique, unfiltered,
        // unscoped index tag on this field (preferring the active order).
        LOCAL tableName := comparison:TableName AS STRING
        LOCAL tagOrder := SqlIndexHelper.FindSimpleFieldOrder(tableName, comparison:FieldName, FALSE) AS LONG
        IF tagOrder <= 0
            RETURN NULL
        ENDIF
        IF tagOrder != savedOrder
            DbSetOrder(tagOrder)
        ENDIF
        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)

        LOCAL result := RecordBitmap{} AS RecordBitmap
        result:Length := recordCount

        IF opText == XTokenType.EQ
            // Collect duplicate run via physical RecNo so bitmaps from different
            // index orders compose cleanly.
            IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(invariantValue, recordCount, ;
                { physicalRecNo => result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match) }, ;
                comparison:FieldName)
                RETURN NULL
            ENDIF
            RETURN result
        ENDIF

        // Use exact Seek(soft=FALSE) for inclusive/exclusive hit boundaries and
        // Seek(soft=TRUE, last=descending) on misses so DbfCdx always uses its
        // deterministic forward softseek (internal Last=FALSE) without stepping
        // backward on miss.
        LOCAL descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", tagOrder) AS LOGIC
        LOCAL skipDirection AS LONG
        IF !descending
            SWITCH opText
            CASE XTokenType.GTE
                CoreDb.Seek(invariantValue, TRUE, FALSE)
                skipDirection := 1
            CASE XTokenType.GT
                CoreDb.Seek(invariantValue, FALSE, TRUE)
                IF CoreDb.Found()
                    CoreDb.Skip(1)
                ELSE
                    CoreDb.Seek(invariantValue, TRUE, FALSE)
                ENDIF
                skipDirection := 1
            CASE XTokenType.LT
                CoreDb.Seek(invariantValue, TRUE, FALSE)
                IF CoreDb.Eof()
                    CoreDb.GoBottom()
                ELSE
                    CoreDb.Skip(-1)
                ENDIF
                skipDirection := -1
            CASE XTokenType.LTE
                CoreDb.Seek(invariantValue, FALSE, TRUE)
                IF !CoreDb.Found()
                    CoreDb.Seek(invariantValue, TRUE, FALSE)
                    IF CoreDb.Eof()
                        CoreDb.GoBottom()
                    ELSE
                        CoreDb.Skip(-1)
                    ENDIF
                ENDIF
                skipDirection := -1
            OTHERWISE
                RETURN NULL
            END SWITCH
        ELSE
            // Descending index: Top holds largest keys, Bottom holds smallest keys.
            // Seek(val, TRUE, TRUE) maps to internal Last=FALSE in DbfCdx, landing on
            // the smallest key >= val (or EOF if all keys are < val).
            SWITCH opText
            CASE XTokenType.GTE
                CoreDb.Seek(invariantValue, TRUE, TRUE)
                skipDirection := -1
            CASE XTokenType.GT
                CoreDb.Seek(invariantValue, FALSE, FALSE)
                IF CoreDb.Found()
                    CoreDb.Skip(-1)
                ELSE
                    CoreDb.Seek(invariantValue, TRUE, TRUE)
                ENDIF
                skipDirection := -1
            CASE XTokenType.LT
                CoreDb.Seek(invariantValue, TRUE, TRUE)
                IF CoreDb.Eof()
                    CoreDb.GoTop()
                ELSE
                    CoreDb.Skip(1)
                ENDIF
                skipDirection := 1
            CASE XTokenType.LTE
                CoreDb.Seek(invariantValue, FALSE, FALSE)
                IF !CoreDb.Found()
                    CoreDb.Seek(invariantValue, TRUE, TRUE)
                    IF CoreDb.Eof()
                        CoreDb.GoTop()
                    ELSE
                        CoreDb.Skip(1)
                    ENDIF
                ENDIF
                skipDirection := 1
            OTHERWISE
                RETURN NULL
            END SWITCH
        ENDIF

        DO WHILE !CoreDb.Eof() .AND. !CoreDb.Bof()
            VAR physicalRecNo := (LONG)CoreDb.Recno()
            result:SetMatchState(physicalRecNo, RecordBitmap.RecordMatchState.Match)
            CoreDb.Skip(skipDirection)
        ENDDO

        RETURN result

    INTERNAL STATIC METHOD TryEvaluateIndexInvariant(expression AS SqlExpressionContext) AS OBJECT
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

