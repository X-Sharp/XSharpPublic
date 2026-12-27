//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

// A scalar set leaves the projection buffer free for the next row or TOP candidate.
INTERNAL SEALED CLASS SqlDistinctValues
    PRIVATE _integers := HashSet<INT>{} AS HashSet<INT>
    PRIVATE INITONLY _values AS HashSet<USUAL>
    PRIVATE INITONLY _disk AS SqlGroupedSet

    INTERNAL CONSTRUCTOR(comparer AS SqlEqualityValueComparer)
        IF SqlTemporaryStorage.HashStorage == NULL
            SELF:_values := HashSet<USUAL>{comparer}
        ELSE
            SELF:_disk := SqlGroupedSet{comparer}
        ENDIF

    INTERNAL METHOD Add(value AS USUAL) AS LOGIC
        IF SELF:_disk != NULL
            RETURN SELF:_disk:Add(0, value)
        ENDIF
        IF SELF:_integers != NULL .AND. !SqlExpressionPlan.IsUnknown(value)
            IF UsualType(value) == __UsualType.Long
                RETURN SELF:_integers:Add((INT)value)
            ENDIF
            // Expressions can change numeric type. Compare all keys in the same set from here on.
            FOREACH VAR key IN SELF:_integers
                SELF:_values:Add(key)
            NEXT
            SELF:_integers := NULL
        ENDIF
        RETURN SELF:_values:Add(value)
END CLASS

/// Output configuration and accumulation buffers for SELECT finalization.
INTERNAL CLASS SqlSelectOutputPlan
    INTERNAL ResultTable AS STRING
    INTERNAL WriteAlias AS STRING
    INTERNAL WriteCursor AS SqlOwnedCursor
    INTERNAL PROPERTY WriteRdd AS IRdd GET SELF:WriteCursor:Rdd
    INTERNAL SelfReplacing AS LOGIC
    INTERNAL OriginalCursor AS SqlOwnedCursor
    INTERNAL PROPERTY OriginalTarget AS IRdd GET SELF:OriginalCursor:Rdd
    INTERNAL ExistingResultArea AS DWORD
    INTERNAL FieldList AS SqlFieldDefinition[]
    INTERNAL Projections AS List<SqlSelectProjection>
    INTERNAL HasDynamicProjections AS LOGIC
    INTERNAL UnresolvedDynamicCount AS INT
    INTERNAL PendingDynamicRows AS SqlValueRows
    INTERNAL PROPERTY CursorCreated AS LOGIC GET SELF:WriteRdd != NULL
    INTERNAL DistinctComparer AS SqlEqualityKeyComparer
    INTERNAL PROPERTY IsDistinct AS LOGIC GET SELF:DistinctComparer != NULL
    INTERNAL MaxRecords AS LONG
    INTERNAL TopPercent AS LOGIC
    INTERNAL TopPercentValue AS REAL8
    INTERNAL HasOrderBy AS LOGIC
    INTERNAL BufferRows AS LOGIC
    INTERNAL OrderCodeBlocks AS List<SqlExpressionPlan>
    INTERNAL OrderNeedsSubqueryRefresh AS LOGIC[]
    INTERNAL OrderProjectionIndices AS INT[]
    INTERNAL OrderedRows AS SqlResultRows
    INTERNAL TopRows AS SqlTopRows
    INTERNAL WrittenRowCount AS LONG
    INTERNAL UnionBranch AS LOGIC
    INTERNAL RawValues AS SqlScalarRows
    PRIVATE _scalar AS LOGIC
    PRIVATE _mixed AS LOGIC
    PRIVATE _numeric AS LOGIC

    INTERNAL METHOD CaptureSubquery(subquery AS SqlSubqueryCursorExecution) AS VOID
        IF SELF:FieldList:Length != 1 .OR. ;
           (!SELF:UnionBranch .AND. (subquery == NULL .OR. subquery:Kind == SqlInMemorySubqueryKind.Exists))
            RETURN
        ENDIF
        VAR column := SELF:FieldList[1]
        IF RuntimeState.Dialect == XSharpDialect.FoxPro .AND. ;
           (column?:FieldType == DbFieldType.Number .OR. column?:FieldType == DbFieldType.Float)
            // UNION has already checked each branch's casts before the merge.
            IF SELF:Projections == NULL
                SELF:_numeric := TRUE
            ELSE
                VAR operand := SqlEngine.SubqueryStorageOperand(SELF:Projections[0]:Expression)
                SELF:_numeric := !(operand IS SqlNameExpressionContext .OR. operand IS SqlCastExpressionContext)
            ENDIF
        ENDIF
        SELF:_mixed := subquery?:Result:MembershipType != NULL
        IF SELF:_mixed .OR. SELF:_numeric .OR. column?:FieldType == DbFieldType.VarChar
            SELF:RawValues := SqlScalarRows{}
            IF subquery != NULL
                SELF:_scalar := subquery:Kind == SqlInMemorySubqueryKind.Scalar
                subquery:RawValues := SELF:RawValues
            ENDIF
        ENDIF
        RETURN

    INTERNAL METHOD PercentLimit(total AS LONG) AS LONG
        VAR count := (LONG)Math.Ceiling(total * SELF:TopPercentValue / 100.0)
        RETURN Math.Min(total, Math.Max(0, count))

    INTERNAL METHOD PrepareDistinct(aggregateMode AS LOGIC, distinctRows OUT SqlKeySet, ;
        distinctValues OUT SqlDistinctValues) AS VOID
        // Full sorts retain every projection anyway. Pending dynamic rows also own their arrays.
        distinctRows := NULL
        distinctValues := NULL
        IF SELF:IsDistinct
            IF !aggregateMode .AND. SELF:Projections:Count == 1 .AND. !SELF:HasDynamicProjections .AND. ;
               (!SELF:BufferRows .OR. SELF:TopRows != NULL)
                distinctValues := SqlDistinctValues{SELF:DistinctComparer:ElementComparer}
            ELSE
                distinctRows := SqlKeySet{SELF:DistinctComparer}
            ENDIF
        ENDIF
        RETURN

    INTERNAL METHOD Collect(row AS SqlSelectResultRow) AS SqlSelectResultRow
        IF SELF:TopRows != NULL
            RETURN SELF:TopRows:Add(row)
        ENDIF
        SELF:OrderedRows:Add(row)
        RETURN NULL

    INTERNAL METHOD RowsToWrite() AS LONG
        LOCAL totalRows := SELF:OrderedRows:Count AS LONG
        LOCAL rowsToWrite := totalRows AS LONG
        IF SELF:TopPercent
            rowsToWrite := SELF:PercentLimit(totalRows)
        ELSEIF SELF:MaxRecords > 0
            rowsToWrite := Math.Min(totalRows, SELF:MaxRecords)
        ENDIF
        // VFP 9 TOP with ORDER BY includes all rows tying with the Nth sort key.
        IF SELF:HasOrderBy .AND. (SELF:MaxRecords > 0 .OR. SELF:TopPercent) .AND. ;
           rowsToWrite > 0 .AND. rowsToWrite < totalRows
            VAR boundaryRow := SELF:OrderedRows[(INT)rowsToWrite - 1]
            DO WHILE rowsToWrite < totalRows .AND. ;
                     SqlSelectResultRowComparer.AreSortKeysEqual(boundaryRow, SELF:OrderedRows[(INT)rowsToWrite])
                rowsToWrite++
            ENDDO
        ENDIF
        RETURN rowsToWrite

    INTERNAL METHOD AppendRow(rdd AS IRdd, values AS USUAL[]) AS VOID
        // Computed numbers have already taken their projected scale. The
        // temporary cursor supplies cardinality and UNION record positions only.
        IF SELF:_numeric .AND. values[1]:IsNumeric
            SqlWorkarea.AppendChecked(rdd, TRUE)
        ELSEIF !SELF:_mixed
            SqlCursor.AppendResult(rdd, SELF:FieldList, values)
        ENDIF
        // Capture the final values after DISTINCT, sorting and TOP.
        IF SELF:RawValues != NULL .AND. (SELF:WrittenRowCount == 0 .OR. !SELF:_scalar)
            SELF:RawValues:Add(IIF(IsNil(values[1]), SqlValue.NullValue, values[1]))
        ENDIF
        SELF:WrittenRowCount++
        RETURN

    INTERNAL METHOD WriteOrderedRows(count AS INT) AS VOID
        FOR VAR i := 0 TO count - 1
            SELF:AppendRow(SELF:WriteRdd, SELF:OrderedRows[i]:Values)
        NEXT
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD IsSourceTableName(tableNames AS IList<STRING>, candidate AS STRING) AS LOGIC
        FOR LOCAL i := 1 AS DWORD TO tableNames:Count
            IF String.Equals(tableNames[(INT)i - 1], candidate, StringComparison.OrdinalIgnoreCase)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD BindSelectTarget(state AS SqlSelectExecutionState) AS VOID
        VAR plan := state:OutputPlan
        plan:ResultTable := SelectResultAlias(state:SelectContext)
        plan:OriginalCursor := SqlOwnedCursor{SqlWorkarea.TryGetRdd(plan:ResultTable)}
        plan:SelfReplacing := IsSourceTableName(state:TableNames, plan:ResultTable)
        plan:WriteAlias := IIF(plan:SelfReplacing, SqlTemporaryNames.NewAlias("SELF"), plan:ResultTable)
        RETURN

    PRIVATE STATIC METHOD CloseFailedOutput(outputPlan AS SqlSelectOutputPlan, failure AS Exception) AS VOID
        IF outputPlan != NULL .AND. outputPlan:CursorCreated
            // VFP closes the target once replacement has started.
            LOCAL errors := NULL AS List<Exception>
            outputPlan:WriteCursor:TryClose(REF errors)
            IF outputPlan:SelfReplacing
                outputPlan:OriginalCursor:TryClose(REF errors)
            ENDIF
            SqlCleanup.ThrowFailures(errors, failure)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD PrepareSelectOutputPlan(state AS SqlSelectExecutionState, ;
        expressionContext AS SqlExpressionEvaluationContext) AS VOID
        VAR selectCtx := state:SelectContext
        VAR plan := state:OutputPlan
        VAR projections := plan:Projections
        IF !state:AggregateMode
            CompileProjectionEvaluators(projections, expressionContext)
        ENDIF
        LOCAL dynamicCount := 0 AS INT
        FOREACH VAR projection IN projections
            IF projection:NeedsDynamicType
                dynamicCount++
            ENDIF
        NEXT
        plan:UnresolvedDynamicCount := dynamicCount
        plan:HasDynamicProjections := dynamicCount > 0
        IF plan:HasDynamicProjections
            plan:PendingDynamicRows := SqlValueRows{}
        ENDIF
        IF selectCtx:IsDistinct
            // Capture collation before evaluating TOP, even when the set is built later.
            plan:DistinctComparer := SqlEqualityKeyComparer{}
        ENDIF

        EvaluateTopSpecification(selectCtx, expressionContext, OUT plan:MaxRecords, OUT plan:TopPercent, OUT plan:TopPercentValue)

        // Compile grouped expressions after aggregate input sharing has finalized the slots.
        // TOP belongs to the source scope and must be checked before ORDER BY.
        IF state:AggregateMode
            state:GroupScope := SqlGroupEvaluationScope{selectCtx, state:AggregationContext}
            expressionContext := SqlExpressionEvaluationContext{state:ChildCorrelationScope:AliasScope, ;
                state:SubqueryResults, state:GroupScope, expressionContext:NullExtendedTables, TRUE}
        ENDIF
        IF selectCtx:HavingClause != NULL
            expressionContext:GroupColumnError := SqlErrorCode.InvalidHavingClause
            state:HavingCodeBlock := SqlExpressionExecutor.CompilePredicate(selectCtx:HavingClause, expressionContext)
            expressionContext:GroupColumnError := SqlErrorCode.InvalidGroupByClause
        ENDIF
        IF state:AggregateMode
            CompileProjectionEvaluators(projections, expressionContext)
        ENDIF
        plan:HasOrderBy := selectCtx:OrderByClause:Count > 0
        plan:OrderCodeBlocks := List<SqlExpressionPlan>{selectCtx:OrderByClause:Count}
        plan:OrderProjectionIndices := INT[]{selectCtx:OrderByClause:Count}
        plan:OrderedRows := SqlResultRows{plan:IsDistinct .OR. state:AggregateMode}
        IF plan:HasOrderBy
            expressionContext:GroupColumnError := SqlErrorCode.InvalidOrderByClause
            FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
                VAR orderItem := selectCtx:OrderByClause[orderIndex]
                VAR projIdx := ResolveOrderByProjectionIndex(orderItem:Expression, projections, selectCtx:TableAliases)
                plan:OrderProjectionIndices[orderIndex + 1] := projIdx
                IF projIdx > 0
                    plan:OrderCodeBlocks:Add(NULL)
                ELSE
                    ValidateColumns(orderItem:Expression, state:ChildCorrelationScope:AliasScope, selectCtx)
                    plan:OrderCodeBlocks:Add(SqlExpressionExecutor.CompileValue( ;
                        orderItem:Expression, expressionContext))
                ENDIF
            NEXT
            expressionContext:GroupColumnError := SqlErrorCode.InvalidGroupByClause
        ENDIF
        RETURN
END CLASS

END NAMESPACE
