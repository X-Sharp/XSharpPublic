//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using XSharp.Data
using XSharp.Data.Query
using XSharp.Parsers
using XSharp.Internal
using XSharp.RDD
using XSharp.RDD.Support
using XSharp.RDD.Enums
using System.Collections.Generic
using System.IO
using System.Linq
using System.Text
using System.Text.RegularExpressions

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlSelectResultRow
    PUBLIC PROPERTY Values AS USUAL[] AUTO
    PUBLIC PROPERTY SortValues AS USUAL[] AUTO
    PUBLIC PROPERTY Sequence AS LONG AUTO

    INTERNAL CONSTRUCTOR(values AS USUAL[], sortValues AS USUAL[], sequence AS LONG)
        SELF:Values := values
        SELF:SortValues := sortValues
        SELF:Sequence := sequence
        RETURN
END CLASS

INTERNAL CLASS SqlSelectResultRowComparer IMPLEMENTS IComparer<SqlSelectResultRow>
    PRIVATE _orderBy AS IList<FoxOrderByItem>

    INTERNAL CONSTRUCTOR(orderBy AS IList<FoxOrderByItem>)
        SELF:_orderBy := orderBy
        RETURN

    PUBLIC METHOD Compare(left AS SqlSelectResultRow, right AS SqlSelectResultRow) AS INT
        FOR LOCAL i := 0 AS INT UPTO _orderBy:Count - 1
            VAR difference := left:SortValues[i+1]:CompareTo(right:SortValues[i+1])
            IF difference != 0
                RETURN IIF(_orderBy[i]:Descending, -difference, difference)
            ENDIF
        NEXT
        RETURN left:Sequence:CompareTo(right:Sequence)
END CLASS

INTERNAL STATIC CLASS SqlOptimizationDiagnostics
    INTERNAL STATIC CorrelatedInPlans AS INT
    INTERNAL STATIC HashJoins AS INT
    INTERNAL STATIC ExistsExecutions AS INT
    INTERNAL STATIC ScalarExecutions AS INT
    INTERNAL STATIC CorrelatedScalarCachePlans AS INT
    INTERNAL STATIC CorrelatedScalarCacheHits AS INT
    INTERNAL STATIC CorrelatedScalarNullKeys AS INT
    INTERNAL STATIC MembershipBitmaps AS INT
    INTERNAL STATIC MembershipCandidates AS INT
    INTERNAL STATIC MembershipScanned AS INT
    INTERNAL STATIC DerivedTableExecutions AS INT
END CLASS


INTERNAL CLASS SqlEqualityKeyComparer IMPLEMENTS IEqualityComparer<USUAL[]>
    PUBLIC METHOD Equals(left AS USUAL[], right AS USUAL[]) AS LOGIC
        IF left == right
            RETURN TRUE
        ENDIF
        IF left == NULL .OR. right == NULL .OR. left:Length != right:Length
            RETURN FALSE
        ENDIF
        FOR LOCAL i := 1 AS INT TO left:Length
            IF left[i]:IsNull .OR. right[i]:IsNull
                IF left[i]:IsNull != right[i]:IsNull
                    RETURN FALSE
                ENDIF
            ELSEIF UsualType(left[i]) == __UsualType.String .AND. UsualType(right[i]) == __UsualType.String
                IF !String.Equals(left[i]:ToString(), right[i]:ToString(), StringComparison.Ordinal)
                    RETURN FALSE
                ENDIF
            ELSEIF !EqualityComparer<USUAL>.Default:Equals(left[i], right[i])
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PUBLIC METHOD GetHashCode(values AS USUAL[]) AS INT
        IF values == NULL
            RETURN 0
        ENDIF
        LOCAL hash := 17 AS LONG
        FOR LOCAL i := 1 AS INT TO values:Length
            LOCAL componentHash AS INT
            IF values[i]:IsNull
                componentHash := 0
            ELSEIF UsualType(values[i]) == __UsualType.String
                componentHash := StringComparer.Ordinal:GetHashCode(values[i]:ToString())
            ELSEIF values[i]:IsNumeric
                // Numeric USUAL values can compare equal across CLR numeric
                // types (for example LONG and FLOAT), so hash their common
                // numeric value rather than the backing type's hash code.
                componentHash := Convert.ToDouble(values[i]:Value):GetHashCode()
            ELSE
                componentHash := EqualityComparer<USUAL>.Default:GetHashCode(values[i])
            ENDIF
            hash := (hash * 31 + componentHash) % 2147483647
        NEXT
        RETURN (INT)hash
END CLASS

/// Runtime switches used by the embedded SQL implementation.
PUBLIC STATIC CLASS EmbeddedSqlRuntimeOptions
    PUBLIC CONST DisableOptimizationsSwitch := "XSharp.VFP.EmbeddedSql.DisableOptimizations" AS STRING
    PUBLIC CONST DisableOutOfScopeJoinWorkAreaCompatibilitySwitch := ;
        "XSharp.VFP.EmbeddedSql.DisableOutOfScopeJoinWorkAreaCompatibility" AS STRING

    PUBLIC STATIC METHOD OptimizationsEnabled() AS LOGIC
        LOCAL disabled := FALSE AS LOGIC
        AppContext.TryGetSwitch(DisableOptimizationsSwitch, OUT disabled)
        RETURN !disabled

    PUBLIC STATIC METHOD OutOfScopeJoinWorkAreaCompatibilityEnabled() AS LOGIC
        LOCAL disabled := FALSE AS LOGIC
        AppContext.TryGetSwitch(DisableOutOfScopeJoinWorkAreaCompatibilitySwitch, OUT disabled)
        RETURN !disabled
END CLASS

INTERNAL CLASS SqlDerivedTableExecution
    INTERNAL SourceIndex AS INT
    INTERNAL Alias AS STRING
    INTERNAL CursorName AS STRING
    INTERNAL OriginalTableName AS STRING
    INTERNAL OriginalAliasTarget AS STRING
    INTERNAL OriginalJoinTableName AS STRING
END CLASS


PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD SqlOptimizationsEnabled() AS LOGIC
        RETURN EmbeddedSqlRuntimeOptions.OptimizationsEnabled()

    STATIC METHOD ParseSqlSelect(sCommand as STRING) AS FoxSelectContext
        LOCAL selectCtx := ParseSqlSelectDefinition(sCommand) AS FoxSelectContext
        ExpandDatabaseViews(selectCtx, HashSet<STRING>{StringComparer.OrdinalIgnoreCase})
        RETURN selectCtx

    PRIVATE STATIC METHOD ParseSqlSelectDefinition(sCommand AS STRING) AS FoxSelectContext
        VAR lexer := XSqlLexer{sCommand}
        VAR tokens := lexer:AllTokens()
        var parser := SQLParser{XTokenList{tokens}}
        var selectCtx := FoxSelectContext{}
        IF ! parser:ParseSelectStatement(out selectCtx)
            THROW Error{"Syntax error in SELECT command: "+parser:Error+CRLF+sCommand}
        ENDIF
        RETURN selectCtx

    PRIVATE STATIC METHOD ExpandDatabaseViews(selectCtx AS FoxSelectContext, viewStack AS HashSet<STRING>) AS VOID
        LOCAL database := XSharp.RDD.DbcManager.ActiveDatabase AS XSharp.RDD.DbcDatabase
        IF database == NULL .OR. selectCtx == NULL
            RETURN
        ENDIF
        FOR LOCAL tableIndex := 0 AS INT TO selectCtx:TableList:Count - 1
            LOCAL sourceName := (STRING)selectCtx:TableList[tableIndex] AS STRING
            LOCAL view := database:FindView(sourceName) AS XSharp.RDD.DbcView
            IF view == NULL
                LOOP
            ENDIF
            LOCAL viewAlias := sourceName AS STRING
            FOREACH VAR aliasEntry IN selectCtx:TableAliases
                IF String.Equals(aliasEntry:Value, sourceName, StringComparison.OrdinalIgnoreCase)
                    viewAlias := aliasEntry:Key
                    EXIT
                ENDIF
            NEXT
            LOCAL viewSql := view:Properties:GetValue<STRING>(XSharp.RDD.DatabasePropertyType.SQL) AS STRING
            IF String.IsNullOrWhiteSpace(viewSql)
                THROW Error{"View has no stored SELECT definition: " + sourceName}
            ENDIF
            IF !viewStack:Add(sourceName)
                THROW Error{"Circular view reference detected: " + sourceName}
            ENDIF
            LOCAL viewContext := ParseSqlSelectDefinition(viewSql) AS FoxSelectContext
            ExpandDatabaseViews(viewContext, viewStack)
            viewStack:Remove(sourceName)
            selectCtx:TableList[tableIndex] := viewAlias
            selectCtx:TableAliases[viewAlias] := viewAlias
            selectCtx:DerivedTables[viewAlias] := viewContext
            IF tableIndex > 0 .AND. tableIndex - 1 < selectCtx:Joins:Count
                selectCtx:Joins[tableIndex - 1]:TableName := viewAlias
            ENDIF
        NEXT
        IF selectCtx:UnionBranches != NULL
            FOREACH VAR branch IN selectCtx:UnionBranches
                ExpandDatabaseViews(branch, viewStack)
            NEXT
        ENDIF
        IF selectCtx:DerivedTables != NULL
            FOREACH VAR derived IN selectCtx:DerivedTables:Values
                ExpandDatabaseViews(derived, viewStack)
            NEXT
        ENDIF
        RETURN

    // Prepare the subset of SQL predicates currently supported by DELETE.
    // Keeping subquery execution and membership pruning here reuses SELECT's
    // semantics and optimizer rather than adding a second IN implementation.
    STATIC METHOD ExecuteSelect(selectCtx AS FoxSelectContext) AS VOID
        LOCAL savedArea := VoDbGetSelect() AS DWORD
        LOCAL target := IIF(String.IsNullOrEmpty(selectCtx:TargetCursor), "QUERYRESULT", AllTrim(selectCtx:TargetCursor)) AS STRING
        LOCAL targetAlreadyOpen := Used(target) AS LOGIC
        LOCAL derivedExecutions := List<SqlDerivedTableExecution>{} AS List<SqlDerivedTableExecution>
        TRY
            ValidateSelectSubqueries(selectCtx)
            IF selectCtx:DerivedTables:Count > 0
                IF selectCtx:TableList:Count != selectCtx:Joins:Count + 1
                    THROW Error{"Derived tables require a valid ordered FROM source list"}
                ENDIF
                FOR LOCAL tableIndex := 0 AS INT TO selectCtx:TableList:Count - 1
                    VAR sourceAlias := (STRING)selectCtx:TableList[tableIndex]
                    IF selectCtx:DerivedTables:TryGetValue(sourceAlias, OUT VAR derivedQuery)
                        VAR execution := SqlDerivedTableExecution{}
                        execution:SourceIndex := tableIndex
                        execution:Alias := sourceAlias
                        execution:CursorName := "DT" + Guid.NewGuid():ToString("N"):Substring(0, 8)
                        execution:OriginalTableName := sourceAlias
                        execution:OriginalAliasTarget := selectCtx:TableAliases[sourceAlias]
                        IF tableIndex > 0
                            execution:OriginalJoinTableName := selectCtx:Joins[tableIndex - 1]:TableName
                        ENDIF
                        derivedExecutions:Add(execution)

                        VAR previousDerivedTarget := derivedQuery:TargetCursor
                        TRY
                            derivedQuery:TargetCursor := execution:CursorName
                            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.DerivedTableExecutions)
                            ExecuteSelect(derivedQuery)
                        FINALLY
                            derivedQuery:TargetCursor := previousDerivedTarget
                        END TRY
                        IF !Used(execution:CursorName)
                            THROW Error{"Derived table subquery did not produce a result cursor"}
                        ENDIF
                        selectCtx:TableList[tableIndex] := execution:CursorName
                        selectCtx:TableAliases[sourceAlias] := execution:CursorName
                        IF tableIndex > 0
                            selectCtx:Joins[tableIndex - 1]:TableName := execution:CursorName
                        ENDIF
                    ENDIF
                NEXT
                IF derivedExecutions:Count != selectCtx:DerivedTables:Count
                    THROW Error{"A derived table alias was not found in the FROM source list"}
                ENDIF
            ENDIF
            ValidateSelectSubqueries(selectCtx)
            ExecuteSelectCore(selectCtx)
        CATCH
            IF !targetAlreadyOpen .AND. Used(target)
                (target)->DbCloseArea()
            ENDIF
            IF savedArea > 0
                DbSelectArea(savedArea)
            ENDIF
            THROW
        FINALLY
            FOR LOCAL executionIndex := derivedExecutions:Count - 1 AS INT DOWNTO 0
                VAR execution := derivedExecutions[executionIndex]
                selectCtx:TableList[execution:SourceIndex] := execution:OriginalTableName
                selectCtx:TableAliases[execution:Alias] := execution:OriginalAliasTarget
                IF execution:SourceIndex > 0
                    selectCtx:Joins[execution:SourceIndex - 1]:TableName := execution:OriginalJoinTableName
                ENDIF
                IF Used(execution:CursorName)
                    (execution:CursorName)->DbCloseArea()
                ENDIF
            NEXT
        END TRY
        RETURN

    PRIVATE STATIC METHOD ExecuteSelectCore(selectCtx as FoxSelectContext) AS VOID
        // Implementation of SELECT execution
        // This will handle opening tables, selecting records, and returning results

        ValidateSelectSubqueries(selectCtx)

        IF selectCtx:UnionBranches != NULL .AND. selectCtx:UnionBranches:Count > 0
            ExecuteUnionSelect(selectCtx)
            RETURN
        ENDIF

        LOCAL hasLeftOuterJoin := FALSE AS LOGIC
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Left
                hasLeftOuterJoin := TRUE
                EXIT
            ENDIF
        NEXT

        IF hasLeftOuterJoin .AND. selectCtx:OuterJoinRows == NULL
            IF EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled()
                selectCtx:WorkAreaRecordSnapshot := CaptureWorkAreaRecordNumbers(selectCtx)
            ELSE
                selectCtx:WorkAreaRecordSnapshot := NULL
            ENDIF
            ExecuteLeftOuterJoinSelect(selectCtx)
            RETURN
        ENDIF

        // Validate that we have tables to query
        IF selectCtx:TableList:Count == 0
            THROW Error{"No tables specified in SELECT statement"}
        ENDIF

        // Remember whether the list contains a wildcard. Aggregate SELECTs
        // continue to reject wildcard projections below.
        LOCAL hasStarSelection AS LOGIC
        hasStarSelection := FALSE
        FOR LOCAL idx := 0 AS INT TO selectCtx:SelectList:Count - 1
            IF selectCtx:SelectList[idx] IS SqlWildcardExpressionContext
                hasStarSelection := TRUE
                EXIT
            ENDIF
        NEXT

        // Open all tables (for cross join implementation)
        LOCAL tableNames AS ARRAY
        LOCAL originalAreas AS ARRAY

        tableNames := {}
        originalAreas := {}

        FOR LOCAL i := 0 AS INT TO selectCtx:TableList:Count - 1
            LOCAL tableName AS STRING
            tableName := selectCtx:TableList[i]

            // Check if the table was already open before we opened it
            LOCAL wasAlreadyOpen AS LOGIC
            wasAlreadyOpen := DbSelectArea(tableName)  // This selects the area if it's open
            AAdd(originalAreas, wasAlreadyOpen)

            IF !wasAlreadyOpen
                // If not already open, open it
                IF ! FoxEmbeddedSQL.OpenArea(tableName)
                    THROW Error{"Could not open table: " + tableName}
                ENDIF
            ENDIF

            AAdd(tableNames, tableName)
        NEXT

        // Prepare uncorrelated projection subqueries once. Correlated values are
        // deferred until their current outer row or group is positioned.
        LOCAL scalarMemos := Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>{} ;
            AS Dictionary<SqlSubqueryExpressionContext,SqlCorrelatedScalarMemo>
        FOREACH VAR projectionExpression IN selectCtx:SelectList
            PrepareSubqueryExpression(projectionExpression, selectCtx:TableAliases, TRUE, FALSE, scalarMemos)
        NEXT

        LOCAL fieldList AS ARRAY
        LOCAL projections := PrepareSelectProjections(selectCtx, tableNames, OUT fieldList) ;
            AS List<SqlSelectProjection>

        // Determine the result table name - use target cursor if specified
        VAR resultTable := "QUERYRESULT" // Default table name for SELECT results
        IF ! String.IsNullOrEmpty(AllTrim(selectCtx:TargetCursor))
            resultTable := AllTrim(selectCtx:TargetCursor)
        ENDIF

        // VFP replaces an INTO CURSOR target in its existing work area. Keep
        // that area number so the new result has the same observable identity.
        LOCAL existingResultArea := 0 AS DWORD
        IF Used(resultTable)
            existingResultArea := (DWORD)Select(resultTable)
            (resultTable)->DbCloseArea()
            DbSelectArea(existingResultArea)
        ENDIF

        // Create the result table
        LOCAL tempPath AS STRING
        tempPath := System.IO.Path.Combine(System.IO.Path.GetTempPath(), ;
            System.Guid.NewGuid():ToString("N") + ".dbf")

        TRY
        IF ! DbCreate(tempPath, fieldList, "DBFVFP", existingResultArea == 0, resultTable)
            THROW Error{"Could not create result table: " + resultTable}
        ENDIF

        // Resolve WHERE clause
        LOCAL whereClause AS STRING
        LOCAL whereCodeBlock := NULL AS CODEBLOCK
        LOCAL hasWhereClause AS LOGIC
        LOCAL hasCorrelatedWhere := FALSE AS LOGIC
        LOCAL threeValueWhere := NULL AS SqlExpressionPlan
        LOCAL correlatedInPlan AS SqlCorrelatedInPlan
        LOCAL expressionEvaluationContext := SqlExpressionEvaluationContext{selectCtx:TableAliases} AS SqlExpressionEvaluationContext
        correlatedInPlan := NULL
        hasWhereClause := FALSE
        IF selectCtx:WhereClause != NULL
            IF SqlOptimizationsEnabled() .AND. tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
               selectCtx:WhereClause IS SqlSubqueryExpressionContext VAR correlatedInExpression .AND. ;
               correlatedInExpression:IsIn()
                correlatedInPlan := TryCreateCorrelatedInPlan( ;
                    correlatedInExpression, selectCtx:TableAliases, (STRING)tableNames[1])
            ENDIF
            IF correlatedInPlan == NULL
                hasCorrelatedWhere := HasCorrelatedInSubquery(selectCtx:WhereClause, selectCtx:TableAliases)
                PrepareSubqueryExpression(selectCtx:WhereClause, selectCtx:TableAliases, hasCorrelatedWhere)
                IF SqlExpressionExecutor.ContainsNullSensitiveExpression(selectCtx:WhereClause) .OR. ;
                   ContainsScalarSubquery(selectCtx:WhereClause) .OR. ;
                   ContainsNegatedMembership(selectCtx:WhereClause)
                    threeValueWhere := SqlExpressionExecutor.CompilePredicate( ;
                        selectCtx:WhereClause, expressionEvaluationContext)
                ELSE
                    whereClause := selectCtx:WhereClause:ToResolvedString(selectCtx:TableAliases)
                    whereCodeBlock := MCompile(whereClause)
                ENDIF
            ELSE
                // The semi-join plan evaluates the root predicate directly and
                // does not need a generated INLIST expression.
                whereClause := ""
            ENDIF
            hasWhereClause := TRUE
        ENDIF

        VAR joinPlan := PrepareSelectJoinPlan(selectCtx, tableNames, expressionEvaluationContext)

        // Try to optimize the WHERE clause using QueryOptimizer
        LOCAL optimizedBitmap := NULL AS RecordBitmap
        LOCAL useOptimization AS LOGIC
        LOCAL multiTableCandidates AS Dictionary<STRING,RecordBitmap>
        LOCAL multiTableCandidateRows AS Dictionary<STRING,List<LONG>>
        LOCAL useMembershipCandidates := FALSE AS LOGIC
        useOptimization := FALSE
        multiTableCandidates := NULL
        multiTableCandidateRows := NULL

        IF SqlOptimizationsEnabled() .AND. hasWhereClause .AND. correlatedInPlan == NULL .AND. ;
           !HasUnsafeCorrelatedCandidate(selectCtx:WhereClause, selectCtx:TableAliases) .AND. ;
           IsSafeMembershipRemainder(selectCtx:WhereClause, selectCtx:TableAliases, ContainsScalarSubquery(selectCtx:WhereClause)) .AND. ;
           tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0
            VAR membershipCandidate := FindMembershipCandidate(selectCtx:WhereClause, selectCtx:TableAliases, (STRING)tableNames[1])
            IF membershipCandidate != NULL
                VAR candidateRows := BuildMembershipCandidates(membershipCandidate, selectCtx:TableAliases, (STRING)tableNames[1])
                IF candidateRows != NULL
                    multiTableCandidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
                    multiTableCandidateRows[(STRING)tableNames[1]] := candidateRows
                    useMembershipCandidates := TRUE
                ENDIF
            ENDIF
        ENDIF

        IF SqlOptimizationsEnabled() .AND. hasWhereClause .AND. !hasCorrelatedWhere .AND. correlatedInPlan == NULL .AND. ;
           multiTableCandidateRows == NULL .AND. ;
           tableNames:Count == 1
            // Get the record count for optimization (only single table queries supported)
            LOCAL tableName AS STRING
            tableName := tableNames[1]
            VAR workarea := DbSelect()
            (tableName)->DbSelectArea()
            LOCAL recCount AS LONG
            recCount := (LONG)((tableName)->RecCount())
            (workarea)->DbSelectArea()

            // Try to optimize the WHERE clause
            optimizedBitmap := QueryOptimizer.OptimizeQuery(selectCtx:WhereClause, recCount, selectCtx:TableAliases)

            // Only use optimization if we got a valid bitmap and it's not all matches
            // (if all records match, we can skip optimization overhead)
            IF optimizedBitmap != NULL .AND. !optimizedBitmap:IsAllMatch()
                useOptimization := TRUE
            ENDIF
        ELSEIF SqlOptimizationsEnabled() .AND. hasWhereClause .AND. !hasCorrelatedWhere .AND. ;
               !ContainsPotentiallyVolatileExpression(selectCtx:WhereClause) .AND. tableNames:Count > 1 .AND. ;
               joinPlan:HashCursor == NULL .AND. !hasLeftOuterJoin
            // Build conservative per-table candidates for the nested-loop path.
            // The full WHERE and JOIN ON predicates are still evaluated below.
            LOCAL tableRecordCounts := Dictionary<STRING,LONG>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING,LONG>
            VAR workarea := DbSelect()
            FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
                VAR tableName := (STRING)tableNames[tableIdx]
                (tableName)->DbSelectArea()
                tableRecordCounts[tableName] := (LONG)(tableName)->RecCount()
            NEXT
            (workarea)->DbSelectArea()

            VAR candidatePlan := QueryOptimizer.OptimizeMultiTableQuery( ;
                selectCtx:WhereClause, selectCtx:TableAliases, tableRecordCounts)
            multiTableCandidates := candidatePlan:CandidateBitmaps

            // Materialize only selective candidates. Traversing with DbGoTop/DbSkip
            // preserves the table's current RDD order while capturing physical recnos.
            multiTableCandidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
            FOR LOCAL tableIdx := 1 AS DWORD TO ALen(tableNames)
                VAR candidateTable := (STRING)tableNames[tableIdx]
                LOCAL candidateBitmap AS RecordBitmap
                IF multiTableCandidates:TryGetValue(candidateTable, OUT candidateBitmap) .AND. ;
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
                    multiTableCandidateRows[candidateTable] := candidateRecNos
                ENDIF
            NEXT
        ENDIF

        // Check if DISTINCT is specified
        LOCAL isDistinct AS LOGIC
        isDistinct := selectCtx:IsDistinct

        // If TOP is specified, limit the number of records
        LOCAL maxRecords AS LONG
        maxRecords := -1 // -1 means no limit
        IF ! String.IsNullOrEmpty(selectCtx:TopCount)
            IF Int32.TryParse(selectCtx:TopCount, OUT maxRecords) .AND. maxRecords <= 0
                maxRecords := 1 // At least one record if TOP is specified
            ENDIF
        ENDIF

        LOCAL distinctValues := NULL AS HashSet<USUAL[]>
        IF isDistinct
            distinctValues := HashSet<USUAL[]>{SqlEqualityKeyComparer{}}
        ENDIF

        LOCAL hasOrderBy := selectCtx:OrderByClause:Count > 0 AS LOGIC
        LOCAL aggregationContext := PrepareSelectAggregation(selectCtx, expressionEvaluationContext, ;
            hasStarSelection) AS SqlSelectAggregationContext
        LOCAL aggregateMode := aggregationContext != NULL AS LOGIC
        CompileProjectionEvaluators(projections, aggregateMode, expressionEvaluationContext)
        LOCAL havingCodeBlock := NULL AS SqlExpressionPlan
        LOCAL hasRowHaving := selectCtx:HavingClause != NULL .AND. !aggregateMode AS LOGIC
        IF hasRowHaving
            havingCodeBlock := SqlExpressionExecutor.CompileValue( ;
                selectCtx:HavingClause, expressionEvaluationContext)
        ENDIF
        LOCAL orderCodeBlocks := List<SqlExpressionPlan>{} AS List<SqlExpressionPlan>
        LOCAL orderedRows := List<SqlSelectResultRow>{} AS List<SqlSelectResultRow>
        IF hasOrderBy .AND. !aggregateMode
            FOREACH VAR orderItem IN selectCtx:OrderByClause
                VAR orderCodeBlock := SqlExpressionExecutor.CompileValue( ;
                    orderItem:Expression, expressionEvaluationContext)
                orderCodeBlocks:Add(orderCodeBlock)
            NEXT
        ENDIF

        LOCAL recordCount AS DWORD
        recordCount := 0

        LOCAL rowSource AS ISqlSelectRowSource
        IF selectCtx:OuterJoinRows != NULL
            rowSource := SqlSelectOuterRows{tableNames, selectCtx:OuterJoinRows}
        ELSEIF joinPlan:HashCursor != NULL
            rowSource := SqlSelectHashRows{tableNames, multiTableCandidateRows, useMembershipCandidates, joinPlan:HashCursor}
        ELSE
            rowSource := SqlSelectScanRows{tableNames, multiTableCandidateRows, useMembershipCandidates, useOptimization}
        ENDIF
        LOCAL continueProcessing := TRUE AS LOGIC

        DO WHILE continueProcessing .AND. rowSource:MoveNext()
            // Check WHERE clause if present
            LOCAL includeRecord AS LOGIC
            includeRecord := TRUE

            // Evaluate join predicates before WHERE, matching SQL's row-combination semantics.
            IF includeRecord .AND. selectCtx:OuterJoinRows == NULL
                FOR LOCAL joinIndex := 0 AS INT TO joinPlan:OnPredicates:Count - 1
                    IF !includeRecord
                        EXIT
                    ENDIF
                    TRY
                        includeRecord := joinPlan:OnPredicates[joinIndex]:Evaluate() == 1
                    CATCH AS Exception
                        includeRecord := FALSE
                    END TRY
                NEXT
            ENDIF

            IF includeRecord .AND. hasWhereClause .AND. hasCorrelatedWhere .AND. correlatedInPlan == NULL
                // A correlated subquery depends on the current outer row. Rebuild its
                // value set and the WHERE codeblock for each row combination.
                PrepareSubqueryExpression(selectCtx:WhereClause, selectCtx:TableAliases, FALSE, TRUE)
                IF threeValueWhere == NULL
                    whereClause := selectCtx:WhereClause:ToResolvedString(selectCtx:TableAliases)
                    whereCodeBlock := MCompile(whereClause)
                    IF whereCodeBlock == NULL
                        THROW Error{"Could not compile correlated WHERE expression: " + whereClause}
                    ENDIF
                ENDIF
            ENDIF

            IF includeRecord .AND. hasWhereClause
                // Use optimized bitmap when available, otherwise evaluate codeblock
                IF correlatedInPlan != NULL
                    includeRecord := correlatedInPlan:Matches()
                ELSEIF threeValueWhere != NULL
                    IF useOptimization .AND. ALen(tableNames) == 1
                        LOCAL currentRecNo := (LONG)(tableNames[1])->RecNo() AS LONG
                        includeRecord := optimizedBitmap:GetMatchState(currentRecNo) == RecordBitmap.RecordMatchState.Match .AND. ;
                            threeValueWhere:Evaluate() == 1
                    ELSE
                        includeRecord := threeValueWhere:Evaluate() == 1
                    ENDIF
                ELSEIF useOptimization .AND. ALen(tableNames) == 1
                    // The bitmap is indexed by raw record numbers, but we're traversing in index order
                    // We need to seek to the physical record number from the bitmap
                    LOCAL currentRecNo := (LONG)(tableNames[1])->RecNo() as LONG
                    IF optimizedBitmap:GetMatchState(currentRecNo) == RecordBitmap.RecordMatchState.Match
                        includeRecord := TRUE
                    ELSE
                        includeRecord := FALSE
                    ENDIF
                ELSEIF hasWhereClause
                    TRY
                        includeRecord := whereCodeBlock:Eval()
                    CATCH AS Exception
                        includeRecord := FALSE
                    END TRY
                ENDIF
            ENDIF

            IF includeRecord .AND. hasRowHaving
                TRY
                    includeRecord := havingCodeBlock:Evaluate() == 1
                CATCH AS Exception
                    includeRecord := FALSE
                END TRY
            ENDIF

            // If the record matches the criteria, add it to the result
            IF includeRecord
                IF aggregateMode
                    AccumulateSelectAggregationRow(aggregationContext, tableNames)
                ELSE
                // Get values from current record combination
                LOCAL sourceValues AS USUAL[]
                sourceValues := USUAL[]{projections:Count}
                FOR LOCAL i := 1 AS DWORD TO projections:Count
                    VAR projection := projections[(INT)i - 1]
                    IF HasCorrelatedProjectionSubquery(projection:Expression)
                        PrepareSubqueryExpression(projection:Expression, ;
                            selectCtx:TableAliases, FALSE, TRUE, scalarMemos)
                        projection:ResolvedExpression := projection:Expression:ToResolvedString(selectCtx:TableAliases)
                    ENDIF
                    IF projection:Evaluator != NULL
                        sourceValues[i] := projection:Evaluator:Value()
                    ELSE
                        sourceValues[i] := &(projection:ResolvedExpression)
                    ENDIF
                NEXT

                LOCAL recordAdded AS LOGIC
                recordAdded := FALSE

                IF isDistinct
                    recordAdded := distinctValues:Add(sourceValues)
                ELSE
                    recordAdded := TRUE
                ENDIF

                IF recordAdded
                    IF hasOrderBy
                        LOCAL sortValues := USUAL[]{orderCodeBlocks:Count} AS USUAL[]
                        FOR LOCAL i := 1 AS DWORD TO orderCodeBlocks:Count
                            sortValues[i] := orderCodeBlocks[(INT)i-1]:Value()
                        NEXT
                        orderedRows:Add(SqlSelectResultRow{sourceValues, sortValues, (LONG)recordCount})
                    ELSE
                        AppendSelectResult(resultTable, fieldList, sourceValues)
                    ENDIF

                    recordCount++

                    // ORDER BY must be applied before TOP; collect all matching rows first.
                    IF !hasOrderBy .AND. maxRecords > 0 .AND. recordCount >= maxRecords
                        continueProcessing := FALSE
                    ENDIF
                ENDIF
                ENDIF // aggregateMode
            ENDIF

        ENDDO

        IF aggregateMode
            VAR aggregateRows := ProjectSelectAggregationRows(aggregationContext, selectCtx, scalarMemos)
            FOREACH VAR aggregateRow IN aggregateRows
                LOCAL recordAdded := TRUE AS LOGIC
                IF isDistinct
                    recordAdded := distinctValues:Add(aggregateRow:Values)
                ENDIF
                IF recordAdded
                    IF hasOrderBy
                        orderedRows:Add(aggregateRow)
                    ELSEIF maxRecords <= 0 .OR. recordCount < maxRecords
                        AppendSelectResult(resultTable, fieldList, aggregateRow:Values)
                    ENDIF
                    recordCount++
                ENDIF
            NEXT
        ENDIF

        IF hasOrderBy
            orderedRows:Sort(SqlSelectResultRowComparer{selectCtx:OrderByClause})
            LOCAL rowsToWrite := orderedRows:Count AS LONG
            IF maxRecords > 0
                rowsToWrite := Math.Min(rowsToWrite, maxRecords)
            ENDIF
            FOR LOCAL rowIndex := 0 AS LONG UPTO rowsToWrite - 1
                AppendSelectResult(resultTable, fieldList, orderedRows[(INT)rowIndex]:Values)
            NEXT
        ENDIF

        // Close tables that weren't originally open
        FOR LOCAL i := 1 AS DWORD TO ALen(tableNames)
            IF !originalAreas[i]
                (tableNames[i])->DbCloseArea()
            ENDIF
        NEXT

        // Set the result table as the current work area
        DbSelectArea(resultTable)
        CATCH AS Exception
            // VFP closes an INTO CURSOR target when execution fails after
            // replacement has started. Also remove the partial result files.
            IF Used(resultTable)
                (resultTable)->DbCloseArea()
            ENDIF
            FOREACH VAR extension IN <STRING>{".DBF", ".FPT", ".CDX"}
                VAR resultFile := System.IO.Path.ChangeExtension(tempPath, extension)
                IF System.IO.File.Exists(resultFile)
                    System.IO.File.Delete(resultFile)
                ENDIF
            NEXT
            THROW
        END TRY

        RETURN

    PRIVATE STATIC METHOD CopySelectBranch(source AS FoxSelectContext, targetCursor AS STRING) AS FoxSelectContext
        LOCAL branch := FoxSelectContext{} AS FoxSelectContext
        branch:TopCount := source:TopCount
        branch:IsDistinct := source:IsDistinct
        branch:SelectList := source:SelectList
        branch:FieldSelectionList := source:FieldSelectionList
        branch:TableList := source:TableList
        branch:TableAliases := source:TableAliases
        branch:JoinList := source:JoinList
        branch:Joins := source:Joins
        branch:TargetCursor := targetCursor
        branch:WhereClause := source:WhereClause
        branch:GroupByClause := source:GroupByClause
        branch:GroupByItems := source:GroupByItems
        branch:HavingClause := source:HavingClause
        RETURN branch

    STATIC METHOD AppendSelectResult(resultTable AS STRING, fieldList AS ARRAY, sourceValues AS USUAL[]) AS VOID
        (resultTable)->DbAppend()
        FOR LOCAL i := 1 AS DWORD TO sourceValues:Length
            // Explicitly set the null bit; append defaults vary by field type and RDD.
            IF sourceValues[i]:IsNull
                (resultTable)->FieldPut(i, NULL)
            ELSEIF fieldList[i][2] == "C"
                (resultTable)->FieldPut(i, sourceValues[i]:ToString())
            ELSEIF fieldList[i][2] == "N" .AND. UsualType(sourceValues[i]) == __UsualType.String .AND. ;
                   Double.TryParse(sourceValues[i]:ToString():Trim(), OUT VAR numericValue)
                (resultTable)->FieldPut(i, numericValue)
            ELSE
                (resultTable)->FieldPut(i, sourceValues[i])
            ENDIF
        NEXT
        RETURN

    STATIC METHOD CopySelectCursorToArray(cursorName AS STRING, arrayName AS STRING) AS VOID
        DbSelectArea(cursorName)

        LOCAL rowCount := (LONG)RecCount() AS LONG
        LOCAL columnCount := (LONG)FCount() AS LONG
        LOCAL currentValue := NULL AS USUAL
        LOCAL targetExists := XSharp.MemVar.TryGet(arrayName, OUT currentValue) AS LOGIC

        IF targetExists .AND. !IsArray(currentValue)
            THROW Error{__VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, arrayName)}
        ENDIF

        // VFP leaves both undefined targets and existing arrays untouched when
        // the SELECT produces no rows.
        IF rowCount <= 0
            RETURN
        ENDIF

        LOCAL targetArray AS __FoxArray
        IF targetExists
            targetArray := __FoxRedim(currentValue, (DWORD)rowCount, (DWORD)columnCount)
        ELSE
            targetArray := __FoxArray{(DWORD)rowCount, (DWORD)columnCount}
        ENDIF

        DbGoTop()
        FOR LOCAL rowIndex := 1 AS LONG TO rowCount
            FOR LOCAL columnIndex := 1 AS LONG TO columnCount
                targetArray[rowIndex, columnIndex] := FieldGet((DWORD)columnIndex)
            NEXT
            IF rowIndex < rowCount
                DbSkip(1)
            ENDIF
        NEXT

        XSharp.MemVar.Put(arrayName, targetArray)
        RETURN

    STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, targetTable AS STRING) AS VOID
        LOCAL tablePath := AllTrim(targetTable) AS STRING
        IF String.IsNullOrEmpty(Path.GetExtension(tablePath))
            tablePath += ".DBF"
        ENDIF
        IF !Path.IsPathRooted(tablePath)
            LOCAL defaultPath := SetDefault() AS STRING
            IF String.IsNullOrEmpty(defaultPath)
                defaultPath := Directory.GetCurrentDirectory()
            ENDIF
            tablePath := Path.Combine(defaultPath, tablePath)
        ENDIF

        LOCAL tableAlias := Path.GetFileNameWithoutExtension(tablePath) AS STRING
        IF Used(tableAlias)
            (tableAlias)->DbCloseArea()
        ENDIF
        IF File.Exists(tablePath)
            IF SetSafety()
                THROW Error{"File exists: " + tablePath}
            ENDIF
            File.Delete(tablePath)
            VAR memoPath := Path.ChangeExtension(tablePath, ".FPT")
            IF File.Exists(memoPath)
                File.Delete(memoPath)
            ENDIF
            VAR indexPath := Path.ChangeExtension(tablePath, ".CDX")
            IF File.Exists(indexPath)
                File.Delete(indexPath)
            ENDIF
        ENDIF

        DbSelectArea(cursorName)
        VAR fieldList := DbStruct()
        LOCAL rowCount := (LONG)RecCount() AS LONG
        IF !DbCreate(tablePath, fieldList, "DBFVFP", TRUE, tableAlias)
            THROW Error{"Could not create SELECT INTO TABLE target: " + tablePath}
        ENDIF

        DbSelectArea(cursorName)
        DbGoTop()
        FOR LOCAL rowIndex := 1 AS LONG TO rowCount
            LOCAL rowValues := USUAL[]{fieldList:Length} AS USUAL[]
            FOR LOCAL columnIndex := 1 AS LONG TO fieldList:Length
                rowValues[columnIndex] := FieldGet((DWORD)columnIndex)
            NEXT
            AppendSelectResult(tableAlias, fieldList, rowValues)
            IF rowIndex < rowCount
                DbSkip(1)
            ENDIF
        NEXT

        DbSelectArea(tableAlias)
        RETURN


END CLASS

END NAMESPACE
