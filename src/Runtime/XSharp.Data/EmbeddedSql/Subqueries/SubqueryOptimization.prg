//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL ENUM SqlReuseScope
    MEMBER Statement
    MEMBER Correlated
    MEMBER Nested
END ENUM

INTERNAL ENUM SqlPredicateUse
    MEMBER Candidate
    MEMBER Prefix
    MEMBER EarlyExit
END ENUM

// Reading RecNo can force a pending relation and fail after the work area changed.
INTERNAL STRUCTURE SqlSubqueryPosition
    PRIVATE _area AS SqlWorkAreaScope
    PRIVATE _record AS LONG
    PRIVATE _bof AS LOGIC
    PRIVATE _eof AS LOGIC

    INTERNAL STATIC METHOD TryEnter(table AS STRING, position OUT SqlSubqueryPosition, rdd OUT IRdd) AS LOGIC
        position := SqlSubqueryPosition{}
        IF !SqlWorkAreaScope.TryEnter(table, OUT position:_area, OUT rdd)
            RETURN FALSE
        ENDIF
        TRY
            position:_record := (LONG)rdd:RecNo
            position:_bof := rdd:BoF
            position:_eof := rdd:EoF
        CATCH
            position:_area:Restore()
            THROW
        END TRY
        RETURN TRUE

    INTERNAL METHOD Restore(rdd AS IRdd) AS VOID
        SqlEngine.RestoreSourcePosition(rdd, SELF:_record, SELF:_bof, SELF:_eof, SELF:_area)
        RETURN
END STRUCTURE

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD CanOptimizeSubqueries(outerScope := NULL AS SqlCorrelationScope) AS LOGIC
        RETURN RuntimeState.Optimize .AND. SqlOptimizationsEnabled() .AND. ;
            (outerScope == NULL .OR. !outerScope:HasVolatileExpressions)

    INTERNAL STATIC METHOD RestoreSourcePosition(rdd AS IRdd, savedRecNo AS LONG, ;
        wasBof AS LOGIC, wasEof AS LOGIC, areaScope AS SqlWorkAreaScope) AS VOID
        TRY
            RestoreRecordPosition(rdd, savedRecNo, wasBof, wasEof)
        FINALLY
            areaScope:Restore()
        END TRY
        RETURN

    INTERNAL STATIC METHOD RestoreRecordPosition(oRdd AS IRdd, savedRecNo AS LONG, ;
        wasBof AS LOGIC, wasEof AS LOGIC) AS VOID
        IF oRdd == NULL
            RETURN
        ENDIF
        IF wasBof .AND. !wasEof
            SqlWorkarea.GoTopChecked(oRdd)
            SqlWorkarea.SkipChecked(oRdd, -1)
        ELSEIF wasEof
            SqlWorkarea.GoBottomChecked(oRdd)
            SqlWorkarea.SkipChecked(oRdd, 1)
        ELSE
            SqlWorkarea.GoToChecked(oRdd, (DWORD)savedRecNo)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD IsZeroArgDeleted(callExpr AS SqlFunctionCallExpressionContext) AS LOGIC
        RETURN callExpr:FunctionToken != NULL .AND. callExpr:FunctionToken:Type == XTokenType.FN_DELETED .AND. ;
            (callExpr:Exprs == NULL .OR. callExpr:Exprs:Count == 0)

    // A single-table index can prove an atomic predicate directly. When combining
    // predicates or moving them across a join, also prove what can be skipped.
    PRIVATE STATIC METHOD CandidatePredicate(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        results := NULL AS SqlSubqueryResultStore, singleTable := FALSE AS LOGIC) AS SqlExpressionContext
        VAR predicate := UnwrapParens(expression)
        IF singleTable .AND. !(predicate IS SqlLogicExpressionContext) .AND. !(predicate IS SqlSubqueryExpressionContext)
            RETURN expression
        ENDIF
        IF CanSkipPredicate(predicate, aliases, SqlPredicateUse.Candidate, results)
            RETURN expression
        ENDIF
        RETURN CandidatePrefix(predicate, aliases)

    // UNKNOWN AND expr still evaluates expr. Only a definite FALSE in a leading
    // conjunction can suppress an error later in the predicate.
    PRIVATE STATIC METHOD CandidatePrefix(expression AS SqlExpressionContext, aliases AS SqlAliasScope) AS SqlExpressionContext
        IF UnwrapParens(expression) IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
            VAR left := CandidatePrefix(pair:Left, aliases)
            IF left != pair:Left
                RETURN left
            ENDIF
            VAR right := CandidatePrefix(pair:Right, aliases)
            IF right == NULL
                RETURN left
            ELSEIF right == pair:Right
                RETURN expression
            ENDIF
            RETURN SqlLogicExpressionContext{} { Left := left, Op := pair:Op, Right := right }
        ENDIF
        RETURN IIF(CanSkipPredicate(expression, aliases, SqlPredicateUse.Prefix), expression, NULL)

    PRIVATE STATIC METHOD CanSkipPredicate(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        purpose := SqlPredicateUse.Candidate AS SqlPredicateUse, results := NULL AS SqlSubqueryResultStore) AS LOGIC
        expression := UnwrapParens(expression)
        IF expression == NULL
            RETURN TRUE
        ELSEIF expression IS SqlLogicExpressionContext VAR pair
            RETURN (pair:Op:Type == XTokenType.AND .OR. purpose != SqlPredicateUse.EarlyExit) .AND. ;
                CanSkipPredicate(pair:Left, aliases, purpose, results) .AND. CanSkipPredicate(pair:Right, aliases, purpose, results)
        ELSEIF expression IS SqlIsNullExpressionContext VAR nullTest
            RETURN SafeOperandType(nullTest:Expr, aliases) != NULL
        ELSEIF expression IS SqlCompareExpressionContext VAR comparison
            VAR leftType := SafeOperandType(comparison:Left, aliases, purpose, results)
            VAR rightType := SafeOperandType(comparison:Right, aliases, purpose, results)
            RETURN (IsNumericSqlFieldType(leftType) .AND. IsNumericSqlFieldType(rightType)) .OR. ;
                (leftType == rightType .AND. IsSqlEqualityKeyFieldType(leftType)) .OR. ;
                (purpose != SqlPredicateUse.EarlyExit .AND. ;
                 ((leftType == "D" .AND. rightType == "T") .OR. (leftType == "T" .AND. rightType == "D")))
        ELSEIF purpose == SqlPredicateUse.EarlyExit
            RETURN FALSE
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op:Type == XTokenType.NOT
            RETURN CanSkipPredicate(prefix:Expr, aliases, purpose, results)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR callExpr
            RETURN IsZeroArgDeleted(callExpr)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subquery
            // A failed speculative plan may still need to execute for each row.
            RETURN purpose == SqlPredicateUse.Candidate .AND. results != NULL .AND. results:TryGet(subquery, OUT VAR result) .AND. ;
                result:IsPrepared .AND. (subquery:IsExists() .OR. (subquery:IsIn() .AND. ;
                CanSkipMembership(SafeOperandType(subquery:ValueExpression, aliases), result)))
        ELSEIF expression IS SqlInListExpressionContext VAR list
            VAR field := EarlyExitField(list:ValueExpression, aliases)
            IF !SupportsIndexOrder(field) .OR. (purpose == SqlPredicateUse.Prefix .AND. field:Flags:HasFlag(DBFFieldFlags.Nullable))
                RETURN FALSE
            ENDIF
            FOREACH VAR item IN list:Items
                IF !QueryOptimizer.IsBoundLiteral(field, item) .AND. ;
                   (purpose == SqlPredicateUse.Prefix .OR. !IsNullLiteralExpression(item))
                    RETURN FALSE
                ENDIF
            NEXT
            RETURN TRUE
        ELSEIF expression IS SqlBetweenExpressionContext VAR bounds
            VAR field := EarlyExitField(bounds:ValueExpression, aliases)
            RETURN SupportsIndexOrder(field) .AND. (purpose != SqlPredicateUse.Prefix .OR. !field:Flags:HasFlag(DBFFieldFlags.Nullable)) .AND. ;
                QueryOptimizer.IsBoundLiteral(field, bounds:LowerExpression) .AND. QueryOptimizer.IsBoundLiteral(field, bounds:UpperExpression)
        ELSEIF expression IS SqlLikeExpressionContext VAR pattern
            RETURN SafeOperandType(pattern:ValueExpression, aliases, purpose) == "C" .AND. ;
                SafeOperandType(pattern:PatternExpression, aliases, purpose) == "C"
        ELSEIF expression IS SqlNameExpressionContext .OR. expression IS SqlLiteralExpressionContext
            RETURN SafeOperandType(expression, aliases, purpose) == "L"
        ENDIF
        RETURN FALSE

    // A later indexed conjunct must not hide an incompatible IN comparison.
    PRIVATE STATIC METHOD CanSkipMembership(fieldType AS STRING, result AS SqlSubqueryResult) AS LOGIC
        IF fieldType == NULL .OR. result:InEvaluator != NULL
            RETURN fieldType != NULL
        ENDIF
        IF result:Values == NULL
            RETURN FALSE
        ENDIF
        VAR numeric := IsNumericSqlFieldType(fieldType)
        FOREACH VAR value IN result:Values
            IF SqlExpressionPlan.IsUnknown(value)
                LOOP
            ENDIF
            VAR kind := UsualType(value)
            IF (numeric .AND. value:IsNumeric .AND. !(fieldType == "Y" .AND. kind == __UsualType.Float)) .OR. ;
               ((fieldType == "C" .OR. fieldType == "V") .AND. (kind == __UsualType.String .OR. kind == __UsualType.Memo)) .OR. ;
               ((fieldType == "D" .OR. fieldType == "T") .AND. (kind == __UsualType.Date .OR. kind == __UsualType.DateTime)) .OR. ;
               (fieldType == "L" .AND. kind == __UsualType.Logic)
                LOOP
            ENDIF
            RETURN FALSE
        NEXT
        RETURN TRUE

    // Only a positive conjunct can safely discard rows before the full WHERE.
    // Candidate pruning must not skip or duplicate calls whose behavior may be
    // observable. Opaque macro expressions and function calls therefore keep
    // the full scan/recheck path, even when another conjunct is indexable.
    PRIVATE STATIC METHOD ContainsPotentiallyVolatileExpression(expression AS SqlExpressionContext) AS LOGIC
        RETURN SqlExpressionAnalysis.Analyze(expression):ContainsPotentiallyVolatileOperation
    END METHOD

    PRIVATE STATIC METHOD CanUseSubqueryOutput(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind) AS LOGIC
        IF query:DerivedTables:Count != 0 .OR. query:GroupByItems:Count != 0 .OR. query:HavingClause != NULL .OR. ;
           query:OrderByClause:Count != 0 .OR. query:UnionBranches:Count != 0 .OR. ;
           query:TopExpression != NULL .OR. !String.IsNullOrEmpty(query:TopCount)
            RETURN FALSE
        ENDIF
        IF kind == SqlInMemorySubqueryKind.Exists
            RETURN !query:IsDistinct .AND. !query:SelectList:Any({ item => SqlExpressionAnalysis.Analyze(item):ContainsSubquery })
        ENDIF
        RETURN query:TableList:Count > 1 .AND. CanOptimizeSubqueries() .AND. ;
            UnwrapParens(query:SelectList[0]) IS SqlNameExpressionContext .AND. HasStableJoinExpressions(query)

    PRIVATE STATIC METHOD CanReadJoinedValue(query AS FoxSelectContext, aliases AS SqlAliasScope, ;
        plan AS SqlSelectOutputPlan) AS LOGIC
        IF plan:HasDynamicProjections
            RETURN FALSE
        ENDIF
        // Bypass the output DBF only for fields that need no conversion on write.
        VAR field := EarlyExitField(query:SelectList[0], aliases, TRUE)
        VAR column := plan:FieldList[1]
        IF field == NULL .OR. field:FieldType != column:FieldType .OR. ;
           field:Length != column:Width .OR. field:Decimals != column:Decimals
            RETURN FALSE
        ENDIF
        SWITCH field:FieldType
        CASE DbFieldType.Integer
        CASE DbFieldType.Logic
        CASE DbFieldType.Date
        CASE DbFieldType.Currency
        CASE DbFieldType.Double
            RETURN HasStableJoinSources(query)
        CASE DbFieldType.DateTime
            // DBFVFP stores whole seconds and converts blank timestamps to NULL in nullable fields.
            RETURN !plan:Projections[0]:IsNullable .AND. HasStableJoinSources(query, TRUE)
        END SWITCH
        RETURN FALSE

    PRIVATE STATIC METHOD HasStableJoinSources(query AS FoxSelectContext, vfpOnly := FALSE AS LOGIC) AS LOGIC
        FOREACH VAR tableName IN query:TableList
            VAR rdd := SqlWorkarea.TryGetRdd(tableName)
            IF !IsStableJoinSource(rdd) .OR. ;
               (vfpOnly .AND. !String.Equals(rdd:Driver, SqlDatabaseAdapter.VfpDriver, StringComparison.OrdinalIgnoreCase))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD PrepareExistsSelect(query AS FoxSelectContext, aliases AS SqlAliasScope, ;
        subquery REF SqlSubqueryCursorExecution) AS FoxSelectContext
        ValidateExistsProjection(query, aliases)
        // A full scan may still be necessary, but its projection is never used.
        IF !CanStopJoinedExists(query, aliases)
            subquery := NULL
        ENDIF
        VAR branch := CopySelectBranch(query, query:TargetCursor)
        branch:SelectList := List<SqlExpressionContext>{}
        branch:SelectList:Add(SqlLiteralExpressionContext{} { Token := XSqlLexer{"1"}:NextToken() })
        branch:FieldSelectionList := NULL
        RETURN branch

    PRIVATE STATIC METHOD CanStopJoinedExists(query AS FoxSelectContext, aliases AS SqlAliasScope) AS LOGIC
        IF query:TableList:Count < 2 .OR. !CanOptimizeSubqueries() .OR. !HasStableJoinSources(query) .OR. ;
           !IsSafeEarlyExitPredicate(query:WhereClause, aliases)
            RETURN FALSE
        ENDIF
        // Simple two-table joins also support lexical references in ON.
        RETURN HasSafeJoinPredicates(query, aliases, ;
            query:TableList:Count > 2 .OR. query:HasNestedJoinGroups .OR. HasOuterJoin(query))

    // Stopping a scan early requires a stricter proof than selecting candidates.
    INTERNAL STATIC METHOD IsSafeEarlyExitPredicate(expression AS SqlExpressionContext, aliases AS SqlAliasScope) AS LOGIC
        RETURN CanSkipPredicate(expression, aliases, SqlPredicateUse.EarlyExit)

    PRIVATE STATIC METHOD SafeOperandType(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        purpose := SqlPredicateUse.EarlyExit AS SqlPredicateUse, results := NULL AS SqlSubqueryResultStore) AS STRING
        expression := UnwrapParens(expression)
        IF expression IS SqlLiteralExpressionContext VAR literal
            IF literal:Token:Type == XTokenType.NUMERIC_CONST
                RETURN "N"
            ELSEIF purpose == SqlPredicateUse.Prefix .AND. literal:Token:Type == XTokenType.NULL
                RETURN NULL
            ENDIF
            RETURN InferScalarProjectionFieldDefinition(expression, aliases)?:TypeCode
        ELSEIF purpose != SqlPredicateUse.EarlyExit .AND. expression IS SqlNameExpressionContext VAR name .AND. ;
               name:IsMemoryVariable(aliases)
            RETURN InferScalarProjectionFieldDefinition(name, aliases)?:TypeCode
        ELSEIF purpose != SqlPredicateUse.EarlyExit .AND. expression IS SqlPrefixExpressionContext .AND. ;
               QueryOptimizer.IndexLiteral(expression, TRUE)?:Token:Type == XTokenType.NUMERIC_CONST
            RETURN "N"
        ELSEIF purpose == SqlPredicateUse.Candidate .AND. expression IS SqlBinaryExpressionContext VAR addition .AND. ;
               addition:Op:Type == XTokenType.PLUS .AND. ;
               EarlyExitField(addition:Left, aliases)?:FieldType == DbFieldType.Integer .AND. ;
               EarlyExitField(addition:Right, aliases)?:FieldType == DbFieldType.Integer
            // Adding two DBF integers widens to Int64 on overflow.
            RETURN "N"
        ELSEIF purpose != SqlPredicateUse.EarlyExit .AND. expression IS SqlFunctionCallExpressionContext VAR fn
            IF IsZeroArgDeleted(fn)
                RETURN "L"
            ENDIF
            IF fn:FunctionToken != NULL .AND. fn:Exprs?:Count == 1
                VAR typeCode := SafeOperandType(fn:Exprs[0], aliases, purpose)
                SWITCH fn:FunctionToken:Type
                CASE XTokenType.FN_UPPER
                CASE XTokenType.FN_LOWER
                    RETURN IIF(typeCode == "C", "C", NULL)
                CASE XTokenType.FN_DTOS
                    RETURN IIF(typeCode == "D" .OR. typeCode == "T", "C", NULL)
                END SWITCH
            ENDIF
            RETURN NULL
        ELSEIF expression IS SqlSubqueryExpressionContext VAR scalar .AND. scalar:IsScalar() .AND. ;
               results != NULL .AND. results:TryGet(scalar, OUT VAR result) .AND. result:IsPrepared
            IF result:ScalarEvaluator != NULL .AND. !result:ScalarEvaluator:IsCardinalitySafe
                RETURN NULL
            ENDIF
            RETURN result:ResultFieldDefinition?:TypeCode
        ENDIF
        VAR field := EarlyExitField(expression, aliases)
        IF field == NULL .OR. (purpose == SqlPredicateUse.Prefix .AND. field:Flags:HasFlag(DBFFieldFlags.Nullable))
            RETURN NULL
        ENDIF
        RETURN field:FieldTypeStr

    PRIVATE STATIC METHOD EarlyExitField(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        localOnly := FALSE AS LOGIC) AS RddFieldInfo
        RETURN ResolveSelectField(expression, aliases, OUT VAR _, localOnly)

    PRIVATE STATIC METHOD ResolveSelectField(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        rdd OUT IRdd, localOnly AS LOGIC) AS RddFieldInfo
        rdd := NULL
        IF !(UnwrapParens(expression) IS SqlNameExpressionContext VAR name) .OR. ;
           !aliases:TryResolveField(name, OUT VAR tableName, OUT VAR depth, FALSE) .OR. (localOnly .AND. depth != 0)
            RETURN NULL
        ENDIF
        rdd := SqlWorkarea.TryGetRdd(tableName)
        VAR pos := IIF(rdd != NULL, rdd:FieldIndex(name:Name), 0)
        VAR field := IIF(pos > 0, rdd:GetField(pos), NULL)
        // A later memo read can fail even in a simple field projection or IS NULL test.
        IF field == NULL .OR. field:IsMemo .OR. field:FieldType == DbFieldType.Blob .OR. field:FieldType == DbFieldType.Unknown
            RETURN NULL
        ENDIF
        RETURN field

    // DISTINCT, GROUP BY and UNION evaluate projections. Even a pure cast can fail.
    PRIVATE STATIC METHOD CanSkipMaterializedExistsProjection(query AS FoxSelectContext) AS LOGIC
        VAR aliases := SqlAliasScope{query:TableAliases}
        RETURN !query:SelectList:Any({ item => !(item IS SqlWildcardExpressionContext) .AND. ;
            SafeOperandType(item, aliases) == NULL })

    PRIVATE STATIC METHOD ValidateExistsProjection(query AS FoxSelectContext, ;
        aliasScope := NULL AS IDictionary<STRING,STRING>) AS VOID
        VAR source := (STRING)query:TableList[0]
        LOCAL effectiveAliases := IIF(aliasScope != NULL, aliasScope, ;
            (IDictionary<STRING,STRING>)query:TableAliases) AS IDictionary<STRING,STRING>
        FOREACH VAR item IN query:SelectList
            ValidateExistsProjectionExpression(item, query:TableAliases, effectiveAliases, source)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ValidateExistsProjectionExpression(expression AS SqlExpressionContext, ;
        ownAliases AS Dictionary<STRING,STRING>, aliases AS IDictionary<STRING,STRING>, source AS STRING) AS VOID
        IF expression IS SqlNameExpressionContext VAR field .AND. !field:IsMemoryVariable(aliases)
            IF String.IsNullOrEmpty(field:Table)
                IF aliases IS SqlAliasScope VAR scopedAliases
                    IF !scopedAliases:TryResolveUnqualifiedTable(field:Name, OUT VAR _, OUT VAR _, TRUE) .AND. ;
                       !XSharp.MemVar.TryGet(field:Name, OUT VAR _)
                        THROW Error{"EXISTS projection column not found: " + field:Name}
                    ENDIF
                ELSE
                    VAR sourceRdd := SqlWorkarea.TryGetRdd(source)
                    IF (sourceRdd == NULL .OR. sourceRdd:FieldIndex(field:Name) == 0) .AND. !XSharp.MemVar.TryGet(field:Name, OUT VAR _)
                        THROW Error{"EXISTS projection column not found: " + field:Name}
                    ENDIF
                ENDIF
            ELSE
                VAR tableName := ResolveSourceTable(field:Table, aliases)
                VAR tableRdd := SqlWorkarea.TryGetRdd(tableName)
                IF tableRdd == NULL .OR. tableRdd:FieldIndex(field:Name) == 0
                    THROW Error{"EXISTS projection column not found: " + field:Name}
                ENDIF
            ENDIF
        ELSEIF expression IS SqlWildcardExpressionContext VAR wildcard .AND. ;
               !String.IsNullOrEmpty(wildcard:Table) .AND. !ownAliases:ContainsKey(wildcard:Table)
            THROW Error{"Invalid EXISTS projection alias: " + wildcard:Table}
        ENDIF
        expression:ForEachChild({ child => ValidateExistsProjectionExpression(child, ownAliases, aliases, source) })
        RETURN

    PRIVATE STATIC METHOD TryCollectSimpleGroupColumns(query AS FoxSelectContext, innerTable AS STRING, ;
        groupColumns OUT HashSet<STRING>) AS LOGIC
        groupColumns := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
        IF innerRdd == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR groupItem IN query:GroupByItems
            VAR unwrapped := UnwrapParens(groupItem)
            IF !(unwrapped IS SqlNameExpressionContext VAR field) .OR. field:IsMemoryVariable(query:TableAliases)
                RETURN FALSE
            ENDIF
            IF !String.IsNullOrEmpty(field:Table)
                VAR resolved := ResolveSourceTable(field:Table, query:TableAliases)
                IF !String.Equals(resolved, innerTable, StringComparison.OrdinalIgnoreCase)
                    RETURN FALSE
                ENDIF
            ENDIF
            IF innerRdd:FieldIndex(field:Name) <= 0
                RETURN FALSE
            ENDIF
            groupColumns:Add(field:Name)
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD ScanInnerTableForCorrelation(innerTable AS STRING, ;
        innerAliases AS Dictionary<STRING,STRING>, remainder AS SqlExpressionContext, ;
        fieldPositions AS INT[], onRow AS Action<USUAL[]>) AS VOID
        IF !SqlSubqueryPosition.TryEnter(innerTable, OUT VAR position, OUT VAR innerRdd)
            RETURN
        ENDIF
        TRY
            LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG
            IF recordCount <= 0
                RETURN
            ENDIF

            LOCAL predicate := NULL AS SqlExpressionPlan
            LOCAL bitmap := NULL AS RecordBitmap
            LOCAL useDirectBitmap := FALSE AS LOGIC
            LOCAL respectDeleted := SetDeleted() AS LOGIC
            IF remainder != NULL
                predicate := SqlExpressionExecutor.CompilePredicate(remainder, ;
                    SqlExpressionEvaluationContext{innerAliases, NULL, NULL})
                VAR candidate := CandidatePredicate(remainder, SqlAliasScope{innerAliases}, NULL, TRUE)
                VAR candidateBitmap := SingleTableCandidates(candidate, IIF(candidate == remainder, predicate, NULL), ;
                    innerAliases, innerRdd, recordCount, innerTable)
                IF candidateBitmap != NULL .AND. !candidateBitmap:IsAllMatch()
                    bitmap := candidateBitmap
                    IF bitmap:NextMatch(1) == 0
                        RETURN
                    ENDIF
                    useDirectBitmap := SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd)
                ENDIF
            ENDIF

            VAR values := USUAL[]{fieldPositions:Length}
            IF useDirectBitmap
                LOCAL nextRec := bitmap:NextMatch(1) AS LONG
                DO WHILE nextRec > 0
                    IF PositionVisibleSqlRecord(innerRdd, nextRec, respectDeleted) .AND. ;
                       (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                        FOR LOCAL i := 1 AS INT TO fieldPositions:Length
                            values[i] := SqlValue.FromField(innerRdd:GetValue(fieldPositions[i]))
                        NEXT
                        onRow(values)
                    ENDIF
                    nextRec := bitmap:NextMatch(nextRec + 1)
                ENDDO
            ELSE
                SqlWorkarea.GoTopChecked(innerRdd)
                DO WHILE !innerRdd:EoF
                    LOCAL currentRec := (LONG)innerRdd:RecNo AS LONG
                    IF (bitmap == NULL .OR. bitmap:GetMatchState(currentRec) == RecordBitmap.RecordMatchState.Match) .AND. ;
                       (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                        FOR LOCAL i := 1 AS INT TO fieldPositions:Length
                            values[i] := SqlValue.FromField(innerRdd:GetValue(fieldPositions[i]))
                        NEXT
                        onRow(values)
                    ENDIF
                    SqlWorkarea.SkipChecked(innerRdd, 1)
                ENDDO
            ENDIF
        FINALLY
            position:Restore(innerRdd)
        END TRY
        RETURN

    PRIVATE STATIC METHOD TryResolveInnerKeyFieldPositions(innerTable AS STRING, ;
        pairs AS IList<SqlEqualityKeyFieldPair>, innerAliases AS IDictionary<STRING,STRING>, ;
        leadingFieldPosition := 0 AS INT) AS INT[]
        VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
        IF innerRdd == NULL
            RETURN NULL
        ENDIF
        LOCAL offset := IIF(leadingFieldPosition > 0, 1, 0) AS INT
        VAR positions := INT[]{pairs:Count + offset}
        IF offset == 1
            positions[1] := leadingFieldPosition
        ENDIF
        FOR LOCAL i := 0 AS INT TO pairs:Count - 1
            LOCAL innerField := pairs[i]:InnerField AS SqlNameExpressionContext
            IF !String.IsNullOrEmpty(innerField:Table)
                VAR resolved := ResolveSourceTable(innerField:Table, innerAliases)
                IF !String.Equals(resolved, innerTable, StringComparison.OrdinalIgnoreCase)
                    RETURN NULL
                ENDIF
            ENDIF
            LOCAL pos := (INT)innerRdd:FieldIndex(innerField:Name) AS INT
            IF pos <= 0
                RETURN NULL
            ENDIF
            positions[i + 1 + offset] := pos
        NEXT
        RETURN positions

    PRIVATE STATIC METHOD TryCollectBranchColumnFieldDefs(branch AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, defs OUT List<SqlFieldDefinition>) AS LOGIC
        defs := List<SqlFieldDefinition>{}
        IF branch == NULL .OR. branch:TableList:Count != 1
            RETURN FALSE
        ENDIF
        VAR branchTable := (STRING)branch:TableList[0]
        IF !Used(branchTable)
            RETURN FALSE
        ENDIF
        VAR branchScope := SqlAliasScope{branch:TableAliases, outerScope?:AliasScope}
        FOREACH VAR item IN branch:SelectList
            IF item IS SqlWildcardExpressionContext VAR wildcard
                IF !String.IsNullOrEmpty(wildcard:Table) .AND. !branch:TableAliases:ContainsKey(wildcard:Table)
                    RETURN FALSE
                ENDIF
                IF !SqlWorkAreaScope.TryEnter(branchTable, OUT VAR areaScope, OUT VAR rdd)
                    RETURN FALSE
                ENDIF
                TRY
                    VAR tableStruct := ReadSqlSchema(rdd)
                    FOR LOCAL col := 1 AS INT TO tableStruct:Length
                        defs:Add(tableStruct[col])
                    NEXT
                FINALLY
                    areaScope:Restore()
                END TRY
            ELSE
                VAR fieldDef := InferScalarProjectionFieldDefinition(item, branchScope, branch:DerivedTables)
                IF fieldDef == NULL
                    RETURN FALSE
                ENDIF
                defs:Add(fieldDef)
            ENDIF
        NEXT
        RETURN defs:Count > 0

    PRIVATE STATIC METHOD AreUnionBranchSchemasCompatible(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, requireSingleColumn AS LOGIC, mergedSingleField OUT SqlFieldDefinition) AS LOGIC
        mergedSingleField := NULL
        IF !TryCollectBranchColumnFieldDefs(query, outerScope, OUT VAR mergedDefs)
            RETURN FALSE
        ENDIF
        IF requireSingleColumn .AND. mergedDefs:Count != 1
            RETURN FALSE
        ENDIF
        FOREACH VAR branch IN query:UnionBranches
            IF !TryCollectBranchColumnFieldDefs(branch, outerScope, OUT VAR branchDefs) .OR. ;
               branchDefs:Count != mergedDefs:Count
                RETURN FALSE
            ENDIF
            FOR LOCAL col := 0 AS INT TO mergedDefs:Count - 1
                IF !TryWidenFieldDefinitions(mergedDefs[col], branchDefs[col], OUT VAR widened)
                    RETURN FALSE
                ENDIF
                mergedDefs[col] := widened
            NEXT
        NEXT
        IF requireSingleColumn
            mergedSingleField := mergedDefs[0]
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD AnyBranchExpression(branch AS FoxSelectContext, whereClause AS SqlExpressionContext, ;
        matches AS Func<SqlExpressionContext, LOGIC, LOGIC>, skipProjection := FALSE AS LOGIC) AS LOGIC
        // The second argument indicates whether the clause can reference a SELECT alias.
        IF !skipProjection
            FOREACH VAR item IN branch:SelectList
                IF matches(item, FALSE)
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        IF matches(whereClause, FALSE) .OR. matches(branch:HavingClause, TRUE) .OR. matches(branch:TopExpression, FALSE)
            RETURN TRUE
        ENDIF
        FOREACH VAR item IN branch:GroupByItems
            IF matches(item, TRUE)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR joinContext IN branch:Joins
            IF matches(joinContext:OnClause, FALSE)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR item IN branch:OrderByClause
            IF matches(item:Expression, TRUE)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD HasSingleBranchExternalReference(branch AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, whereClause AS SqlExpressionContext, localShadow := NULL AS SqlAliasScope) AS LOGIC
        RETURN AnyBranchExpression(branch, whereClause, { expr, allowAliases => ;
            HasExternalSubqueryDependency(expr, branch:TableAliases, outerScope, localShadow, allowAliases, branch) })

    PRIVATE STATIC METHOD HasStableDmlExpressions(source AS FoxSelectContext, whereClause AS SqlExpressionContext, ;
        update AS FoxUpdateContext) AS LOGIC
        IF !IsStableForReuse(whereClause, TRUE, TRUE) .OR. ;
           (source != NULL .AND. !HasStableQueryExpressions(source, SqlReuseScope.Statement))
            RETURN FALSE
        ENDIF
        IF update != NULL
            FOREACH VAR value IN update:ValueList
                IF !IsStableForReuse(value, TRUE)
                    RETURN FALSE
                ENDIF
            NEXT
        ENDIF
        RETURN TRUE

    // Inspect siblings before preparing any one of them. A correlated cache key
    // cannot account for an additional nested dependency in the same scope.
    PRIVATE STATIC METHOD HasStableQueryExpressions(query AS FoxSelectContext, ;
        scope := SqlReuseScope.Correlated AS SqlReuseScope, existsOnly := FALSE AS LOGIC) AS LOGIC
        VAR skipProjection := existsOnly .AND. CanUseSubqueryOutput(query, SqlInMemorySubqueryKind.Exists)
        IF AnyBranchExpression(query, query:WhereClause, { expr, allowAliases => ;
            !IsStableForReuse(expr, scope != SqlReuseScope.Correlated, ;
                scope == SqlReuseScope.Statement .AND. expr == query:WhereClause) }, skipProjection)
            RETURN FALSE
        ENDIF
        FOREACH VAR buffering IN query:SourceBufferingExpressions
            IF buffering != NULL .AND. ContainsPotentiallyVolatileExpression(buffering)
                RETURN FALSE
            ENDIF
        NEXT
        FOREACH VAR source IN query:DerivedTables:Values
            IF !HasStableQueryExpressions(source, SqlReuseScope.Nested)
                RETURN FALSE
            ENDIF
        NEXT
        FOREACH VAR branch IN query:UnionBranches
            IF !HasStableQueryExpressions(branch, scope)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD IsStableForReuse(expression AS SqlExpressionContext, inspectNested AS LOGIC, ;
        allowDeleted := FALSE AS LOGIC) AS LOGIC
        IF expression == NULL
            RETURN TRUE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR nested
            RETURN inspectNested .AND. IsStableForReuse(nested:ValueExpression, TRUE) .AND. ;
                HasStableQueryExpressions(nested:Subquery, SqlReuseScope.Nested, nested:IsExists())
        ENDIF
        IF expression IS SqlSimpleExpressionContext .OR. ;
           (expression IS SqlFunctionCallExpressionContext VAR callExpr .AND. !SqlFunctionClassification.IsPureFunction(callExpr) .AND. ;
            !(allowDeleted .AND. IsZeroArgDeleted(callExpr)))
            RETURN FALSE
        ENDIF
        LOCAL stable := TRUE AS LOGIC
        expression:ForEachChild({ child => stable := stable .AND. IsStableForReuse(child, inspectNested, allowDeleted) })
        RETURN stable

    PRIVATE STATIC METHOD AreAllAliasesOpen(aliases AS IDictionary<STRING,STRING>) AS LOGIC
        IF aliases == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR tableName IN aliases:Values
            IF !Used(tableName)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD TryClassifyCorrelationKeyField(field AS SqlNameExpressionContext, ;
        combinedScope AS SqlAliasScope, innerAllOpen AS LOGIC, isInner OUT LOGIC, isOuter OUT LOGIC) AS LOGIC
        isInner := FALSE
        isOuter := FALSE
        IF field == NULL .OR. field:IsMemoryVariable(combinedScope)
            RETURN FALSE
        ENDIF
        IF String.IsNullOrEmpty(field:Table) .AND. !innerAllOpen
            RETURN FALSE
        ENDIF
        IF !combinedScope:TryResolveField(field, OUT VAR _, OUT VAR scopeDepth, FALSE)
            RETURN FALSE
        ENDIF
        isInner := scopeDepth == 0
        isOuter := scopeDepth >= 1
        RETURN TRUE

    PRIVATE STATIC METHOD ExtractCorrelatedKeyEqualities(expression AS SqlExpressionContext, ;
        innerAliases AS IDictionary<STRING,STRING>, outerScope AS SqlCorrelationScope, ;
        keys AS IList<SqlEqualityKeyFieldPair>) AS SqlExpressionContext
        IF expression == NULL .OR. outerScope == NULL
            RETURN expression
        ENDIF
        VAR combinedScope := SqlAliasScope{innerAliases, outerScope:AliasScope}
        LOCAL innerAllOpen := AreAllAliasesOpen(innerAliases) AS LOGIC
        RETURN ExtractCorrelatedKeyEqualitiesCore(expression, combinedScope, innerAllOpen, keys)

    PRIVATE STATIC METHOD ExtractCorrelatedKeyEqualitiesCore(expression AS SqlExpressionContext, ;
        combinedScope AS SqlAliasScope, innerAllOpen AS LOGIC, ;
        keys AS IList<SqlEqualityKeyFieldPair>) AS SqlExpressionContext
        IF expression == NULL
            RETURN NULL
        ENDIF
        IF expression IS SqlParenExpressionContext VAR paren
            VAR residual := ExtractCorrelatedKeyEqualitiesCore(paren:Expr, combinedScope, innerAllOpen, keys)
            IF residual == NULL
                RETURN NULL
            ENDIF
            RETURN SqlParenExpressionContext{} { Open := paren:Open, Expr := residual, Close := paren:Close }
        ENDIF
        IF expression IS SqlLogicExpressionContext VAR logicExpression .AND. logicExpression:Op:Type == XTokenType.AND
            VAR leftResidual := ExtractCorrelatedKeyEqualitiesCore(logicExpression:Left, combinedScope, innerAllOpen, keys)
            VAR rightResidual := ExtractCorrelatedKeyEqualitiesCore(logicExpression:Right, combinedScope, innerAllOpen, keys)
            IF leftResidual == NULL
                RETURN rightResidual
            ELSEIF rightResidual == NULL
                RETURN leftResidual
            ENDIF
            RETURN SqlLogicExpressionContext{} { Left := leftResidual, Op := logicExpression:Op, Right := rightResidual }
        ENDIF
        IF expression IS SqlCompareExpressionContext VAR compare .AND. compare:Op:Type == XTokenType.EQ .AND. ;
           compare:Left IS SqlNameExpressionContext VAR leftField .AND. ;
           compare:Right IS SqlNameExpressionContext VAR rightField
            IF TryClassifyCorrelationKeyField(leftField, combinedScope, innerAllOpen, OUT VAR leftInner, OUT VAR leftOuter) .AND. ;
               TryClassifyCorrelationKeyField(rightField, combinedScope, innerAllOpen, OUT VAR rightInner, OUT VAR rightOuter)
                IF leftInner .AND. rightOuter
                    keys:Add(SqlEqualityKeyFieldPair{rightField, leftField})
                    RETURN NULL
                ELSEIF rightInner .AND. leftOuter
                    keys:Add(SqlEqualityKeyFieldPair{leftField, rightField})
                    RETURN NULL
                ENDIF
            ENDIF
        ENDIF
        RETURN expression

    PRIVATE STATIC METHOD AreInnerScalarExpressionFieldsValid(expression AS SqlExpressionContext, ;
        innerAliases AS Dictionary<STRING,STRING>, innerTable AS STRING, innerRdd AS IRdd) AS LOGIC
        IF expression == NULL
            RETURN TRUE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR field
            IF field:IsMemoryVariable(innerAliases)
                RETURN TRUE
            ENDIF
            IF !String.IsNullOrEmpty(field:Table)
                VAR resolved := ResolveSourceTable(field:Table, innerAliases)
                RETURN String.Equals(resolved, innerTable, StringComparison.OrdinalIgnoreCase) .AND. ;
                       innerRdd:FieldIndex(field:Name) > 0
            ENDIF
            RETURN innerRdd:FieldIndex(field:Name) > 0 .OR. XSharp.MemVar.TryGet(field:Name, OUT VAR _)
        ELSEIF expression IS SqlSubqueryExpressionContext
            RETURN FALSE
        ENDIF
        LOCAL valid := TRUE AS LOGIC
        expression:ForEachChild({ child => valid := valid .AND. AreInnerScalarExpressionFieldsValid(child, innerAliases, innerTable, innerRdd) })
        RETURN valid

    PRIVATE STATIC METHOD CopyCorrelationKey(rowValues AS USUAL[], keyCount AS INT, keyCopy OUT USUAL[]) AS LOGIC
        keyCopy := NULL
        FOR LOCAL index := 1 AS INT TO keyCount
            IF rowValues[index]:IsNull
                RETURN FALSE
            ENDIF
        NEXT
        keyCopy := USUAL[]{keyCount}
        FOR LOCAL index := 1 AS INT TO keyCount
            keyCopy[index] := rowValues[index]
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD ContainsInSubqueryExpression(expression AS SqlExpressionContext) AS LOGIC
        RETURN SqlExpressionAnalysis.Analyze(expression):ContainsSubquery

END CLASS
END NAMESPACE
