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

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD CanOptimizeSubqueries(outerScope := NULL AS SqlCorrelationScope) AS LOGIC
        RETURN RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. ;
            (outerScope == NULL .OR. !outerScope:HasVolatileExpressions)

    // A branch of a UNION may execute independently once its caller owns the merge.
    PRIVATE STATIC METHOD HasSimpleSubqueryOutput(query AS FoxSelectContext, ignoreUnionBranches := FALSE AS LOGIC) AS LOGIC
        RETURN query:DerivedTables:Count == 0 .AND. query:GroupByItems:Count == 0 .AND. query:HavingClause == NULL .AND. ;
            query:OrderByClause:Count == 0 .AND. (ignoreUnionBranches .OR. query:UnionBranches:Count == 0) .AND. ;
            query:TopExpression == NULL .AND. String.IsNullOrEmpty(query:TopCount)

    PRIVATE STATIC METHOD HasNestedProjection(query AS FoxSelectContext) AS LOGIC
        RETURN query:SelectList:Any({ item => SqlExpressionAnalysis.Analyze(item):ContainsSubquery })

    PRIVATE STATIC METHOD CanUseSubqueryOutput(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind) AS LOGIC
        IF !HasSimpleSubqueryOutput(query)
            RETURN FALSE
        ENDIF
        IF kind == SqlInMemorySubqueryKind.Exists
            RETURN !query:IsDistinct .AND. !HasNestedProjection(query)
        ENDIF
        RETURN query:TableList:Count > 1 .AND. CanOptimizeSubqueries() .AND. ;
            SqlExpressionContext.Unwrap(query:SelectList[0]) IS SqlNameExpressionContext .AND. HasStableJoinExpressions(query)

    PRIVATE STATIC METHOD CanBypassSubqueryStorage(expression AS SqlExpressionContext, column AS SqlFieldDefinition, ;
        aliases AS IDictionary<STRING,STRING>) AS LOGIC
        IF column == NULL
            RETURN TRUE
        ENDIF
        VAR operand := SqlExpressionContext.Unwrap(expression)
        IF column:FieldType == DbFieldType.DateTime
            // DBFVFP promotes dates, stores whole seconds and maps blank nullable timestamps to NULL.
            RETURN operand IS SqlNameExpressionContext .AND. !column:Flags:HasFlag(DBFFieldFlags.Nullable)
        ENDIF
        IF column:FieldType != DbFieldType.Number .AND. column:FieldType != DbFieldType.Float
            RETURN TRUE
        ENDIF
        IF operand IS SqlAggregateExpressionContext VAR aggregate .AND. ;
           (aggregate:FunctionToken:Type == XTokenType.MIN .OR. aggregate:FunctionToken:Type == XTokenType.MAX)
            operand := SqlExpressionContext.Unwrap(aggregate:Argument)
        ENDIF
        IF !(operand IS SqlCastExpressionContext VAR castExpr)
            RETURN TRUE
        ENDIF
        // A narrowing cast can overflow after rounding. Keep the cursor's actual
        // write error, and decide before evaluating any row or callback.
        VAR source := InferScalarProjectionFieldDefinition(castExpr:Expr, aliases)
        VAR available := column:Width - IIF(column:Decimals > 0, column:Decimals + 1, 0)
        IF source?:FieldType == DbFieldType.Integer
            RETURN available >= 11
        ENDIF
        IF source == NULL .OR. (source:FieldType != DbFieldType.Number .AND. source:FieldType != DbFieldType.Float)
            RETURN FALSE
        ENDIF
        VAR required := source:Width - IIF(source:Decimals > 0, source:Decimals + 1, 0)
        RETURN required + IIF(source:Decimals > column:Decimals, 1, 0) <= available

    PRIVATE STATIC METHOD CanReadJoinedValue(query AS FoxSelectContext, aliases AS SqlAliasScope, ;
        plan AS SqlSelectOutputPlan) AS LOGIC
        IF plan:HasDynamicProjections
            RETURN FALSE
        ENDIF
        // Bypass the output DBF only for fields that need no conversion on write.
        VAR field := SqlFieldBinding.EarlyExitField(query:SelectList[0], aliases, TRUE)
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
            RETURN HasStableSubquerySources(query)
        CASE DbFieldType.DateTime
            // DBFVFP stores whole seconds and converts blank timestamps to NULL in nullable fields.
            RETURN !plan:Projections[0]:IsNullable .AND. HasStableSubquerySources(query, TRUE)
        END SWITCH
        RETURN FALSE

    PRIVATE STATIC METHOD HasStableSubquerySources(query AS FoxSelectContext, vfpOnly := FALSE AS LOGIC) AS LOGIC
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
        IF query:TableList:Count < 2 .OR. !CanOptimizeSubqueries() .OR. !HasStableSubquerySources(query) .OR. ;
           !IsSafeEarlyExitPredicate(query:WhereClause, aliases)
            RETURN FALSE
        ENDIF
        // Simple two-table joins also support lexical references in ON.
        RETURN HasSafeJoinPredicates(query, aliases, ;
            query:TableList:Count > 2 .OR. query:HasNestedJoinGroups .OR. HasOuterJoin(query))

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
                VAR tableName := SqlFieldBinding.ResolveSourceTable(field:Table, aliases)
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
            VAR unwrapped := SqlExpressionContext.Unwrap(groupItem)
            IF !(unwrapped IS SqlNameExpressionContext VAR field) .OR. field:IsMemoryVariable(query:TableAliases)
                RETURN FALSE
            ENDIF
            IF !String.IsNullOrEmpty(field:Table)
                VAR resolved := SqlFieldBinding.ResolveSourceTable(field:Table, query:TableAliases)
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

    // Bind only within the current SELECT. Inherited NULLs require live alias resolution.
    PRIVATE STATIC METHOD CanBindSubqueryFields(owner AS SqlCorrelationScope, query AS FoxSelectContext) AS LOGIC
        IF owner == NULL .OR. owner:Parent != NULL .OR. owner:IsDml .OR. owner:NullExtendedTables != NULL .OR. ;
           !CanOptimizeSubqueries(owner) .OR. DbTransactionManager.CurrentLevel != 0
            RETURN FALSE
        ENDIF
        FOREACH VAR table IN owner:OwnAliases:Values
            IF !CanBindSubquerySource(SqlWorkarea.TryGetRdd(table))
                RETURN FALSE
            ENDIF
        NEXT
        FOREACH VAR table IN query:TableList
            IF !CanBindSubquerySource(SqlWorkarea.TryGetRdd(table))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD CanBindSubquerySource(rdd AS IRdd) AS LOGIC
        RETURN SqlSourceStability.IsBuiltinDbf(rdd) .AND. SqlSourceStability.IsStableFieldSource(rdd)
END CLASS
END NAMESPACE
