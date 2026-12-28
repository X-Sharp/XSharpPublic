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

INTERNAL STATIC CLASS SqlSubqueryEligibility

    // Extrema retain the storage constraints of their argument.
    INTERNAL STATIC METHOD SubqueryStorageOperand(expression AS SqlExpressionContext) AS SqlExpressionContext
        VAR operand := SqlExpressionContext.Unwrap(expression)
        IF operand IS SqlAggregateExpressionContext VAR aggregate .AND. ;
           (aggregate:FunctionToken:Type == XTokenType.MIN .OR. aggregate:FunctionToken:Type == XTokenType.MAX)
            operand := SqlExpressionContext.Unwrap(aggregate:Argument)
        ENDIF
        RETURN operand

    INTERNAL STATIC METHOD CanBypassSubqueryStorage(expression AS SqlExpressionContext, column AS SqlFieldDefinition, ;
        aliases AS IDictionary<STRING,STRING>) AS LOGIC
        IF column == NULL
            RETURN TRUE
        ENDIF
        IF column:FieldType == DbFieldType.DateTime
            // DBFVFP promotes dates, stores whole seconds and maps blank nullable timestamps to NULL.
            RETURN SqlExpressionContext.Unwrap(expression) IS SqlNameExpressionContext .AND. !column:Flags:HasFlag(DBFFieldFlags.Nullable)
        ENDIF
        IF column:FieldType != DbFieldType.Number .AND. column:FieldType != DbFieldType.Float
            RETURN TRUE
        ENDIF
        IF !(SubqueryStorageOperand(expression) IS SqlCastExpressionContext VAR castExpr)
            RETURN TRUE
        ENDIF
        // A narrowing cast can overflow after rounding. Keep the cursor's actual
        // write error, and decide before evaluating any row or callback.
        // An inferred calculation width is not an upper bound (e.g. 2^40).
        IF RuntimeState.Dialect == XSharpDialect.FoxPro .AND. ;
           !(SqlExpressionContext.Unwrap(castExpr:Expr) IS SqlNameExpressionContext) .AND. ;
           !SqlExpressionAnalysis.IsIndexLiteral(castExpr:Expr)
            RETURN FALSE
        ENDIF
        VAR source := SqlFieldInference.InferScalarProjectionFieldDefinition(castExpr:Expr, aliases)
        VAR available := column:Width - IIF(column:Decimals > 0, column:Decimals + 1, 0)
        IF source?:FieldType == DbFieldType.Integer
            RETURN available >= 11
        ENDIF
        IF source == NULL .OR. (source:FieldType != DbFieldType.Number .AND. source:FieldType != DbFieldType.Float)
            RETURN FALSE
        ENDIF
        VAR required := source:Width - IIF(source:Decimals > 0, source:Decimals + 1, 0)
        RETURN required + IIF(source:Decimals > column:Decimals, 1, 0) <= available

    INTERNAL STATIC METHOD CanReadJoinedValue(query AS FoxSelectContext, aliases AS SqlAliasScope, ;
        plan AS SqlSelectOutputPlan) AS LOGIC
        IF plan:HasDynamicProjections
            RETURN FALSE
        ENDIF
        // Bypass the output DBF only for fields that need no conversion on write.
        VAR field := SqlFieldBinding.EarlyExitField(query:SelectList[0], aliases, TRUE)
        VAR column := plan:Writer:Schema:FieldList[1]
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
            IF !SqlJoinEligibility.IsStableJoinSource(rdd) .OR. ;
               (vfpOnly .AND. !String.Equals(rdd:Driver, SqlDatabaseAdapter.VfpDriver, StringComparison.OrdinalIgnoreCase))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    INTERNAL STATIC METHOD PrepareExistsSelect(query AS FoxSelectContext, aliases AS SqlAliasScope, ;
        subquery REF SqlSubqueryCursorExecution) AS FoxSelectContext
        ValidateExistsProjection(query, aliases)
        // A full scan may still be necessary, but its projection is never used.
        IF !CanStopJoinedExists(query, aliases)
            subquery := NULL
        ENDIF
        VAR branch := SqlSelectBranch.CopySelectBranch(query, query:TargetCursor)
        branch:SelectList := List<SqlExpressionContext>{}
        branch:SelectList:Add(SqlLiteralExpressionContext{} { Token := XSqlLexer{"1"}:NextToken() })
        branch:FieldSelectionList := NULL
        RETURN branch

    PRIVATE STATIC METHOD CanStopJoinedExists(query AS FoxSelectContext, aliases AS SqlAliasScope) AS LOGIC
        IF query:TableList:Count < 2 .OR. !SqlOptimizationEligibility.CanOptimize() .OR. !HasStableSubquerySources(query) .OR. ;
           !SqlExpressionSafety.IsSafeEarlyExitPredicate(query:WhereClause, aliases)
            RETURN FALSE
        ENDIF
        // Simple two-table joins also support lexical references in ON.
        RETURN SqlJoinEligibility.HasSafeJoinPredicates(query, aliases, ;
            query:TableList:Count > 2 .OR. query:HasNestedJoinGroups .OR. SqlQueryFacts.HasOuterJoin(query))

    // DISTINCT, GROUP BY and UNION evaluate projections. Even a pure cast can fail.
    INTERNAL STATIC METHOD CanSkipMaterializedExistsProjection(query AS FoxSelectContext) AS LOGIC
        VAR aliases := SqlAliasScope{query:TableAliases}
        RETURN !query:SelectList:Any({ item => !(item IS SqlWildcardExpressionContext) .AND. ;
            SqlExpressionSafety.SafeOperandType(item, aliases) == NULL })

    INTERNAL STATIC METHOD ValidateExistsProjection(query AS FoxSelectContext, ;
        aliasScope := NULL AS SqlAliasScope) AS VOID
        VAR scope := aliasScope ?? SqlAliasScope{query:TableAliases}
        FOREACH VAR item IN query:SelectList
            IF item IS SqlWildcardExpressionContext VAR wildcard .AND. ;
               !String.IsNullOrEmpty(wildcard:Table) .AND. !query:TableAliases:ContainsKey(wildcard:Table)
                THROW Error{"Invalid EXISTS projection alias: " + wildcard:Table}
            ENDIF
            SqlColumnValidation.ValidateColumns(item, scope, NULL, TRUE)
        NEXT
        RETURN

    INTERNAL STATIC METHOD TryCollectSimpleGroupColumns(query AS FoxSelectContext, innerTable AS STRING, ;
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
    INTERNAL STATIC METHOD CanBindSubqueryFields(owner AS SqlCorrelationScope, query AS FoxSelectContext) AS LOGIC
        IF owner == NULL .OR. owner:Parent != NULL .OR. owner:IsDml .OR. owner:NullExtendedTables != NULL .OR. ;
           !SqlOptimizationEligibility.CanOptimize(owner) .OR. DbTransactionManager.CurrentLevel != 0
            RETURN FALSE
        ENDIF
        FOREACH VAR table IN owner:OwnAliases:Values
            IF !SqlSourceStability.CanBindFields(SqlWorkarea.TryGetRdd(table))
                RETURN FALSE
            ENDIF
        NEXT
        FOREACH VAR table IN query:TableList
            IF !SqlSourceStability.CanBindFields(SqlWorkarea.TryGetRdd(table))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

END CLASS
END NAMESPACE
