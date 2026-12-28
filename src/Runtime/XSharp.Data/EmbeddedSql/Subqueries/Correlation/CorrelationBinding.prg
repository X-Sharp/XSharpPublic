//
// Copyright (c) XSharp B.V. All Rights Reserved.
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

INTERNAL STATIC CLASS SqlCorrelationBinding
    INTERNAL STATIC METHOD SupportsBranch(query AS FoxSelectContext) AS LOGIC
        RETURN query:TableList:Count == 1 .AND. query:DerivedTables:Count == 0 .AND. query:Joins:Count == 0 .AND. ;
            query:HavingClause == NULL .AND. query:OrderByClause:Count == 0 .AND. ;
            query:TopExpression == NULL .AND. String.IsNullOrEmpty(query:TopCount)

    // Only the parent owns a reusable snapshot. Duplicate source cursors have a
    // different lifetime and cannot be retained across correlated executions.
    INTERNAL STATIC METHOD BindTemporary(query AS FoxSelectContext, owner AS SqlCorrelationScope, ;
        aliases AS SqlAliasScope) AS ISqlCandidateLookup
        IF !SqlTemporaryIndexStore.Enabled .OR. owner == NULL .OR. query:WhereClause == NULL .OR. ;
           query:TableList:Count != 1 .OR. query:DerivedTables:Count != 0 .OR. !SqlSubqueryEligibility.CanBindSubqueryFields(owner, query)
            RETURN NULL
        ENDIF
        VAR outer := owner:CollectAllTableNames()
        IF outer:Count != 1 .OR. SqlSourceBinding.ContainsName(outer, query:TableList[0])
            RETURN NULL
        ENDIF
        VAR parent := SqlWorkarea.TryGetRdd(outer[0])
        IF !StableCorrelationSources(parent, SqlWorkarea.TryGetRdd(query:TableList[0]))
            RETURN NULL
        ENDIF
        RETURN SqlTemporaryBinding.Records(owner, query, query:WhereClause, outer, query:TableList, (LONG)parent:RecCount, ;
            NULL, NULL, aliases)

    // Bind all evaluator kinds to the same inner field order.
    INTERNAL STATIC METHOD TryBind(query AS FoxSelectContext, outerScope AS SqlCorrelationScope, ;
        allowProbe AS LOGIC, scan OUT SqlCorrelationPlan, valuePosition := 0 AS INT) AS LOGIC
        scan := SqlCorrelationPlan{}{Query := query}
        VAR pairs := List<SqlEqualityKeyFieldPair>{}
        scan:Remainder := ExtractCorrelatedKeyEqualities(query:WhereClause, query:TableAliases, outerScope, pairs)
        IF pairs:Count == 0 .OR. SqlSubqueryAnalysis.HasExternalSubqueryDependency(scan:Remainder, query:TableAliases, outerScope, NULL, FALSE, query)
            RETURN FALSE
        ENDIF

        VAR innerTable := (STRING)query:TableList[0]
        VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
        IF innerRdd == NULL
            RETURN FALSE
        ENDIF
        VAR innerScope := SqlAliasScope{query:TableAliases}
        VAR context := SqlExpressionEvaluationContext{outerScope:AliasScope, NULL, NULL, outerScope:NullExtendedTables}
        IF SqlSubqueryEligibility.CanBindSubqueryFields(outerScope, query)
            context:DirectFieldScope := outerScope:AliasScope
            scan:DirectScope := innerScope
        ENDIF
        scan:Keys:KeyPlans := List<SqlExpressionPlan>{pairs:Count}
        VAR offset := IIF(valuePosition > 0, 1, 0)
        scan:Keys:Positions := INT[]{pairs:Count + offset}
        IF offset > 0
            scan:Keys:Positions[1] := valuePosition
        ENDIF
        FOREACH VAR pair IN pairs
            IF !String.Equals(pair:InnerTable, innerTable, StringComparison.OrdinalIgnoreCase) .OR. !pair:Compatible
                RETURN FALSE
            ENDIF
            IF !SqlExpressionExecutor.TryCompileValue(pair:OuterField, context, OUT VAR plan)
                RETURN FALSE
            ENDIF
            VAR pos := (INT)innerRdd:FieldIndex(pair:InnerField:Name)
            IF pos <= 0
                RETURN FALSE
            ENDIF
            scan:Keys:KeyPlans:Add(plan)
            scan:Keys:Positions[scan:Keys:KeyPlans:Count + offset] := pos
        NEXT
        // A global aggregate can project or test a group even with no physical input row.
        IF allowProbe .AND. pairs:Count == 1 .AND. query:GroupByItems:Count == 0 .AND. ;
           SqlExpressionSafety.IsSafeEarlyExitPredicate(scan:Remainder, innerScope) .AND. ;
           (outerScope:OutputQuery == NULL .OR. !SqlSubqueryAnalysis.IsAggregateSelect(outerScope:OutputQuery))
            scan:OuterField := pairs[0]:OuterField
            scan:Scope := outerScope
            scan:UseOuterFilter := TRUE
        ENDIF
        RETURN TRUE

    INTERNAL STATIC METHOD StableCorrelationSources(outerRdd AS IRdd, innerRdd AS IRdd) AS LOGIC
        IF Object.ReferenceEquals(outerRdd, innerRdd) .OR. SetDeleted() .OR. DbTransactionManager.CurrentLevel > 0 .OR. ;
           !SqlSourceStability.IsStableProbeSource(outerRdd) .OR. !SqlSourceStability.IsStableProbeSource(innerRdd)
            RETURN FALSE
        ENDIF
        VAR storage := SqlCursor.GetStorage(outerRdd)
        RETURN storage == NULL .OR. !Object.ReferenceEquals(storage, SqlCursor.GetStorage(innerRdd))

    INTERNAL STATIC METHOD HasSingleBranchExternalReference(branch AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, whereClause AS SqlExpressionContext, localShadow := NULL AS SqlAliasScope) AS LOGIC
        RETURN SqlBranchExpressions.Any(branch, whereClause, { expr, allowAliases => ;
            SqlSubqueryAnalysis.HasExternalSubqueryDependency(expr, branch:TableAliases, outerScope, localShadow, allowAliases, branch) })

    INTERNAL STATIC METHOD AreAllAliasesOpen(aliases AS IDictionary<STRING,STRING>) AS LOGIC
        IF aliases == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR tableName IN aliases:Values
            IF !Used(tableName)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    INTERNAL STATIC METHOD ExtractCorrelatedKeyEqualities(expression AS SqlExpressionContext, ;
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
        // Unqualified names can be shadowed by an inner source that has not opened yet.
        IF SqlEqualityKeyFieldPair.TryGetFields(expression, OUT VAR leftField, OUT VAR rightField, OUT VAR extended) .AND. ;
           (innerAllOpen .OR. (!String.IsNullOrEmpty(leftField:Table) .AND. !String.IsNullOrEmpty(rightField:Table))) .AND. ;
           combinedScope:TryResolveField(leftField, OUT VAR leftTable, OUT VAR leftDepth, FALSE) .AND. ;
           combinedScope:TryResolveField(rightField, OUT VAR rightTable, OUT VAR rightDepth, FALSE) .AND. ;
           (leftDepth == 0) != (rightDepth == 0)
            IF extended .AND. (!SqlJoinLookupPlanner.StableJoinKeySource(leftTable) .OR. !SqlJoinLookupPlanner.StableJoinKeySource(rightTable))
                RETURN expression
            ENDIF
            IF leftDepth == 0
                keys:Add(SqlEqualityKeyFieldPair{rightField, leftField, rightTable, leftTable})
            ELSE
                keys:Add(SqlEqualityKeyFieldPair{leftField, rightField, leftTable, rightTable})
            ENDIF
            RETURN NULL
        ENDIF
        RETURN expression

    INTERNAL STATIC METHOD AreInnerScalarExpressionFieldsValid(expression AS SqlExpressionContext, ;
        innerAliases AS Dictionary<STRING,STRING>, innerTable AS STRING, innerRdd AS IRdd) AS LOGIC
        IF expression == NULL
            RETURN TRUE
        ENDIF
        IF expression IS SqlNameExpressionContext VAR field
            IF field:IsMemoryVariable(innerAliases)
                RETURN TRUE
            ENDIF
            IF !String.IsNullOrEmpty(field:Table)
                VAR resolved := SqlFieldBinding.ResolveSourceTable(field:Table, innerAliases)
                RETURN String.Equals(resolved, innerTable, StringComparison.OrdinalIgnoreCase) .AND. ;
                       innerRdd:FieldIndex(field:Name) > 0
            ENDIF
            RETURN innerRdd:FieldIndex(field:Name) > 0 .OR. field:TryResolveVariableOrConstant(OUT VAR _, OUT VAR _)
        ELSEIF expression IS SqlSubqueryExpressionContext
            RETURN FALSE
        ENDIF
        LOCAL valid := TRUE AS LOGIC
        expression:ForEachChild({ child => valid := valid .AND. AreInnerScalarExpressionFieldsValid(child, innerAliases, innerTable, innerRdd) })
        RETURN valid
END CLASS

END NAMESPACE
