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
    PRIVATE STATIC METHOD FindMembershipCandidate(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope, tableName AS STRING, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS SqlSubqueryExpressionContext
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN FindMembershipCandidate(paren:Expr, outerScope, tableName, subqueryResults)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression .AND. ;
               logicExpression:Op:Type == XTokenType.AND
            VAR candidate := FindMembershipCandidate(logicExpression:Left, outerScope, tableName, subqueryResults)
            IF candidate != NULL
                RETURN candidate
            ENDIF
            RETURN FindMembershipCandidate(logicExpression:Right, outerScope, tableName, subqueryResults)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            IF !HasPreparedSubqueryValues(inExpression, subqueryResults) .OR. ;
               HasExternalSubqueryReference(inExpression:Subquery, outerScope) .OR. ;
               !(inExpression:ValueExpression IS SqlNameExpressionContext VAR field) .OR. ;
               String.IsNullOrEmpty(field:Table)
                RETURN NULL
            ENDIF
            LOCAL resolved := ResolveSourceTable(field:Table, outerScope?:AliasScope) AS STRING
            IF String.Equals(resolved, tableName, StringComparison.OrdinalIgnoreCase)
                RETURN inExpression
            ENDIF
        ENDIF
        RETURN NULL

    // Pruning must not suppress a scalar cardinality error or a failure opening
    // a correlated source. Only admit correlated shapes whose execution is
    // known to be single-row (COUNT) or existence-only and uses open fields.
    PRIVATE STATIC METHOD IsSafeCorrelatedCandidate(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, scalar AS LOGIC) AS LOGIC
        IF outerScope == NULL .OR. query:TableList:Count != 1 .OR. query:SelectList:Count != 1 .OR. ;
           query:Joins:Count != 0 .OR. query:GroupByItems:Count != 0 .OR. ;
           query:HavingClause != NULL .OR. query:UnionBranches:Count != 0 .OR. ;
           query:OrderByClause:Count != 0 .OR. query:IsDistinct .OR. ;
           !String.IsNullOrEmpty(query:TopCount)
            RETURN FALSE
        ENDIF
        LOCAL innerTable := (STRING)query:TableList[0] AS STRING
        IF !Used(innerTable)
            RETURN FALSE
        ENDIF
        IF HasExternalSubqueryDependency(query:SelectList[0], query:TableAliases, outerScope, NULL, FALSE, query)
            RETURN FALSE
        ENDIF
        IF scalar
            IF !(query:SelectList[0] IS SqlAggregateExpressionContext VAR aggregate) .OR. ;
               !aggregate:IsStar .OR. ;
               (aggregate:FunctionToken:Type != XTokenType.COUNT .AND. ;
                aggregate:FunctionToken:Type != XTokenType.CNT)
                RETURN FALSE
            ENDIF
        ELSE
            VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
            IF !(query:SelectList[0] IS SqlNameExpressionContext VAR selected) .OR. ;
               String.IsNullOrEmpty(selected:Table) .OR. !query:TableAliases:ContainsKey(selected:Table) .OR. ;
               !String.Equals(query:TableAliases[selected:Table], innerTable, StringComparison.OrdinalIgnoreCase) .OR. ;
               innerRdd == NULL .OR. innerRdd:FieldIndex(selected:Name) == 0
                RETURN FALSE
            ENDIF
        ENDIF
        VAR correlationKeys := List<SqlEqualityKeyFieldPair>{}
        VAR innerOnlyWhere := ExtractCorrelatedKeyEqualities(query:WhereClause, ;
            query:TableAliases, outerScope, correlationKeys)
        IF correlationKeys:Count == 0 .OR. ;
           (innerOnlyWhere != NULL .AND. ;
            (HasExternalSubqueryDependency(innerOnlyWhere, query:TableAliases, outerScope, NULL, FALSE, query) .OR. ;
             ContainsInSubqueryExpression(innerOnlyWhere)))
            RETURN FALSE
        ENDIF
        VAR innerScope := SqlAliasScope{query:TableAliases}
        FOREACH VAR keyPair IN correlationKeys
            IF !innerScope:TryResolveField(keyPair:InnerField, OUT VAR innerKeyTable, OUT VAR _, FALSE) .OR. ;
               !outerScope:AliasScope:TryResolveField(keyPair:OuterField, OUT VAR outerKeyTable, OUT VAR _, FALSE)
                RETURN FALSE
            ENDIF
            IF !String.Equals(innerKeyTable, innerTable, StringComparison.OrdinalIgnoreCase) .OR. ;
               !Used(outerKeyTable) .OR. ;
               !SqlEqualityKeyFieldsCompatible(outerKeyTable, keyPair:OuterField:Name, ;
                                                innerKeyTable, keyPair:InnerField:Name)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD HasUnsafeCorrelatedCandidate(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF subqueryExpression:IsQuantified()
                RETURN TRUE
            ELSEIF subqueryExpression:IsScalar()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery, outerScope) .AND. ;
                       !IsSafeCorrelatedCandidate(subqueryExpression:Subquery, outerScope, TRUE)
            ELSEIF subqueryExpression:IsExists()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery, outerScope) .AND. ;
                       !IsSafeCorrelatedCandidate(subqueryExpression:Subquery, outerScope, FALSE)
            ELSEIF subqueryExpression:IsIn()
                RETURN HasExternalSubqueryReference(subqueryExpression:Subquery, outerScope)
            ENDIF
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. HasUnsafeCorrelatedCandidate(child, outerScope) })
        RETURN found

    PRIVATE STATIC METHOD IsSafeMembershipOperand(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            RETURN !HasExternalSubqueryReference(scalarExpression:Subquery, outerScope) .OR. ;
                   IsSafeCorrelatedCandidate(scalarExpression:Subquery, outerScope, TRUE)
        ELSEIF expression IS SqlNameExpressionContext VAR field
            IF outerScope == NULL .OR. String.IsNullOrEmpty(field:Table) .OR. ;
               !outerScope:AliasScope:TryResolveQualifiedTable(field:Table, OUT VAR tableName, OUT VAR _)
                RETURN FALSE
            ENDIF
            VAR tableRdd := SqlWorkarea.TryGetRdd(tableName)
            RETURN tableRdd != NULL .AND. tableRdd:FieldIndex(field:Name) > 0
        ELSEIF expression IS SqlLiteralExpressionContext VAR literal
            VAR tokenType := literal:Token:Type
            RETURN tokenType == XTokenType.NUMERIC_CONST .OR. tokenType == XTokenType.STRING_CONST .OR. ;
                   tokenType == XTokenType.DATE_CONST .OR. tokenType == XTokenType.DATETIME_CONST .OR. ;
                   tokenType == XTokenType.TRUE_CONST .OR. tokenType == XTokenType.FALSE_CONST
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD IsNumericMembershipOperand(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope, subqueryResults := NULL AS SqlSubqueryResultStore) AS LOGIC
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            // Deferred correlated values have not been read yet. Eligibility
            // already restricts them to COUNT(*), which is numeric.
            IF !TryGetPreparedScalarValue(scalarExpression, subqueryResults, OUT VAR scalarValue)
                RETURN TRUE
            ENDIF
            RETURN IsNil(scalarValue) .OR. scalarValue:IsNull .OR. scalarValue:IsNumeric
        ELSEIF expression IS SqlNameExpressionContext VAR field
            IF outerScope == NULL .OR. String.IsNullOrEmpty(field:Table) .OR. ;
               !outerScope:AliasScope:TryResolveQualifiedTable(field:Table, OUT VAR tableName, OUT VAR _)
                RETURN FALSE
            ENDIF
            RETURN IsNumericSqlFieldType(HashJoinFieldType(tableName, field:Name))
        ELSEIF expression IS SqlLiteralExpressionContext VAR literal
            RETURN literal:Token:Type == XTokenType.NUMERIC_CONST
        ENDIF
        RETURN FALSE

    // Do not skip evaluation of volatile expressions or expressions that can
    // fail on rows rejected by the bitmap.
    PRIVATE STATIC METHOD IsSafeMembershipRemainder(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope, hasScalar AS LOGIC, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS LOGIC
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN IsSafeMembershipRemainder(paren:Expr, outerScope, hasScalar, subqueryResults)
        ELSEIF expression IS SqlLogicExpressionContext VAR logicExpression
            RETURN logicExpression:Op:Type == XTokenType.AND .AND. ;
                   IsSafeMembershipRemainder(logicExpression:Left, outerScope, hasScalar, subqueryResults) .AND. ;
                   IsSafeMembershipRemainder(logicExpression:Right, outerScope, hasScalar, subqueryResults)
        ELSEIF expression IS SqlCompareExpressionContext VAR comparison
            RETURN IsSafeMembershipOperand(comparison:Left, outerScope) .AND. ;
                   IsSafeMembershipOperand(comparison:Right, outerScope) .AND. ;
                   (!hasScalar .OR. (IsNumericMembershipOperand(comparison:Left, outerScope, subqueryResults) .AND. ;
                                     IsNumericMembershipOperand(comparison:Right, outerScope, subqueryResults)))
        ELSEIF expression IS SqlSubqueryExpressionContext VAR inExpression .AND. inExpression:IsIn()
            RETURN HasPreparedSubqueryValues(inExpression, subqueryResults) .AND. ;
                   !HasExternalSubqueryReference(inExpression:Subquery, outerScope) .AND. ;
                   IsSafeMembershipOperand(inExpression:ValueExpression, outerScope)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR existsExpression .AND. existsExpression:IsExists()
            RETURN !HasExternalSubqueryReference(existsExpression:Subquery, outerScope) .OR. ;
                   IsSafeCorrelatedCandidate(existsExpression:Subquery, outerScope, FALSE)
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD BuildMembershipCandidates(expression AS SqlSubqueryExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, tableName AS STRING, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS List<LONG>
        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR areaScope, OUT VAR tableRdd)
            RETURN NULL
        ENDIF
        LOCAL savedRecNo := (LONG)tableRdd:RecNo AS LONG
        LOCAL wasBof := tableRdd:BoF AS LOGIC
        LOCAL wasEof := tableRdd:EoF AS LOGIC
        LOCAL candidates := NULL AS List<LONG>
        TRY
            VAR evaluationContext := SqlExpressionEvaluationContext{aliases, NULL, subqueryResults}
            VAR predicate := SqlExpressionExecutor.CompilePredicate(expression, evaluationContext)
            VAR bitmap := RecordBitmap{}
            bitmap:Length := (LONG)tableRdd:RecCount
            VAR visited := List<LONG>{}
            SqlWorkarea.GoTopChecked(tableRdd)
            DO WHILE !tableRdd:EoF
                LOCAL recordNumber := (LONG)tableRdd:RecNo AS LONG
                visited:Add(recordNumber)
                IF predicate:Evaluate() == SqlTriState.True
                    bitmap:SetMatchState(recordNumber, RecordBitmap.RecordMatchState.Match)
                ENDIF
                SqlWorkarea.SkipChecked(tableRdd, 1)
            ENDDO
            candidates := List<LONG>{}
            FOREACH VAR recordNumber IN visited
                IF bitmap:GetMatchState(recordNumber) == RecordBitmap.RecordMatchState.Match
                    candidates:Add(recordNumber)
                ENDIF
            NEXT
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.MembershipBitmaps)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.MembershipCandidates, candidates:Count)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.MembershipScanned, visited:Count)
        CATCH failure AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(failure)
                THROW
            ENDIF
            candidates := NULL
        FINALLY
            RestoreSourcePosition(tableRdd, savedRecNo, wasBof, wasEof, areaScope)
        END TRY
        RETURN candidates

END CLASS
END NAMESPACE
