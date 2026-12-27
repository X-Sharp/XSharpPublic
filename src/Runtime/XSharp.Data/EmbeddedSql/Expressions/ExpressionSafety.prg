//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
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

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD IsZeroArgDeleted(callExpr AS SqlFunctionCallExpressionContext) AS LOGIC
        RETURN callExpr:FunctionToken != NULL .AND. callExpr:FunctionToken:Type == XTokenType.FN_DELETED .AND. ;
            (callExpr:Exprs == NULL .OR. callExpr:Exprs:Count == 0)

    // VFP qualifies rows with independent AND terms before checking scalar cardinality,
    // even when the scalar comes first. UNKNOWN must still reach the subquery.
    PRIVATE STATIC METHOD ScalarQualification(expression AS SqlExpressionContext, plan REF SqlExpressionPlan, ;
        facts AS SqlExpressionFacts, scope AS SqlCorrelationScope) AS SqlExpressionPlan
        IF facts:ScalarSubquery == NULL .OR. scope:HasVolatileExpressions .OR. plan:Kind != SqlExpressionPlanKind.AndOp
            RETURN NULL
        ENDIF
        LOCAL qualification := NULL AS SqlExpressionPlan
        LOCAL residual := NULL AS SqlExpressionPlan
        IF !CollectQualification(expression, plan, scope:AliasScope, REF qualification, REF residual) .OR. ;
           qualification == NULL .OR. residual == NULL
            RETURN NULL
        ENDIF
        plan := residual
        RETURN qualification

    PRIVATE STATIC METHOD AndPlans(left AS SqlExpressionPlan, right AS SqlExpressionPlan) AS SqlExpressionPlan
        RETURN IIF(left == NULL, right, SqlExpressionPlan{}{Kind := SqlExpressionPlanKind.AndOp, Left := left, Right := right})

    PRIVATE STATIC METHOD CollectQualification(expression AS SqlExpressionContext, plan AS SqlExpressionPlan, ;
        aliases AS SqlAliasScope, qualification REF SqlExpressionPlan, residual REF SqlExpressionPlan) AS LOGIC
        IF plan:Kind == SqlExpressionPlanKind.AndOp .AND. SqlExpressionContext.Unwrap(expression) IS SqlLogicExpressionContext VAR pair
            RETURN CollectQualification(pair:Left, plan:Left, aliases, REF qualification, REF residual) .AND. ;
                CollectQualification(pair:Right, plan:Right, aliases, REF qualification, REF residual)
        ELSEIF CanSkipPredicate(expression, aliases)
            qualification := AndPlans(qualification, plan)
        ELSEIF SqlExpressionAnalysis.Analyze(expression):ContainsSubquery
            residual := AndPlans(residual, plan)
        ELSE
            // Do not move a later condition ahead of a potentially failing operand.
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD MatchesCorrelatedWhere(expression AS SqlExpressionContext, scope AS SqlCorrelationScope, ;
        results AS SqlSubqueryResultStore, qualification AS SqlExpressionPlan, predicate AS SqlExpressionPlan) AS LOGIC
        VAR state := IIF(qualification == NULL, SqlTriState.True, qualification:Evaluate())
        IF state == SqlTriState.False
            RETURN FALSE
        ENDIF
        PrepareSubqueryExpression(expression, scope, SqlSubqueryPreparationMode.RefreshCorrelated, results)
        RETURN MatchesPredicate(predicate) .AND. state == SqlTriState.True

    // A single-table index can prove an atomic predicate directly. When combining
    // predicates or moving them across a join, also prove what can be skipped.
    PRIVATE STATIC METHOD CandidatePredicate(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        results := NULL AS SqlSubqueryResultStore, singleTable := FALSE AS LOGIC) AS SqlExpressionContext
        VAR predicate := SqlExpressionContext.Unwrap(expression)
        IF singleTable .AND. !(predicate IS SqlLogicExpressionContext) .AND. ;
           !(predicate IS SqlSubqueryExpressionContext) .AND. !(predicate IS SqlLikeExpressionContext)
            RETURN expression
        ENDIF
        IF CanSkipPredicate(predicate, aliases, SqlPredicateUse.Candidate, results)
            RETURN expression
        ENDIF
        IF singleTable .AND. RuntimeState.SqlOptimizeExpressionIndexes .AND. CanProbeExpression(predicate, aliases)
            RETURN expression
        ENDIF
        RETURN CandidatePrefix(predicate, aliases)

    // Only relax the statement WHERE gate for an operand with a matching whole key.
    // Opaque terms remain volatile for reuse, early exit and join planning.
    PRIVATE STATIC METHOD CanProbeExpression(expression AS SqlExpressionContext, aliases AS SqlAliasScope) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLogicExpressionContext VAR pair
            RETURN (CanSkipPredicate(pair:Left, aliases) .OR. CanProbeExpression(pair:Left, aliases)) .AND. ;
                (CanSkipPredicate(pair:Right, aliases) .OR. CanProbeExpression(pair:Right, aliases))
        ENDIF
        LOCAL operand AS SqlExpressionContext
        IF expression IS SqlCompareExpressionContext VAR comparison
            IF !QueryOptimizer.TryExtractSimpleComparison(comparison, aliases, OUT VAR info) .OR. info:Target?:ExpressionOrder == NULL
                RETURN FALSE
            ENDIF
            VAR keyType := info:Target:ExpressionOrder:ExpressionType
            VAR boundType := SafeOperandType(info:InvariantExpression, aliases, SqlPredicateUse.Candidate)
            RETURN keyType == boundType .OR. (keyType == "N" .AND. SqlKeySemantics.IsNumeric(boundType))
        ELSEIF expression IS SqlLikeExpressionContext VAR pattern .AND. !pattern:IsNegated .AND. ;
               pattern:EscapeExpression == NULL .AND. RuntimeState.CollationMode == CollationMode.Ordinal .AND. ;
               SafeOperandType(pattern:PatternExpression, aliases, SqlPredicateUse.Candidate) == "C"
            operand := pattern:ValueExpression
        ELSEIF expression IS SqlBetweenExpressionContext VAR bounds .AND. !bounds:IsNegated .AND. ;
               SqlExpressionAnalysis.IsIndexLiteral(bounds:LowerExpression) .AND. SqlExpressionAnalysis.IsIndexLiteral(bounds:UpperExpression)
            operand := bounds:ValueExpression
        ELSEIF expression IS SqlInListExpressionContext VAR list .AND. !list:IsNegated
            FOREACH VAR item IN list:Items
                IF !SqlExpressionAnalysis.IsIndexLiteral(item)
                    RETURN FALSE
                ENDIF
            NEXT
            operand := list:ValueExpression
        ELSE
            RETURN FALSE
        ENDIF
        RETURN QueryOptimizer.TryMatchExpressionOrder(SqlExpressionContext.Unwrap(operand), aliases, OUT VAR target) .AND. ;
            (!(expression IS SqlLikeExpressionContext) .OR. target:ExpressionOrder:ExpressionType == "C")

    // UNKNOWN AND expr still evaluates expr. Only a definite FALSE in a leading
    // conjunction can suppress an error later in the predicate.
    PRIVATE STATIC METHOD CandidatePrefix(expression AS SqlExpressionContext, aliases AS SqlAliasScope) AS SqlExpressionContext
        IF SqlExpressionContext.Unwrap(expression) IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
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
        expression := SqlExpressionContext.Unwrap(expression)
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
            // Even a single-table comparison can fail converting a floating-point operand to Decimal.
            IF SqlKeySemantics.IsCurrencyFloatPair(leftType, rightType)
                VAR operand := IIF(leftType == "Y", comparison:Right, comparison:Left)
                VAR literal := SqlExpressionAnalysis.IndexLiteral(operand, TRUE)
                RETURN literal != NULL .AND. Decimal.TryParse(literal:Token:Text, System.Globalization.NumberStyles.Float, ;
                    System.Globalization.CultureInfo.InvariantCulture, OUT VAR _)
            ENDIF
            RETURN (SqlKeySemantics.IsNumeric(leftType) .AND. SqlKeySemantics.IsNumeric(rightType)) .OR. ;
                (leftType == rightType .AND. SqlKeySemantics.SupportsEquality(leftType)) .OR. ;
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
                result:Execution:IsPrepared .AND. (subquery:IsExists() .OR. (subquery:IsIn() .AND. ;
                CanSkipMembership(SafeOperandType(subquery:ValueExpression, aliases), result)))
        ELSEIF expression IS SqlInListExpressionContext VAR list
            VAR field := SqlFieldBinding.EarlyExitField(list:ValueExpression, aliases)
            IF !SqlKeySemantics.SupportsOrderedKey(field) .OR. (purpose == SqlPredicateUse.Prefix .AND. field:Flags:HasFlag(DBFFieldFlags.Nullable))
                RETURN FALSE
            ENDIF
            FOREACH VAR item IN list:Items
                IF !SqlKeySemantics.IsBoundLiteral(field, item) .AND. ;
                   (purpose == SqlPredicateUse.Prefix .OR. !SqlExpressionAnalysis.IsNullLiteralExpression(item))
                    RETURN FALSE
                ENDIF
            NEXT
            RETURN TRUE
        ELSEIF expression IS SqlBetweenExpressionContext VAR bounds
            VAR field := SqlFieldBinding.EarlyExitField(bounds:ValueExpression, aliases)
            RETURN SqlKeySemantics.SupportsOrderedKey(field) .AND. (purpose != SqlPredicateUse.Prefix .OR. !field:Flags:HasFlag(DBFFieldFlags.Nullable)) .AND. ;
                SqlKeySemantics.IsBoundLiteral(field, bounds:LowerExpression) .AND. SqlKeySemantics.IsBoundLiteral(field, bounds:UpperExpression)
        ELSEIF expression IS SqlLikeExpressionContext VAR pattern
            // The prefix scan stops at the first ordinal mismatch. A linguistic index can interleave AB, abc, ABC.
            RETURN pattern:EscapeExpression == NULL .AND. RuntimeState.CollationMode == CollationMode.Ordinal .AND. ;
                SafeOperandType(pattern:ValueExpression, aliases, purpose) == "C" .AND. ;
                SafeOperandType(pattern:PatternExpression, aliases, purpose) == "C"
        ELSEIF expression IS SqlNameExpressionContext .OR. expression IS SqlLiteralExpressionContext
            RETURN SafeOperandType(expression, aliases, purpose) == "L"
        ENDIF
        RETURN FALSE

    // A later indexed conjunct must not hide an incompatible IN comparison.
    PRIVATE STATIC METHOD CanSkipMembership(fieldType AS STRING, result AS SqlSubqueryResult) AS LOGIC
        IF fieldType == NULL .OR. result:Strategy:InEvaluator != NULL
            RETURN fieldType != NULL
        ENDIF
        IF result:Values == NULL
            RETURN FALSE
        ENDIF
        VAR numeric := SqlKeySemantics.IsNumeric(fieldType)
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

    // Stopping a scan early requires a stricter proof than selecting candidates.
    INTERNAL STATIC METHOD IsSafeEarlyExitPredicate(expression AS SqlExpressionContext, aliases AS SqlAliasScope) AS LOGIC
        RETURN CanSkipPredicate(expression, aliases, SqlPredicateUse.EarlyExit)

    PRIVATE STATIC METHOD SafeOperandType(expression AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        purpose := SqlPredicateUse.EarlyExit AS SqlPredicateUse, results := NULL AS SqlSubqueryResultStore) AS STRING
        expression := SqlExpressionContext.Unwrap(expression)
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
               SqlExpressionAnalysis.IndexLiteral(expression, TRUE)?:Token:Type == XTokenType.NUMERIC_CONST
            RETURN "N"
        ELSEIF purpose == SqlPredicateUse.Candidate .AND. expression IS SqlBinaryExpressionContext VAR addition .AND. ;
               addition:Op:Type == XTokenType.PLUS .AND. ;
               SqlFieldBinding.EarlyExitField(addition:Left, aliases)?:FieldType == DbFieldType.Integer .AND. ;
               SqlFieldBinding.EarlyExitField(addition:Right, aliases)?:FieldType == DbFieldType.Integer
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
               results != NULL .AND. results:TryGet(scalar, OUT VAR result) .AND. result:Execution:IsPrepared
            IF result:Strategy:ScalarEvaluator != NULL .AND. !result:Strategy:ScalarEvaluator:IsCardinalitySafe
                RETURN NULL
            ENDIF
            RETURN result:ResultFieldDefinition?:TypeCode
        ENDIF
        VAR field := SqlFieldBinding.EarlyExitField(expression, aliases)
        IF field == NULL .OR. (purpose == SqlPredicateUse.Prefix .AND. field:Flags:HasFlag(DBFFieldFlags.Nullable))
            RETURN NULL
        ENDIF
        RETURN field:FieldTypeStr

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
        IF SqlBranchExpressions.Any(query, query:WhereClause, { expr, allowAliases => ;
            !IsStableForReuse(expr, scope != SqlReuseScope.Correlated, ;
                scope == SqlReuseScope.Statement .AND. expr == query:WhereClause) .AND. ;
            !(scope == SqlReuseScope.Statement .AND. expr == query:WhereClause .AND. query:TableList:Count == 1 .AND. ;
              RuntimeState.SqlOptimizeExpressionIndexes .AND. CanProbeExpression(expr, SqlAliasScope{query:TableAliases})) }, skipProjection)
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

END CLASS
END NAMESPACE
