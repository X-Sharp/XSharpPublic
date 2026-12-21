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
            // A join probe must not bypass a failing floating-point conversion to Decimal.
            IF aliases:TableAliases:Count > 1 .AND. IsCurrencyFloatPair(leftType, rightType) .AND. ;
               UnwrapParens(comparison:Left) IS SqlNameExpressionContext .AND. UnwrapParens(comparison:Right) IS SqlNameExpressionContext
                RETURN FALSE
            ENDIF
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

END CLASS
END NAMESPACE
