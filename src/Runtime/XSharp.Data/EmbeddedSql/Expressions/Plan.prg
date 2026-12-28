//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

/// Three-valued SQL logic outcome.
INTERNAL ENUM SqlTriState
    MEMBER Unknown := -1
    MEMBER False := 0
    MEMBER True := 1
END ENUM

INTERNAL ENUM SqlExpressionPlanKind
    MEMBER Value := 0
    MEMBER Bool := 1
    MEMBER NotOp := 2
    MEMBER AndOp := 3
    MEMBER OrOp := 4
    MEMBER Compare := 5
    MEMBER Exists := 6
    MEMBER InOp := 7
    MEMBER Quantified := 8
    MEMBER IsNull := 9
    MEMBER FunctionCall := 10
    MEMBER Arithmetic := 11
    MEMBER Prefix := 12
    MEMBER LikeOp := 13
    MEMBER BetweenOp := 14
    MEMBER CastOp := 15
    MEMBER ContainsOp := 16
    MEMBER GroupKey := 17
    MEMBER AggregateRef := 18
    MEMBER FieldRef := 19
    MEMBER NullLiteral := 20
END ENUM

// Per-execution scratch. Reusing the expression never shares buffers with parsed syntax.
INTERNAL STRUCTURE SqlExpressionCache
    INTERNAL ListValues AS USUAL[]
    INTERNAL LiteralValues AS SqlScalarRows
    INTERNAL Membership AS SqlMembershipBucket
    INTERNAL MembershipProbes AS INT
END STRUCTURE

INTERNAL PARTIAL CLASS SqlExpressionPlan
    PRIVATE _cache AS SqlExpressionCache
    INTERNAL Kind AS SqlExpressionPlanKind
    INTERNAL Op AS XTokenType
    INTERNAL OperatorToken AS XToken
    INTERNAL Left AS SqlExpressionPlan
    INTERNAL Right AS SqlExpressionPlan
    INTERNAL ValueBlock AS CODEBLOCK
    INTERNAL ValueEvaluator AS CODEBLOCK
    INTERNAL Subquery AS SqlSubqueryExpressionContext
    INTERNAL SubqueryResults AS SqlSubqueryResultStore
    INTERNAL Items AS List<SqlExpressionPlan>
    INTERNAL FunctionToken AS XToken
    INTERNAL NullType AS STRING
    INTERNAL NullSourceWidth AS INT
    INTERNAL NullMode AS SqlFunctionNullMode
    INTERNAL CastField AS SqlFieldDefinition
    INTERNAL CastInput AS SqlFieldDefinition
    INTERNAL Negated AS LOGIC
    INTERNAL UseExactMembership AS LOGIC
    INTERNAL Source AS SqlExpressionContext
    INTERNAL GroupScope AS SqlGroupEvaluationScope
    INTERNAL SlotIndex AS INT
    INTERNAL Column AS SqlBoundColumn
    INTERNAL IsLiteral AS LOGIC
    INTERNAL ConstantArithmetic AS LOGIC
    INTERNAL ReuseList AS LOGIC
    INTERNAL LiteralList AS LOGIC
    PRIVATE _literalValue AS USUAL
    INTERNAL STATIC METHOD ForLiteral(value AS USUAL) AS SqlExpressionPlan
        RETURN SqlExpressionPlan{}{Kind := SqlExpressionPlanKind.Value, IsLiteral := TRUE, _literalValue := value}

    INTERNAL STATIC METHOD ForField(rdd AS IRdd, position AS DWORD, tableName := NULL AS STRING, ;
        nulls := NULL AS Dictionary<STRING,LOGIC>) AS SqlExpressionPlan
        VAR source := SqlBoundSource{}{Rdd := rdd, Name := tableName, Nulls := nulls}
        RETURN SqlExpressionPlan{}{Kind := SqlExpressionPlanKind.FieldRef, ;
            Column := SqlBoundColumn{}{Source := source, Position := position}}

    INTERNAL UseSqlComparison := TRUE AS LOGIC
END CLASS

END NAMESPACE
