//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

// A union of probes against one ordered key. Each original predicate is rechecked.
INTERNAL SEALED CLASS SqlTemporaryRanges
    INTERNAL Expression AS SqlExpressionContext
    INTERNAL Key AS STRING
    INTERNAL Bounds := List<SqlTemporarySpan>{} AS List<SqlTemporarySpan>

    INTERNAL METHOD Add(expr AS SqlExpressionContext, aliases AS SqlAliasScope, op AS XTokenType, ;
        val AS USUAL, upper := NIL AS USUAL) AS LOGIC
        VAR name := SqlIndexExpression.ExpressionKey(expr:ToResolvedString(aliases), NULL)
        IF SELF:Expression == NULL
            SELF:Expression := expr
            SELF:Key := name
        ELSEIF !String.Equals(SELF:Key, name, StringComparison.Ordinal)
            RETURN FALSE
        ENDIF
        SELF:Bounds:Add(SqlTemporarySpan{}{Op := op, Value := val, Upper := upper})
        RETURN TRUE

    INTERNAL METHOD Probe(index AS SqlTemporaryIndex) AS RecordBitmap
        VAR result := RecordBitmap{}{Length := index:Count}
        FOREACH VAR span IN SELF:Bounds
            VAR lo := 1
            VAR hi := index:Count + 1
            index:Narrow(1, span:Op, span:Value, IIF(IsNil(span:Upper), span:Value, span:Upper), REF lo, REF hi)
            FOR VAR i := lo TO hi - 1
                result:SetMatchState(index:SlotAt(i), RecordBitmap.RecordMatchState.Match)
            NEXT
        NEXT
        SqlOptimizationDiagnostics.RecordProbe(SELF:Bounds:Count)
        RETURN result
END CLASS

INTERNAL STRUCTURE SqlTemporarySpan
    INTERNAL Op AS XTokenType
    INTERNAL Value AS USUAL
    INTERNAL Upper AS USUAL
END STRUCTURE

INTERNAL STATIC CLASS SqlTemporaryFilter
    PRIVATE STATIC METHOD CollectRanges(expr AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        context AS SqlExpressionEvaluationContext, ranges AS SqlTemporaryRanges) AS LOGIC
        expr := SqlExpressionContext.Unwrap(expr)
        IF expr IS SqlLogicExpressionContext VAR pair
            IF pair:Op:Type == XTokenType.OR
                RETURN CollectRanges(pair:Left, aliases, context, ranges) .AND. ;
                    CollectRanges(pair:Right, aliases, context, ranges)
            ENDIF
            // Either complete conjunct supplies a superset. Discard a partial OR before trying the other.
            IF pair:Op:Type == XTokenType.AND
                VAR start := ranges:Bounds:Count
                IF CollectRanges(pair:Left, aliases, context, ranges)
                    RETURN TRUE
                ENDIF
                ranges:Bounds:RemoveRange(start, ranges:Bounds:Count - start)
                IF start == 0
                    ranges:Expression := NULL
                ENDIF
                RETURN CollectRanges(pair:Right, aliases, context, ranges)
            ENDIF
        ELSEIF expr IS SqlCompareExpressionContext VAR cmp .AND. ;
               QueryOptimizer.TryExtractSimpleComparison(cmp, aliases, OUT VAR info) .AND. ;
               SqlExpressionAnalysis.IsIndexLiteral(info:InvariantExpression)
            VAR op := info:NormalizedOperator
            IF op == XTokenType.EQ .OR. op == XTokenType.EEQ .OR. op == XTokenType.LT .OR. ;
               op == XTokenType.GT .OR. op == XTokenType.LTE .OR. op == XTokenType.GTE
                RETURN ranges:Add(info:FieldExpression, aliases, op, ;
                    SqlExpressionExecutor.CompileValue(info:InvariantExpression, context):Value())
            ENDIF
        ELSEIF expr IS SqlBetweenExpressionContext VAR span .AND. !span:IsNegated
            RETURN ranges:Add(span:ValueExpression, aliases, XTokenType.EQ, ;
                SqlExpressionExecutor.CompileValue(span:LowerExpression, context):Value(), ;
                SqlExpressionExecutor.CompileValue(span:UpperExpression, context):Value())
        ELSEIF expr IS SqlInListExpressionContext VAR points .AND. !points:IsNegated
            FOREACH VAR item IN points:Items
                IF !SqlExpressionAnalysis.IsNullLiteralExpression(item) .AND. ;
                   !ranges:Add(points:ValueExpression, aliases, XTokenType.EQ, SqlExpressionExecutor.CompileValue(item, context):Value())
                    RETURN FALSE
                ENDIF
            NEXT
            RETURN TRUE
        ELSEIF expr IS SqlLikeExpressionContext VAR pattern .AND. !pattern:IsNegated .AND. ;
               pattern:PatternExpression IS SqlLiteralExpressionContext .AND. !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) .AND. ;
               SqlKeySemantics.IsMachineCollation()
            VAR value := SqlExpressionExecutor.CompileValue(pattern:PatternExpression, context):Value()
            IF value:IsString .AND. QueryOptimizer.TryExtractLikePrefix((STRING)value, OUT VAR prefix)
                RETURN ranges:Add(pattern:ValueExpression, aliases, XTokenType.EQ, prefix)
            ENDIF
        ENDIF
        RETURN FALSE

    INTERNAL STATIC METHOD Prepare(scope AS SqlCorrelationScope, rdd AS IRdd, ;
        predicate AS SqlExpressionContext, aliases AS SqlAliasScope) AS RecordBitmap
        VAR clause := SqlExpressionContext.Unwrap(predicate)
        IF !(clause IS SqlLogicExpressionContext .OR. clause IS SqlInListExpressionContext) .OR. ;
           SetDeleted() .OR. !SqlSourceStability.CanIndexFields(rdd) .OR. ;
           rdd:RecCount < 64 .OR. !SqlExpressionSafety.CanSkipPredicate(clause, aliases)
            RETURN NULL
        ENDIF
        VAR context := SqlExpressionEvaluationContext{aliases, NULL, NULL, NULL}{DirectFieldScope := aliases}
        VAR ranges := SqlTemporaryRanges{}
        IF !CollectRanges(clause, aliases, context, ranges) .OR. ranges:Bounds:Count < 16 .OR. ;
           !SqlExpressionExecutor.TryCompileValue(ranges:Expression, context, OUT VAR plan)
            RETURN NULL
        ENDIF
        VAR index := scope:TemporaryIndexes:AcquireRecords(rdd, NULL, <STRING>{ranges:Key}, ;
            <SqlExpressionPlan>{plan}, 2 * ranges:Bounds:Count)
        RETURN IIF(index != NULL, ranges:Probe(index), NULL)
END CLASS
END NAMESPACE
