//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Threading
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
        VAR name := SqlIndexHelper.ExpressionKey(expr:ToResolvedString(aliases), NULL)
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
            VAR op := span:Op
            IF op != XTokenType.LT .AND. op != XTokenType.LTE
                lo := index:Boundary(1, span:Value, op == XTokenType.GT, lo, hi)
            ENDIF
            IF op != XTokenType.GT .AND. op != XTokenType.GTE
                hi := index:Boundary(1, IIF(IsNil(span:Upper), span:Value, span:Upper), op != XTokenType.LT, lo, hi)
            ENDIF
            FOR VAR i := lo TO hi - 1
                result:SetMatchState(index:SlotAt(i), RecordBitmap.RecordMatchState.Match)
            NEXT
        NEXT
        Interlocked.Add(REF SqlOptimizationDiagnostics.TemporaryIndexProbes, SELF:Bounds:Count)
        RETURN result
END CLASS

INTERNAL STRUCTURE SqlTemporarySpan
    INTERNAL Op AS XTokenType
    INTERNAL Value AS USUAL
    INTERNAL Upper AS USUAL
END STRUCTURE

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD CollectTemporaryRanges(expr AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        context AS SqlExpressionEvaluationContext, ranges AS SqlTemporaryRanges) AS LOGIC
        expr := SqlExpressionContext.Unwrap(expr)
        IF expr IS SqlLogicExpressionContext VAR pair
            IF pair:Op:Type == XTokenType.OR
                RETURN CollectTemporaryRanges(pair:Left, aliases, context, ranges) .AND. ;
                    CollectTemporaryRanges(pair:Right, aliases, context, ranges)
            ENDIF
            // Either complete conjunct supplies a superset. Discard a partial OR before trying the other.
            IF pair:Op:Type == XTokenType.AND
                VAR start := ranges:Bounds:Count
                IF CollectTemporaryRanges(pair:Left, aliases, context, ranges)
                    RETURN TRUE
                ENDIF
                ranges:Bounds:RemoveRange(start, ranges:Bounds:Count - start)
                IF start == 0
                    ranges:Expression := NULL
                ENDIF
                RETURN CollectTemporaryRanges(pair:Right, aliases, context, ranges)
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

    PRIVATE STATIC METHOD TemporaryFilter(scope AS SqlCorrelationScope, rdd AS IRdd, ;
        predicate AS SqlExpressionContext, aliases AS SqlAliasScope) AS RecordBitmap
        VAR clause := SqlExpressionContext.Unwrap(predicate)
        IF !(clause IS SqlLogicExpressionContext .OR. clause IS SqlInListExpressionContext) .OR. ;
           SetDeleted() .OR. !SqlSourceStability.HasStableFields(rdd) .OR. !SqlSourceStability.IsStableProbeSource(rdd) .OR. ;
           rdd:RecCount < 64 .OR. !CanSkipPredicate(clause, aliases)
            RETURN NULL
        ENDIF
        VAR context := SqlExpressionEvaluationContext{aliases, NULL, NULL, NULL}{DirectFieldScope := aliases}
        VAR ranges := SqlTemporaryRanges{}
        IF !CollectTemporaryRanges(clause, aliases, context, ranges) .OR. ranges:Bounds:Count < 16 .OR. ;
           !SqlExpressionExecutor.TryCompileValue(ranges:Expression, context, OUT VAR plan)
            RETURN NULL
        ENDIF
        VAR index := BuildTemporaryAccess(scope, rdd, <STRING>{ranges:Key}, <SqlExpressionPlan>{plan}, 2 * ranges:Bounds:Count, NULL)
        RETURN IIF(index != NULL, ranges:Probe(index), NULL)

    PRIVATE STATIC METHOD BuildTemporaryAccess(scope AS SqlCorrelationScope, rdd AS IRdd, keys AS STRING[], ;
        plans AS IList<SqlExpressionPlan>, probes AS INT, descending AS LOGIC[]) AS SqlTemporaryIndex
        LOCAL index := NULL AS SqlTemporaryIndex
        SqlWorkarea.RunIndexProbe(rdd, { =>
            index := scope:TemporaryIndexes:Acquire(rdd, NULL, (LONG)rdd:RecCount, keys, plans, ;
                { slot => SqlWorkarea.GoToChecked(rdd, (DWORD)slot) }, probes, descending)
            RETURN index != NULL
        })
        RETURN index

    // Restrict projection to the TOP prefix and its ties. The output plan retains
    // responsibility for final ordering, schema and destination handling.
    PRIVATE STATIC METHOD TryTemporaryOrder(state AS SqlSelectExecutionState, aliases AS SqlAliasScope) AS VOID
        VAR output := state:OutputPlan
        VAR query := state:SelectContext
        IF state:TableNames:Count != 1 .OR. aliases:Parent != NULL .OR. output:IsDistinct .OR. ;
           state:AggregateMode .OR. state:HasRowHaving .OR. output:TopPercent .OR. output:MaxRecords <= 0 .OR. ;
           state:ChildCorrelationScope:HasVolatileExpressions .OR. SetDeleted() .OR. state:AccessPlan:RequiresWhereEvaluation .OR. ;
           (query:WhereClause != NULL .AND. state:AccessPlan:ExactBitmap == NULL)
            RETURN
        ENDIF
        VAR rdd := SqlWorkarea.TryGetRdd(state:TableNames[0])
        IF !SqlSourceStability.HasStableFields(rdd) .OR. !SqlSourceStability.IsStableProbeSource(rdd) .OR. ;
           output:MaxRecords > (rdd:RecCount >> 3) .OR. !ResolveOrderedProjections(output:Projections, aliases)
            RETURN
        ENDIF
        VAR count := query:OrderByClause:Count
        IF count > output:Projections:Count
            RETURN
        ENDIF
        VAR plans := List<SqlExpressionPlan>{count}
        VAR keys := STRING[]{count}
        VAR descending := LOGIC[]{count}
        FOR VAR i := 1 TO count
            VAR item := query:OrderByClause[i - 1]
            VAR ordinal := output:OrderProjectionIndices[i]
            VAR expr := IIF(ordinal > 0, output:Projections[ordinal - 1]:Expression, item:Expression)
            IF SafeOperandType(expr, aliases, SqlPredicateUse.Candidate) == NULL
                RETURN
            ENDIF
            keys[i] := expr:ToResolvedString(aliases)
            descending[i] := item:Descending
            plans:Add(IIF(ordinal > 0, output:Projections[ordinal - 1]:Evaluator, output:OrderCodeBlocks[i - 1]))
        NEXT
        VAR index := BuildTemporaryAccess(state:ChildCorrelationScope, rdd, keys, plans, output:Projections:Count - count, descending)
        IF index == NULL
            RETURN
        ENDIF
        VAR bitmap := state:AccessPlan:ExactBitmap
        VAR limit := output:MaxRecords
        IF bitmap != NULL
            VAR found := 0
            limit := 0
            DO WHILE limit < index:Count .AND. found < output:MaxRecords
                limit++
                IF bitmap:GetMatchState(index:SlotAt(limit)) == RecordBitmap.RecordMatchState.Match
                    found++
                ENDIF
            ENDDO
        ENDIF
        limit := index:TopWithTies(limit)
        IF limit > index:MatchLimit
            RETURN
        ENDIF
        VAR rows := List<LONG>{}
        index:Collect(1, limit + 1, rows)
        IF bitmap != NULL
            rows:RemoveAll({ rec => bitmap:GetMatchState(rec) != RecordBitmap.RecordMatchState.Match })
        ENDIF
        VAR candidates := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
        candidates[state:TableNames[0]] := rows
        state:AccessPlan:RowSource := SqlSelectScanRows{state:TableNames, candidates, NULL}
        Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryIndexProbes)
        RETURN
END CLASS
END NAMESPACE
