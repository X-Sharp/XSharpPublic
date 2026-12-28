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

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED CLASS SqlTemporaryBound
    INTERNAL Key AS STRING
    INTERNAL Inner AS SqlExpressionPlan
    INTERNAL Outer AS SqlExpressionPlan
    INTERNAL Op AS XTokenType
    INTERNAL Column AS INT
    INTERNAL PROPERTY Equal AS LOGIC GET SELF:Op == XTokenType.EQ .OR. SELF:Op == XTokenType.EEQ
END CLASS

INTERNAL STATIC CLASS SqlTemporaryBinding
    PRIVATE STATIC METHOD TemporaryOperand(expr AS SqlExpressionContext, aliases AS SqlAliasScope) AS STRING
        IF RuntimeState.SqlOptimizeExpressionIndexes .AND. expr IS SqlSimpleExpressionContext
            RETURN "X"
        ENDIF
        RETURN SqlExpressionSafety.SafeOperandType(expr, aliases, SqlPredicateUse.Candidate)

    // An opaque macro has no expression children. Require its field references to
    // identify one physical source before evaluating it away from the join loop.
    PRIVATE STATIC METHOD TemporaryDependencies(expr AS SqlExpressionContext, aliases AS SqlAliasScope) AS IList<STRING>
        VAR deps := SqlAliasScope.GetEffectiveTableDependencies(expr, aliases)
        IF RuntimeState.SqlOptimizeExpressionIndexes .AND. expr IS SqlSimpleExpressionContext VAR macro
            VAR tokens := macro:Tokens
            FOR VAR i := 0 TO tokens:Count - 1
                LOCAL table AS STRING
                IF i + 2 < tokens:Count .AND. (tokens[i + 1]:Type == XTokenType.DOT .OR. tokens[i + 1]:Type == XTokenType.ALIAS)
                    IF !aliases:TryResolveQualifiedTable(tokens[i]:Text, OUT table, OUT VAR _) .OR. ;
                       !String.Equals(table, tokens[i]:Text, StringComparison.OrdinalIgnoreCase)
                        RETURN List<STRING>{}
                    ENDIF
                    i += 2
                ELSEIF tokens[i]:Type != XTokenType.ID .OR. (i + 1 < tokens:Count .AND. tokens[i + 1]:Type == XTokenType.LPAREN)
                    LOOP
                ELSEIF !aliases:TryResolveUnqualifiedTable(tokens[i]:Text, OUT table, OUT VAR _, FALSE)
                    RETURN List<STRING>{}
                ENDIF
                IF !deps:Contains(table)
                    deps:Add(table)
                ENDIF
            NEXT
        ENDIF
        RETURN deps

    PRIVATE STATIC METHOD TemporaryTerms(expr AS SqlExpressionContext, aliases AS SqlAliasScope, ;
        innerTables AS IList<STRING>, outerTables AS IList<STRING>, ;
        context AS SqlExpressionEvaluationContext, bounds AS List<SqlTemporaryBound>) AS LOGIC
        expr := SqlExpressionContext.Unwrap(expr)
        IF expr IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
            RETURN TemporaryTerms(pair:Left, aliases, innerTables, outerTables, context, bounds) .AND. ;
                TemporaryTerms(pair:Right, aliases, innerTables, outerTables, context, bounds)
        ENDIF
        IF !(expr IS SqlCompareExpressionContext VAR cmp)
            RETURN SqlExpressionSafety.CanSkipPredicate(expr, aliases)
        ENDIF
        VAR inner := SqlExpressionContext.Unwrap(cmp:Left)
        VAR outer := SqlExpressionContext.Unwrap(cmp:Right)
        VAR op := cmp:Op:Type
        VAR deps := TemporaryDependencies(inner, aliases)
        IF deps:Count == 0 .OR. !SqlSourceBinding.ContainsName(innerTables, deps[0])
            VAR swap := inner
            inner := outer
            outer := swap
            op := QueryOptimizer.ReverseComparison(op)
            deps := TemporaryDependencies(inner, aliases)
        ENDIF
        VAR other := TemporaryDependencies(outer, aliases)
        IF deps:Count != 1 .OR. !SqlSourceBinding.ContainsName(innerTables, deps[0]) .OR. ;
           other:Count != 1 .OR. !SqlSourceBinding.ContainsName(outerTables, other[0]) .OR. ;
           (op != XTokenType.EQ .AND. op != XTokenType.EEQ .AND. op != XTokenType.GT .AND. ;
            op != XTokenType.GTE .AND. op != XTokenType.LT .AND. op != XTokenType.LTE)
            RETURN SqlExpressionSafety.CanSkipPredicate(expr, aliases)
        ENDIF
        VAR a := TemporaryOperand(inner, aliases)
        VAR b := TemporaryOperand(outer, aliases)
        IF ((a == "L" .OR. b == "L") .AND. op != XTokenType.EQ .AND. op != XTokenType.EEQ) .OR. ;
           a == NULL .OR. b == NULL .OR. (a != "X" .AND. b != "X" .AND. ;
           !((a == "C" .OR. a == "V") .AND. (b == "C" .OR. b == "V")) .AND. !SqlExpressionSafety.CanSkipPredicate(expr, aliases))
            RETURN FALSE
        ENDIF
        IF !SqlExpressionExecutor.TryCompileValue(inner, context, OUT VAR innerPlan) .OR. ;
           !SqlExpressionExecutor.TryCompileValue(outer, context, OUT VAR outerPlan)
            RETURN FALSE
        ENDIF
        VAR bound := SqlTemporaryBound{}{Inner := innerPlan, Outer := outerPlan, Op := op, ;
            Key := inner:ToResolvedString(aliases)}
        IF bound:Equal
            bounds:Insert(0, bound)
        ELSE
            bounds:Add(bound)
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD PrepareKeys(bounds AS List<SqlTemporaryBound>, plans OUT List<SqlExpressionPlan>) AS STRING[]
        VAR keys := List<STRING>{}
        plans := List<SqlExpressionPlan>{}
        // Equality components first, followed by both endpoints of one range.
        LOCAL rangeKey := NULL AS STRING
        FOREACH VAR bound IN bounds
            IF !bound:Equal
                rangeKey ??= bound:Key
                IF !String.Equals(rangeKey, bound:Key, StringComparison.Ordinal)
                    LOOP
                ENDIF
            ENDIF
            VAR column := keys:IndexOf(bound:Key)
            IF column < 0
                column := keys:Count
                keys:Add(bound:Key)
                plans:Add(bound:Inner)
            ENDIF
            bound:Column := column + 1
        NEXT
        bounds:RemoveAll({ b => b:Column == 0 })
        RETURN keys:ToArray()

    PRIVATE STATIC METHOD Bind(scope AS SqlCorrelationScope, query AS FoxSelectContext, clause AS SqlExpressionContext, ;
        outerTables AS IList<STRING>, innerTables AS IList<STRING>, probes AS LONG, ;
        nulls AS Dictionary<STRING,LOGIC>, aliases AS SqlAliasScope) AS List<SqlTemporaryBound>
        IF !SqlTemporaryIndexStore.Enabled .OR. clause == NULL .OR. probes < SqlTemporaryIndexPlan.MinimumProbes .OR. ;
           SetDeleted() .OR. !SqlSourceStability.AreStableProbeSources(query:TableList) .OR. SqlQueryFacts.HasVolatileOutput(query, NULL) .OR. SqlQueryFacts.HasUnorderedTop(query)
            RETURN NULL
        ENDIF
        FOREACH VAR table IN query:TableList
            IF !SqlSourceStability.HasStableFields(SqlWorkarea.TryGetRdd(table))
                RETURN NULL
            ENDIF
        NEXT
        aliases ??= scope:AliasScope
        VAR context := SqlExpressionEvaluationContext{aliases, NULL, NULL, nulls}{DirectFieldScope := aliases}
        VAR bounds := List<SqlTemporaryBound>{}
        IF !TemporaryTerms(clause, aliases, innerTables, outerTables, context, bounds) .OR. bounds:Count == 0
            RETURN NULL
        ENDIF
        RETURN bounds

    INTERNAL STATIC METHOD Records(scope AS SqlCorrelationScope, query AS FoxSelectContext, ;
        clause AS SqlExpressionContext, outerTables AS IList<STRING>, innerTables AS IList<STRING>, ;
        probes AS LONG, records AS IList<LONG>, nulls AS Dictionary<STRING,LOGIC>, ;
        aliases := NULL AS SqlAliasScope) AS SqlTemporaryLookup
        VAR bounds := Bind(scope, query, clause, outerTables, innerTables, probes, nulls, aliases)
        IF bounds == NULL
            RETURN NULL
        ENDIF
        VAR keys := PrepareKeys(bounds, OUT VAR plans)
        VAR index := scope:TemporaryIndexes:AcquireRecords(SqlWorkarea.TryGetRdd(innerTables[0]), records, keys, plans, probes)
        RETURN IIF(index != NULL, SqlTemporaryLookup{index, bounds}, NULL)

    INTERNAL STATIC METHOD Tuples(scope AS SqlCorrelationScope, query AS FoxSelectContext, ;
        clause AS SqlExpressionContext, outerTables AS IList<STRING>, innerTables AS IList<STRING>, ;
        probes AS LONG, rows AS SqlTupleRows, nulls AS Dictionary<STRING,LOGIC>, position AS Action<INT>) AS SqlTemporaryLookup
        VAR bounds := Bind(scope, query, clause, outerTables, innerTables, probes, nulls, NULL)
        IF bounds == NULL
            RETURN NULL
        ENDIF
        VAR keys := PrepareKeys(bounds, OUT VAR plans)
        VAR index := scope:TemporaryIndexes:AcquireTuples(rows, keys, plans, position, probes)
        RETURN IIF(index != NULL, SqlTemporaryLookup{index, bounds}, NULL)
END CLASS

END NAMESPACE
