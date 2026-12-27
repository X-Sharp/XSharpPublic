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

INTERNAL SEALED CLASS SqlTemporaryBound
    INTERNAL Key AS STRING
    INTERNAL Inner AS SqlExpressionPlan
    INTERNAL Outer AS SqlExpressionPlan
    INTERNAL Op AS XTokenType
    INTERNAL Column AS INT
    INTERNAL PROPERTY Equal AS LOGIC GET SELF:Op == XTokenType.EQ .OR. SELF:Op == XTokenType.EEQ
END CLASS

// Bounds belong to the consumer. Different probes can share the immutable index.
INTERNAL SEALED CLASS SqlTemporaryLookup IMPLEMENTS ISqlCandidateLookup, ISqlCandidateSource
    INTERNAL Materialized AS LOGIC
    INTERNAL Index AS SqlTemporaryIndex
    INTERNAL Bounds := List<SqlTemporaryBound>{} AS List<SqlTemporaryBound>
    PRIVATE _matches := List<LONG>{} AS List<LONG>

    PUBLIC METHOD ScanCount() AS INT
        RETURN SELF:Index:Count

    PUBLIC METHOD ScanAt(position AS INT) AS LONG
        IF SELF:Materialized
            RETURN position
        ENDIF
        VAR records := SELF:Index:Records
        RETURN IIF(records == NULL, position + 1, records[position])

    PUBLIC METHOD TryFindMatches(matches OUT IReadOnlyList<LONG>) AS LOGIC
        SqlOptimizationDiagnostics.RecordProbe()
        VAR lo := 1
        VAR hi := SELF:Index:Count + 1
        FOREACH VAR bound IN SELF:Bounds
            VAR val := bound:Outer:Value()
            IF SqlExpressionPlan.IsUnknown(val)
                hi := lo
                EXIT
            ENDIF
            SELF:Index:Narrow(bound:Column, bound:Op, val, val, REF lo, REF hi)
            IF hi == lo .OR. (bound:Equal .AND. val:IsString .AND. !RuntimeState.GetValue<LOGIC>(Set.SqlAnsi))
                // A shorter text probe can cover several distinct prefixes. A subsequent
                // key component is sorted only within each individual prefix.
                EXIT
            ENDIF
        NEXT
        IF hi - lo > SELF:Index:MatchLimit
            // The caller can scan the original input and recheck the full predicate.
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryBroadProbes)
            matches := NULL
            RETURN FALSE
        ENDIF
        SELF:Index:Collect(lo, hi, SELF:_matches)
        IF SELF:Materialized
            FOR VAR i := 0 TO SELF:_matches:Count - 1
                SELF:_matches[i] -= 1
            NEXT
        ENDIF
        matches := SELF:_matches
        RETURN TRUE

    INTERNAL METHOD Prepare(store AS SqlTemporaryIndexStore, source AS OBJECT, records AS IList<LONG>, ;
        count AS INT, position AS Action<INT>, probes AS LONG) AS LOGIC
        VAR keys := List<STRING>{}
        VAR plans := List<SqlExpressionPlan>{}
        // Equality components first, followed by both endpoints of one range.
        LOCAL rangeKey := NULL AS STRING
        FOREACH VAR bound IN SELF:Bounds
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
        SELF:Bounds:RemoveAll({ b => b:Column == 0 })
        SELF:Index := store:Acquire(source, records, count, keys:ToArray(), plans, position, probes)
        RETURN SELF:Index != NULL
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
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
        innerTables AS IList<STRING>, outerTables AS IList<STRING>, innerContext AS SqlExpressionEvaluationContext, ;
        outerContext AS SqlExpressionEvaluationContext, lookup AS SqlTemporaryLookup) AS LOGIC
        expr := SqlExpressionContext.Unwrap(expr)
        IF expr IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
            RETURN TemporaryTerms(pair:Left, aliases, innerTables, outerTables, innerContext, outerContext, lookup) .AND. ;
                TemporaryTerms(pair:Right, aliases, innerTables, outerTables, innerContext, outerContext, lookup)
        ENDIF
        IF !(expr IS SqlCompareExpressionContext VAR cmp)
            RETURN SqlExpressionSafety.CanSkipPredicate(expr, aliases)
        ENDIF
        VAR inner := SqlExpressionContext.Unwrap(cmp:Left)
        VAR outer := SqlExpressionContext.Unwrap(cmp:Right)
        VAR op := cmp:Op:Type
        VAR deps := TemporaryDependencies(inner, aliases)
        IF deps:Count == 0 .OR. !IsSourceTableName(innerTables, deps[0])
            VAR swap := inner
            inner := outer
            outer := swap
            op := QueryOptimizer.ReverseComparison(op)
            deps := TemporaryDependencies(inner, aliases)
        ENDIF
        VAR other := TemporaryDependencies(outer, aliases)
        IF deps:Count != 1 .OR. !IsSourceTableName(innerTables, deps[0]) .OR. ;
           other:Count != 1 .OR. !IsSourceTableName(outerTables, other[0]) .OR. ;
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
        IF !SqlExpressionExecutor.TryCompileValue(inner, innerContext, OUT VAR innerPlan) .OR. ;
           !SqlExpressionExecutor.TryCompileValue(outer, outerContext, OUT VAR outerPlan)
            RETURN FALSE
        ENDIF
        VAR bound := SqlTemporaryBound{}{Inner := innerPlan, Outer := outerPlan, Op := op, ;
            Key := inner:ToResolvedString(aliases)}
        IF bound:Equal
            lookup:Bounds:Insert(0, bound)
        ELSE
            lookup:Bounds:Add(bound)
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD TemporaryJoin(scope AS SqlCorrelationScope, query AS FoxSelectContext, ;
        clause AS SqlExpressionContext, outerTables AS IList<STRING>, innerTables AS IList<STRING>, ;
        probes AS LONG, records AS IList<LONG>, nulls AS Dictionary<STRING,LOGIC>, ;
        rows := NULL AS SqlTupleRows, position := NULL AS Action<INT>, aliases := NULL AS SqlAliasScope) AS SqlTemporaryLookup
        IF !SqlTemporaryIndexStore.Enabled .OR. clause == NULL .OR. probes < SqlTemporaryIndexPlan.MinimumProbes .OR. ;
           SetDeleted() .OR. !StableJoinSources(query) .OR. SqlQueryFacts.HasVolatileOutput(query, NULL) .OR. HasUnorderedTop(query)
            RETURN NULL
        ENDIF
        FOREACH VAR table IN query:TableList
            IF !SqlSourceStability.HasStableFields(SqlWorkarea.TryGetRdd(table))
                RETURN NULL
            ENDIF
        NEXT
        aliases ??= scope:AliasScope
        VAR context := SqlExpressionEvaluationContext{aliases, NULL, NULL, nulls}{DirectFieldScope := aliases}
        VAR lookup := SqlTemporaryLookup{}
        IF !TemporaryTerms(clause, aliases, innerTables, outerTables, context, context, lookup) .OR. lookup:Bounds:Count == 0
            RETURN NULL
        ENDIF
        VAR store := scope:TemporaryIndexes
        IF rows != NULL
            lookup:Materialized := TRUE
            RETURN IIF(lookup:Prepare(store, rows, NULL, rows:Count, position, probes), lookup, NULL)
        ENDIF
        VAR rdd := SqlWorkarea.TryGetRdd(innerTables[0])
        VAR count := records?:Count ?? (LONG)rdd:RecCount
        VAR built := SqlWorkarea.RunIndexProbe(rdd, { => lookup:Prepare(store, rdd, records, count, ;
            { slot => SqlWorkarea.GoToChecked(rdd, (DWORD)IIF(records != NULL, records[slot - 1], slot)) }, probes) })
        RETURN IIF(built, lookup, NULL)
END CLASS
END NAMESPACE
