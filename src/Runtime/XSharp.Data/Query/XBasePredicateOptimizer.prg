//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Sql
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Query

// The caller must own the predicate's source and keep the work area stable
// until it has rechecked the original block on all candidate records.
INTERNAL STATIC CLASS XBasePredicateOptimizer
    INTERNAL STATIC METHOD TryGetCandidates(rdd AS IRdd, predicate AS SqlExpressionContext, ;
        candidates OUT RecordBitmap) AS LOGIC
        candidates := NULL
        IF !RuntimeState.Optimize .OR. predicate == NULL .OR. rdd == NULL .OR. ;
           !Object.ReferenceEquals(RuntimeState.DataSession:CurrentWorkarea, rdd) .OR. ;
           DbTransactionManager.CurrentLevel != 0 .OR. !SqlSourceStability.HasStableFields(rdd) .OR. ;
           (rdd:Driver != "DBFCDX" .AND. rdd:Driver != "DBFVFP")
            RETURN FALSE
        ENDIF
        USING VAR reads := DbStatementReads.BeginCheckedReads()
        VAR records := (LONG)rdd:RecCount
        IF !SqlBitmapAccess.CanProbe(rdd, records)
            RETURN FALSE
        ENDIF
        VAR bound := Bind(predicate, rdd)
        IF bound == NULL
            RETURN FALSE
        ENDIF
        IF bound IS SqlLiteralExpressionContext VAR literal
            candidates := RecordBitmap{}{Length := records}
            IF literal:Token:Type == XTokenType.TRUE_CONST
                candidates:Fill()
            ENDIF
            RETURN TRUE
        ENDIF
        VAR aliases := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
        aliases["FIELD"] := rdd:Alias
        aliases[rdd:Alias] := rdd:Alias
        VAR remaining := SqlCdxProbe.SmallCandidateLimit
        candidates := Probe(bound, rdd, records, aliases, REF remaining)
        RETURN candidates != NULL

    // Only complete probes on nonnullable fields can be complemented safely.
    PRIVATE STATIC METHOD Probe(expression AS SqlExpressionContext, rdd AS IRdd, records AS LONG, ;
        aliases AS IDictionary<STRING, STRING>, remaining REF INT) AS RecordBitmap
        IF expression IS SqlPrefixExpressionContext VAR prefix
            VAR inner := Probe(prefix:Expr, rdd, records, aliases, REF remaining)
            inner?:Not()
            RETURN inner
        ENDIF
        VAR pair := expression ASTYPE SqlLogicExpressionContext
        IF pair == NULL .OR. pair:Op:Type != XTokenType.LOGIC_XOR
            // Preserve merged ranges, multi-tag intersections and deduplicated point sets.
            VAR leaves := List<SqlExpressionContext>{}
            QueryOptimizer.FlattenLogicalTerms(expression, XTokenType.AND, leaves)
            VAR terms := SqlSelectIndexTerms.SelectTerms(NULL, SqlIndexBinding{}, aliases, rdd, OUT VAR ranges, leaves)
            IF terms != NULL
                IF terms:Count != leaves:Count
                    RETURN NULL
                ENDIF
                FOREACH VAR slot IN terms
                    IF slot:Probe:Keys != NULL .AND. slot:Probe:Keys:Count > SqlCdxProbe.SmallCandidateLimit
                        RETURN NULL
                    ENDIF
                NEXT
                RETURN SqlBitmapAccess.ProbeCandidates(rdd, records, terms, ranges)
            ENDIF
        ENDIF
        // Bound independent probes too. Never split a failed or oversized physical probe.
        IF pair == NULL .OR. remaining <= 1
            RETURN NULL
        ENDIF
        remaining--
        VAR lhs := Probe(pair:Left, rdd, records, aliases, REF remaining)
        IF lhs == NULL
            RETURN NULL
        ENDIF
        VAR rhs := Probe(pair:Right, rdd, records, aliases, REF remaining)
        IF rhs == NULL
            RETURN NULL
        ENDIF
        SWITCH pair:Op:Type
        CASE XTokenType.AND
            lhs:And(rhs)
        CASE XTokenType.OR
            lhs:Or(rhs)
        CASE XTokenType.LOGIC_XOR
            lhs:Xor(rhs)
        END SWITCH
        RETURN lhs

    // Validate both sides before folding. A constant must never hide an unsafe binding.
    PRIVATE STATIC METHOD Bind(expression AS SqlExpressionContext, rdd AS IRdd) AS SqlExpressionContext
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLiteralExpressionContext VAR literal
            RETURN IIF(literal:Token:Type == XTokenType.TRUE_CONST .OR. literal:Token:Type == XTokenType.FALSE_CONST, literal, NULL)
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op:Type == XTokenType.NOT
            RETURN Negate(Bind(prefix:Expr, rdd))
        ENDIF
        IF expression IS SqlLogicExpressionContext VAR pair
            VAR op := pair:Op:Type
            VAR lhs := Bind(pair:Left, rdd)
            VAR rhs := Bind(pair:Right, rdd)
            IF lhs == NULL .OR. rhs == NULL .OR. ;
               (op != XTokenType.AND .AND. op != XTokenType.OR .AND. op != XTokenType.LOGIC_XOR)
                RETURN NULL
            ENDIF
            IF lhs IS SqlLiteralExpressionContext VAR leftValue
                RETURN Fold(op, leftValue, rhs)
            ENDIF
            IF rhs IS SqlLiteralExpressionContext VAR rightValue
                RETURN Fold(op, rightValue, lhs)
            ENDIF
            IF lhs != pair:Left .OR. rhs != pair:Right
                RETURN SqlLogicExpressionContext{}{Left := lhs, Op := pair:Op, Right := rhs}
            ENDIF
            RETURN pair
        ENDIF
        RETURN IIF(CanBindField(XBasePredicateParser.ComparisonField(expression), rdd), expression, NULL)

    PRIVATE STATIC METHOD Fold(op AS XTokenType, literal AS SqlLiteralExpressionContext, ;
        other AS SqlExpressionContext) AS SqlExpressionContext
        VAR value := literal:Token:Type == XTokenType.TRUE_CONST
        IF op == XTokenType.LOGIC_XOR
            RETURN IIF(value, Negate(other), other)
        ENDIF
        IF (op == XTokenType.AND .AND. !value) .OR. (op == XTokenType.OR .AND. value)
            RETURN literal
        ENDIF
        RETURN other

    PRIVATE STATIC METHOD Negate(expression AS SqlExpressionContext) AS SqlExpressionContext
        IF expression == NULL
            RETURN NULL
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN prefix:Expr
        ENDIF
        IF expression IS SqlLiteralExpressionContext VAR literal
            VAR kind := IIF(literal:Token:Type == XTokenType.TRUE_CONST, XTokenType.FALSE_CONST, XTokenType.TRUE_CONST)
            RETURN SqlLiteralExpressionContext{}{Token := XToken{NULL, kind, 0, 0, NULL, XChannel.Default}}
        ENDIF
        RETURN SqlPrefixExpressionContext{}{Op := XToken{NULL, XTokenType.NOT, 0, 0, NULL, XChannel.Default}, Expr := expression}

    // A bare identifier may refer to a captured local even when a field exists.
    PRIVATE STATIC METHOD CanBindField(name AS SqlNameExpressionContext, rdd AS IRdd) AS LOGIC
        IF name == NULL .OR. name:Tokens == NULL .OR. name:Tokens:Count != 3 .OR. name:Tokens[1]:Type != XTokenType.ALIAS .OR. ;
           (!String.Equals(name:Table, "FIELD", StringComparison.OrdinalIgnoreCase) .AND. ;
            !String.Equals(name:Table, rdd:Alias, StringComparison.OrdinalIgnoreCase)) .OR. ;
           String.Equals(name:Table, "MEMVAR", StringComparison.OrdinalIgnoreCase) .OR. ;
           String.Equals(name:Table, "_MEMVAR", StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF
        VAR pos := rdd:FieldIndex(name:Name)
        IF pos <= 0
            RETURN FALSE
        ENDIF
        VAR field := rdd:GetField(pos)
        // Classic DBFCDX stores integral values in Numeric columns. The
        // shared key binder also rejects signed-zero boundaries for these.
        RETURN !field:IsNullable .AND. ((field:FieldType == DbFieldType.Integer .AND. field:Length == 4) .OR. ;
            (field:FieldType == DbFieldType.Number .AND. field:Decimals == 0 .AND. field:Length <= 9 .AND. ;
             RuntimeState.FloatDelta == 0))
END CLASS

END NAMESPACE
