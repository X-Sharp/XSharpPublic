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
        VAR bound := XBasePredicateBinder.Bind(predicate, rdd)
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
            VAR terms := SqlSelectIndexTerms.SelectTerms(NULL, SqlIndexBinding.IntegerLiterals, aliases, ;
                rdd, OUT VAR ranges, leaves)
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
END CLASS

END NAMESPACE
