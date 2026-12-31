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
        IF !SqlBitmapAccess.CanProbe(rdd, records) .OR. !CanBind(predicate, rdd)
            RETURN FALSE
        ENDIF

        // Reuse the syntax-only path used before SQL has a compiled WHERE.
        VAR aliases := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
        aliases["FIELD"] := rdd:Alias
        aliases[rdd:Alias] := rdd:Alias
        VAR leaves := List<SqlExpressionContext>{}
        QueryOptimizer.FlattenLogicalTerms(predicate, XTokenType.AND, leaves)
        VAR terms := SqlSelectIndexTerms.SelectTerms(NULL, SqlIndexBinding{}, aliases, rdd, OUT VAR ranges, leaves)
        IF terms == NULL .OR. terms:Count != leaves:Count
            RETURN FALSE
        ENDIF
        // SQL may prefer a table scan for a large set of points. Leave
        // that decision to the xBase caller when short probes cannot help.
        FOREACH VAR slot IN terms
            IF slot:Probe:Keys != NULL .AND. slot:Probe:Keys:Count > SqlCdxProbe.SmallCandidateLimit
                RETURN FALSE
            ENDIF
        NEXT
        candidates := SqlBitmapAccess.ProbeCandidates(rdd, records, terms, ranges)
        RETURN candidates != NULL

    // A bare identifier may refer to a captured local even when a field exists.
    // Validate every leaf before probing so no callback or failed binding is skipped.
    PRIVATE STATIC METHOD CanBind(expression AS SqlExpressionContext, rdd AS IRdd) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLogicExpressionContext VAR pair
            RETURN (pair:Op:Type == XTokenType.AND .OR. pair:Op:Type == XTokenType.OR) .AND. ;
                CanBind(pair:Left, rdd) .AND. CanBind(pair:Right, rdd)
        ENDIF
        VAR name := XBasePredicateParser.ComparisonField(expression)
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
