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

// The caller must supply trusted source with field-first semantics and keep
// the work area stable until it has rechecked the original block on candidates.
INTERNAL STATIC CLASS XBasePredicateOptimizer
    INTERNAL STATIC METHOD TryGetCandidates(rdd AS IRdd, predicate AS SqlExpressionContext, ;
        candidates OUT RecordBitmap) AS LOGIC
        candidates := Plan(rdd, predicate):Bitmap
        RETURN candidates != NULL

    INTERNAL STATIC METHOD Plan(rdd AS IRdd, predicate AS SqlExpressionContext, ;
        values := NULL AS IReadOnlyDictionary<STRING, OBJECT>) AS SqlPredicateResult
        IF !RuntimeState.Optimize .OR. predicate == NULL .OR. rdd == NULL .OR. ;
           !Object.ReferenceEquals(RuntimeState.DataSession:CurrentWorkarea, rdd) .OR. ;
           DbTransactionManager.CurrentLevel != 0 .OR. !SqlSourceStability.CanBindFields(rdd) .OR. ;
           (rdd:Driver != "DBFCDX" .AND. rdd:Driver != "DBFVFP")
            RETURN SqlPredicateResult{}
        ENDIF
        USING VAR reads := DbStatementReads.BeginCheckedReads()
        // An order switch or seek could otherwise flush the caller's pending edit.
        IF (LOGIC)rdd:RecInfo(DbRecordInfo.DBRI_UPDATED, 0, NULL) .OR. (rdd:BoF .AND. rdd:EoF)
            RETURN SqlPredicateResult{}
        ENDIF
        VAR records := (LONG)rdd:RecCount
        IF !SqlBitmapAccess.SupportsCdxProbes(rdd, records) .OR. !SqlIndexHelper.HasSimpleActiveOrder(rdd)
            RETURN SqlPredicateResult{}
        ENDIF
        VAR bound := XBasePredicateBinder.BindPredicate(predicate, rdd, values)
        IF bound == NULL
            RETURN SqlPredicateResult{}
        ENDIF
        IF bound IS SqlLiteralExpressionContext VAR literal
            VAR candidates := RecordBitmap{}{Length := records}
            IF literal:Token:Type == XTokenType.TRUE_CONST
                candidates:Fill()
            ENDIF
            RETURN SqlPredicateResult{candidates, TRUE}
        ENDIF
        VAR aliases := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
        aliases[rdd:Alias] := rdd:Alias
        VAR area := (Workarea)rdd
        VAR wasTop := area:Top
        VAR wasBottom := area:Bottom
        VAR deleted := SetDeleted()
        VAR saved := IIF(deleted, SqlRecordPosition{rdd}, SqlRecordPosition{})
        LOCAL result AS SqlPredicateResult
        LOCAL failure := NULL AS Exception
        TRY
            IF deleted
                SetDeleted(FALSE)
            ENDIF
            result := SqlBitmapAccess.PlanTerms(bound, SqlIndexBinding.Standalone, aliases, rdd, records)
        CATCH ex AS Exception
            failure := ex
            THROW
        FINALLY
            TRY
                IF deleted
                    SetDeleted(TRUE)
                    // A deleted first row can change the record at BOF.
                    SqlOrderScope{}:RestoreProbe(saved, failure)
                ENDIF
            FINALLY
                area:Top := wasTop
                area:Bottom := wasBottom
            END TRY
        END TRY
        IF !result:Exact .AND. result:Coverage:IndexTerms != NULL
            // Folding can remove leaves. Never attribute a probe to the wrong original slot.
            VAR leaves := List<SqlExpressionContext>{}
            QueryOptimizer.FlattenLogicalTerms(predicate, XTokenType.AND, leaves)
            VAR terms := result:Coverage:IndexTerms
            IF leaves:Count != terms:Count
                result:Coverage := SqlPredicateCoverage{}
            ELSE
                FOR VAR i := 0 TO terms:Count - 1
                    terms[i] := SqlSelectIndexSlot{leaves[i], terms[i]:Probe}
                NEXT
            ENDIF
        ENDIF
        RETURN result
END CLASS

END NAMESPACE
