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

// Keep the work area stable until the original block has rechecked the candidates.
INTERNAL STATIC CLASS XBasePredicateOptimizer
    INTERNAL STATIC METHOD TryGetCandidates(rdd AS IRdd, predicate AS SqlExpressionContext, ;
        candidates OUT RecordBitmap) AS LOGIC
        candidates := Plan(rdd, predicate):Bitmap
        RETURN candidates != NULL

    PRIVATE STATIC METHOD BlockExpression(block AS ICodeblock) AS SqlExpressionContext
        IF !(block IS XSharp.Codeblock)
            RETURN NULL
        ENDIF
        VAR kind := block:GetType()
        // MCompile returns the usual-based block directly. Workarea.Compile wraps
        // the object-based macro. Other wrappers can supply unrelated source text.
        IF block IS XSharp._Codeblock VAR macro
            IF kind:FullName != "XSharp.MacroCompiler.UsualMacro.MacroCodeblock" .AND. ;
               !(kind == TYPEOF(XSharp._Codeblock) .AND. ;
                 macro:InnerBlock?:GetType():FullName == "XSharp.MacroCompiler.ObjectMacro.MacroCodeblock")
                RETURN NULL
            ENDIF
        ELSEIF !kind:IsSealed .OR. !kind:IsDefined(TYPEOF(System.Runtime.CompilerServices.CompilerGeneratedAttribute), FALSE)
            RETURN NULL
        ENDIF
        ExpressionParser.TryParseBlock(block:ToString(), OUT VAR expression)
        RETURN expression

    // Called by Workarea.DbEval through its optional, runtime-local provider.
    INTERNAL STATIC METHOD PlanDbEval(area AS Workarea, block AS ICodeblock, jump AS LOGIC) AS DbEvalPlan
        IF area:EvalProbe .OR. area:RecCount < SqlBitmapAccess.MinCdxProbeRows .OR. ;
           !SqlSourceStability.HasStableFields(area) .OR. SqlSourceStability.IsMemoryVariableAlias(area)
            RETURN NULL
        ENDIF
        VAR filter := area:EvalFilterBlock
        VAR condition := BlockExpression(filter)
        VAR expression := BlockExpression(block)
        IF (area:HasActiveFilter .AND. condition == NULL) .OR. (condition == NULL .AND. expression == NULL)
            RETURN NULL
        ENDIF
        VAR plan := DbEvalPlan{}
        VAR stable := area:DbEvalGuard(plan)
        IF stable == NULL
            RETURN NULL
        ENDIF
        VAR bindings := XBasePredicateBindings{}{Block := block}
        VAR relations := area:HasRelations
        LOCAL bitmap := NULL AS RecordBitmap
        // Internal seeks must not run the filter or synchronize children.
        VAR suspended := area:SuspendFilter(OUT VAR savedFilter)
        area:EvalProbe := TRUE
        TRY
            IF suspended
                VAR fields := XBasePredicateBindings{}{Filter := TRUE}
                IF XBasePredicateBinder.BindPredicate(condition, area, fields) == NULL
                    RETURN NULL
                ENDIF
                bitmap := PlanCore(area, condition, fields):Bitmap
                bindings:TrustedOrder := fields:TrustedOrder
            ENDIF
            IF expression != NULL
                VAR candidates := PlanCore(area, expression, bindings):Bitmap
                IF bitmap == NULL
                    bitmap := candidates
                ELSEIF candidates != NULL
                    bitmap:And(candidates)
                ENDIF
            ENDIF
        FINALLY
            area:EvalProbe := FALSE
            IF suspended
                area:RestoreFilter(savedFilter)
            ENDIF
        END TRY
        IF bitmap == NULL .OR. bitmap:CountMatches() > (bitmap:Length >> 1)
            RETURN NULL
        ENDIF

        VAR aliasName := area:Alias
        VAR fieldVersion := area:FieldAliasVersion
        VAR dialect := RuntimeState.Dialect
        VAR deleted := RuntimeState.Deleted
        VAR exact := RuntimeState.Exact
        VAR mode := RuntimeState.CollationMode
        VAR collation := RuntimeState.GetValue<STRING>(Set.CollateFox)
        VAR delta := RuntimeState.FloatDelta
        VAR expressions := RuntimeState.SqlOptimizeExpressionIndexes
        VAR trust := RuntimeState.SqlTrustExpressionIndexes
        VAR vo4 := RuntimeState.CompilerOptionVO4
        VAR vo7 := RuntimeState.CompilerOptionVO7
        VAR vo11 := RuntimeState.CompilerOptionVO11
        VAR vo12 := RuntimeState.CompilerOptionVO12
        VAR vo13 := RuntimeState.CompilerOptionVO13
        VAR vo14 := RuntimeState.CompilerOptionVO14
        VAR ordered := SqlWorkarea.GetOrderIntDirect(area, DBOI_NUMBER) != 0
        plan:Changed := { rec =>
            bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
            IF ordered
                plan:Advance := NULL
            ENDIF
        }
        plan:Valid := { rec => Object.ReferenceEquals(RuntimeState.DataSession:CurrentWorkarea, area) .AND. ;
            stable() .AND. bindings:Stable() .AND. area:RecNo == rec .AND. area:Alias == aliasName .AND. area:FieldAliasVersion == fieldVersion .AND. ;
            Object.ReferenceEquals(area:EvalFilterBlock, filter) .AND. area:HasRelations == relations .AND. ;
            DbTransactionManager.CurrentLevel == 0 .AND. ;
            RuntimeState.Optimize .AND. RuntimeState.Deleted == deleted .AND. RuntimeState.Dialect == dialect .AND. ;
            RuntimeState.XBaseOptimizeImplicitFields == bindings:ImplicitFields .AND. ;
            RuntimeState.SqlOptimizeExpressionIndexes == expressions .AND. RuntimeState.SqlTrustExpressionIndexes == trust .AND. ;
            RuntimeState.CompilerOptionVO4 == vo4 .AND. RuntimeState.CompilerOptionVO7 == vo7 .AND. ;
            RuntimeState.CompilerOptionVO11 == vo11 .AND. RuntimeState.CompilerOptionVO12 == vo12 .AND. ;
            RuntimeState.CompilerOptionVO13 == vo13 .AND. RuntimeState.CompilerOptionVO14 == vo14 .AND. ;
            RuntimeState.Exact == exact .AND. RuntimeState.FloatDelta == delta .AND. RuntimeState.CollationMode == mode .AND. ;
            RuntimeState.GetValue<STRING>(Set.CollateFox) == collation }
        plan:Contains := { rec => bitmap:GetMatchState(rec) == RecordBitmap.RecordMatchState.Match }
        IF jump .AND. !relations .AND. !bindings:TrustedOrder
            LOCAL following := { rec => bitmap:NextMatch(rec + 1) } AS Func<INT, INT>
            IF !ordered
                plan:Advance := following
            ELSEIF bitmap:CountMatches() <= (bitmap:Length >> 4)
                VAR saved := SqlRecordPosition{area}
                VAR top := area:Top
                VAR bottom := area:Bottom
                LOCAL failure := NULL AS Exception
                TRY
                    plan:Advance := area:DbEvalOrder(following)
                CATCH ex AS Exception
                    failure := ex
                    THROW
                FINALLY
                    TRY
                        SqlOrderScope{}:RestoreProbe(saved, failure)
                    FINALLY
                        area:Top := top
                        area:Bottom := bottom
                    END TRY
                END TRY
            ENDIF
        ENDIF
        RETURN plan

    INTERNAL STATIC METHOD Plan(rdd AS IRdd, predicate AS SqlExpressionContext, ;
        values := NULL AS IReadOnlyDictionary<STRING, OBJECT>) AS SqlPredicateResult
        RETURN PlanCore(rdd, predicate, XBasePredicateBindings{}{Values := values})

    PRIVATE STATIC METHOD PlanCore(rdd AS IRdd, predicate AS SqlExpressionContext, ;
        bindings AS XBasePredicateBindings) AS SqlPredicateResult
        IF !RuntimeState.Optimize .OR. predicate == NULL .OR. rdd == NULL .OR. ;
           (rdd IS IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1) .OR. ;
           !Object.ReferenceEquals(RuntimeState.DataSession:CurrentWorkarea, rdd) .OR. ;
           DbTransactionManager.CurrentLevel != 0 .OR. (bindings:Block == NULL .AND. !bindings:Filter .AND. !SqlSourceStability.CanBindFields(rdd)) .OR. ;
           (rdd:Driver != "DBFCDX" .AND. rdd:Driver != "DBFVFP")
            RETURN SqlPredicateResult{}
        ENDIF
        USING VAR reads := DbStatementReads.BeginCheckedReads()
        // An order switch or seek could otherwise flush the caller's pending edit.
        IF (LOGIC)rdd:RecInfo(DbRecordInfo.DBRI_UPDATED, 0, NULL) .OR. (rdd:BoF .AND. rdd:EoF)
            RETURN SqlPredicateResult{}
        ENDIF
        VAR records := (LONG)rdd:RecCount
        IF !SqlBitmapAccess.SupportsCdxProbes(rdd, records) .OR. !SqlIndexHelper.HasEligibleActiveOrder(rdd, OUT bindings:TrustedOrder)
            RETURN SqlPredicateResult{}
        ENDIF
        VAR bound := XBasePredicateBinder.BindPredicate(predicate, rdd, bindings)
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
