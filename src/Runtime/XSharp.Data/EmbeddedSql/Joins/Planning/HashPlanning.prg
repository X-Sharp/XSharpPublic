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

INTERNAL PARTIAL STATIC CLASS SqlJoinLookupPlanner
    // Build a lookup for an incoming source against one or more sources on
    // the left side of the current join step. Any failure leaves execution on
    // the ordinary nested-loop path.
    INTERNAL STATIC METHOD TryCreateJoinHashLookup(input AS SqlJoinLookupInput, innerRecords AS IList<LONG>, ;
        buildLeft := FALSE AS LOGIC, getOuterRecords := NULL AS Func<IList<LONG>>, ;
        filterInner := NULL AS Func<ISqlKeySource, SqlEqualityKeyFieldPair, IList<LONG>>, ;
        keyPairs := NULL AS List<SqlEqualityKeyFieldPair>, countOnly := FALSE AS LOGIC) AS SqlHashLookup
        IF !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            RETURN NULL
        ENDIF

        VAR complete := FALSE
        keyPairs ??= CollectJoinEquiKeys(input, OUT complete)
        VAR original := keyPairs
        IF !SqlKeyBinding.PrepareHashKeys(REF keyPairs)
            RETURN NULL
        ENDIF

        VAR innerRdd := SqlWorkarea.TryGetRdd(input:InnerTable)
        IF innerRdd == NULL
            RETURN NULL
        ENDIF

        VAR outerEvalContext := input:OuterContext()
        VAR outerKeyPlans := List<SqlExpressionPlan>{keyPairs:Count}
        VAR innerFieldPositions := INT[]{keyPairs:Count}
        LOCAL pairIndex := 0 AS INT
        FOREACH VAR pair IN keyPairs
            LOCAL innerFieldPos := (INT)innerRdd:FieldIndex(pair:InnerField:Name) AS INT
            IF innerFieldPos <= 0
                RETURN NULL
            ENDIF
            IF !SqlExpressionExecutor.TryCompileValue(pair:OuterField, outerEvalContext, OUT VAR outerPlan)
                RETURN NULL
            ENDIF
            outerKeyPlans:Add(outerPlan)
            pairIndex++
            innerFieldPositions[pairIndex] := innerFieldPos
        NEXT

        VAR lookup := SqlHashLookup{outerKeyPlans, countOnly}
        LOCAL leftBuilt := FALSE AS LOGIC
        IF buildLeft
            VAR outerRdd := SqlWorkarea.TryGetRdd(input:OuterTables[0])
            leftBuilt := SqlWorkarea.RunIndexProbe(outerRdd, { => lookup:CollectLeftKeys(outerRdd, getOuterRecords) })
            IF !leftBuilt
                lookup:Dispose()
                lookup := SqlHashLookup{outerKeyPlans, countOnly}
            ENDIF
            IF filterInner != NULL
                innerRecords := filterInner(lookup, IIF(leftBuilt .AND. keyPairs:Count == 1, keyPairs[0], NULL))
            ENDIF
        ENDIF
        // A dropped equality or a residual can make a later duplicate win.
        lookup:FirstOnly := input:FirstOnly .AND. complete .AND. original == keyPairs
        TRY
            IF innerRecords != NULL
                FOREACH VAR recordNumber IN innerRecords
                    SqlWorkarea.GoToChecked(innerRdd, (DWORD)recordNumber)
                    lookup:AddRecord(innerRdd, recordNumber, innerFieldPositions, leftBuilt)
                NEXT
            ELSEIF filterInner != NULL
                // A physical DML scan can fill the restricted buckets in one pass.
                VAR respectDeleted := SetDeleted()
                VAR count := (LONG)innerRdd:RecCount
                FOR VAR rec := 1 TO count
                    IF SqlWorkarea.PositionVisibleRecord(innerRdd, rec, respectDeleted)
                        lookup:AddRecord(innerRdd, rec, innerFieldPositions, leftBuilt)
                    ENDIF
                NEXT
            ELSE
                SqlWorkarea.GoTopChecked(innerRdd)
                DO WHILE !innerRdd:EoF
                    lookup:AddRecord(innerRdd, (LONG)innerRdd:RecNo, innerFieldPositions, leftBuilt)
                    SqlWorkarea.SkipChecked(innerRdd, 1)
                ENDDO
            ENDIF
            IF leftBuilt
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.LeftBuildHashJoins)
            ELSEIF keyPairs:Count == 1
                lookup:SingleKey := keyPairs[0]
            ENDIF
            IF lookup:FirstOnly
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.FirstDmlHashes)
            ENDIF
            RETURN lookup
        CATCH AS SqlSpillException
            lookup:Discard()
            RETURN NULL
        CATCH failure AS Exception
            lookup:Dispose()
            IF SqlErrors.IsFatalOrStorageException(failure)
                THROW
            ENDIF
            RETURN NULL
        END TRY

    INTERNAL STATIC METHOD TryBindGroupedJoinKeys(predicate AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        leftTables AS IList<STRING>, rightTables AS IList<STRING>, runtimeState AS SqlOuterJoinRuntimeState, ;
        compiledRight OUT List<SqlExpressionPlan>, requireComplete := FALSE AS LOGIC) AS SqlHashLookup
        compiledRight := NULL
        VAR keyPairs := List<SqlEqualityKeyFieldPair>{}
        VAR scope := IIF(aliases IS SqlAliasScope VAR scoped, scoped, SqlAliasScope{aliases})
        VAR complete := SqlKeyBinding.Collect(predicate, scope, leftTables, rightTables, keyPairs)
        IF (requireComplete .AND. !complete) .OR. !SqlKeyBinding.PrepareHashKeys(REF keyPairs, requireComplete)
            RETURN NULL
        ENDIF

        VAR evalContext := SqlExpressionEvaluationContext{aliases, NULL, NULL, runtimeState?:NullExtendedTables}
        VAR compiledLeft := List<SqlExpressionPlan>{keyPairs:Count}
        compiledRight := List<SqlExpressionPlan>{keyPairs:Count}
        FOREACH VAR pair IN keyPairs
            IF !SqlExpressionExecutor.TryCompileValue(pair:OuterField, evalContext, OUT VAR lp) .OR. ;
               !SqlExpressionExecutor.TryCompileValue(pair:InnerField, evalContext, OUT VAR rp)
                RETURN NULL
            ENDIF
            compiledLeft:Add(lp)
            compiledRight:Add(rp)
        NEXT

        RETURN SqlHashLookup{compiledLeft}

    INTERNAL STATIC METHOD TryCreateGroupedJoinHashLookup(predicate AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        selectCtx AS FoxSelectContext, tableRdds AS IRdd[], leftTables AS IList<STRING>, rightTables AS IList<STRING>, rightLeaves AS IList<INT>, ;
        rightRows AS SqlTupleRows, runtimeState AS SqlOuterJoinRuntimeState) AS SqlHashLookup
        VAR lookup := TryBindGroupedJoinKeys(predicate, aliases, leftTables, rightTables, runtimeState, OUT VAR compiledRight)
        IF lookup == NULL
            RETURN NULL
        ENDIF
        FOR LOCAL rightIndex := 0 AS INT TO rightRows:Count - 1
            IF rightLeaves == NULL
                SqlRowPosition.Restore(selectCtx:TableList, tableRdds, rightRows[rightIndex], runtimeState)
            ELSE
                SqlRowPosition.RestoreLeaves(selectCtx:TableList, tableRdds, rightLeaves, rightRows[rightIndex], runtimeState)
            ENDIF
            IF !lookup:TryAddTuple(rightIndex, compiledRight, FALSE, OUT VAR _)
                RETURN NULL
            ENDIF
        NEXT
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
        RETURN lookup
END CLASS

END NAMESPACE
