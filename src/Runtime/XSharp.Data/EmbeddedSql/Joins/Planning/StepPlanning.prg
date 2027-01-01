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

INTERNAL PARTIAL STATIC CLASS SqlJoinPlanner
    INTERNAL STATIC METHOD PrepareStreamingIndex(step AS SqlSelectStreamingJoinRows, query AS FoxSelectContext, ;
        onClause AS SqlExpressionContext, whereKeys AS SqlExpressionContext, leftTables AS IList<STRING>, firstRecords AS List<LONG>, ;
        rightTable AS STRING, rightRdd AS IRdd, bitmap AS RecordBitmap, state AS SqlOuterJoinRuntimeState) AS VOID
        VAR count := IIF(bitmap != NULL, bitmap:CountMatches(), (LONG)rightRdd:RecCount)
        IF count == 0
            step:RightRecords := List<LONG>{}
            RETURN
        ENDIF

        VAR prefix := step:BufferLeft(count, firstRecords, OUT VAR estimate)
        LOCAL getRecords := { => IIF(bitmap == NULL, NULL, SqlCandidateRecords.Collect(rightTable, bitmap)) } AS Func<IList<LONG>>
        VAR input := SqlJoinLookupInput{onClause, whereKeys, query:TableAliases, leftTables, rightTable, NULL, state:DirectFieldScope}
        VAR keys := SqlJoinLookupPlanner.CollectJoinEquiKeys(input, OUT VAR _)
        VAR lookup := TrySelectJoinLookup(input, estimate, count, NULL, bitmap, getRecords, keys, query, NULL, FALSE, prefix)
        RegisterJoinLookup(lookup, query, TRUE)
        step:Lookup := lookup
        IF lookup == NULL
            step:RightRecords := SqlCandidateRecords.Collect(rightTable, bitmap)
        ELSEIF lookup IS SqlIndexLookup VAR physical .AND. prefix:HasContinuation .AND. estimate <= count .AND. !physical:PreferHash
            step:Lookup := SqlAdaptiveLookup{physical, count, ;
                { => SqlJoinLookupPlanner.TryCreateJoinHashLookup(input, getRecords(), FALSE, NULL, NULL, keys) }}
        ENDIF
        // MoveNext already obtained the first tuple before calling PrepareRight.
        prefix:MoveNext()
        RETURN

    INTERNAL STATIC METHOD BuildStreamingHash(query AS FoxSelectContext, onClause AS SqlExpressionContext, ;
        whereKeys AS SqlExpressionContext, leftTables AS IList<STRING>, rightTable AS STRING, records AS List<LONG>, ;
        state AS SqlOuterJoinRuntimeState) AS SqlHashLookup
        IF records:Count == 0
            RETURN NULL
        ENDIF
        VAR input := SqlJoinLookupInput{onClause, whereKeys, query:TableAliases, leftTables, rightTable, ;
            state:NullExtendedTables, state:DirectFieldScope}
        VAR lookup := SqlJoinLookupPlanner.TryCreateJoinHashLookup(input, records)
        RegisterJoinLookup(lookup, query)
        RETURN lookup

    INTERNAL STATIC METHOD TryCreateStepJoinLookup(selectCtx AS FoxSelectContext, nullableInputs AS LOGIC, ;
        joinIndex AS INT, physicalRecordOrder AS LOGIC, whereKeys AS SqlExpressionContext, ;
        leftRowCount AS INT, rightEstCount AS LONG, rightRecords AS IList<LONG>, rightBitmap AS RecordBitmap, ;
        getOuterRecords AS Func<IList<LONG>>, getHashInnerRecords AS Func<IList<LONG>>, ;
        state AS SqlOuterJoinRuntimeState, childScope AS SqlCorrelationScope) AS ISqlCandidateLookup
        IF leftRowCount <= 0 .OR. rightEstCount <= 0 .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. childScope:HasVolatileExpressions
            RETURN NULL
        ENDIF
        IF physicalRecordOrder .AND. !RuntimeState.Optimize
            RETURN NULL
        ENDIF
        VAR onKeys := SqlJoinCandidates.JoinCandidate(selectCtx:Joins[joinIndex]:OnClause, childScope, nullableInputs)
        IF onKeys == NULL .AND. whereKeys == NULL
            RETURN NULL
        ENDIF
        VAR outerTables := selectCtx:TableList:GetRange(0, joinIndex + 1)
        VAR rightTableName := selectCtx:TableList[joinIndex + 1]
        IF physicalRecordOrder
            // Preserve exact physical record order in hash buckets for DML statements.
            VAR hashInner := rightRecords ?? getHashInnerRecords?:Invoke()
            VAR physical := SqlJoinLookupInput{onKeys, whereKeys, selectCtx:TableAliases, ;
                outerTables, rightTableName, state?:NullExtendedTables}
            RETURN SqlJoinLookupPlanner.TryCreateJoinHashLookup(physical, hashInner)
        ENDIF

        VAR input := SqlJoinLookupInput{onKeys, whereKeys, childScope:AliasScope, outerTables, rightTableName, ;
            state?:NullExtendedTables, state?:DirectFieldScope}
        VAR selected := TrySelectJoinLookup(input, leftRowCount, rightEstCount, rightRecords, rightBitmap, getHashInnerRecords, ;
            NULL, IIF(getOuterRecords != NULL, selectCtx, NULL), getOuterRecords)
        IF selected == NULL .AND. SqlTemporaryIndexStore.Enabled
            selected := SqlTemporaryBinding.Records(childScope, selectCtx, onKeys ?? whereKeys, outerTables, <STRING>{rightTableName}, ;
                leftRowCount, rightRecords ?? IIF(rightBitmap != NULL, getHashInnerRecords(), NULL), state?:NullExtendedTables)
        ENDIF
        RETURN selected
END CLASS

END NAMESPACE
