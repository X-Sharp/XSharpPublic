//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlJoinLookupPlanner
    INTERNAL STATIC METHOD TryCreateJoinIndexLookup(input AS SqlJoinLookupInput, innerRecords AS IList<LONG>, ;
        innerCandidateBitmap AS RecordBitmap, ;
        keyPairs := NULL AS List<SqlEqualityKeyFieldPair>, query := NULL AS FoxSelectContext, ;
        getOuterRecords := NULL AS Func<IList<LONG>>, hashThreshold := 0 AS INT, prefix := NULL AS SqlSelectOuterRows) AS SqlIndexLookup
        IF !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            RETURN NULL
        ENDIF

        keyPairs ??= CollectJoinEquiKeys(input, OUT VAR _)
        IF keyPairs:Count == 0
            RETURN NULL
        ENDIF

        VAR innerRdd := SqlWorkarea.TryGetRdd(input:InnerTable)
        LOCAL innerRecCount := IIF(innerRdd != NULL, (LONG)innerRdd:RecCount, 0) AS LONG
        IF innerRecCount <= 0
            RETURN NULL
        ENDIF

        VAR outerEvalContext := input:OuterContext()
        LOCAL probes := NULL AS List<SqlJoinIndexProbe>
        LOCAL innerRecordNumbers := NULL AS SqlMatchedRecords
        FOREACH VAR pair IN keyPairs
            VAR tagOrder := SqlJoinIndexEligibility.FindJoinOrder(pair, innerRdd)
            IF tagOrder <= 0 .OR. !SqlJoinIndexEligibility.VerifyJoinTagCoverage(input:InnerTable, tagOrder, innerRecCount)
                LOOP
            ENDIF

            LOCAL outerKeyPlan AS SqlExpressionPlan
            LOCAL innerFieldPos := 0 AS INT
            LOCAL innerKeyCodeBlock := NULL AS CODEBLOCK
            TRY
                outerKeyPlan := SqlExpressionExecutor.CompileValue(pair:OuterField, outerEvalContext)
                IF input:DirectScope != NULL
                    innerFieldPos := SqlFieldBinding.BindSelectFieldPosition(pair:InnerField, input:DirectScope, OUT VAR _)
                ENDIF
                IF innerFieldPos == 0
                    innerKeyCodeBlock := MCompile(pair:InnerField:ToResolvedString(input:TableAliases))
                ENDIF
            CATCH failure AS Exception
                IF SqlErrors.IsFatalOrStorageException(failure)
                    THROW
                ENDIF
                LOOP
            END TRY
            IF outerKeyPlan == NULL .OR. (innerFieldPos == 0 .AND. innerKeyCodeBlock == NULL)
                LOOP
            ENDIF

            IF innerRecords != NULL .AND. innerRecordNumbers == NULL
                IF innerRecords:Count == 0
                    RETURN NULL
                ENDIF
                innerRecordNumbers := SqlMatchedRecords{-1, innerRecords}
            ENDIF
            VAR lookup := SqlIndexLookup{input:InnerTable, pair:InnerField:Name, tagOrder, innerRecCount, ;
                outerKeyPlan, innerFieldPos, innerKeyCodeBlock, innerRecordNumbers, innerCandidateBitmap}
            lookup:HasOtherKeys := keyPairs:Count > 1
            IF probes == NULL .AND. (keyPairs:Count < 2 .OR. query == NULL .OR. input:DirectScope == NULL .OR. ;
               !SqlJoinCandidates.CanFilterStableJoinSources(query) .OR. ;
               !SqlExpressionSafety.IsSafeEarlyExitPredicate(input:OnClause, input:DirectScope) .OR. ;
               !SqlExpressionSafety.IsSafeEarlyExitPredicate(input:WhereClause, input:DirectScope))
                RETURN lookup
            ENDIF
            VAR field := SqlJoinIndexEligibility.JoinProbeField(pair, input:DirectScope, innerRdd, innerFieldPos, tagOrder, probes)
            IF field == NULL
                IF probes == NULL
                    RETURN lookup
                ENDIF
                LOOP
            ENDIF
            probes ??= List<SqlJoinIndexProbe>{}
            probes:Add(SqlJoinIndexProbe{}{Lookup := lookup, Order := tagOrder, Field := field})
            IF probes:Count == 4
                EXIT
            ENDIF
        NEXT
        IF probes == NULL
            RETURN NULL
        ELSEIF probes:Count == 1
            RETURN probes[0]:Lookup
        ENDIF
        // A volatile projection can change later matches after a hash has been built.
        IF hashThreshold > 0 .AND. (probes:Count != keyPairs:Count .OR. SqlQueryFacts.HasVolatileOutput(query))
            hashThreshold := 0
        ENDIF
        RETURN SqlJoinIndexSampling.ChooseJoinIndex(probes, SqlWorkarea.TryGetRdd(input:OuterTables[0]), innerRdd, getOuterRecords, hashThreshold, prefix)
END CLASS

END NAMESPACE
