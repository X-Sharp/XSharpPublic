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

// Buckets preserve incoming order. Flat joins store physical record numbers
// and grouped joins store zero-based positions in the right subtree.
INTERNAL CLASS SqlJoinHashLookup
    PRIVATE STATIC EmptyMatches AS List<LONG>
    PRIVATE INITONLY _outerKeyPlans AS List<SqlExpressionPlan>
    PRIVATE _buckets AS Dictionary<USUAL[],List<LONG>>
    PRIVATE INITONLY _counts AS Dictionary<USUAL[],SqlJoinCount>
    PRIVATE _key AS USUAL[]
    INTERNAL SingleKey AS SqlEqualityKeyFieldPair
    INTERNAL PROPERTY KeyCount AS INT GET SELF:_counts?:Count ?? SELF:_buckets:Count
    INTERNAL PROPERTY Keys AS IEnumerable<USUAL[]> GET IIF(SELF:_counts != NULL, ;
        (IEnumerable<USUAL[]>)SELF:_counts:Keys, (IEnumerable<USUAL[]>)SELF:_buckets:Keys)

    STATIC CONSTRUCTOR
        EmptyMatches := List<LONG>{}
        RETURN

    INTERNAL CONSTRUCTOR(outerKeyPlans AS List<SqlExpressionPlan>, countOnly := FALSE AS LOGIC)
        SELF:_outerKeyPlans := outerKeyPlans
        IF countOnly
            SELF:_counts := Dictionary<USUAL[],SqlJoinCount>{SqlEqualityKeyComparer{}}
        ELSE
            SELF:_buckets := Dictionary<USUAL[],List<LONG>>{SqlEqualityKeyComparer{}}
        ENDIF
        SELF:_key := USUAL[]{outerKeyPlans:Count}
        RETURN

    PRIVATE METHOD ReadKey(plans AS List<SqlExpressionPlan>) AS LOGIC
        FOR LOCAL i := 1 AS INT TO plans:Count
            VAR value := plans[i - 1]:Value()
            IF value:IsNull
                RETURN FALSE
            ENDIF
            SELF:_key[i] := value
        NEXT
        RETURN TRUE

    PRIVATE METHOD GetBucket<T>(buckets AS Dictionary<USUAL[],T>, create AS LOGIC, factory AS Func<T>) AS T
        IF !buckets:TryGetValue(SELF:_key, OUT VAR bucket) .AND. create
            // Only a new bucket takes ownership of the key.
            bucket := factory()
            buckets:Add(SELF:_key, bucket)
            SELF:_key := USUAL[]{SELF:_key:Length}
        ENDIF
        RETURN bucket

    PRIVATE METHOD AddKey(recordNumber AS LONG, create AS LOGIC) AS VOID
        IF SELF:_counts != NULL
            VAR count := SELF:GetBucket(SELF:_counts, create, { => SqlJoinCount{} })
            IF recordNumber > 0
                count?:Add(recordNumber)
            ENDIF
        ELSE
            VAR bucket := SELF:GetBucket(SELF:_buckets, create, { => List<LONG>{} })
            IF recordNumber > 0
                bucket?:Add(recordNumber)
            ENDIF
        ENDIF
        RETURN

    INTERNAL METHOD FindCount() AS SqlJoinCount
        IF SELF:ReadKey(SELF:_outerKeyPlans) .AND. SELF:_counts:TryGetValue(SELF:_key, OUT VAR count)
            RETURN count
        ENDIF
        RETURN NULL

    INTERNAL METHOD CollectLeftKeys(rdd AS IRdd, getRecords AS Func<IList<LONG>>) AS LOGIC
        TRY
            VAR records := getRecords?:Invoke()
            IF records != NULL
                FOREACH VAR rec IN records
                    SqlWorkarea.GoToChecked(rdd, (DWORD)rec)
                    SELF:AddLeftKey()
                NEXT
            ELSE
                SqlWorkarea.GoTopChecked(rdd)
                DO WHILE !rdd:EoF
                    SELF:AddLeftKey()
                    SqlWorkarea.SkipChecked(rdd, 1)
                ENDDO
            ENDIF
        CATCH failure AS Exception WHEN !SqlIndexHelper.IsFatalOrStorageException(failure)
            RETURN FALSE
        END TRY
        RETURN TRUE

    PRIVATE METHOD AddLeftKey() AS VOID
        IF SELF:ReadKey(SELF:_outerKeyPlans)
            SELF:AddKey(0, TRUE)
        ENDIF
        RETURN

    INTERNAL METHOD AddRecord(rdd AS IRdd, recordNumber AS LONG, positions AS INT[], leftBuilt AS LOGIC) AS VOID
        FOR LOCAL i := 1 AS INT TO positions:Length
            SELF:_key[i] := SqlValue.FromField(rdd:GetValue(positions[i]))
            IF SELF:_key[i]:IsNull
                RETURN
            ENDIF
        NEXT
        SELF:AddKey(recordNumber, !leftBuilt)
        RETURN

    INTERNAL METHOD AddGroupedRow(plans AS List<SqlExpressionPlan>, rowIndex AS INT, firstOnly := FALSE AS LOGIC) AS LOGIC
        IF !SELF:ReadKey(plans)
            RETURN FALSE
        ENDIF
        VAR bucket := SELF:GetBucket(SELF:_buckets, TRUE, { => List<LONG>{} })
        IF firstOnly .AND. bucket:Count > 0
            RETURN FALSE
        ENDIF
        bucket:Add(rowIndex)
        RETURN TRUE

    INTERNAL METHOD FindMatches() AS List<LONG>
        IF SELF:ReadKey(SELF:_outerKeyPlans) .AND. SELF:_buckets:TryGetValue(SELF:_key, OUT VAR matches)
            RETURN matches
        ENDIF
        RETURN EmptyMatches

    // Both lookups use the same outer field. Keep the original lists, including
    // duplicates and the current list still being consumed by the earlier join.
    INTERNAL METHOD IntersectKeys(later AS SqlJoinHashLookup) AS VOID
        VAR common := Dictionary<USUAL[],List<LONG>>{later:KeyCount, SELF:_buckets:Comparer}
        FOREACH VAR key IN later:_buckets:Keys
            IF SELF:_buckets:TryGetValue(key, OUT VAR matches)
                common:Add(key, matches)
            ENDIF
        NEXT
        SELF:_buckets := common
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinHashIntersections)
        RETURN

    // Probe each distinct non-NULL key once. A failed trial must leave the hash usable.
    INTERNAL METHOD CollectOuterRecords(rdd AS IRdd, field AS RddFieldInfo, order AS LONG, ;
        limit AS LONG, rows AS List<LONG>, probes REF INT, firstOnly := FALSE AS LOGIC) AS LOGIC
        LOCAL collect := { recNo => rows:Add(recNo) } AS Action<LONG>
        VAR reverse := firstOnly .AND. SqlCdxProbe.IsDescendingOrder(rdd, order)
        TRY
            FOREACH VAR key IN SELF:Keys
                IF !SqlJoinIndexProbe.TryNormalize(rdd, field, order, key[1], OUT VAR normalized)
                    RETURN FALSE
                ENDIF
                System.Threading.Interlocked.Increment(REF probes)
                IF firstOnly
                    IF !SqlWorkarea.Seek(rdd, normalized, FALSE, reverse)
                        RETURN FALSE
                    ENDIF
                    IF rdd:Found
                        IF SqlExpressionPlan.CompareValues(USUAL{rdd:GetValue(field:Ordinal)}, key[1], XTokenType.EQ) != SqlTriState.True
                            RETURN FALSE
                        ENDIF
                        rows:Add((LONG)rdd:RecNo)
                    ENDIF
                    LOOP
                ENDIF
                // The duplicate walk may reach EOF just after exceeding its traversal limit.
                IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(normalized, limit - rows:Count, collect, field:Name, field:Ordinal) .OR. ;
                   rows:Count > limit
                    RETURN FALSE
                ENDIF
            NEXT
        CATCH failure AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(failure)
                THROW
            ENDIF
            RETURN FALSE
        END TRY
        RETURN ValidateRecords(rdd, rows)

    // Every physical record must appear once, in scan order.
    INTERNAL STATIC METHOD ValidateRecords(rdd AS IRdd, rows AS List<LONG>) AS LOGIC
        rows:Sort()
        VAR previous := 0
        FOREACH VAR recNo IN rows
            IF recNo <= previous
                RETURN FALSE
            ENDIF
            previous := recNo
        NEXT
        RETURN previous <= rdd:RecCount
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    // Build a lookup for an incoming source against one or more sources on
    // the left side of the current join step. Any failure leaves execution on
    // the ordinary nested-loop path.
    PRIVATE STATIC METHOD TryCreateJoinHashLookup(input AS SqlJoinLookupInput, innerRecords AS IList<LONG>, ;
        buildLeft := FALSE AS LOGIC, getOuterRecords := NULL AS Func<IList<LONG>>, ;
        filterInner := NULL AS Func<SqlJoinHashLookup, SqlEqualityKeyFieldPair, IList<LONG>>, ;
        keyPairs := NULL AS List<SqlEqualityKeyFieldPair>, countOnly := FALSE AS LOGIC) AS SqlJoinHashLookup
        IF !EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
            RETURN NULL
        ENDIF

        keyPairs ??= CollectJoinEquiKeys(input, OUT VAR _)
        IF !PrepareHashJoinKeys(REF keyPairs)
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

        VAR lookup := SqlJoinHashLookup{outerKeyPlans, countOnly}
        LOCAL leftBuilt := FALSE AS LOGIC
        IF buildLeft
            VAR outerRdd := SqlWorkarea.TryGetRdd(input:OuterTables[0])
            leftBuilt := SqlWorkarea.RunIndexProbe(outerRdd, { => lookup:CollectLeftKeys(outerRdd, getOuterRecords) })
            IF !leftBuilt
                lookup := SqlJoinHashLookup{outerKeyPlans, countOnly}
            ENDIF
            IF filterInner != NULL
                innerRecords := filterInner(lookup, IIF(leftBuilt .AND. keyPairs:Count == 1, keyPairs[0], NULL))
            ENDIF
        ENDIF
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
            RETURN lookup
        CATCH failure AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(failure)
                THROW
            ENDIF
            RETURN NULL
        END TRY
END CLASS

END NAMESPACE
