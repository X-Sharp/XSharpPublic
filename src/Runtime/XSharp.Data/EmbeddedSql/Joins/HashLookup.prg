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

// Grouped rows have dense zero-based ordinals. Physical records can be sparse.
INTERNAL SEALED CLASS SqlMatchedRecords
    PRIVATE INITONLY _resource := SqlTemporaryStorage.NewResource() AS SqlTemporaryResource
    PRIVATE INITONLY _bits AS System.Collections.BitArray
    PRIVATE INITONLY _records AS HashSet<LONG>
    PRIVATE INITONLY _index AS SqlHashIndex
    PRIVATE _key AS USUAL[]

    INTERNAL CONSTRUCTOR(count := -1 AS INT, records := NULL AS IList<LONG>)
        VAR storage := SELF:_resource
        IF count >= 0 .AND. (storage == NULL .OR. storage:Reserve((count >> 3) + 32))
            SELF:_bits := System.Collections.BitArray{count}
        ELSEIF storage == NULL
            SELF:_records := IIF(records == NULL, HashSet<LONG>{}, HashSet<LONG>{records})
        ELSE
            SELF:_index := SqlHashIndex{}
            SELF:_key := USUAL[]{1}
            IF records != NULL
                FOREACH VAR record IN records
                    SELF:Add(record)
                NEXT
            ENDIF
        ENDIF
        RETURN

    INTERNAL METHOD Add(record AS LONG) AS VOID
        IF SELF:_bits != NULL
            SELF:_bits[record] := TRUE
        ELSEIF SELF:_records != NULL
            SELF:_records:Add(record)
        ELSE
            SELF:_key[1] := record
            IF SELF:_index:Add(SELF:_key)
                SELF:_key := USUAL[]{1}
            ENDIF
        ENDIF
        RETURN

    INTERNAL METHOD Contains(record AS LONG) AS LOGIC
        IF SELF:_bits != NULL
            RETURN SELF:_bits[record]
        ELSEIF SELF:_records != NULL
            RETURN SELF:_records:Contains(record)
        ENDIF
        SELF:_key[1] := record
        RETURN SELF:_index:Contains(SELF:_key)
END CLASS

// Buckets preserve incoming order. Flat joins store physical record numbers
// and grouped joins store zero-based positions in the right subtree.
INTERNAL CLASS SqlJoinHashLookup
    PRIVATE INITONLY _outerKeyPlans AS List<SqlExpressionPlan>
    PRIVATE INITONLY _index AS SqlHashIndex
    PRIVATE INITONLY _countOnly AS LOGIC
    PRIVATE _single AS List<LONG>
    INTERNAL FirstOnly AS LOGIC
    PRIVATE _key AS USUAL[]
    INTERNAL SingleKey AS SqlEqualityKeyFieldPair
    INTERNAL PROPERTY Partitioned AS LOGIC GET SELF:_index:Partitioned
    INTERNAL PROPERTY Spilled AS LOGIC GET SELF:_index:Spilled
    INTERNAL PROPERTY KeyCount AS INT GET SELF:_index:Count
    INTERNAL PROPERTY Keys AS IEnumerable<USUAL[]> GET SELF:_index:Keys

    INTERNAL CONSTRUCTOR(outerKeyPlans AS List<SqlExpressionPlan>, countOnly := FALSE AS LOGIC)
        SELF:_index := SqlHashIndex{NULL, TRUE}
        SELF:_outerKeyPlans := outerKeyPlans
        SELF:_countOnly := countOnly
        SELF:_key := USUAL[]{outerKeyPlans?:Count ?? 1}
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

    PRIVATE METHOD GetBucket(append := TRUE AS LOGIC) AS SqlHashEntry
        VAR bucket := SELF:_index:GetOrAdd(SELF:_key, OUT VAR added, append .AND. !SELF:_countOnly .AND. !SELF:FirstOnly)
        IF added
            SELF:_key := USUAL[]{SELF:_key:Length}
        ENDIF
        RETURN bucket

    INTERNAL METHOD Discard() AS VOID
        SELF:_index:Discard()
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashFallbacks)
        RETURN

    INTERNAL METHOD FindCount() AS SqlJoinCount
        RETURN IIF(SELF:ReadKey(SELF:_outerKeyPlans), SELF:_index:Find(SELF:_key), NULL)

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
        CATCH AS SqlSpillException
            SELF:Discard()
            RETURN FALSE
        CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
            RETURN FALSE
        END TRY
        RETURN TRUE

    PRIVATE METHOD AddLeftKey() AS VOID
        IF SELF:ReadKey(SELF:_outerKeyPlans)
            SELF:GetBucket()
        ENDIF
        RETURN

    INTERNAL METHOD AddRecord(rdd AS IRdd, recordNumber AS LONG, positions AS INT[], leftBuilt AS LOGIC) AS VOID
        FOR LOCAL i := 1 AS INT TO positions:Length
            SELF:_key[i] := SqlValue.FromField(rdd:GetValue(positions[i]))
            IF SELF:_key[i]:IsNull
                RETURN
            ENDIF
        NEXT
        VAR bucket := IIF(leftBuilt, SELF:_index:Find(SELF:_key, !SELF:_countOnly .AND. !SELF:FirstOnly), SELF:GetBucket())
        IF bucket != NULL .AND. (!SELF:FirstOnly .OR. bucket:Matches == 0)
            bucket:Append(recordNumber, SELF:_countOnly)
        ENDIF
        RETURN

    INTERNAL METHOD AddGroupedRow(plans AS List<SqlExpressionPlan>, rowIndex AS INT, firstOnly := FALSE AS LOGIC) AS LOGIC
        IF !SELF:ReadKey(plans)
            RETURN FALSE
        ENDIF
        RETURN SELF:AddOrdinal(rowIndex, firstOnly)

    INTERNAL METHOD AddTarget(record AS LONG, rowIndex AS INT, firstOnly AS LOGIC) AS LOGIC
        SELF:_key[1] := record
        RETURN SELF:AddOrdinal(rowIndex, firstOnly)

    PRIVATE METHOD AddOrdinal(rowIndex AS INT, firstOnly AS LOGIC) AS LOGIC
        VAR bucket := SELF:GetBucket(!firstOnly)
        IF firstOnly .AND. bucket:Matches > 0
            RETURN FALSE
        ENDIF
        bucket:Append(rowIndex, FALSE)
        RETURN TRUE

    INTERNAL METHOD FindMatches(target := 0 AS LONG) AS IReadOnlyList<LONG>
        // Each join step consumes its own probe before requesting the next.
        SELF:_single ??= List<LONG>{1}
        SELF:_single:Clear()
        IF SELF:_outerKeyPlans == NULL
            SELF:_key[1] := target
        ENDIF
        IF SELF:_outerKeyPlans == NULL .OR. SELF:ReadKey(SELF:_outerKeyPlans)
            VAR bucket := SELF:_index:Find(SELF:_key)
            IF bucket != NULL .AND. bucket:Matches > 0
                IF bucket IS SqlDiskHashEntry VAR disk
                    SqlTemporaryStorage.Fault?:Invoke("hash-probe")
                    RETURN disk
                ENDIF
                IF bucket:Rows != NULL
                    RETURN bucket:Rows
                ENDIF
                SELF:_single:Add(bucket:First)
            ENDIF
        ENDIF
        RETURN SELF:_single

    INTERNAL METHOD IntersectKeys(later AS SqlJoinHashLookup) AS VOID
        SELF:_index:IntersectKeys(later:_index)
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
            IF SqlErrors.IsFatalOrStorageException(failure)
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

        VAR complete := FALSE
        keyPairs ??= CollectJoinEquiKeys(input, OUT complete)
        VAR original := keyPairs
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
            IF SqlErrors.IsFatalOrStorageException(failure)
                THROW
            ENDIF
            RETURN NULL
        END TRY
END CLASS

END NAMESPACE
