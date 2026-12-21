//
// Copyright (c) XSharp B.V.  All Rights Reserved.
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

INTERNAL CLASS SqlEqualityKeyFieldPair
    INTERNAL OuterField AS SqlNameExpressionContext
    INTERNAL InnerField AS SqlNameExpressionContext
    INTERNAL OuterTable AS STRING
    INTERNAL InnerTable AS STRING

    INTERNAL CONSTRUCTOR(outerField AS SqlNameExpressionContext, innerField AS SqlNameExpressionContext, ;
        outerTable := NULL AS STRING, innerTable := NULL AS STRING)
        SELF:OuterTable := outerTable
        SELF:InnerTable := innerTable
        SELF:OuterField := outerField
        SELF:InnerField := innerField
        RETURN

    INTERNAL PROPERTY Compatible AS LOGIC GET SqlEngine.SqlEqualityKeyFieldsCompatible( ;
        SELF:OuterTable, SELF:OuterField:Name, SELF:InnerTable, SELF:InnerField:Name)
END CLASS

INTERNAL CLASS SqlJoinPredicate
    INTERNAL Plan AS SqlExpressionPlan
    // Only correlated expressions need to be retained for refresh.
    INTERNAL RefreshExpression AS SqlExpressionContext

    INTERNAL CONSTRUCTOR(plan AS SqlExpressionPlan, refreshExpression AS SqlExpressionContext)
        SELF:Plan := plan
        SELF:RefreshExpression := refreshExpression
END CLASS

INTERNAL CLASS SqlSelectJoinPlan
    INTERNAL OnPredicates := List<SqlJoinPredicate>{} AS List<SqlJoinPredicate>
    INTERNAL Cursor AS SqlTwoTableJoinCursor
    INTERNAL OuterCandidates AS List<LONG>
END CLASS

INTERNAL CLASS SqlJoinIndexProbe
    INTERNAL CONST DuplicateLimit := 16 AS INT
    INTERNAL CONST SampleCount := 3 AS INT
    INTERNAL CONST BroadKey := 8 AS INT
    INTERNAL Lookup AS SqlJoinIndexLookup
    INTERNAL Order AS LONG
    INTERNAL Field AS RddFieldInfo
    INTERNAL Keys := OBJECT[]{SampleCount} AS OBJECT[]
    INTERNAL Rows AS List<LONG>[]
    INTERNAL Entries AS INT
    INTERNAL Capped AS LOGIC

    INTERNAL STATIC METHOD TryNormalize(rdd AS IRdd, field AS RddFieldInfo, order AS LONG, ;
        value AS USUAL, normalized OUT OBJECT) AS LOGIC
        normalized := NULL
        RETURN !value:IsNull .AND. !SqlSelectIndexRows.IsMinimumDate(value) .AND. ;
            (field:FieldType != DbFieldType.Number .OR. QueryOptimizer.IsExactNumber((REAL8)value)) .AND. ;
            QueryOptimizer.TryPrepareEqualitySeekForField(rdd, field:Ordinal, (OBJECT)value, order, FALSE, ;
                OUT normalized) == SqlSeekValueStatus.Valid

    INTERNAL METHOD Measure(samples AS INT, limit AS INT, compareRows AS LOGIC) AS LOGIC
        IF compareRows
            SELF:Rows := List<LONG>[]{samples}
        ENDIF
        LOCAL matches := NULL AS List<LONG>
        LOCAL countEntry := { recNo =>
            SELF:Entries++
            IF matches != NULL .AND. SELF:Lookup:IsAllowedInnerRecord(recNo)
                matches:Add(recNo)
            ENDIF
        } AS Action<LONG>
        TRY
            FOR LOCAL n := 1 AS INT TO samples
                IF SELF:Rows != NULL
                    matches := List<LONG>{DuplicateLimit + 1}
                    SELF:Rows[n] := matches
                ENDIF
                VAR before := SELF:Entries
                VAR complete := SqlIndexHelper.TryCollectEqualitySeekRecNos(SELF:Keys[n], Math.Min(DuplicateLimit, limit - before), ;
                    countEntry, SELF:Field:Name, SELF:Field:Ordinal)
                // The inclusive walk can reach EOF on the extra entry and still report success.
                IF SELF:Entries > limit
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoinKeyEarlyStops)
                    SELF:Capped := TRUE
                    RETURN TRUE
                ELSEIF SELF:Entries - before > DuplicateLimit
                    SELF:Capped := TRUE
                ELSEIF !complete
                    RETURN FALSE
                ENDIF
                IF matches != NULL .AND. matches:Count < BroadKey
                    SELF:Rows := NULL
                    matches := NULL
                ENDIF
            NEXT
        CATCH failure AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(failure)
                THROW
            ENDIF
            RETURN FALSE
        END TRY
        RETURN TRUE
END CLASS

// Buckets preserve incoming order. Flat joins store physical record numbers
// and grouped joins store zero-based positions in the right subtree.
// The representative still passes through normal positioning and predicate checks.
INTERNAL SEALED CLASS SqlJoinCount
    INTERNAL First AS LONG
    INTERNAL Matches AS LONG

    INTERNAL METHOD Add(recordNumber AS LONG) AS VOID
        IF SELF:Matches == 0
            SELF:First := recordNumber
        ENDIF
        SELF:Matches++
        RETURN
END CLASS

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
        VAR reverse := firstOnly .AND. SqlEngine.IsDescendingOrder(rdd, order)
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

// Uses any eligible simple-field CDX order on the incoming source to probe one
// safe equality key without pre-scanning the inner table when no explicit
// record subset is supplied. The complete ON/WHERE predicate remains the
// caller's responsibility.
INTERNAL CLASS SqlJoinIndexLookup
    INTERNAL CONST MaxCachedKeys := 64 AS INT
    PRIVATE CONST MaxCachedRecords := 4096 AS INT
    PRIVATE STATIC EmptyMatches AS List<LONG>
    INTERNAL OuterKeyPlan AS SqlExpressionPlan
    INTERNAL PreferHash AS LOGIC
    INTERNAL HasOtherKeys AS LOGIC
    PRIVATE _innerRdd AS IRdd
    PRIVATE _innerFieldName AS STRING
    PRIVATE _tagOrder AS LONG
    INTERNAL PROPERTY TagOrder AS LONG GET SELF:_tagOrder
    PRIVATE _innerRecordCount AS LONG
    PRIVATE _innerFieldPos AS INT
    PRIVATE _innerKeyCodeBlock AS CODEBLOCK
    PRIVATE _innerRecordNumbers AS HashSet<LONG>
    PRIVATE _innerCandidateBitmap AS RecordBitmap
    PRIVATE _respectDeleted AS LOGIC
    PRIVATE _cacheEnabled AS LOGIC
    PRIVATE _cacheEmpty AS LOGIC
    INTERNAL CountBounds AS SqlRangeBounds
    PRIVATE _countCache AS Dictionary<INT64,SqlJoinCount>
    PRIVATE _listCount AS SqlJoinCount
    PRIVATE _cache AS Dictionary<INT64,List<LONG>>
    PRIVATE _cacheKeys AS Queue<INT64>
    PRIVATE _cachedRecords AS INT

    STATIC CONSTRUCTOR
        EmptyMatches := List<LONG>{}
        RETURN

    INTERNAL CONSTRUCTOR(innerTable AS STRING, innerFieldName AS STRING, ;
        tagOrder AS LONG, innerRecordCount AS LONG, ;
        outerKeyPlan AS SqlExpressionPlan, innerFieldPos AS INT, innerKeyCodeBlock AS CODEBLOCK, ;
        innerRecordNumbers AS HashSet<LONG>, innerCandidateBitmap AS RecordBitmap)
        SELF:_innerRdd := SqlWorkarea.GetRddRequired(innerTable, "index join inner table")
        SELF:_innerFieldName := innerFieldName
        SELF:_tagOrder := tagOrder
        SELF:_innerRecordCount := innerRecordCount
        SELF:OuterKeyPlan := outerKeyPlan
        SELF:_innerFieldPos := innerFieldPos
        SELF:_innerKeyCodeBlock := innerKeyCodeBlock
        SELF:_innerRecordNumbers := innerRecordNumbers
        SELF:_innerCandidateBitmap := innerCandidateBitmap
        SELF:_respectDeleted := SetDeleted()
        RETURN

    INTERNAL METHOD EnableCache(tables AS IList<STRING>, cacheEmpty AS LOGIC) AS VOID
        // A shared writer or a callback during navigation could change the next probe.
        IF !SELF:_innerRdd:Exclusive
            RETURN
        ENDIF
        FOREACH VAR tableName IN tables
            VAR rdd := SqlWorkarea.TryGetRdd(tableName)
            IF !(rdd IS Workarea VAR area) .OR. area:HasActiveFilter .OR. area:HasRelations
                RETURN
            ENDIF
            VAR order := SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_NUMBER)
            IF order != 0 .AND. (rdd != SELF:_innerRdd .OR. order != SELF:_tagOrder)
                RETURN
            ENDIF
        NEXT
        SELF:_cacheEnabled := TRUE
        SELF:_cacheEmpty := cacheEmpty
        RETURN

    INTERNAL PROPERTY HasInnerRecords AS LOGIC GET SELF:ComputeHasInnerRecords()

    PRIVATE METHOD ComputeHasInnerRecords() AS LOGIC
        IF SELF:_innerRecordNumbers != NULL
            RETURN SELF:_innerRecordNumbers:Count > 0
        ELSEIF SELF:_innerCandidateBitmap != NULL
            RETURN SELF:_innerCandidateBitmap:NextMatch(1) > 0
        ENDIF
        RETURN SELF:_innerRecordCount > 0

    INTERNAL METHOD FindMatches() AS List<LONG>
        VAR matches := SELF:PrepareLookup(OUT VAR outerKey, OUT VAR normalizedKey, OUT VAR key)
        RETURN matches ?? SELF:ReadMatches(outerKey, normalizedKey, key)

    INTERNAL METHOD FindCount() AS SqlJoinCount
        VAR rows := SELF:PrepareLookup(OUT VAR outerKey, OUT VAR normalizedKey, OUT VAR key)
        IF rows == NULL .AND. normalizedKey != NULL .AND. SELF:CountBounds != NULL .AND. SELF:_cacheEnabled .AND. ;
           SELF:_innerRecordNumbers == NULL .AND. SELF:_innerCandidateBitmap == NULL .AND. !SELF:_respectDeleted
            IF SELF:_countCache != NULL .AND. SELF:_countCache:TryGetValue(key, OUT VAR cached)
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoinCacheHits)
                RETURN cached
            ENDIF
            VAR count := SqlEngine.TryCountJoinRun(SELF:_innerRdd, SELF:CountBounds, normalizedKey, SELF:_innerRecordCount)
            IF count != NULL
                IF count:Matches > 0 .OR. SELF:_cacheEmpty
                    SELF:_countCache ??= Dictionary<INT64,SqlJoinCount>{}
                    IF SELF:_countCache:Count == MaxCachedKeys
                        SELF:_countCache:Clear()
                    ENDIF
                    SELF:_countCache:Add(key, count)
                ENDIF
                RETURN count
            ENDIF
        ENDIF
        rows ??= SELF:ReadMatches(outerKey, normalizedKey, key)
        IF rows:Count == 0
            RETURN NULL
        ENDIF
        SELF:_listCount ??= SqlJoinCount{}
        SELF:_listCount:First := rows[0]
        SELF:_listCount:Matches := rows:Count
        RETURN SELF:_listCount

    // An empty list is a known miss. NULL means the lookup still needs a seek or scan.
    INTERNAL METHOD PrepareLookup(outerKey OUT USUAL, normalizedKey OUT OBJECT, key OUT INT64) AS List<LONG>
        outerKey := SELF:OuterKeyPlan:Value()
        normalizedKey := NULL
        key := 0
        IF outerKey:IsNull
            RETURN EmptyMatches
        ENDIF
        VAR fieldPos := IIF(SELF:_innerFieldPos > 0, SELF:_innerFieldPos, SELF:_innerRdd:FieldIndex(SELF:_innerFieldName))
        VAR seekStatus := QueryOptimizer.TryPrepareEqualitySeekForField(SELF:_innerRdd, fieldPos, ;
            (OBJECT)outerKey, SELF:_tagOrder, FALSE, OUT normalizedKey)
        IF seekStatus == SqlSeekValueStatus.Impossible
            RETURN EmptyMatches
        ELSEIF seekStatus != SqlSeekValueStatus.Valid
            normalizedKey := NULL
        ELSEIF SELF:_cacheEnabled
            TRY
                key := CacheKey(normalizedKey)
                IF SELF:_cache != NULL .AND. SELF:_cache:TryGetValue(key, OUT VAR cached)
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoinCacheHits)
                    RETURN cached
                ENDIF
            CATCH ex AS Exception WHEN !SqlIndexHelper.IsFatalOrStorageException(ex)
                normalizedKey := NULL
            END TRY
        ENDIF
        RETURN NULL

    INTERNAL METHOD ReadMatches(outerKey AS USUAL, normalizedKey AS OBJECT, key AS INT64) AS List<LONG>
        VAR areaScope := SqlWorkAreaScope.CaptureAndSelect(SELF:_innerRdd:Area)
        LOCAL savedOrder := 0 AS LONG
        LOCAL switchedOrder := FALSE AS LOGIC
        TRY
            savedOrder := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL)
            IF savedOrder != SELF:_tagOrder
                DbSetOrder(SELF:_tagOrder)
                switchedOrder := TRUE
            ENDIF
            VAR matches := IIF(normalizedKey != NULL, SELF:SeekMatches(normalizedKey, key), NULL)
            RETURN matches ?? SELF:ScanMatches(outerKey)
        FINALLY
            IF switchedOrder .AND. (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != savedOrder
                DbSetOrder(savedOrder)
            ENDIF
            areaScope:Restore()
        END TRY

    PRIVATE METHOD SeekMatches(normalizedKey AS OBJECT, key AS INT64) AS List<LONG>
        TRY
            // A callback can set a filter after this index was chosen.
            USING VAR filter := SqlFilterScope{SELF:_innerRdd}
            VAR matches := List<LONG>{}
            // Traverse up to full physical table count because duplicate index entries precede subset filtering.
            IF !SqlIndexHelper.TryCollectEqualitySeekRecNos(normalizedKey, SELF:_innerRecordCount, ;
                { recordNumber => SELF:AddIfAllowed(recordNumber, matches) }, SELF:_innerFieldName, SELF:_innerFieldPos)
                RETURN NULL
            ENDIF
            VAR result := IIF(matches:Count == 0, EmptyMatches, matches)
            IF SELF:_cacheEnabled
                SELF:CacheMatches(key, result)
            ENDIF
            RETURN result
        CATCH ex AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(ex)
                THROW
            ENDIF
            RETURN NULL
        END TRY

    // A lookup has one fixed inner field type. Keep the CDX numeric encoding exact.
    INTERNAL STATIC METHOD CacheKey(value AS OBJECT) AS INT64
        IF value IS IDate VAR d
            RETURN d:Value:Ticks
        ELSEIF value IS DateTime VAR dt
            RETURN dt:Ticks
        ENDIF
        RETURN BitConverter.DoubleToInt64Bits(Convert.ToDouble(value))

    PRIVATE METHOD CacheMatches(key AS INT64, matches AS List<LONG>) AS VOID
        IF matches:Count > MaxCachedRecords .OR. (matches:Count == 0 .AND. !SELF:_cacheEmpty)
            RETURN
        ENDIF
        IF SELF:_cache == NULL
            SELF:_cache := Dictionary<INT64,List<LONG>>{}
            SELF:_cacheKeys := Queue<INT64>{}
        ENDIF
        DO WHILE SELF:_cache:Count >= MaxCachedKeys .OR. SELF:_cachedRecords + matches:Count > MaxCachedRecords
            VAR oldest := SELF:_cacheKeys:Dequeue()
            SELF:_cachedRecords -= SELF:_cache[oldest]:Count
            SELF:_cache:Remove(oldest)
        ENDDO
        SELF:_cache:Add(key, matches)
        SELF:_cacheKeys:Enqueue(key)
        SELF:_cachedRecords += matches:Count
        RETURN

    INTERNAL METHOD IsAllowedInnerRecord(recordNumber AS LONG) AS LOGIC
        IF SELF:_innerRecordNumbers != NULL
            RETURN SELF:_innerRecordNumbers:Contains(recordNumber)
        ENDIF
        IF SELF:_innerCandidateBitmap != NULL .AND. ;
           SELF:_innerCandidateBitmap:GetMatchState(recordNumber) != RecordBitmap.RecordMatchState.Match
            RETURN FALSE
        ENDIF
        IF SELF:_respectDeleted .AND. SELF:_innerRdd:Deleted
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PRIVATE METHOD AddIfAllowed(recordNumber AS LONG, matches AS List<LONG>) AS VOID
        IF SELF:IsAllowedInnerRecord(recordNumber)
            matches:Add(recordNumber)
        ENDIF
        RETURN

    PRIVATE METHOD ScanMatches(outerKey AS USUAL) AS List<LONG>
        VAR matches := List<LONG>{}
        SqlWorkarea.GoTopChecked(SELF:_innerRdd)
        DO WHILE !SELF:_innerRdd:EoF
            VAR recordNumber := (LONG)SELF:_innerRdd:RecNo
            IF SELF:IsAllowedInnerRecord(recordNumber)
                VAR innerKey := IIF(SELF:_innerFieldPos > 0, SqlValue.FromField(SELF:_innerRdd:GetValue(SELF:_innerFieldPos)), ;
                    (USUAL)SELF:_innerKeyCodeBlock:Eval())
                IF !innerKey:IsNull .AND. innerKey = outerKey
                    matches:Add(recordNumber)
                ENDIF
            ENDIF
            SqlWorkarea.SkipChecked(SELF:_innerRdd, 1)
        ENDDO
        IF matches:Count == 0
            RETURN EmptyMatches
        ENDIF
        RETURN matches
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE CONST MaxNestedLoopPairs := 16 AS LONG

    PRIVATE STATIC METHOD TryGetSqlFieldMetadata(tableName AS STRING, fieldName AS STRING, ;
        fieldType OUT STRING, fieldLength OUT INT) AS LOGIC
        fieldType := NULL
        fieldLength := 0
        VAR rdd := SqlWorkarea.TryGetRdd(tableName)
        IF rdd == NULL
            RETURN FALSE
        ENDIF
        VAR fieldPosition := rdd:FieldIndex(fieldName)
        IF fieldPosition <= 0
            RETURN FALSE
        ENDIF
        VAR fieldInfo := rdd:GetField(fieldPosition)
        IF fieldInfo == NULL .OR. fieldInfo:FieldType == DbFieldType.Unknown
            RETURN FALSE
        ENDIF
        fieldType := ((CHAR)(BYTE)fieldInfo:FieldType):ToString():ToUpperInvariant()
        fieldLength := fieldInfo:Length
        RETURN TRUE

    PRIVATE STATIC METHOD HashJoinFieldType(tableName AS STRING, fieldName AS STRING) AS STRING
        IF TryGetSqlFieldMetadata(tableName, fieldName, OUT VAR fieldType, OUT VAR _)
            RETURN fieldType
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD IsHashJoinFieldType(fieldType AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(fieldType)
            RETURN FALSE
        ENDIF
        RETURN fieldType:Equals("N", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("I", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("B", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("F", StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD IsFloatBackedSqlFieldType(fieldType AS STRING) AS LOGIC
        RETURN String.Equals(fieldType, "N", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(fieldType, "B", StringComparison.OrdinalIgnoreCase) .OR. ;
               String.Equals(fieldType, "F", StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD IsSqlEqualityKeyFieldType(fieldType AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(fieldType)
            RETURN FALSE
        ENDIF
        // FLOAT equality can use SET FLOATDELTA, which is approximate and
        // cannot be represented by a stable hash key. Keep those predicates
        // on the baseline path whenever the setting is nonzero.
        IF IsFloatBackedSqlFieldType(fieldType) .AND. RuntimeState.FloatDelta != 0
            RETURN FALSE
        ENDIF
        IF IsHashJoinFieldType(fieldType)
            RETURN TRUE
        ENDIF
        RETURN fieldType:Equals("Y", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("C", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("V", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("D", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("T", StringComparison.OrdinalIgnoreCase) .OR. ;
               fieldType:Equals("L", StringComparison.OrdinalIgnoreCase)

    INTERNAL STATIC METHOD IsNumericSqlFieldType(fieldType AS STRING) AS LOGIC
        RETURN IsHashJoinFieldType(fieldType) .OR. ;
            String.Equals(fieldType, "Y", StringComparison.OrdinalIgnoreCase)

    INTERNAL STATIC METHOD IsMachineSqlCollation() AS LOGIC
        LOCAL foxCollation := RuntimeState.GetValue<STRING>(Set.CollateFox) AS STRING
        RETURN String.IsNullOrEmpty(foxCollation) .OR. ;
               String.Equals(foxCollation, "MACHINE", StringComparison.OrdinalIgnoreCase)

    PRIVATE STATIC METHOD IsCurrencyFloatPair(leftType AS STRING, rightType AS STRING) AS LOGIC
        RETURN (leftType == "Y" .AND. IsFloatBackedSqlFieldType(rightType)) .OR. ;
               (rightType == "Y" .AND. IsFloatBackedSqlFieldType(leftType))

    INTERNAL STATIC METHOD SqlEqualityKeyFieldsCompatible(leftTable AS STRING, leftField AS STRING, ;
        rightTable AS STRING, rightField AS STRING) AS LOGIC
        IF !TryGetSqlFieldMetadata(leftTable, leftField, OUT VAR leftType, OUT VAR leftLength) .OR. ;
           !TryGetSqlFieldMetadata(rightTable, rightField, OUT VAR rightType, OUT VAR rightLength)
            RETURN FALSE
        ENDIF
        RETURN SqlEqualityKeyTypesCompatible(leftType, leftLength, rightType, rightLength)

    PRIVATE STATIC METHOD SqlEqualityKeyTypesCompatible(leftType AS STRING, leftLength AS INT, ;
        rightType AS STRING, rightLength AS INT) AS LOGIC
        IF !IsSqlEqualityKeyFieldType(leftType) .OR. !IsSqlEqualityKeyFieldType(rightType)
            RETURN FALSE
        ENDIF
        IF IsNumericSqlFieldType(leftType) .AND. IsNumericSqlFieldType(rightType)
            // Currency-to-float predicate conversion can match distinct exact keys.
            RETURN !IsCurrencyFloatPair(leftType, rightType)
        ENDIF
        IF !String.Equals(leftType, rightType, StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF
        IF leftType == "C" .OR. leftType == "V"
            IF !IsMachineSqlCollation()
                RETURN FALSE
            ENDIF
            IF leftType == "C"
                RETURN leftLength == rightLength
            ENDIF
            // Under SET ANSI OFF, variable-length VARCHAR values use prefix
            // matching ('AB' = 'ABC'), which cannot be hashed safely.
            RETURN RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD StableJoinKeySource(table AS STRING) AS LOGIC
        VAR rdd := SqlWorkarea.TryGetRdd(table)
        RETURN IsBuiltinDbf(rdd) .AND. !IsMemoryVariableAlias(rdd) .AND. IsStableDbfSource(rdd, FALSE)

    // Only the hash key may omit a comparison. The predicate still checks every candidate.
    PRIVATE STATIC METHOD PrepareHashJoinKeys(keys REF List<SqlEqualityKeyFieldPair>, requireComplete := FALSE AS LOGIC) AS LOGIC
        VAR original := keys
        FOR VAR i := keys:Count - 1 DOWNTO 0
            VAR pair := keys[i]
            IF pair:Compatible
                LOOP
            ENDIF
            IF requireComplete .OR. keys:Count == 1 .OR. !StableJoinKeySource(pair:OuterTable) .OR. !StableJoinKeySource(pair:InnerTable)
                RETURN FALSE
            ENDIF
            VAR left := HashJoinFieldType(pair:OuterTable, pair:OuterField:Name)
            VAR right := HashJoinFieldType(pair:InnerTable, pair:InnerField:Name)
            VAR textPair := left == right .AND. (left == "C" .OR. left == "V")
            IF !textPair .AND. !(IsNumericSqlFieldType(left) .AND. IsNumericSqlFieldType(right) .AND. !IsCurrencyFloatPair(left, right))
                RETURN FALSE
            ENDIF
            IF keys == original
                // The original list can still be needed for an index fallback.
                keys := List<SqlEqualityKeyFieldPair>{original}
            ENDIF
            keys:RemoveAt(i)
        NEXT
        RETURN keys:Count > 0

    // Match only the operands. Joins and correlated subqueries have different scope rules.
    PRIVATE STATIC METHOD TryGetEqualityFields(expression AS SqlExpressionContext, ;
        leftField OUT SqlNameExpressionContext, rightField OUT SqlNameExpressionContext, extended OUT LOGIC) AS LOGIC
        leftField := NULL
        rightField := NULL
        extended := FALSE
        IF expression IS SqlCompareExpressionContext VAR comparison .AND. ;
           (comparison:Op:Type == XTokenType.EQ .OR. comparison:Op:Type == XTokenType.EEQ)
            leftField := UnwrapParens(comparison:Left) ASTYPE SqlNameExpressionContext
            rightField := UnwrapParens(comparison:Right) ASTYPE SqlNameExpressionContext
            extended := comparison:Op:Type == XTokenType.EEQ .OR. comparison:Left != leftField .OR. comparison:Right != rightField
            RETURN leftField != NULL .AND. rightField != NULL
        ENDIF
        RETURN FALSE

    // Collect all usable keys even if a residual prevents first-match compaction.
    PRIVATE STATIC METHOD FindHashJoinKeys(expression AS SqlExpressionContext, scope AS SqlAliasScope, ;
        leftTables AS IList<STRING>, rightTables AS IList<STRING>, keys AS IList<SqlEqualityKeyFieldPair>) AS LOGIC
        expression := UnwrapParens(expression)
        IF expression IS SqlLogicExpressionContext VAR logicExpr .AND. logicExpr:Op:Type == XTokenType.AND
            VAR leftOnly := FindHashJoinKeys(logicExpr:Left, scope, leftTables, rightTables, keys)
            RETURN FindHashJoinKeys(logicExpr:Right, scope, leftTables, rightTables, keys) .AND. leftOnly
        ENDIF
        IF TryGetEqualityFields(expression, OUT VAR leftField, OUT VAR rightField, OUT VAR extended) .AND. ;
           scope:TryResolveField(leftField, OUT VAR leftTable, OUT VAR leftDepth, FALSE) .AND. leftDepth == 0 .AND. ;
           scope:TryResolveField(rightField, OUT VAR rightTable, OUT VAR rightDepth, FALSE) .AND. rightDepth == 0
            // Keep the original qualified path for drivers that can observe extra reads.
            IF (extended .OR. String.IsNullOrEmpty(leftField:Table) .OR. String.IsNullOrEmpty(rightField:Table)) .AND. ;
               (!StableJoinKeySource(leftTable) .OR. !StableJoinKeySource(rightTable))
                RETURN FALSE
            ENDIF
            IF IsSourceTableName(leftTables, leftTable) .AND. IsSourceTableName(rightTables, rightTable)
                keys:Add(SqlEqualityKeyFieldPair{leftField, rightField, leftTable, rightTable})
                RETURN TRUE
            ELSEIF IsSourceTableName(rightTables, leftTable) .AND. IsSourceTableName(leftTables, rightTable)
                keys:Add(SqlEqualityKeyFieldPair{rightField, leftField, rightTable, leftTable})
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD CollectJoinEquiKeys(onClause AS SqlExpressionContext, whereClause AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, outerTables AS IList<STRING>, ;
        innerTable AS STRING) AS List<SqlEqualityKeyFieldPair>
        RETURN CollectJoinEquiKeys(onClause, whereClause, tableAliases, outerTables, innerTable, OUT VAR _)

    PRIVATE STATIC METHOD CollectJoinEquiKeys(onClause AS SqlExpressionContext, whereClause AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, outerTables AS IList<STRING>, ;
        innerTable AS STRING, complete OUT LOGIC) AS List<SqlEqualityKeyFieldPair>
        VAR rawKeys := List<SqlEqualityKeyFieldPair>{}
        VAR inner := <STRING>{innerTable}
        VAR scope := IIF(tableAliases IS SqlAliasScope VAR aliases, aliases, SqlAliasScope{tableAliases})
        complete := onClause == NULL .OR. FindHashJoinKeys(onClause, scope, outerTables, inner, rawKeys)
        VAR onCount := rawKeys:Count
        IF whereClause != NULL
            complete := FindHashJoinKeys(whereClause, scope, outerTables, inner, rawKeys) .AND. complete
        ENDIF
        IF rawKeys:Count < 2
            RETURN rawKeys
        ENDIF
        // Keep the existing index preference: ON before WHERE, then source order.
        VAR keys := List<SqlEqualityKeyFieldPair>{rawKeys:Count}
        VAR seen := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        LOCAL start := 0 AS INT
        DO WHILE start < rawKeys:Count
            VAR limit := IIF(start < onCount, onCount, rawKeys:Count)
            FOREACH VAR table IN outerTables
                FOR VAR i := start TO limit - 1
                    VAR pair := rawKeys[i]
                    IF String.Equals(table, pair:OuterTable, StringComparison.OrdinalIgnoreCase) .AND. ;
                       seen:Add(table + "." + pair:OuterField:Name + "=" + pair:InnerField:Name)
                        keys:Add(pair)
                    ENDIF
                NEXT
            NEXT
            start := limit
        ENDDO
        RETURN keys

    // Build a lookup for an incoming source against one or more sources on
    // the left side of the current join step. Any failure leaves execution on
    // the ordinary nested-loop path.
    INTERNAL STATIC METHOD TryCreateJoinHashLookup(onClause AS SqlExpressionContext, whereClause AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, outerTables AS IList<STRING>, ;
        innerTable AS STRING, innerRecords AS IList<LONG>, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>, directScope := NULL AS SqlAliasScope, ;
        buildLeft := FALSE AS LOGIC, getOuterRecords := NULL AS Func<IList<LONG>>, ;
        filterInner := NULL AS Func<SqlJoinHashLookup, SqlEqualityKeyFieldPair, IList<LONG>>, ;
        keyPairs := NULL AS List<SqlEqualityKeyFieldPair>, countOnly := FALSE AS LOGIC) AS SqlJoinHashLookup
        IF !SqlOptimizationsEnabled()
            RETURN NULL
        ENDIF

        keyPairs ??= CollectJoinEquiKeys(onClause, whereClause, tableAliases, outerTables, innerTable)
        IF !PrepareHashJoinKeys(REF keyPairs)
            RETURN NULL
        ENDIF

        VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
        IF innerRdd == NULL
            RETURN NULL
        ENDIF

        VAR outerEvalContext := SqlExpressionEvaluationContext{tableAliases, NULL, NULL, NULL, nullExtendedTables}
        outerEvalContext:DirectFieldScope := directScope
        VAR outerKeyPlans := List<SqlExpressionPlan>{keyPairs:Count}
        VAR innerFieldPositions := INT[]{keyPairs:Count}
        LOCAL pairIndex := 0 AS INT
        FOREACH VAR pair IN keyPairs
            LOCAL innerFieldPos := (INT)innerRdd:FieldIndex(pair:InnerField:Name) AS INT
            IF innerFieldPos <= 0
                RETURN NULL
            ENDIF
            LOCAL outerPlan AS SqlExpressionPlan
            TRY
                outerPlan := SqlExpressionExecutor.CompileValue(pair:OuterField, outerEvalContext)
            CATCH failure AS Exception
                IF SqlIndexHelper.IsFatalOrStorageException(failure)
                    THROW
                ENDIF
                RETURN NULL
            END TRY
            IF outerPlan == NULL
                RETURN NULL
            ENDIF
            outerKeyPlans:Add(outerPlan)
            pairIndex++
            innerFieldPositions[pairIndex] := innerFieldPos
        NEXT

        VAR lookup := SqlJoinHashLookup{outerKeyPlans, countOnly}
        LOCAL leftBuilt := FALSE AS LOGIC
        IF buildLeft
            VAR outerRdd := SqlWorkarea.TryGetRdd(outerTables[0])
            leftBuilt := RunIndexProbe(outerRdd, { => lookup:CollectLeftKeys(outerRdd, getOuterRecords) })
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
                    IF PositionVisibleSqlRecord(innerRdd, rec, respectDeleted)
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

    PRIVATE STATIC METHOD IsIndexJoinSeekFieldPair(outerFieldType AS STRING, innerFieldType AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(outerFieldType) .OR. String.IsNullOrEmpty(innerFieldType)
            RETURN FALSE
        ENDIF
        SWITCH innerFieldType:ToUpperInvariant()
        CASE "I"
            // Require matching integer outer key so CDX integer seek never rounds fractional values.
            RETURN String.Equals(outerFieldType, "I", StringComparison.OrdinalIgnoreCase)
        CASE "N"
        CASE "B"
        CASE "F"
        CASE "D"
            RETURN TRUE
        OTHERWISE
            // Leave C, V, Y, T, L to hash joins (which support exact/ANSI/collation/sub-day semantics).
            RETURN FALSE
        END SWITCH

    PRIVATE STATIC METHOD VerifyJoinTagCoverage(tableName AS STRING, tagOrder AS LONG, recordCount AS LONG) AS LOGIC
        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR areaScope, OUT VAR _)
            RETURN FALSE
        ENDIF
        LOCAL savedOrder := 0 AS LONG
        LOCAL switchedOrder := FALSE AS LOGIC
        TRY
            savedOrder := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL)
            IF savedOrder != tagOrder
                DbSetOrder(tagOrder)
                switchedOrder := TRUE
            ENDIF
            RETURN SqlIndexHelper.HasCompleteKeyCoverage(tagOrder, recordCount)
        CATCH failure AS Exception
            IF SqlIndexHelper.IsFatalOrStorageException(failure)
                THROW
            ENDIF
            RETURN FALSE
        FINALLY
            IF switchedOrder .AND. (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != savedOrder
                DbSetOrder(savedOrder)
            ENDIF
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD FindJoinOrder(pair AS SqlEqualityKeyFieldPair) AS LONG
        IF !pair:Compatible .OR. !IsIndexJoinSeekFieldPair(HashJoinFieldType(pair:OuterTable, pair:OuterField:Name), ;
                HashJoinFieldType(pair:InnerTable, pair:InnerField:Name))
            RETURN 0
        ENDIF
        RETURN SqlIndexHelper.FindSimpleFieldOrder(pair:InnerTable, pair:InnerField:Name, TRUE)

    PRIVATE STATIC METHOD JoinProbeField(pair AS SqlEqualityKeyFieldPair, scope AS SqlAliasScope, innerRdd AS IRdd, ;
        fieldPos AS INT, order AS LONG, probes AS List<SqlJoinIndexProbe>) AS RddFieldInfo
        IF fieldPos == 0 .OR. (probes != NULL .AND. probes:Exists({ p => p:Order == order }))
            RETURN NULL
        ENDIF
        VAR field := innerRdd:GetField(fieldPos)
        IF !SupportsIndexOrder(field) .OR. EarlyExitField(pair:OuterField, scope, TRUE)?:FieldType != field:FieldType .OR. ;
           IsDescendingOrder(innerRdd, order) .OR. !QueryOptimizer.HasExactFieldKey(innerRdd, order, field)
            RETURN NULL
        ENDIF
        RETURN field

    // Sample the same outer rows for every tag. A NULL or unusable key must not look like a cheap miss.
    PRIVATE STATIC METHOD SampleJoinKeys(probes AS List<SqlJoinIndexProbe>, outerRdd AS IRdd, innerRdd AS IRdd, ;
        getOuterRecords AS Func<IList<LONG>>, prefix AS SqlSelectOuterRows) AS INT
        VAR samples := 0
        RunIndexProbe(outerRdd, { =>
            VAR rows := getOuterRecords?:Invoke()
            VAR count := IIF(prefix != NULL, prefix:BufferedCount, IIF(rows != NULL, rows:Count, (INT)outerRdd:RecCount))
            FOREACH VAR pos IN <INT>{0, count >> 1, count - 1}
                IF pos >= count
                    EXIT
                ENDIF
                IF prefix != NULL
                    prefix:PositionRow(pos)
                ELSE
                    SqlWorkarea.GoToChecked(outerRdd, (DWORD)IIF(rows != NULL, rows[pos], pos + 1))
                ENDIF
                VAR valid := TRUE
                FOREACH VAR probe IN probes
                    VAR value := probe:Lookup:OuterKeyPlan:Value()
                    IF !SqlJoinIndexProbe.TryNormalize(innerRdd, probe:Field, probe:Order, value, OUT VAR normalized)
                        valid := FALSE
                        EXIT
                    ENDIF
                    probe:Keys[samples + 1] := normalized
                NEXT
                IF valid
                    samples++
                ENDIF
                IF pos == count - 1
                    EXIT
                ENDIF
            NEXT
            RETURN TRUE
        })
        RETURN samples

    // Intersect the sampled duplicate runs only to estimate work. Execution always reads complete keys.
    PRIVATE STATIC METHOD PreferJoinHash(probes AS List<SqlJoinIndexProbe>, threshold AS INT) AS LOGIC
        VAR total := 0
        VAR overlap := 0
        FOR LOCAL n := 1 AS INT TO SqlJoinIndexProbe.SampleCount
            VAR common := probes[0]:Rows[n]
            VAR smallest := common:Count
            FOR LOCAL i := 1 AS INT TO probes:Count - 1
                VAR rows := probes[i]:Rows[n]
                smallest := Math.Min(smallest, rows:Count)
                common:RemoveAll({ recNo => !rows:Contains(recNo) })
            NEXT
            total += smallest
            overlap += common:Count
        NEXT
        RETURN overlap * 2 <= total .AND. total - overlap >= threshold

    PRIVATE STATIC METHOD ChooseJoinIndex(probes AS List<SqlJoinIndexProbe>, outerRdd AS IRdd, innerRdd AS IRdd, ;
        getOuterRecords AS Func<IList<LONG>>, hashThreshold AS INT, prefix AS SqlSelectOuterRows) AS SqlJoinIndexLookup
        VAR first := probes[0]
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoinKeyTrials)
        VAR samples := SampleJoinKeys(probes, outerRdd, innerRdd, getOuterRecords, prefix)
        IF samples == 0
            RETURN first:Lookup
        ENDIF
        VAR compareRows := hashThreshold > 0 .AND. samples == SqlJoinIndexProbe.SampleCount
        IF compareRows
            // Repeated driving keys can reuse the index lookup cache.
            VAR a := SqlJoinIndexLookup.CacheKey(first:Keys[1])
            VAR b := SqlJoinIndexLookup.CacheKey(first:Keys[2])
            VAR c := SqlJoinIndexLookup.CacheKey(first:Keys[3])
            compareRows := a != b .AND. b != c .AND. a != c
        ENDIF
        VAR bestCost := Int32.MaxValue
        VAR best := first
        FOREACH VAR probe IN probes
            // Keep measuring through an exact tie. Beyond it this tag cannot win.
            VAR limit := IIF(compareRows .OR. probe == first, Int32.MaxValue, Math.Min(bestCost, first:Entries >> 1))
            VAR complete := RunIndexProbe(innerRdd, { => probe:Measure(samples, limit, compareRows) }, probe:Order)
            System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.IndexJoinKeyEntries, probe:Entries)
            IF !complete .OR. first:Entries < SqlJoinIndexProbe.BroadKey * samples
                RETURN first:Lookup
            ENDIF
            compareRows := probe:Rows != NULL
            // Only a unique, fully measured alternative that halves the original cost can win.
            IF !probe:Capped .AND. probe:Entries * 2 <= first:Entries .AND. probe:Entries <= bestCost
                best := IIF(probe:Entries == bestCost, first, probe)
                bestCost := probe:Entries
            ENDIF
        NEXT
        IF best != first
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoinKeySwitches)
        ELSEIF compareRows
            first:Lookup:PreferHash := PreferJoinHash(probes, hashThreshold)
        ENDIF
        RETURN best:Lookup

    PRIVATE STATIC METHOD TryCreateJoinIndexLookup(onClause AS SqlExpressionContext, whereClause AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, outerTables AS IList<STRING>, ;
        innerTable AS STRING, innerRecords AS IList<LONG>, ;
        innerCandidateBitmap AS RecordBitmap, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>, directScope := NULL AS SqlAliasScope, ;
        keyPairs := NULL AS List<SqlEqualityKeyFieldPair>, query := NULL AS FoxSelectContext, ;
        getOuterRecords := NULL AS Func<IList<LONG>>, hashThreshold := 0 AS INT, prefix := NULL AS SqlSelectOuterRows) AS SqlJoinIndexLookup
        IF !SqlOptimizationsEnabled()
            RETURN NULL
        ENDIF

        keyPairs ??= CollectJoinEquiKeys(onClause, whereClause, tableAliases, outerTables, innerTable)
        IF keyPairs:Count == 0
            RETURN NULL
        ENDIF

        VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
        LOCAL innerRecCount := IIF(innerRdd != NULL, (LONG)innerRdd:RecCount, 0) AS LONG
        IF innerRecCount <= 0
            RETURN NULL
        ENDIF

        VAR outerEvalContext := SqlExpressionEvaluationContext{tableAliases, NULL, NULL, NULL, nullExtendedTables}
        outerEvalContext:DirectFieldScope := directScope
        LOCAL probes := NULL AS List<SqlJoinIndexProbe>
        LOCAL innerRecordNumbers := NULL AS HashSet<LONG>
        FOREACH VAR pair IN keyPairs
            VAR tagOrder := FindJoinOrder(pair)
            IF tagOrder <= 0 .OR. !VerifyJoinTagCoverage(innerTable, tagOrder, innerRecCount)
                LOOP
            ENDIF

            LOCAL outerKeyPlan AS SqlExpressionPlan
            LOCAL innerFieldPos := 0 AS INT
            LOCAL innerKeyCodeBlock := NULL AS CODEBLOCK
            TRY
                outerKeyPlan := SqlExpressionExecutor.CompileValue(pair:OuterField, outerEvalContext)
                IF directScope != NULL
                    innerFieldPos := BindSelectFieldPosition(pair:InnerField, directScope, OUT VAR _)
                ENDIF
                IF innerFieldPos == 0
                    innerKeyCodeBlock := MCompile(pair:InnerField:ToResolvedString(tableAliases))
                ENDIF
            CATCH failure AS Exception
                IF SqlIndexHelper.IsFatalOrStorageException(failure)
                    THROW
                ENDIF
                LOOP
            END TRY
            IF outerKeyPlan == NULL .OR. (innerFieldPos == 0 .AND. innerKeyCodeBlock == NULL)
                LOOP
            ENDIF

            IF innerRecords != NULL .AND. innerRecordNumbers == NULL
                innerRecordNumbers := HashSet<LONG>{innerRecords}
                IF innerRecordNumbers:Count == 0
                    RETURN NULL
                ENDIF
            ENDIF
            VAR lookup := SqlJoinIndexLookup{innerTable, pair:InnerField:Name, tagOrder, innerRecCount, ;
                outerKeyPlan, innerFieldPos, innerKeyCodeBlock, innerRecordNumbers, innerCandidateBitmap}
            lookup:HasOtherKeys := keyPairs:Count > 1
            IF probes == NULL .AND. (keyPairs:Count < 2 .OR. query == NULL .OR. directScope == NULL .OR. ;
               !CanFilterJoinSources(query) .OR. !StableJoinSources(query) .OR. ;
               !IsSafeEarlyExitPredicate(onClause, directScope) .OR. !IsSafeEarlyExitPredicate(whereClause, directScope))
                RETURN lookup
            ENDIF
            VAR field := JoinProbeField(pair, directScope, innerRdd, innerFieldPos, tagOrder, probes)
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
        IF hashThreshold > 0 .AND. (probes:Count != keyPairs:Count .OR. ContainsVolatileSelectOutput(query))
            hashThreshold := 0
        ENDIF
        RETURN ChooseJoinIndex(probes, SqlWorkarea.TryGetRdd(outerTables[0]), innerRdd, getOuterRecords, hashThreshold, prefix)

    PRIVATE STATIC METHOD TrySelectJoinLookup(onClause AS SqlExpressionContext, whereClause AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING,STRING>, outerTables AS IList<STRING>, ;
        innerTable AS STRING, outerEstCount AS LONG, innerEstCount AS LONG, ;
        innerRecords AS IList<LONG>, innerCandidateBitmap AS RecordBitmap, ;
        getHashInnerRecords AS Func<IList<LONG>>, ;
        indexLookup OUT SqlJoinIndexLookup, hashLookup OUT SqlJoinHashLookup, ;
        nullExtendedTables AS Dictionary<STRING,LOGIC>, directScope AS SqlAliasScope, ;
        query := NULL AS FoxSelectContext, getOuterRecords := NULL AS Func<IList<LONG>>, ;
        buildLeft := FALSE AS LOGIC, prefix := NULL AS SqlSelectOuterRows, ;
        keys := NULL AS List<SqlEqualityKeyFieldPair>, countOnly := FALSE AS LOGIC) AS VOID
        indexLookup := NULL
        hashLookup := NULL
        IF outerEstCount <= 0 .OR. innerEstCount <= 0 .OR. !SqlOptimizationsEnabled()
            RETURN
        ENDIF
        keys ??= CollectJoinEquiKeys(onClause, whereClause, tableAliases, outerTables, innerTable)
        IF keys:Count == 0
            RETURN
        ENDIF

        // Prefer seeking into a larger inner table unless the sampled composite key
        // would avoid at least four candidate visits per filtered inner record.
        IF outerEstCount <= innerEstCount
            VAR threshold := 0
            IF query != NULL .AND. outerEstCount >= 64 .AND. innerEstCount <= 16384 .AND. ;
               (SqlJoinIndexProbe.DuplicateLimit + 1) * outerEstCount >= 4 * innerEstCount
                threshold := (INT)Math.Ceiling((REAL8)(4 * SqlJoinIndexProbe.SampleCount * innerEstCount) / outerEstCount)
            ENDIF
            indexLookup := TryCreateJoinIndexLookup(onClause, whereClause, ;
                tableAliases, outerTables, innerTable, innerRecords, innerCandidateBitmap, nullExtendedTables, directScope, ;
                keys, query, getOuterRecords, threshold, prefix)
            IF indexLookup != NULL
                IF !indexLookup:PreferHash
                    RETURN
                ENDIF
                // A buffered join prefix may contain only part of the outer input.
                buildLeft := prefix == NULL .AND. outerEstCount < innerEstCount
            ENDIF
        ENDIF
        VAR hashInner := innerRecords ?? getHashInnerRecords?:Invoke()
        hashLookup := TryCreateJoinHashLookup(onClause, whereClause, ;
            tableAliases, outerTables, innerTable, hashInner, nullExtendedTables, directScope, buildLeft, getOuterRecords, NULL, keys, countOnly)
        IF indexLookup != NULL
            IF hashLookup == NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveHashFallbacks)
            ELSE
                indexLookup := NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveHashJoins)
            ENDIF
        ELSEIF hashLookup == NULL .AND. outerEstCount > innerEstCount
            indexLookup := TryCreateJoinIndexLookup(onClause, whereClause, ;
                tableAliases, outerTables, innerTable, innerRecords, innerCandidateBitmap, nullExtendedTables, directScope, keys)
        ENDIF
        RETURN

    // A prior outer join can turn even a non-nullable key into UNKNOWN. Correlated
    // subqueries are refreshed before short-circuit evaluation of the predicate.
    PRIVATE STATIC METHOD JoinCandidate(expression AS SqlExpressionContext, scope AS SqlCorrelationScope, ;
        nullableInputs AS LOGIC) AS SqlExpressionContext
        VAR candidate := CandidatePredicate(expression, scope:AliasScope)
        IF candidate != NULL .AND. candidate != expression .AND. ;
           (nullableInputs .OR. HasCorrelatedInSubquery(expression, scope))
            RETURN NULL
        ENDIF
        RETURN candidate

    INTERNAL STATIC METHOD HasPotentialFlatHashJoin(selectCtx AS FoxSelectContext, ;
        outerScope := NULL AS SqlCorrelationScope) AS LOGIC
        IF !SqlOptimizationsEnabled() .OR. selectCtx == NULL .OR. ;
           selectCtx:HasNestedJoinGroups .OR. selectCtx:TableList:Count < 3 .OR. ;
           selectCtx:Joins:Count != selectCtx:TableList:Count - 1
            RETURN FALSE
        ENDIF
        // Materializing a prefix can execute ON even when a later input is empty.
        VAR scope := SqlCorrelationScope.Create(selectCtx:TableAliases, NULL, outerScope)
        IF !HasSafeJoinPredicates(selectCtx, scope:AliasScope, FALSE, SqlPredicateUse.Candidate)
            RETURN FALSE
        ENDIF
        VAR whereKeys := JoinCandidate(selectCtx:WhereClause, scope, FALSE)
        FOR LOCAL joinIndex := 0 AS INT TO selectCtx:Joins:Count - 1
            VAR joinContext := selectCtx:Joins[joinIndex]
            VAR incoming := (STRING)selectCtx:TableList[joinIndex + 1]
            VAR keys := CollectJoinEquiKeys(joinContext:OnClause, whereKeys, scope:AliasScope, ;
                selectCtx:TableList:GetRange(0, joinIndex + 1), incoming)
            // Avoid materializing a cross product for an unusable equality.
            IF keys:Exists({ pair => pair:Compatible })
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD CompileJoinPredicate(expression AS SqlExpressionContext, scope AS SqlCorrelationScope, ;
        context AS SqlExpressionEvaluationContext) AS SqlJoinPredicate
        VAR refresh := PrepareSubqueryExpression(expression, scope, ;
            SqlSubqueryPreparationMode.DeferCorrelated, context:SubqueryResults)
        RETURN SqlJoinPredicate{SqlExpressionExecutor.CompileValue(expression, context), IIF(refresh, expression, NULL)}

    PRIVATE STATIC METHOD RegisterIndexJoin(lookup AS SqlJoinIndexLookup, selectCtx AS FoxSelectContext, ;
        knownStable := FALSE AS LOGIC) AS VOID
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoins)
        IF knownStable .OR. (HasStableJoinExpressions(selectCtx) .AND. !ContainsPotentiallyVolatileExpression(selectCtx:TopExpression))
            // A skipped miss can change the final source position of unordered TOP.
            lookup:EnableCache(selectCtx:TableList, !HasUnorderedTop(selectCtx))
        ENDIF
        RETURN

    // Bound both the number of seeks and the records visited before bitmap filtering.
    PRIVATE STATIC METHOD SparseJoinKeys(records AS LONG, keys AS INT) AS LOGIC
        RETURN records >= MinCdxProbeRows .AND. keys <= Math.Min(64, records >> 5)

    PRIVATE STATIC METHOD CanProbeJoinKeys(rdd AS IRdd, records AS LONG, keys AS INT) AS LOGIC
        RETURN SparseJoinKeys(records, keys) .AND. SupportsCdxProbes(rdd, records)

    PRIVATE STATIC METHOD TryFilterJoinKeys(scope AS SqlAliasScope, ;
        lookup AS SqlJoinHashLookup, outerRdd AS IRdd, innerRdd AS IRdd, outerEst AS LONG, ;
        bitmap := NULL AS RecordBitmap, pair := NULL AS SqlEqualityKeyFieldPair) AS List<LONG>
        VAR reverse := pair != NULL
        pair ??= lookup:SingleKey
        IF pair == NULL .OR. !CanProbeJoinKeys(outerRdd, outerEst, lookup:KeyCount) .OR. ;
           DbTransactionManager.CurrentLevel > 0 .OR. ;
           !outerRdd:Exclusive .OR. !innerRdd:Exclusive .OR. ;
           !SqlWorkarea.IsWorkareaUnfilteredUnordered(outerRdd) .OR. !SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd)
            RETURN NULL
        ENDIF
        VAR field := EarlyExitField(pair:OuterField, scope, TRUE)
        IF !SupportsIndexOrder(field) .OR. field:FieldType != EarlyExitField(pair:InnerField, scope, TRUE)?:FieldType
            RETURN NULL
        ENDIF
        VAR order := QueryOptimizer.FindExactFieldOrder(outerRdd:Alias, field:Name, field)
        IF order == 0
            RETURN NULL
        ENDIF

        VAR records := outerRdd:RecCount
        VAR limit := Math.Min(4096, outerEst >> 3)
        IF reverse
            // A restricted source scan is cheaper than traversing a broad duplicate run.
            limit := Math.Min(limit, lookup:KeyCount * SqlJoinIndexProbe.DuplicateLimit)
        ENDIF
        VAR rows := List<LONG>{lookup:KeyCount}
        IF lookup:KeyCount > 0 .AND. (!RunIndexProbe(outerRdd, ;
           { => lookup:CollectOuterRecords(outerRdd, field, order, limit, rows, ;
               REF SqlOptimizationDiagnostics.JoinKeyProbes) }, order) .OR. outerRdd:RecCount != records)
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinKeyFallbacks)
            RETURN NULL
        ENDIF
        IF bitmap != NULL
            rows:RemoveAll({ recNo => bitmap:GetMatchState(recNo) != RecordBitmap.RecordMatchState.Match })
        ENDIF
        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinKeyFilters)
        System.Threading.Interlocked.Add(REF SqlOptimizationDiagnostics.JoinKeyCandidates, rows:Count)
        RETURN rows

    INTERNAL STATIC METHOD TryCountJoinRun(rdd AS IRdd, bounds AS SqlRangeBounds, key AS OBJECT, records AS LONG) AS SqlJoinCount
        VAR count := SqlJoinCount{}
        VAR field := bounds:RangeField
        VAR order := bounds:OrderNumber
        IF !RunIndexProbe(rdd, { =>
            TRY
                IF SetDeleted() .OR. SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_NUMBER) != order .OR. ;
                   !SqlIndexHelper.HasCompleteKeyCoverage(order, records)
                    RETURN FALSE
                ENDIF
                VAR complete := SqlIndexHelper.TryCollectEqualitySeekRecNos(key, SmallCandidateLimit, ;
                    { rec => count:Add(rec) }, field:Name, field:Ordinal)
                // Join probes are not sorted. Rank validation must start afresh for every key.
                VAR runs := SqlPointRuns{}
                VAR span := MeasurePointRun(rdd, bounds, key, records, count:Matches, complete, REF runs)
                IF span < 0 .OR. rdd:RecCount != records
                    RETURN FALSE
                ENDIF
                IF span > count:Matches
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinSpanCounts)
                    count:Matches := span
                ENDIF
                RETURN TRUE
            CATCH failure AS Exception WHEN !SqlIndexHelper.IsFatalOrStorageException(failure)
                RETURN FALSE
            END TRY
        }, order)
            RETURN NULL
        ENDIF
        RETURN count

    // Only complete integer equalities make every member of a match list interchangeable.
    PRIVATE STATIC METHOD CanCountJoinMatches(query AS FoxSelectContext, scope AS SqlAliasScope, ;
        outerRdd AS IRdd, innerRdd AS IRdd, keys AS List<SqlEqualityKeyFieldPair>) AS LOGIC
        IF scope == NULL .OR. scope:Parent != NULL .OR. query:GroupByClause != NULL .OR. query:HavingClause != NULL .OR. ;
           query:IsDistinct .OR. query:OrderByClause:Count != 0 .OR. query:DerivedTables:Count != 0 .OR. ;
           !JoinCountsOnly(query, scope, TRUE) .OR. !CanFilterJoinSources(query) .OR. !StableJoinSources(query) .OR. ;
           !IsBuiltinDbf(outerRdd) .OR. !IsBuiltinDbf(innerRdd) .OR. ;
           (INT64)outerRdd:RecCount * (INT64)innerRdd:RecCount > Int32.MaxValue
            RETURN FALSE
        ENDIF
        FOREACH VAR pair IN keys
            VAR first := EarlyExitField(pair:OuterField, scope, TRUE)
            VAR second := EarlyExitField(pair:InnerField, scope, TRUE)
            IF first == NULL .OR. first:FieldType != DbFieldType.Integer .OR. first:Length != 4 .OR. ;
               second == NULL .OR. second:FieldType != DbFieldType.Integer .OR. second:Length != 4
                RETURN FALSE
            ENDIF
        NEXT
        RETURN keys:Count > 0

    PRIVATE STATIC METHOD PrepareSelectJoinPlan(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        evaluationContext AS SqlExpressionEvaluationContext, ;
        wherePlan := NULL AS SqlSelectWherePlan, ;
        multiTableWhereCandidates := NULL AS SqlMultiTableWhereCandidates, ;
        childCorrelationScope := NULL AS SqlCorrelationScope, allowCounts := FALSE AS LOGIC) AS SqlSelectJoinPlan
        VAR plan := SqlSelectJoinPlan{}
        VAR effectiveScope := IIF(childCorrelationScope != NULL, childCorrelationScope, ;
            SqlCorrelationScope.Create(selectCtx:TableAliases, evaluationContext:NullExtendedTables))
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Inner .OR. joinContext:Kind == FoxSelectJoinKind.Left
                plan:OnPredicates:Add(CompileJoinPredicate(joinContext:OnClause, effectiveScope, evaluationContext))
            ENDIF
        NEXT

        // Keep the full predicates even when only a prefix supplies lookup keys.
        IF SqlOptimizationsEnabled() .AND. !effectiveScope:HasVolatileExpressions .AND. !selectCtx:HasNestedJoinGroups .AND. ;
           tableNames:Count == 2 .AND. selectCtx:Joins:Count == 1 .AND. ;
           (selectCtx:Joins[0]:Kind == FoxSelectJoinKind.Inner .OR. ;
            selectCtx:Joins[0]:Kind == FoxSelectJoinKind.Cross)
            VAR outerTable := tableNames[0]
            VAR innerTable := tableNames[1]

            VAR onClause := selectCtx:Joins[0]:OnClause
            VAR onKeys := JoinCandidate(onClause, effectiveScope, FALSE)
            LOCAL whereKeys := NULL AS SqlExpressionContext
            IF onKeys == onClause .AND. wherePlan != NULL .AND. !wherePlan:NeedsPerRowSubqueryRefresh
                whereKeys := wherePlan:CandidateClause
            ENDIF
            IF onKeys == NULL .AND. whereKeys == NULL
                RETURN plan
            ENDIF

            VAR outerRdd := SqlWorkarea.TryGetRdd(outerTable)
            VAR innerRdd := SqlWorkarea.TryGetRdd(innerTable)
            LOCAL outerEst := IIF(multiTableWhereCandidates != NULL, ;
                multiTableWhereCandidates:GetEstimatedRowCount(outerTable), IIF(outerRdd != NULL, (LONG)outerRdd:RecCount, 0)) AS LONG
            LOCAL innerEst := IIF(multiTableWhereCandidates != NULL, ;
                multiTableWhereCandidates:GetEstimatedRowCount(innerTable), IIF(innerRdd != NULL, (LONG)innerRdd:RecCount, 0)) AS LONG

            // For tiny inputs the scan can evaluate every pair before a lookup pays for itself.
            IF outerEst > 0 .AND. innerEst > 0 .AND. outerEst <= MaxNestedLoopPairs / innerEst .AND. ;
               SqlWorkarea.IsWorkareaUnfilteredUnordered(outerRdd) .AND. ;
               SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd) .AND. ;
               (selectCtx:WhereClause == NULL .OR. (wherePlan != NULL .AND. wherePlan:CandidateClause != NULL .AND. ;
                !wherePlan:Facts:ContainsSubquery)) .AND. ;
               !ContainsVolatileSelectOutput(selectCtx)
                RETURN plan
            ENDIF

            IF outerEst > 0 .AND. innerEst > 0
                LOCAL innerBitmap := IIF(multiTableWhereCandidates != NULL .AND. ;
                    multiTableWhereCandidates:TryGetBitmap(innerTable, OUT VAR candidateInnerBitmap), ;
                    candidateInnerBitmap, NULL) AS RecordBitmap

                VAR stable := outerEst < innerEst .AND. CanPruneCrossTableOr(selectCtx, wherePlan?:Facts) .AND. ;
                    !ContainsPotentiallyVolatileExpression(selectCtx:TopExpression)
                VAR buildLeft := stable .AND. SqlWorkarea.IsWorkareaUnfilteredUnordered(outerRdd) .AND. ;
                    SqlWorkarea.IsWorkareaUnfilteredUnordered(innerRdd)
                VAR filteredOuter := multiTableWhereCandidates != NULL .AND. multiTableWhereCandidates:HasSelectiveBitmap(outerTable)
                LOCAL getOuterRecords := NULL AS Func<IList<LONG>>
                IF outerEst <= innerEst .AND. filteredOuter
                    getOuterRecords := { => multiTableWhereCandidates:GetOrMaterializeRows(outerTable) }
                ENDIF
                VAR outerTables := <STRING>{outerTable}
                VAR keys := CollectJoinEquiKeys(onKeys, whereKeys, effectiveScope:AliasScope, outerTables, innerTable, OUT VAR complete)
                VAR scope := evaluationContext:DirectFieldScope
                VAR countOnly := allowCounts .AND. complete .AND. onKeys == onClause .AND. whereKeys == selectCtx:WhereClause .AND. ;
                    CanCountJoinMatches(selectCtx, scope, outerRdd, innerRdd, keys)
                TrySelectJoinLookup(onKeys, whereKeys, effectiveScope:AliasScope, outerTables, ;
                    innerTable, outerEst, innerEst, ;
                    NULL, innerBitmap, { => multiTableWhereCandidates?:GetOrMaterializeRows(innerTable) }, ;
                    OUT VAR indexLookup, OUT VAR hashLookup, NULL, scope, ;
                    selectCtx, getOuterRecords, buildLeft, NULL, keys, countOnly)

                IF indexLookup != NULL .OR. hashLookup != NULL
                    IF hashLookup != NULL .AND. outerEst > innerEst .AND. scope != NULL .AND. ;
                       CanFilterJoinSources(selectCtx)
                        VAR outerBitmap := IIF(multiTableWhereCandidates != NULL .AND. ;
                            multiTableWhereCandidates:TryGetBitmap(outerRdd:Alias, OUT VAR bitmap), bitmap, NULL)
                        plan:OuterCandidates := TryFilterJoinKeys(scope, ;
                            hashLookup, outerRdd, innerRdd, outerEst, outerBitmap)
                    ENDIF
                    plan:OuterCandidates ??= multiTableWhereCandidates?:GetOrMaterializeRows(outerTable)
                    IF indexLookup != NULL
                        RegisterIndexJoin(indexLookup, selectCtx, stable)
                    ELSE
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
                    ENDIF
                    IF countOnly .AND. indexLookup != NULL
                        VAR field := IIF(keys:Count == 1, JoinProbeField(keys[0], scope, innerRdd, ;
                            innerRdd:FieldIndex(keys[0]:InnerField:Name), indexLookup:TagOrder, NULL), NULL)
                        countOnly := field != NULL
                        IF countOnly .AND. SupportsCdxProbes(innerRdd, (LONG)innerRdd:RecCount) .AND. CanBoundEndpoint(field)
                            indexLookup:CountBounds := SqlRangeBounds{}{RangeField := field, OrderNumber := indexLookup:TagOrder}
                        ENDIF
                    ENDIF
                    plan:Cursor := SqlTwoTableJoinCursor{outerTable, plan:OuterCandidates, hashLookup, indexLookup, countOnly}
                    IF innerBitmap != NULL .OR. filteredOuter
                        System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.WherePrefilteredJoins)
                    ENDIF
                ENDIF
            ENDIF
        ENDIF
        RETURN plan

END CLASS
END NAMESPACE
