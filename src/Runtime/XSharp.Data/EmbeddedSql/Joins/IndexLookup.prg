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
            VAR count := TryCountJoinRun(SELF:_innerRdd, SELF:CountBounds, normalizedKey, SELF:_innerRecordCount)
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

    PRIVATE STATIC METHOD TryCountJoinRun(rdd AS IRdd, bounds AS SqlRangeBounds, key AS OBJECT, records AS LONG) AS SqlJoinCount
        VAR count := SqlJoinCount{}
        VAR field := bounds:RangeField
        VAR order := bounds:OrderNumber
        IF !SqlWorkarea.RunIndexProbe(rdd, { =>
            TRY
                IF SetDeleted() .OR. SqlIndexHelper.GetOrderIntDirect(rdd, DBOI_NUMBER) != order .OR. ;
                   !SqlIndexHelper.HasCompleteKeyCoverage(order, records)
                    RETURN FALSE
                ENDIF
                VAR complete := SqlIndexHelper.TryCollectEqualitySeekRecNos(key, SqlCdxProbe.SmallCandidateLimit, ;
                    { rec => count:Add(rec) }, field:Name, field:Ordinal)
                // Join probes are not sorted. Rank validation must start afresh for every key.
                VAR runs := SqlPointRuns{}
                VAR span := SqlCdxProbe.MeasurePointRun(rdd, bounds, key, records, count:Matches, complete, REF runs)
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
END CLASS

END NAMESPACE
