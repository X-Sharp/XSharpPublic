//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp
USING XSharp.Data.Sql
USING XSharp.RDD
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL STATIC CLASS SqlIndexHelper
    /// <summary>
    /// Seeks the duplicate run equal to seekValue in the currently selected work
    /// area and invokes onMatch for each physical RecNo. Returns FALSE if index
    /// navigation could not reach the run endpoint (caller should fall back).
    /// </summary>
    PUBLIC STATIC METHOD TryCollectEqualitySeekRecNos(seekValue AS OBJECT, maxTraversal AS LONG, ;
        onMatch AS Action<LONG>, fieldName := "" AS STRING) AS LOGIC
        RETURN TryCollectEqualitySeekRecNos(seekValue, maxTraversal, onMatch, fieldName, 0)

    INTERNAL STATIC METHOD TryCollectEqualitySeekRecNos(seekValue AS OBJECT, maxTraversal AS LONG, ;
        onMatch AS Action<LONG>, fieldName AS STRING, fieldPos AS INT, reverse := FALSE AS LOGIC) AS LOGIC
        // Reverse a descending typed CDX walk to start at the physical first duplicate.
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. !SqlWorkarea.Seek(oRdd, seekValue, FALSE, reverse)
            RETURN FALSE
        ENDIF
        IF !oRdd:Found
            RETURN TRUE
        ENDIF

        // Fast 1-seek path for non-character keys: every matching entry in the
        // duplicate run has the exact same typed field value as the first match.
        IF !(seekValue IS STRING) .AND. !String.IsNullOrEmpty(fieldName)
            IF fieldPos == 0
                fieldPos := oRdd:FieldIndex(fieldName)
            ENDIF
            IF fieldPos > 0
                VAR firstVal := USUAL{oRdd:GetValue(fieldPos)}
                LOCAL traversed := 0 AS LONG
                DO WHILE traversed <= maxTraversal .AND. !oRdd:EoF .AND. !oRdd:BoF
                    VAR currentVal := USUAL{oRdd:GetValue(fieldPos)}
                    IF currentVal:IsNull .OR. !(currentVal == firstVal)
                        RETURN TRUE
                    ENDIF
                    onMatch((LONG)oRdd:RecNo)
                    IF !oRdd:Skip(IIF(reverse, -1, 1))
                        RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
                    ENDIF
                    traversed++
                ENDDO
                RETURN oRdd:EoF .OR. oRdd:BoF
            ENDIF
        ENDIF

        VAR firstRecNo := (LONG)oRdd:RecNo
        IF !SqlWorkarea.Seek(oRdd, seekValue, FALSE, TRUE)
            RETURN FALSE
        ENDIF
        IF !oRdd:Found
            RETURN FALSE
        ENDIF
        VAR lastRecNo := (LONG)oRdd:RecNo
        IF firstRecNo == lastRecNo
            onMatch(firstRecNo)
            RETURN TRUE
        ENDIF

        IF !SqlWorkarea.Seek(oRdd, seekValue, FALSE, FALSE)
            RETURN FALSE
        ENDIF
        IF !oRdd:Found .OR. (LONG)oRdd:RecNo != firstRecNo
            RETURN FALSE
        ENDIF

        // Skip(1) always advances to the next entry in the active order,
        // including when that order is descending.
        LOCAL dupTraversed := 0 AS LONG
        DO WHILE dupTraversed <= maxTraversal .AND. !oRdd:EoF .AND. !oRdd:BoF
            VAR physicalRecNo := (LONG)oRdd:RecNo
            onMatch(physicalRecNo)
            IF physicalRecNo == lastRecNo
                RETURN TRUE
            ENDIF
            IF !oRdd:Skip(1)
                RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
            ENDIF
            dupTraversed++
        ENDDO
        RETURN FALSE

    // Both binders supply a validated simple tag and optional comparison refinement.
    INTERNAL STATIC METHOD ProbeEquality(area AS IRdd, orderNumber AS LONG, key AS OBJECT, refine AS Func<LOGIC>, ;
        standaloneField := NULL AS RddFieldInfo) AS RecordBitmap
        VAR saved := SqlRecordPosition{area}
        VAR focus := SqlOrderScope{}
        LOCAL readFailure := NULL AS Exception
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        TRY
            SetDeleted(FALSE)
            IF !focus:TryActivate(area, orderNumber, standaloneField == NULL)
                RETURN NULL
            ENDIF
            LOCAL recordCount := (LONG)area:RecCount AS LONG
            IF !SqlIndexHelper.HasCompleteKeyCoverage(orderNumber, recordCount)
                RETURN NULL
            ENDIF
            System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndexEqualitySeeks)
            IF key IS LOGIC .AND. standaloneField != NULL
                // A logical tag can retain T, t, Y and y as distinct bytes.
                // Walk the high end, where all four read as true.
                VAR matches := RecordBitmap{}{Length := recordCount}
                VAR descending := (LOGIC)DbOrderInfo(DBOI_ISDESC, "", orderNumber)
                IF !TryCollectEdgeRecNos(descending, standaloneField:Ordinal, recordCount, ;
                    { rec => matches:SetMatchState(rec, RecordBitmap.RecordMatchState.Match) }, OUT VAR _, standaloneField)
                    RETURN NULL
                ENDIF
                RETURN matches
            ENDIF
            RETURN TryBuildEqualityBitmap(key, recordCount, refine)
        CATCH ex AS Exception
            IF SqlErrors.IsFatalOrStorageException(ex)
                readFailure := ex
                THROW
            ENDIF
            RETURN NULL
        FINALLY
            SetDeleted(savedDeleted)
            focus:RestoreProbe(saved, readFailure)
        END TRY

    // The caller has verified that the tag covers the table and that the seek
    // can find every SQL match. Refine keys with the SQL predicate if needed.
    INTERNAL STATIC METHOD TryBuildEqualityBitmap(value AS OBJECT, recordCount AS LONG, ;
        matchesPredicate AS Func<LOGIC>) AS RecordBitmap
        VAR matches := RecordBitmap{}
        matches:Length := recordCount
        LOCAL valid := TRUE AS LOGIC
        LOCAL lastRecord := 0 AS LONG
        IF !TryCollectEqualitySeekRecNos(value, recordCount, { recNo =>
            IF recNo < 1 .OR. recNo > recordCount .OR. recNo == lastRecord
                valid := FALSE
            ELSEIF matchesPredicate == NULL .OR. matchesPredicate()
                matches:SetMatchState(recNo, RecordBitmap.RecordMatchState.Match)
            ENDIF
            lastRecord := recNo
        })
            RETURN NULL
        ENDIF
        RETURN IIF(valid, matches, NULL)

    /// <summary>
    /// Collects physical RecNos for NULL entries on the currently active nullable
    /// CDX tag in O(K) time. CDX encodes NULL keys with leading marker byte 0x00
    /// (sorting strictly before non-NULL 0x80 keys), so NULLs sit contiguously at
    /// GoTop() on ascending tags and GoBottom() on descending tags.
    /// </summary>
    PUBLIC STATIC METHOD TryCollectNullRecNos(descending AS LOGIC, fieldPos AS INT, ;
        maxTraversal AS LONG, onMatch AS Action<LONG>, entriesScanned OUT LONG) AS LOGIC
        RETURN TryCollectEdgeRecNos(!descending, fieldPos, maxTraversal, onMatch, OUT entriesScanned, NULL)

    PRIVATE STATIC METHOD TryCollectEdgeRecNos(fromTop AS LOGIC, fieldPos AS INT, maxTraversal AS LONG, ;
        onMatch AS Action<LONG>, entriesScanned OUT LONG, logicalField AS RddFieldInfo) AS LOGIC
        entriesScanned := 0
        VAR oRdd := RuntimeState.DataSession:CurrentWorkarea
        IF oRdd == NULL .OR. fieldPos <= 0
            RETURN FALSE
        ENDIF
        LOCAL skipDirection := IIF(fromTop, 1, -1) AS LONG
        IF fromTop
            IF !oRdd:GoTop()
                RETURN SqlWorkarea.NavigationFailure(oRdd, "GoTop")
            ENDIF
        ELSE
            IF !oRdd:GoBottom()
                RETURN SqlWorkarea.NavigationFailure(oRdd, "GoBottom")
            ENDIF
        ENDIF

        DO WHILE !oRdd:EoF .AND. !oRdd:BoF
            IF entriesScanned >= maxTraversal
                RETURN FALSE
            ENDIF
            entriesScanned++

            VAR currentVal := USUAL{oRdd:GetValue(fieldPos)}
            IF logicalField != NULL
                IF !(LOGIC)currentVal
                    // Lowercase false bytes can precede another true run in binary order.
                    RETURN System.Convert.ToInt32(oRdd:GetRec():GetValue(logicalField:Offset)) < (INT)c'T'
                ENDIF
            ELSEIF !IsNil(currentVal) .AND. !currentVal:IsNull
                EXIT
            ENDIF

            VAR physicalRecNo := (LONG)oRdd:RecNo
            IF physicalRecNo < 1 .OR. physicalRecNo > maxTraversal
                RETURN FALSE
            ENDIF
            onMatch(physicalRecNo)
            IF !oRdd:Skip(skipDirection)
                RETURN SqlWorkarea.NavigationFailure(oRdd, "Skip")
            ENDIF
        ENDDO
        RETURN TRUE
END CLASS

END NAMESPACE
