//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING XSharp.Data.Query

BEGIN NAMESPACE XSharp.Data.Sql

// A missing bitmap means the whole input. Callers that can defer a scan keep their NULL list.
INTERNAL STATIC CLASS SqlCandidateRecords
    INTERNAL STATIC METHOD Collect(tableName AS STRING, bitmap AS RecordBitmap, physicalRecordOrder := FALSE AS LOGIC, ;
        excludedRecord := 0 AS LONG) AS List<LONG>
        IF bitmap == NULL .AND. physicalRecordOrder
            RETURN SqlWorkarea.CollectPhysicalRecords(tableName, excludedRecord)
        ENDIF

        VAR records := List<LONG>{}
        VAR rdd := SqlWorkarea.GetRddRequired(tableName, IIF(bitmap == NULL, "JOIN source", "candidate bitmap materialization"))
        IF bitmap != NULL .AND. (physicalRecordOrder .OR. SqlWorkarea.IsWorkareaUnfilteredUnordered(rdd))
            VAR respectDeleted := SetDeleted()
            VAR recNo := bitmap:NextMatch(1)
            DO WHILE recNo > 0
                IF recNo != excludedRecord .AND. SqlWorkarea.PositionVisibleRecord(rdd, recNo, respectDeleted)
                    records:Add(recNo)
                ENDIF
                recNo := bitmap:NextMatch(recNo + 1)
            ENDDO
        ELSE
            // Preserve the work area's traversal order even with a bitmap restriction.
            SqlWorkarea.GoTopChecked(rdd)
            DO WHILE !rdd:EoF
                VAR current := (LONG)rdd:RecNo
                IF current != excludedRecord .AND. (bitmap == NULL .OR. bitmap:GetMatchState(current) == RecordBitmap.RecordMatchState.Match)
                    records:Add(current)
                ENDIF
                SqlWorkarea.SkipChecked(rdd, 1)
            ENDDO
        ENDIF
        RETURN records
END CLASS

END NAMESPACE
