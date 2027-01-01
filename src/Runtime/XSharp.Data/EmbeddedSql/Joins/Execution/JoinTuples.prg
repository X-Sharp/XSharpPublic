//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlJoinTuples
    INTERNAL STATIC METHOD SourceRecords(sourceRecords AS List<LONG>[], sourceIndex AS INT, ;
        tableName AS STRING, candidateBitmap AS RecordBitmap, physicalRecordOrder AS LOGIC) AS List<LONG>
        IF sourceRecords[sourceIndex + 1] == NULL
            sourceRecords[sourceIndex + 1] := SqlCandidateRecords.Collect(tableName, candidateBitmap, physicalRecordOrder)
        ENDIF
        RETURN sourceRecords[sourceIndex + 1]

    // Only the final join may send rows directly to the consumer.
    INTERNAL STATIC METHOD Emit(rows AS SqlTupleRows, row AS LONG[], emit AS Action<LONG[]>) AS VOID
        IF emit == NULL
            rows:Add(row)
        ELSE
            emit(row)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD Combine(leftRow AS LONG[], rightRow AS LONG[]) AS LONG[]
        VAR result := (LONG[])leftRow:Clone()
        FOR LOCAL sourceIndex := 1 AS INT TO leftRow:Length
            IF rightRow[sourceIndex] != 0
                result[sourceIndex] := rightRow[sourceIndex]
            ENDIF
        NEXT
        RETURN result
END CLASS

END NAMESPACE
