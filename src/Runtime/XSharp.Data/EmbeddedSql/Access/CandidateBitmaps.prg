//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlCandidateBitmaps
    // SQL owns this plan. Keep public optimizer results intact and prune only after OR composition.
    INTERNAL STATIC METHOD Prepare(candidate AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        counts AS Dictionary<STRING,LONG>, allowOr AS LOGIC, predicate AS SqlExpressionPlan, ;
        query := NULL AS FoxSelectContext) AS Dictionary<STRING, RecordBitmap>
        VAR plan := QueryOptimizer.OptimizeMultiTableQuery(candidate, aliases, counts, TRUE, allowOr, SqlIndexBinding{predicate}, query)
        VAR bitmaps := plan:CandidateBitmaps
        FOREACH VAR entry IN counts
            IF bitmaps:TryGetValue(entry:Key, OUT VAR bitmap) .AND. bitmap:IsAllMatch()
                bitmaps:Remove(entry:Key)
            ENDIF
        NEXT
        RETURN bitmaps

    // No restriction returns NULL. An empty bitmap still proves there are no candidates.
    INTERNAL STATIC METHOD ForTable(bitmaps AS Dictionary<STRING, RecordBitmap>, tableName AS STRING) AS RecordBitmap
        IF bitmaps != NULL .AND. bitmaps:TryGetValue(tableName, OUT VAR bitmap)
            RETURN bitmap
        ENDIF
        RETURN NULL
END CLASS

INTERNAL CLASS SqlMultiTableWhereCandidates
    PRIVATE INITONLY _bitmaps AS Dictionary<STRING, RecordBitmap>
    PRIVATE _materializedRows AS Dictionary<STRING, List<LONG>>

    INTERNAL CONSTRUCTOR(bitmaps AS Dictionary<STRING, RecordBitmap>)
        SELF:_bitmaps := bitmaps
        RETURN

    INTERNAL PROPERTY HasCandidates AS LOGIC GET SELF:_bitmaps:Count > 0

    INTERNAL METHOD GetBitmap(tableName AS STRING) AS RecordBitmap
        RETURN SqlCandidateBitmaps.ForTable(SELF:_bitmaps, tableName)

    INTERNAL METHOD GetOrMaterializeRows(tableName AS STRING) AS List<LONG>
        IF SELF:_materializedRows != NULL .AND. SELF:_materializedRows:TryGetValue(tableName, OUT VAR cached)
            RETURN cached
        ENDIF
        VAR bitmap := SELF:GetBitmap(tableName)
        IF bitmap == NULL
            RETURN NULL
        ENDIF
        VAR rows := SqlCandidateRecords.Collect(tableName, bitmap)
        SELF:_materializedRows ??= Dictionary<STRING, List<LONG>>{StringComparer.OrdinalIgnoreCase}
        SELF:_materializedRows[tableName] := rows
        RETURN rows

    INTERNAL METHOD MaterializeAllRows(tableNames AS IList<STRING>) AS Dictionary<STRING, List<LONG>>
        FOR VAR i := 0 TO tableNames:Count - 1
            SELF:GetOrMaterializeRows(tableNames[i])
        NEXT
        RETURN SELF:_materializedRows
END CLASS

END NAMESPACE
