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

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STRUCTURE SqlDeleteBuffer
    PRIVATE _stored AS SqlDeleteMatches
    PRIVATE _list AS List<LONG>
    PRIVATE _bitmap AS RecordBitmap
    PRIVATE _threshold AS INT
    PRIVATE _records AS LONG
    PRIVATE _position AS INT

    INTERNAL CONSTRUCTOR(records AS LONG)
        SELF:_records := records
        IF SqlTemporaryStorage.SpillEnabled
            SELF:_stored := SqlDeleteMatches{}
        ELSE
            SELF:_list := List<LONG>{}
        ENDIF
        // At one match per word, a bitmap fits in the space already used by the list.
        SELF:_threshold := IIF(RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), ;
            System.Math.Max(256, ((SELF:_records - 1) >> 5) + 1), System.Int32.MaxValue)

    INTERNAL METHOD Add(recordNumber AS LONG) AS VOID
        IF SELF:_stored != NULL
            SELF:_stored:Add(recordNumber)
            RETURN
        ENDIF
        IF SELF:_list != NULL .AND. SELF:_list:Count == SELF:_list:Capacity .AND. SELF:_list:Count >= SELF:_threshold
            SELF:_bitmap := RecordBitmap{}{Length := SELF:_records}
            FOREACH VAR rec IN SELF:_list
                SELF:_bitmap:SetMatchState(rec, RecordBitmap.RecordMatchState.Match)
            NEXT
            SELF:_list := NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.DeferredDeleteBitmaps)
        ENDIF
        IF SELF:_bitmap != NULL
            SELF:_bitmap:SetMatchState(recordNumber, RecordBitmap.RecordMatchState.Match)
        ELSE
            SELF:_list:Add(recordNumber)
        ENDIF
        RETURN

    INTERNAL METHOD At(index AS INT) AS LONG
        IF SELF:_bitmap != NULL
            SELF:_position := SELF:_bitmap:NextMatch(SELF:_position + 1)
            RETURN SELF:_position
        ENDIF
        RETURN IIF(SELF:_stored != NULL, SELF:_stored[index], SELF:_list[index])

    INTERNAL METHOD Dispose() AS VOID
        SELF:_stored?:Dispose()
        RETURN
END STRUCTURE

END NAMESPACE
