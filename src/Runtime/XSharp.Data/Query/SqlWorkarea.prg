//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

/// <summary>
/// Saves and restores RuntimeState.CurrentWorkarea across a TRY/FINALLY scope
/// using direct DWORD assignment without CLIPPER dispatch or workarea locks.
/// </summary>
INTERNAL STRUCTURE SqlWorkAreaScope
    PRIVATE _savedArea AS DWORD

    INTERNAL PROPERTY SavedArea AS DWORD GET SELF:_savedArea

    INTERNAL STATIC METHOD Capture() AS SqlWorkAreaScope
        LOCAL scope := SqlWorkAreaScope{} AS SqlWorkAreaScope
        scope:_savedArea := RuntimeState.CurrentWorkarea
        RETURN scope

    INTERNAL STATIC METHOD CaptureAndSelect(area AS DWORD) AS SqlWorkAreaScope
        LOCAL scope := Capture() AS SqlWorkAreaScope
        IF area > 0 .AND. area != scope:_savedArea
            RuntimeState.CurrentWorkarea := area
        ENDIF
        RETURN scope

    INTERNAL STATIC METHOD TryEnter(aliasName AS STRING, scope OUT SqlWorkAreaScope, rdd OUT IRdd) AS LOGIC
        scope := Capture()
        rdd := SqlWorkarea.TryGetRdd(aliasName)
        IF rdd == NULL
            RETURN FALSE
        ENDIF
        IF rdd:Area != scope:_savedArea
            RuntimeState.CurrentWorkarea := rdd:Area
        ENDIF
        RETURN TRUE

    INTERNAL METHOD Restore() AS VOID
        IF SELF:_savedArea > 0 .AND. RuntimeState.CurrentWorkarea != SELF:_savedArea
            RuntimeState.CurrentWorkarea := SELF:_savedArea
        ENDIF
        RETURN
END STRUCTURE

/// <summary>
/// Low-overhead IRdd resolution, direct navigation/write helpers, and metadata
/// access shared across XSharp.Data.Query and XSharp.VFP embedded SQL.
/// </summary>
INTERNAL STATIC CLASS SqlWorkarea

    INTERNAL STATIC METHOD TryGetRdd(aliasName AS STRING) AS IRdd
        IF String.IsNullOrWhiteSpace(aliasName)
            RETURN NULL
        ENDIF
        LOCAL area := RuntimeState.Workareas:FindAlias(aliasName) AS DWORD
        IF area == 0
            LOCAL trimmed := aliasName:Trim() AS STRING
            IF trimmed:Length != aliasName:Length
                area := RuntimeState.Workareas:FindAlias(trimmed)
            ENDIF
        ENDIF
        IF area == 0
            RETURN NULL
        ENDIF
        RETURN RuntimeState.Workareas:GetRDD(area)

    INTERNAL STATIC METHOD GetRddRequired(aliasName AS STRING, context := "SQL workarea" AS STRING) AS IRdd
        VAR rdd := TryGetRdd(aliasName)
        IF rdd == NULL
            THROW Error{"Work area is not open for " + context + ": " + aliasName}
        ENDIF
        RETURN rdd

    INTERNAL STATIC METHOD ResolveRdds(tableNames AS IList<STRING>) AS IRdd[]
        IF tableNames == NULL .OR. tableNames:Count == 0
            RETURN IRdd[]{0}
        ENDIF
        VAR rdds := IRdd[]{tableNames:Count}
        FOR LOCAL i := 0 AS INT TO tableNames:Count - 1
            rdds[i + 1] := TryGetRdd(tableNames[i])
        NEXT
        RETURN rdds

    INTERNAL STATIC METHOD ResolveRdds(tableNames AS ARRAY) AS IRdd[]
        IF tableNames == NULL .OR. ALen(tableNames) == 0
            RETURN IRdd[]{0}
        ENDIF
        LOCAL count := (INT)ALen(tableNames) AS INT
        VAR rdds := IRdd[]{count}
        FOR LOCAL i := 1 AS INT TO count
            rdds[i] := TryGetRdd((STRING)tableNames[i])
        NEXT
        RETURN rdds

    INTERNAL STATIC METHOD SelectAreaFast(area AS DWORD) AS VOID
        IF area > 0 .AND. RuntimeState.CurrentWorkarea != area
            RuntimeState.CurrentWorkarea := area
        ENDIF
        RETURN

    INTERNAL STATIC METHOD CollectTableRecordCounts(tableNames AS IList<STRING>, ;
        rejectDuplicates := FALSE AS LOGIC) AS Dictionary<STRING, LONG>
        VAR counts := Dictionary<STRING, LONG>{StringComparer.OrdinalIgnoreCase}
        IF tableNames == NULL
            RETURN counts
        ENDIF
        FOR LOCAL i := 0 AS INT TO tableNames:Count - 1
            VAR tableName := tableNames[i]
            IF counts:ContainsKey(tableName)
                IF rejectDuplicates
                    RETURN NULL
                ENDIF
                LOOP
            ENDIF
            VAR rdd := TryGetRdd(tableName)
            counts[tableName] := IIF(rdd != NULL, (LONG)rdd:RecCount, 0)
        NEXT
        RETURN counts

    INTERNAL STATIC METHOD CollectTableRecordCounts(tableNames AS ARRAY) AS Dictionary<STRING, LONG>
        VAR counts := Dictionary<STRING, LONG>{StringComparer.OrdinalIgnoreCase}
        IF tableNames == NULL
            RETURN counts
        ENDIF
        FOR LOCAL i := 1 AS DWORD TO ALen(tableNames)
            VAR tableName := (STRING)tableNames[i]
            IF !counts:ContainsKey(tableName)
                VAR rdd := TryGetRdd(tableName)
                counts[tableName] := IIF(rdd != NULL, (LONG)rdd:RecCount, 0)
            ENDIF
        NEXT
        RETURN counts

    INTERNAL STATIC METHOD IsWorkareaUnfilteredUnordered(rdd AS IRdd) AS LOGIC
        IF rdd == NULL
            RETURN FALSE
        ENDIF
        IF rdd IS Workarea VAR wa .AND. wa:FilterInfo != NULL .AND. wa:FilterInfo:Active
            RETURN FALSE
        ENDIF
        VAR orderObj := rdd:OrderInfo(DBOI_NUMBER, DbOrderInfo{})
        IF orderObj != NULL .AND. Convert.ToInt32(orderObj) != 0
            RETURN FALSE
        ENDIF
        LOCAL filterObj := rdd:Info(DBI_DBFILTER, NULL) AS OBJECT
        RETURN filterObj == NULL .OR. String.IsNullOrWhiteSpace(filterObj:ToString())

    INTERNAL STATIC METHOD Seek(rdd AS IRdd, value AS OBJECT, softSeek AS LOGIC, last AS LOGIC) AS LOGIC
        VAR info := DbSeekInfo{}
        info:Value := value
        info:SoftSeek := softSeek
        info:Last := last
        RETURN rdd:Seek(info)

    INTERNAL STATIC METHOD AppendChecked(rdd AS IRdd, releaseLocks := TRUE AS LOGIC) AS VOID
        RuntimeState.LastRddError := NULL
        IF !rdd:Append(releaseLocks)
            ThrowRddError("DbAppend", rdd:Alias)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD PutValueChecked(rdd AS IRdd, fieldPos AS INT, value AS OBJECT) AS VOID
        RuntimeState.LastRddError := NULL
        IF !rdd:PutValue(fieldPos, value)
            ThrowRddError("FieldPut", rdd:Alias)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD ThrowRddError(operation AS STRING, aliasName AS STRING) AS VOID
        IF RuntimeState.LastRddError IS Exception VAR ex
            THROW ex
        ENDIF
        THROW Error{operation + " failed on work area: " + aliasName}

END CLASS

END NAMESPACE
