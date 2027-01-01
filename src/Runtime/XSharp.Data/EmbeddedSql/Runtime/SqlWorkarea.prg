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
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

/// <summary>
/// Saves and restores RuntimeState.CurrentWorkarea across a TRY/FINALLY scope
/// using direct DWORD assignment without CLIPPER dispatch or workarea locks.
/// </summary>
INTERNAL STRUCTURE SqlWorkAreaScope IMPLEMENTS IDisposable
    PRIVATE _session AS DataSession
    PRIVATE _savedArea AS DWORD

    INTERNAL STATIC METHOD Capture() AS SqlWorkAreaScope
        LOCAL scope := SqlWorkAreaScope{} AS SqlWorkAreaScope
        scope:_session := RuntimeState.DataSession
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
        IF SELF:_session != NULL .AND. !Object.ReferenceEquals(RuntimeState.DataSession, SELF:_session)
            RuntimeState.SetDataSession(SELF:_session)
        ENDIF
        IF SELF:_savedArea > 0 .AND. RuntimeState.CurrentWorkarea != SELF:_savedArea
            RuntimeState.CurrentWorkarea := SELF:_savedArea
        ENDIF
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        SELF:Restore()
        RETURN
END STRUCTURE

// Only SQL navigation ignores SET FILTER. A function called by the statement
// can still use ordinary xBase navigation, even on the same work area.
INTERNAL STRUCTURE SqlFilterScope IMPLEMENTS IDisposable
    PRIVATE _filter AS DbFilterInfo

    INTERNAL CONSTRUCTOR(rdd AS IRdd)
        IF rdd IS Workarea VAR area .AND. area:HasActiveFilter .AND. area:FilterInfo:FilterBlock != NULL
            // An exclusive CDX can cache an empty filtered view in the BOF and EOF flags.
            IF area:BoF .AND. area:EoF
                SqlWorkarea.GoToChecked(rdd, 0)
            ENDIF
            SELF:_filter := area:FilterInfo
            SELF:_filter:Active := FALSE
        ENDIF
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        IF SELF:_filter != NULL .AND. SELF:_filter:FilterBlock != NULL
            SELF:_filter:Active := TRUE
        ENDIF
        RETURN
END STRUCTURE

// Capture the original focus before calling a driver. A failed switch can still change it.
INTERNAL STRUCTURE SqlOrderScope
    PRIVATE _rdd AS IRdd
    PRIVATE _savedOrder AS LONG
    PRIVATE _notify AS LOGIC
    PRIVATE _activated AS LOGIC
    PRIVATE _request AS DbOrderInfo

    INTERNAL METHOD TryActivate(rdd AS IRdd, order AS LONG, notify AS LOGIC) AS LOGIC
        SELF:_request := DbOrderInfo{}
        VAR current := SqlWorkarea.CurrentOrder(rdd, SELF:_request)
        IF current == order
            RETURN TRUE
        ENDIF
        SELF:_rdd := rdd
        SELF:_savedOrder := current
        SELF:_notify := notify
        SELF:_activated := SqlWorkarea.TrySetOrder(rdd, order, notify, SELF:_request)
        RETURN SELF:_activated

    INTERNAL METHOD Activate(rdd AS IRdd, order AS LONG, notify AS LOGIC) AS VOID
        IF !SELF:TryActivate(rdd, order, notify)
            THROW RddError{"Set index order failed on work area: " + rdd:Alias}
        ENDIF
        RETURN

    INTERNAL METHOD Restore(readFailure := NULL AS Exception) AS VOID
        TRY
            // Restore a successful silent switch before asking the driver for the order again.
            // Check failed switches and notifying paths first to avoid spurious changes.
            IF SELF:_rdd != NULL .AND. ((SELF:_activated .AND. !SELF:_notify) .OR. ;
               SqlWorkarea.CurrentOrder(SELF:_rdd, SELF:_request) != SELF:_savedOrder)
                SqlWorkarea.SetOrderChecked(SELF:_rdd, SELF:_savedOrder, SELF:_notify, SELF:_request)
            ENDIF
        CATCH failure AS Exception WHEN readFailure != NULL
            THROW AggregateException{readFailure, failure}
        END TRY
        RETURN

    INTERNAL METHOD RestoreProbe(saved AS SqlRecordPosition, readFailure AS Exception) AS VOID
        LOCAL failures := NULL AS List<Exception>
        TRY
            SELF:Restore()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        TRY
            saved:RestoreIfChanged()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        TRY
            saved:Rdd:Found := saved:Found
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        SqlCleanup.ThrowFailures(failures, readFailure, TRUE)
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

    INTERNAL STATIC METHOD IsWorkareaUnfilteredUnordered(rdd AS IRdd) AS LOGIC
        IF rdd == NULL
            RETURN FALSE
        ENDIF
        VAR orderObj := rdd:OrderInfo(DBOI_NUMBER, DbOrderInfo{})
        IF orderObj != NULL .AND. Convert.ToInt32(orderObj) != 0
            RETURN FALSE
        ENDIF
        IF rdd IS Workarea VAR wa
            RETURN !wa:HasActiveFilter
        ENDIF
        LOCAL filterObj := rdd:Info(DBI_DBFILTER, NULL) AS OBJECT
        RETURN filterObj == NULL .OR. String.IsNullOrWhiteSpace(filterObj:ToString())

    INTERNAL STATIC METHOD Seek(rdd AS IRdd, value AS OBJECT, softSeek AS LOGIC, last AS LOGIC) AS LOGIC
        VAR info := DbSeekInfo{}
        info:Value := value
        info:SoftSeek := softSeek
        info:Last := last
        RETURN rdd:Seek(info) .OR. NavigationFailure(rdd, "Seek")

    // Index collectors also run outside embedded SQL, where FALSE requests a scan.
    INTERNAL STATIC METHOD NavigationFailure(rdd AS IRdd, operation AS STRING) AS LOGIC
        IF DbStatementReads.RequiresReadErrors(RuntimeState.DataSession)
            THROW RddError{operation + " failed on work area: " + rdd:Alias}
        ENDIF
        RETURN FALSE

    // A direct probe can switch twice per key. Reuse its request, clearing all
    // driver output before inspecting the current tag or selecting another.
    PRIVATE STATIC METHOD OrderRequest(info AS DbOrderInfo, number := NULL AS OBJECT) AS DbOrderInfo
        info ??= DbOrderInfo{}
        info:Order := number
        info:BagName := NULL
        info:Expression := NULL
        info:AllTags := FALSE
        info:Result := NULL
        RETURN info

    INTERNAL STATIC METHOD GetOrderIntDirect(oRdd AS IRdd, nOrdinal AS DWORD, info := NULL AS DbOrderInfo) AS LONG
        info ??= DbOrderInfo{}
        VAR raw := oRdd:OrderInfo(nOrdinal, info)
        IF raw == NULL .AND. info:Result != NULL
            raw := info:Result
        ENDIF
        IF raw == NULL .OR. raw IS DBNull
            RETURN 0
        ENDIF
        RETURN Convert.ToInt32(raw)

    INTERNAL STATIC METHOD CurrentOrder(rdd AS IRdd, request := NULL AS DbOrderInfo) AS LONG
        RuntimeState.LastRddError := NULL
        VAR number := SqlWorkarea.GetOrderIntDirect(rdd, DBOI_NUMBER, OrderRequest(request))
        IF RuntimeState.LastRddError != NULL
            ThrowRddError("Get index order", rdd:Alias)
        ENDIF
        RETURN number

    // Procedural switches raise OrderChanged. Direct probes must stay silent.
    INTERNAL STATIC METHOD TrySetOrder(rdd AS IRdd, number AS LONG, notify AS LOGIC, ;
        request := NULL AS DbOrderInfo) AS LOGIC
        RuntimeState.LastRddError := NULL
        LOCAL focused AS LOGIC
        IF notify
            USING VAR selected := SqlWorkAreaScope.CaptureAndSelect(rdd:Area)
            IF !Object.ReferenceEquals(RuntimeState.DataSession:CurrentWorkarea, rdd)
                THROW RddError{"Index work area changed: " + rdd:Alias}
            ENDIF
            focused := DbSetOrder(number)
            IF !Object.ReferenceEquals(RuntimeState.DataSession:CurrentWorkarea, rdd)
                THROW RddError{"Index work area changed: " + rdd:Alias}
            ENDIF
        ELSE
            request := OrderRequest(request, number)
            focused := rdd:OrderListFocus(request)
        ENDIF
        IF RuntimeState.LastRddError != NULL
            ThrowRddError("Set index order", rdd:Alias)
        ENDIF
        RETURN focused .AND. CurrentOrder(rdd, request) == number

    INTERNAL STATIC METHOD SetOrderChecked(rdd AS IRdd, number AS LONG, notify := FALSE AS LOGIC, ;
        request := NULL AS DbOrderInfo) AS VOID
        IF !TrySetOrder(rdd, number, notify, request)
            THROW RddError{"Set index order failed on work area: " + rdd:Alias}
        ENDIF
        RETURN

    INTERNAL STATIC PROPERTY LastBufferError AS Error GET RuntimeState.DataSession:LastBufferError

    // Moving off a buffered row can run a rule or submit an edit. Only use
    // errors posted by this movement, preserving the common RDD fallback.
    PRIVATE STATIC METHOD BeginMove(rdd AS IRdd) AS LOGIC
        IF !SqlCommandPolicy.IsCommon .AND. rdd IS IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1
            RuntimeState.LastRddError := NULL
            RETURN TRUE
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD MoveError(buffered AS LOGIC, operation AS STRING, rdd AS IRdd) AS Exception
        IF buffered .AND. RuntimeState.LastRddError IS Exception VAR failure
            RETURN failure
        ENDIF
        RETURN RddError{operation + " failed on work area: " + rdd:Alias}

    INTERNAL STATIC METHOD GoTopChecked(rdd AS IRdd) AS VOID
        USING VAR filter := SqlFilterScope{rdd}
        GoTopFiltered(rdd)
        RETURN

    INTERNAL STATIC METHOD GoBottomChecked(rdd AS IRdd) AS VOID
        USING VAR filter := SqlFilterScope{rdd}
        VAR buffered := BeginMove(rdd)
        IF !rdd:GoBottom()
            THROW MoveError(buffered, "GoBottom", rdd)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD SkipChecked(rdd AS IRdd, count AS INT) AS VOID
        USING VAR filter := SqlFilterScope{rdd}
        SkipFiltered(rdd, count)
        RETURN

    // Position restoration and optimizer-created filters need normal RDD visibility.
    INTERNAL STATIC METHOD GoTopFiltered(rdd AS IRdd) AS VOID
        VAR buffered := BeginMove(rdd)
        IF !rdd:GoTop()
            THROW MoveError(buffered, "GoTop", rdd)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD SkipFiltered(rdd AS IRdd, count AS INT) AS VOID
        VAR buffered := BeginMove(rdd)
        IF !rdd:Skip(count)
            THROW MoveError(buffered, "Skip", rdd)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD GoToChecked(rdd AS IRdd, number AS DWORD) AS VOID
        VAR buffered := BeginMove(rdd)
        IF !rdd:GoTo(number)
            THROW MoveError(buffered, "GoTo", rdd)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD AppendChecked(rdd AS IRdd, releaseLocks := TRUE AS LOGIC, ;
        supplied := NULL AS System.Predicate<INT>) AS VOID
        RuntimeState.LastRddError := NULL
        LOCAL appended AS LOGIC
        IF supplied != NULL .AND. rdd IS Workarea VAR area
            appended := area:AppendWithSuppliedFields(releaseLocks, supplied)
        ELSE
            appended := rdd:Append(releaseLocks)
        ENDIF
        IF !appended
            ThrowRddError("DbAppend", rdd:Alias)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD PutValueChecked(rdd AS IRdd, fieldPos AS INT, value AS OBJECT) AS VOID
        RuntimeState.LastRddError := NULL
        IF !rdd:PutValue(fieldPos, value)
            ThrowRddError("FieldPut", rdd:Alias)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ThrowRddError(operation AS STRING, aliasName AS STRING) AS VOID
        IF RuntimeState.LastRddError IS Exception VAR ex
            THROW ex
        ENDIF
        THROW Error{operation + " failed on work area: " + aliasName}

    INTERNAL STATIC METHOD RestoreRecordPosition(oRdd AS IRdd, savedRecNo AS LONG, ;
        wasBof AS LOGIC, wasEof AS LOGIC) AS VOID
        IF oRdd == NULL
            RETURN
        ENDIF
        IF wasBof .AND. wasEof
            IF oRdd IS Workarea VAR area .AND. area:HasActiveFilter
                // Finish a filtered GoTop at EOF. SkipFilter restores BOF without
                // executing the caller's filter or rescanning a hidden table.
                GoToChecked(oRdd, 0)
                area:Top := TRUE
                IF !oRdd:SkipFilter(1)
                    ThrowRddError("Restore filtered position", oRdd:Alias)
                ENDIF
            ELSE
                GoTopFiltered(oRdd)
            ENDIF
        ELSEIF wasBof
            GoTopFiltered(oRdd)
            SkipFiltered(oRdd, -1)
        ELSEIF wasEof
            GoBottomChecked(oRdd)
            SkipChecked(oRdd, 1)
        ELSE
            GoToChecked(oRdd, (DWORD)savedRecNo)
        ENDIF
        RETURN

    // A failed probe must leave the bitmap planner on the original work area and record.
    INTERNAL STATIC METHOD RunIndexProbe(rdd AS IRdd, work AS Func<LOGIC>, order := 0 AS LONG) AS LOGIC
        USING VAR areaScope := SqlWorkAreaScope.CaptureAndSelect(rdd:Area)
        VAR saved := SqlRecordPosition{rdd}
        VAR focus := SqlOrderScope{}
        LOCAL readFailure := NULL AS Exception
        TRY
            IF order != 0
                focus:Activate(rdd, order, FALSE)
            ENDIF
            RETURN work()
        CATCH failure AS Exception
            readFailure := failure
            THROW
        FINALLY
            focus:RestoreProbe(saved, readFailure)
        END TRY

    INTERNAL STATIC METHOD PositionVisibleRecord(oRdd AS IRdd, recordNumber AS LONG, respectDeleted AS LOGIC) AS LOGIC
        GoToChecked(oRdd, (DWORD)recordNumber)
        RETURN !oRdd:EoF .AND. (!respectDeleted .OR. !oRdd:Deleted)

    INTERNAL STATIC METHOD CollectPhysicalRecords(tableName AS STRING, excludedRecord := 0 AS LONG) AS List<LONG>
        VAR records := List<LONG>{}
        VAR oRdd := GetRddRequired(tableName, "physical record scan")
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        LOCAL recordCount := (LONG)oRdd:RecCount AS LONG
        FOR LOCAL recordNumber := 1 AS LONG TO recordCount
            IF recordNumber != excludedRecord .AND. PositionVisibleRecord(oRdd, recordNumber, respectDeleted)
                records:Add(recordNumber)
            ENDIF
        NEXT
        RETURN records
END CLASS

END NAMESPACE
