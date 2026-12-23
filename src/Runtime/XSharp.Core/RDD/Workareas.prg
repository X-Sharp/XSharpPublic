//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using System.Collections.Generic
using System.Collections.Concurrent
using System.Diagnostics
USING System.Linq
#undef AUTOCLOSETIMER
#translate IsValidArea (<nArea>) => (<nArea> > 0 .and. <nArea> <= MaxWorkareas)

/// <include file="XSharp.Core.Docs.xml" path="doc/Workareas/*" />
ABSTRACT CLASS XSharp.RDD.Workareas
    // Not static because every thread can have its own Workareas structure
    #region Constants
    [DebuggerBrowsable(DebuggerBrowsableState.Never)];
    PUBLIC CONST MaxWorkareas := 4096 AS DWORD
    #endregion
    // This is a table across threads that has all the RDDs and Workareas
    static protected _AllRDDs   as ConcurrentDictionary<IRdd, Workareas>
#ifdef AUTOCLOSETIMER
    STATIC PRIVATE _oTimer       as System.Threading.Timer

    STATIC METHOD Timer_Tick(state as Object) AS VOID
        LOCAL aToClose := NULL as IList<IRdd>
        BEGIN LOCK _AllRDDs
            FOREACH var oRDD in _AllRDDs:Keys
                IF oRDD IS IClosedRDD var oClosed
                    LOCAL lRemove := oClosed:Closed AS LOGIC
                    IF ! lRemove
                        LOCAL areas := _AllRDDs[oRDD] as Workareas
                        IF ! areas:Thread:IsAlive
                            lRemove := TRUE
                            oRDD:Close()
                        ENDIF
                    ENDIF
                    IF lRemove
                        if aToClose = NULL
                            aToClose := List<IRdd>{}
                        ENDIF
                        aToClose:Add(oRDD)
                    ENDIF
                ENDIF
            NEXT
        END LOCK
        IF aToClose != NULL
            FOREACH VAR oRDD in aToClose
                _CloseArea(oRDD)
            NEXT
        ENDIF
#endif
    STATIC CONSTRUCTOR()
        _AllRDDs  := ConcurrentDictionary<IRdd, Workareas>{}
#ifdef AUTOCLOSETIMER
    // every 30 seconds we do some cleanup for dangling RDD objects
        _oTimer   := System.Threading.Timer{Timer_Tick,NULL, 0, 30_000}
#endif

    RETURN

    /// <exclude />
    STATIC METHOD _Add(oRDD AS IRdd, oWA AS Workareas) AS VOID
        BEGIN LOCK _AllRDDs
            IF _AllRDDs:ContainsKey(oRDD)
                // this can happen when a RDD was created in a backgroundthread
                // and is moved to the main thread for example
                _AllRDDs[oRDD] := oWA
            ELSE
                _AllRDDs:TryAdd(oRDD, oWA)
            ENDIF
        END LOCK
        RETURN

    STATIC METHOD _Remove(oRDD AS IRdd) AS LOGIC
        begin lock _AllRDDs
            if _AllRDDs:ContainsKey(oRDD)
                _AllRDDs:TryRemove(oRDD, out null)
                return true
            endif
        end lock
        return false

    STATIC METHOD _FindRDD (oRDD AS IRdd, oWa OUT Workareas) AS LOGIC
        begin lock _AllRDDs
        return _AllRDDs:TryGetValue(oRDD, out oWa)
        end lock

    static method _CloseArea(oRDD as IRdd) as logic
        LOCAL oWa  AS Workareas
        IF Workareas._FindRDD(oRDD, OUT oWa)
            RETURN oWa:CloseArea(oRDD:Area)
        ENDIF
        RETURN FALSE

        #region Fields
        PRIVATE Aliases            AS ConcurrentDictionary<STRING, DWORD>	// 1 based area numbers !
        PRIVATE RDDs	           AS ConcurrentDictionary<DWORD, IRdd>
        [DebuggerBrowsable(DebuggerBrowsableState.Never)];
        PRIVATE iCurrentWorkarea    AS DWORD
        PRIVATE WorkareaStack       AS Stack<DWORD>
#ifdef AUTOCLOSETIMER
        PRIVATE Thread              AS System.Threading.Thread
#endif
        // xbase++ has a cargo slot per Workarea
        PRIVATE cargo    := ConcurrentDictionary<DWORD, OBJECT>{} AS ConcurrentDictionary<DWORD, OBJECT>      // 1 based area number and value

        INTERNAL METHOD PushCurrentWorkarea(dwNew AS DWORD) AS VOID
            WorkareaStack:Push(iCurrentWorkarea)
            iCurrentWorkarea := dwNew

        INTERNAL METHOD PopCurrentWorkarea() AS DWORD
            IF WorkareaStack:Count > 0
                iCurrentWorkarea := WorkareaStack:Pop()
                RETURN iCurrentWorkarea
            ENDIF
            RETURN 0
        INTERNAL PROPERTY OpenRDDs AS ConcurrentDictionary<DWORD, IRdd> GET RDDs
        PUBLIC PROPERTY OpenAliases AS IDictionary<STRING, DWORD> GET Aliases
    #endregion
    /// <exclude />
    CONSTRUCTOR()
        Aliases 			:= ConcurrentDictionary<STRING, DWORD>{ StringComparer.OrdinalIgnoreCase}
        RDDs				:= ConcurrentDictionary<DWORD, IRdd>{}
        iCurrentWorkarea	:= 1
        WorkareaStack       := Stack<DWORD>{}
#ifdef AUTOCLOSETIMER
        Thread              := System.Threading.Thread.CurrentThread
#endif

    PROTECTED VIRTUAL METHOD CanClose(area AS DWORD) AS LOGIC
        RETURN TRUE

    // A conflicting ambient scope must fail before removing or moving an alias.
    PRIVATE METHOD TryBeginAreaChange(operation OUT IDisposable) AS LOGIC
        operation := NULL
        IF SELF IS DataSession VAR owner .AND. owner:TransactionSession != NULL
            TRY
                operation := owner:TransactionSession:BeginRddOperation()
            CATCH failure AS Exception
                RuntimeState.LastRddError := failure
                RETURN FALSE
            END TRY
        ENDIF
        RETURN TRUE

    /// <include file="XSharp.Core.Docs.xml" path="doc/Workareas.CloseAll/*" />
    PUBLIC METHOD CloseAll() AS LOGIC
        IF !SELF:TryBeginAreaChange(OUT VAR guard)
            RETURN FALSE
        ENDIF
        USING VAR operation := guard
        IF !SELF:CanClose(0)
            RETURN FALSE
        ENDIF
        LOCAL lResult := TRUE AS LOGIC
        // Please note that this returns TRUE when no areas are open, unlike DbCloseArea()
        // which returns FALSE when the area involved is not open
        BEGIN LOCK RDDs
            RuntimeState.LastRddError := NULL
            FOREACH VAR element IN Aliases
                VAR nArea := element:Value
                IF RDDs:TryGetValue(nArea, OUT VAR oRdd) .AND. oRdd != NULL
                    TRY
                        IF ! oRdd:Close()
                            lResult := FALSE
                        ENDIF
                    CATCH e AS Exception
                        lResult := FALSE
                        RuntimeState.LastRddError  := e
                    END TRY
                ENDIF
            NEXT
            RDDs:Clear()
            Aliases:Clear()
            cargo:Clear()
            iCurrentWorkarea := 1
        END LOCK
        RETURN lResult

    /// <include file="XSharp.Core.Docs.xml" path="doc/Workareas.CommitAll/*" />
    PUBLIC METHOD CommitAll() AS LOGIC
        LOCAL lResult := TRUE AS LOGIC
        BEGIN LOCK RDDs
            RuntimeState.LastRddError  := NULL
            FOREACH VAR pair IN RDDs
                IF pair:Value != NULL
                    VAR oRdd := pair:Value
                    TRY
                        lResult := lResult .AND. oRdd:Flush()
                    CATCH e AS Exception
                        lResult := FALSE
                        RuntimeState.LastRddError  := e
                    END TRY
                ENDIF
            NEXT
        END LOCK
        RETURN lResult

    /// <include file="XSharp.Core.Docs.xml" path="doc/Workareas.CloseArea/*" />
    PUBLIC METHOD CloseArea( nArea AS DWORD) AS LOGIC
        IF !SELF:TryBeginAreaChange(OUT VAR guard)
            RETURN FALSE
        ENDIF
        USING VAR operation := guard
        IF !SELF:CanClose(nArea)
            RETURN FALSE
        ENDIF
        LOCAL lResult := FALSE AS LOGIC
        IF IsValidArea(nArea)
            BEGIN LOCK RDDs
                //RuntimeState.LastRddError  := NULL
                IF RDDs:TryGetValue(nArea, out var oRdd)
                    IF oRdd != NULL_OBJECT
                        TRY
                            lResult := oRdd:Close()
                            Aliases:TryRemove(oRdd:Alias, out null)
                            // Remove from Global Thread-Wide list
                            Workareas._Remove(oRdd)
                        CATCH e AS Exception
                            lResult			:= FALSE
                            RuntimeState.LastRddError 	:= e
                        END TRY
                    ENDIF
                    RDDs:TryRemove(nArea, out null)
                ELSE
                    lResult        := FALSE
                ENDIF

                SELF:SetCargo(nArea, NULL)
            END LOCK
        ENDIF
        RETURN lResult

    /// <include file="XSharp.Core.Docs.xml" path="doc/Workareas.CloseArea_2/*" />
    PUBLIC METHOD CloseArea(oRDD AS IRdd) AS LOGIC
        // This can be called from any thread and will close the RDD
        // in the right Workarea even if that area is from another thread
        RETURN Workareas._CloseArea(oRDD)

    /// <include file="XSharp.Core.Docs.xml" path="doc/Workareas.FindAlias/*" />
    PUBLIC METHOD FindAlias(sAlias AS STRING) AS DWORD
        BEGIN LOCK RDDs
            IF !String.IsNullOrEmpty(sAlias)
                if Aliases != null .and. Aliases:TryGetValue(sAlias, out var area)
                    return area
                ENDIF
            ENDIF
        END LOCK
        RETURN 0

    /// <include file="XSharp.Core.Docs.xml" path="doc/Workareas.FindEmptyArea/*" />
    PUBLIC METHOD FindEmptyArea(fromStart AS LOGIC) AS DWORD
        LOCAL i AS DWORD
        BEGIN LOCK RDDs
            IF fromStart
                FOR i := 1 TO MaxWorkareas
                    IF ! RDDs:ContainsKey(i)
                        RETURN i
                    ENDIF
                NEXT
            ELSE
                FOR i := MaxWorkareas DOWNTO 1
                    IF ! RDDs:ContainsKey(i)
                        RETURN i
                    ENDIF
                NEXT
            ENDIF
        END LOCK
        RETURN 0

    /// <include file="XSharp.Core.Docs.xml" path="doc/Workareas.GetAlias/*" />
    PUBLIC METHOD GetAlias( nArea AS DWORD) AS STRING
        IF ISVALIDAREA(nArea)
            BEGIN LOCK RDDs
                if RDDs:TryGetValue(nArea, out var rdd) .and. rdd != null
                    return rdd:Alias
                ENDIF
            END LOCK
        ENDIF
        RETURN String.Empty

    /// <include file="XSharp.Core.Docs.xml" path="doc/Workareas.GetRDD/*" />
    PUBLIC METHOD GetRDD( nArea AS DWORD) AS IRdd
        IF IsValidArea(nArea)
            BEGIN LOCK RDDs
                IF RDDs:TryGetValue(nArea, out var oRDD)
                    RETURN oRDD
                ENDIF
            END LOCK
        ENDIF
        RETURN NULL

    /// <include file="XSharp.Core.Docs.xml" path="doc/Workareas.SetArea/*" />
    PUBLIC METHOD SetArea( nArea AS DWORD, oRDD AS IRdd) AS LOGIC
        // sAlias and oRdd may be empty (when clearing the RDD)
        IF IsValidArea(nArea)
            oRDD:Area := nArea
            VAR sAlias := oRDD:Alias
            IF ! String.IsNullOrEmpty(sAlias)
                sAlias := sAlias:ToUpperInvariant()
            ENDIF
            if Aliases:TryGetValue(sAlias, out var nFoundArea) .and. nFoundArea != nArea
                RETURN FALSE
            ENDIF
            BEGIN LOCK RDDs
                if RDDs:TryGetValue(nArea, out var rdd) .and. rdd != null
                    Workareas._Remove(rdd)
                ENDIF
                RDDs[ nArea] 	:= oRDD
                IF ! Aliases:ContainsKey(sAlias)
                    Aliases:TryAdd(sAlias, nArea)
                ENDIF
                SELF:SetCargo(nArea, NULL)
                Workareas._Add(oRDD, SELF)
            END LOCK
            RETURN TRUE
        ENDIF
        RETURN FALSE

    /// <summary>Move an open RDD and its cargo to a vacant area and an unused alias in this session.</summary>
    PUBLIC METHOD MoveArea(rdd AS IRdd, newArea AS DWORD, newAlias AS STRING) AS LOGIC
        IF rdd == NULL .OR. System.String.IsNullOrWhiteSpace(newAlias) .OR. !IsValidArea(newArea)
            RETURN FALSE
        ENDIF
        IF !SELF:TryBeginAreaChange(OUT VAR guard)
            RETURN FALSE
        ENDIF
        USING VAR operation := guard
        newAlias := newAlias:ToUpperInvariant()
        VAR driver := IIF(rdd IS WrapperRDD, rdd:Info(DBI_RDD_OBJECT, NULL), rdd)
        BEGIN LOCK RDDs
            VAR oldArea := rdd:Area
            VAR oldAlias := rdd:Alias
            IF !RDDs:TryGetValue(oldArea, OUT VAR current) .OR. !Object.ReferenceEquals(current, rdd) .OR. ;
               !Workareas._FindRDD(rdd, OUT VAR owner) .OR. !Object.ReferenceEquals(owner, SELF) .OR. ;
               (driver IS IClosedRDD VAR state .AND. state:Closed) .OR. ;
               String.IsNullOrEmpty(oldAlias) .OR. !Aliases:TryGetValue(oldAlias, OUT VAR registered) .OR. ;
               registered != oldArea .OR. RDDs:ContainsKey(newArea) .OR. Aliases:ContainsKey(newAlias)
                RETURN FALSE
            ENDIF

            // The global RDD registration already points at this session.
            rdd:Area := newArea
            rdd:Alias := newAlias
            IF driver IS Workarea VAR area .AND. area:OpenInfo != NULL
                area:OpenInfo:Workarea := newArea
                area:OpenInfo:Alias := newAlias
            ENDIF
            RDDs:TryRemove(oldArea, OUT NULL)
            Aliases:TryRemove(oldAlias, OUT NULL)
            RDDs[newArea] := rdd
            Aliases[newAlias] := newArea
            cargo:TryRemove(oldArea, OUT VAR value)
            SELF:SetCargo(newArea, value)
            IF iCurrentWorkarea == oldArea
                iCurrentWorkarea := newArea
            ENDIF
        END LOCK
        RETURN TRUE

    /// <include file="XSharp.Core.Docs.xml" path="doc/Workareas.UnLockAll/*" />
    PUBLIC METHOD UnLockAll() AS LOGIC
        LOCAL lResult := TRUE AS LOGIC
        BEGIN LOCK RDDs
            RuntimeState.LastRddError := NULL
            FOREACH VAR pair IN RDDs
                IF pair:Value  != NULL
                    TRY
                            VAR oRdd := pair:Value
                        lResult := lResult .AND. oRdd:UnLock(0)
                    CATCH e AS Exception
                        RuntimeState.LastRddError := e
                    END TRY
                ENDIF
            NEXT
        END LOCK
        RETURN lResult

    /// <include file="XSharp.Core.Docs.xml" path="doc/Workareas.CurrentWorkareaNO/*" />
    PUBLIC PROPERTY CurrentWorkareaNO AS DWORD GET iCurrentWorkarea SET iCurrentWorkarea := VALUE

    /// <include file="XSharp.Core.Docs.xml" path="doc/Workareas.CurrentWorkarea/*" />
    PUBLIC PROPERTY CurrentWorkarea AS IRdd
        GET
            LOCAL  nArea AS DWORD
            nArea := iCurrentWorkarea
            IF IsValidArea(nArea)
                BEGIN LOCK RDDs
                    if RDDs:TryGetValue(nArea, out var rdd)
                        return rdd
                    ENDIF
                END LOCK
            ENDIF
            RETURN NULL
        END GET
    END PROPERTY


    PUBLIC METHOD GetCargo(nArea AS DWORD) AS OBJECT
        IF IsValidArea(nArea)
            if self:cargo:TryGetValue(nArea, out var result)
                return result
            ENDIF
        ENDIF
        RETURN NULL

    PUBLIC METHOD SetCargo(nArea AS DWORD, newCargo AS OBJECT) AS VOID
        IF IsValidArea(nArea)
            IF newCargo == NULL
                if self:cargo:ContainsKey(nArea)
                    self:cargo:TryRemove(nArea, out null)
                endif
            ELSE
                SELF:cargo[nArea] := newCargo
            ENDIF
        ENDIF
        RETURN

END CLASS
