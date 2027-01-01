//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING System.Threading
USING SD := System.Diagnostics

/// <summary>The DataSession class contains a list of workareas/cursors</summary>
/// <remarks>This class also manages the life time of all opened datasessions <br/>
/// When it detects that a datasession for a thread is no longer needed (because the thread has stopped)
/// then it will close that datasession and all tables that are opened by it. <br/>
/// At application shutdown it will also close all opened datasessions including private
/// datasessions that could be opened by forms or reports.</remarks>
[SD.DebuggerDisplay("{DebuggerDisplay(),nq}")];
CLASS XSharp.RDD.DataSession INHERIT Workareas
    #region Static Fields
    [SD.DebuggerBrowsable(SD.DebuggerBrowsableState.Collapsed)] ;
    PRIVATE STATIC gnSessionId AS LONG
    [SD.DebuggerBrowsable(SD.DebuggerBrowsableState.Collapsed)] ;
    PRIVATE STATIC sessions    AS List<DataSession>
    [SD.DebuggerBrowsable(SD.DebuggerBrowsableState.Collapsed)] ;
    PROTECTED STATIC timer       AS System.Timers.Timer
    /// <include file="XSharp.Core.Docs.xml" path="doc/DataSession.Sessions/*" />
    PUBLIC STATIC PROPERTY Sessions   AS DataSession[]
        GET
            BEGIN LOCK sessions
                RETURN sessions:ToArray()
            END LOCK
        END GET
    END PROPERTY
    #endregion
    #region Static methods
    STATIC CONSTRUCTOR
        LOCAL domain := AppDomain.CurrentDomain AS AppDomain
        domain:ProcessExit += _CloseSessionsAtProcessExit
        sessions    := List<DataSession>{}
        gnSessionId := 0
        timer       := System.Timers.Timer{5000}
        timer:Elapsed += OnTimer
        timer:AutoReset := TRUE

    /// <include file="XSharp.Core.Docs.xml" path="doc/DataSession.Add/*" />
    STATIC METHOD Add(session as DataSession) AS VOID
        BEGIN LOCK sessions
            sessions:Add(session)
            if sessions:Count > 1
                timer:Enabled   := TRUE
            endif
        END LOCK

     /// <include file="XSharp.Core.Docs.xml" path="doc/DataSession.Close/*" />
     STATIC METHOD Close(session as DataSession) AS VOID
         var old := RuntimeState.SetDataSession(session)
         TRY
             IF session:TransactionSession != NULL
                 session:TransactionSession:Shutdown()
             ELSE
                 session:CloseAll()
             ENDIF
         CATCH ex as Exception
             System.Diagnostics.Debug.WriteLine("Error in CloseOneSession: "+ex:ToString())
         FINALLY
            RuntimeState.SetDataSession(old)
         END TRY
         RETURN

    PROTECTED STATIC METHOD OnTimer(source as OBJECT, e as System.Timers.ElapsedEventArgs) AS VOID
        LOCAL deleted := NULL as List<DataSession>
        //
        // please note that the OnTimer runs on its own thread.
        // when we close a session here then we set the Workareas in the runtimestate
        // for the timer thread !
        //
        BEGIN LOCK sessions
            FOREACH var session in sessions:ToArray()
                IF session:IsSystemSession
                    LOOP
                ENDIF
                SWITCH session:Thread:ThreadState
                CASE ThreadState.Aborted
                CASE ThreadState.Stopped
                    // Close session
                    Close(session)
                    IF session:TransactionSession != NULL .AND. session:TransactionSession:NeedsShutdown
                        LOOP
                    ENDIF
                    if deleted == null
                        deleted := List<DataSession>{}
                    endif
                    deleted:Add(session)
                CASE ThreadState.AbortRequested
                CASE ThreadState.Background
                CASE ThreadState.Running
                CASE ThreadState.StopRequested
                CASE ThreadState.Suspended
                CASE ThreadState.SuspendRequested
                OTHERWISE
                    NOP
                END SWITCH
            NEXT
        END LOCK
        if deleted != null
            BEGIN LOCK sessions
                foreach var session in deleted
                    sessions:Remove(session)
                next
                timer:Enabled := sessions:Count > 1
            END LOCK
        endif

    PRIVATE STATIC METHOD _CloseSessionsAtProcessExit(sender AS OBJECT, e AS EventArgs)  AS VOID
        // This runs at process exit in the GC Thread
        IF sessions != NULL
            BEGIN LOCK sessions
                FOREACH VAR session IN sessions:ToArray()

                    Close(session)
                NEXT
                RuntimeState.SetDataSession(NULL)
                sessions:Clear()
            END LOCK
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ClearActiveDatabaseReference(closedDb AS DbcDatabase) AS VOID
        IF closedDb == NULL_OBJECT
            RETURN
        ENDIF
        BEGIN LOCK sessions
            FOREACH VAR session IN sessions
                IF Object.ReferenceEquals(session:ActiveDatabase, closedDb)
                    session:ActiveDatabase := NULL_OBJECT
                ENDIF
            NEXT
        END LOCK
        VAR current := RuntimeState.DataSession
        IF current != NULL .AND. Object.ReferenceEquals(current:ActiveDatabase, closedDb)
            current:ActiveDatabase := NULL_OBJECT
        ENDIF
        RETURN

    #endregion
    #region Properties
    PRIVATE PROPERTY Thread as Thread AUTO
    PRIVATE _cursorPropDefaults AS Dictionary<CursorProperty, OBJECT>
    PRIVATE _bufferSettings AS Dictionary<XSharp.Set, OBJECT>
    PRIVATE INITONLY _cursorPropLock := OBJECT{} AS OBJECT
    /// <include file="XSharp.Core.Docs.xml" path="doc/DataSession.Id/*" />
    PUBLIC PROPERTY Id   AS INT AUTO GET PRIVATE SET
    /// <include file="XSharp.Core.Docs.xml" path="doc/DataSession.Name/*" />
    PUBLIC PROPERTY Name as STRING AUTO
    INTERNAL PROPERTY IsSystemSession AS LOGIC AUTO
    /// <summary>Currently selected database container for this data session.</summary>
    PUBLIC PROPERTY ActiveDatabase AS DbcDatabase AUTO
    PROTECTED OVERRIDE METHOD CanClose(area AS DWORD) AS LOGIC
        RETURN SELF:TransactionSession == NULL .OR. SELF:TransactionSession:CanClose(area)

    /// <summary>Per-DataSession transaction state.</summary>
    PUBLIC PROPERTY TransactionSession AS DbTransactionSession AUTO

    // Successful reads clear LastRddError. AERROR still needs the last buffered failure.
    INTERNAL PROPERTY LastBufferError AS Error AUTO

    INTERNAL PROPERTY BufferSettings AS Dictionary<XSharp.Set, OBJECT>
        GET
            BEGIN LOCK SELF:_cursorPropLock
                IF SELF:_bufferSettings == NULL
                    VAR settings := Dictionary<XSharp.Set, OBJECT>{3}
                    FOREACH VAR setting IN <XSharp.Set>{Set.MultiLocks, Set.SqlBuffering, Set.AutoIncError}
                        settings:Add(setting, RuntimeStateDefaultValue(setting))
                    NEXT
                    SELF:_bufferSettings := settings
                ENDIF
                RETURN SELF:_bufferSettings
            END LOCK
        END GET
    END PROPERTY

    PUBLIC METHOD TryGetCursorPropertyDefault(prop AS CursorProperty, val OUT OBJECT) AS LOGIC
        BEGIN LOCK SELF:_cursorPropLock
            IF SELF:_cursorPropDefaults != NULL
                RETURN SELF:_cursorPropDefaults:TryGetValue(prop, OUT val)
            ENDIF
        END LOCK
        val := NULL
        RETURN FALSE

    PUBLIC METHOD SetCursorPropertyDefault(prop AS CursorProperty, val AS OBJECT) AS VOID
        BEGIN LOCK SELF:_cursorPropLock
            IF SELF:_cursorPropDefaults == NULL
                SELF:_cursorPropDefaults := Dictionary<CursorProperty, OBJECT>{}
            ENDIF
            SELF:_cursorPropDefaults[prop] := val
        END LOCK
        RETURN
    #endregion
    /// <include file="XSharp.Core.Docs.xml" path="doc/DataSession.ctor/*" />
    PUBLIC CONSTRUCTOR(cName as STRING)
        SUPER()
        SELF:Name   := cName
        SELF:Id     := ++gnSessionId
        SELF:Thread := Thread.CurrentThread
        DataSession.Add(SELF)

    /// <include file="XSharp.Core.Docs.xml" path="doc/DataSession.ctor_2/*" />
    PUBLIC CONSTRUCTOR(nId AS LONG, cName as STRING)
        SUPER()
        SELF:Name   := cName
        SELF:Id     := nId
        IF nId > gnSessionId
            gnSessionId := nId
        ENDIF
        SELF:Thread := Thread.CurrentThread
        DataSession.Add(SELF)
    INTERNAL METHOD DebuggerDisplay() AS STRING
        IF Name:IndexOf("DataSession", StringComparison.OrdinalIgnoreCase) >= 0
            return i"{Name} Id: {Id}"
        else
            return i"DataSession {Name} Id: {Id}"
        endif

END CLASS
