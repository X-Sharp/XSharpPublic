//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

#pragma options ("az", ON)

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Runtime.InteropServices
USING System.Threading
USING Microsoft.Win32.SafeHandles
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.RDD

    // Cleanup must attempt every resource, including those owned by later tables.
    INTERNAL SEALED CLASS DbCleanup
        PRIVATE _errors AS List<Exception>

        INTERNAL METHOD Add(error AS Exception) AS VOID
            SELF:_errors ??= List<Exception>{}
            SELF:_errors:Add(error)
            RETURN

        INTERNAL METHOD Run(operation AS Action) AS VOID
            TRY
                operation()
            CATCH ex AS Exception
                SELF:Add(ex)
            END TRY
            RETURN

        INTERNAL METHOD Check() AS VOID
            IF SELF:_errors != NULL
                THROW AggregateException{"Database resource cleanup failed.", SELF:_errors}
            ENDIF
            RETURN
    END CLASS

    // Optional per-thread observations for runtime tests and profiling.
    INTERNAL STATIC CLASS DbReadMetrics
        [ThreadStatic];
        INTERNAL STATIC Counts := NULL AS INT[]

        INTERNAL STATIC METHOD Count(index AS INT) AS VOID
            VAR values := Counts
            IF values != NULL
                values[index] += 1
            ENDIF
            RETURN
    END CLASS

    INTERNAL SEALED CLASS DbPublicationGate
        PRIVATE STATIC INITONLY _gates := Dictionary<STRING, WeakReference<DbPublicationGate>>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING, WeakReference<DbPublicationGate>>
        PRIVATE STATIC _registrations AS INT
        PRIVATE _owner AS DataSession
        PRIVATE INITONLY _readers := Dictionary<DataSession, INT>{} AS Dictionary<DataSession, INT>
        INTERNAL PROPERTY Generation AS INT64 AUTO GET PRIVATE SET

        INTERNAL STATIC METHOD ForPath(path AS STRING) AS DbPublicationGate
            BEGIN LOCK _gates
                IF _gates:TryGetValue(path, OUT VAR existing) .AND. existing:TryGetTarget(OUT VAR gate)
                    RETURN gate
                ENDIF
                _registrations += 1
                IF _registrations == 256
                    _registrations := 0
                    VAR expired := List<STRING>{}
                    FOREACH VAR entry IN _gates
                        IF !entry:Value:TryGetTarget(OUT VAR _)
                            expired:Add(entry:Key)
                        ENDIF
                    NEXT
                    FOREACH VAR key IN expired
                        _gates:Remove(key)
                    NEXT
                ENDIF
                VAR created := DbPublicationGate{}
                _gates[path] := WeakReference<DbPublicationGate>{created}
                RETURN created
            END LOCK

        PRIVATE _handle AS SafeFileHandle
        PRIVATE _waiting AS INT

        [DllImport("kernel32.dll", SetLastError := TRUE)];
        PRIVATE STATIC EXTERN METHOD LockFileEx(file AS IntPtr, flags AS DWORD, reserved AS DWORD, low AS DWORD, high AS DWORD, position REF System.Threading.NativeOverlapped) AS LOGIC

        [DllImport("kernel32.dll", SetLastError := TRUE)];
        PRIVATE STATIC EXTERN METHOD UnlockFileEx(file AS IntPtr, reserved AS DWORD, low AS DWORD, high AS DWORD, position REF System.Threading.NativeOverlapped) AS LOGIC

        // Byte 2^48 protects publication. The next byte lets a waiting writer
        // drain a continuous stream of readers without changing native VFP locks.
        PRIVATE STATIC METHOD TryByte(handle AS SafeFileHandle, offset AS INT, exclusive AS LOGIC) AS LOGIC
            VAR position := System.Threading.NativeOverlapped{}
            position:OffsetHigh := 65536
            position:OffsetLow := offset
            IF LockFileEx(handle:DangerousGetHandle(), (DWORD)IIF(exclusive, 3, 1), 0, 1, 0, REF position)
                RETURN TRUE
            ENDIF
            VAR code := Marshal.GetLastWin32Error()
            IF code != 33 // ERROR_LOCK_VIOLATION
                THROW System.ComponentModel.Win32Exception{code}
            ENDIF
            RETURN FALSE

        PRIVATE STATIC METHOD ReleaseByte(handle AS SafeFileHandle, offset AS INT) AS VOID
            VAR position := System.Threading.NativeOverlapped{}
            position:OffsetHigh := 65536
            position:OffsetLow := offset
            IF !UnlockFileEx(handle:DangerousGetHandle(), 0, 1, 0, REF position)
                THROW System.ComponentModel.Win32Exception{Marshal.GetLastWin32Error()}
            ENDIF
            RETURN

        PRIVATE METHOD TryLock(table AS DBFCDX, exclusive AS LOGIC, statement := FALSE AS LOGIC) AS LOGIC
            IF !(table IS DBFVFP VAR fox) .OR. !fox:Shared .OR. fox:DeleteOnClose .OR. ;
                    Environment.OSVersion:Platform != PlatformID.Win32NT
                RETURN TRUE
            ENDIF
            VAR handle := fox:PublicationHandle
            IF !exclusive
                IF statement
                    IF !TryByte(handle, 1, FALSE)
                        RETURN FALSE
                    ENDIF
                    ReleaseByte(handle, 1)
                    DbReadMetrics.Count(3) // intent probe
                ENDIF
                IF SELF:_handle != NULL
                    RETURN TRUE
                ENDIF
            ENDIF
            LOCAL retained := FALSE AS LOGIC
            TRY
                // A derived source can close its work area before the statement ends.
                handle:DangerousAddRef(REF retained)
                IF !TryByte(handle, 0, exclusive)
                    RETURN FALSE
                ENDIF
                DbReadMetrics.Count(1) // data lock
                SELF:_handle := handle
                retained := FALSE
                SELF:Generation += 1
                RETURN TRUE
            FINALLY
                IF retained
                    handle:DangerousRelease()
                ENDIF
            END TRY

        PRIVATE METHOD Unlock() AS VOID
            IF SELF:_handle != NULL
                ReleaseByte(SELF:_handle, 0)
                DbReadMetrics.Count(2) // data unlock
                SELF:_handle:DangerousRelease()
                SELF:_handle := NULL
            ENDIF
            RETURN

        [DllImport("kernel32.dll", SetLastError := TRUE, CharSet := CharSet.Unicode)];
        PRIVATE STATIC EXTERN METHOD GetFileAttributesW(fileName AS STRING) AS DWORD

        PRIVATE _marker AS STRING
        PRIVATE _notice AS EventWaitHandle

        // Open under the publication byte. A publisher signals before creating
        // markers. The signal survives its process while any cached reader exists.
        PRIVATE METHOD Notice() AS EventWaitHandle
            IF SELF:_notice == NULL
                USING VAR hash := System.Security.Cryptography.SHA256.Create()
                VAR key := hash:ComputeHash(System.Text.Encoding.UTF8:GetBytes(SELF:_marker:ToUpperInvariant()))
                VAR name := "Global\XSharp.DbPublication." + BitConverter.ToString(key)
                SELF:_notice := EventWaitHandle{TRUE, EventResetMode.ManualReset, name}
            ENDIF
            RETURN SELF:_notice

        PRIVATE METHOD Pending(table AS DBFCDX) AS LOGIC
            IF !(table IS DBFVFP VAR fox) .OR. fox:DeleteOnClose .OR. Environment.OSVersion:Platform != PlatformID.Win32NT
                RETURN FALSE
            ENDIF
            IF SELF:_marker == NULL
                SELF:_marker := table:FullPath + ".xs-pending"
            ENDIF
            IF fox:ExclusiveRecoveryChecked .OR. DbSchemaChange.Owns(table:FullPath)
                RETURN FALSE
            ENDIF
            TRY
                IF fox:Shared
                    IF SELF:_notice != NULL .AND. !SELF:_notice:WaitOne(0)
                        RETURN FALSE
                    ENDIF
                    TRY
                        SELF:Notice()
                    CATCH AS UnauthorizedAccessException
                        // A reader without event access always consults storage.
                        NOP
                    END TRY
                ENDIF
                IF GetFileAttributesW(SELF:_marker) != UInt32.MaxValue
                    RETURN TRUE
                ENDIF
                VAR code := Marshal.GetLastWin32Error()
                IF code != 2 .AND. code != 3
                    THROW System.ComponentModel.Win32Exception{code}
                ENDIF
                SELF:_notice?:Reset()
                RETURN FALSE
            CATCH
                IF SELF:_readers:Count == 0
                    SELF:Unlock()
                ENDIF
                THROW
            END TRY

        INTERNAL METHOD Enter(session AS DataSession, lease OUT DbPublicationAccess, table AS DBFCDX, synchronous := TRUE AS LOGIC) AS LOGIC
            lease := DbPublicationAccess{}
            VAR scope := DbStatementReads.Current(session)
            IF scope != NULL .AND. scope:Contains(SELF)
                DbReadMetrics.Count(4) // statement reuse
                RETURN TRUE
            ENDIF
            IF synchronous .AND. scope == NULL .AND. DbPublicationAccess.IsActive(SELF, session)
                DbReadMetrics.Count(5) // synchronous reentry
                RETURN TRUE
            ENDIF
            DbReadMetrics.Count(0) // synchronized entry
            BEGIN LOCK SELF
                IF SELF:_owner != NULL
                    RETURN Object.ReferenceEquals(SELF:_owner, session)
                ENDIF
                // Allow nested calls by existing readers while a local publisher drains the table.
                SELF:_readers:TryGetValue(session, OUT VAR depth)
                IF SELF:_waiting > 0 .AND. depth == 0
                    RETURN FALSE
                ENDIF
                IF (depth == 0 .OR. SELF:_handle == NULL) .AND. !SELF:TryLock(table, FALSE, scope != NULL)
                    RETURN FALSE
                ENDIF
                IF depth == 0 .AND. SELF:Pending(table)
                    IF SELF:_readers:Count != 0
                        RETURN FALSE
                    ENDIF
                    SELF:Unlock()
                    IF DbTransactionManager.CleanupPending .OR. DbTransactionManager.CurrentLevel != 0
                        THROW IOException{"Transaction recovery required for " + table:FullPath}
                    ENDIF
                    TRY
                        DbTransactionManager.RecoverTable(table:FullPath)
                    CATCH busy AS IOException WHEN (busy:HResult & 65535) == 32 .OR. (busy:HResult & 65535) == 33
                        RETURN FALSE // another recovery owns the journal or a publication byte
                    END TRY
                    SELF:Generation++
                    IF !SELF:TryLock(table, FALSE, scope != NULL)
                        RETURN FALSE
                    ENDIF
                    IF SELF:Pending(table)
                        SELF:Unlock()
                        RETURN FALSE
                    ENDIF
                ENDIF
                SELF:_readers[session] := depth + 1
                IF scope != NULL .AND. SELF:_handle != NULL
                    scope:Retain(SELF, DbPublicationAccess{SELF, session})
                ELSE
                    lease := DbPublicationAccess{SELF, session, synchronous}
                ENDIF
            END LOCK
            RETURN TRUE

        INTERNAL METHOD OpenAccess(session AS DataSession, path AS STRING, waitForPublication AS LOGIC, table AS DBFCDX) AS DbPublicationAccess
            VAR timer := LockTimer{}
            timer:Start()
            LOCAL lease AS DbPublicationAccess
            BEGIN LOCK SELF
                DO WHILE !SELF:Enter(session, OUT lease, table)
                    IF !waitForPublication .OR. DbStatementReads.Current(session) != NULL
                        THROW RddError{Error{"Table is busy: " + path}, Gencode.EG_LOCK_ERROR, Subcodes.ERDD_WRITE_LOCK}
                    ENDIF
                    DbCommitJournal.Probe("publication.wait", path)
                    timer:TimeOut(path, 0, 0)
                    System.Threading.Monitor.Wait(SELF, 10)
                ENDDO
            END LOCK
            RETURN lease

        INTERNAL METHOD Leave(session AS DataSession) AS VOID
            BEGIN LOCK SELF
                VAR depth := SELF:_readers[session]
                IF depth > 1
                    SELF:_readers[session] := depth - 1
                    RETURN
                ENDIF
                IF SELF:_readers:Count == 1
                    SELF:Unlock()
                    IF SELF:_waiting != 0
                        System.Threading.Monitor.PulseAll(SELF)
                    ENDIF
                ENDIF
                SELF:_readers:Remove(session)
            END LOCK
            RETURN

        INTERNAL METHOD ReserveForCommit(context AS DbCommitContext, session AS DataSession, path AS STRING, table AS DBFCDX) AS VOID
            SELF:Reserve(session, path, table)
            context:OnRelease({ => SELF:Release() })
            IF DbTransactionManager.TransactionDurability .AND. SELF:_marker != NULL
                SELF:Notice():Set()
            ENDIF
            RETURN

        INTERNAL METHOD Reserve(session AS DataSession, path AS STRING, table AS DBFCDX) AS VOID
            VAR timer := LockTimer{}
            timer:Start()
            BEGIN LOCK SELF
                VAR scope := DbStatementReads.Current(session)
                IF scope != NULL .AND. scope:Contains(SELF)
                    THROW RddError{Error{"Active SELECT on " + path}, Gencode.EG_LOCK_ERROR, Subcodes.ERDD_WRITE_LOCK}
                ENDIF
                LOCAL intent := NULL AS SafeFileHandle
                SELF:_waiting += 1
                TRY
                    DO WHILE SELF:_owner != NULL .OR. SELF:_readers:Count != 0 .OR. !SELF:TryLock(table, TRUE)
                        IF intent == NULL .AND. SELF:_owner == NULL .AND. SELF:_readers:Count == 0
                            VAR handle := table:Stream:FileStream:SafeFileHandle
                            IF TryByte(handle, 1, TRUE)
                                intent := handle
                                LOOP
                            ENDIF
                        ENDIF
                        timer:TimeOut(path, 0, 0)
                        System.Threading.Monitor.Wait(SELF, 10)
                    ENDDO
                    IF SELF:Pending(table)
                        SELF:Unlock()
                        THROW IOException{"Transaction recovery required for " + path}
                    ENDIF
                    SELF:_owner := session
                FINALLY
                    SELF:_waiting -= 1
                    IF intent != NULL
                        ReleaseByte(intent, 1)
                    ENDIF
                END TRY
            END LOCK
            RETURN

        INTERNAL METHOD Release() AS VOID
            BEGIN LOCK SELF
                SELF:Unlock()
                SELF:Generation += 1
                SELF:_owner := NULL
                System.Threading.Monitor.PulseAll(SELF)
            END LOCK
            RETURN
    END CLASS

    INTERNAL STRUCTURE DbPublicationAccess IMPLEMENTS IDisposable
        [ThreadStatic];
        PRIVATE STATIC _activeGate AS DbPublicationGate
        [ThreadStatic];
        PRIVATE STATIC _activeSession AS DataSession
        PRIVATE _gate AS DbPublicationGate
        PRIVATE _session AS DataSession
        PRIVATE _previousGate AS DbPublicationGate
        PRIVATE _previousSession AS DataSession
        PRIVATE _local AS LOGIC
        INTERNAL Operation AS IDisposable

        INTERNAL STATIC METHOD IsActive(gate AS DbPublicationGate, session AS DataSession) AS LOGIC
            RETURN Object.ReferenceEquals(_activeGate, gate) .AND. Object.ReferenceEquals(_activeSession, session)

        INTERNAL CONSTRUCTOR(gate AS DbPublicationGate, session AS DataSession, localAccess := FALSE AS LOGIC)
            SELF:_gate := gate
            SELF:_session := session
            SELF:_local := localAccess
            // Statement leases may outlive their work areas and dispose in any order.
            IF localAccess
                SELF:_previousGate := _activeGate
                SELF:_previousSession := _activeSession
                _activeGate := gate
                _activeSession := session
            ENDIF
            RETURN

        PUBLIC METHOD Dispose() AS VOID
            IF SELF:_local
                _activeGate := SELF:_previousGate
                _activeSession := SELF:_previousSession
            ENDIF
            TRY
                SELF:_gate?:Leave(SELF:_session)
            FINALLY
                SELF:Operation?:Dispose()
            END TRY
            RETURN
    END STRUCTURE

    INTERNAL STRUCTURE DbBeforeImage
        INTERNAL Stream AS FileStream
        INTERNAL Offset AS INT64
        INTERNAL Bytes AS BYTE[]
        INTERNAL SpoolOffset AS INT64
        INTERNAL Count AS INT
    END STRUCTURE

    INTERNAL SEALED CLASS DbCommitJournal IMPLEMENTS IDisposable
        [ThreadStatic];
        PRIVATE STATIC StorageFault AS Action<STRING, STRING>

        INTERNAL STATIC METHOD SetStorageFault(callback AS Action<STRING, STRING>) AS VOID
            StorageFault := callback
            RETURN

        INTERNAL STATIC METHOD Probe(operation AS STRING, path AS STRING) AS VOID
            StorageFault?:Invoke(operation, path)
            RETURN

        INTERNAL Context AS DbCommitContext
        PRIVATE INITONLY _entries := List<DbBeforeImage>{} AS List<DbBeforeImage>
        PRIVATE _spool AS FileStream
        PRIVATE INITONLY _lengths := Dictionary<FileStream, INT64>{} AS Dictionary<FileStream, INT64>
        PRIVATE INITONLY _resize := HashSet<FileStream>{} AS HashSet<FileStream>

        INTERNAL METHOD Capture(stream AS FileStream, offset AS INT64, length AS INT64, spool := FALSE AS LOGIC, batch := FALSE AS LOGIC) AS VOID
            Probe("capture", stream:Name)
            VAR currentLength := stream:Length
            IF !SELF:_lengths:ContainsKey(stream)
                SELF:_lengths:Add(stream, currentLength)
            ENDIF
            IF offset + length > currentLength
                SELF:_resize:Add(stream)
            ENDIF
            VAR available := (INT)Math.Max((INT64)0, Math.Min(length, currentLength - offset))
            IF available > 0
                VAR bytes := BYTE[]{available}
                IF !stream:SafeReadAt(offset, bytes, available)
                    THROW IOException{"Could not read transaction before-image: " + stream:Name}
                ENDIF
                SELF:Context:CaptureDurable(stream, offset, bytes, batch)
                VAR entry := DbBeforeImage{} {Stream := stream, Offset := offset, Count := available}
                IF spool
                    IF SELF:_spool == NULL
                        VAR name := Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
                        SELF:_spool := FileStream{name, FileMode.CreateNew, FileAccess.ReadWrite, FileShare.None, 4096, FileOptions.DeleteOnClose}
                    ENDIF
                    Probe("spool", stream:Name)
                    entry:SpoolOffset := SELF:_spool:Length
                    IF !SELF:_spool:SafeWriteAt(entry:SpoolOffset, bytes, available)
                        THROW IOException{"Could not save an index before-image: " + stream:Name}
                    ENDIF
                ELSE
                    entry:Bytes := bytes
                ENDIF
                SELF:_entries:Add(entry)
            ELSE
                SELF:Context:CaptureDurable(stream, offset, NULL, batch)
            ENDIF
            RETURN

        INTERNAL METHOD Restore() AS VOID
            FOR VAR index := SELF:_entries:Count - 1 DOWNTO 0
                VAR entry := SELF:_entries[index]
                Probe("restore", entry:Stream:Name)
                VAR bytes := entry:Bytes
                IF bytes == NULL
                    bytes := BYTE[]{entry:Count}
                    IF !SELF:_spool:SafeReadAt(entry:SpoolOffset, bytes, entry:Count)
                        THROW IOException{"Could not read the saved index before-image: " + entry:Stream:Name}
                    ENDIF
                ENDIF
                IF !entry:Stream:SafeWriteAt(entry:Offset, bytes, entry:Count)
                    THROW IOException{"Could not restore transaction before-image: " + entry:Stream:Name}
                ENDIF
            NEXT
            FOREACH VAR stream IN SELF:_resize
                Probe("truncate", stream:Name)
                stream:SetLength(SELF:_lengths[stream])
            NEXT
            FOREACH VAR stream IN SELF:_lengths:Keys
                stream:Flush(DbTransactionManager.TransactionDurability .OR. RuntimeState.GetValue<LOGIC>(Set.HardCommit))
            NEXT
            RETURN
        PUBLIC METHOD Dispose() AS VOID
            SELF:_spool?.Dispose()
            SELF:_spool := NULL
            RETURN
    END CLASS

END NAMESPACE
