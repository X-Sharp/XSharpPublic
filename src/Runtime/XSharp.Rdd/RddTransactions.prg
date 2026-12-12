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

    INTERNAL SEALED CLASS DbPublicationGate
        PRIVATE STATIC INITONLY _gates := Dictionary<STRING, WeakReference<DbPublicationGate>>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING, WeakReference<DbPublicationGate>>
        PRIVATE STATIC _registrations AS INT
        PRIVATE _owner AS DataSession
        PRIVATE _active AS INT
        INTERNAL PROPERTY Generation AS INT AUTO GET PRIVATE SET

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

        INTERNAL METHOD Enter(session AS DataSession, lease OUT DbPublicationAccess) AS LOGIC
            lease := DbPublicationAccess{}
            BEGIN LOCK SELF
                IF SELF:_owner != NULL
                    RETURN Object.ReferenceEquals(SELF:_owner, session)
                ENDIF
                SELF:_active += 1
                lease := DbPublicationAccess{SELF}
            END LOCK
            RETURN TRUE

        INTERNAL METHOD OpenAccess(session AS DataSession, path AS STRING, waitForPublication AS LOGIC) AS DbPublicationAccess
            VAR timer := LockTimer{}
            timer:Start()
            LOCAL lease AS DbPublicationAccess
            BEGIN LOCK SELF
                DO WHILE !SELF:Enter(session, OUT lease)
                    IF !waitForPublication
                        THROW RddError{Error{"Table is busy: " + path}, Gencode.EG_LOCK_ERROR, Subcodes.ERDD_WRITE_LOCK}
                    ENDIF
                    timer:TimeOut(path, 0, 0)
                    System.Threading.Monitor.Wait(SELF, 10)
                ENDDO
            END LOCK
            RETURN lease

        INTERNAL METHOD Leave() AS VOID
            BEGIN LOCK SELF
                SELF:_active -= 1
                System.Threading.Monitor.PulseAll(SELF)
            END LOCK
            RETURN

        INTERNAL METHOD ReserveForCommit(context AS DbCommitContext, session AS DataSession, path AS STRING) AS VOID
            SELF:Reserve(session, path)
            context:OnRelease({ => SELF:Release() })
            RETURN

        INTERNAL METHOD Reserve(session AS DataSession, path AS STRING) AS VOID
            VAR timer := LockTimer{}
            timer:Start()
            BEGIN LOCK SELF
                DO WHILE SELF:_owner != NULL .OR. SELF:_active != 0
                    timer:TimeOut(path, 0, 0)
                    System.Threading.Monitor.Wait(SELF, 10)
                ENDDO
                SELF:_owner := session
            END LOCK
            RETURN

        INTERNAL METHOD Release() AS VOID
            BEGIN LOCK SELF
                SELF:Generation += 1
                SELF:_owner := NULL
                System.Threading.Monitor.PulseAll(SELF)
            END LOCK
            RETURN
    END CLASS

    INTERNAL STRUCTURE DbPublicationAccess IMPLEMENTS IDisposable
        PRIVATE _gate AS DbPublicationGate

        INTERNAL CONSTRUCTOR(gate AS DbPublicationGate)
            SELF:_gate := gate
            RETURN

        PUBLIC METHOD Dispose() AS VOID
            SELF:_gate?:Leave()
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

        PRIVATE INITONLY _entries := List<DbBeforeImage>{} AS List<DbBeforeImage>
        PRIVATE _spool AS FileStream
        PRIVATE INITONLY _lengths := Dictionary<FileStream, INT64>{} AS Dictionary<FileStream, INT64>
        PRIVATE INITONLY _resize := HashSet<FileStream>{} AS HashSet<FileStream>

        INTERNAL METHOD Capture(stream AS FileStream, offset AS INT64, length AS INT64, spool := FALSE AS LOGIC) AS VOID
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
                stream:Flush(RuntimeState.GetValue<LOGIC>(Set.HardCommit))
            NEXT
            RETURN
        PUBLIC METHOD Dispose() AS VOID
            SELF:_spool?.Dispose()
            SELF:_spool := NULL
            RETURN
    END CLASS

END NAMESPACE
