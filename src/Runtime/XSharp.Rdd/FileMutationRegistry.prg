//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq

BEGIN NAMESPACE XSharp.RDD

    INTERNAL INTERFACE IFileMutationObserver
        METHOD BeforeWrite(path AS STRING, stream AS FileStream, position AS INT64, count AS LONG) AS VOID
        METHOD BeforeSetLength(path AS STRING, stream AS FileStream, newLength AS INT64) AS VOID
    END INTERFACE

    INTERNAL INTERFACE IFileRestoreParticipant
        METHOD PrepareFileRestore() AS OBJECT
        METHOD CompleteFileRestore(state AS OBJECT) AS VOID
    END INTERFACE

    /// <summary>
    /// Associates active file observers and storage refresh callbacks with open files.
    /// It contains no transaction policy; DBC transactions register as observers.
    /// </summary>
    INTERNAL STATIC CLASS FileMutationRegistry
        PRIVATE STATIC _sync := OBJECT{} AS OBJECT
        PRIVATE STATIC _streamObservers := Dictionary<FileStream,FileMutationRegistration>{} AS Dictionary<FileStream,FileMutationRegistration>
        PRIVATE STATIC _databaseObservers := Dictionary<STRING,IFileMutationObserver>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING,IFileMutationObserver>
        PRIVATE STATIC _restoreParticipants := Dictionary<STRING,List<IFileRestoreParticipant>>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING,List<IFileRestoreParticipant>>

        INTERNAL STATIC METHOD RegisterStream(stream AS FileStream, observer AS IFileMutationObserver) AS IDisposable
            IF stream == NULL .OR. observer == NULL
                THROW ArgumentNullException{IIF(stream == NULL, nameof(stream), nameof(observer))}
            ENDIF
            VAR path := GetFullPath(stream)
            VAR registration := FileMutationRegistration{1, path, stream, observer, NULL}
            BEGIN LOCK _sync
                IF _streamObservers:ContainsKey(stream)
                    THROW InvalidOperationException{"A file mutation observer is already registered for this stream."}
                ENDIF
                _streamObservers:Add(stream, registration)
            END LOCK
            RETURN registration

        INTERNAL STATIC METHOD RegisterDatabase(databasePath AS STRING, observer AS IFileMutationObserver) AS IDisposable
            VAR path := Path.GetFullPath(databasePath)
            VAR registration := FileMutationRegistration{2, path, NULL, observer, NULL}
            BEGIN LOCK _sync
                IF _databaseObservers:ContainsKey(path)
                    THROW InvalidOperationException{"A DBC transaction is already active for this database."}
                ENDIF
                _databaseObservers:Add(path, observer)
            END LOCK
            RETURN registration

        INTERNAL STATIC METHOD RegisterRestoreParticipant(stream AS FileStream, participant AS IFileRestoreParticipant) AS IDisposable
            IF stream == NULL .OR. participant == NULL
                THROW ArgumentNullException{IIF(stream == NULL, nameof(stream), nameof(participant))}
            ENDIF
            VAR path := GetFullPath(stream)
            VAR registration := FileMutationRegistration{3, path, stream, NULL, participant}
            BEGIN LOCK _sync
                IF !_restoreParticipants:TryGetValue(path, OUT VAR participants)
                    participants := List<IFileRestoreParticipant>{}
                    _restoreParticipants:Add(path, participants)
                ENDIF
                IF participants:Any({item => Object.ReferenceEquals(item, participant)})
                    THROW InvalidOperationException{"A file restore participant is already registered for this stream."}
                ENDIF
                participants:Add(participant)
            END LOCK
            RETURN registration

        INTERNAL STATIC METHOD BeforeWrite(stream AS FileStream, position AS INT64, count AS LONG) AS VOID
            IF stream == NULL .OR. count <= 0
                RETURN
            ENDIF
            LOCAL registration AS FileMutationRegistration
            BEGIN LOCK _sync
                IF !_streamObservers:TryGetValue(stream, OUT registration)
                    RETURN
                ENDIF
            END LOCK
            registration:Observer:BeforeWrite(registration:Path, stream, position, count)
            RETURN

        INTERNAL STATIC METHOD BeforeSequentialWrite(stream AS FileStream, count AS LONG) AS VOID
            IF stream != NULL
                BeforeWrite(stream, stream:Position, count)
            ENDIF
            RETURN

        INTERNAL STATIC METHOD BeforeSetLength(stream AS FileStream, newLength AS INT64) AS VOID
            IF stream == NULL
                RETURN
            ENDIF
            LOCAL registration AS FileMutationRegistration
            BEGIN LOCK _sync
                IF !_streamObservers:TryGetValue(stream, OUT registration)
                    RETURN
                ENDIF
            END LOCK
            registration:Observer:BeforeSetLength(registration:Path, stream, newLength)
            RETURN

        INTERNAL STATIC METHOD IsDatabaseActive(databasePath AS STRING) AS LOGIC
            VAR path := Path.GetFullPath(databasePath)
            BEGIN LOCK _sync
                RETURN _databaseObservers:ContainsKey(path)
            END LOCK

        INTERNAL STATIC METHOD PrepareRestore(paths AS IEnumerable<STRING>) AS List<FileRestoreNotification>
            VAR participants := List<IFileRestoreParticipant>{}
            BEGIN LOCK _sync
                FOREACH VAR path IN paths
                    IF _restoreParticipants:TryGetValue(Path.GetFullPath(path), OUT VAR registered)
                        FOREACH VAR participant IN registered
                            IF !participants:Any({item => Object.ReferenceEquals(item, participant)})
                                participants:Add(participant)
                            ENDIF
                        NEXT
                    ENDIF
                NEXT
            END LOCK

            VAR notifications := List<FileRestoreNotification>{}
            TRY
                FOREACH VAR participant IN participants
                    notifications:Add(FileRestoreNotification{participant, participant:PrepareFileRestore()})
                NEXT
            CATCH
                FOR VAR index := notifications:Count - 1 DOWNTO 0
                    TRY
                        notifications[index]:Participant:CompleteFileRestore(notifications[index]:State)
                    CATCH
                        NOP
                    END TRY
                NEXT
                THROW
            END TRY
            RETURN notifications

        INTERNAL STATIC METHOD CompleteRestore(notifications AS List<FileRestoreNotification>) AS VOID
            LOCAL firstError := NULL AS Exception
            IF notifications == NULL
                RETURN
            ENDIF
            FOREACH VAR notification IN notifications
                TRY
                    notification:Participant:CompleteFileRestore(notification:State)
                CATCH ex AS Exception
                    IF firstError == NULL
                        firstError := ex
                    ENDIF
                END TRY
            NEXT
            IF firstError != NULL
                THROW firstError
            ENDIF
            RETURN

        INTERNAL STATIC METHOD GetFullPath(stream AS FileStream) AS STRING
            IF stream IS XSharp.IO.XsFileStream VAR xsharpStream
                RETURN Path.GetFullPath(xsharpStream:FileName)
            ENDIF
            RETURN Path.GetFullPath(stream:Name)

        INTERNAL STATIC METHOD Unregister(registration AS FileMutationRegistration) AS VOID
            BEGIN LOCK _sync
                SWITCH registration:Kind
                CASE 1
                    IF _streamObservers:TryGetValue(registration:Stream, OUT VAR observer) .AND. Object.ReferenceEquals(observer, registration)
                        _streamObservers:Remove(registration:Stream)
                    ENDIF
                CASE 2
                    IF _databaseObservers:TryGetValue(registration:Path, OUT VAR databaseObserver) .AND. Object.ReferenceEquals(databaseObserver, registration:Observer)
                        _databaseObservers:Remove(registration:Path)
                    ENDIF
                CASE 3
                    IF _restoreParticipants:TryGetValue(registration:Path, OUT VAR participants)
                        FOR VAR index := participants:Count - 1 DOWNTO 0
                            IF Object.ReferenceEquals(participants[index], registration:Participant)
                                participants:RemoveAt(index)
                            ENDIF
                        NEXT
                        IF participants:Count == 0
                            _restoreParticipants:Remove(registration:Path)
                        ENDIF
                    ENDIF
                END SWITCH
            END LOCK
            RETURN
    END CLASS

    INTERNAL SEALED CLASS FileMutationRegistration IMPLEMENTS IDisposable
        INTERNAL PROPERTY Kind AS INT AUTO
        INTERNAL PROPERTY Path AS STRING AUTO
        INTERNAL PROPERTY Stream AS FileStream AUTO
        INTERNAL PROPERTY Observer AS IFileMutationObserver AUTO
        INTERNAL PROPERTY Participant AS IFileRestoreParticipant AUTO
        PRIVATE _disposed AS LOGIC

        INTERNAL CONSTRUCTOR(kind AS INT, path AS STRING, stream AS FileStream, observer AS IFileMutationObserver, participant AS IFileRestoreParticipant)
            SELF:Kind := kind
            SELF:Path := path
            SELF:Stream := stream
            SELF:Observer := observer
            SELF:Participant := participant
            RETURN

        METHOD Dispose() AS VOID
            IF !_disposed
                _disposed := TRUE
                FileMutationRegistry.Unregister(SELF)
            ENDIF
            RETURN
    END CLASS

    INTERNAL SEALED CLASS FileRestoreNotification
        INTERNAL PROPERTY Participant AS IFileRestoreParticipant AUTO
        INTERNAL PROPERTY State AS OBJECT AUTO

        INTERNAL CONSTRUCTOR(participant AS IFileRestoreParticipant, state AS OBJECT)
            SELF:Participant := participant
            SELF:State := state
            RETURN
    END CLASS

END NAMESPACE
