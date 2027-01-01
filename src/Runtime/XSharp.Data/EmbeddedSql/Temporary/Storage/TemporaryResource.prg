//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

// The operator owns its reservation and files. Statement cleanup also covers
// resources retained by the execution and exceptional exits.
INTERNAL SEALED CLASS SqlTemporaryResource IMPLEMENTS IDisposable
    INTERNAL INITONLY Storage AS SqlTemporaryStorage
    PRIVATE _files AS List<SqlTemporaryFile>
    PRIVATE _bytes AS INT64

    INTERNAL CONSTRUCTOR(storage AS SqlTemporaryStorage)
        SELF:Storage := storage
        RETURN

    INTERNAL METHOD Reserve(bytes AS INT64) AS LOGIC
        RETURN bytes >= 0 .AND. bytes <= SELF:Storage:Memory .AND. SELF:Resize(SELF:_bytes + bytes)

    INTERNAL METHOD Resize(bytes AS INT64) AS LOGIC
        IF !SELF:Storage:Resize(SELF:_bytes, bytes)
            RETURN FALSE
        ENDIF
        SELF:_bytes := bytes
        RETURN TRUE

    INTERNAL METHOD CreateFile(bytes AS INT64) AS SqlTemporaryFile
        VAR scratch := SELF:Storage:CreateFile(bytes)
        IF scratch != NULL
            SELF:_files ??= List<SqlTemporaryFile>{}
            SELF:_files:Add(scratch)
        ENDIF
        RETURN scratch

    INTERNAL METHOD Release(scratch AS SqlTemporaryFile) AS VOID
        IF SELF:_files:Remove(scratch)
            SELF:Storage:Release(scratch)
        ENDIF
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        SELF:Resize(0)
        IF SELF:_files != NULL
            FOREACH VAR scratch IN SELF:_files
                SELF:Storage:Release(scratch)
            NEXT
            SELF:_files:Clear()
        ENDIF
        RETURN
END CLASS
END NAMESPACE
