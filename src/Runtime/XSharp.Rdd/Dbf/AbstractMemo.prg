//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING System.IO

BEGIN NAMESPACE XSharp.RDD
    INTERNAL ABSTRACT CLASS AbstractMemo INHERIT BaseMemo IMPLEMENTS IMemo
        INTERNAL _oStream   AS XSharp.IO.DbStream
        INTERNAL FileName   AS STRING
        PRIVATE _detachedFile AS STRING
        PROTECT _Shared     AS LOGIC
        PROTECT _ReadOnly   AS LOGIC
        PROTECT _lockScheme AS DbfLocking
        PROTECT _blockSize  AS WORD
        PROTECT _oRdd       AS DBF

        INTERNAL PROPERTY PersistentFile AS STRING GET IIF(SELF:IsOpen, SELF:_oStream:FileStream?:Name, SELF:_detachedFile)
        PROPERTY IsOpen     AS LOGIC GET SELF:_oStream != NULL
        PROPERTY Shared     AS LOGIC GET _Shared
        PROPERTY Encoding   AS Encoding GET SELF:_oRdd:_Encoding
        PROPERTY Extension  AS STRING AUTO GET SET
        OVERRIDE PROPERTY FullPath   AS STRING GET FileName
        VIRTUAL PROPERTY BlockSize 	AS WORD GET SELF:_blockSize SET SELF:_blockSize := value

        /// <inheritdoc />
       CONSTRUCTOR (oRDD AS DBF)
            SUPER(oRDD)
            SELF:_oRdd  := oRDD
            SELF:_Shared := oRDD:Shared
            SELF:_ReadOnly := oRDD:ReadOnly

            /// <inheritdoc />
        OVERRIDE METHOD Flush() AS LOGIC
            IF !SELF:IsOpen
                RETURN FALSE
            ENDIF
            TRY
                SELF:_oStream:Flush()
                RETURN TRUE
            CATCH failure AS IOException
                SELF:_oRdd:_dbfError(failure, ERDD.WRITE, Gencode.EG_WRITE, "AbstractMemo.Flush", FALSE)
                RETURN FALSE
            END TRY

        /// <inheritdoc />
        OVERRIDE METHOD CloseMemFile() AS LOGIC
            // An explicit memo close allows a later reopen. Table teardown has
            // already disposed the DBF and can discard an in-memory memo.
            IF SELF:_oRdd:Stream == NULL .OR. !SELF:_oRdd:Stream:CanRead
                SELF:_detachedFile := NULL
            ELSEIF SELF:IsOpen
                SELF:_detachedFile := SELF:_oRdd:RequireFileStream(SELF:_oStream):Name
            ENDIF
            IF !SELF:IsOpen
                RETURN FALSE
            ENDIF
            TRY
                RETURN SELF:_oStream:SafeClose()
            CATCH ex AS Exception
                SELF:Error(ex, Subcodes.ERDD_CLOSE_MEMO, Gencode.EG_CLOSE, "AbstractMemo.CloseMemFile")
                RETURN FALSE
            FINALLY
                SELF:_oStream := NULL
            END TRY

        OVERRIDE METHOD CreateMemFile(info AS DbOpenInfo) AS LOGIC
            RETURN SELF:OpenStream(info, TRUE)

        OVERRIDE METHOD OpenMemFile(info AS DbOpenInfo) AS LOGIC
            RETURN SELF:OpenStream(info, FALSE)

        PRIVATE METHOD OpenStream(info AS DbOpenInfo, creating AS LOGIC) AS LOGIC
            IF SELF:IsOpen .AND. !SELF:_oStream:IsPersistent
                SELF:_oRdd:_dbfError(ERDD.OPEN_MEMO, Gencode.EG_OPEN, "AbstractMemo.OpenStream", SELF:FileName)
                RETURN FALSE
            ENDIF
            SELF:_Shared := info:Shared
            SELF:_ReadOnly := info:ReadOnly
            // A new memo follows the DBF's initial storage, then grows independently.
            VAR dbf := SELF:_oRdd:Stream
            VAR inMemory := creating .AND. info:CreateTemporary .AND. dbf != NULL .AND. !dbf:IsPersistent
            SELF:FileName := Path.ChangeExtension(IIF(inMemory, dbf:FileName, info:FullName), SELF:Extension)
            IF inMemory
                IF String.Equals(SELF:FileName, dbf:FileName, StringComparison.OrdinalIgnoreCase) .OR. ;
                   System.IO.File.Exists(SELF:FileName) .OR. Directory.Exists(SELF:FileName)
                    SELF:_oRdd:_dbfError(ERDD.CREATE_MEMO, Gencode.EG_CREATE, "AbstractMemo.CreateMemFile", SELF:FileName)
                    RETURN FALSE
                ENDIF
                SELF:_oStream := XSharp.IO.DbStream{SELF:FileName}
                RETURN TRUE
            ENDIF
            VAR handle := IIF(creating, FCreate(SELF:FileName), FOpen(SELF:FileName, info:FileMode))
            IF handle == F_ERROR
                RETURN FALSE
            ENDIF
            TRY
                SELF:_oStream := XSharp.IO.DbStream{handle}
                SELF:FileName := SELF:_oStream:FileName
                RETURN TRUE
            CATCH
                FClose(handle)
                THROW
            END TRY

     METHOD Error(ex AS Exception, iSubCode AS DWORD, iGenCode AS DWORD, strFunction AS STRING) AS VOID
        SELF:_oRdd:_dbfError(ex, iSubCode, iGenCode,strFunction)

    END CLASS
END NAMESPACE

