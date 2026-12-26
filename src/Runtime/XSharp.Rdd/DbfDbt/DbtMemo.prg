// AbstractMemo.prg
// Created by    : robert
// Creation Date : 4/1/2020 10:21:25 AM
// Created for   :
// WorkStation   : ARTEMIS


USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING System.IO

BEGIN NAMESPACE XSharp.RDD
    // See https://www.clicketyclick.dk/databases/xbase/format/dbt.html#DBT_STRUCT/
    /// <include file="XSharp.RDD.Docs.xml" path="doc/DBTMemo/*" />
    INTERNAL CLASS DBTMemo INHERIT AbstractMemo IMPLEMENTS IMemo

        STATIC PROPERTY DefExt AS STRING AUTO
        STATIC CONSTRUCTOR
            DefExt := DBT_MEMOEXT

        INTERNAL CONST HeaderSize := 512 AS LONG

        CONSTRUCTOR (oRDD AS DBF)
            SUPER(oRDD)
            SELF:_oRdd := oRDD

        VIRTUAL PROTECTED METHOD _initContext() AS VOID
            SELF:_blockSize := DBT_DEFBLOCKSIZE
            SELF:_lockScheme:Initialize( DbfLockingModel.Clipper52 )

            /// <inheritdoc />
        OVERRIDE METHOD GetValue(nFldPos AS INT) AS OBJECT
            VAR blockNbr := SELF:_oRdd:_getMemoBlockNumber(nFldPos)
            VAR length := SELF:ReadMemoLength(blockNbr)
            IF length == 0
                RETURN NULL
            ENDIF
            VAR data := BYTE[]{length}
            IF !_oStream:SafeReadAt((INT64)blockNbr * SELF:BlockSize, data, length)
                SELF:Error(FException(), ERDD.READ, Gencode.EG_READ, "DBTMemo.GetValue")
            ENDIF
            RETURN data

            /// <inheritdoc />
        OVERRIDE METHOD GetValueFile(nFldPos AS INT, fileName AS STRING) AS LOGIC
            THROW NotImplementedException{}

            /// <inheritdoc />
        OVERRIDE METHOD GetValueLength(nFldPos AS INT) AS INT
            RETURN SELF:_getValueLength( nFldPos )

        VIRTUAL PROTECTED METHOD _getValueLength(nFldPos AS INT) AS INT
            RETURN SELF:ReadMemoLength(SELF:_oRdd:_getMemoBlockNumber(nFldPos))

        PRIVATE METHOD ReadMemoLength(blockNbr AS INT, forWrite := FALSE AS LOGIC) AS INT
            IF blockNbr == 0
                RETURN 0
            ENDIF
            VAR offset := (INT64)blockNbr * SELF:BlockSize
            IF blockNbr < 0 .OR. !SELF:IsOpen .OR. !_oStream:SafeSetPos(offset)
                SELF:Error(FException(), ERDD.READ, Gencode.EG_READ, "DBTMemo.GetValueLength")
                RETURN 0
            ENDIF
            VAR buffer := BYTE[]{SELF:BlockSize}
            LOCAL length := 0 AS INT
            // The stream may still have buffered bytes beyond a truncated file.
            VAR remaining := _oStream:Length - offset
            DO WHILE remaining > 0
                VAR requested := (INT)Math.Min(remaining, (INT64)buffer:Length)
                IF !_oStream:SafeRead(buffer, requested, OUT VAR count) .OR. count <= 0
                    EXIT
                ENDIF
                VAR endPos := Array.IndexOf<BYTE>(buffer, 0x1A, 0, count)
                IF length > Int32.MaxValue - count
                    EXIT
                ENDIF
                IF endPos >= 0
                    RETURN length + endPos
                ENDIF
                length += count
                remaining -= count
            ENDDO
            // Classic DBT accepts a final memo ending at EOF. Never reuse an unterminated block.
            IF remaining == 0 .AND. length > 0 .AND. !forWrite .AND. !SELF:_oRdd:CheckedMemoAccess()
                RETURN length
            ENDIF
            SELF:Error(FException(), ERDD.READ, Gencode.EG_READ, "DBTMemo.GetValueLength")
            RETURN 0

            /// <inheritdoc />
        OVERRIDE METHOD PutValue(nFldPos AS INT, oValue AS OBJECT) AS LOGIC
            LOCAL objType AS System.Type
            LOCAL objTypeCode AS System.TypeCode
            LOCAL str := NULL AS STRING
            LOCAL memoBlock AS BYTE[]
            LOCAL isOk := FALSE AS LOGIC
            LOCAL locked := FALSE AS LOGIC
            //
            IF !SELF:IsOpen
                RETURN FALSE
            ENDIF
            IF !_oRdd:_CheckReadOnlyWrite()
                RETURN FALSE
            ENDIF
            //
            objType := oValue:GetType()
            objTypeCode := Type.GetTypeCode( objType )
            //
            LOCAL nLen as LONG
            IF ( objTypeCode == TypeCode.Char )
                str := STRING{ (CHAR)oValue, 1 }
                nLen := 1
            ELSEIF ( objTypeCode == TypeCode.String )
                str := (STRING) oValue
                nLen := str:Length
            ENDIF
            // Not a Char, Not a String
            IF ( str == NULL )
                memoBlock := (BYTE[])oValue
                nLen := memoBlock:Length
            ELSE
                memoBlock := BYTE[]{str:Length*2} // allow for multi byte characters
                nLen := _oRdd:_GetBytes(str, memoBlock, 0, memoBlock:Length)
                if nLen != memoBlock:Length
                    Array.Resize(REF memoBlock, nLen)
                endif
            ENDIF
            // DBT has no escape for its end marker. Preserve legacy non-SQL writes.
            IF DbStatementReads.RequiresReadErrors(RuntimeState.DataSession) .AND. Array.IndexOf<BYTE>(memoBlock, 0x1A) >= 0
                SELF:_oRdd:_dbfError(ERDD.WRITE, Gencode.EG_WRITE, "DBTMemo.PutValue", "Cannot store CHR(26) in a DBT memo")
                RETURN FALSE
            ENDIF
            VAR blockNbr := SELF:_oRdd:_getMemoBlockNumber(nFldPos)
            VAR blockLen := SELF:ReadMemoLength(blockNbr, TRUE)
            VAR allocate := blockLen == 0 .OR. nLen / SELF:BlockSize > blockLen / SELF:BlockSize
            IF allocate .AND. SELF:Shared
                locked := _oStream:TryMemoLock(SELF:_lockScheme:Offset, FALSE, OUT VAR lockFailure)
                IF !locked
                    SELF:Error(lockFailure, Subcodes.ERDD_INIT_LOCK, Gencode.EG_LOCK_ERROR, "DBTMemo.PutValue")
                    RETURN FALSE
                ENDIF
            ENDIF
            TRY
                IF allocate
                    // A seek followed by a write zero-fills the gap before the next aligned block.
                    blockNbr := (INT)((_oStream:Length + SELF:BlockSize - 1) / SELF:BlockSize)
                ENDIF
                VAR offset := (INT64)blockNbr * SELF:BlockSize
                isOk := _oStream:SafeWriteAt(offset, memoBlock, nLen) .AND. _oStream:SafeWriteByte(0x1A)
                IF isOk .AND. allocate
                    VAR nextBlock := blockNbr + nLen / SELF:BlockSize + 1
                    isOk := _oStream:SafeWriteAt(0, BitConverter.GetBytes((INT)nextBlock), SIZEOF(INT))
                ENDIF
                IF !isOk
                    SELF:Error(FException(), ERDD.WRITE, Gencode.EG_WRITE, "DBTMemo.PutValue")
                ELSE
                    isOk := SELF:Flush()
                ENDIF
            CATCH failure AS IOException
                isOk := FALSE
                SELF:Error(failure, ERDD.WRITE, Gencode.EG_WRITE, "DBTMemo.PutValue")
            FINALLY
                IF locked .AND. !_oStream:SafeUnlock(SELF:_lockScheme:Offset, 1) .AND. isOk
                    isOk := FALSE
                    SELF:Error(FException(), Subcodes.ERDD_UNLOCKED, Gencode.EG_UNLOCKED, "DBTMemo.PutValue")
                ENDIF
            END TRY
            IF isOk
                SELF:LastWrittenBlockNumber := blockNbr
            ENDIF
            RETURN isOk

            /// <inheritdoc />
        OVERRIDE METHOD PutValueFile(nFldPos AS INT, fileName AS STRING) AS LOGIC
            THROW NotImplementedException{}

        /// <include file="XSharp.RDD.Docs.xml" path="doc/DBTMemo._GetExtension/*" />
        PRIVATE METHOD _GetExtension() AS STRING
            VAR cExt := RuntimeState.GetValue<STRING>(Set.MemoExt)
            IF ! String.IsNullOrEmpty(cExt)
                IF ! cExt.StartsWith(".")
                    cExt := "."+cExt
                    RuntimeState.SetValue(Set.MemoExt, cExt)
                ENDIF
                RETURN cExt
            ENDIF
            RETURN DefExt

            /// <inheritdoc />
        OVERRIDE METHOD CreateMemFile(info AS DbOpenInfo) AS LOGIC
            LOCAL isOk      AS LOGIC
            SELF:Extension := SELF:_GetExtension()
            isOk := SUPER:CreateMemFile(info)
            IF isOk

                // Per default, Header Block Size if 512
                LOCAL memoHeader AS BYTE[]
                LOCAL nextBlock AS LONG
                //
                memoHeader := BYTE[]{ DBTMemo.HeaderSize }
                nextBlock := 1
                Array.Copy(BitConverter.GetBytes(nextBlock),0, memoHeader, 0, SIZEOF(LONG))
                //
                IF !_oStream:SafeWrite(memoHeader, memoHeader:Length)
                    SELF:Error(FException(), ERDD.CREATE_MEMO, Gencode.EG_WRITE, "DBTMemo.CreateMemFile")
                    RETURN FALSE
                ENDIF
                //
                SELF:_initContext()
            ELSE
                SELF:Error( FException(), ERDD.CREATE_MEMO, XSharp.Gencode.EG_CREATE ,"DBTMemo.CreateMemFile")
            ENDIF
            //
            RETURN isOk

            /// <inheritdoc />
        OVERRIDE METHOD OpenMemFile(info AS DbOpenInfo ) AS LOGIC
            LOCAL isOk AS LOGIC
            SELF:Extension  := SELF:_GetExtension()
            isOk := SUPER:OpenMemFile(info)
            IF isOk
                SELF:_initContext()
            ELSE
                SELF:Error( FException(), ERDD.OPEN_MEMO, XSharp.Gencode.EG_OPEN ,"DBTMemo.OpenMemFile")
                isOk := FALSE
            ENDIF
            //
            RETURN isOk

        OVERRIDE METHOD Zap() AS LOGIC
            IF SELF:IsOpen
                IF !_oRdd:_CheckReadOnlyWrite()
                    RETURN FALSE
                ENDIF
                IF SELF:Shared
                    SELF:Error(FException(), Subcodes.ERDD_SHARED, Gencode.EG_LOCK, "DBTMemo.Zap")
                ENDIF
                IF ! _oStream:SafeSetLength(DBTMemo.HeaderSize)
                    SELF:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "DBTMemo.Zap")
                ENDIF
                IF !_oStream:SafeWriteAt(0, BitConverter.GetBytes(1), SIZEOF(INT))
                    SELF:Error(FException(), ERDD.WRITE, Gencode.EG_WRITE, "DBTMemo.Zap")
                    RETURN FALSE
                ENDIF
                RETURN SELF:Flush()
            ELSE
                SELF:Error(FException(), Subcodes.EDB_NOTABLE, Gencode.EG_NOTABLE, "DBTMemo.Zap")
                RETURN FALSE
            ENDIF


      END CLASS

END NAMESPACE

