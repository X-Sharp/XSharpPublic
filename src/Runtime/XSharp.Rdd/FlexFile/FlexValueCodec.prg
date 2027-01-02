//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.RDD.Enums
USING STATIC XSharp.Conversions

BEGIN NAMESPACE XSharp.RDD.FlexFile

// Only the work area is needed for code-page conversion and RDD errors.
INTERNAL STRUCTURE FlexValueCodec
    PRIVATE INITONLY _oRdd AS Workarea

    INTERNAL CONSTRUCTOR(owner AS Workarea)
        SELF:_oRdd := owner

    PRIVATE METHOD GetBytes(text AS STRING) AS BYTE[]
        IF SELF:_oRdd IS DBF VAR dbf
            VAR bytes := BYTE[]{text:Length * 2}
            VAR length := dbf:_GetBytes(text, bytes, 0, bytes:Length)
            IF length != bytes:Length
                Array.Resize(REF bytes, length)
            ENDIF
            RETURN bytes
        ENDIF
        RETURN RuntimeState.WinEncoding:GetBytes(text)

    PRIVATE METHOD GetString(buffer AS BYTE[], offset AS INT, length AS INT) AS STRING
        IF SELF:_oRdd IS DBF VAR dbf
            RETURN dbf:_GetString(buffer, offset, length)
        ENDIF
        RETURN RuntimeState.WinEncoding:GetString(buffer, offset, length)

    INTERNAL STATIC METHOD BlockType(kind AS FlexFieldType) AS STRING
        SWITCH kind
        CASE FlexFieldType.String
        CASE FlexFieldType.StringEmpty
        CASE FlexFieldType.Compressed
            RETURN "C"
        CASE FlexFieldType.Array16
        CASE FlexFieldType.Array32
            RETURN "A"
        CASE FlexFieldType.Object16
        CASE FlexFieldType.Object32
        CASE FlexFieldType.Picture
            RETURN "O"
        CASE FlexFieldType.Nil
            RETURN "U"
        CASE FlexFieldType.LogicTrue
        CASE FlexFieldType.LogicFalse
            RETURN "L"
        CASE FlexFieldType.JDate
            RETURN "D"
        CASE FlexFieldType.Delete
        CASE FlexFieldType.OleObject
        CASE FlexFieldType.IndexBlock
        CASE FlexFieldType.Illegal
            RETURN "?"
        END SWITCH
        RETURN "N"

    PRIVATE STATIC METHOD NewBlock(kind AS FlexFieldType, length AS INT) AS BYTE[]
        VAR data := BYTE[]{FlexMemoToken.TokenLength + length}
        VAR token := FlexMemoToken{data}
        token:DataType := kind
        token:Length := length
        RETURN data

    INTERNAL STATIC METHOD EncodeBytes(bytes AS BYTE[], kind AS FlexFieldType) AS BYTE[]
        VAR data := NewBlock(kind, bytes:Length)
        Array.Copy(bytes, 0, data, FlexMemoToken.TokenLength, bytes:Length)
        RETURN data

    INTERNAL METHOD EncodeValue(value AS OBJECT) AS BYTE[]
        IF value == NULL
            RETURN NULL
        ENDIF
        SWITCH System.Type.GetTypeCode(value:GetType())
        CASE TypeCode.String
            RETURN EncodeBytes(SELF:GetBytes((STRING)value), FlexFieldType.String)
        CASE TypeCode.Object
            IF value IS BYTE[] VAR bytes
                RETURN EncodeBytes(bytes, FlexFieldType.Picture)
            ENDIF
        CASE TypeCode.Boolean
            RETURN NewBlock(IIF((LOGIC)value, FlexFieldType.LogicTrue, FlexFieldType.LogicFalse), 0)
        CASE TypeCode.Int32
        CASE TypeCode.Int16
            VAR data := NewBlock(FlexFieldType.Long, 4)
            LongToBuffFox(Convert.ToInt32(value), data, FlexMemoToken.TokenLength)
            RETURN data
        END SWITCH
        SELF:_oRdd:_dbfError(NULL, ERDD.VAR_TYPE, Gencode.EG_ARG, "FlexArea.EncodeValue")
        RETURN NULL

    INTERNAL STATIC METHOD Payload(block AS BYTE[]) AS BYTE[]
        IF block == NULL
            RETURN NULL
        ENDIF
        VAR bytes := BYTE[]{block:Length - FlexMemoToken.TokenLength}
        Array.Copy(block, FlexMemoToken.TokenLength, bytes, 0, bytes:Length)
        RETURN bytes

    INTERNAL METHOD DecodeValue(bData AS BYTE[]) AS OBJECT
        IF bData == NULL
            RETURN NULL
        ENDIF
        VAR offset := FlexMemoToken.TokenLength
        VAR token := FlexMemoToken{bData}
        SWITCH token:DataType
        CASE FlexFieldType.Array16
        CASE FlexFieldType.Array32
            RETURN SELF:DecodeFlexArray(token:DataType, bData, REF offset)
        CASE FlexFieldType.Picture
        CASE FlexFieldType.OleObject
            RETURN Payload(bData)
        CASE FlexFieldType.String
        CASE FlexFieldType.StringLong
            IF token:Length <= 0
                RETURN ""
            ENDIF
            VAR length := bData:Length - offset
            IF bData[bData:Length - 1] == 0
                length--
            ENDIF
            RETURN SELF:GetString(bData, offset, length)
        CASE FlexFieldType.IndexBlock
        CASE FlexFieldType.Delete
        CASE FlexFieldType.Object16
        CASE FlexFieldType.Object32
        CASE FlexFieldType.Nil
        CASE FlexFieldType.ItemClipper
        CASE FlexFieldType.Illegal
            RETURN NULL
        CASE FlexFieldType.LogicTrue
            RETURN TRUE
        CASE FlexFieldType.LogicFalse
            RETURN FALSE
        CASE FlexFieldType.JDate
            RETURN JulianToDate(BuffToLongFox(bData, offset))
        CASE FlexFieldType.SByte
            RETURN (SByte)bData[offset]
        CASE FlexFieldType.Byte
            RETURN bData[offset]
        CASE FlexFieldType.Short
            RETURN BuffToShortFox(bData, offset)
        CASE FlexFieldType.Word
            RETURN BuffToWordFox(bData, offset)
        CASE FlexFieldType.Long
            RETURN BuffToLongFox(bData, offset)
        CASE FlexFieldType.Dword
            RETURN BuffToDwordFox(bData, offset)
        CASE FlexFieldType.Double
            RETURN BitConverter.ToDouble(bData, offset)
        CASE FlexFieldType.Double10
            RETURN 0.0
        CASE FlexFieldType.Compressed
        CASE FlexFieldType.CompressedLong
        CASE FlexFieldType.StringEmpty
            RETURN ""
        CASE FlexFieldType.LogicLong
            RETURN BuffToLongFox(bData, offset) != 0
        END SWITCH
        RETURN bData

    PRIVATE METHOD DecodeFlexArray(nType AS FlexFieldType, bData AS BYTE[], nOffset REF LONG) AS OBJECT
        LOCAL iLen AS Int32
        IF nType == FlexFieldType.Array16 // 16 bits
            iLen := BitConverter.ToInt16(bData, nOffset)
            nOffset += 2
        ELSEIF nType == FlexFieldType.Array32
            iLen := BitConverter.ToInt32(bData, nOffset)
            nOffset += 4
        ELSE
            RETURN NULL
        ENDIF
        VAR aValues := OBJECT[]{iLen}
        FOR VAR i := 0 TO iLen - 1
            VAR nArrType := (FlexArrayTypes)bData[nOffset]
            LOCAL element AS OBJECT
            LOCAL Length AS LONG
            nOffset += 1
            SWITCH nArrType
            CASE FlexArrayTypes.NIL
                element := DBNull.Value
            CASE FlexArrayTypes.Char
                element := (SByte)bData[nOffset]
                nOffset += 1
            CASE FlexArrayTypes.UChar
                element := bData[nOffset]
                nOffset += 1
            CASE FlexArrayTypes.Short
                element := BitConverter.ToInt16(bData, nOffset)
                nOffset += 2
            CASE FlexArrayTypes.UShort
                element := BitConverter.ToUInt16(bData, nOffset)
                nOffset += 2
            CASE FlexArrayTypes.Long
                element := BitConverter.ToInt32(bData, nOffset)
                nOffset += 4
            CASE FlexArrayTypes.String32
                Length := BitConverter.ToInt32(bData, nOffset)
                nOffset += 4
                element := SELF:GetString(bData, nOffset, Length)
                nOffset += Length
            CASE FlexArrayTypes.String16
                Length := BitConverter.ToInt16(bData, nOffset)
                nOffset += 2
                element := SELF:GetString(bData, nOffset, Length)
                nOffset += Length
            CASE FlexArrayTypes.Float
                element := 0.0
                nOffset += 10
            CASE FlexArrayTypes.Double
                element := BitConverter.ToDouble(bData, nOffset)
                nOffset += 8
            CASE FlexArrayTypes.Date
            CASE FlexArrayTypes.DateJ
                element := JulianToDate(BitConverter.ToInt32(bData, nOffset))
                nOffset += 4
            CASE FlexArrayTypes.Logic
                element := bData[nOffset] != 0
                nOffset += 1
            CASE FlexArrayTypes.Array
                element := SELF:DecodeFlexArray(FlexFieldType.Array16, bData, REF nOffset)

            CASE FlexArrayTypes.Double2
                element := BitConverter.ToDouble(bData, nOffset)
                nOffset += 6

            CASE FlexArrayTypes.UChar1
                element := (SByte)bData[nOffset]
                nOffset += 2
            CASE FlexArrayTypes.Char1
                element := bData[nOffset]
                nOffset += 2
            CASE FlexArrayTypes.Short1
                element := BitConverter.ToInt16(bData, nOffset)
                nOffset += 3
            CASE FlexArrayTypes.UShort1
                element := BitConverter.ToUInt16(bData, nOffset)
                nOffset += 3
            CASE FlexArrayTypes.Long1
                element := BitConverter.ToInt32(bData, nOffset)
                nOffset += 5

            CASE FlexArrayTypes.Null
                element := String.Empty
            CASE FlexArrayTypes.True
                element := TRUE
            CASE FlexArrayTypes.False
                element := FALSE
            CASE FlexArrayTypes.UChar2
                element := (SByte)bData[nOffset]
                nOffset += 3
            CASE FlexArrayTypes.Char2
                element := bData[nOffset]
                nOffset += 3
            CASE FlexArrayTypes.Short2
                element := BitConverter.ToInt16(bData, nOffset)
                nOffset += 4
            CASE FlexArrayTypes.UShort2
                element := BitConverter.ToUInt16(bData, nOffset)
                nOffset += 4
            CASE FlexArrayTypes.Long2
                element := BitConverter.ToInt32(bData, nOffset)
                nOffset += 6
            CASE FlexArrayTypes.ULong2
                element := BitConverter.ToUInt32(bData, nOffset)
                nOffset += 6
            OTHERWISE
                element := NULL
                SELF:_oRdd:_dbfError(NULL, Subcodes.ERDD_DATATYPE, Gencode.EG_DATATYPE, __FUNCTION__)
            END SWITCH
            aValues[i] := element
        NEXT
        RETURN aValues

END STRUCTURE

END NAMESPACE
