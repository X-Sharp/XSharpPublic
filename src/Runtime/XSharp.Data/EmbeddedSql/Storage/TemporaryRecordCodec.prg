//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO

BEGIN NAMESPACE XSharp.Data.Sql

// Private run format. Values are compared after decoding, never by byte order.
// UTF-16 code units preserve padding and unpaired surrogates exactly.
INTERNAL STATIC CLASS SqlTemporaryRecordCodec
    INTERNAL STATIC METHOD Supported(keys AS USUAL[]) AS LOGIC
        FOREACH VAR val IN keys
            IF SqlExpressionPlan.IsUnknown(val)
                LOOP
            ENDIF
            SWITCH val:Type
            CASE __UsualType.Long
            CASE __UsualType.Int64
            CASE __UsualType.DateTime
            CASE __UsualType.Logic
            CASE __UsualType.String
            CASE __UsualType.Binary
            CASE __UsualType.Date
            CASE __UsualType.Decimal
            CASE __UsualType.Currency
            CASE __UsualType.Float
                LOOP
            END SWITCH
            RETURN FALSE
        NEXT
        RETURN TRUE

    INTERNAL STATIC METHOD Size(keys AS USUAL[]) AS INT64
        LOCAL bytes := 4 + keys:Length AS INT64
        FOREACH VAR val IN keys
            IF SqlExpressionPlan.IsUnknown(val)
                LOOP
            ENDIF
            SWITCH val:Type
            CASE __UsualType.Long
                bytes += 4
            CASE __UsualType.Int64
            CASE __UsualType.DateTime
                bytes += 8
            CASE __UsualType.Logic
                bytes++
            CASE __UsualType.Binary
                bytes += 4 + ((__Binary)val):Length
            CASE __UsualType.String
                bytes += 4 + (INT64)2 * ((STRING)val):Length
            CASE __UsualType.Date
                bytes += 6
            OTHERWISE
                bytes += 16
            END SWITCH
        NEXT
        RETURN bytes

    INTERNAL STATIC METHOD Write(output AS BinaryWriter, keys AS USUAL[], slot AS INT) AS VOID
        output:Write(slot)
        FOREACH VAR val IN keys
            IF SqlExpressionPlan.IsUnknown(val)
                output:Write(IIF(IsNil(val), (BYTE)255, (BYTE)0))
                LOOP
            ENDIF
            output:Write((BYTE)val:Type)
            SWITCH val:Type
            CASE __UsualType.Long
                output:Write((INT)val)
            CASE __UsualType.Int64
                output:Write((INT64)val)
            CASE __UsualType.Logic
                output:Write((LOGIC)val)
            CASE __UsualType.Binary
                VAR data := ((__Binary)val):Value
                output:Write(data:Length)
                output:Write(data)
            CASE __UsualType.String
                VAR str := (STRING)val
                output:Write(str:Length)
                FOREACH VAR ch IN str
                    output:Write((WORD)ch)
                NEXT
            CASE __UsualType.Decimal
                output:Write((System.Decimal)val)
            CASE __UsualType.Currency
                output:Write(((CURRENCY)val):Value)
            CASE __UsualType.Float
                VAR number := (FLOAT)val
                output:Write(number:Value)
                output:Write(number:Digits)
                output:Write(number:Decimals)
            CASE __UsualType.Date
                VAR stamp := (DATE)val
                output:Write(stamp:Year)
                output:Write((BYTE)stamp:Month)
                output:Write((BYTE)stamp:Day)
            CASE __UsualType.DateTime
                output:Write(((DateTime)val):ToBinary())
            OTHERWISE
                THROW InvalidDataException{"Invalid temporary key type"}
            END SWITCH
        NEXT
        RETURN

    INTERNAL STATIC METHOD Read(input AS BinaryReader, keys AS USUAL[]) AS INT
        VAR slot := input:ReadInt32()
        ReadValues(input, keys)
        RETURN slot

    INTERNAL STATIC METHOD ReadRow(input AS BinaryReader) AS USUAL[]
        VAR row := USUAL[]{input:ReadInt32()}
        ReadValues(input, row)
        RETURN row

    PRIVATE STATIC METHOD ReadValues(input AS BinaryReader, keys AS USUAL[]) AS VOID
        FOR VAR i := 1 TO keys:Length
            VAR tag := input:ReadByte()
            IF tag == 255
                keys[i] := NIL
                LOOP
            ENDIF
            SWITCH (__UsualType)tag
            CASE __UsualType.Void
                keys[i] := SqlValue.NullValue
            CASE __UsualType.Long
                keys[i] := input:ReadInt32()
            CASE __UsualType.Int64
                keys[i] := input:ReadInt64()
            CASE __UsualType.Logic
                keys[i] := input:ReadBoolean()
            CASE __UsualType.Binary
                VAR length := input:ReadInt32()
                VAR data := input:ReadBytes(length)
                IF data:Length != length
                    THROW EndOfStreamException{}
                ENDIF
                keys[i] := __Binary{data}
            CASE __UsualType.String
                VAR chars := CHAR[]{input:ReadInt32()}
                FOR VAR j := 1 TO chars:Length
                    chars[j] := (CHAR)input:ReadUInt16()
                NEXT
                keys[i] := STRING{chars}
            CASE __UsualType.Decimal
                keys[i] := input:ReadDecimal()
            CASE __UsualType.Currency
                keys[i] := CURRENCY{input:ReadDecimal()}
            CASE __UsualType.Float
                keys[i] := FLOAT{input:ReadDouble(), input:ReadInt32(), input:ReadInt32()}
            CASE __UsualType.Date
                VAR year := input:ReadInt32()
                VAR month := (INT)input:ReadByte()
                VAR day := (INT)input:ReadByte()
                keys[i] := IIF(year == 0, DATE{}, DATE{year, month, day})
            CASE __UsualType.DateTime
                keys[i] := DateTime.FromBinary(input:ReadInt64())
            OTHERWISE
                THROW InvalidDataException{"Invalid temporary key type"}
            END SWITCH
        NEXT
        RETURN
END CLASS
END NAMESPACE
