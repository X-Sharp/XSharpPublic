//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Globalization

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlAssignmentConversion
    // DBFVFP decides whether supplied keys are ignored or rejected, irrespective of the input type.
    INTERNAL STATIC METHOD Generated(rdd AS IRdd, field AS RddFieldInfo) AS LOGIC
        RETURN field:IsAutoIncrement .AND. rdd IS IVfpAutoIncrement .AND. RuntimeState.Dialect == XSharpDialect.FoxPro

    INTERNAL STATIC METHOD SingleValue(fieldInfo AS RddFieldInfo, value AS USUAL) AS OBJECT
        IF value:IsNull .OR. IsNil(value)
            RETURN CheckNull(fieldInfo, NULL)
        ENDIF
        LOCAL compatible := TRUE AS LOGIC
        SWITCH fieldInfo:FieldType
        CASE DbFieldType.Integer
            IF value:IsNumeric
                RETURN System.Convert.ToInt32(Math.Truncate(System.Convert.ToDouble(value:Value, CultureInfo.InvariantCulture)))
            ENDIF
            compatible := FALSE
        CASE DbFieldType.Number
        CASE DbFieldType.Float
        CASE DbFieldType.Double
        CASE DbFieldType.Currency
            compatible := value:IsNumeric
        CASE DbFieldType.Logic
            compatible := value:IsLogic
        CASE DbFieldType.Date
        CASE DbFieldType.DateTime
            compatible := value:IsDate .OR. value:IsDateTime
        CASE DbFieldType.Character
        CASE DbFieldType.VarChar
        CASE DbFieldType.Memo
        CASE DbFieldType.VarBinary
        CASE DbFieldType.Blob
            LOCAL bytes := NULL AS BYTE[]
            IF UsualType(value) == __UsualType.Binary
                bytes := (BINARY)value
            ELSEIF value:Value IS BYTE[] VAR rawBytes
                bytes := rawBytes
            ELSEIF UsualType(value) != __UsualType.String .AND. UsualType(value) != __UsualType.Memo
                THROW SqlErrors.Create(SqlErrorCode.DataTypeMismatch, "Data type mismatch for " + fieldInfo:Name)
            ENDIF
            IF fieldInfo:FieldType == DbFieldType.Blob .OR. (fieldInfo:FieldType == DbFieldType.Memo .AND. fieldInfo:IsBinary)
                RETURN IIF(bytes != NULL, bytes, RuntimeState.WinEncoding:GetBytes(value:ToString()))
            ENDIF
            RETURN IIF(bytes != NULL, RuntimeState.WinEncoding:GetString(bytes), value:ToString())
        END SWITCH
        IF !compatible
            THROW SqlErrors.Create(SqlErrorCode.DataTypeMismatch, "Data type mismatch for " + fieldInfo:Name)
        ENDIF
        RETURN (OBJECT)SqlFieldConversion.ConvertForField(fieldInfo, value)

    // Check before appending or assigning. The DBT driver also checks the encoded bytes.
    INTERNAL STATIC METHOD CheckMemo(rdd AS IRdd, field AS RddFieldInfo, value AS OBJECT) AS VOID
        IF field:FieldType == DbFieldType.Memo .AND. (rdd:Driver == "DBFNTX" .OR. rdd:Driver == "DBFDBT") .AND. ;
                value IS STRING VAR text .AND. text:IndexOf((CHAR)26) >= 0
            THROW SqlErrors.Create(SqlErrorCode.DataTypeMismatch, "Cannot store CHR(26) in a DBT memo")
        ENDIF
        RETURN

    INTERNAL STATIC METHOD CheckNull(fieldInfo AS RddFieldInfo, value AS OBJECT) AS OBJECT
        IF value == NULL .AND. !fieldInfo:IsNullable
            THROW SqlErrors.Create(SqlErrorCode.FieldDoesNotAcceptNull, ;
                "Field does not accept NULL values: " + fieldInfo:Name)
        ENDIF
        RETURN value

    // The caller determines when NULL is rejected relative to AUTOINC reservation.
    INTERNAL STATIC METHOD BatchValue(fieldInfo AS RddFieldInfo, value AS USUAL, ;
            source := NULL AS RddFieldInfo) AS OBJECT
        IF value:IsNull .OR. IsNil(value)
            RETURN NULL
        ENDIF
        VAR sourceType := IIF(source == NULL, DbFieldType.Unknown, source:FieldType)
        VAR target := fieldInfo:FieldType
        IF target == DbFieldType.Blob .OR. (target == DbFieldType.Memo .AND. fieldInfo:IsBinary)
            RETURN SingleValue(fieldInfo, value)
        ENDIF
        SWITCH target
        CASE DbFieldType.Character
        CASE DbFieldType.VarChar
            SWITCH sourceType
            CASE DbFieldType.Integer
            CASE DbFieldType.Number
            CASE DbFieldType.Float
            CASE DbFieldType.Double
                VAR width := IIF(fieldInfo:IsUnicode, fieldInfo:Length / 2, fieldInfo:Length)
                RETURN VfpNumericText.Format((REAL8)value, (INT)width, source:Decimals)
            END SWITCH
        CASE DbFieldType.Logic
            IF value:IsLogic
                RETURN (LOGIC)value
            ENDIF
            // VFP checks only the first character, without trimming or folding case.
            VAR text := BatchText(value, sourceType)
            RETURN !String.IsNullOrEmpty(text) .AND. (text[0] == c'T' .OR. text[0] == c'Y')
        CASE DbFieldType.Date
        CASE DbFieldType.DateTime
            IF !value:IsDate .AND. !value:IsDateTime
                VAR stamp := SqlDateConversion.ParseSqlDate(BatchText(value, sourceType), target == DbFieldType.DateTime)
                IF target == DbFieldType.Date
                    RETURN DATE{stamp}
                ENDIF
                RETURN stamp
            ENDIF
        END SWITCH
        RETURN (OBJECT)SqlFieldConversion.ConvertForField(fieldInfo, value)

    PRIVATE STATIC METHOD BatchText(value AS USUAL, sourceType AS DbFieldType) AS STRING
        IF sourceType == DbFieldType.Character .OR. sourceType == DbFieldType.VarChar .OR. ;
                (sourceType == DbFieldType.Unknown .AND. UsualType(value) == __UsualType.String)
            RETURN (STRING)value
        ENDIF
        RETURN String.Empty
END CLASS

END NAMESPACE
