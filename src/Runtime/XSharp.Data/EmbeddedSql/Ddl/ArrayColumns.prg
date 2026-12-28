//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data
USING XSharp.Parsers
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic
USING System.Globalization
USING System.IO
USING System.Linq
USING System.Text
BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    // Retain the signature used by the XSharp.VFP CREATE FROM ARRAY wrapper.
    INTERNAL STATIC METHOD CreateKeyError(code AS DWORD, message AS STRING) AS Error
        RETURN SqlErrors.Create((SqlErrorCode)code, message)

    INTERNAL STATIC METHOD SchemaNumber(value AS USUAL) AS INT
        RETURN SqlArrayColumns.SchemaNumber(value)

    INTERNAL STATIC METHOD ReadArrayColumn(names AS HashSet<STRING>, fieldName AS USUAL, fieldType AS USUAL, ;
        width AS USUAL, decimals AS USUAL) AS FoxColumnContext
        RETURN SqlArrayColumns.ReadArrayColumn(names, fieldName, fieldType, width, decimals)

    INTERNAL STATIC METHOD AddArrayColumn(table AS FoxCreateTableContext, col AS FoxColumnContext) AS VOID
        SqlArrayColumns.AddArrayColumn(table, col)
        RETURN
END CLASS

INTERNAL STATIC CLASS SqlArrayColumns
    INTERNAL STATIC METHOD SchemaNumber(value AS USUAL) AS INT
        IF !value:IsNumeric .OR. (REAL8)value != (REAL8)(INT)value
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid numeric field definition")
        ENDIF
        RETURN (INT)value

    PRIVATE STATIC METHOD ReadArrayFieldType(col AS FoxColumnContext, descriptor AS STRING) AS VOID
        IF String.IsNullOrEmpty(descriptor) .OR. !"CVQNFIBYDTLMGW":Contains(descriptor:Substring(0, 1))
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid field type: " + col:Alias)
        ENDIF
        VAR kind := descriptor:Substring(0, 1)
        col:FieldType := RddFieldInfo.FindType(kind)
        IF descriptor:Length == 1
            RETURN
        ENDIF

        // RddFieldInfo deliberately ignores unknown flags. Reject malformed schema
        // input before decoding the same descriptors that DBSTRUCT produces.
        IF descriptor:Length < 3 .OR. descriptor[1] != c':' .OR. ;
           descriptor:Substring(2):Any({ flag => "0NB+ZEU":IndexOf(flag) < 0 })
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid field descriptor: " + descriptor)
        ENDIF
        VAR decoded := RddFieldInfo{col:Alias, descriptor, 0, 0}
        col:Flags := decoded:Flags
        RETURN

    INTERNAL STATIC METHOD ReadArrayColumn(names AS HashSet<STRING>, fieldName AS USUAL, fieldType AS USUAL, ;
        width AS USUAL, decimals AS USUAL) AS FoxColumnContext
        IF !fieldName:IsString .OR. !fieldType:IsString
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Expected field name and type")
        ENDIF
        VAR col := FoxColumnContext{}
        col:Alias := fieldName:ToString():Trim()
        IF String.IsNullOrEmpty(col:Alias) .OR. col:Alias:Length > 128 .OR. !names:Add(col:Alias)
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid field name: " + col:Alias)
        ENDIF
        col:Name := col:Alias:Substring(0, Math.Min(10, col:Alias:Length))
        col:Caption := col:Alias
        ReadArrayFieldType(col, fieldType:ToString():Trim():ToUpperInvariant())
        col:Length := SchemaNumber(width)
        col:Decimals := SchemaNumber(decimals)
        IF !SqlFieldDefinition.ValidSize(col)
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid field width or decimals: " + col:Alias)
        ENDIF
        RETURN col

    INTERNAL STATIC METHOD AddArrayColumn(table AS FoxCreateTableContext, col AS FoxColumnContext) AS VOID
        IF col:IsUnicode .AND. (col:FieldType != DbFieldType.Character .OR. col:IsBinary .OR. col:Length % 2 != 0)
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, ;
                "Unicode requires a nonbinary character field with an even byte width")
        ENDIF
        IF col:IsAutoIncrement .AND. col:StepValue == 0
            col:NextValue := 1
            col:StepValue := 1
        ENDIF
        col:Validate()
        table:Columns:Add(col)
        RETURN

    INTERNAL STATIC METHOD ReadCreateArray(table AS FoxCreateTableContext, source AS USUAL) AS VOID
        IF !IsArray(source)
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Expected a field definition array")
        ENDIF
        VAR fields := (ARRAY)source
        IF ALen(fields) < 1 .OR. ALen(fields) > 255
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Expected 1 to 255 field definitions")
        ENDIF
        VAR names := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR item IN fields:_internalList
            IF !IsArray(item)
                THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Expected a DbStruct row")
            ENDIF
            VAR row := (ARRAY)item
            VAR count := ALen(row)
            IF count < 4 .OR. count > 6 .OR. (count >= 5 .AND. !row[5]:IsString)
                THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid DbStruct row")
            ENDIF
            VAR col := ReadArrayColumn(names, row[1], row[2], row[3], row[4])
            IF count >= 5 .AND. !String.IsNullOrWhiteSpace((STRING)row[5])
                VAR fieldAlias := row[5]:ToString():Trim()
                IF fieldAlias:Length > 128 .OR. (!String.Equals(fieldAlias, col:Alias, StringComparison.OrdinalIgnoreCase) .AND. ;
                    !names:Add(fieldAlias))
                    THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid field alias: " + fieldAlias)
                ENDIF
                col:Alias := fieldAlias
                col:Caption := fieldAlias
            ENDIF
            IF count == 6
                // Accept the user field flags, excluding the internal system-column bit.
                VAR flags := SchemaNumber(row[6])
                IF _AND(flags, 0x7E) != flags
                    THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid DbStruct flags")
                ENDIF
                col:Flags |= (DBFFieldFlags)flags
            ENDIF
            AddArrayColumn(table, col)
        NEXT
        RETURN
END CLASS

END NAMESPACE
