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

INTERNAL SEALED CLASS SqlSchemaChange
    INTERNAL Command AS FoxAlterTableContext
    INTERNAL Fields AS List<SqlFieldDefinition>
    INTERNAL Key AS FoxKeyContext
    INTERNAL ReplaceTag AS LOGIC
    INTERNAL SaveTag AS LOGIC
    INTERNAL Candidate AS STRING
    INTERNAL Relation AS DatabasePropertyCollection
    INTERNAL Retired AS INT
    INTERNAL RetiredIndex AS INT
    INTERNAL WriteProperties AS DatabasePropertyCollection

    CONSTRUCTOR(command AS FoxAlterTableContext, fields AS List<SqlFieldDefinition>)
        SELF:Command := command
        SELF:Fields := fields
        SELF:Key := command:Key
        SELF:SaveTag := command:SaveTag
        VAR column := command:ColumnInfo
        SELF:WriteProperties := DbcManager.BuildWriteRuleProperties(column:DefaultValue, column:RuleExpression, column:RuleText)
        RETURN

    INTERNAL METHOD UpdateRules(properties AS DatabasePropertyCollection) AS VOID
        VAR redefine := SELF:Command:Mode == FoxAlterMode.AlterColumn
        IF redefine .OR. SELF:Command:ChangeDefault
            properties:Remove(DatabasePropertyType.DefaultValue)
        ENDIF
        IF redefine .OR. SELF:Command:ChangeCheck
            properties:Remove(DatabasePropertyType.RuleExpression)
            properties:Remove(DatabasePropertyType.RuleText)
        ENDIF
        IF SELF:WriteProperties != NULL
            FOREACH VAR entry IN SELF:WriteProperties
                properties:Add(entry:Key, entry:Value)
            NEXT
        ENDIF
        RETURN

    INTERNAL METHOD UpdatedRules(original AS DatabasePropertyCollection) AS DatabasePropertyCollection
        VAR result := DatabasePropertyCollection{}
        IF original != NULL
            FOREACH VAR entry IN original
                result:Add(entry:Key, entry:Value)
            NEXT
        ENDIF
        SELF:UpdateRules(result)
        RETURN result
END CLASS

INTERNAL STATIC CLASS SqlSchemaTransformation
    INTERNAL STATIC METHOD ValidateRename(fields AS RddFieldInfo[], index AS INT, rdd AS IRdd) AS VOID
        VAR field := fields[index]
        IF IndexReferencesField(field:Name, field:Alias)
            THROW SqlErrors.Create(SqlErrorCode.FieldReferencedByIndex, "An index depends on " + field:Name)
        ENDIF
        FOREACH VAR other IN fields
            IF ExpressionReferencesField(other:RuleExpression, field:Name, field:Alias) .OR. ;
               ExpressionReferencesField(other:DefaultValue, field:Name, field:Alias)
                THROW Error{"A column expression depends on " + field:Name}
            ENDIF
        NEXT
        IF rdd IS IDbWriteRules VAR rules .AND. ;
           ExpressionReferencesField(rules:RecordRuleProperties?:GetValue<STRING>(DatabasePropertyType.RuleExpression), field:Name, field:Alias)
            THROW Error{"A table rule depends on " + field:Name}
        ENDIF
        RETURN

    INTERNAL STATIC METHOD BuildAlteredTableStructure(table AS FoxAlterTableContext, ;
        oldStruct AS SqlFieldDefinition[], index AS LONG) AS List<SqlFieldDefinition>
        LOCAL column := table:ColumnInfo AS FoxColumnContext
        VAR newStruct := List<SqlFieldDefinition>{oldStruct}
        SWITCH table:Mode
        CASE FoxAlterMode.AlterTable
        CASE FoxAlterMode.AddKey
        CASE FoxAlterMode.DropKey
            RETURN newStruct
        CASE FoxAlterMode.ModifyColumn
        CASE FoxAlterMode.RenameColumn
            IF index <= 0
                THROW Error{"Column " + column:Name + " does not exist"}
            ENDIF
            VAR original := oldStruct[index]
            VAR flags := original:Flags
            VAR physical := original:Name
            VAR logicalName := original:Alias
            IF table:ChangeNull
                flags &= _NOT(DBFFieldFlags.Nullable)
                IF column:IsNullable
                    IF flags:HasFlag(DBFFieldFlags.AutoIncrement)
                        THROW Error{"AUTOINC cannot be nullable"}
                    ENDIF
                    flags |= DBFFieldFlags.Nullable
                ENDIF
            ENDIF
            IF table:NewName != NULL
                logicalName := table:NewName
                physical := logicalName:Substring(0, Math.Min(10, logicalName:Length))
                FOREACH VAR other IN oldStruct
                    IF other != original .AND. (String.Equals(other:Name, physical, StringComparison.OrdinalIgnoreCase) .OR. ;
                       String.Equals(other:Alias, logicalName, StringComparison.OrdinalIgnoreCase))
                        THROW Error{"Duplicate column name: " + logicalName}
                    ENDIF
                NEXT
            ENDIF
            newStruct[index - 1] := SqlFieldDefinition{physical, original:Descriptor, original:Width, original:Decimals, logicalName, (LONG)flags}
        CASE FoxAlterMode.AddColumn
            IF index > 0
                THROW Error{"Column " + column:Name + " already exists"}
            ENDIF
            LOCAL suffix := 0 AS INT
            DO WHILE newStruct:Exists({ field => String.Equals(field:Name, column:Name, StringComparison.OrdinalIgnoreCase) })
                VAR digits := suffix:ToString()
                column:Name := column:Alias:Substring(0, Math.Min(column:Alias:Length, 10 - digits:Length)) + digits
                suffix++
            ENDDO
            newStruct:Add(SqlFieldDefinition{column:Name, column:FieldTypeStr, column:Length, column:Decimals, column:Alias, (LONG)column:Flags})
        CASE FoxAlterMode.DropColumn
            IF index == 0
                THROW Error{"Column " + column:Name + " does not exist"}
            ENDIF
            IF IndexReferencesField(oldStruct[index]:Name, oldStruct[index]:Alias)
                THROW Error{"The table changes cannot be performed because an index or filter expression uses column " + column:Name}
            ENDIF
            newStruct:RemoveAt((INT)index - 1)
        CASE FoxAlterMode.AlterColumn
            IF index == 0
                THROW Error{"Column " + column:Name + " does not exist"}
            ENDIF
            column:Name := oldStruct[index]:Name
            column:Alias := oldStruct[index]:Alias
            IF String.IsNullOrEmpty(column:Alias)
                column:Alias := column:Name
            ENDIF
            newStruct[(INT)index - 1] := SqlFieldDefinition{column:Name, column:FieldTypeStr, column:Length, column:Decimals, column:Alias, (LONG)column:Flags}
        OTHERWISE
            THROW Error{"Unsupported ALTER TABLE operation"}
        END SWITCH
        RETURN newStruct

    PRIVATE STATIC METHOD IndexReferencesField(cFieldName AS STRING, cFieldAlias AS STRING) AS LOGIC
        LOCAL count := (LONG)OrdCount() AS LONG
        FOR LOCAL orderIndex := 1 AS LONG TO count
            LOCAL keyExpression := OrdKey(orderIndex):ToString() AS STRING
            LOCAL filterExpression := OrdFor(orderIndex):ToString() AS STRING
            IF ExpressionReferencesField(keyExpression, cFieldName, cFieldAlias) .OR. ;
               ExpressionReferencesField(filterExpression, cFieldName, cFieldAlias)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL STATIC METHOD ExpressionReferencesField(expression AS STRING, cFieldName AS STRING, cFieldAlias AS STRING) AS LOGIC
        IF String.IsNullOrWhiteSpace(expression)
            RETURN FALSE
        ENDIF
        LOCAL checkAlias := !String.IsNullOrEmpty(cFieldAlias) .AND. ;
            !String.Equals(cFieldAlias, cFieldName, StringComparison.OrdinalIgnoreCase) AS LOGIC
        VAR tokens := XSqlLexer{expression}:AllTokens()
        FOREACH VAR token IN tokens
            IF token:Type == XTokenType.ID .OR. token:Type:IsSqlKeyword()
                IF !String.IsNullOrEmpty(cFieldName) .AND. ;
                   String.Equals(token:Text, cFieldName, StringComparison.OrdinalIgnoreCase)
                    RETURN TRUE
                ENDIF
                IF checkAlias .AND. ;
                   String.Equals(token:Text, cFieldAlias, StringComparison.OrdinalIgnoreCase)
                    RETURN TRUE
                ENDIF
            ENDIF
        NEXT
        RETURN FALSE
END CLASS

END NAMESPACE
