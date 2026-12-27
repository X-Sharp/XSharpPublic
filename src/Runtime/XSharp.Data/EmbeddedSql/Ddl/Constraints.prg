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

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD CompileRuleValue(rdd AS IRdd, expression AS STRING) AS ICodeblock
        IF String.IsNullOrWhiteSpace(expression)
            RETURN NULL
        ENDIF
        VAR block := rdd:Compile(expression)
        IF block == NULL
            THROW Error{"Invalid DEFAULT or ERROR expression: " + expression}
        ENDIF
        RETURN block
    PRIVATE STATIC METHOD CheckRuleFields(expression AS SqlExpressionContext, rdd AS IRdd) AS VOID
        IF expression IS SqlNameExpressionContext VAR field .AND. String.IsNullOrEmpty(field:Table) .AND. ;
           rdd:FieldIndex(field:Name) == 0
            THROW Error{"Unknown CHECK field " + field:Name}
        ENDIF
        IF expression IS SqlSubqueryExpressionContext .OR. expression IS SqlAggregateExpressionContext
            THROW Error{"Invalid CHECK expression"}
        ENDIF
        expression:ForEachChild({ child => CheckRuleFields(child, rdd) })
        RETURN

    INTERNAL STATIC METHOD CompileDeclaredCheck(source AS STRING) AS Func<OBJECT>
        IF String.IsNullOrWhiteSpace(source)
            RETURN NULL
        ENDIF
        VAR expression := SQLParser.ParseStoredRule(source)
        IF expression == NULL
            THROW Error{"Invalid CHECK expression: " + source}
        ENDIF
        CheckRuleFields(expression, RuntimeState.Workareas:CurrentWorkarea)
        VAR predicate := SqlEngine.CompileCheckPredicate(expression)
        SqlCommandPolicy.EnsureRuleEvaluatorRegistered(TRUE)
        RETURN predicate

    PRIVATE STATIC METHOD CompileCreateRules(rdd AS IRdd, table AS FoxCreateTableContext) AS VOID
        FOREACH VAR column IN table:Columns
            CompileRuleValue(rdd, column:DefaultValue)
            CompileRuleValue(rdd, column:RuleText)
            IF !String.IsNullOrEmpty(column:RuleExpression)
                CompileDeclaredCheck(column:RuleExpression)
            ENDIF
        NEXT
        IF table:RuleExpression != NULL
            CompileDeclaredCheck(table:RuleExpression:ToString())
            CompileRuleValue(rdd, table:RuleText)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD PrepareKeys(columns AS IEnumerable<FoxColumnContext>, constraints AS IEnumerable<FoxKeyContext>, ;
        isCursor AS LOGIC) AS List<FoxKeyContext>
        VAR keys := List<FoxKeyContext>{}
        FOREACH VAR column IN columns
            IF column:PrimaryKey .OR. column:IsUnique .OR. !String.IsNullOrEmpty(column:Foreign)
                VAR key := FoxKeyContext{}
                key:Tag := column:Alias
                key:Expression := column:Alias
                key:Primary := column:PrimaryKey
                key:Collation := column:KeyCollation
                key:NoDup := column:IsUnique
                key:ParentTable := column:Foreign
                key:ParentTag := column:ForeignTag
                keys:Add(key)
            ENDIF
        NEXT
        keys:AddRange(constraints)
        VAR names := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        LOCAL hasPrimary := FALSE AS LOGIC
        FOREACH VAR key IN keys
            IF isCursor .AND. !String.IsNullOrEmpty(key:ParentTable)
                THROW SqlErrors.Create(SqlErrorCode.DatabaseTableRequired, "REFERENCES requires a database table")
            ENDIF
            IF key:Primary
                IF isCursor
                    THROW SqlErrors.Create(SqlErrorCode.DatabaseTableRequired, "PRIMARY KEY requires a database table")
                ENDIF
                IF hasPrimary
                    THROW SqlErrors.Create(SqlErrorCode.MultiplePrimaryKeys, "Only one PRIMARY KEY is allowed")
                ENDIF
                hasPrimary := TRUE
            ENDIF
            IF String.IsNullOrEmpty(key:Tag)
                VAR column := columns:FirstOrDefault({col => String.Equals(col:Alias, key:Expression, StringComparison.OrdinalIgnoreCase)})
                IF column == NULL
                    THROW Error{"A computed key requires a TAG name"}
                ENDIF
                key:Tag := column:Alias
            ENDIF
            IF key:Tag:Length > 10
                THROW SqlErrors.Create(SqlErrorCode.TagNameTooLong, "Tag name is too long: " + key:Tag)
            ENDIF
            IF !names:Add(key:Tag)
                THROW Error{"Duplicate key tag: " + key:Tag}
            ENDIF
            IF String.IsNullOrWhiteSpace(key:Collation)
                key:Collation := RuntimeState.GetValue<STRING>(Set.CollateFox)
            ENDIF
            key:Collation := key:Collation?:ToUpperInvariant()
        NEXT
        RETURN keys

    // Retain the signature used by the XSharp.VFP CREATE FROM ARRAY wrapper.
    INTERNAL STATIC METHOD CreateKeyError(code AS DWORD, message AS STRING) AS Error
        RETURN SqlErrors.Create((SqlErrorCode)code, message)

    PRIVATE STATIC METHOD CreateSqlTags(rdd AS IRdd, path AS STRING, keys AS List<FoxKeyContext>) AS VOID
        IF keys:Count == 0
            RETURN
        ENDIF
        FOREACH VAR key IN keys
            VAR info := DbOrderCreateInfo{}
            info:BagName := Path.ChangeExtension(path, ".cdx")
            info:Order := key:Tag
            info:Expression := key:Expression
            info:Candidate := key:Candidate
            IF !String.IsNullOrWhiteSpace(key:FilterExpression)
                info:OrdCondInfo := DbOrderCondInfo{}
                info:OrdCondInfo:ForExpression := key:FilterExpression
                info:OrdCondInfo:Compile(rdd)
            ENDIF
            info:Collation := key:Collation
            RuntimeState.LastRddError := NULL
            SqlTableFileSwap.Check("create.tag", path)
            IF !rdd:OrderCreate(info)
                SqlWorkarea.ThrowRddError("CREATE key", rdd:Alias)
            ENDIF
        NEXT
        SqlWorkarea.SetOrderChecked(rdd, 0)
        RETURN

    PRIVATE STATIC METHOD ResolveCreateRelations(database AS DbcDatabase, keys AS List<FoxKeyContext>, creating := NULL AS STRING) AS List<DatabasePropertyCollection>
        VAR relations := List<DatabasePropertyCollection>{}
        FOREACH VAR key IN keys
            IF String.IsNullOrEmpty(key:ParentTable)
                LOOP
            ENDIF
            IF String.Equals(key:ParentTable, creating, StringComparison.OrdinalIgnoreCase)
                VAR target := keys:FirstOrDefault({ item => item:Candidate .AND. ;
                    IIF(String.IsNullOrEmpty(key:ParentTag), item:Primary, String.Equals(item:Tag, key:ParentTag, StringComparison.OrdinalIgnoreCase)) })
                IF target == NULL
                    THROW SqlErrors.Create(SqlErrorCode.InvalidReferencedKey, ;
                        "Missing self-referenced primary or candidate key")
                ENDIF
                relations:Add(DbcManager.BuildRelationCatalogProperties(key:Tag, creating, target:Tag))
                LOOP
            ENDIF
            VAR parent := database:FindTable(key:ParentTable)
            IF parent == NULL
                THROW Error{"Referenced table is not in the active database: " + key:ParentTable}
            ENDIF
            VAR tag := key:ParentTag
            IF String.IsNullOrEmpty(tag)
                tag := parent:Properties:GetValue<STRING>(DatabasePropertyType.PrimaryKey)
                IF String.IsNullOrEmpty(tag)
                    THROW SqlErrors.Create(SqlErrorCode.InvalidReferencedKey, ;
                        "Referenced table has no primary key: " + key:ParentTable)
                ENDIF
            ENDIF
            VAR path := DbcManager.ResolveTablePath(database, parent, parent:ObjectName)
            tag := ResolveParentTag(path, tag)
            relations:Add(DbcManager.BuildRelationCatalogProperties(key:Tag, parent:ObjectName, tag))
        NEXT
        RETURN relations

    PRIVATE STATIC METHOD ResolveParentTag(path AS STRING, tag AS STRING) AS STRING
        VAR scope := SqlWorkAreaScope.Capture()
        VAR aliasName := SqlTemporaryNames.NewAliasWithToken("SQLPARENT", SqlTemporaryNames.NewToken())
        LOCAL opened := FALSE AS LOGIC
        TRY
            LOCAL rdd := NULL AS IRdd
            path := Path.GetFullPath(path)
            FOREACH VAR number IN RuntimeState.Workareas:OpenAliases:Values
                VAR area := RuntimeState.Workareas:GetRDD(number)
                IF area != NULL .AND. String.Equals((STRING)area:Info(DBI_FULLPATH, NULL), path, StringComparison.OrdinalIgnoreCase)
                    rdd := area
                    EXIT
                ENDIF
            NEXT
            IF rdd == NULL
                opened := DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, path, aliasName, TRUE, TRUE)
                IF !opened
                    THROW Error{"Could not open referenced table: " + path}
                ENDIF
                rdd := SqlWorkarea.GetRddRequired(aliasName, "referenced table")
            ENDIF
            VAR order := DbOrderInfo{}
            order:Order := tag
            order:BagName := Path.ChangeExtension(path, ".cdx")
            VAR actual := rdd:OrderInfo(DBOI_NAME, order)
            IF actual IS STRING VAR name .AND. String.Equals(name, tag, StringComparison.OrdinalIgnoreCase)
                IF (LOGIC)rdd:OrderInfo(DbOrder_Info.DBOI_CANDIDATE, order)
                    RETURN name
                ENDIF
            ENDIF
            THROW SqlErrors.Create(SqlErrorCode.InvalidReferencedKey, ;
                "Referenced tag must be a primary or candidate key: " + tag)
        FINALLY
            TRY
                IF opened
                    SqlTableMutation.CloseMutationArea(aliasName, path)
                ENDIF
            FINALLY
                scope:Restore()
            END TRY
        END TRY

    PRIVATE STATIC METHOD ValidateRelationshipFields(registered AS DbcTable, rdd AS IRdd, ;
        field AS RddFieldInfo, replacement AS SqlFieldDefinition) AS VOID
        IF field:FieldType == replacement:FieldType .AND. field:Length == replacement:Width .AND. ;
           field:Decimals == replacement:Decimals
            RETURN
        ENDIF
        VAR tags := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR relation IN registered:Relations
            tags:Add(relation:ChildTag)
        NEXT
        FOREACH VAR child IN registered:Database:Tables
            child:GetData()
            FOREACH VAR relation IN child:Relations
                IF String.Equals(relation:ParentTable, registered:ObjectName, StringComparison.OrdinalIgnoreCase)
                    tags:Add(relation:ParentTag)
                ENDIF
            NEXT
        NEXT
        FOREACH VAR tag IN tags
            VAR order := DbOrderInfo{}
            order:Order := tag
            order:BagName := Path.ChangeExtension((STRING)rdd:Info(DBI_FULLPATH, NULL), ".cdx")
            IF ExpressionReferencesField((STRING)rdd:OrderInfo(DBOI_EXPRESSION, order), field:Name, field:Alias) .OR. ;
               ExpressionReferencesField((STRING)rdd:OrderInfo(DBOI_CONDITION, order), field:Name, field:Alias)
                THROW SqlErrors.Create(SqlErrorCode.RelationshipDependency, "Relationship tag depends on " + field:Name)
            ENDIF
        NEXT
        RETURN

    PRIVATE STATIC METHOD PrepareAlterKey(change AS SqlSchemaChange, registered AS DbcTable, rdd AS IRdd) AS VOID
        VAR table := change:Command
        VAR key := change:Key
        VAR adding := table:Mode != FoxAlterMode.DropKey
        VAR inlineKey := table:Key == NULL
        VAR primary := registered?:Properties:GetValue<STRING>(DatabasePropertyType.PrimaryKey)
        IF key:Primary
            IF adding .AND. !String.IsNullOrEmpty(primary)
                THROW SqlErrors.Create(SqlErrorCode.MultiplePrimaryKeys, "Table already has a primary key")
            ENDIF
            IF !adding
                key:Tag := primary
            ENDIF
        ELSEIF !adding .AND. key:ParentTable == NULL .AND. String.Equals(primary, key:Tag, StringComparison.OrdinalIgnoreCase)
            THROW Error{"Use DROP PRIMARY KEY"}
        ENDIF
        IF adding .AND. !inlineKey
            IF String.IsNullOrEmpty(key:Tag) .AND. rdd:FieldIndex(key:Expression) > 0
                key:Tag := key:Expression
            ENDIF
            PrepareKeys(Enumerable.Empty<FoxColumnContext>(), <FoxKeyContext>{key}, FALSE)
        ENDIF
        IF String.IsNullOrEmpty(key:Tag)
            THROW Error{"Missing index tag"}
        ENDIF
        VAR order := DbOrderInfo{}
        order:Order := key:Tag
        order:BagName := Path.ChangeExtension((STRING)rdd:Info(DBI_FULLPATH, NULL), ".cdx")
        VAR exists := rdd:OrderInfo(DBOI_NAME, order) IS STRING VAR actual .AND. ;
            String.Equals(actual, key:Tag, StringComparison.OrdinalIgnoreCase)
        VAR reuseTag := adding .AND. String.IsNullOrEmpty(key:Expression)
        change:ReplaceTag := inlineKey .AND. exists
        IF !change:ReplaceTag .AND. (adding .AND. !reuseTag) == exists
            THROW Error{"Unexpected index state for tag " + key:Tag}
        ENDIF
        IF !adding .AND. key:ParentTable == NULL .AND. !(LOGIC)rdd:OrderInfo(DbOrder_Info.DBOI_CANDIDATE, order)
            THROW Error{"Expected a candidate tag"}
        ENDIF
        IF registered == NULL
            RETURN
        ENDIF
        VAR childRelation := registered:Relations:Find({ item => String.Equals(item:ChildTag, key:Tag, StringComparison.OrdinalIgnoreCase) })
        VAR existingIndex := registered:Indexes:Find({ item => String.Equals(item:ObjectName, key:Tag, StringComparison.OrdinalIgnoreCase) })
        IF adding
            IF childRelation != NULL
                THROW SqlErrors.Create(SqlErrorCode.RelationshipDependency, "Tag is already used by a relation")
            ENDIF
            IF change:ReplaceTag .AND. ((LOGIC)rdd:OrderInfo(DbOrder_Info.DBOI_CANDIDATE, order) .OR. existingIndex != NULL .OR. String.Equals(primary, key:Tag, StringComparison.OrdinalIgnoreCase))
                key:NoDup := TRUE
            ENDIF
            IF key:Candidate .AND. existingIndex == NULL
                change:Candidate := key:Tag
            ENDIF
            IF !String.IsNullOrEmpty(key:ParentTable)
                change:Relation := ResolveCreateRelations(registered:Database, List<FoxKeyContext>{} { key })[0]
            ENDIF
        ELSEIF key:ParentTable != NULL
            IF childRelation == NULL
                THROW Error{"Foreign key not found"}
            ENDIF
            change:Retired := childRelation:ObjectID
            // A combined key has its own independent candidate registration.
            change:SaveTag := change:SaveTag .OR. existingIndex != NULL .OR. String.Equals(primary, key:Tag, StringComparison.OrdinalIgnoreCase)
        ELSE
            IF childRelation != NULL
                THROW SqlErrors.Create(SqlErrorCode.RelationshipDependency, "Tag is used by a foreign key")
            ENDIF
            IF existingIndex != NULL
                change:Retired := existingIndex:ObjectID
            ENDIF
        ENDIF
        IF change:ReplaceTag .OR. (!adding .AND. !change:SaveTag)
            FOREACH VAR child IN registered:Database:Tables
                child:GetData()
                IF child:Relations:Exists({ relation => ;
                    String.Equals(relation:ParentTable, registered:ObjectName, StringComparison.OrdinalIgnoreCase) .AND. ;
                    String.Equals(relation:ParentTag, key:Tag, StringComparison.OrdinalIgnoreCase) })
                    THROW SqlErrors.Create(SqlErrorCode.RelationshipDependency, "Tag is referenced by a relation")
                ENDIF
            NEXT
        ENDIF
        RETURN

END CLASS
END NAMESPACE
