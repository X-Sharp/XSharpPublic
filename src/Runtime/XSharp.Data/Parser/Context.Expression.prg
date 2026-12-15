// Context.prg
// Created by    : nikos
// Creation Date : 11/15/2025 11:05:07 PM
// Created for   :
// WorkStation   : DESKTOP-TJFSDLK

USING System
USING System.Collections
USING System.Collections.Generic
USING System.Text
USING System.Diagnostics
USING XSharp.Data.Query
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers

ABSTRACT CLASS SqlExpressionContext
    CONSTRUCTOR()
        RETURN

    ABSTRACT METHOD RenderString(sb AS StringBuilder) AS VOID
    OVERRIDE METHOD ToString() AS STRING
        VAR sb := StringBuilder{}
        SELF:RenderString(sb)
        RETURN sb:ToString()

    STATIC METHOD RenderToken(sb AS StringBuilder, token AS XToken) AS VOID
        IF token != NULL
            sb:Append(token:Leadingws)
            sb:Append(token:Text)
        ENDIF

    STATIC METHOD AppendLiteralValue(sb AS StringBuilder, value AS USUAL) AS VOID
        IF IsNil(value) .OR. value:IsNull
            sb:Append(".NULL.")
            RETURN
        ENDIF
        VAR boxed := (OBJECT)value
        VAR valueType := UsualType(boxed)
        SWITCH valueType
        CASE __UsualType.String
        CASE __UsualType.Memo
            VAR text := (STRING)boxed
            IF !text:Contains("'")
                sb:Append("'"):Append(text):Append("'")
            ELSEIF !text:Contains(e"\"")
                sb:Append(e"\""):Append(text):Append(e"\"")
            ELSEIF !text:Contains("]")
                sb:Append("["):Append(text):Append("]")
            ELSE
                VAR parts := text:Split(<CHAR>{c'\''})
                sb:Append("(")
                FOR LOCAL partIdx := 1 AS INT TO parts:Length
                    IF partIdx > 1
                        sb:Append("+Chr(39)+")
                    ENDIF
                    sb:Append("'"):Append(parts[partIdx]):Append("'")
                NEXT
                sb:Append(")")
            ENDIF
        CASE __UsualType.Logic
            sb:Append(IIF((LOGIC)boxed, ".T.", ".F."))
        CASE __UsualType.Date
            VAR dateVal := (DATE)boxed
            IF dateVal:IsEmpty
                sb:Append("{}")
            ELSE
                sb:Append("{^")
                sb:Append(dateVal:ToString("yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture))
                sb:Append("}")
            ENDIF
        CASE __UsualType.DateTime
            VAR dtVal := (System.DateTime)boxed
            IF dtVal == System.DateTime.MinValue
                sb:Append("{/:}")
            ELSE
                sb:Append("{^")
                sb:Append(dtVal:ToString("yyyy-MM-dd HH:mm:ss.fff", System.Globalization.CultureInfo.InvariantCulture))
                sb:Append("}")
            ENDIF
        OTHERWISE
            IF valueType == __UsualType.Byte .OR. valueType == __UsualType.ShortInt .OR. ;
               valueType == __UsualType.Word .OR. valueType == __UsualType.Long .OR. ;
               valueType == __UsualType.DWord .OR. valueType == __UsualType.Int64 .OR. ;
               valueType == __UsualType.UInt64 .OR. valueType == __UsualType.Real4 .OR. ;
               valueType == __UsualType.Real8 .OR. valueType == __UsualType.Float .OR. ;
               valueType == __UsualType.Decimal .OR. ;
               valueType == __UsualType.Currency
                sb:Append(Convert.ToString(boxed, System.Globalization.CultureInfo.InvariantCulture))
            ELSE
                THROW Error{"Unsupported value type in SQL literal formatting"}
            ENDIF
        END SWITCH
        RETURN

    /// Visits immediate child expression nodes within the same query scope.
    /// Subquery SELECT bodies are separate scopes and are not visited here.
    VIRTUAL METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        RETURN

    VIRTUAL METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        // Default implementation calls RenderString; override in derived classes as needed
        SELF:RenderString(sb)
        RETURN

    VIRTUAL METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        // Default implementation returns empty list; override in derived classes as needed
        RETURN List<STRING>{}

    METHOD ToResolvedString(tableAliases AS IDictionary<STRING,STRING>) AS STRING
        VAR sb := StringBuilder{}
        SELF:RenderStringWithFieldResolution(sb, tableAliases)
        RETURN sb:ToString()
END CLASS

CLASS SqlSimpleExpressionContext INHERIT SqlExpressionContext
    PROPERTY Tokens AS IList<XToken> AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        FOREACH VAR t IN Tokens
            RenderToken(sb, t)
        NEXT
END CLASS

/// A literal has a single token with known SQL value semantics. Simple
/// expressions are reserved for opaque macro-compiler input.
CLASS SqlLiteralExpressionContext INHERIT SqlExpressionContext
    PROPERTY Token AS XToken AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, Token)
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF Token == NULL
            RETURN
        ENDIF
        IF Token:Type == XTokenType.NULL
            sb:Append(Token:Leadingws)
            sb:Append(".NULL.")
            RETURN
        ENDIF
        IF Token:Type == XTokenType.STRING_CONST .AND. Token:Text != NULL .AND. Token:Text:Length >= 2
            VAR raw := Token:Text
            IF (raw:StartsWith("'") .AND. raw:EndsWith("'") .AND. raw:IndexOf("''", 1, raw:Length - 2) >= 0) .OR. ;
               (raw:StartsWith(e"\"") .AND. raw:EndsWith(e"\"") .AND. raw:IndexOf(e"\"\"", 1, raw:Length - 2) >= 0)
                sb:Append(Token:Leadingws)
                VAR unescaped := raw:Substring(1, raw:Length - 2)
                IF raw:StartsWith("'")
                    unescaped := unescaped:Replace("''", "'")
                ELSE
                    unescaped := unescaped:Replace(e"\"\"", e"\"")
                ENDIF
                AppendLiteralValue(sb, unescaped)
                RETURN
            ENDIF
        ENDIF
        RenderToken(sb, Token)
END CLASS

/// A comparison-chain operator is syntax, not an opaque macro expression.
CLASS SqlOperatorExpressionContext INHERIT SqlExpressionContext
    PROPERTY Token AS XToken AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, Token)
END CLASS

CLASS SqlWildcardExpressionContext INHERIT SqlExpressionContext
    // An optional table alias restricts expansion to that FROM source.
    PROPERTY Table AS STRING AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        IF !String.IsNullOrEmpty(Table)
            sb:Append(Table)
            sb:Append(".")
        ENDIF
        sb:Append("*")
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderString(sb)
END CLASS

/// Lexical alias scope chain for SQL name resolution (innermost scope first).
/// Implements IDictionary<STRING,STRING> so existing expression walkers forward
/// the scope chain unchanged while SqlNameExpressionContext applies shadowing.
PUBLIC CLASS SqlAliasScope IMPLEMENTS IDictionary<STRING,STRING>
    PRIVATE STATIC INITONLY EmptyAliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase} AS IDictionary<STRING,STRING>

    PUBLIC INITONLY TableAliases AS IDictionary<STRING,STRING>
    PUBLIC INITONLY Parent AS SqlAliasScope

    PUBLIC CONSTRUCTOR(tableAliases AS IDictionary<STRING,STRING>, parent := NULL AS SqlAliasScope)
        SELF:TableAliases := IIF(tableAliases != NULL, tableAliases, EmptyAliases)
        SELF:Parent := parent
        RETURN

    PUBLIC METHOD TryResolveQualifiedTable(qualifier AS STRING, tableName OUT STRING, scopeDepth OUT INT) AS LOGIC
        tableName := NULL
        scopeDepth := -1
        IF String.IsNullOrEmpty(qualifier)
            RETURN FALSE
        ENDIF
        LOCAL depth := 0 AS INT
        LOCAL current := SELF AS SqlAliasScope
        DO WHILE current != NULL
            IF current:TableAliases:TryGetValue(qualifier, OUT tableName)
                scopeDepth := depth
                RETURN TRUE
            ENDIF
            current := current:Parent
            depth++
        ENDDO
        depth := 0
        current := SELF
        DO WHILE current != NULL
            FOREACH VAR candidate IN current:TableAliases:Values
                IF candidate:Equals(qualifier, StringComparison.OrdinalIgnoreCase)
                    tableName := candidate
                    scopeDepth := depth
                    RETURN TRUE
                ENDIF
            NEXT
            current := current:Parent
            depth++
        ENDDO
        RETURN FALSE

    PUBLIC METHOD TryResolveUnqualifiedTable(fieldName AS STRING, tableName OUT STRING, scopeDepth OUT INT, ;
        throwOnAmbiguous := TRUE AS LOGIC, matchingTablesOut := NULL AS IList<STRING>) AS LOGIC
        tableName := NULL
        scopeDepth := -1
        IF String.IsNullOrEmpty(fieldName)
            RETURN FALSE
        ENDIF
        LOCAL depth := 0 AS INT
        LOCAL current := SELF AS SqlAliasScope
        DO WHILE current != NULL
            IF current:TableAliases:Count > 0
                VAR matchingTables := List<STRING>{}
                VAR seenTables := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
                FOREACH VAR candidate IN current:TableAliases:Values
                    IF String.IsNullOrEmpty(candidate) .OR. !seenTables:Add(candidate)
                        LOOP
                    ENDIF
                    VAR rdd := SqlWorkarea.TryGetRdd(candidate)
                    IF rdd != NULL .AND. rdd:FieldIndex(fieldName) > 0
                        matchingTables:Add(candidate)
                    ENDIF
                NEXT
                IF matchingTables:Count == 1
                    tableName := matchingTables[0]
                    scopeDepth := depth
                    RETURN TRUE
                ELSEIF matchingTables:Count > 1
                    IF throwOnAmbiguous
                        THROW Error{ei"Ambiguous field reference '{fieldName}' exists in multiple tables: {String.Join(\", \", matchingTables)}"}
                    ENDIF
                    IF matchingTablesOut != NULL
                        FOREACH VAR matchTable IN matchingTables
                            matchingTablesOut:Add(matchTable)
                        NEXT
                    ENDIF
                    scopeDepth := depth
                    RETURN FALSE
                ENDIF
            ENDIF
            current := current:Parent
            depth++
        ENDDO
        RETURN FALSE

    PUBLIC METHOD TryResolveField(nameExpr AS SqlNameExpressionContext, tableName OUT STRING, scopeDepth OUT INT, ;
        throwOnAmbiguous := TRUE AS LOGIC) AS LOGIC
        tableName := NULL
        scopeDepth := -1
        IF nameExpr == NULL .OR. nameExpr:IsMemoryVariable(SELF)
            RETURN FALSE
        ENDIF
        IF !String.IsNullOrEmpty(nameExpr:Table)
            RETURN SELF:TryResolveQualifiedTable(nameExpr:Table, OUT tableName, OUT scopeDepth)
        ENDIF
        RETURN SELF:TryResolveUnqualifiedTable(nameExpr:Name, OUT tableName, OUT scopeDepth, throwOnAmbiguous)

    PUBLIC METHOD ContainsAliasKey(qualifier AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(qualifier)
            RETURN FALSE
        ENDIF
        LOCAL current := SELF AS SqlAliasScope
        DO WHILE current != NULL
            IF current:TableAliases:ContainsKey(qualifier)
                RETURN TRUE
            ENDIF
            current := current:Parent
        ENDDO
        RETURN FALSE

    PUBLIC METHOD HasField(fieldName AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(fieldName)
            RETURN FALSE
        ENDIF
        LOCAL current := SELF AS SqlAliasScope
        DO WHILE current != NULL
            FOREACH VAR candidate IN current:TableAliases:Values
                VAR rdd := SqlWorkarea.TryGetRdd(candidate)
                IF rdd != NULL .AND. rdd:FieldIndex(fieldName) > 0
                    RETURN TRUE
                ENDIF
            NEXT
            current := current:Parent
        ENDDO
        RETURN FALSE

    PUBLIC METHOD CollectAllTableNames() AS List<STRING>
        VAR names := List<STRING>{}
        VAR seen := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        LOCAL current := SELF AS SqlAliasScope
        DO WHILE current != NULL
            FOREACH VAR candidate IN current:TableAliases:Values
                IF !String.IsNullOrEmpty(candidate) .AND. seen:Add(candidate)
                    names:Add(candidate)
                ENDIF
            NEXT
            current := current:Parent
        ENDDO
        RETURN names

    PRIVATE METHOD BuildMergedAliases() AS IDictionary<STRING,STRING>
        IF SELF:Parent == NULL
            RETURN SELF:TableAliases
        ENDIF
        VAR merged := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
        LOCAL current := SELF AS SqlAliasScope
        DO WHILE current != NULL
            FOREACH VAR entry IN current:TableAliases
                IF !merged:ContainsKey(entry:Key)
                    merged[entry:Key] := entry:Value
                ENDIF
            NEXT
            current := current:Parent
        ENDDO
        RETURN merged

    PUBLIC PROPERTY Count AS INT GET SELF:BuildMergedAliases():Count
    PUBLIC PROPERTY IsReadOnly AS LOGIC GET TRUE
    PUBLIC PROPERTY Keys AS ICollection<STRING> GET SELF:BuildMergedAliases():Keys
    PUBLIC PROPERTY Values AS ICollection<STRING> GET SELF:BuildMergedAliases():Values

    PUBLIC PROPERTY SELF[key AS STRING] AS STRING
        GET
            IF SELF:TryGetValue(key, OUT VAR resolved)
                RETURN resolved
            ENDIF
            THROW KeyNotFoundException{"Alias not found in SQL scope: " + key}
        END GET
        SET
            THROW NotSupportedException{"SqlAliasScope is read-only"}
        END SET
    END PROPERTY

    PUBLIC METHOD ContainsKey(key AS STRING) AS LOGIC
        RETURN SELF:ContainsAliasKey(key)

    PUBLIC METHOD TryGetValue(key AS STRING, value OUT STRING) AS LOGIC
        RETURN SELF:TryResolveQualifiedTable(key, OUT value, OUT VAR _)

    PUBLIC METHOD Add(key AS STRING, value AS STRING) AS VOID
        THROW NotSupportedException{"SqlAliasScope is read-only"}

    PUBLIC METHOD Add(item AS KeyValuePair<STRING,STRING>) AS VOID
        THROW NotSupportedException{"SqlAliasScope is read-only"}

    PUBLIC METHOD Clear() AS VOID
        THROW NotSupportedException{"SqlAliasScope is read-only"}

    PUBLIC METHOD Contains(item AS KeyValuePair<STRING,STRING>) AS LOGIC
        RETURN SELF:TryGetValue(item:Key, OUT VAR resolved) .AND. ;
               String.Equals(resolved, item:Value, StringComparison.OrdinalIgnoreCase)

    PUBLIC METHOD CopyTo(targetArray AS KeyValuePair<STRING,STRING>[], arrayIndex AS INT) AS VOID
        SELF:BuildMergedAliases():CopyTo(targetArray, arrayIndex)
        RETURN

    PUBLIC METHOD Remove(key AS STRING) AS LOGIC
        THROW NotSupportedException{"SqlAliasScope is read-only"}

    PUBLIC METHOD Remove(item AS KeyValuePair<STRING,STRING>) AS LOGIC
        THROW NotSupportedException{"SqlAliasScope is read-only"}

    PUBLIC METHOD GetEnumerator() AS IEnumerator<KeyValuePair<STRING,STRING>>
        RETURN SELF:BuildMergedAliases():GetEnumerator()

    METHOD IEnumerable.GetEnumerator() AS IEnumerator
        RETURN SELF:BuildMergedAliases():GetEnumerator()
END CLASS

CLASS SqlNameExpressionContext INHERIT SqlExpressionContext
    PROPERTY Tokens AS IList<XToken> AUTO
    PROPERTY Table AS STRING AUTO
    PROPERTY Name AS STRING AUTO
    CONSTRUCTOR()
        RETURN

    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        IF Tokens != NULL
            FOREACH VAR token IN Tokens
                RenderToken(sb, token)
            NEXT
        ENDIF

    METHOD IsMemoryVariable(tableAliases AS IDictionary<STRING,STRING>) AS LOGIC
        RETURN !String.IsNullOrEmpty(SELF:Table) .AND. ;
               String.Equals(SELF:Table, "m", StringComparison.OrdinalIgnoreCase) .AND. ;
               (tableAliases == NULL .OR. !tableAliases:ContainsKey(SELF:Table))

    METHOD TryResolveQualifier(tableAliases AS IDictionary<STRING,STRING>, tableName OUT STRING) AS LOGIC
        tableName := NULL
        IF String.IsNullOrEmpty(SELF:Table)
            RETURN FALSE
        ENDIF
        IF tableAliases IS SqlAliasScope VAR aliasScope .AND. ;
           aliasScope:TryResolveQualifiedTable(SELF:Table, OUT tableName, OUT VAR _)
            RETURN TRUE
        ENDIF
        IF tableAliases != NULL
            IF tableAliases:TryGetValue(SELF:Table, OUT tableName)
                RETURN TRUE
            ENDIF
            FOREACH VAR candidate IN tableAliases:Values
                IF String.Equals(candidate, SELF:Table, StringComparison.OrdinalIgnoreCase)
                    tableName := candidate
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        IF SqlWorkarea.TryGetRdd(SELF:Table) != NULL
            tableName := SELF:Table
            RETURN TRUE
        ENDIF
        RETURN FALSE

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF !String.IsNullOrEmpty(Table) .AND. !SELF:IsMemoryVariable(tableAliases) .AND. ;
           !SELF:TryResolveQualifier(tableAliases, OUT VAR _)
            SELF:RenderString(sb)
            RETURN
        ENDIF
        IF Tokens != NULL .AND. Tokens:Count > 0
            sb:Append(Tokens[0]:Leadingws)
        ENDIF
        IF !String.IsNullOrEmpty(Table)
            // If we have a table qualifier, convert TABLE.FIELD to TABLE->FIELD
            LOCAL tableName AS STRING
            IF !SELF:TryResolveQualifier(tableAliases, OUT tableName)
                tableName := Table
            ENDIF
            sb:Append(tableName)
            sb:Append("->")
            sb:Append(Name)
        ELSEIF tableAliases IS SqlAliasScope VAR aliasScope
            IF aliasScope:TryResolveUnqualifiedTable(Name, OUT VAR scopedTable, OUT VAR _, TRUE)
                sb:Append(scopedTable)
                sb:Append("->")
                sb:Append(Name)
            ELSE
                sb:Append(Name)
            ENDIF
        ELSE
            // For unqualified fields, we need to resolve them based on available tables
            VAR matchingTables := List<STRING>{}
            IF tableAliases != NULL
                FOREACH VAR table IN tableAliases:Values
                    IF FieldInTable(table, Name)
                        matchingTables:Add(table)
                    ENDIF
                NEXT
            ENDIF

            IF matchingTables:Count == 0
                // Field doesn't exist in any table - just output the name
                sb:Append(Name)
            ELSEIF matchingTables:Count == 1
                // Field exists in exactly one table - use that table
                sb:Append(matchingTables[0])
                sb:Append("->")
                sb:Append(Name)
            ELSE
                // Field exists in multiple tables - raise an error
                THROW Error{ei"Ambiguous field reference '{Name}' exists in multiple tables: {String.Join(\", \", matchingTables)}"}
            ENDIF
        ENDIF

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        // If we have a table qualifier, add that table to dependencies
        IF !String.IsNullOrEmpty(Table)
            IF SELF:TryResolveQualifier(tableAliases, OUT VAR tableName)
                result:Add(tableName)
            ENDIF
        ELSEIF tableAliases IS SqlAliasScope VAR aliasScope
            VAR ambiguousTables := List<STRING>{}
            IF aliasScope:TryResolveUnqualifiedTable(Name, OUT VAR scopedTable, OUT VAR _, FALSE, ambiguousTables)
                result:Add(scopedTable)
            ELSEIF ambiguousTables:Count > 0
                result:AddRange(ambiguousTables)
            ENDIF
        ELSEIF tableAliases != NULL
            // For unqualified fields, find which tables contain this field
            VAR matchingTables := List<STRING>{}
            FOREACH VAR table IN tableAliases:Values
                IF FieldInTable(table, Name)
                    matchingTables:Add(table)
                ENDIF
            NEXT

            // Add all matching tables to dependencies
            result:AddRange(matchingTables)
        ENDIF
        RETURN result

    /// Helper method to check if a field exists in a table
    PRIVATE STATIC METHOD FieldInTable(tableName AS STRING, fieldName AS STRING) AS LOGIC
        VAR rdd := SqlWorkarea.TryGetRdd(tableName)
        RETURN rdd != NULL .AND. rdd:FieldIndex(fieldName) > 0
END CLASS

/// Aggregate call represented in the expression tree so SELECT, HAVING, and
/// ORDER BY consumers can distinguish it from an ordinary scalar function.
CLASS SqlAggregateExpressionContext INHERIT SqlExpressionContext
    PROPERTY FunctionToken AS XToken AUTO
    PROPERTY Argument AS SqlExpressionContext AUTO
    PROPERTY IsStar AS LOGIC AUTO
    PROPERTY IsDistinct AS LOGIC AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Argument != NULL
            visitor(SELF:Argument)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, FunctionToken)
        sb:Append("(")
        IF IsDistinct
            sb:Append("DISTINCT ")
        ENDIF
        IF IsStar
            sb:Append("*")
        ELSEIF Argument != NULL
            Argument:RenderString(sb)
        ENDIF
        sb:Append(")")
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        RenderToken(sb, FunctionToken)
        sb:Append("(")
        IF IsDistinct
            sb:Append("DISTINCT ")
        ENDIF
        IF IsStar
            sb:Append("*")
        ELSEIF Argument != NULL
            Argument:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(")")
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        IF Argument != NULL
            RETURN Argument:GetTableDependencies(tableAliases)
        ENDIF
        RETURN List<STRING>{}
END CLASS

CLASS SqlCompositeExpressionContext INHERIT SqlExpressionContext
    PROPERTY Exprs AS IList<SqlExpressionContext> AUTO
    PROPERTY Names AS IList<SqlNameExpressionContext> AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Exprs != NULL
            FOREACH VAR child IN SELF:Exprs
                IF child != NULL
                    visitor(child)
                ENDIF
            NEXT
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        FOREACH VAR e IN Exprs
            e:RenderString(sb)
        NEXT

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        FOREACH VAR e IN Exprs
            e:RenderStringWithFieldResolution(sb, tableAliases)
        NEXT

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        FOREACH VAR e IN Exprs
            VAR deps := e:GetTableDependencies(tableAliases)
            FOREACH VAR dep IN deps
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
        NEXT
        RETURN result
END CLASS

/// Scalar function call whose inherited expression list contains its arguments.
CLASS SqlFunctionCallExpressionContext INHERIT SqlCompositeExpressionContext
    INTERNAL AllowArray AS LOGIC
    INTERNAL QualifiedArray AS LOGIC
    PROPERTY FunctionToken AS XToken AUTO
    CONSTRUCTOR()
        SELF:Exprs := List<SqlExpressionContext>{}
        SELF:Names := List<SqlNameExpressionContext>{}
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderFunctionCall(sb, NULL)
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderFunctionCall(sb, tableAliases)

    PRIVATE METHOD RenderFunctionCall(sb AS StringBuilder, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        VAR indexed := SELF:QualifiedArray .OR. (SELF:AllowArray .AND. ;
            XSharp.MemVar.TryGet(FunctionToken:Text, OUT VAR variable) .AND. IsArray(variable))
        IF indexed
            sb:Append("m->"):Append(FunctionToken:Text)
        ELSE
            RenderToken(sb, FunctionToken)
        ENDIF
        sb:Append(IIF(indexed, "[", "("))
        FOR LOCAL argumentIndex := 0 AS INT TO Exprs:Count - 1
            IF argumentIndex > 0
                sb:Append(", ")
            ENDIF
            SELF:AppendArgument(sb, argumentIndex, tableAliases)
        NEXT
        sb:Append(IIF(indexed, "]", ")"))

    PRIVATE METHOD AppendArgument(sb AS StringBuilder, argumentIndex AS INT, ;
        tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF tableAliases == NULL
            Exprs[argumentIndex]:RenderString(sb)
        ELSE
            Exprs[argumentIndex]:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF

END CLASS

CLASS SqlParenExpressionContext INHERIT SqlExpressionContext
    PROPERTY Open AS XToken AUTO
    PROPERTY Expr AS SqlExpressionContext AUTO
    PROPERTY Close AS XToken AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Expr != NULL
            visitor(SELF:Expr)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, Open)
        Expr:RenderString(sb)
        RenderToken(sb, Close)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        RenderToken(sb, Open)
        Expr:RenderStringWithFieldResolution(sb, tableAliases)
        RenderToken(sb, Close)

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        RETURN Expr:GetTableDependencies(tableAliases)
END CLASS

CLASS SqlBinaryExpressionContext INHERIT SqlExpressionContext
    PROPERTY Left AS SqlExpressionContext AUTO
    PROPERTY Op AS XToken AUTO
    PROPERTY Right AS SqlExpressionContext AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Left != NULL
            visitor(SELF:Left)
        ENDIF
        IF SELF:Right != NULL
            visitor(SELF:Right)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        Left:RenderString(sb)
        RenderToken(sb, Op)
        Right:RenderString(sb)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        Left:RenderStringWithFieldResolution(sb, tableAliases)
        RenderToken(sb, Op)
        Right:RenderStringWithFieldResolution(sb, tableAliases)

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        VAR leftDeps := Left:GetTableDependencies(tableAliases)
        VAR rightDeps := Right:GetTableDependencies(tableAliases)

        // Add dependencies from left expression
        FOREACH VAR dep IN leftDeps
            IF !result:Contains(dep)
                result:Add(dep)
            ENDIF
        NEXT

        // Add dependencies from right expression
        FOREACH VAR dep IN rightDeps
            IF !result:Contains(dep)
                result:Add(dep)
            ENDIF
        NEXT

        RETURN result
END CLASS

CLASS SqlPrefixExpressionContext INHERIT SqlExpressionContext
    PROPERTY Op AS XToken AUTO
    PROPERTY Expr AS SqlExpressionContext AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Expr != NULL
            visitor(SELF:Expr)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        RenderToken(sb, Op)
        Expr:RenderString(sb)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        RenderToken(sb, Op)
        Expr:RenderStringWithFieldResolution(sb, tableAliases)

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        RETURN Expr:GetTableDependencies(tableAliases)
END CLASS

CLASS SqlLogicExpressionContext INHERIT SqlBinaryExpressionContext
    CONSTRUCTOR()
        RETURN
END CLASS

CLASS SqlCompareExpressionContext INHERIT SqlBinaryExpressionContext
    CONSTRUCTOR()
        RETURN
END CLASS

/// Shared expression node for scalar, EXISTS, IN, and quantified subqueries.
/// LeadingToken identifies the form: LPAREN for scalar expressions and the
/// introducing keyword for predicates.
CLASS SqlSubqueryExpressionContext INHERIT SqlExpressionContext
    PROPERTY LeadingToken AS XToken AUTO
    PROPERTY ValueExpression AS SqlExpressionContext AUTO
    PROPERTY Op AS XToken AUTO
    PROPERTY Subquery AS FoxSelectContext AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    PROPERTY HasRows AS LOGIC AUTO
    PROPERTY Value AS USUAL AUTO
    PROPERTY ResultFieldDefinition AS ARRAY AUTO
    PROPERTY Values AS IList<USUAL> AUTO
    PROPERTY IsPrepared AS LOGIC AUTO

    CONSTRUCTOR()
        Values := NULL
        RETURN

    METHOD IsScalar() AS LOGIC
        RETURN LeadingToken != NULL .AND. LeadingToken:Type == XTokenType.LPAREN

    METHOD IsExists() AS LOGIC
        RETURN LeadingToken != NULL .AND. LeadingToken:Type == XTokenType.EXISTS

    METHOD IsIn() AS LOGIC
        RETURN LeadingToken != NULL .AND. LeadingToken:Type == XTokenType.IN

    METHOD IsQuantified() AS LOGIC
        RETURN LeadingToken != NULL .AND. ;
            (LeadingToken:Type == XTokenType.ANY .OR. LeadingToken:Type == XTokenType.SOME .OR. ;
             LeadingToken:Type == XTokenType.ALL)

    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:ValueExpression != NULL
            visitor(SELF:ValueExpression)
        ENDIF
        RETURN

    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        IF ValueExpression != NULL
            RETURN ValueExpression:GetTableDependencies(tableAliases)
        ENDIF
        RETURN List<STRING>{}

    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderResolved(sb, NULL)

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderResolved(sb, tableAliases)

    PRIVATE METHOD RenderResolved(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF SELF:IsIn()
            SELF:RenderMembershipPredicate(sb, tableAliases)
        ELSEIF SELF:IsExists()
            IF !IsPrepared
                THROW System.InvalidOperationException{"EXISTS subquery has not been prepared for execution"}
            ENDIF
            sb:Append(IIF(HasRows, ".T.", ".F."))
        ELSEIF SELF:IsScalar()
            IF !IsPrepared
                THROW System.InvalidOperationException{"Scalar subquery has not been prepared for execution"}
            ENDIF
            IF IsNil(Value) .OR. Value:IsNull
                sb:Append(".NULL.")
            ELSE
                SqlSubqueryExpressionContext.AppendValue(sb, Value)
            ENDIF
        ELSEIF SELF:IsQuantified()
            THROW System.InvalidOperationException{"Quantified subquery predicate must be evaluated as a WHERE predicate"}
        ELSE
            THROW System.InvalidOperationException{"Unknown subquery expression form"}
        ENDIF

    PRIVATE METHOD RenderMembershipPredicate(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF !IsPrepared .OR. Values == NULL
            THROW InvalidOperationException{"IN subquery has not been prepared for execution"}
        ENDIF
        IF Values:Count == 0
            sb:Append(IIF(IsNegated, ".T.", ".F."))
            RETURN
        ENDIF
        IF IsNegated
            sb:Append("(!")
        ENDIF
        sb:Append("INLIST(")
        SELF:AppendValueExpression(sb, tableAliases)
        sb:Append(", ")
        SELF:AppendValues(sb)
        sb:Append(")")
        IF IsNegated
            sb:Append(")")
        ENDIF

    PRIVATE METHOD AppendValueExpression(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF tableAliases == NULL
            ValueExpression:RenderString(sb)
        ELSE
            ValueExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        RETURN

    PRIVATE METHOD AppendValues(sb AS StringBuilder) AS VOID
        LOCAL first := TRUE AS LOGIC
        FOREACH VAR value IN Values
            IF !first
                sb:Append(", ")
            ENDIF
            SqlSubqueryExpressionContext.AppendValue(sb, value)
            first := FALSE
        NEXT
        RETURN

    STATIC METHOD AppendValue(sb AS StringBuilder, value AS USUAL) AS VOID
        AppendLiteralValue(sb, value)
        RETURN
END CLASS

CLASS SqlInListExpressionContext INHERIT SqlExpressionContext
    PROPERTY ValueExpression AS SqlExpressionContext AUTO
    PROPERTY Items AS IList<SqlExpressionContext> AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    CONSTRUCTOR()
        Items := List<SqlExpressionContext>{}
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:ValueExpression != NULL
            visitor(SELF:ValueExpression)
        ENDIF
        IF SELF:Items != NULL
            FOREACH VAR item IN SELF:Items
                IF item != NULL
                    visitor(item)
                ENDIF
            NEXT
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderResolved(sb, NULL)
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderResolved(sb, tableAliases)
    PRIVATE METHOD RenderResolved(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF IsNegated
            sb:Append("(!")
        ENDIF
        sb:Append("INLIST(")
        IF tableAliases == NULL
            ValueExpression:RenderString(sb)
        ELSE
            ValueExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(", ")
        LOCAL first := TRUE AS LOGIC
        FOREACH VAR item IN Items
            IF !first
                sb:Append(", ")
            ENDIF
            IF tableAliases == NULL
                item:RenderString(sb)
            ELSE
                item:RenderStringWithFieldResolution(sb, tableAliases)
            ENDIF
            first := FALSE
        NEXT
        sb:Append(")")
        IF IsNegated
            sb:Append(")")
        ENDIF
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        FOREACH VAR dep IN ValueExpression:GetTableDependencies(tableAliases)
            IF !result:Contains(dep)
                result:Add(dep)
            ENDIF
        NEXT
        FOREACH VAR item IN Items
            FOREACH VAR dep IN item:GetTableDependencies(tableAliases)
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
        NEXT
        RETURN result
END CLASS

CLASS SqlIsNullExpressionContext INHERIT SqlExpressionContext
    PROPERTY Expr AS SqlExpressionContext AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Expr != NULL
            visitor(SELF:Expr)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        IF Expr != NULL
            Expr:RenderString(sb)
        ENDIF
        sb:Append(IIF(IsNegated, " IS NOT NULL", " IS NULL"))
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF IsNegated
            sb:Append("(!ISNULL(")
        ELSE
            sb:Append("ISNULL(")
        ENDIF
        IF Expr != NULL
            Expr:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(IIF(IsNegated, "))", ")"))
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        IF Expr != NULL
            RETURN Expr:GetTableDependencies(tableAliases)
        ENDIF
        RETURN List<STRING>{}
END CLASS

CLASS SqlLikeExpressionContext INHERIT SqlExpressionContext
    PROPERTY ValueExpression AS SqlExpressionContext AUTO
    PROPERTY PatternExpression AS SqlExpressionContext AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:ValueExpression != NULL
            visitor(SELF:ValueExpression)
        ENDIF
        IF SELF:PatternExpression != NULL
            visitor(SELF:PatternExpression)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        IF ValueExpression != NULL
            ValueExpression:RenderString(sb)
        ENDIF
        sb:Append(IIF(IsNegated, " NOT LIKE ", " LIKE "))
        IF PatternExpression != NULL
            PatternExpression:RenderString(sb)
        ENDIF
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF ValueExpression != NULL
            ValueExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(IIF(IsNegated, " NOT LIKE ", " LIKE "))
        IF PatternExpression != NULL
            PatternExpression:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        IF ValueExpression != NULL
            FOREACH VAR dep IN ValueExpression:GetTableDependencies(tableAliases)
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
        ENDIF
        IF PatternExpression != NULL
            FOREACH VAR dep IN PatternExpression:GetTableDependencies(tableAliases)
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
        ENDIF
        RETURN result
END CLASS

CLASS SqlBetweenExpressionContext INHERIT SqlExpressionContext
    PROPERTY ValueExpression AS SqlExpressionContext AUTO
    PROPERTY LowerExpression AS SqlExpressionContext AUTO
    PROPERTY UpperExpression AS SqlExpressionContext AUTO
    PROPERTY IsNegated AS LOGIC AUTO
    PROPERTY IsFunctionCall AS LOGIC AUTO
    INTERNAL PROPERTY FunctionLeadingWhitespace AS STRING AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:ValueExpression != NULL
            visitor(SELF:ValueExpression)
        ENDIF
        IF SELF:LowerExpression != NULL
            visitor(SELF:LowerExpression)
        ENDIF
        IF SELF:UpperExpression != NULL
            visitor(SELF:UpperExpression)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        SELF:RenderRange(sb, NULL)
        RETURN

    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        SELF:RenderRange(sb, tableAliases)
        RETURN

    PRIVATE METHOD RenderRange(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        IF SELF:IsFunctionCall
            sb:Append(SELF:FunctionLeadingWhitespace):Append("BETWEEN(")
        ENDIF
        SELF:ValueExpression?:RenderStringWithFieldResolution(sb, tableAliases)
        sb:Append(IIF(SELF:IsFunctionCall, ", ", IIF(SELF:IsNegated, " NOT BETWEEN ", " BETWEEN ")))
        SELF:LowerExpression?:RenderStringWithFieldResolution(sb, tableAliases)
        sb:Append(IIF(SELF:IsFunctionCall, ", ", " AND "))
        SELF:UpperExpression?:RenderStringWithFieldResolution(sb, tableAliases)
        IF SELF:IsFunctionCall
            sb:Append(")")
        ENDIF
        RETURN
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        FOREACH VAR child IN <SqlExpressionContext>{ValueExpression, LowerExpression, UpperExpression}
            IF child != NULL
                FOREACH VAR dep IN child:GetTableDependencies(tableAliases)
                    IF !result:Contains(dep)
                        result:Add(dep)
                    ENDIF
                NEXT
            ENDIF
        NEXT
        RETURN result
END CLASS

CLASS SqlCastExpressionContext INHERIT SqlExpressionContext
    PROPERTY Expr AS SqlExpressionContext AUTO
    PROPERTY TargetTypeToken AS XTokenType AUTO
    PROPERTY TargetType AS STRING AUTO
    PROPERTY Width AS INT AUTO
    PROPERTY Precision AS INT AUTO
    PROPERTY HasWidth AS LOGIC AUTO
    PROPERTY HasPrecision AS LOGIC AUTO
    PROPERTY Nullable AS Nullable<LOGIC> AUTO
    CONSTRUCTOR()
        RETURN
    OVERRIDE METHOD ForEachChild(visitor AS Action<SqlExpressionContext>) AS VOID
        IF SELF:Expr != NULL
            visitor(SELF:Expr)
        ENDIF
        RETURN
    OVERRIDE METHOD RenderString(sb AS StringBuilder) AS VOID
        sb:Append("CAST(")
        IF Expr != NULL
            Expr:RenderString(sb)
        ENDIF
        sb:Append(" AS "):Append(TargetType)
        IF HasWidth
            sb:Append("("):Append(Width)
            IF HasPrecision
                sb:Append(","):Append(Precision)
            ENDIF
            sb:Append(")")
        ENDIF
        IF Nullable:HasValue
            sb:Append(IIF(Nullable:Value, " NULL", " NOT NULL"))
        ENDIF
        sb:Append(")")
    OVERRIDE METHOD RenderStringWithFieldResolution(sb AS StringBuilder, tableAliases AS IDictionary<STRING,STRING>) AS VOID
        sb:Append("CAST(")
        IF Expr != NULL
            Expr:RenderStringWithFieldResolution(sb, tableAliases)
        ENDIF
        sb:Append(" AS "):Append(TargetType)
        IF HasWidth
            sb:Append("("):Append(Width)
            IF HasPrecision
                sb:Append(","):Append(Precision)
            ENDIF
            sb:Append(")")
        ENDIF
        IF Nullable:HasValue
            sb:Append(IIF(Nullable:Value, " NULL", " NOT NULL"))
        ENDIF
        sb:Append(")")
    OVERRIDE METHOD GetTableDependencies(tableAliases AS IDictionary<STRING,STRING>) AS IList<STRING>
        IF Expr != NULL
            RETURN Expr:GetTableDependencies(tableAliases)
        ENDIF
        RETURN List<STRING>{}
END CLASS

END NAMESPACE
