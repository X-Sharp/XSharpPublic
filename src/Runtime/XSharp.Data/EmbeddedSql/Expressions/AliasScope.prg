//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Data.Sql
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Parsers

// A duplicate source has a temporary work area but retains its original table
// name for lexical lookup. Keep those names out of the explicit alias keys.
INTERNAL SEALED CLASS SqlBoundSourceAliases INHERIT Dictionary<STRING,STRING>
    INTERNAL INITONLY Sources AS SqlSourceWorkAreaScope
    INTERNAL INITONLY Original AS Dictionary<STRING,STRING>

    INTERNAL CONSTRUCTOR(sources AS SqlSourceWorkAreaScope)
        SUPER(StringComparer.OrdinalIgnoreCase)
        SELF:Sources := sources
        RETURN

    INTERNAL CONSTRUCTOR(aliases AS Dictionary<STRING,STRING>, sources AS SqlSourceWorkAreaScope)
        SUPER(aliases, aliases:Comparer)
        SELF:Sources := sources
        SELF:Original := aliases
        RETURN
END CLASS

/// Lexical alias scope chain for SQL name resolution (innermost scope first).
/// Implements IDictionary<STRING,STRING> so existing expression walkers forward
/// the scope chain unchanged while preserving lexical shadowing.
PUBLIC CLASS SqlAliasScope IMPLEMENTS IDictionary<STRING,STRING>
    PRIVATE STATIC INITONLY EmptyAliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase} AS IDictionary<STRING,STRING>

    PUBLIC INITONLY TableAliases AS IDictionary<STRING,STRING>
    PUBLIC INITONLY Parent AS SqlAliasScope
    INTERNAL Sources AS SqlSourceWorkAreaScope

    PUBLIC CONSTRUCTOR(tableAliases AS IDictionary<STRING,STRING>, parent := NULL AS SqlAliasScope)
        SELF:TableAliases := IIF(tableAliases != NULL, tableAliases, EmptyAliases)
        SELF:Parent := parent
        SELF:Sources := parent?:Sources ?? (tableAliases ASTYPE SqlBoundSourceAliases)?:Sources
        RETURN

    INTERNAL STATIC METHOD IsMemoryVariable(qualifier AS STRING, aliases AS IDictionary<STRING,STRING>) AS LOGIC
        RETURN String.Equals(qualifier, "m", StringComparison.OrdinalIgnoreCase) .AND. ;
               (aliases == NULL .OR. !aliases:ContainsKey(qualifier))

    // Rendering and dependency discovery may refer to another open work area.
    // Direct bindings and correlation checks use the lexical scope alone.
    INTERNAL STATIC METHOD TryResolveQualifier(qualifier AS STRING, aliases AS IDictionary<STRING,STRING>, ;
        tableName OUT STRING) AS LOGIC
        tableName := NULL
        IF String.IsNullOrEmpty(qualifier)
            RETURN FALSE
        ENDIF
        IF aliases != NULL
            IF aliases:TryGetValue(qualifier, OUT tableName)
                RETURN TRUE
            ENDIF
            // SqlAliasScope.TryGetValue has already searched the underlying names.
            IF !(aliases IS SqlAliasScope) .AND. TryMatchTable(aliases, qualifier, OUT tableName)
                RETURN TRUE
            ENDIF
        ENDIF
        IF SqlWorkarea.TryGetRdd(qualifier) == NULL
            RETURN FALSE
        ENDIF
        tableName := qualifier
        RETURN TRUE

    INTERNAL STATIC METHOD HasTableName(aliases AS IDictionary<STRING,STRING>, qualifier AS STRING) AS LOGIC
        RETURN aliases != NULL .AND. !String.IsNullOrEmpty(qualifier) .AND. TryMatchTable(aliases, qualifier, OUT VAR _)

    PRIVATE STATIC METHOD TryMatchTable(aliases AS IDictionary<STRING,STRING>, qualifier AS STRING, ;
        tableName OUT STRING) AS LOGIC
        FOREACH VAR candidate IN aliases:Values
            IF String.Equals(candidate, qualifier, StringComparison.OrdinalIgnoreCase)
                tableName := candidate
                RETURN TRUE
            ENDIF
        NEXT
        IF aliases IS SqlBoundSourceAliases VAR bound .AND. bound:Original != NULL
            FOREACH VAR source IN bound:Original
                IF String.Equals(source:Value, qualifier, StringComparison.OrdinalIgnoreCase)
                    tableName := bound[source:Key]
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        tableName := NULL
        RETURN FALSE

    // Dependency discovery collects ambiguous matches. Rendering reports them as errors.
    INTERNAL STATIC METHOD TryResolveName(name AS SqlNameExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        tableName OUT STRING, ambiguousTables := NULL AS IList<STRING>) AS LOGIC
        IF !String.IsNullOrEmpty(name:Table)
            VAR sources := IIF(aliases IS SqlAliasScope VAR lexical, lexical:Sources, ;
                (aliases ASTYPE SqlBoundSourceAliases)?:Sources)
            IF sources?:WorkAreaFields != NULL .AND. sources:WorkAreaFields:TryGetValue(name, OUT tableName)
                RETURN TRUE
            ENDIF
            RETURN TryResolveQualifier(name:Table, aliases, OUT tableName)
        ENDIF
        IF aliases IS SqlAliasScope VAR scope
            RETURN scope:TryResolveUnqualifiedTable(name:Name, OUT tableName, OUT VAR _, ambiguousTables == NULL, ambiguousTables)
        ENDIF
        RETURN MatchFields(aliases, name:Name, FALSE, ambiguousTables == NULL, ambiguousTables, OUT tableName) == 1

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
            IF TryMatchTable(current:TableAliases, qualifier, OUT tableName)
                scopeDepth := depth
                RETURN TRUE
            ENDIF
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
            VAR matches := MatchFields(current:TableAliases, fieldName, TRUE, throwOnAmbiguous, matchingTablesOut, OUT tableName)
            IF matches > 0
                scopeDepth := depth
                RETURN matches == 1
            ENDIF
            current := current:Parent
            depth++
        ENDDO
        RETURN FALSE

    PRIVATE STATIC METHOD MatchFields(aliases AS IDictionary<STRING,STRING>, fieldName AS STRING, scoped AS LOGIC, ;
        throwOnAmbiguous AS LOGIC, matchingTablesOut AS IList<STRING>, tableName OUT STRING) AS INT
        tableName := NULL
        IF aliases == NULL .OR. aliases:Count == 0
            RETURN 0
        ENDIF
        // A lexical scope counts each work area once. Plain alias maps keep every entry.
        LOCAL seen := IIF(scoped, HashSet<STRING>{StringComparer.OrdinalIgnoreCase}, NULL) AS HashSet<STRING>
        VAR matchingTables := List<STRING>{}
        FOREACH VAR candidate IN aliases:Values
            IF String.IsNullOrEmpty(candidate) .OR. (seen != NULL .AND. !seen:Add(candidate))
                LOOP
            ENDIF
            VAR rdd := SqlWorkarea.TryGetRdd(candidate)
            IF rdd != NULL .AND. rdd:FieldIndex(fieldName) > 0
                matchingTables:Add(candidate)
            ENDIF
        NEXT
        IF matchingTables:Count == 1
            tableName := matchingTables[0]
        ELSEIF matchingTables:Count > 1
            IF throwOnAmbiguous
                THROW Error{ei"Ambiguous field reference '{fieldName}' exists in multiple tables: {String.Join(\", \", matchingTables)}"}
            ENDIF
            IF matchingTablesOut != NULL
                FOREACH VAR matchTable IN matchingTables
                    matchingTablesOut:Add(matchTable)
                NEXT
            ENDIF
        ENDIF
        RETURN matchingTables:Count

    PUBLIC METHOD TryResolveField(nameExpr AS SqlNameExpressionContext, tableName OUT STRING, scopeDepth OUT INT, ;
        throwOnAmbiguous := TRUE AS LOGIC) AS LOGIC
        tableName := NULL
        scopeDepth := -1
        IF nameExpr == NULL .OR. IsMemoryVariable(nameExpr:Table, SELF)
            RETURN FALSE
        ENDIF
        IF !String.IsNullOrEmpty(nameExpr:Table)
            IF SELF:Sources?:WorkAreaFields != NULL .AND. SELF:Sources:WorkAreaFields:TryGetValue(nameExpr, OUT tableName)
                RETURN TRUE
            ENDIF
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

    // Optimizer dependencies exclude memory variables, including those nested in expressions.
    INTERNAL STATIC METHOD GetEffectiveTableDependencies(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        CollectEffectiveTableDependencies(expression, tableAliases, result)
        RETURN result

    PRIVATE STATIC METHOD CollectEffectiveTableDependencies(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, result AS List<STRING>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpr
            IF nameExpr:IsMemoryVariable(tableAliases)
                RETURN
            ENDIF
            FOREACH VAR dep IN nameExpr:GetTableDependencies(tableAliases)
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
            RETURN
        ENDIF
        expression:ForEachChild({ child => CollectEffectiveTableDependencies(child, tableAliases, result) })
        RETURN

    INTERNAL STATIC METHOD FindFieldSource(aliases AS IDictionary<STRING,STRING>, fieldName AS STRING, ;
        tableName OUT STRING) AS IRdd
        tableName := NULL
        IF aliases != NULL
            FOREACH VAR candidate IN aliases:Values
                VAR rdd := SqlWorkarea.TryGetRdd(candidate)
                IF rdd != NULL .AND. rdd:FieldIndex(fieldName) > 0
                    tableName := candidate
                    RETURN rdd
                ENDIF
            NEXT
        ENDIF
        RETURN NULL

    INTERNAL STATIC METHOD HasField(aliases AS IDictionary<STRING,STRING>, fieldName AS STRING) AS LOGIC
        RETURN !String.IsNullOrEmpty(fieldName) .AND. FindFieldSource(aliases, fieldName, OUT VAR _) != NULL

    PUBLIC METHOD HasField(fieldName AS STRING) AS LOGIC
        IF String.IsNullOrEmpty(fieldName)
            RETURN FALSE
        ENDIF
        LOCAL current := SELF AS SqlAliasScope
        DO WHILE current != NULL
            IF FindFieldSource(current:TableAliases, fieldName, OUT VAR _) != NULL
                RETURN TRUE
            ENDIF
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

END NAMESPACE
