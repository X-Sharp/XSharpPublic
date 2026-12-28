//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING System.Text.RegularExpressions
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlProjectionNames
    PRIVATE STATIC METHOD SanitizeProjectionName(rawName AS STRING, maxNameLength AS INT) AS STRING
        LOCAL result := Regex.Replace(rawName, "[^a-zA-Z0-9_]", "_") AS STRING
        IF result:Length > 0 .AND. !Char.IsLetter(result[0]) .AND. result[0] != c'_'
            result := "_" + result
        ENDIF
        IF maxNameLength > 0 .AND. result:Length > maxNameLength
            result := result:Substring(0, maxNameLength)
        ENDIF
        RETURN result

    PRIVATE STATIC METHOD TryGetNamedProjectionBaseName(expr AS SqlExpressionContext, ;
        maxNameLength AS INT, baseName OUT STRING) AS LOGIC
        baseName := NULL
        IF expr IS SqlNameExpressionContext VAR nameCtx .AND. !String.IsNullOrWhiteSpace(nameCtx:Name)
            baseName := SanitizeProjectionName(nameCtx:Name, maxNameLength)
            RETURN !String.IsNullOrEmpty(baseName)
        ELSEIF expr IS SqlAggregateExpressionContext VAR aggregate
            LOCAL functionName AS STRING
            SWITCH aggregate:FunctionToken:Type
            CASE XTokenType.COUNT
            CASE XTokenType.CNT
                functionName := "CNT"
            CASE XTokenType.SUM
                functionName := "SUM"
            CASE XTokenType.AVG
                functionName := "AVG"
            CASE XTokenType.MIN
                functionName := "MIN"
            CASE XTokenType.MAX
                functionName := "MAX"
            OTHERWISE
                functionName := aggregate:FunctionToken:Text:ToUpperInvariant()
            END SWITCH
            IF aggregate:IsStar
                baseName := SanitizeProjectionName(functionName, maxNameLength)
                RETURN TRUE
            ENDIF
            VAR unwrappedArg := SqlExpressionContext.Unwrap(aggregate:Argument)
            IF unwrappedArg IS SqlNameExpressionContext VAR aggregateName .AND. ;
               !String.IsNullOrWhiteSpace(aggregateName:Name)
                baseName := SanitizeProjectionName(functionName + "_" + aggregateName:Name, maxNameLength)
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    INTERNAL STATIC METHOD Assign(projections AS List<SqlSelectProjection>) AS VOID
        LOCAL outputNames AS List<STRING>
        LOCAL longOutputNames AS List<STRING>
        LOCAL expressions := List<SqlExpressionContext>{projections:Count} AS List<SqlExpressionContext>
        LOCAL aliases := List<STRING>{projections:Count} AS List<STRING>
        LOCAL longAliases := NULL AS List<STRING>
        FOREACH VAR projection IN projections
            expressions:Add(projection:Expression)
            LOCAL longAlias := projection:Alias AS STRING
            IF String.IsNullOrWhiteSpace(longAlias) .AND. projection:Binding:Column != NULL .AND. ;
               !String.IsNullOrWhiteSpace(projection:Binding:Column:Alias) .AND. ;
               !String.Equals(projection:Binding:Column:Alias, projection:Binding:Column:Alias:Trim(), StringComparison.Ordinal)
                // Wildcard expressions already use the field alias. Only explicit aliases trim whitespace.
                longAlias := projection:Binding:Column:Alias
                longAliases ??= List<STRING>{aliases}
            ENDIF
            aliases:Add(projection:Alias)
            longAliases?:Add(longAlias)
        NEXT
        longOutputNames := ResolveSelectProjectionNames(expressions, longAliases ?? aliases, 0)
        outputNames := longOutputNames
        IF longAliases != NULL .OR. longOutputNames:Exists({ name => name:Length > 10 })
            outputNames := ResolveSelectProjectionNames(expressions, aliases)
        ENDIF
        FOR VAR index := 0 TO projections:Count - 1
            projections[index]:OutputName := outputNames[index]
            projections[index]:LongOutputName := longOutputNames[index]
        NEXT
        RETURN

    INTERNAL STATIC METHOD ResolveSelectProjectionNames(expressions AS IList<SqlExpressionContext>, ;
        aliases AS IList<STRING>, maxNameLength := 10 AS INT) AS List<STRING>
        LOCAL count := expressions:Count AS INT
        LOCAL baseNames := STRING[]{count} AS STRING[]
        LOCAL occurrenceCounts := Dictionary<STRING,INT>{StringComparer.OrdinalIgnoreCase} ;
            AS Dictionary<STRING,INT>
        FOR LOCAL i := 0 AS INT TO count - 1
            LOCAL baseName := NULL AS STRING
            IF i < aliases:Count .AND. !String.IsNullOrWhiteSpace(aliases[i])
                baseName := SanitizeProjectionName(aliases[i]:Trim(), maxNameLength)
            ELSEIF TryGetNamedProjectionBaseName(expressions[i], maxNameLength, OUT VAR namedBase)
                baseName := namedBase
            ENDIF
            IF !String.IsNullOrEmpty(baseName)
                baseNames[i + 1] := baseName
                IF occurrenceCounts:TryGetValue(baseName, OUT VAR occurrenceCount)
                    occurrenceCounts[baseName] := occurrenceCount + 1
                ELSE
                    occurrenceCounts[baseName] := 1
                ENDIF
            ENDIF
        NEXT

        // Reserve unique names first so a generated duplicate suffix cannot
        // collide with a separate projection that already has that name.
        LOCAL usedNames := HashSet<STRING>{StringComparer.OrdinalIgnoreCase} AS HashSet<STRING>
        LOCAL reservedForUnnamed := HashSet<STRING>{StringComparer.OrdinalIgnoreCase} AS HashSet<STRING>
        FOR LOCAL i := 1 AS INT TO count
            VAR baseName := baseNames[i]
            IF baseName == NULL
                LOOP
            ENDIF
            reservedForUnnamed:Add(baseName)
            IF occurrenceCounts[baseName] == 1
                usedNames:Add(baseName)
            ENDIF
        NEXT

        LOCAL duplicateOrdinals := Dictionary<STRING,INT>{StringComparer.OrdinalIgnoreCase} ;
            AS Dictionary<STRING,INT>
        LOCAL resolved := STRING[]{count} AS STRING[]
        FOR LOCAL i := 1 AS INT TO count
            VAR baseName := baseNames[i]
            IF baseName == NULL
                LOOP
            ENDIF
            IF occurrenceCounts[baseName] == 1
                resolved[i] := baseName
                LOOP
            ENDIF
            duplicateOrdinals:TryGetValue(baseName, OUT VAR ordinal)
            LOCAL candidate := SelectDuplicateProjectionName(baseName, ordinal, maxNameLength) AS STRING
            DO WHILE usedNames:Contains(candidate)
                ordinal++
                candidate := SelectDuplicateProjectionName(baseName, ordinal, maxNameLength)
            ENDDO
            duplicateOrdinals[baseName] := ordinal + 1
            usedNames:Add(candidate)
            reservedForUnnamed:Add(candidate)
            resolved[i] := candidate
        NEXT

        // Assign sequential VFP EXP_1/EXP_2 names to unnamed expressions, skipping
        // any name already claimed by explicit aliases or deduplicated columns.
        LOCAL unnamedOrdinal := 1 AS INT
        LOCAL result := List<STRING>{count} AS List<STRING>
        FOR LOCAL i := 1 AS INT TO count
            IF resolved[i] != NULL
                result:Add(resolved[i])
                LOOP
            ENDIF
            LOCAL candidate := "EXP_" + unnamedOrdinal:ToString() AS STRING
            DO WHILE reservedForUnnamed:Contains(candidate) .OR. usedNames:Contains(candidate)
                unnamedOrdinal++
                candidate := "EXP_" + unnamedOrdinal:ToString()
            ENDDO
            unnamedOrdinal++
            usedNames:Add(candidate)
            reservedForUnnamed:Add(candidate)
            result:Add(candidate)
        NEXT
        RETURN result

    PRIVATE STATIC METHOD SelectDuplicateProjectionName(baseName AS STRING, ordinal AS INT, ;
        maxNameLength := 10 AS INT) AS STRING
        LOCAL suffixLetters := "ABCDEFGHIJKLMNOPQRSTUVWXYZ" AS STRING
        LOCAL value := ordinal AS INT
        LOCAL alphaSuffix := "" AS STRING
        DO WHILE value >= 0
            VAR remainder := value % 26
            alphaSuffix := suffixLetters:Substring(remainder, 1) + alphaSuffix
            value := (INT)(value / 26) - 1
        ENDDO
        VAR suffix := "_" + alphaSuffix
        IF maxNameLength <= 0
            RETURN baseName + suffix
        ENDIF
        VAR prefixLength := Math.Max(0, maxNameLength - suffix:Length)
        RETURN baseName:Substring(0, Math.Min(baseName:Length, prefixLength)) + suffix

END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    INTERNAL STATIC METHOD ResolveCreateViewFieldNames(context AS FoxSelectContext) AS List<STRING>
        LOCAL fields := List<STRING>{} AS List<STRING>
        IF context == NULL
            RETURN fields
        ENDIF
        IF !SqlQueryFacts.ContainsWildcardSelection(context:SelectList)
            IF context:FieldSelectionList != NULL
                VAR expressions := List<SqlExpressionContext>{context:FieldSelectionList:Count}
                VAR aliases := List<STRING>{context:FieldSelectionList:Count}
                FOREACH VAR selection IN context:FieldSelectionList
                    expressions:Add(selection:Expression)
                    aliases:Add(selection:Alias)
                NEXT
                RETURN SqlProjectionNames.ResolveSelectProjectionNames(expressions, aliases, 0)
            ENDIF
            RETURN fields
        ENDIF

        VAR resources := SqlStatementResources{context, FALSE}
        resources:Opened := List<SqlOwnedCursor>{}
        LOCAL statementFailure := NULL AS Exception
        TRY
            resources:Derived:Materialize("CVDT", TRUE)
            resources:Sources:OpenDuplicateSources()
            VAR tableNames := List<STRING>{context:TableList:Count}
            FOREACH VAR tableName IN context:TableList
                IF !SqlSelectSourceSet.TryAcquire(tableName, resources:Opened, "view source", OUT VAR actual)
                    THROW Error{"Could not open CREATE VIEW source table: " + tableName}
                ENDIF
                tableNames:Add(actual)
            NEXT

            VAR schemaCache := Dictionary<STRING, SqlFieldDefinition[]>{StringComparer.OrdinalIgnoreCase}
            VAR projections := SqlProjectionExpansion.ExpandSelectWildcards(context, tableNames, schemaCache)
            VAR expressions := List<SqlExpressionContext>{projections:Count}
            VAR aliases := List<STRING>{projections:Count}
            FOREACH VAR projection IN projections
                expressions:Add(projection:Expression)
                aliases:Add(projection:Alias)
            NEXT
            RETURN SqlProjectionNames.ResolveSelectProjectionNames(expressions, aliases)
        CATCH failure AS Exception
            statementFailure := failure
            THROW
        FINALLY
            resources:Release(statementFailure)
        END TRY
END CLASS

END NAMESPACE
