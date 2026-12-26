//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

/// <summary>
/// Tracks enclosing lexical query scopes (innermost enclosing scope first) for
/// correlated subquery analysis, work-area isolation, and NULL-extended propagation.
/// </summary>
INTERNAL CLASS SqlCorrelationScope
    INTERNAL IsDml AS LOGIC
    INTERNAL CanProbeCorrelation AS LOGIC
    INTERNAL OutputQuery AS FoxSelectContext
    INTERNAL OuterPredicate AS SqlExpressionContext
    INTERNAL OuterSource AS IRdd
    INTERNAL OuterCount AS LONG
    INTERNAL OuterRecords AS List<LONG>
    PRIVATE _temporaryIndexes AS SqlTemporaryIndexStore
    INTERNAL PROPERTY TemporaryIndexes AS SqlTemporaryIndexStore GET ;
        SELF:_temporaryIndexes ??= SELF:Parent?:TemporaryIndexes ?? SqlTemporaryIndexStore{}
    INTERNAL LastLookup AS SqlCorrelationRecords
    INTERNAL HasVolatileExpressions AS LOGIC
    INTERNAL INITONLY OwnAliases AS Dictionary<STRING,STRING>
    INTERNAL INITONLY AliasScope AS SqlAliasScope
    INTERNAL INITONLY NullExtendedTables AS Dictionary<STRING,LOGIC>
    INTERNAL INITONLY Parent AS SqlCorrelationScope

    PRIVATE CONSTRUCTOR(ownAliases AS Dictionary<STRING,STRING>, ;
        nullExtendedTables AS Dictionary<STRING,LOGIC>, parent AS SqlCorrelationScope)
        SELF:OwnAliases := ownAliases
        SELF:Parent := parent
        SELF:IsDml := parent != NULL .AND. parent:IsDml
        SELF:HasVolatileExpressions := parent != NULL .AND. parent:HasVolatileExpressions
        SELF:AliasScope := SqlAliasScope{ownAliases, parent?:AliasScope}
        SELF:NullExtendedTables := nullExtendedTables
        RETURN

    INTERNAL STATIC METHOD Create(ownAliases AS Dictionary<STRING,STRING>, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>, ;
        parent := NULL AS SqlCorrelationScope) AS SqlCorrelationScope
        IF ownAliases == NULL .AND. parent == NULL
            RETURN NULL
        ENDIF
        RETURN SqlCorrelationScope{ownAliases, nullExtendedTables, parent}

    INTERNAL METHOD CollectAllTableNames() AS List<STRING>
        RETURN SELF:AliasScope:CollectAllTableNames()

    INTERNAL METHOD BuildInheritedNullExtendedTables(shadowedTables AS IList<STRING>) AS Dictionary<STRING,LOGIC>
        IF SELF:NullExtendedTables == NULL .OR. SELF:NullExtendedTables:Count == 0
            RETURN NULL
        ENDIF
        VAR inherited := Dictionary<STRING,LOGIC>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR entry IN SELF:NullExtendedTables
            LOCAL shadowed := FALSE AS LOGIC
            IF shadowedTables != NULL
                FOREACH VAR innerTable IN shadowedTables
                    IF String.Equals((STRING)innerTable, entry:Key, StringComparison.OrdinalIgnoreCase)
                        shadowed := TRUE
                        EXIT
                    ENDIF
                NEXT
            ENDIF
            IF !shadowed
                inherited[entry:Key] := entry:Value
            ENDIF
        NEXT
        RETURN IIF(inherited:Count > 0, inherited, NULL)
END CLASS

END NAMESPACE
