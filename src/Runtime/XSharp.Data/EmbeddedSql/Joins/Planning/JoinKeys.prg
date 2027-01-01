//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlJoinLookupPlanner
    INTERNAL STATIC METHOD CollectJoinEquiKeys(input AS SqlJoinLookupInput, complete OUT LOGIC) AS List<SqlEqualityKeyFieldPair>
        VAR rawKeys := List<SqlEqualityKeyFieldPair>{}
        VAR inner := <STRING>{input:InnerTable}
        VAR scope := IIF(input:TableAliases IS SqlAliasScope VAR aliases, aliases, SqlAliasScope{input:TableAliases})
        complete := input:OnClause == NULL .OR. SqlKeyBinding.Collect(input:OnClause, scope, input:OuterTables, inner, rawKeys)
        VAR onCount := rawKeys:Count
        IF input:WhereClause != NULL
            complete := SqlKeyBinding.Collect(input:WhereClause, scope, input:OuterTables, inner, rawKeys) .AND. complete
        ENDIF
        IF rawKeys:Count < 2
            RETURN rawKeys
        ENDIF
        // Keep the existing index preference: ON before WHERE, then source order.
        VAR keys := List<SqlEqualityKeyFieldPair>{rawKeys:Count}
        VAR seen := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        LOCAL start := 0 AS INT
        DO WHILE start < rawKeys:Count
            VAR limit := IIF(start < onCount, onCount, rawKeys:Count)
            FOREACH VAR table IN input:OuterTables
                FOR VAR i := start TO limit - 1
                    VAR pair := rawKeys[i]
                    IF String.Equals(table, pair:OuterTable, StringComparison.OrdinalIgnoreCase) .AND. ;
                       seen:Add(table + "." + pair:OuterField:Name + "=" + pair:InnerField:Name)
                        keys:Add(pair)
                    ENDIF
                NEXT
            NEXT
            start := limit
        ENDDO
        RETURN keys
END CLASS

END NAMESPACE
