//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlInMemorySubquery
    INTERNAL STATIC METHOD TryExecute(query AS FoxSelectContext, kind AS SqlInMemorySubqueryKind, ;
        outerScope AS SqlCorrelationScope, correlated AS LOGIC, result AS SqlSubqueryResult, ;
        ignoreUnionBranches := FALSE AS LOGIC) AS LOGIC
        IF result:Strategy:InMemoryPlanUnavailable .OR. !SqlInMemoryPlanner.IsSimple(query, kind, ignoreUnionBranches)
            RETURN FALSE
        ENDIF

        VAR rawInnerTable := (STRING)query:TableList[0]
        IF SqlWorkarea.TryGetRdd(rawInnerTable) IS IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1
            RETURN FALSE
        ENDIF
        VAR reserved := IIF(correlated .AND. outerScope != NULL, outerScope:CollectAllTableNames(), NULL)
        IF reserved == NULL .OR. !SqlSourceBinding.ContainsName(reserved, rawInnerTable)
            VAR cachedPlan := result:Strategy:InMemoryPlan
            IF cachedPlan == NULL
                IF !SqlWorkAreaScope.TryEnter(rawInnerTable, OUT VAR buildAreaScope, OUT VAR buildRdd)
                    RETURN FALSE
                ENDIF
                TRY
                    VAR aliasScope := SqlAliasScope{query:TableAliases, IIF(correlated, outerScope?:AliasScope, NULL)}
                    LOCAL liveNulls := IIF(correlated, outerScope?:NullExtendedTables, NULL) AS Dictionary<STRING,LOGIC>
                    IF !SqlInMemoryPlanner.TryBuild(query, kind, aliasScope, rawInnerTable, buildRdd, ;
                        liveNulls, OUT cachedPlan, outerScope, ;
                        correlated .AND. outerScope?:HasVolatileExpressions == TRUE)
                        result:Strategy:InMemoryPlanUnavailable := TRUE
                        RETURN FALSE
                    ENDIF
                    IF correlated .AND. cachedPlan:BoundSource != NULL .AND. cachedPlan:InnerBitmap == NULL .AND. ;
                       cachedPlan:AggregationContext?:DirectAccess:IndexRange == NULL .AND. cachedPlan:ProbeAliases == NULL
                        cachedPlan:Lookup := SqlCorrelationBinding.BindTemporary(query, outerScope, aliasScope)
                    ENDIF
                    result:Strategy:InMemoryPlan := cachedPlan
                FINALLY
                    buildAreaScope:Restore()
                END TRY
            ENDIF
            RETURN RunInMemorySubqueryScan(cachedPlan, kind, result)
        ENDIF

        VAR sourceWorkAreaScope := SqlSourceWorkAreaScope{query}
        TRY
            sourceWorkAreaScope:OpenDuplicateSources(reserved, !outerScope:IsDml)
            VAR inheritedNulls := outerScope:BuildInheritedNullExtendedTables(query:TableList)
            VAR innerTable := (STRING)query:TableList[0]
            VAR aliasScope := SqlAliasScope{query:TableAliases, outerScope:AliasScope}
            IF !SqlSubqueryPosition.TryEnter(innerTable, OUT VAR position, OUT VAR innerRdd)
                RETURN FALSE
            ENDIF
            TRY
                IF !SqlInMemoryPlanner.TryBuild(query, kind, aliasScope, innerTable, innerRdd, ;
                    inheritedNulls, OUT VAR ephemeralPlan, outerScope)
                    RETURN FALSE
                ENDIF
                RETURN SqlInMemoryScan.Run(ephemeralPlan, innerRdd, kind, result)
            FINALLY
                position:Restore()
            END TRY
        FINALLY
            sourceWorkAreaScope:Dispose()
        END TRY

    PRIVATE STATIC METHOD RunInMemorySubqueryScan(plan AS SqlInMemorySubqueryPlan, kind AS SqlInMemorySubqueryKind, ;
        result AS SqlSubqueryResult) AS LOGIC
        IF !SqlSubqueryPosition.TryEnter(plan:InnerTable, OUT VAR position, OUT VAR innerRdd)
            RETURN FALSE
        ENDIF
        TRY
            IF plan:BoundSource != NULL .AND. !Object.ReferenceEquals(plan:BoundSource, innerRdd)
                result:Strategy:InMemoryPlan := NULL
                RETURN FALSE
            ENDIF
            RETURN SqlInMemoryScan.Run(plan, innerRdd, kind, result)
        FINALLY
            position:Restore()
        END TRY

END CLASS
END NAMESPACE
