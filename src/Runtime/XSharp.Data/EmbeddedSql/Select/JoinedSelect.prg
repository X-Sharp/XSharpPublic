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

INTERNAL SEALED PARTIAL CLASS SqlSelectExecutionState
    INTERNAL PreparedJoin AS SqlJoinResult

    PRIVATE METHOD ExecuteJoinedSelect(workAreaSnapshot AS Dictionary<STRING,LONG>, subquery AS SqlSubqueryCursorExecution) AS VOID
        VAR outerScope := SELF:_outerScope
        VAR source := SELF:SelectContext
        VAR inheritedNullTables := outerScope?:BuildInheritedNullExtendedTables(source:TableList)
        VAR resultAlias := SELF:OutputPlan:Writer:Destination:ResultTable
        VAR stream := outerScope == NULL
        IF subquery != NULL .AND. subquery:Kind == SqlInMemorySubqueryKind.Exists
            VAR aliases := SqlAliasScope{source:TableAliases, outerScope?:AliasScope}
            source := SqlSubqueryEligibility.PrepareExistsSelect(source, aliases, REF subquery)
            stream := subquery != NULL
        ENDIF
        VAR runtimeState := SqlOuterJoinRuntimeState.Create(source, -1, workAreaSnapshot, inheritedNullTables)
        IF outerScope == NULL .AND. subquery == NULL .AND. runtimeState:NullExtendedTables == NULL .AND. ;
           !source:HasNestedJoinGroups
            VAR directScope := SqlAliasScope{source:TableAliases}
            IF SqlOptimizationEligibility.CanBindSelectFields(source, SELF:TableNames, directScope)
                runtimeState:DirectFieldScope := directScope
            ENDIF
        ENDIF
        SELF:PreparedJoin := SqlJoinExecution.ForSelect(source, runtimeState, outerScope, stream, SELF:_volatile)
        LOCAL executionFailure := NULL AS Exception
        TRY
            SELF:PreparedJoin:Bind(SELF:TableNames, runtimeState)
            SELF:RunJoinedSource(source, runtimeState, subquery)
        CATCH failure AS Exception
            executionFailure := failure
            THROW
        FINALLY
            SELF:PreparedJoin:Tuples?:Dispose()
            SqlJoinResult.Release(REF SELF:PreparedJoin:Source, executionFailure)
        END TRY
        IF subquery == NULL .OR. !subquery:Result:Execution:IsPrepared
            DbSelectArea(resultAlias)
        ENDIF
        RETURN

    PRIVATE METHOD RunJoinedSource(source AS FoxSelectContext, runtimeState AS SqlOuterJoinRuntimeState, ;
        subquery AS SqlSubqueryCursorExecution) AS VOID
        // ON callbacks may change work areas or replace the destination. Rebind
        // after join preparation while the original source owner remains alive.
        SELF:SelectContext := source
        SELF:OuterJoinState := runtimeState
        SELF:HasOuterJoin := SqlQueryFacts.HasOuterJoin(source)
        SELF:HasStarSelection := SqlQueryFacts.ContainsWildcardSelection(source:SelectList)
        SELF:SourceSet := SqlSelectSourceSet.OpenAll(source:TableList)
        LOCAL executionFailure := NULL AS Exception
        TRY
            SELF:OutputPlan:BindTarget(SELF:SelectContext, SELF:TableNames)
            SELF:ExecutePreparedSelect(subquery, FALSE)
        CATCH failure AS Exception
            executionFailure := failure
            THROW
        FINALLY
            SELF:SourceSet:CloseNewlyOpenedSources(executionFailure)
        END TRY
        RETURN
END CLASS

END NAMESPACE
