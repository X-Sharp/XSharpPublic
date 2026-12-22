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

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD ExecuteJoinedSelect(state AS SqlSelectExecutionState, workAreaSnapshot AS Dictionary<STRING,LONG>, ;
        outerScope AS SqlCorrelationScope, resolvedLongFieldNames AS List<STRING>, ;
        subquery AS SqlSubqueryCursorExecution, hasVolatileExpressions AS LOGIC) AS VOID
        VAR source := state:SelectContext
        VAR inheritedNullTables := state:OuterJoinState?:NullExtendedTables ?? outerScope?:BuildInheritedNullExtendedTables(source:TableList)
        VAR resultAlias := state:OutputPlan:ResultTable
        VAR stream := outerScope == NULL
        IF subquery != NULL .AND. subquery:Kind == SqlInMemorySubqueryKind.Exists
            VAR aliases := SqlAliasScope{source:TableAliases, outerScope?:AliasScope}
            source := PrepareExistsSelect(source, aliases, REF subquery)
            stream := subquery != NULL
        ENDIF
        VAR runtimeState := CreateOuterJoinRuntimeState(source, -1, workAreaSnapshot, inheritedNullTables)
        IF outerScope == NULL .AND. subquery == NULL .AND. runtimeState:NullExtendedTables == NULL .AND. ;
           !source:HasNestedJoinGroups
            VAR directScope := SqlAliasScope{source:TableAliases}
            IF CanBindSelectFields(source, state:TableNames, directScope)
                runtimeState:DirectFieldScope := directScope
            ENDIF
        ENDIF
        VAR rows := BuildLeftJoinRows(source, FALSE, runtimeState, outerScope, stream, ;
            NULL, TRUE, FALSE, hasVolatileExpressions)
        IF rows != NULL
            runtimeState:OuterJoinRows := SqlSelectOuterRows{state:TableNames, runtimeState, rows}
        ELSE
            runtimeState:ResetNullState(source:TableList)
        ENDIF

        // ON callbacks may change work areas or replace the destination. Rebind
        // after join preparation while the original source owner remains alive.
        state:SelectContext := source
        state:OuterJoinState := runtimeState
        state:HasOuterJoin := HasOuterJoin(source)
        state:HasStarSelection := ContainsWildcardSelection(source:SelectList)
        state:SourceSet := SqlSelectSourceSet.OpenAll(source:TableList)
        LOCAL executionFailure := NULL AS Exception
        TRY
            BindSelectTarget(state)
            ExecutePreparedSelect(state, subquery, outerScope, resolvedLongFieldNames, hasVolatileExpressions, FALSE)
        CATCH failure AS Exception
            executionFailure := failure
            THROW
        FINALLY
            state:SourceSet:CloseNewlyOpenedSources(executionFailure)
        END TRY
        IF subquery == NULL .OR. !subquery:Result:IsPrepared
            DbSelectArea(resultAlias)
        ENDIF
        RETURN
END CLASS

END NAMESPACE
