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
    PRIVATE STATIC METHOD ExecuteOuterJoinSelect(source AS FoxSelectContext, ;
        workAreaSnapshot AS Dictionary<STRING,LONG>, ;
        inheritedNullTables AS Dictionary<STRING,LOGIC>, ;
        sourceWorkAreaScope AS SqlSourceWorkAreaScope, ;
        outerScope AS SqlCorrelationScope, ;
        resolvedLongFieldNames AS List<STRING>, subquery AS SqlSubqueryCursorExecution, ;
        hasVolatileExpressions AS LOGIC, sourceSet AS SqlSelectSourceSet) AS VOID
        VAR resultAlias := SelectResultAlias(source)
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
            IF CanBindSelectFields(source, sourceSet:TableNames, directScope)
                runtimeState:DirectFieldScope := directScope
            ENDIF
        ENDIF
        VAR rows := BuildLeftJoinRows(source, FALSE, runtimeState, outerScope, stream, ;
            NULL, TRUE, FALSE, hasVolatileExpressions)
        IF rows != NULL
            runtimeState:OuterJoinRows := SqlSelectOuterRows{sourceSet:TableNames, runtimeState, rows}
        ELSE
            runtimeState:ResetNullState(source:TableList)
        ENDIF
        ExecuteSelectCore(source, runtimeState, subquery, sourceWorkAreaScope, outerScope, ;
            resolvedLongFieldNames, hasVolatileExpressions)
        IF subquery == NULL .OR. !subquery:Result:IsPrepared
            DbSelectArea(resultAlias)
        ENDIF
        RETURN
END CLASS

END NAMESPACE
