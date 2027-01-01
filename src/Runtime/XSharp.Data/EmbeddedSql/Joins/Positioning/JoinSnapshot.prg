//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlJoinSnapshot
    INTERNAL STATIC METHOD Capture(selectCtx AS FoxSelectContext) AS Dictionary<STRING,LONG>
        VAR result := Dictionary<STRING,LONG>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR sourceName IN selectCtx:TableList
            IF !result:ContainsKey(sourceName)
                VAR rdd := SqlWorkarea.TryGetRdd(sourceName)
                IF rdd != NULL
                    result[sourceName] := (LONG)rdd:RecNo
                ENDIF
            ENDIF
        NEXT
        RETURN result

    INTERNAL STATIC METHOD ForNode(node AS FoxSelectFromNode, ;
        selectCtx AS FoxSelectContext, leftLeaves AS IList<INT>, rightLeaves AS IList<INT>, ;
        runtimeState AS SqlOuterJoinRuntimeState) AS List<KeyValuePair<STRING,LONG>>
        IF !EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled() .OR. ;
           runtimeState == NULL .OR. runtimeState:WorkAreaRecordSnapshot == NULL .OR. ;
           node == NULL .OR. node:OnClause == NULL
            RETURN NULL
        ENDIF
        VAR inScopeLeaves := HashSet<INT>{leftLeaves}
        inScopeLeaves:UnionWith(rightLeaves)
        RETURN Targets(selectCtx, node:OnClause, runtimeState, selectCtx:TableList:Count, inScopeLeaves)

    /// Precomputes out-of-scope comma-group sources and their snapshot record
    /// numbers once per join step so inner row loops avoid repeated AST walks.
    INTERNAL STATIC METHOD ForStep(selectCtx AS FoxSelectContext, ;
        joinIndex AS INT, runtimeState AS SqlOuterJoinRuntimeState) AS List<KeyValuePair<STRING,LONG>>
        IF !EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled() .OR. ;
           runtimeState == NULL .OR. runtimeState:WorkAreaRecordSnapshot == NULL .OR. ;
           joinIndex < 0 .OR. joinIndex >= selectCtx:Joins:Count .OR. ;
           selectCtx:Joins[joinIndex]:OnClause == NULL
            RETURN NULL
        ENDIF

        // A comma starts a new table expression. Earlier comma groups are outside
        // the operands of joins in the current group and VFP reads their current row.
        LOCAL scopeStart := 0 AS INT
        FOR LOCAL previousJoin := joinIndex - 1 AS INT DOWNTO 0
            IF selectCtx:Joins[previousJoin]:IsCommaSource
                scopeStart := previousJoin + 1
                EXIT
            ENDIF
        NEXT
        IF scopeStart == 0
            RETURN NULL
        ENDIF

        RETURN Targets(selectCtx, selectCtx:Joins[joinIndex]:OnClause, runtimeState, scopeStart)

    PRIVATE STATIC METHOD Targets(selectCtx AS FoxSelectContext, onClause AS SqlExpressionContext, ;
        runtimeState AS SqlOuterJoinRuntimeState, limit AS INT, inScopeLeaves := NULL AS HashSet<INT>) AS List<KeyValuePair<STRING,LONG>>
        LOCAL targets := NULL AS List<KeyValuePair<STRING,LONG>>
        FOREACH VAR dependency IN onClause:GetTableDependencies(selectCtx:TableAliases)
            FOR VAR sourceIndex := 0 TO limit - 1
                IF !String.Equals(selectCtx:TableList[sourceIndex], dependency, StringComparison.OrdinalIgnoreCase)
                    LOOP
                ENDIF
                IF (inScopeLeaves == NULL .OR. !inScopeLeaves:Contains(sourceIndex)) .AND. ;
                   runtimeState:WorkAreaRecordSnapshot:TryGetValue(dependency, OUT VAR recordNumber) .AND. recordNumber > 0
                    targets ??= List<KeyValuePair<STRING,LONG>>{}
                    targets:Add(KeyValuePair<STRING,LONG>{dependency, recordNumber})
                ENDIF
                EXIT
            NEXT
        NEXT
        RETURN targets

    INTERNAL STATIC METHOD Apply(targets AS List<KeyValuePair<STRING,LONG>>, ;
        runtimeState := NULL AS SqlOuterJoinRuntimeState) AS VOID
        IF targets == NULL
            RETURN
        ENDIF
        FOREACH VAR target IN targets
            runtimeState?:SetNullExtended(target:Key, FALSE)
            VAR rdd := SqlWorkarea.TryGetRdd(target:Key)
            IF rdd != NULL
                SqlWorkarea.GoToChecked(rdd, (DWORD)target:Value)
            ENDIF
        NEXT
        RETURN
END CLASS

END NAMESPACE
