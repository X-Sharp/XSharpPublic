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

INTERNAL SEALED PARTIAL CLASS SqlGroupedJoin
    PRIVATE Query AS FoxSelectContext
    PRIVATE Rdds AS IRdd[]
    PRIVATE Records AS List<LONG>[]
    PRIVATE Bundle AS SqlJoinPredicateBundle
    PRIVATE State AS SqlOuterJoinRuntimeState
    PRIVATE Physical AS LOGIC

    PRIVATE STATIC METHOD CanSeekLeaf(node AS FoxSelectFromNode) AS LOGIC
        RETURN node:RightNode:Kind == FoxSelectFromNodeKind.Source .AND. ;
            (node:JoinKind == FoxSelectJoinKind.Inner .OR. node:JoinKind == FoxSelectJoinKind.Left)

    PRIVATE METHOD LeafIndex(keys AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        leftTables AS List<STRING>, rightIndex AS INT, count AS INT) AS SqlIndexLookup
        IF count > (LONG)SELF:Rdds[rightIndex + 1]:RecCount
            RETURN NULL
        ENDIF
        VAR input := SqlJoinLookupInput{keys, NULL, aliases, leftTables, SELF:Query:TableList[rightIndex], ;
            SELF:State?:NullExtendedTables}
        RETURN SqlJoinLookupPlanner.TryCreateJoinIndexLookup(input, NULL, NULL)

    PRIVATE METHOD TupleLookup(keys AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        leftTables AS List<STRING>, rightTables AS List<STRING>, rightLeaves AS List<INT>, ;
        leftCount AS INT, rows AS SqlTupleRows) AS ISqlCandidateLookup
        IF keys == NULL
            RETURN NULL
        ENDIF
        VAR hash := SqlJoinLookupPlanner.TryCreateGroupedJoinHashLookup(keys, aliases, SELF:Query, ;
            SELF:Rdds, leftTables, rightTables, rightLeaves, rows, SELF:State)
        IF hash != NULL .OR. !SqlTemporaryIndexStore.Enabled
            RETURN hash
        ENDIF
        RETURN SqlTemporaryBinding.Tuples(SELF:Bundle:ChildScope, SELF:Query, keys, leftTables, rightTables, ;
            leftCount, rows, SELF:State:NullExtendedTables, ;
            { slot => SqlRowPosition.RestoreLeaves(SELF:Query:TableList, SELF:Rdds, rightLeaves, rows[slot - 1], SELF:State) })
END CLASS

END NAMESPACE
