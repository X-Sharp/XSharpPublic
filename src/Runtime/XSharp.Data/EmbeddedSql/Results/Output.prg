//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD FinishSelectRows(state AS SqlSelectExecutionState, outputPlan AS SqlSelectOutputPlan) AS VOID
        VAR collector := outputPlan:Collector
        VAR writer := outputPlan:Writer
        collector:TopRows?:Finish()
        collector:TopRows := NULL
        IF collector:BufferRows
            IF !writer:CursorCreated
                FOREACH VAR row IN collector:OrderedRows
                    IF writer:Resolve(row:Values)
                        EXIT
                    ENDIF
                NEXT
                writer:Create()
            ENDIF
            IF state:AccessPlan:RowSource IS ISqlOrderedAccess VAR indexedOrder
                indexedOrder:SortIfNeeded(collector:OrderedRows:Count)
            ELSEIF outputPlan:HasOrderBy
                collector:OrderedRows:Order(SqlSelectResultRowComparer{state:SelectContext:OrderByClause})
            ENDIF
            outputPlan:WriteOrderedRows(collector:RowsToWrite(outputPlan))
            collector:OrderedRows:Dispose()
        ELSEIF !writer:CursorCreated
            writer:FlushPending()
        ENDIF
        RETURN

    PRIVATE STATIC METHOD FinalizeSelectExecution(state AS SqlSelectExecutionState) AS VOID
        VAR outputPlan := state:OutputPlan
        FinishSelectRows(state, outputPlan)
        outputPlan:Writer:ValidateReplacement()
        state:SourceSet:CloseNewlyOpenedSources()
        state:SourceWorkAreaScope?:Dispose()

        outputPlan:Writer:Publish()
        RETURN

    PRIVATE STATIC METHOD ReadLegacySchema(schema AS ARRAY) AS SqlFieldDefinition[]
        VAR fields := SqlFieldDefinition[]{ALen(schema)}
        FOR LOCAL position := 1 AS INT TO fields:Length
            fields[position] := SqlFieldDefinition.FromLegacy(schema[position])
        NEXT
        RETURN fields

    STATIC METHOD AppendSelectResult(resultTable AS STRING, fieldList AS ARRAY, sourceValues AS USUAL[]) AS VOID
        VAR resultRdd := SqlWorkarea.GetRddRequired(resultTable, "SELECT result cursor")
        SqlCursor.AppendResult(resultRdd, ReadLegacySchema(fieldList), sourceValues)
        RETURN

END CLASS

END NAMESPACE
