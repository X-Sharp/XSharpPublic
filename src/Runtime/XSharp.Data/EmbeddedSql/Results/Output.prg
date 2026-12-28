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
    PRIVATE STATIC METHOD FinalizeSelectExecution(state AS SqlSelectExecutionState) AS VOID
        VAR outputPlan := state:OutputPlan
        outputPlan:Collector:Finish(outputPlan, state:SelectContext:OrderByClause, state:AccessPlan:RowSource IS ISqlOrderedAccess)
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
