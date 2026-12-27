//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

// A count is valid only for the record count observed by its probe.
INTERNAL STRUCTURE SqlAggregateAccess
    INTERNAL RangeCount AS LONG
    INTERNAL RangeRecords AS LONG
    INTERNAL IndexRange AS SqlRangeBounds
    INTERNAL ExactBitmap AS RecordBitmap
END STRUCTURE

INTERNAL SEALED CLASS SqlAggregateExecution
    INTERNAL Plan AS SqlAggregatePlan
    INTERNAL Grouping AS SqlGroupingPlan
    INTERNAL Direct AS SqlDirectAggregatePlan
    INTERNAL DirectAccess AS SqlAggregateAccess
    INTERNAL Store AS SqlGroupStore
    INTERNAL SourceRdds AS IRdd[]
    INTERNAL InputValues AS USUAL[]
    INTERNAL ProbeAliases AS SqlAliasScope
    INTERNAL OrderedProbe AS SqlOrderedProbe

    INTERNAL CONSTRUCTOR(aggregates AS List<SqlAggregateExpressionContext>)
        SELF:Plan := SqlAggregatePlan{aggregates}
        SELF:Grouping:GroupExpressions := List<SqlExpressionContext>{}
        SELF:Grouping:GroupCodeBlocks := List<SqlExpressionPlan>{}
        SELF:Store := SqlGroupStore{SELF}
        SELF:DirectAccess:RangeCount := -1

    INTERNAL METHOD Accumulate(key AS USUAL[]) AS VOID
        SELF:Store:GetGroup(key, SELF):AddRow(SELF)
        RETURN

    INTERNAL METHOD AccumulateRow(tableNames AS IList<STRING>, outerJoinState := NULL AS SqlOuterJoinRuntimeState) AS VOID
        IF SELF:Store:LookupKey == NULL
            SELF:AccumulateGroupRow(SELF:Store:Rows[0], tableNames, outerJoinState)
            RETURN
        ENDIF
        VAR keyValues := SELF:Store:LookupKey
        FOR LOCAL keyIndex := 1 AS INT TO SELF:Grouping:GroupCodeBlocks:Count
            VAR plan := SELF:Grouping:GroupCodeBlocks[keyIndex - 1]
            VAR value := plan:Value()
            IF plan:CastField != NULL
                value := SqlSelectProjection.ConvertValue(value, SqlSelectProjection.NumericConversion(plan:Source, plan:CastField))
            ENDIF
            keyValues[keyIndex] := value
        NEXT
        SELF:AccumulateGroupRow(SELF:Store:GetGroup(keyValues, SELF), tableNames, outerJoinState)
        RETURN

    PRIVATE METHOD AccumulateGroupRow(group AS SqlAggregateGroup, ;
        tableNames AS IList<STRING>, outerJoinState AS SqlOuterJoinRuntimeState) AS VOID
        IF SELF:Grouping:NeedsSourcePositions .AND. group:InputCount == 0
            group:SourceRecordNumbers := SqlRowPosition.Capture(SELF:SourceRdds, tableNames:Count, tableNames, outerJoinState)
        ENDIF
        group:AddRow(SELF)
        RETURN
END CLASS

END NAMESPACE
