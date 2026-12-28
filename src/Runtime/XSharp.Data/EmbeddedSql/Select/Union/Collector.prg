//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STRUCTURE SqlUnionCollector
    INTERNAL Fields AS SqlFieldDefinition[]
    PRIVATE _plan AS SqlUnionPlan
    PRIVATE _rows AS SqlValueRows
    PRIVATE _seen AS SqlKeySet
    PRIVATE _equality AS SqlEqualityValueComparer
    PRIVATE _intermediate AS List<SqlFieldDefinition[]>

    INTERNAL CONSTRUCTOR(plan AS SqlUnionPlan)
        SELF:_plan := plan
        SELF:Fields := NULL
        SELF:_rows := IIF(plan:StreamAll, NULL, SqlValueRows{})
        SELF:_seen := NULL
        SELF:_equality := NULL
        SELF:_intermediate := IIF(plan:StreamAll .AND. plan:Query:UnionBranches:Count > 1, List<SqlFieldDefinition[]>{}, NULL)

    INTERNAL METHOD Collect(branch REF SqlUnionBranch, index AS INT) AS VOID
        VAR source := branch:Cursor:Rdd
        SqlWorkarea.SelectAreaFast(source:Area)
        VAR sourceFields := SqlCursorSchema.Read(source)
        VAR deduplicate := index > 0 .AND. !SELF:_plan:Query:UnionAll[index - 1]
        IF index == 0
            SELF:Fields := sourceFields
        ELSE
            IF SqlUnionSchema.MergeUnionSchemas(SELF:Fields, sourceFields, SELF:_rows)
                SELF:ResetKeys()
            ENDIF
            IF deduplicate .AND. !System.Array.TrueForAll(SELF:Fields, { column => SqlUnionSchema.CanDeduplicateUnionField(column) })
                THROW SqlErrors.Create(SqlErrorCode.InvalidLargeFieldOperation, "UNION cannot compare Memo, General or Blob fields")
            ENDIF
        ENDIF
        IF SELF:_plan:StreamAll
            // Streaming still applies intermediate conversions, e.g. N(6,0) UNION ALL B(0) UNION ALL N(6,2).
            IF index > 0 .AND. index < SELF:_plan:Query:UnionBranches:Count
                SELF:_intermediate:Add((SqlFieldDefinition[])SELF:Fields:Clone())
            ENDIF
            RETURN
        ENDIF
        SqlWorkarea.GoTopChecked(source)
        DO WHILE !source:EoF
            VAR values := USUAL[]{sourceFields:Length}
            SqlUnionSchema.ReadNextUnionRow(source, values, SELF:Fields, branch:Raw)
            SELF:_rows:Add(values)
        ENDDO
        branch:ReleaseValues()
        IF deduplicate
            // A callback can change the collation between branches.
            VAR current := SqlEqualityValueComparer.Instance
            IF SELF:_seen == NULL .OR. current != SELF:_equality
                SELF:ResetKeys()
                SELF:_equality := current
                SELF:_seen := SqlKeySet{SqlEqualityKeyComparer{}}
            ENDIF
            SELF:_seen:Deduplicate(SELF:_rows, { row => row })
            IF !SELF:_plan:Optimize .OR. index == SELF:_plan:LastDistinct
                SELF:ResetKeys()
            ENDIF
        ENDIF
        RETURN

    PRIVATE METHOD ResetKeys() AS VOID
        VAR keys := SELF:_seen
        SELF:_seen := NULL
        keys?:Dispose()
        RETURN

    INTERNAL METHOD Close(failures REF List<Exception>) AS VOID
        TRY
            SELF:ResetKeys()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        TRY
            SELF:_rows?:Dispose()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        RETURN

    INTERNAL METHOD WriteRows(writer AS SqlResultWriter, branches AS SqlUnionBranch[], longNames AS List<STRING>) AS VOID
        VAR rdd := writer:WriteRdd
        IF SELF:_plan:StreamAll
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.StreamingUnionAll)
            VAR values := USUAL[]{SELF:Fields:Length}
            FOR VAR i := 1 TO branches:Length
                VAR source := branches[i]:Cursor:GetRddRequired()
                SqlWorkarea.GoTopChecked(source)
                DO WHILE !source:EoF
                    SqlUnionSchema.ReadNextUnionRow(source, values, SELF:Fields, branches[i]:Raw, SELF:_intermediate, i - 1)
                    writer:AppendRow(rdd, values)
                ENDDO
                branches[i]:ReleaseValues()
            NEXT
        ELSEIF SELF:_plan:Query:OrderByClause:Count > 0
            WriteOrderedUnionRows(rdd, writer, SELF:_rows, SELF:_plan:Query:OrderByClause, longNames)
        ELSE
            FOREACH VAR row IN SELF:_rows
                writer:AppendRow(rdd, row)
            NEXT
        ENDIF
        RETURN

    // Blank padding is insignificant for ordering, but remains part of the value.
    PRIVATE STATIC METHOD UnionOrderKey(value AS USUAL, column AS SqlFieldDefinition) AS USUAL
        IF column:FieldType == DbFieldType.VarChar .AND. value:IsString
            RETURN ((STRING)value):TrimEnd(c' ')
        ENDIF
        RETURN value

    PRIVATE STATIC METHOD WriteOrderedUnionRows(resultRdd AS IRdd, plan AS SqlResultWriter, ;
        unionRows AS SqlValueRows, orderByClause AS IList<FoxOrderByItem>, ;
        longFieldNames := NULL AS List<STRING>) AS VOID
        LOCAL orderCount := orderByClause:Count AS INT
        LOCAL orderFieldIndices := INT[]{orderCount} AS INT[]
        FOR LOCAL orderIndex := 0 AS INT TO orderCount - 1
            VAR fieldIndex := ResolveUnionOrderField(orderByClause[orderIndex]:Expression, plan:Schema:FieldList, longFieldNames)
            orderFieldIndices[orderIndex + 1] := fieldIndex
        NEXT

        LOCAL compare := { a, b =>
            FOR VAR i := 1 TO orderCount
                VAR field := orderFieldIndices[i]
                VAR column := plan:Schema:FieldList[field]
                VAR difference := SqlKeySemantics.CompareKeyValues(UnionOrderKey(a[field], column), UnionOrderKey(b[field], column))
                IF difference != 0
                    RETURN IIF(orderByClause[i - 1]:Descending, -difference, difference)
                ENDIF
            NEXT
            RETURN 0
        } AS Comparison<USUAL[]>
        unionRows:VisitOrdered(compare, { row => plan:AppendRow(resultRdd, row) })
        RETURN

    PRIVATE STATIC METHOD ResolveUnionOrderField(expression AS SqlExpressionContext, schema AS SqlFieldDefinition[], ;
        longFieldNames := NULL AS List<STRING>) AS INT
        IF SqlExpressionAnalysis.TryOrdinal(expression, OUT VAR ordinal)
            IF ordinal >= 1 .AND. ordinal <= schema:Length
                RETURN ordinal
            ENDIF
            THROW SqlErrors.Create(SqlErrorCode.InvalidOrderByClause, "UNION ORDER BY ordinal is outside the result column range")
        ENDIF
        IF !(SqlExpressionContext.Unwrap(expression) IS SqlNameExpressionContext VAR nameExpression) .OR. ;
            !String.IsNullOrEmpty(nameExpression:Table)
            THROW SqlErrors.Create(SqlErrorCode.InvalidOrderByClause, ;
                "UNION ORDER BY must refer to a result column or ordinal: " + expression:ToString())
        ENDIF
        VAR requestedName := nameExpression:Name
        FOR LOCAL fieldIndex := 1 AS INT TO (INT)schema:Length
            LOCAL field := schema[fieldIndex] AS SqlFieldDefinition
            IF String.Equals(field:Name, requestedName, StringComparison.OrdinalIgnoreCase) .OR. ;
               (String.Equals(field:Alias, requestedName, StringComparison.OrdinalIgnoreCase)) .OR. ;
               (longFieldNames != NULL .AND. fieldIndex <= longFieldNames:Count .AND. ;
                String.Equals(longFieldNames[fieldIndex - 1], requestedName, StringComparison.OrdinalIgnoreCase))
                RETURN fieldIndex
            ENDIF
        NEXT
        THROW SqlColumnValidation.MissingColumn(requestedName)
END STRUCTURE

END NAMESPACE
