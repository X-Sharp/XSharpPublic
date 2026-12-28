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

INTERNAL STATIC CLASS SqlUnionOrdering
    // Blank padding is insignificant for ordering, but remains part of the value.
    PRIVATE STATIC METHOD UnionOrderKey(value AS USUAL, column AS SqlFieldDefinition) AS USUAL
        IF column:FieldType == DbFieldType.VarChar .AND. value:IsString
            RETURN ((STRING)value):TrimEnd(c' ')
        ENDIF
        RETURN value

    INTERNAL STATIC METHOD WriteRows(resultRdd AS IRdd, plan AS SqlResultWriter, ;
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
END CLASS

END NAMESPACE
