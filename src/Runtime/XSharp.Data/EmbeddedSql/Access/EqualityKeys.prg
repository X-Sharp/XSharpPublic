//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlEqualityKeyFieldPair
    INTERNAL OuterField AS SqlNameExpressionContext
    INTERNAL InnerField AS SqlNameExpressionContext
    INTERNAL OuterTable AS STRING
    INTERNAL InnerTable AS STRING

    INTERNAL CONSTRUCTOR(outerField AS SqlNameExpressionContext, innerField AS SqlNameExpressionContext, ;
        outerTable := NULL AS STRING, innerTable := NULL AS STRING)
        SELF:OuterTable := outerTable
        SELF:InnerTable := innerTable
        SELF:OuterField := outerField
        SELF:InnerField := innerField
        RETURN

    INTERNAL PROPERTY Compatible AS LOGIC GET SqlKeySemantics.FieldsCompatible( ;
        SELF:OuterTable, SELF:OuterField:Name, SELF:InnerTable, SELF:InnerField:Name)

    // Match only the operands. Joins and correlated subqueries have different scope rules.
    INTERNAL STATIC METHOD TryGetFields(expression AS SqlExpressionContext, ;
        leftField OUT SqlNameExpressionContext, rightField OUT SqlNameExpressionContext, extended OUT LOGIC) AS LOGIC
        leftField := NULL
        rightField := NULL
        extended := FALSE
        IF expression IS SqlCompareExpressionContext VAR comparison .AND. ;
           (comparison:Op:Type == XTokenType.EQ .OR. comparison:Op:Type == XTokenType.EEQ)
            leftField := SqlExpressionContext.Unwrap(comparison:Left) ASTYPE SqlNameExpressionContext
            rightField := SqlExpressionContext.Unwrap(comparison:Right) ASTYPE SqlNameExpressionContext
            extended := comparison:Op:Type == XTokenType.EEQ .OR. comparison:Left != leftField .OR. comparison:Right != rightField
            RETURN leftField != NULL .AND. rightField != NULL
        ENDIF
        RETURN FALSE
END CLASS

END NAMESPACE
