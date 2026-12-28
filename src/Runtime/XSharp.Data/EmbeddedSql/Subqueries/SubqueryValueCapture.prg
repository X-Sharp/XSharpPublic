//
// Copyright (c) XSharp B.V. All Rights Reserved.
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

INTERNAL STRUCTURE SqlSubqueryValueCapture
    PRIVATE UnionBranch AS LOGIC
    INTERNAL RawValues AS SqlScalarRows
    PRIVATE _scalar AS LOGIC
    PRIVATE _mixed AS LOGIC
    PRIVATE _numeric AS LOGIC

    INTERNAL CONSTRUCTOR(unionBranch AS LOGIC)
        SELF:UnionBranch := unionBranch

    INTERNAL METHOD Bind(fields AS SqlFieldDefinition[], subquery AS SqlSubqueryCursorExecution, projections := NULL AS List<SqlSelectProjection>) AS VOID
        IF fields:Length != 1 .OR. ;
           (!SELF:UnionBranch .AND. (subquery == NULL .OR. subquery:Kind == SqlInMemorySubqueryKind.Exists))
            RETURN
        ENDIF
        VAR column := fields[1]
        IF RuntimeState.Dialect == XSharpDialect.FoxPro .AND. ;
           (column?:FieldType == DbFieldType.Number .OR. column?:FieldType == DbFieldType.Float)
            // UNION has already checked each branch's casts before the merge.
            IF projections == NULL
                SELF:_numeric := TRUE
            ELSE
                VAR operand := SqlSubqueryEligibility.SubqueryStorageOperand(projections[0]:Expression)
                SELF:_numeric := !(operand IS SqlNameExpressionContext .OR. operand IS SqlCastExpressionContext)
            ENDIF
        ENDIF
        SELF:_mixed := subquery?:Result:MembershipType != NULL
        IF SELF:_mixed .OR. SELF:_numeric .OR. column?:FieldType == DbFieldType.VarChar
            SELF:RawValues := SqlScalarRows{}
            IF subquery != NULL
                SELF:_scalar := subquery:Kind == SqlInMemorySubqueryKind.Scalar
                subquery:RawValues := SELF:RawValues
            ENDIF
        ENDIF
        RETURN

    INTERNAL METHOD Append(rdd AS IRdd, fields AS SqlFieldDefinition[], values AS USUAL[], count AS LONG) AS VOID
        // Computed numbers have already taken their projected scale. The
        // temporary cursor supplies cardinality and UNION record positions only.
        IF SELF:_numeric .AND. values[1]:IsNumeric
            SqlWorkarea.AppendChecked(rdd, TRUE)
        ELSEIF !SELF:_mixed
            SqlCursor.AppendResult(rdd, fields, values)
        ENDIF
        // Capture the final values after DISTINCT, sorting and TOP.
        IF count == 0 .OR. !SELF:_scalar
            SELF:RawValues:Add(IIF(IsNil(values[1]), SqlValue.NullValue, values[1]))
        ENDIF
        RETURN
END STRUCTURE

END NAMESPACE
