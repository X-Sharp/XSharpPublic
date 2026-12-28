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

/// Owns the destination cursor, deferred schema resolution and final subquery values.
INTERNAL SEALED CLASS SqlResultWriter
    INTERNAL ResultTable AS STRING
    INTERNAL WriteAlias AS STRING
    INTERNAL WriteCursor AS SqlOwnedCursor
    INTERNAL PROPERTY WriteRdd AS IRdd GET SELF:WriteCursor:Rdd
    INTERNAL SelfReplacing AS LOGIC
    INTERNAL OriginalCursor AS SqlOwnedCursor
    INTERNAL PROPERTY OriginalTarget AS IRdd GET SELF:OriginalCursor:Rdd
    INTERNAL ExistingResultArea AS DWORD
    INTERNAL FieldList AS SqlFieldDefinition[]
    INTERNAL DynamicProjections AS List<SqlSelectProjection>
    INTERNAL UnresolvedDynamicCount AS INT
    INTERNAL PendingDynamicRows AS SqlValueRows
    INTERNAL PROPERTY CursorCreated AS LOGIC GET SELF:WriteRdd != NULL
    INTERNAL WrittenRowCount AS LONG
    INTERNAL UnionBranch AS LOGIC
    INTERNAL RawValues AS SqlScalarRows
    PRIVATE _scalar AS LOGIC
    PRIVATE _mixed AS LOGIC
    PRIVATE _numeric AS LOGIC

    INTERNAL METHOD CaptureSubquery(subquery AS SqlSubqueryCursorExecution, projections := NULL AS List<SqlSelectProjection>) AS VOID
        IF SELF:FieldList:Length != 1 .OR. ;
           (!SELF:UnionBranch .AND. (subquery == NULL .OR. subquery:Kind == SqlInMemorySubqueryKind.Exists))
            RETURN
        ENDIF
        VAR column := SELF:FieldList[1]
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

    INTERNAL METHOD AppendRow(rdd AS IRdd, values AS USUAL[]) AS VOID
        // Computed numbers have already taken their projected scale. The
        // temporary cursor supplies cardinality and UNION record positions only.
        IF SELF:_numeric .AND. values[1]:IsNumeric
            SqlWorkarea.AppendChecked(rdd, TRUE)
        ELSEIF !SELF:_mixed
            SqlCursor.AppendResult(rdd, SELF:FieldList, values)
        ENDIF
        // Capture the final values after DISTINCT, sorting and TOP.
        IF SELF:RawValues != NULL .AND. (SELF:WrittenRowCount == 0 .OR. !SELF:_scalar)
            SELF:RawValues:Add(IIF(IsNil(values[1]), SqlValue.NullValue, values[1]))
        ENDIF
        SELF:WrittenRowCount++
        RETURN

    PRIVATE METHOD SelectVacatedArea(area AS DWORD) AS VOID
        IF RuntimeState.Workareas:GetRDD(area) != NULL
            THROW Error{"SELECT destination work area was reused"}
        ENDIF
        SqlWorkarea.SelectAreaFast(area)
        RETURN

    PRIVATE METHOD CheckResultTarget(aliasName AS STRING, expected AS SqlOwnedCursor) AS VOID
        IF !expected:InCurrentSession .OR. !Object.ReferenceEquals(expected:Rdd, SqlWorkarea.TryGetRdd(aliasName))
            THROW Error{"SELECT destination changed during execution: " + aliasName}
        ENDIF
        RETURN

    INTERNAL METHOD Create() AS VOID
        IF SELF:CursorCreated
            RETURN
        ENDIF
        // VFP replaces an INTO CURSOR target in its existing work area. Keep
        // that area number so the new result has the same observable identity.
        // When the target cursor is also a FROM source (SELECT ... FROM c INTO CURSOR c),
        // stage into a temporary alias and swap only after reading completes.
        VAR existingRdd := SELF:OriginalTarget
        SELF:CheckResultTarget(SELF:ResultTable, SELF:OriginalCursor)
        IF existingRdd != NULL
            SELF:ExistingResultArea := existingRdd:Area
            IF !SELF:SelfReplacing
                SELF:OriginalCursor:Close()
                SELF:SelectVacatedArea(SELF:ExistingResultArea)
            ENDIF
        ENDIF

        LOCAL openInNewArea := SELF:SelfReplacing .OR. SELF:ExistingResultArea == 0 AS LOGIC
        VAR cursor := SqlCursor.CreateTemporaryCursor(SELF:FieldList, openInNewArea, SELF:WriteAlias)
        SELF:WriteCursor := SqlOwnedCursor{cursor}
        RETURN

    INTERNAL METHOD Resolve(rowValues AS USUAL[]) AS LOGIC
        IF SELF:UnresolvedDynamicCount <= 0
            RETURN TRUE
        ENDIF
        VAR projections := SELF:DynamicProjections
        FOR LOCAL i := 0 AS INT TO projections:Count - 1
            VAR projection := projections[i]
            IF !projection:NeedsDynamicType
                LOOP
            ENDIF
            VAR inferred := projection:Binding:Column ?? SqlFieldInference.InferFieldDefinitionFromRuntimeValue(rowValues[i + 1])
            IF inferred == NULL
                LOOP
            ENDIF
            projection:Binding:Column := inferred
            projection:Binding:TypeState := SqlProjectionType.Known
            SELF:FieldList[i + 1] := SqlProjectionBinder.BuildProjectionOutputField(projection, inferred, projection:IsNullable)
            SELF:UnresolvedDynamicCount--
        NEXT
        RETURN SELF:UnresolvedDynamicCount <= 0

    INTERNAL METHOD FlushPending() AS VOID
        IF !SELF:CursorCreated
            SELF:Create()
        ENDIF
        IF SELF:PendingDynamicRows != NULL .AND. SELF:PendingDynamicRows:Count > 0
            FOREACH VAR pendingRow IN SELF:PendingDynamicRows
                SELF:AppendRow(SELF:WriteRdd, pendingRow)
            NEXT
            SELF:PendingDynamicRows:Clear()
        ENDIF
        RETURN

    INTERNAL METHOD Emit(rowValues AS USUAL[], restoreArea AS DWORD, ;
        writeRdd REF IRdd) AS VOID
        IF writeRdd != NULL
            SELF:AppendRow(writeRdd, rowValues)
            RETURN
        ENDIF
        IF SELF:Resolve(rowValues)
            SELF:FlushPending()
            writeRdd := SELF:WriteRdd
            SELF:AppendRow(writeRdd, rowValues)
            IF restoreArea > 0
                SqlWorkarea.SelectAreaFast(restoreArea)
            ENDIF
        ELSE
            SELF:PendingDynamicRows:Add(rowValues)
        ENDIF
        RETURN

    INTERNAL METHOD CloseFailed(failure AS Exception) AS VOID
        IF SELF:CursorCreated
            // VFP closes the target once replacement has started.
            LOCAL errors := NULL AS List<Exception>
            SELF:WriteCursor:TryClose(REF errors)
            IF SELF:SelfReplacing
                SELF:OriginalCursor:TryClose(REF errors)
            ENDIF
            SqlCleanup.ThrowFailures(errors, failure)
        ENDIF
        RETURN

    INTERNAL METHOD ValidateReplacement() AS VOID
        IF SELF:SelfReplacing
            SELF:CheckResultTarget(SELF:ResultTable, SELF:OriginalCursor)
        ENDIF
        RETURN

    INTERNAL METHOD Publish() AS VOID
        VAR resultRdd := SELF:WriteRdd
        SELF:CheckResultTarget(SELF:WriteAlias, SELF:WriteCursor)
        IF SELF:SelfReplacing
            SqlCursor.ReplaceCursor(resultRdd, SELF:ResultTable, ;
                SELF:ExistingResultArea, SELF:OriginalTarget)
        ENDIF

        // Set the result table as the current work area, positioned at record 1.
        SqlCursorSchema.ApplyFieldNames(resultRdd, SELF:FieldList)
        SqlWorkarea.SelectAreaFast(resultRdd:Area)
        SqlWorkarea.GoTopChecked(resultRdd)
        SqlEngine.SetSqlTally(SELF:WrittenRowCount)
        RETURN
END CLASS

END NAMESPACE
