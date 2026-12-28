//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STRUCTURE SqlResultDestination
    INTERNAL PROPERTY ResultTable AS STRING AUTO GET PRIVATE SET
    PRIVATE WriteAlias AS STRING
    INTERNAL PROPERTY WriteCursor AS SqlOwnedCursor AUTO GET PRIVATE SET
    INTERNAL PROPERTY WriteRdd AS IRdd GET SELF:WriteCursor:Rdd
    PRIVATE SelfReplacing AS LOGIC
    PRIVATE OriginalCursor AS SqlOwnedCursor
    INTERNAL PROPERTY OriginalTarget AS IRdd GET SELF:OriginalCursor:Rdd
    PRIVATE ExistingResultArea AS DWORD

    INTERNAL METHOD Bind(name AS STRING, original AS SqlOwnedCursor, replacing AS LOGIC) AS VOID
        SELF:ResultTable := name
        SELF:OriginalCursor := original
        SELF:SelfReplacing := replacing
        SELF:WriteAlias := IIF(replacing, SqlTemporaryNames.NewAlias("SELF"), name)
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

    INTERNAL METHOD Create(fields AS SqlFieldDefinition[]) AS VOID
        IF SELF:WriteRdd != NULL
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
        VAR cursor := SqlCursor.CreateTemporaryCursor(fields, openInNewArea, SELF:WriteAlias)
        SELF:WriteCursor := SqlOwnedCursor{cursor}
        RETURN

    INTERNAL METHOD CloseFailed(failure AS Exception) AS VOID
        IF SELF:WriteRdd != NULL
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

    INTERNAL METHOD Publish(fields AS SqlFieldDefinition[], count AS LONG) AS VOID
        VAR resultRdd := SELF:WriteRdd
        SELF:CheckResultTarget(SELF:WriteAlias, SELF:WriteCursor)
        IF SELF:SelfReplacing
            SqlCursor.ReplaceCursor(resultRdd, SELF:ResultTable, ;
                SELF:ExistingResultArea, SELF:OriginalTarget)
        ENDIF

        // Set the result table as the current work area, positioned at record 1.
        SqlCursorSchema.ApplyFieldNames(resultRdd, fields)
        SELF:PositionResult(count)
        RETURN

    INTERNAL METHOD PositionResult(count AS LONG) AS VOID
        VAR resultRdd := SELF:WriteRdd
        SqlWorkarea.SelectAreaFast(resultRdd:Area)
        SqlWorkarea.GoTopChecked(resultRdd)
        SqlEngine.SetSqlTally(count)
        RETURN
END STRUCTURE

END NAMESPACE
