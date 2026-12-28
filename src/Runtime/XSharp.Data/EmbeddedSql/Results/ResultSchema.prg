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

INTERNAL STRUCTURE SqlResultSchema
    INTERNAL INITONLY FieldList AS SqlFieldDefinition[]
    PRIVATE DynamicProjections AS List<SqlSelectProjection>
    PRIVATE UnresolvedDynamicCount AS INT
    INTERNAL PendingDynamicRows AS SqlValueRows

    INTERNAL CONSTRUCTOR(fields AS SqlFieldDefinition[])
        SELF:FieldList := fields

    INTERNAL METHOD Prepare(projections AS List<SqlSelectProjection>) AS LOGIC
        FOREACH VAR projection IN projections
            IF projection:NeedsDynamicType
                SELF:UnresolvedDynamicCount++
            ENDIF
        NEXT
        IF SELF:UnresolvedDynamicCount == 0
            RETURN FALSE
        ENDIF
        SELF:DynamicProjections := projections
        SELF:PendingDynamicRows := SqlValueRows{}
        RETURN TRUE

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
END STRUCTURE

END NAMESPACE
