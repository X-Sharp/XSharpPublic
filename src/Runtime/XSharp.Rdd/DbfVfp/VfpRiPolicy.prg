//
// Copyright (c) B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.RDD

/// <summary>Classification of a DBC trigger associated with a relationship.</summary>
PUBLIC ENUM VfpRiTrigger
    MEMBER Missing
    MEMBER Builder
    MEMBER Custom
END ENUM

/// <summary>One operation for which a declared DBC policy cannot be enforced.</summary>
PUBLIC SEALED CLASS VfpRiDiagnostic
    PUBLIC INITONLY ParentTable AS STRING
    PUBLIC INITONLY ChildTable AS STRING
    PUBLIC INITONLY ParentTag AS STRING
    PUBLIC INITONLY ChildTag AS STRING
    PUBLIC INITONLY Operation AS STRING
    PUBLIC INITONLY Policy AS STRING
    PUBLIC INITONLY Trigger AS VfpRiTrigger
    PUBLIC INITONLY Reason AS STRING
    PUBLIC INITONLY BlocksWrite AS LOGIC

    INTERNAL CONSTRUCTOR(child AS DbcTable, relation AS DbcRelation, operation AS STRING, trigger AS VfpRiTrigger, reason AS STRING)
        SELF:ParentTable := relation:ParentTable
        SELF:ChildTable := child:ObjectName
        SELF:ParentTag := relation:ParentTag
        SELF:ChildTag := relation:ChildTag
        SELF:Operation := operation
        SELF:Policy := relation:RIInfo
        SELF:Trigger := trigger
        SELF:Reason := reason
        SELF:BlocksWrite := trigger != VfpRiTrigger.Missing

    PUBLIC OVERRIDE METHOD ToString() AS STRING
        RETURN SELF:Operation + " on " + SELF:ChildTable + "." + SELF:ChildTag + " -> " + ;
            SELF:ParentTable + "." + SELF:ParentTag + " (" + SELF:Policy + "): " + SELF:Reason
END CLASS

INTERNAL ENUM VfpRiAction
    MEMBER Ignore
    MEMBER Restrict
    MEMBER Cascade
    MEMBER Invalid
END ENUM

PARTIAL CLASS DBFVFP
    PRIVATE STATIC METHOD RiAction(relation AS DbcRelation, position AS INT) AS VfpRiAction
        VAR policy := relation:RIInfo
        IF String.IsNullOrWhiteSpace(policy)
            RETURN VfpRiAction.Ignore
        ENDIF
        IF policy:Length == 3
            SWITCH Char.ToUpperInvariant(policy[position])
            CASE c'I'
                RETURN VfpRiAction.Ignore
            CASE c'R'
                RETURN VfpRiAction.Restrict
            CASE c'C'
                IF position != RiInsert
                    RETURN VfpRiAction.Cascade
                ENDIF
            END SWITCH
        ENDIF
        RETURN VfpRiAction.Invalid

    PRIVATE STATIC METHOD RiTrigger(table AS DbcTable, propertyId AS DatabasePropertyType, operation AS STRING) AS VfpRiTrigger
        VAR trigger := table:Properties:GetValue<STRING>(propertyId)
        IF String.IsNullOrWhiteSpace(trigger)
            RETURN VfpRiTrigger.Missing
        ENDIF
        IF String.Equals(trigger:Trim(), "__ri_" + operation + "_" + table:ObjectName:Replace(c' ', c'_') + "()", StringComparison.OrdinalIgnoreCase)
            RETURN VfpRiTrigger.Builder
        ENDIF
        RETURN VfpRiTrigger.Custom

    PRIVATE STATIC METHOD RiIssue(child AS DbcTable, relation AS DbcRelation, operation AS STRING, ;
            trigger AS VfpRiTrigger, action AS VfpRiAction) AS VfpRiDiagnostic
        LOCAL reason AS STRING
        IF action == VfpRiAction.Ignore
            RETURN NULL
        ELSEIF action == VfpRiAction.Invalid
            reason := "Unsupported referential integrity policy"
        ELSEIF trigger == VfpRiTrigger.Custom
            reason := "Unsupported custom referential integrity trigger"
        ELSEIF trigger == VfpRiTrigger.Missing
            reason := "Missing referential integrity trigger"
        ELSEIF String.IsNullOrWhiteSpace(relation:ParentTable) .OR. child:Database:FindTable(relation:ParentTable) == NULL
            reason := "Missing parent table"
        ELSEIF String.IsNullOrWhiteSpace(relation:ChildTag) .OR. String.IsNullOrWhiteSpace(relation:ParentTag)
            reason := "Missing relationship tag name"
        ELSE
            RETURN NULL
        ENDIF
        RETURN VfpRiDiagnostic{child, relation, operation, trigger, reason}

    /// <summary>Inspect the loaded catalog without opening tables or reading index files.</summary>
    PUBLIC STATIC METHOD GetRiDiagnostics(database AS DbcDatabase) AS VfpRiDiagnostic[]
        IF database == NULL
            THROW ArgumentNullException{nameof(database)}
        ENDIF
        VAR result := List<VfpRiDiagnostic>{}
        FOREACH VAR child IN database:Tables
            child:GetData()
            FOREACH VAR relation IN child:Relations
                VAR parent := IIF(String.IsNullOrWhiteSpace(relation:ParentTable), NULL, database:FindTable(relation:ParentTable))
                IF parent != NULL
                    InspectRi(result, child, relation, RiUpdate, "Parent Update", RiTrigger(parent, DatabasePropertyType.UpdateTrigger, "update"))
                    InspectRi(result, child, relation, RiDelete, "Parent Delete", RiTrigger(parent, DatabasePropertyType.DeleteTrigger, "delete"))
                ELSEIF RiAction(relation, RiUpdate) != VfpRiAction.Ignore .OR. RiAction(relation, RiDelete) != VfpRiAction.Ignore
                    result:Add(VfpRiDiagnostic{child, relation, "Parent", VfpRiTrigger.Missing, "Missing parent table"})
                ENDIF
                InspectRi(result, child, relation, RiInsert, "Child Insert", RiTrigger(child, DatabasePropertyType.InsertTrigger, "insert"))
                InspectRi(result, child, relation, RiInsert, "Child Update", RiTrigger(child, DatabasePropertyType.UpdateTrigger, "update"))
            NEXT
        NEXT
        RETURN result:ToArray()

    PRIVATE STATIC METHOD InspectRi(result AS List<VfpRiDiagnostic>, child AS DbcTable, relation AS DbcRelation, ;
            position AS INT, operation AS STRING, trigger AS VfpRiTrigger) AS VOID
        VAR issue := RiIssue(child, relation, operation, trigger, RiAction(relation, position))
        IF issue != NULL
            result:Add(issue)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD CheckRiAction(child AS DbcTable, relation AS DbcRelation, position AS INT, ;
            operation AS STRING, trigger AS VfpRiTrigger) AS VfpRiAction
        VAR action := RiAction(relation, position)
        IF action != VfpRiAction.Ignore .AND. (trigger == VfpRiTrigger.Custom .OR. action == VfpRiAction.Invalid)
            VAR issue := RiIssue(child, relation, operation, trigger, action)
            VAR failure := Error{issue:ToString()}
            failure:Gencode := Gencode.EG_UNSUPPORTED
            failure:SubCode := Subcodes.ERDD_UNSUPPORTED
            THROW failure
        ENDIF
        RETURN action
END CLASS
END NAMESPACE
