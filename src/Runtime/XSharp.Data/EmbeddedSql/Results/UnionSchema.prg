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
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    // UNION reconciles branches from left to right. Unlike conditional
    // expressions, a leading Double retains its full precision.
    PRIVATE STATIC METHOD TryUnionField(first AS SqlFieldDefinition, nextField AS SqlFieldDefinition, ;
        merged OUT SqlFieldDefinition) AS LOGIC
        VAR a := first:TypeCode
        VAR b := nextField:TypeCode
        IF !SqlKeySemantics.IsNumeric(a) .OR. !SqlKeySemantics.IsNumeric(b)
            IF !TryWidenFieldDefinitions(first, nextField, OUT merged)
                RETURN FALSE
            ENDIF
            IF nextField:Flags:HasFlag(DBFFieldFlags.Binary) .AND. !merged:Flags:HasFlag(DBFFieldFlags.Binary)
                merged := SqlFieldDefinition{first:Name, merged:Descriptor, merged:Width, merged:Decimals, ;
                    first:Alias, (LONG)(merged:Flags | DBFFieldFlags.Binary)}
            ENDIF
            RETURN TRUE
        ENDIF
        merged := NULL
        VAR code := IIF(a == "I", b, a)
        VAR scale := Math.Max(first:Decimals, nextField:Decimals)
        VAR width := Math.Max(first:Width, nextField:Width)
        IF a == "Y" .OR. b == "Y"
            IF a != "I" .AND. b != "I" .AND. a != b
                RETURN FALSE
            ENDIF
            width := 8
            scale := 4
        ELSEIF code == "B"
            width := 8
        ELSEIF code != "I"
            IF b == "B"
                width := 20
            ELSEIF a == "I" .OR. b == "I"
                width := Math.Max(11, width)
            ENDIF
        ENDIF
        VAR flags := first:Flags | (nextField:Flags & DBFFieldFlags.Nullable)
        merged := SqlFieldDefinition{first:Name, code, width, scale, first:Alias, (LONG)flags}
        RETURN TRUE

    PRIVATE STATIC METHOD CanDeduplicateUnionField(field AS SqlFieldDefinition) AS LOGIC
        RETURN field:FieldType != DbFieldType.Memo .AND. field:FieldType != DbFieldType.Blob .AND. ;
            field:FieldType != DbFieldType.General

    PRIVATE STATIC METHOD TryCollectBranchColumnFieldDefs(branch AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, defs OUT List<SqlFieldDefinition>) AS LOGIC
        defs := List<SqlFieldDefinition>{}
        IF branch == NULL .OR. branch:TableList:Count != 1
            RETURN FALSE
        ENDIF
        VAR branchTable := (STRING)branch:TableList[0]
        IF !Used(branchTable)
            RETURN FALSE
        ENDIF
        VAR branchScope := SqlAliasScope{branch:TableAliases, outerScope?:AliasScope}
        FOREACH VAR item IN branch:SelectList
            IF item IS SqlWildcardExpressionContext VAR wildcard
                IF !String.IsNullOrEmpty(wildcard:Table) .AND. !branch:TableAliases:ContainsKey(wildcard:Table)
                    RETURN FALSE
                ENDIF
                IF !SqlWorkAreaScope.TryEnter(branchTable, OUT VAR areaScope, OUT VAR rdd)
                    RETURN FALSE
                ENDIF
                TRY
                    VAR tableStruct := SqlCursorSchema.Read(rdd)
                    FOR LOCAL col := 1 AS INT TO tableStruct:Length
                        defs:Add(tableStruct[col])
                    NEXT
                FINALLY
                    areaScope:Restore()
                END TRY
            ELSE
                VAR fieldDef := InferScalarProjectionFieldDefinition(item, branchScope, branch:DerivedTables)
                IF fieldDef == NULL
                    RETURN FALSE
                ENDIF
                defs:Add(fieldDef)
            ENDIF
        NEXT
        RETURN defs:Count > 0

    PRIVATE STATIC METHOD AreUnionBranchSchemasCompatible(query AS FoxSelectContext, ;
        outerScope AS SqlCorrelationScope, requireSingleColumn AS LOGIC, mergedSingleField OUT SqlFieldDefinition) AS LOGIC
        mergedSingleField := NULL
        IF !TryCollectBranchColumnFieldDefs(query, outerScope, OUT VAR mergedDefs)
            RETURN FALSE
        ENDIF
        IF requireSingleColumn .AND. mergedDefs:Count != 1
            RETURN FALSE
        ENDIF
        FOREACH VAR branch IN query:UnionBranches
            IF !TryCollectBranchColumnFieldDefs(branch, outerScope, OUT VAR branchDefs) .OR. ;
               branchDefs:Count != mergedDefs:Count
                RETURN FALSE
            ENDIF
            FOR LOCAL col := 0 AS INT TO mergedDefs:Count - 1
                // An early scalar cardinality check cannot collapse Double
                // values which only become equal at the merged decimal scale.
                IF (branchDefs[col]:FieldType == DbFieldType.Double .AND. ;
                    (mergedDefs[col]:FieldType == DbFieldType.Number .OR. mergedDefs[col]:FieldType == DbFieldType.Float) .AND. ;
                    (query:UnionAll:Contains(FALSE) .OR. query:UnionBranches:Count > 1)) .OR. !TryUnionField(mergedDefs[col], branchDefs[col], OUT VAR widened)
                    RETURN FALSE
                ENDIF
                IF !CanDeduplicateUnionField(widened) .AND. query:UnionAll:Contains(FALSE)
                    RETURN FALSE
                ENDIF
                mergedDefs[col] := widened
            NEXT
        NEXT
        IF requireSingleColumn
            mergedSingleField := mergedDefs[0]
            // Mixed Memo arms need each branch's stored padding. DateTime may
            // require Date promotion or nullable blank conversion at the merge.
            IF !CanDeduplicateUnionField(mergedSingleField) .OR. mergedSingleField:FieldType == DbFieldType.DateTime
                RETURN FALSE
            ENDIF
        ENDIF
        RETURN TRUE
END CLASS

END NAMESPACE
