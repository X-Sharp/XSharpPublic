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

INTERNAL STATIC CLASS SqlAlterFieldMetadata
    INTERNAL STATIC METHOD CaptureFieldSnapshot(rdd AS IRdd) AS RddFieldInfo[]
        IF rdd == NULL
            RETURN NULL
        ENDIF
        LOCAL count := rdd:FieldCount AS INT
        VAR fields := RddFieldInfo[]{count}
        FOR LOCAL index := 1 AS INT TO count
            fields[index] := rdd:GetField(index)
        NEXT
        RETURN fields

    INTERNAL STATIC METHOD ApplyRestoredFieldMetadata(targetRdd AS IRdd, oldFields AS RddFieldInfo[], ;
        wasTemporary AS LOGIC, addedColumnName := NULL AS STRING, addedColumnCaption := NULL AS STRING, ;
        addedColumnProperties := NULL AS DatabasePropertyCollection, ;
        alteredColumnName := NULL AS STRING, alteredColumnCaption := NULL AS STRING, ;
        alteredColumnProperties := NULL AS DatabasePropertyCollection) AS VOID
        IF targetRdd == NULL
            RETURN
        ENDIF
        FOR LOCAL pos := 1 AS INT TO targetRdd:FieldCount
            VAR field := targetRdd:GetField(pos)
            IF field == NULL
                LOOP
            ENDIF
            LOCAL oldField := NULL AS RddFieldInfo
            IF oldFields != NULL
                FOREACH VAR candidate IN oldFields
                    IF candidate != NULL .AND. String.Equals(candidate:Name, field:Name, StringComparison.OrdinalIgnoreCase)
                        oldField := candidate
                        EXIT
                    ENDIF
                NEXT
            ENDIF
            IF oldField != NULL
                field:Caption := oldField:Caption
                IF wasTemporary .AND. oldField:HasProperties
                    field:Properties := oldField:Properties
                ENDIF
            ENDIF
            IF !String.IsNullOrEmpty(addedColumnName) .AND. ;
               String.Equals(field:Name, addedColumnName, StringComparison.OrdinalIgnoreCase)
                IF !String.IsNullOrEmpty(addedColumnCaption)
                    field:Caption := addedColumnCaption
                ENDIF
                IF wasTemporary .AND. addedColumnProperties != NULL
                    field:Properties := addedColumnProperties
                ENDIF
            ELSEIF !String.IsNullOrEmpty(alteredColumnName) .AND. ;
                   String.Equals(field:Name, alteredColumnName, StringComparison.OrdinalIgnoreCase)
                IF !String.IsNullOrEmpty(alteredColumnCaption)
                    field:Caption := alteredColumnCaption
                ENDIF
                IF wasTemporary .AND. alteredColumnProperties != NULL
                    field:Properties := alteredColumnProperties
                ENDIF
            ENDIF
        NEXT
        RETURN
END CLASS

END NAMESPACE
