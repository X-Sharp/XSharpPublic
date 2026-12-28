//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.Data.Query

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STRUCTURE SqlInsertColumn
    INTERNAL INITONLY Position AS INT
    INTERNAL INITONLY Field AS RddFieldInfo

    PRIVATE CONSTRUCTOR(position AS INT, field AS RddFieldInfo)
        SELF:Position := position
        SELF:Field := field

    INTERNAL STATIC METHOD Supplied(fieldCount AS INT, columns AS SqlInsertColumn[]) AS Predicate<INT>
        VAR mask := LOGIC[]{fieldCount}
        FOR LOCAL i := 1 AS INT TO columns:Length
            LOCAL pos := columns[i]:Position AS INT
            IF pos >= 1 .AND. pos <= fieldCount
                mask[pos] := TRUE
            ENDIF
        NEXT
        RETURN { position => position >= 1 .AND. position <= mask:Length .AND. mask[position] }

    INTERNAL STATIC METHOD Bind(targetRdd AS IRdd, fields AS STRING[], resolveNames AS LOGIC) AS SqlInsertColumn[]
        VAR explicitCount := IIF(fields == NULL, 0, fields:Length)
        VAR count := IIF(explicitCount > 0, explicitCount, targetRdd:FieldCount)
        VAR columns := SqlInsertColumn[]{count}
        FOR LOCAL i := 1 AS INT TO count
            LOCAL position := i AS INT
            IF explicitCount > 0
                VAR name := fields[i]
                IF resolveNames
                    name := SqlEngine.ResolveName(name)
                ENDIF
                position := targetRdd:FieldIndex(name)
                IF position == 0
                    THROW SqlErrors.Create(SqlErrorCode.VariableNotFound, "INSERT target column not found: " + name)
                ENDIF
            ENDIF
            columns[i] := SqlInsertColumn{position, targetRdd:GetField(position)}
        NEXT
        RETURN columns
END STRUCTURE

END NAMESPACE
