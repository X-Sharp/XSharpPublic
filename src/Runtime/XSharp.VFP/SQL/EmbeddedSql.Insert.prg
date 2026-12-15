//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data.Sql
USING XSharp.Internal
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic
USING System.Linq

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlInsertMemVar(sTable AS STRING) AS LOGIC
    USING VAR areaScope := SqlWorkAreaScope.Capture()
    USING VAR previousTally := SqlDmlTally.Capture()
    VAR targetRdd := SqlEngine.OpenWriteTarget(sTable, "INSERT")
    IF targetRdd == NULL
        RETURN FALSE
    ENDIF
    VAR values := Dictionary<INT,USUAL>{}
    FOR LOCAL pos := 1 AS INT TO targetRdd:FieldCount
        IF FoxEmbeddedSQL.TryGetInsertMemVar(targetRdd:GetField(pos), OUT VAR value)
            values[pos] := value
        ENDIF
    NEXT
    SqlEngine.AppendSingleRow(targetRdd, values)
    RETURN Used()

FUNCTION __SqlInsertFromObject(sTable AS STRING, oValues AS OBJECT) AS LOGIC
    IF oValues == NULL_OBJECT
        THROW Error{"INSERT FROM NAME requires a non-null object"}
    ENDIF
    USING VAR areaScope := SqlWorkAreaScope.Capture()
    USING VAR previousTally := SqlDmlTally.Capture()
    VAR targetRdd := SqlEngine.OpenWriteTarget(sTable, "INSERT")
    IF targetRdd == NULL
        RETURN FALSE
    ENDIF
    VAR values := Dictionary<INT,USUAL>{}
    IF oValues IS XSharp.VFP.Empty VAR emptyValue
        FOREACH VAR prop IN emptyValue:Properties
            VAR pos := targetRdd:FieldIndex(prop:Name)
            IF pos > 0
                values[pos] := prop:Value
            ENDIF
        NEXT
    ELSE
        FOREACH VAR propName IN FoxEmbeddedSQL.CollectObjectPropertyNames(oValues)
            VAR pos := targetRdd:FieldIndex(propName)
            IF pos > 0
                values[pos] := IVarGet(oValues, propName)
            ENDIF
        NEXT
    ENDIF
    SqlEngine.AppendSingleRow(targetRdd, values)
    RETURN Used()

FUNCTION __SqlInsertFromArray(sTable AS STRING, aValues AS ARRAY) AS LOGIC
    // Supports 1D arrays, multi-dimensional __FoxArray, and nested 2D arrays.
    IF aValues == NULL_ARRAY
        THROW Error{"INSERT FROM ARRAY requires a non-null array"}
    ENDIF
    USING VAR areaScope := SqlWorkAreaScope.Capture()
    VAR targetRdd := SqlEngine.OpenWriteTarget(sTable, "INSERT")
    IF targetRdd == NULL
        RETURN FALSE
    ENDIF
    LOCAL fieldCount := targetRdd:FieldCount AS LONG
    LOCAL insertedCount := 0 AS LONG

    TRY
        VAR matrix := aValues ASTYPE __FoxArray
        VAR rectangular := matrix != NULL .AND. matrix:MultiDimensional
        VAR nested := !rectangular .AND. ALen(aValues) > 0 .AND. IsArray(aValues[1])
        VAR converted := OBJECT[]{fieldCount}
        VAR rows := IIF(rectangular, matrix:Rows, IIF(nested, (INT)ALen(aValues), 1))
        FOR LOCAL row := 1 AS INT TO rows
            LOCAL values := aValues AS ARRAY
            IF nested
                VAR element := aValues[(DWORD)row]
                IF !IsArray(element)
                    THROW Error{__VfpStr(VFPErrors.VFP_MULTI_DIM_EXPECTED, nameof(aValues))}
                ENDIF
                values := (ARRAY)element
            ENDIF
            VAR count := Math.Min(fieldCount, IIF(rectangular, matrix:Columns, (INT)ALen(values)))
            insertedCount++
            FOR LOCAL col := 1 AS INT TO count
                VAR value := IIF(rectangular, matrix[row, col], values[(DWORD)col])
                converted[col] := SqlEngine.BatchInsertValue(targetRdd:GetField(col), value)
            NEXT
            SqlEngine.AppendArrayRow(targetRdd, converted, count)
        NEXT
    CATCH ex AS Exception
        // NULL rejection counts only completed rows. Key and CHECK failures count the attempt.
        IF insertedCount > 0
            SqlEngine.PositionRejectedInsert(targetRdd, ex)
            VAR rejectedNull := ex IS Error VAR err .AND. err:SubCode == 1581u
            FoxEmbeddedSQL.SetSqlTally(IIF(rejectedNull, insertedCount - 1, insertedCount))
        ENDIF
        THROW
    END TRY
    FoxEmbeddedSQL.SetSqlTally(insertedCount)
    RETURN Used()

FUNCTION __SqlInsertValues(sTable AS STRING, aFields AS ARRAY, aValues AS ARRAY) AS LOGIC
    USING VAR previousTally := SqlDmlTally.Capture()
    RETURN SqlEngine.InsertValues(sTable, FoxEmbeddedSQL.InsertFieldNames(aFields), aValues:_internalList)

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlInsertFromSQL(cUdc AS STRING, sTable AS STRING, aFields AS ARRAY, sSelect AS STRING) AS LOGIC
    VAR previous := _TALLY
    LOCAL tally := -1 AS LONG
    TRY
        RETURN SqlEngine.InsertSelect(sTable, FoxEmbeddedSQL.InsertFieldNames(aFields), sSelect, REF tally)
    FINALLY
        _TALLY := IIF(tally >= 0, tally, previous)
    END TRY

BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL

    INTERNAL STATIC METHOD InsertFieldNames(fields AS ARRAY) AS STRING[]
        VAR count := (INT)ALen(fields)
        IF count == 0
            RETURN NULL
        ENDIF
        VAR names := STRING[]{count}
        FOR VAR pos := 1 TO count
            names[pos] := (STRING)fields[pos]
        NEXT
        RETURN names

    INTERNAL STATIC METHOD CollectObjectPropertyNames(oValues AS OBJECT) AS List<STRING>
        VAR names := List<STRING>{}
        VAR seen := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        IF oValues IS XSharp.IDynamicProperties VAR dynamicProperties
            AddObjectMemberNames(dynamicProperties:GetPropertyNames():Select({name => name:ToUpper()}), seen, names)
        ENDIF
        AddObjectMemberNames(OOPHelpers.IVarNames(oValues:GetType()), seen, names)
        RETURN names

    PRIVATE STATIC METHOD AddObjectMemberNames(members AS IEnumerable<STRING>, seen AS HashSet<STRING>, ;
        names AS List<STRING>) AS VOID
        IF members == NULL
            RETURN
        ENDIF
        FOREACH VAR name IN members
            IF !String.IsNullOrEmpty(name) .AND. seen:Add(name)
                names:Add(name)
            ENDIF
        NEXT
        RETURN

    STATIC METHOD TryGetInsertMemVar(field AS RddFieldInfo, value OUT USUAL) AS LOGIC
        IF !String.IsNullOrEmpty(field:Alias) .AND. XSharp.MemVar.TryGet(field:Alias, OUT value)
            RETURN !IsNil(value)
        ENDIF
        RETURN XSharp.MemVar.TryGet(field:Name, OUT value) .AND. !IsNil(value)

END CLASS

END NAMESPACE
