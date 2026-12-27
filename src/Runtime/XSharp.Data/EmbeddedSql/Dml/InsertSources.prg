//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Internal
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING XSharp.RDD
USING System.Collections.Generic
USING System.Linq

BEGIN NAMESPACE XSharp.Data.Sql
INTERNAL PARTIAL STATIC CLASS SqlEngine
    INTERNAL STATIC METHOD InsertNamedRow(sTable AS STRING, source AS OBJECT, fromMemvar AS LOGIC, ;
        readProperties := NULL AS Action<IRdd, Dictionary<INT,USUAL>>) AS LOGIC
        IF !fromMemvar .AND. source == NULL_OBJECT
            THROW Error{"INSERT FROM NAME requires a non-null object"}
        ENDIF
        VAR previous := RuntimeState.Tally
        USING VAR operation := DbTransactionManager.CurrentSession?:BeginRddOperation()
        USING VAR areaScope := SqlWorkAreaScope.Capture()
        TRY
            VAR target := SqlWriteTarget.Open(sTable, "INSERT")
            IF target == NULL
                RETURN FALSE
            ENDIF
            VAR values := Dictionary<INT,USUAL>{}
            IF fromMemvar
                FOR LOCAL pos := 1 AS INT TO target:FieldCount
                    IF TryGetInsertMemVar(target:GetField(pos), OUT VAR value)
                        values[pos] := value
                    ENDIF
                NEXT
            ELSEIF readProperties != NULL
                readProperties(target, values)
            ELSE
                FOREACH VAR propName IN CollectObjectPropertyNames(source)
                    VAR pos := target:FieldIndex(propName)
                    IF pos > 0
                        values[pos] := IVarGet(source, propName)
                    ENDIF
                NEXT
            ENDIF
            SqlInsertWriter.AppendSingleRow(target, values)
            RETURN TRUE
        FINALLY
            RuntimeState.Tally := previous
        END TRY

    INTERNAL STATIC METHOD InsertArray(sTable AS STRING, aValues AS ARRAY, tally REF LONG, ;
        rowCount := 0 AS INT, columnCount := 0 AS INT, readCell := NULL AS Func<INT,INT,USUAL>, ;
        invalidRow := NULL AS Func<Error>) AS LOGIC
        IF aValues == NULL_ARRAY
            THROW Error{"INSERT FROM ARRAY requires a non-null array"}
        ENDIF
        USING VAR operation := DbTransactionManager.CurrentSession?:BeginRddOperation()
        USING VAR areaScope := SqlWorkAreaScope.Capture()
        VAR targetRdd := SqlWriteTarget.Open(sTable, "INSERT")
        IF targetRdd == NULL
            RETURN FALSE
        ENDIF
        LOCAL fieldCount := targetRdd:FieldCount AS LONG
        LOCAL insertedCount := 0 AS LONG

        TRY
            VAR rectangular := readCell != NULL
            VAR length := IIF(rectangular, columnCount, (INT)ALen(aValues))
            VAR nested := !rectangular .AND. length > 0 .AND. IsArray(aValues[1])
            VAR converted := OBJECT[]{fieldCount}
            VAR rows := IIF(rectangular, rowCount, IIF(nested .OR. length == 0, length, 1))
            FOR LOCAL row := 1 AS INT TO rows
                LOCAL values := aValues AS ARRAY
                IF nested
                    VAR element := aValues[(DWORD)row]
                    values := IIF(IsArray(element), (ARRAY)element, NULL_ARRAY)
                    length := IIF(values == NULL_ARRAY, 0, (INT)ALen(values))
                ENDIF
                IF length == 0
                    IF invalidRow != NULL
                        THROW invalidRow()
                    ENDIF
                    THROW Error{"Expected a non-empty array row"}
                ENDIF
                VAR count := Math.Min(fieldCount, length)
                insertedCount++
                FOR LOCAL col := 1 AS INT TO count
                    VAR value := IIF(rectangular, readCell(row, col), values[(DWORD)col])
                    converted[col] := SqlAssignmentConversion.BatchValue(targetRdd:GetField(col), value)
                NEXT
                SqlInsertWriter.AppendArrayRow(targetRdd, converted, count)
            NEXT
        CATCH ex AS Exception
            // NULL rejection counts only completed rows. Key and CHECK failures count the attempt.
            IF insertedCount > 0
                SqlInsertWriter.PositionRejectedInsert(targetRdd, ex)
                VAR rejectedNull := ex IS Error VAR err .AND. ;
                    (SqlErrorCode)err:SubCode == SqlErrorCode.FieldDoesNotAcceptNull
                tally := IIF(rejectedNull, insertedCount - 1, insertedCount)
                SetSqlTally(tally)
            ENDIF
            THROW
        END TRY
        tally := insertedCount
        SetSqlTally(tally)
        RETURN Used()

    PRIVATE STATIC METHOD CollectObjectPropertyNames(oValues AS OBJECT) AS List<STRING>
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
