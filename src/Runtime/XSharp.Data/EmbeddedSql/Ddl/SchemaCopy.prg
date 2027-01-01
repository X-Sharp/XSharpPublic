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
INTERNAL STATIC CLASS SqlSchemaCopy
    /// <summary>
    /// Copies rows between two DBFVFP tables during schema mutation while preserving
    /// soft-deleted record flags, existing AUTOINC values/counters, and type conversions.
    /// </summary>
    INTERNAL STATIC METHOD CopyTableRowsPreservingDeleted(sourcePath AS STRING, targetPath AS STRING, ;
        targetAlias AS STRING, change AS SqlSchemaChange, index AS INT) AS VOID
        VAR sourceAlias := SqlTemporaryNames.NewAlias("SQLSRC")
        LOCAL sourceOpened := FALSE AS LOGIC
        LOCAL targetOpened := FALSE AS LOGIC
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        LOCAL savedAutoOrder := RuntimeState.AutoOrder AS LONG
        TRY
            SetDeleted(FALSE)
            RuntimeState.AutoOrder := 0
            IF !SqlDatabaseAdapter.OpenArea(SqlDatabaseAdapter.VfpDriver, sourcePath, sourceAlias, FALSE, TRUE)
                THROW Error{"Could not open original table while altering schema: " + sourcePath}
            ENDIF
            sourceOpened := TRUE
            IF !SqlDatabaseAdapter.OpenArea(SqlDatabaseAdapter.VfpDriver, targetPath, targetAlias, FALSE, FALSE)
                THROW Error{"Could not open staged table while altering schema: " + targetPath}
            ENDIF
            targetOpened := TRUE

            VAR sourceRdd := SqlWorkarea.GetRddRequired(sourceAlias, "ALTER TABLE source")
            VAR targetRdd := SqlWorkarea.GetRddRequired(targetAlias, "ALTER TABLE stage")

            SqlCursorSchema.ApplyFieldNames(targetRdd, change:Fields)
            VAR plan := SqlSchemaCopyPlan{sourceRdd, targetRdd, change:Command, index}
            LOCAL totalRecords := (LONG)sourceRdd:RecCount AS LONG
            FOR LOCAL recNo := 1 AS LONG TO totalRecords
                IF recNo == 2
                    SqlTableFileSwap.Check("alter.partial", sourcePath)
                ENDIF
                SqlWorkarea.GoToChecked(sourceRdd, (DWORD)recNo)
                IF sourceRdd:EoF
                    THROW RddError{"Unexpected end of ALTER source: " + sourceAlias}
                ENDIF
                plan:CopyRow(targetAlias)
            NEXT
            SqlTableFileSwap.Check("alter.copy", sourcePath)
            plan:RestoreCounters(sourcePath)
            SqlTableFileSwap.Check("alter.flush", targetPath)
            IF !targetRdd:Flush()
                SqlWorkarea.ThrowRddError("Flush", targetAlias)
            ENDIF
        FINALLY
            TRY
                IF targetOpened
                    SqlTableMutation.CloseMutationArea(targetAlias, targetPath)
                ENDIF
            FINALLY
                TRY
                    IF sourceOpened
                        SqlTableMutation.CloseMutationArea(sourceAlias, sourcePath)
                    ENDIF
                FINALLY
                    RuntimeState.AutoOrder := savedAutoOrder
                    SetDeleted(savedDeleted)
                END TRY
            END TRY
        END TRY
        RETURN
END CLASS

INTERNAL STRUCTURE SqlSchemaCounter
    INTERNAL Position AS INT
    INTERNAL NextValue AS INT
    INTERNAL StepValue AS INT

    INTERNAL CONSTRUCTOR(pos AS INT, counter AS INT, increment AS INT)
        SELF:Position := pos
        SELF:NextValue := counter
        SELF:StepValue := increment
        RETURN
END STRUCTURE

INTERNAL SEALED CLASS SqlSchemaCopyPlan
    PRIVATE sourceRdd AS IRdd
    PRIVATE targetRdd AS IRdd
    PRIVATE table AS FoxAlterTableContext
    PRIVATE added AS LOGIC
    PRIVATE predicate AS Func<OBJECT>
    PRIVATE message AS ICodeblock
    PRIVATE initial AS ICodeblock
    PRIVATE targetCount AS INT
    PRIVATE sourcePosMap AS INT[]
    PRIVATE targetFieldInfos AS RddFieldInfo[]
    PRIVATE autoIncFlags AS LOGIC[]
    PRIVATE counters := List<SqlSchemaCounter>{} AS List<SqlSchemaCounter>

    INTERNAL CONSTRUCTOR(source AS IRdd, target AS IRdd, command AS FoxAlterTableContext, index AS INT)
        SELF:sourceRdd := source
        SELF:targetRdd := target
        SELF:table := command
        VAR column := table:ColumnInfo
        SELF:added := table:Mode == FoxAlterMode.AddColumn
        SELF:predicate := SqlSchemaRules.CompileDeclaredCheck(column:RuleExpression)
        SELF:message := SqlSchemaRules.CompileRuleValue(targetRdd, column:RuleText)
        SELF:initial := SqlSchemaRules.CompileRuleValue(targetRdd, column:DefaultValue)
        SELF:targetCount := targetRdd:FieldCount
        SELF:sourcePosMap := INT[]{targetCount}
        SELF:targetFieldInfos := RddFieldInfo[]{targetCount}
        SELF:autoIncFlags := LOGIC[]{targetCount}
        FOR LOCAL tPos := 1 AS INT TO targetCount
            VAR tInfo := targetRdd:GetField(tPos)
            targetFieldInfos[tPos] := tInfo
            autoIncFlags[tPos] := tInfo != NULL .AND. tInfo:Flags:HasFlag(DBFFieldFlags.AutoIncrement)
            LOCAL sPos := 0 AS INT
            IF !(added .AND. tPos == targetCount)
                // ADD appends, DROP shifts the suffix, and all other modes
                // preserve ordinals even when physical and logical names collide.
                sPos := IIF(table:Mode == FoxAlterMode.DropColumn .AND. tPos >= index, tPos + 1, tPos)
            ENDIF
            sourcePosMap[tPos] := sPos

            IF autoIncFlags[tPos]
                IF column:IsAutoIncrement .AND. (sPos == 0 .OR. tPos == index)
                    counters:Add(SqlSchemaCounter{tPos, column:NextValue, column:StepValue})
                ELSEIF sPos > 0
                    VAR srcCounter := Convert.ToInt32(sourceRdd:FieldInfo(sPos, DBS_COUNTER, NULL))
                    VAR srcStep := Convert.ToInt32(sourceRdd:FieldInfo(sPos, DBS_STEP, NULL))
                    counters:Add(SqlSchemaCounter{tPos, srcCounter, srcStep})
                    // Use safe seed during copy so existing rows cannot trigger premature overflow
                    targetRdd:FieldInfo(tPos, DBS_COUNTER, 1)
                    targetRdd:FieldInfo(tPos, DBS_STEP, 1)
                ENDIF
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD CopyRow(targetAlias AS STRING) AS VOID
        LOCAL wasDeleted := sourceRdd:Deleted AS LOGIC
        SqlWorkarea.AppendChecked(targetRdd, TRUE)
        SELF:CopyFields()
        IF counters:Count > 0
            SELF:CopyAutoIncrementValues(targetAlias)
        ENDIF
        IF added .AND. initial != NULL .AND. !autoIncFlags[targetCount]
            VAR raw := targetRdd:EvalBlock(initial)
            IF raw == NULL .OR. raw == DBNull.Value
                SqlWorkarea.PutValueChecked(targetRdd, targetCount, NULL)
            ELSE
                VAR converted := SqlFieldConversion.ConvertForField(targetFieldInfos[targetCount], SqlValue.FromField(raw))
                SqlWorkarea.PutValueChecked(targetRdd, targetCount, IIF(converted:IsNull, NULL, (OBJECT)converted))
            ENDIF
        ENDIF
        IF wasDeleted
            IF !targetRdd:Delete()
                SqlWorkarea.ThrowRddError("DbDelete", targetAlias)
            ENDIF
        ELSEIF !table:NoValidate .AND. predicate != NULL
            SELF:ValidateRow()
        ENDIF
        RETURN

    PRIVATE METHOD CopyFields() AS VOID
        FOR LOCAL tPos := 1 AS INT TO targetCount
            LOCAL sPos := sourcePosMap[tPos] AS INT
            IF sPos <= 0 .OR. autoIncFlags[tPos]
                LOOP
            ENDIF
            VAR rawObj := sourceRdd:GetValue(sPos)
            IF rawObj == NULL .OR. rawObj == DBNull.Value
                IF targetFieldInfos[tPos]:IsNullable
                    SqlWorkarea.PutValueChecked(targetRdd, tPos, NULL)
                ENDIF
            ELSE
                VAR converted := SqlFieldConversion.ConvertForField(targetFieldInfos[tPos], SqlValue.FromField(rawObj))
                SqlWorkarea.PutValueChecked(targetRdd, tPos, IIF(converted:IsNull, NULL, (OBJECT)converted))
            ENDIF
        NEXT
        RETURN

    PRIVATE METHOD CopyAutoIncrementValues(targetAlias AS STRING) AS VOID
        // Append allocates counters. Replace those generated bytes before
        // checking the row, then restore the real counters after the copy.
        VAR recBytes := targetRdd:GetRec()
        FOREACH VAR meta IN counters
            VAR pos := meta:Position
            VAR sourcePos := sourcePosMap[pos]
            LOCAL raw := IIF(sourcePos == 0, NULL, sourceRdd:GetValue(sourcePos)) AS OBJECT
            IF sourcePos == 0 .AND. initial != NULL
                raw := targetRdd:EvalBlock(initial)
            ENDIF
            VAR value := IIF(raw == NULL .OR. raw == DBNull.Value, 0, Convert.ToInt32(raw))
            Array.Copy(BitConverter.GetBytes(value), 0, recBytes, targetFieldInfos[pos]:Offset, 4)
        NEXT
        IF !targetRdd:PutRec(recBytes)
            SqlWorkarea.ThrowRddError("Copy AUTOINC", targetAlias)
        ENDIF
        RETURN

    PRIVATE METHOD ValidateRow() AS VOID
        VAR result := SELF:predicate:Invoke()
        IF result != DBNull.Value .AND. !(result IS LOGIC VAR passed .AND. passed)
            LOCAL reason := "Existing record violates CHECK" AS STRING
            IF message != NULL .AND. targetRdd:EvalBlock(message) IS STRING VAR custom
                reason := custom
            ENDIF
            VAR code := IIF(table:Mode == FoxAlterMode.AlterTable, ;
                SqlErrorCode.RecordRuleViolation, SqlErrorCode.FieldRuleViolation)
            THROW SqlErrors.Create(code, reason)
        ENDIF
        RETURN

    INTERNAL METHOD RestoreCounters(sourcePath AS STRING) AS VOID
        FOREACH VAR meta IN counters
            targetRdd:FieldInfo(meta:Position, DBS_COUNTER, meta:NextValue)
            targetRdd:FieldInfo(meta:Position, DBS_STEP, meta:StepValue)
            IF Convert.ToInt32(targetRdd:FieldInfo(meta:Position, DBS_COUNTER, NULL)) != meta:NextValue .OR. ;
                    Convert.ToInt32(targetRdd:FieldInfo(meta:Position, DBS_STEP, NULL)) != meta:StepValue
                THROW Error{"Could not preserve AUTOINC metadata for " + sourcePath}
            ENDIF
        NEXT
        RETURN
END CLASS

END NAMESPACE
