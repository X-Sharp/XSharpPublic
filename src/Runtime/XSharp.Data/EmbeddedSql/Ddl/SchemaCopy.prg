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
        VAR table := change:Command
        VAR column := table:ColumnInfo
        VAR added := table:Mode == FoxAlterMode.AddColumn
        VAR targetFields := change:Fields
        VAR sourceAlias := SqlTemporaryNames.NewAlias("SQLSRC")
        LOCAL sourceOpened := FALSE AS LOGIC
        LOCAL targetOpened := FALSE AS LOGIC
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        LOCAL savedAutoOrder := RuntimeState.AutoOrder AS LONG
        TRY
            SetDeleted(FALSE)
            RuntimeState.AutoOrder := 0
            IF !DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, sourcePath, sourceAlias, FALSE, TRUE)
                THROW Error{"Could not open original table while altering schema: " + sourcePath}
            ENDIF
            sourceOpened := TRUE
            IF !DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, targetPath, targetAlias, FALSE, FALSE)
                THROW Error{"Could not open staged table while altering schema: " + targetPath}
            ENDIF
            targetOpened := TRUE

            VAR sourceRdd := SqlWorkarea.GetRddRequired(sourceAlias, "ALTER TABLE source")
            VAR targetRdd := SqlWorkarea.GetRddRequired(targetAlias, "ALTER TABLE stage")

            SqlCursorSchema.ApplyFieldNames(targetRdd, targetFields)
            VAR predicate := SqlSchemaRules.CompileDeclaredCheck(column:RuleExpression)
            VAR message := SqlSchemaRules.CompileRuleValue(targetRdd, column:RuleText)
            VAR initial := SqlSchemaRules.CompileRuleValue(targetRdd, column:DefaultValue)
            LOCAL targetCount := targetRdd:FieldCount AS INT
            VAR sourcePosMap := INT[]{targetCount}
            VAR targetFieldInfos := RddFieldInfo[]{targetCount}
            VAR autoIncFlags := LOGIC[]{targetCount}
            VAR savedAutoIncMeta := List<Tuple<INT, INT, INT>>{}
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
                        savedAutoIncMeta:Add(Tuple.Create(tPos, column:NextValue, column:StepValue))
                    ELSEIF sPos > 0
                        VAR srcCounter := Convert.ToInt32(sourceRdd:FieldInfo(sPos, DBS_COUNTER, NULL))
                        VAR srcStep := Convert.ToInt32(sourceRdd:FieldInfo(sPos, DBS_STEP, NULL))
                        savedAutoIncMeta:Add(Tuple.Create(tPos, srcCounter, srcStep))
                        // Use safe seed during copy so existing rows cannot trigger premature overflow
                        targetRdd:FieldInfo(tPos, DBS_COUNTER, 1)
                        targetRdd:FieldInfo(tPos, DBS_STEP, 1)
                    ENDIF
                ENDIF
            NEXT

            LOCAL totalRecords := (LONG)sourceRdd:RecCount AS LONG
            FOR LOCAL recNo := 1 AS LONG TO totalRecords
                IF recNo == 2
                    SqlTableFileSwap.Check("alter.partial", sourcePath)
                ENDIF
                SqlWorkarea.GoToChecked(sourceRdd, (DWORD)recNo)
                IF sourceRdd:EoF
                    THROW RddError{"Unexpected end of ALTER source: " + sourceAlias}
                ENDIF
                LOCAL wasDeleted := sourceRdd:Deleted AS LOGIC
                SqlWorkarea.AppendChecked(targetRdd, TRUE)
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
                IF savedAutoIncMeta:Count > 0
                    // Append allocates counters. Replace those generated bytes before
                    // checking the row, then restore the real counters after the copy.
                    VAR recBytes := targetRdd:GetRec()
                    FOREACH VAR meta IN savedAutoIncMeta
                        VAR pos := meta:Item1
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
                IF !wasDeleted .AND. !table:NoValidate .AND. predicate != NULL
                    VAR result := predicate()
                    IF result != DBNull.Value .AND. !(result IS LOGIC VAR passed .AND. passed)
                        LOCAL reason := "Existing record violates CHECK" AS STRING
                        IF message != NULL .AND. targetRdd:EvalBlock(message) IS STRING VAR custom
                            reason := custom
                        ENDIF
                        VAR code := IIF(table:Mode == FoxAlterMode.AlterTable, ;
                            SqlErrorCode.RecordRuleViolation, SqlErrorCode.FieldRuleViolation)
                        THROW SqlErrors.Create(code, reason)
                    ENDIF
                ENDIF
                IF wasDeleted
                    IF !targetRdd:Delete()
                        SqlWorkarea.ThrowRddError("DbDelete", targetAlias)
                    ENDIF
                ENDIF
            NEXT
            SqlTableFileSwap.Check("alter.copy", sourcePath)
            FOREACH VAR meta IN savedAutoIncMeta
                targetRdd:FieldInfo(meta:Item1, DBS_COUNTER, meta:Item2)
                targetRdd:FieldInfo(meta:Item1, DBS_STEP, meta:Item3)
                IF Convert.ToInt32(targetRdd:FieldInfo(meta:Item1, DBS_COUNTER, NULL)) != meta:Item2 .OR. ;
                        Convert.ToInt32(targetRdd:FieldInfo(meta:Item1, DBS_STEP, NULL)) != meta:Item3
                    THROW Error{"Could not preserve AUTOINC metadata for " + sourcePath}
                ENDIF
            NEXT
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

END NAMESPACE
