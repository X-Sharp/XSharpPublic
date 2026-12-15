USING System.Collections.Generic
USING XSharp.RDD.Enums
USING XSharp.Data.Sql
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.VFP
PUBLIC STATIC CLASS EmbeddedSqlRuntimeOptions
    PUBLIC CONST DisableOptimizationsSwitch := ;
        XSharp.Data.Sql.EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch AS STRING
    PUBLIC CONST DisableOutOfScopeJoinWorkAreaCompatibilitySwitch := ;
        XSharp.Data.Sql.EmbeddedSqlRuntimeOptions.DisableOutOfScopeJoinWorkAreaCompatibilitySwitch AS STRING

    PUBLIC STATIC METHOD OptimizationsEnabled() AS LOGIC
        RETURN XSharp.Data.Sql.EmbeddedSqlRuntimeOptions.OptimizationsEnabled()

    PUBLIC STATIC METHOD OutOfScopeJoinWorkAreaCompatibilityEnabled() AS LOGIC
        RETURN XSharp.Data.Sql.EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled()
END CLASS

// _TALLY can be assigned independently of the session's last command count.
INTERNAL STRUCTURE SqlDmlTally IMPLEMENTS System.IDisposable
    PRIVATE sessionCount AS LONG
    PRIVATE foxCount AS LONG

    INTERNAL STATIC METHOD Capture() AS SqlDmlTally
        VAR saved := SqlDmlTally{}
        saved:sessionCount := RuntimeState.Tally
        saved:foxCount := _TALLY
        RETURN saved

    INTERNAL METHOD Restore() AS VOID
        RuntimeState.Tally := SELF:sessionCount
        _TALLY := SELF:foxCount
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        SELF:Restore()
        RETURN
END STRUCTURE

PARTIAL STATIC CLASS FoxEmbeddedSQL
    STATIC METHOD CreateTableCursor(oTable AS FoxCreateTableContext) AS LOGIC
        RETURN SqlEngine.CreateTableCursor(oTable)

    STATIC METHOD ParseSqlCreate(sCommand AS STRING, lCursor AS LOGIC) AS FoxCreateTableContext
        RETURN SqlEngine.ParseSqlCreate(sCommand, lCursor, ReadCreateArray)

    STATIC METHOD ParseSqlAlter(sCommand AS STRING) AS FoxAlterTableContext
        RETURN SqlEngine.ParseSqlAlter(sCommand)

    STATIC METHOD SqlAlterTable(table AS FoxAlterTableContext) AS LOGIC
        RETURN SqlEngine.SqlAlterTable(table)

    PRIVATE STATIC METHOD ReadCreateArray(table AS FoxCreateTableContext, source AS USUAL) AS VOID
        IF !(source IS __FoxArray VAR fields) .OR. !fields:MultiDimensional .OR. ;
           fields:Rows < 1 .OR. fields:Rows > 255 .OR. fields:Columns < 4
            THROW SqlEngine.CreateKeyError(47u, "Expected a field definition array")
        ENDIF
        VAR names := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        FOR LOCAL row := 1 AS INT TO fields:Rows
            VAR col := SqlEngine.ReadArrayColumn(names, fields[row, 1], fields[row, 2], fields[row, 3], fields[row, 4])
            IF (fields:Columns >= 5 .AND. !IsLogic(fields[row, 5])) .OR. ;
               (fields:Columns >= 6 .AND. !IsLogic(fields[row, 6]))
                THROW SqlEngine.CreateKeyError(9u, "Invalid field flags")
            ENDIF
            IF fields:Columns >= 5 .AND. (LOGIC)fields[row, 5]
                col:Flags |= DBFFieldFlags.Nullable
            ENDIF
            IF fields:Columns >= 6 .AND. (LOGIC)fields[row, 6]
                col:Flags |= DBFFieldFlags.Binary
            ENDIF
            IF fields:Columns >= 7 .AND. fields[row, 7]:IsString
                col:RuleExpression := fields[row, 7]:ToString()
            ENDIF
            IF fields:Columns >= 8 .AND. fields[row, 8]:IsString
                col:RuleText := fields[row, 8]:ToString()
            ENDIF
            IF fields:Columns >= 9 .AND. fields[row, 9]:IsString
                col:DefaultValue := fields[row, 9]:ToString()
            ENDIF
            IF fields:Columns >= 18
                IF !fields[row, 17]:IsNumeric .OR. !fields[row, 18]:IsNumeric
                    THROW SqlEngine.CreateKeyError(9u, "Invalid AUTOINC definition")
                ENDIF
                col:StepValue := SqlEngine.SchemaNumber(fields[row, 18])
                IF col:StepValue < 0 .OR. col:StepValue > 255
                    THROW SqlEngine.CreateKeyError(47u, "Invalid AUTOINC step")
                ENDIF
                IF col:StepValue > 0
                    col:NextValue := SqlEngine.SchemaNumber(fields[row, 17])
                    col:Flags |= DBFFieldFlags.AutoIncrement
                ENDIF
            ENDIF
            SqlEngine.AddArrayColumn(table, col)
        NEXT
        RETURN

    STATIC METHOD ConvertForField(fieldInfo AS XSharp.RDD.Support.RddFieldInfo, newVal AS USUAL) AS USUAL
        RETURN SqlEngine.ConvertForField(fieldInfo, newVal)

    STATIC METHOD Convert(currentVal AS USUAL, newVal AS USUAL) AS USUAL
        RETURN SqlEngine.Convert(currentVal, newVal)

    STATIC METHOD ParseSqlSelect(sCommand AS STRING) AS FoxSelectContext
        RETURN SqlEngine.ParseSqlSelect(sCommand)

    STATIC METHOD ExecuteSelect(selectCtx AS FoxSelectContext) AS VOID
        SqlEngine.ExecuteSelect(selectCtx)
        _TALLY := RuntimeState.Tally
        RETURN

    STATIC METHOD AppendSelectResult(resultTable AS STRING, fieldList AS ARRAY, sourceValues AS USUAL[]) AS VOID
        SqlEngine.AppendSelectResult(resultTable, fieldList, sourceValues)
        RETURN

    INTERNAL STATIC METHOD SetSqlTally(count AS LONG) AS VOID
        RuntimeState.Tally := count
        _TALLY := count
        RETURN
END CLASS
END NAMESPACE
