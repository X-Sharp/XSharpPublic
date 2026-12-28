//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data
USING XSharp.Parsers
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic
USING System.Globalization
USING System.IO
USING System.Linq
USING System.Text
BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED PARTIAL CLASS SqlCreateExecution
    PRIVATE METHOD CreateCursor() AS VOID
        VAR cTable := SqlTemporaryNames.NewTemporaryPath("", ".dbf")
        VAR cAlias := table:Name
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL cFullPath := SqlTableFiles.ResolveTablePath(cTable) AS STRING
        SqlTableMutation.CheckAbsentCompanion(cFullPath)
        DbTableFileSwap.CheckCompanions(cFullPath)
        LOCAL initialized := FALSE AS LOGIC
        LOCAL ownsAlias := FALSE AS LOGIC
        LOCAL restorePrevious := NULL AS System.Action
        LOCAL oldTemporaryPath := "" AS STRING
        LOCAL createFailure := NULL AS Exception
        TRY
            VAR previous := SqlWorkarea.TryGetRdd(cAlias)
            IF previous != NULL
                IF SqlCommandPolicy.RequiresFreeTables
                    VAR previousPath := SqlTableMutation.CheckSchemaTarget(previous, TRUE, FALSE)
                    DbTableFileSwap.CheckRegistration(previousPath, NULL)
                ENDIF
                SqlTableMutation.SuspendMutationArea(previous, OUT restorePrevious, OUT oldTemporaryPath, OUT VAR _)
            ENDIF
            ownsAlias := TRUE
            IF !SqlTableFiles.CreateTableFile(cTable, fields, TRUE, cAlias, TRUE, IIF(table:HasCodePage, table:CodePage, -1))
                SqlWorkarea.ThrowRddError("CREATE CURSOR", cAlias)
            ENDIF
            SqlAutoIncrement.InitializeAutoIncrementColumns(table, cAlias)
            SqlTableMutation.CloseMutationArea(cAlias, cFullPath)

            IF !DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, cFullPath, cAlias, FALSE, FALSE)
                THROW Error{"Could not reopen " + cTable}
            ENDIF
            SELF:InitializeCursor(cAlias, cFullPath)
            initialized := TRUE
            IF !String.IsNullOrEmpty(oldTemporaryPath)
                SqlTableFiles.CloseAndDeleteCursor("", oldTemporaryPath)
            ENDIF
        CATCH failure AS Exception
            createFailure := failure
            THROW
        FINALLY
            IF !initialized
                TRY
                    IF ownsAlias
                        SqlTableFiles.CloseAndDeleteCursor(cAlias, cFullPath)
                    ENDIF
                FINALLY
                    TRY
                        restorePrevious?:Invoke()
                    CATCH recoveryFailure AS Exception
                        IF createFailure != NULL
                            THROW AggregateException{"Could not restore the previous cursor", createFailure, recoveryFailure}
                        ENDIF
                        THROW
                    FINALLY
                        areaScope:Restore()
                    END TRY
                END TRY
            ENDIF
        END TRY
        RETURN

    PRIVATE METHOD InitializeCursor(cAlias AS STRING, cFullPath AS STRING) AS VOID
        FOR VAR nI := 1 TO table:Columns:Count
            DbFieldInfo(DBS_CAPTION, nI, table:Columns[nI - 1]:Caption)
        NEXT
        VAR rdd := SqlWorkarea.GetRddRequired(cAlias, "created cursor")
        FOR LOCAL index := 1 AS INT TO fields:Count
            IF fieldProperties[index] != NULL
                rdd:GetField(index):Properties := fieldProperties[index]
            ENDIF
        NEXT
        SqlCursorSchema.ApplyFieldNames(rdd, fields)
        SqlSchemaRules.CompileCreateRules(rdd, table)
        DbInfo(DBI_ISTEMPORARY, TRUE)
        SqlConstraints.CreateSqlTags(rdd, cFullPath, keys)
        IF rdd IS IDbWriteRules VAR rules
            rules:RecordRuleProperties := recordProperties
        ENDIF
        RETURN
END CLASS

END NAMESPACE
