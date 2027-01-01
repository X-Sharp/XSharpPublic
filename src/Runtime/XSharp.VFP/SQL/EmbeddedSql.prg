//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data.Sql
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
[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlResolveName(nameSource AS STRING) AS STRING
    RETURN SqlEngine.ResolveName(nameSource)

FUNCTION __SqlResolveDbcInsertTarget(databaseName AS STRING, tableName AS STRING) AS STRING
    USING VAR areaScope := SqlWorkAreaScope.Capture()
    USING VAR previousTally := SqlDmlTally.Capture()
    IF !SqlDatabaseAdapter.OpenTable(databaseName + "!" + tableName, FALSE, OUT VAR resolved, OUT VAR _, FALSE, SqlRddCapabilities.Insert)
        THROW Error{"Could not open INSERT target table: " + tableName}
    ENDIF
    RETURN resolved

FUNCTION __SqlDropTable(sTable AS STRING, lRecycle := FALSE AS LOGIC) AS LOGIC
    RETURN SqlEngine.DropTable(sTable, lRecycle)

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlCreateView(sCommand AS STRING) AS LOGIC
    DbTransactionManager.ThrowIfInTransaction("CREATE VIEW")
    VAR parser := SQLParser.FromCommand(sCommand)
    IF !parser:ParseCreateViewStatement(OUT VAR viewContext)
        THROW Error{"Invalid CREATE VIEW command: " + parser:Error + CRLF + sCommand}
    ENDIF
    IF viewContext:HasUnsupportedRemoteOptions
        THROW Error{"CREATE VIEW currently supports local views without REMOTE, CONNECTION, or SHARE options"}
    ENDIF
    VAR context := viewContext:SelectContext
    SqlEngine.ExpandDatabaseViews(context, HashSet<STRING>{StringComparer.OrdinalIgnoreCase})
    VAR fields := SqlEngine.ResolveCreateViewFieldNames(context)
    IF !XSharp.RDD.DbcManager.AddView(viewContext:Name, viewContext:SelectSql, fields)
        THROW Error{"Could not create view: " + viewContext:Name}
    ENDIF
    RETURN TRUE

FUNCTION __SqlDropView(sView AS STRING) AS LOGIC
    DbTransactionManager.ThrowIfInTransaction("DROP VIEW")
    VAR areaScope := SqlWorkAreaScope.Capture()
    LOCAL viewAlias := AllTrim(sView) AS STRING
    TRY
        VAR database := DbcManager.ActiveDatabase
        IF database == NULL .OR. database:FindView(viewAlias) == NULL
            VAR failure := Error{"Could not drop view: " + viewAlias}
            failure:SubCode := IIF(database == NULL, 1520u, 1562u)
            THROW failure
        ENDIF
        IF !XSharp.RDD.DbcManager.RemoveView(viewAlias)
            THROW Error{"Could not drop view: " + viewAlias}
        ENDIF
        RETURN TRUE
    FINALLY
        areaScope:Restore()
    END TRY

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlUpdate(sCommand AS STRING) AS LOGIC
    VAR previous := _TALLY
    TRY
        USING VAR policy := SqlCommandPolicy.EnterFoxDml(__FoxAutoLock, __FoxAutoUnLock)
        VAR result := SqlEngine.ExecuteUpdate(sCommand)
        _TALLY := RuntimeState.Tally
        RETURN result
    CATCH
        _TALLY := previous
        THROW
    END TRY

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlDelete(sCommand AS STRING) AS LOGIC
    VAR previous := _TALLY
    TRY
        USING VAR policy := SqlCommandPolicy.EnterFoxDml(__FoxAutoLock, __FoxAutoUnLock)
        VAR result := SqlEngine.ExecuteDelete(sCommand)
        _TALLY := RuntimeState.Tally
        RETURN result
    CATCH
        _TALLY := previous
        THROW
    END TRY

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlAlterTable(sCommand as STRING) AS LOGIC
    var oContext := FoxEmbeddedSQL.ParseSqlAlter(sCommand)
    if (oContext != NULL)
        RETURN FoxEmbeddedSQL.SqlAlterTable(oContext)
    endif
    RETURN FALSE

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlCreateCursor(sCommand as STRING) AS LOGIC
    var oContext := FoxEmbeddedSQL.ParseSqlCreate(sCommand, TRUE)
    if (oContext != NULL)
        RETURN FoxEmbeddedSQL.CreateTableCursor(oContext)
    endif
    RETURN FALSE

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlCreateTable(sCommand as STRING) AS LOGIC
    // FoxPro creates the table and keeps it open
    var oContext := FoxEmbeddedSQL.ParseSqlCreate(sCommand, FALSE)
    if (oContext != NULL)
        RETURN FoxEmbeddedSQL.CreateTableCursor(oContext)
    endif
    THROW Error{"Syntax error in command: "+sCommand}

[NeedsAccessToLocals(TRUE)];
FUNCTION __SqlSelect(sCommand as STRING) AS VOID
    VAR areaScope := SqlWorkAreaScope.Capture()
    VAR previousTally := SqlDmlTally.Capture()
    TRY
        SqlEngine.SelectDestination(sCommand, areaScope, FoxEmbeddedSQL.CopySelectCursorToArray)
        _TALLY := RuntimeState.Tally
    CATCH
        previousTally:Restore()
        areaScope:Restore()
        THROW
    END TRY
    RETURN

BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL

    STATIC METHOD OpenArea(sTable AS STRING) AS LOGIC
        RETURN SqlDatabaseAdapter.OpenTable(sTable, FALSE)

END CLASS

END NAMESPACE
