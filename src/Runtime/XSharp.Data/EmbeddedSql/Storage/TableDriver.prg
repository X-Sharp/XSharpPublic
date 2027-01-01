//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

// Persistent destinations only. SQL cursors always use DBFVFP.
INTERNAL SEALED CLASS SqlTableDriver
    INTERNAL STATIC INITONLY Vfp := SqlTableDriver{SqlDatabaseAdapter.VfpDriver, ".fpt"} AS SqlTableDriver
    PRIVATE STATIC INITONLY dbf := SqlTableDriver{"DBF", NULL} AS SqlTableDriver
    PRIVATE STATIC INITONLY ntx := SqlTableDriver{"DBFNTX", ".dbt"} AS SqlTableDriver
    PRIVATE STATIC INITONLY cdx := SqlTableDriver{"DBFCDX", ".fpt"} AS SqlTableDriver

    PRIVATE STATIC INITONLY dbt := SqlTableDriver{"DBFDBT", ".dbt"} AS SqlTableDriver
    PRIVATE STATIC INITONLY fpt := SqlTableDriver{"DBFFPT", ".fpt"} AS SqlTableDriver
    PRIVATE STATIC INITONLY dbv := SqlTableDriver{"DBFMEMO", ".dbv"} AS SqlTableDriver
    PRIVATE STATIC INITONLY dbvCdx := SqlTableDriver{"DBFMEMOCDX", ".dbv"} AS SqlTableDriver
    INTERNAL INITONLY Factory AS SqlTableFactory
    INTERNAL INITONLY Name AS STRING
    PRIVATE INITONLY memoExtension AS STRING
    // DbTableFileSwap reserves a memo slot even for a DBF without memo storage.
    INTERNAL PROPERTY SwapMemoExtension AS STRING GET SELF:memoExtension ?? ".fpt"

    PRIVATE CONSTRUCTOR(name AS STRING, memoExtension AS STRING, factory := NULL AS SqlTableFactory)
        SELF:Factory := factory
        SELF:Name := name
        SELF:memoExtension := memoExtension
        RETURN

    INTERNAL STATIC METHOD Resolve(name AS STRING) AS SqlTableDriver
        VAR driver := TryResolve(name)
        IF driver == NULL
            VAR registration := RegisteredRDD.Find(name)
            registration?:Load()
            IF registration?:RddType != NULL .AND. SqlRddDrivers.factories:TryGetValue(registration:RddType, OUT VAR factory)
                RETURN SqlTableDriver{name, NULL, factory}
            ENDIF
            // Prefer existing storage factories. TryResolve also selects legacy FoxPro locks.
            SWITCH name:ToUpperInvariant()
            CASE "DBFMEMO"
                RETURN dbv
            CASE "DBFMEMOCDX"
                RETURN dbvCdx
            END SWITCH
            THROW Error{"Unsupported SQL target driver: " + name}
        ENDIF
        RETURN driver

    INTERNAL STATIC METHOD TryResolve(name AS STRING) AS SqlTableDriver
        SWITCH name:ToUpperInvariant()
        CASE "CAVODBF"
        CASE "DBF"
            RETURN dbf
        CASE "DBFDBT"
            RETURN dbt
        CASE "DBFFPT"
            RETURN fpt
        CASE "DBFNTX"
            RETURN ntx
        CASE "DBFCDX"
            RETURN cdx
        CASE SqlDatabaseAdapter.VfpDriver
            RETURN Vfp
        OTHERWISE
            RETURN NULL
        END SWITCH

    INTERNAL METHOD PrepareFields(fields AS IEnumerable<SqlFieldDefinition>) AS RddFieldInfo[]
        VAR columns := SqlFieldDefinition.ToRddFields(fields)
        IF SELF == Vfp
            RETURN columns
        ENDIF
        IF DbSchemaChange.Enabled
            THROW Error{"Durable schema changes require DBFVFP"}
        ENDIF
        IF columns:Length < 1 .OR. columns:Length > 255
            THROW Error{"Expected 1 to 255 columns for " + SELF:Name}
        ENDIF
        VAR names := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        VAR encoding := IIF(RuntimeState.Ansi, RuntimeState.WinEncoding, RuntimeState.DosEncoding)
        FOREACH VAR column IN columns
            // DBF uppercases the physical name and stores up to ten encoded bytes.
            VAR name := column:Name:ToUpper()
            VAR bytes := encoding:GetBytes(name)
            IF bytes:Length == 0 .OR. bytes:Length > 10 .OR. name:Contains(e"\0") .OR. ;
                !String.Equals(encoding:GetString(bytes), name, StringComparison.Ordinal) .OR. !names:Add(name) .OR. ;
                (!String.IsNullOrEmpty(column:Alias) .AND. !String.Equals(name, column:Alias, StringComparison.OrdinalIgnoreCase))
                THROW Error{"Cannot persist field name in " + SELF:Name + ": " + column:Alias}
            ENDIF
            IF !column:FieldType:IsStandard() .OR. column:Flags != DBFFieldFlags.None
                THROW Error{"Unsupported field type or flags for " + SELF:Name + ": " + column:ToString()}
            ENDIF
            IF !SqlFieldDefinition.ValidSize(column)
                THROW Error{"Invalid field width or decimals: " + name}
            ENDIF
            IF column:FieldType == DbFieldType.Memo
                IF SELF:memoExtension == NULL
                    THROW Error{"Unsupported memo output for " + SELF:Name + ": " + name}
                ENDIF
                VAR ext := RuntimeState.GetValue<STRING>(Set.MemoExt)
                IF !String.IsNullOrEmpty(ext)
                    VAR normalized := IIF(ext:StartsWith("."), ext, "." + ext)
                    IF !String.Equals(normalized, SELF:memoExtension, StringComparison.OrdinalIgnoreCase)
                        THROW Error{"Unsupported SQL memo extension: " + ext}
                    ENDIF
                ENDIF
                // FoxColumnContext and the intermediate cursor use four-byte VFP pointers.
                column:Length := 10
            ENDIF
        NEXT
        // At most 255 fields of up to 254 bytes fit in the DBF record length.
        RETURN columns

    INTERNAL METHOD CheckStagedMemo(staged AS IRdd, path AS STRING) AS VOID
        // DBT storage also accepts a process-wide DBI_MEMOEXT override. Its value
        // is exposed only after the driver has opened a memo stream.
        IF (SELF:memoExtension == ".dbt" .OR. SELF:memoExtension == ".dbv") .AND. ;
            staged:Info(DBI_MEMOSTREAM, NULL) IS FileStream VAR memo
            VAR actual := memo:Name
            VAR stage := Path.GetFullPath(path)
            IF !String.Equals(actual, Path.ChangeExtension(stage, SELF:memoExtension), StringComparison.OrdinalIgnoreCase)
                SqlTableFiles.CloseOwned(staged)
                IF SELF:memoExtension == ".dbt" .AND. actual:StartsWith(Path.ChangeExtension(stage, ""), StringComparison.OrdinalIgnoreCase)
                    DbTableFileSwap.Retry({ => File.Delete(actual) })
                ENDIF
                THROW Error{"Unsupported SQL memo extension: " + Path.GetExtension(actual)}
            ENDIF
        ENDIF
        RETURN
END CLASS

END NAMESPACE
