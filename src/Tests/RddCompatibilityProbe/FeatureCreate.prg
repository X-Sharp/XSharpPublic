USING System
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.VFP

#include "FoxProSql.xh"

FUNCTION Start() AS VOID STRICT
    TRY
        VAR args := Environment.GetCommandLineArgs()
        IF args:Length < 2
            THROW Exception{"Usage: CompatibilityFeatures <output directory>"}
        ENDIF
        IF args[2]:Equals("CURSORROLLBACK", StringComparison.OrdinalIgnoreCase)
            TestCursorRollback()
            Environment.Exit(0)
        ENDIF
        VAR outputRoot := Path.GetFullPath(args[2])
        Directory.CreateDirectory(outputRoot)
        CreateNoRiCatalog(Path.Combine(outputRoot, "NoRi"))
        CreateFeatureCatalog(Path.Combine(outputRoot, "Features"))
        CreateRiCatalog(Path.Combine(outputRoot, "RI"))
        CreateAuxTables(Path.Combine(outputRoot, "Aux"))
        Environment.Exit(0)
    CATCH ex AS Exception
        Console.Error.WriteLine(ex:ToString())
        VAR lastRddError := XSharp.RuntimeState.LastRddError
        IF lastRddError != NULL
            Console.Error.WriteLine("Last RDD error: " + lastRddError:ToString())
        ENDIF
        Environment.Exit(1)
    END TRY
RETURN

FUNCTION TestCursorRollback() AS VOID
    CREATE CURSOR keyrows (id I, qty I, UNIQUE id TAG uniqueid)
    INSERT INTO keyrows VALUES (1, 1)
    CREATE CURSOR rollback_peer (id I)
    VAR previousAutoOpen := RuntimeState.AutoOpen
    TRY
        RuntimeState.AutoOpen := FALSE
        CREATE CURSOR keyrows (id I, UNIQUE missing_key TAG badkey)
    CATCH AS Error
        NOP
    FINALLY
        RuntimeState.AutoOpen := previousAutoOpen
    END TRY
    DbSelectArea("keyrows")
    TRY
        INSERT INTO keyrows VALUES (1, 2)
        THROW Exception{"Failed replacement lost the cursor candidate constraint"}
    CATCH ex AS Error
        IF ex:SubCode != 1884u
            THROW
        ENDIF
    END TRY
    Console.WriteLine("CURSOR_CANDIDATE_RESTORED")
RETURN

FUNCTION CreateNoRiCatalog(folder AS STRING) AS VOID
    Directory.CreateDirectory(folder)
    SetDefault(folder)
    VAR databasePath := Path.Combine(folder, "NoRiCatalog.dbc")
    OpenCatalog(databasePath, "NoRiCatalog")
    CREATE TABLE NoRiRows (id I, label C(20), note M)
    DbAppend()
    FieldPut(1, 2)
    FieldPut(2, "one")
    FieldPut(3, "memo-one")
    DbAppend()
    FieldPut(1, 1)
    FieldPut(2, "two")
    FieldPut(3, "memo-two")
    VAR tablePath := (STRING)DbInfo(DBI_FULLPATH)
    IF !DbCreateIndex(Path.ChangeExtension(tablePath, ".cdx"), "id")
        THROW Exception{"Could not create the NoRiRows index"}
    ENDIF
    SaveTablePath(folder, "NoRiRows", tablePath)
    DbCloseArea()
    XSharp.RDD.Dbc.Close("NoRiCatalog")
RETURN

FUNCTION CreateFeatureCatalog(folder AS STRING) AS VOID
    Directory.CreateDirectory(folder)
    SetDefault(folder)
    VAR databasePath := Path.Combine(folder, "FeatureCatalog.dbc")
    OpenCatalog(databasePath, "FeatureCatalog")
    CREATE TABLE keytable NAME LongKeyTable (id I AUTOINC NEXTVALUE 10 STEP 3 PRIMARY KEY, ;
        long_code_value C(8) DEFAULT "new" CHECK long_code_value != "bad", ;
        long_quantity I DEFAULT 5 CHECK long_quantity >= 0, ;
        UNIQUE long_code_value TAG code COLLATE "GENERAL")
    DbAppend()
    FieldPut(2, "one")
    DbAppend()
    FieldPut(2, "two")
    SaveTablePath(folder, "LongKeyTable", (STRING)DbInfo(DBI_FULLPATH))
    DbCloseArea()

    CREATE TABLE short_keys (id I PRIMARY KEY, code C(8), UNIQUE code TAG code)
    DbAppend()
    FieldPut(1, 1)
    FieldPut(2, "one")
    DbAppend()
    FieldPut(1, 2)
    FieldPut(2, "two")
    SaveTablePath(folder, "ShortKeys", (STRING)DbInfo(DBI_FULLPATH))
    DbCloseArea()

    CREATE TABLE long_plain (id I, long_code_value C(8))
    DbAppend()
    FieldPut(1, 1)
    FieldPut(2, "one")
    DbAppend()
    FieldPut(1, 2)
    FieldPut(2, "two")
    SaveTablePath(folder, "LongPlain", (STRING)DbInfo(DBI_FULLPATH))
    DbCloseArea()

    CREATE TABLE long_keys (id I, long_code_value C(8), UNIQUE long_code_value TAG code)
    DbAppend()
    FieldPut(1, 1)
    FieldPut(2, "one")
    DbAppend()
    FieldPut(1, 2)
    FieldPut(2, "two")
    SaveTablePath(folder, "LongKeys", (STRING)DbInfo(DBI_FULLPATH))
    DbCloseArea()

    CREATE TABLE auto_rows (id I AUTOINC NEXTVALUE 10 STEP 3, label C(12))
    DbAppend()
    FieldPut(2, "one")
    DbAppend()
    FieldPut(2, "two")
    SaveTablePath(folder, "AutoRows", (STRING)DbInfo(DBI_FULLPATH))
    DbCloseArea()

    CREATE TABLE auto_limit FREE (first_id I AUTOINC NEXTVALUE 10, ;
        limit_id I AUTOINC NEXTVALUE 2147483646, last_id I AUTOINC NEXTVALUE 20, label C(8))
    SaveTablePath(folder, "AutoLimit", (STRING)DbInfo(DBI_FULLPATH))
    DbCloseArea()

    CREATE TABLE rule_rows (id I, qty I DEFAULT 5 CHECK qty >= 0, label C(12) DEFAULT "new" CHECK label != "bad")
    DbAppend()
    FieldPut(1, 1)
    DbAppend()
    FieldPut(1, 2)
    SaveTablePath(folder, "RuleRows", (STRING)DbInfo(DBI_FULLPATH))
    VAR badCheckRejected := FALSE
    TRY
        INSERT INTO rule_rows VALUES (3, -1, "bad")
    CATCH
        badCheckRejected := TRUE
    END TRY
    IF !badCheckRejected .OR. RecCount() != 2
        THROW Exception{"Current runtime did not reject invalid CHECK values"}
    ENDIF
    DbCloseArea()
    XSharp.RDD.Dbc.Close("FeatureCatalog")
RETURN

FUNCTION CreateRiCatalog(folder AS STRING) AS VOID
    Directory.CreateDirectory(folder)
    SetDefault(folder)
    VAR databasePath := Path.Combine(folder, "RiCatalog.dbc")
    OpenCatalog(databasePath, "RiCatalog")
    CREATE TABLE ri_parent (id I PRIMARY KEY)
    DbAppend()
    FieldPut(1, 1)
    CREATE TABLE ri_child (parent_id I REFERENCES ri_parent, label C(12))
    DbAppend()
    FieldPut(1, 1)
    FieldPut(2, "child")
    VAR childPath := (STRING)DbInfo(DBI_FULLPATH)
    SaveTablePath(folder, "ri_child", childPath)
    VAR child := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("ri_child")
    IF child == NULL .OR. child:Relations:Count != 1
        THROW Exception{"Expected one stored relation in RiCatalog"}
    ENDIF
    child:Relations[0]:RIInfo := "IIR"
    DbCloseArea()
    XSharp.RDD.Dbc.Close("RiCatalog")
    SetRelationRiInfo(databasePath)
    IF !XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE)
        THROW Exception{"Could not reopen RiCatalog"}
    ENDIF
    XSharp.RDD.Dbc.Select("RiCatalog")
    child := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("ri_child")
    IF child == NULL .OR. child:Relations:Count != 1 .OR. child:Relations[0]:RIInfo != "IIR"
        THROW Exception{"RI metadata did not persist in RiCatalog"}
    ENDIF
    XSharp.RDD.Dbc.Close("RiCatalog")
RETURN

FUNCTION CreateAuxTables(folder AS STRING) AS VOID
    Directory.CreateDirectory(folder)
    SetDefault(folder)
    RddSetDefault("DBFVFP")

    CREATE TABLE tail_rows FREE (id I, txt V(8))
    DbAppend()
    FieldPut(1, 1)
    FieldPut(2, "X" + Chr(9))
    DbAppend()
    FieldPut(1, 2)
    FieldPut(2, "X")
    SaveTablePath(folder, "TailRows", (STRING)DbInfo(DBI_FULLPATH))
    DbCloseArea()

    CREATE TABLE typed_keys FREE (id I, amount Y, stamp T)
    DbAppend()
    FieldPut(1, 1)
    FieldPut(2, 1.25M)
    FieldPut(3, DateTime{2024, 1, 1, 10, 0, 0})
    DbAppend()
    FieldPut(1, 2)
    FieldPut(2, -2.50M)
    FieldPut(3, DateTime{2024, 1, 1, 11, 0, 0})
    VAR typedPath := (STRING)DbInfo(DBI_FULLPATH)
    IF !DbCreateIndex(Path.ChangeExtension(typedPath, ".cdx"), "amount") .OR. ;
        !DbCreateIndex(Path.ChangeExtension(typedPath, ".cdx"), "stamp")
        THROW Exception{"Could not create Currency/DateTime tags"}
    ENDIF
    SaveTablePath(folder, "TypedKeys", typedPath)
    DbCloseArea()

    CREATE TABLE nullable_keys FREE (id I NULL, label C(8))
    DbAppend()
    FieldPut(1, NULL)
    FieldPut(2, "null")
    DbAppend()
    FieldPut(1, 1)
    FieldPut(2, "one")
    VAR nullablePath := (STRING)DbInfo(DBI_FULLPATH)
    IF !DbCreateIndex(Path.ChangeExtension(nullablePath, ".cdx"), "id")
        THROW Exception{"Could not create nullable-key tag"}
    ENDIF
    SaveTablePath(folder, "NullableKeys", nullablePath)
    DbCloseArea()

    CREATE TABLE free_candidate FREE (id I, label C(8))
    DbAppend()
    FieldPut(1, 1)
    FieldPut(2, "one")
    DbAppend()
    FieldPut(1, 2)
    FieldPut(2, "two")
    VAR candidatePath := (STRING)DbInfo(DBI_FULLPATH)
    VAR candidateInfo := DbOrderCreateInfo{}
    candidateInfo:BagName := Path.ChangeExtension(candidatePath, ".cdx")
    candidateInfo:Order := "free_id"
    candidateInfo:Expression := "id"
    candidateInfo:Candidate := TRUE
    VAR candidateRdd := (XSharp.RDD.IRdd)RuntimeState.Workareas:CurrentWorkarea
    IF !candidateRdd:OrderCreate(candidateInfo)
        THROW Exception{"Could not create free-table candidate tag"}
    ENDIF
    SaveTablePath(folder, "FreeCandidate", candidatePath)
    DbCloseArea()
RETURN

FUNCTION OpenCatalog(databasePath AS STRING, databaseName AS STRING) AS VOID
    RddSetDefault("DBFVFP")
    IF !XSharp.RDD.Dbc.Create(databasePath)
        THROW Exception{"Could not create database container " + databasePath}
    ENDIF
    IF !XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE)
        THROW Exception{"Could not open database container " + databasePath}
    ENDIF
    XSharp.RDD.Dbc.Select(databaseName)
RETURN

FUNCTION SaveTablePath(folder AS STRING, tableName AS STRING, tablePath AS STRING) AS VOID
    File.WriteAllText(Path.Combine(folder, tableName + ".path"), tablePath)
RETURN

FUNCTION SetRelationRiInfo(databasePath AS STRING) AS VOID
    IF !DbUseArea(TRUE, "DBFVFP", databasePath, "rawdbc", FALSE, FALSE)
        THROW Exception{"Could not open raw DBC file " + databasePath}
    ENDIF
    VAR foundRelation := FALSE
    FOR VAR recordNumber := 1 TO RecCount()
        DbGoto(recordNumber)
        IF AllTrim((STRING)FieldGet(3)) == "Relation"
            FieldPut(7, "IIR")
            foundRelation := TRUE
        ENDIF
    NEXT
    IF !foundRelation
        DbCloseArea()
        THROW Exception{"Could not locate RI rows in " + databasePath}
    ENDIF
    DbCommit()
    DbCloseArea()
RETURN

