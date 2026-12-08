//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root f` license information.
//

//USING Microsoft.Data.Sqlite
USING System.IO
USING System.Data
USING System.Data.Common
USING System.ComponentModel
USING System.Runtime.CompilerServices
USING File := System.IO.File
USING XSharp.Settings


#command CHECKIFOPEN [<result>] => IF !IsDbOpen ; LogDbClosed(); return [<result>] ; ENDIF


NAMESPACE XSharpModel
STATIC CLASS XDatabase
    STATIC PRIVATE oFact   as DbProviderFactory
    internal static UseMicrosoftSQLite   as logic
    STATIC PRIVATE oConn   AS DbConnection     // In memory database !
    // Serializes all access to oConn. Not oConn itself: CloseDatabase sets that to NULL, and a thread
    // that passed CHECKIFOPEN before that would then lock NULL or run its command without a connection.
    // Every method checks IsDbOpen again once it holds the lock.
    STATIC PRIVATE INITONLY dbLock := OBJECT{} AS OBJECT
    // Ids of the projects that an XProject has read since the database was opened. Under dbLock.
    STATIC PRIVATE projectsInSession := HashSet<INT64>{} AS HashSet<INT64>

    // the wait for dbLock and the time it was held by the last UpdateFileContents of this thread (the walker's timing line)
    [ThreadStatic];
    STATIC PRIVATE lastLockWaitMs AS REAL8
    [ThreadStatic];
    STATIC PRIVATE lastLockHoldMs AS REAL8
    STATIC PROPERTY LastLockWaitMs AS REAL8 GET lastLockWaitMs
    STATIC PROPERTY LastLockHoldMs AS REAL8 GET lastLockHoldMs
    // the other parts of the last Update of this thread: the extension parameter resolve in front of the lock, UpdateFileData
    // (lock wait included) and CommitWhenNeeded
    [ThreadStatic];
    STATIC PRIVATE lastExtMs AS REAL8
    [ThreadStatic];
    STATIC PRIVATE lastFileDataMs AS REAL8
    [ThreadStatic];
    STATIC PRIVATE lastCommitMs AS REAL8
    [ThreadStatic];
    STATIC PRIVATE lastFileDataHoldMs AS REAL8
    STATIC PROPERTY LastFileDataHoldMs AS REAL8 GET lastFileDataHoldMs
    // Stopwatch ticks per section of UpdateFileContents inside dbLock (select, deletes, types and members, local functions
    // and comment tasks, include files, stamp and commit), summed until TakeSectionTimes; written only under dbLock
    STATIC PRIVATE sectionTicks := INT64[]{6} AS INT64[]
    STATIC PRIVATE sectionFiles := 0 AS INT64
    // a sampler thread (walk timing only) that counts how often dbLock is taken by somebody else
    STATIC PRIVATE lockSamples := 0 AS INT64
    STATIC PRIVATE lockBusySamples := 0 AS INT64
    STATIC PRIVATE lockSampler AS System.Threading.Thread
    STATIC PROPERTY LastExtMs AS REAL8 GET lastExtMs
    STATIC PROPERTY LastFileDataMs AS REAL8 GET lastFileDataMs
    STATIC PROPERTY LastCommitMs AS REAL8 GET lastCommitMs

    STATIC PRIVATE lastWritten := DateTime.MinValue AS DateTime
    STATIC PRIVATE backupRunning := 0 AS LONG          // guards against overlapping backups
    STATIC PRIVATE currentFile AS STRING
    STATIC PRIVATE changeCounter := 0 AS INT64
    STATIC PROPERTY FileName as STRING GET currentFile
    /// <summary>Changes after every write of files, types or members (and when the database opens or closes).
    /// Readers that cache data, such as Navigate To, compare it to know when to read again.</summary>
    STATIC PROPERTY ChangeCounter AS INT64 GET System.Threading.Interlocked.Read(REF changeCounter)
    STATIC PROPERTY DeleteOnClose as LOGIC AUTO
    // 3.9: added Types_File / Types_Project indexes
    // 3.10: fixed typo in view ProjectExtensionMethods
    PRIVATE CONST CurrentDbVersion := 3.12 AS System.Double
// After the write, not before: a reader that reads in between must see the new counter afterwards.
STATIC PRIVATE METHOD MarkChanged() AS VOID
    System.Threading.Interlocked.Increment(REF changeCounter)
    RETURN

STATIC METHOD LogDbClosed() AS VOID
    Log("Database is not open")
    RETURN
STATIC METHOD InitializeMicrosoft() AS VOID
    Log(i"InitializeMicrosoft")
    SQLitePCL.Batteries.Init()
    oFact := Microsoft.Data.Sqlite.SqliteFactory.Instance

STATIC METHOD InitializeSystem()  AS VOID
    Log(i"InitializeSystem")
    oFact := System.Data.SQLite.SQLiteFactory.Instance


STATIC METHOD CreateCommand(cQuery as STRING, oConn as DbConnection) AS DbCommand
    var cmd := oFact:CreateCommand()
    cmd:CommandText := cQuery
    cmd:Connection  := oConn
    return cmd
STATIC METHOD CreateConnection(connStr as STRING) AS DbConnection
    var conn := oFact:CreateConnection()
    conn:ConnectionString := connStr
    return conn


STATIC CONSTRUCTOR
    IF IntPtr.Size == 4
        XDatabase.UseMicrosoftSQLite := FALSE
    ELSE
        IF XSettings.IsArm
            XDatabase.UseMicrosoftSQLite := TRUE
        ELSE
            UseMicrosoftSQLite := XSettings.UseMicrosoftSQLite
        END IF
    ENDIF
    TRY
        IF UseMicrosoftSQLite
            InitializeMicrosoft()
        ELSE
            InitializeSystem()
        ENDIF
    CATCH e AS Exception
        XSettings.Exception(e)
        // Assign a dummy factory
        oFact := System.Data.Odbc.OdbcFactory.Instance
    END TRY

STATIC METHOD Log(cMessage AS STRING, [CallerMemberName] strMethod := "" as STRING) AS VOID
    IF XSettings.EnableDatabaseLog .AND. XSettings.EnableLogging
        XSettings.Logger:Information("XDatabase : "+strMethod+" "+cMessage:Trim())
    ENDIF
    RETURN



/// <summary>The parser that fills the code model: "XsSyntax" (XSettings.UseNewParser) or "XsParser"; stored in Db_Parser.</summary>
STATIC PROPERTY ActiveParserName AS STRING GET IIF(XSettings.UseNewParser, "XsSyntax", "XsParser")

STATIC METHOD CreateOrOpenDatabase(cFileName AS STRING) AS VOID
    LOCAL lValid := FALSE AS LOGIC
    LOCAL oDiskDb AS DbConnection
    Log(i"CreateOrOpen {cFileName}")
    currentFile := cFileName
    DeleteOnClose := FALSE
    BEGIN LOCK dbLock
        projectsInSession:Clear()
    END LOCK
    IF File.Exists(cFileName)
        Log(i"File {cFileName} exists")
        BEGIN USING oDiskDb := OpenFile(cFileName)
            lValid := ValidateSchema(oDiskDb)
            oDiskDb:Close()
        END USING
        IF ! lValid
            SafeFileDelete(cFileName)
            Log(i"Delete invalid {cFileName}")
        ENDIF
    ELSE
        Log(i"File {cFileName} does NOT exist")
    ENDIF
    oConn := CreateConnection("Data source=:memory:")
    Log(i"Opening connection")
    oConn:Open()
    Log(i"Connection opened")
    SetPragmas(oConn)
    IF ! lValid
        CreateSchema(oConn)
        SaveToDisk(oConn,cFileName )
    ELSE
        Log(i"Restore DB {cFileName} from Disk ")
        BEGIN USING oDiskDb := OpenFile(cFileName)
            RestoreFromDisk(oDiskDb, oConn)
            Log(i"DB {cFileName} restored ")
            oDiskDb:Close()
        END USING
        ReindexAfterRestore()
        DeleteOrphanFiles()
        DeleteMissingFiles()
    ENDIF
    MarkChanged()
    RETURN

STATIC METHOD SaveDatabase(cFile AS STRING) AS LOGIC
    CHECKIFOPEN FALSE
    SaveToDisk(oConn, cFile)
    RETURN TRUE

STATIC METHOD CloseDatabase(cFile AS STRING) AS LOGIC
    CHECKIFOPEN FALSE
    LOCAL lResult := FALSE AS LOGIC
    IF XSolution.HasProjects
        IF DeleteOnClose
            SafeFileDelete(cFile)
        ELSE
            SaveToDisk(oConn, cFile)
        ENDIF
    ELSE
        Log(i"Delete database {cFile} because there are no X# projects in the solution")
        SafeFileDelete(cFile)
    ENDIF
    // Background threads (design-time builds, the ModelWalker) may still use the database while
    // the solution closes: close it under the lock, so they either finish first or find it closed.
    // Only the close itself: SaveToDisk takes the lock for the backup, and holding it for the
    // VACUUM as well kept every other thread waiting for seconds.
    BEGIN LOCK dbLock
        CHECKIFOPEN FALSE
        oConn:Close()
        lResult := TRUE
        oConn := NULL
    END LOCK
    MarkChanged()
    RETURN lResult

STATIC METHOD SetPragmas(oConn AS DbConnection) AS VOID
    BEGIN LOCK oConn
        TRY
            Log("Set the pragmas for the database")
            USING VAR oCmd := CreateCommand("PRAGMA foreign_keys = ON", oConn)
            oCmd:ExecuteNonQuery()
            // Register the collation before anything rebuilds an index (the VACUUM in SaveToDisk, the REINDEX
            // in ReindexAfterRestore): an index is rebuilt with the collation that is registered at that moment.
            // With the built-in NOCASE the indexes no longer match the custom NOCASE of Microsoft.Data.Sqlite,
            // lookups miss rows and SQLite reports "database disk image is malformed".
            // No VACUUM here: this runs for every connection, and CreateOrOpenDatabase opens the disk database
            // twice. That was two full rewrites of the file on the UI thread for every solution that opens
            // (15 s for a 284 MB database). SaveToDisk compacts the file after every backup, and a file that
            // the other SQLite provider wrote does not get this far: ValidateSchema rejects it (Db_Version.MsSqlite).
            oConn:SetCollation()
        CATCH e AS Exception
            Log("Error setting pragmas")
            XSettings.Exception(e)
        END TRY
    END LOCK
    RETURN

STATIC PRIVATE METHOD ReindexAfterRestore() AS VOID
    // The custom NOCASE of Microsoft.Data.Sqlite compares with the current culture, so the order of an
    // index may differ from the one the file was written with. Rebuild the NOCASE indexes of the in memory
    // copy, which is what the VACUUM of the disk database did at this point before.
    // System.Data.SQLite uses the built-in NOCASE, which always sorts the same way.
    IF ! UseMicrosoftSQLite
        RETURN
    ENDIF
    BEGIN LOCK dbLock
        TRY
            Log("Rebuild the NOCASE indexes")
            ExecuteSimpleSql("REINDEX NOCASE")
        CATCH e AS Exception
            Log("Error rebuilding the NOCASE indexes")
            XSettings.Exception(e)
        END TRY
    END LOCK
    RETURN

STATIC METHOD OpenFile(cFile AS STRING) AS DbConnection

    VAR db :=CreateConnection("Data Source="+cFile+";Pooling=False;")
    db:Open()
    SetPragmas(db)
    RETURN db

STATIC METHOD SafeFileDelete(cFile as STRING) AS VOID
    IF File.Exists(cFile)
        Log(i"Try to delete file {cFile}")
        File.SetAttributes(cFile, FileAttributes.Normal)
        var tries := 1
        var deleted := false
        do while tries < 4 .and. !deleted
            try
                File.Delete(cFile)
                deleted := true
            catch as IOException
                Log(i"Failed to delete file {cFile}, attempts {tries}")
                tries++
                // Only back off when we are actually going to try again. This used to
                // sleep before the first attempt as well, which cost 100 ms on every
                // single backup for nothing.
                if tries < 4
                    System.Threading.Thread.Sleep(tries * 100)
                endif
            end try
        enddo
        if ! deleted
            Log(i"Could not delete file {cFile}")
        endif
    ENDIF

STATIC METHOD SaveToDisk(oConn AS DbConnection, cFile AS STRING) AS VOID
    CHECKIFOPEN
    // Only the BackupDatabase call below touches the in memory connection. Deleting
    // the old file, opening the disk database and vacuuming it all work on the disk
    // side, so they must stay outside dbLock: that lock serializes the
    // whole code model, and holding it for a full backup plus a VACUUM blocked every
    // parse and every lookup for seconds at a time.
    Log(i"SafeDelete file {cFile}")
    SafeFileDelete(cFile)
    USING VAR diskdb := OpenFile(cFile)
    Log(i"Save DB to disk {cFile}")
    BEGIN LOCK dbLock
        CHECKIFOPEN
        oConn:BackupDatabase(diskdb, "main")
    END LOCK
    USING VAR oCmd := CreateCommand("VACUUM", diskdb)
    Log(i"Execute VACUUM command")
    oCmd:ExecuteNonQuery()
    diskdb:Close()
    lastWritten := DateTime.Now
    RETURN

STATIC METHOD RestoreFromDisk(oDiskDb AS DbConnection, oConn AS DbConnection) AS VOID
    CHECKIFOPEN
    Log(i"Restore DB from disk into memory database ")
    oDiskDb:BackupDatabase(oConn, "main")
    lastWritten := DateTime.Now
    RETURN

STATIC METHOD CommitWhenNeeded() AS VOID
    VAR ts := DateTime.Now - lastWritten
    // Save to disk every 5 minutes
    Log(i"Time since last backup {ts}")
    IF ts:TotalMinutes < 5
        RETURN
    ENDIF
    // Let one backup run at a time. This is called from every write to the database,
    // so without the guard each caller inside the 5 minute window starts its own
    // BackgroundWorker and they all queue up behind each other: the logs show runs of
    // 5 and 6 backups back to back, 32 seconds of the code model being unavailable.
    IF System.Threading.Interlocked.CompareExchange(REF backupRunning, 1, 0) != 0
        Log("A backup is already running, skipping this one")
        RETURN
    ENDIF
    // Claim the interval right away. SaveToDisk sets it again when it has finished,
    // but until then everybody else must already see this interval as taken care of.
    lastWritten := DateTime.Now
    LOCAL oBW AS BackgroundWorker
    oBW := BackgroundWorker{}
    oBW:DoWork += BackupInBackground
    oBW:RunWorkerAsync()

STATIC METHOD BackupInBackground(sender AS OBJECT , args AS DoWorkEventArgs ) AS VOID
    TRY
        CHECKIFOPEN
        Log(i"Starting backup to {currentFile}")
        // SaveToDisk takes dbLock itself, and only around the part that
        // actually needs it.
        SaveToDisk(oConn, currentFile )
    CATCH e AS Exception
        Log(i"Error backing up to {currentFile}")
        XSettings.Exception(e)
    FINALLY
        Log(i"Completed backup to {currentFile}")
        System.Threading.Interlocked.Exchange(REF backupRunning, 0)
    END TRY
    RETURN

STATIC METHOD CreateSchema(Connection AS DbConnection) AS VOID
    CHECKIFOPEN
    BEGIN LOCK Connection
        TRY
            VAR cmd := CreateCommand("SELECT 1",Connection)
            Log("Creating new database schema")
#region Drop Existing Tables
            cmd:CommandText := "DROP VIEW IF EXISTS AssemblyGlobals ;"+;
                " DROP VIEW IF EXISTS AssemblyNamespaces ;" +;
                " DROP VIEW IF EXISTS AssemblyTypes ;"+;
                " DROP VIEW IF EXISTS FileIncludeFiles ;"+;
                " DROP VIEW IF EXISTS ProjectCommentTasks ;"+;
                " DROP VIEW IF EXISTS ProjectExtensionMethods ;"+;
                " DROP VIEW IF EXISTS ProjectFiles ;"+;
                " DROP VIEW IF EXISTS ProjectGlobalUsings ;"+;
                " DROP VIEW IF EXISTS ProjectIncludeFiles ;"+;
                " DROP VIEW IF EXISTS ProjectMembers ;"+;
                " DROP VIEW IF EXISTS ProjectNamespaces ;"+;
                " DROP VIEW IF EXISTS ProjectTypes ;"+;
                " DROP VIEW IF EXISTS TypeMembers ;"+;
                " DROP TABLE IF EXISTS Assemblies ;"+;
                " DROP TABLE IF EXISTS AssembliesPerProject ;"+;
                " DROP TABLE IF EXISTS CommentTasks ;"+;
                " DROP TABLE IF EXISTS Db_Version ;"+;
                " DROP TABLE IF EXISTS Db_Parser ;"+;
                " DROP TABLE IF EXISTS ExtensionMethods ;"+;
                " DROP TABLE IF EXISTS Files ;"+;
                " DROP TABLE IF EXISTS FilesPerProject ;"+;
                " DROP TABLE IF EXISTS IncludeFiles ;"+;
                " DROP TABLE IF EXISTS IncludeFilesPerFile ;"+;
                " DROP TABLE IF EXISTS Members ;"+;
                " DROP TABLE IF EXISTS OpenDesignerFiles ;"+;
                " DROP TABLE IF EXISTS Projects ;"+;
                " DROP TABLE IF EXISTS ReferencedGlobals ;"+;
                " DROP TABLE IF EXISTS ReferencedTypes ;"+;
                " DROP TABLE IF EXISTS Types ;"
            cmd:ExecuteNonQuery()
#endregion
#region Table Projects
            VAR stmt	:= "CREATE TABLE Projects ("
            stmt     	+= " Id integer NOT NULL PRIMARY KEY, ProjectFileName text NOT NULL COLLATE NOCASE, Startup integer, Framework text NOT NULL COLLATE NOCASE"
            stmt		+= " ) ;"
            stmt	    += "CREATE UNIQUE INDEX Projects_Pk     ON Projects (Id) ;"
            stmt	    += "CREATE UNIQUE INDEX Projects_Name   ON Projects (ProjectFileName, Framework); "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()
#endregion
#region Table Files
            stmt  		:= "CREATE TABLE Files ("
            stmt     	+= " Id integer NOT NULL PRIMARY KEY, FileName text NOT NULL COLLATE NOCASE,  "
            stmt     	+= " FileType integer NOT NULL, LastChanged DateTime NOT NULL, Size integer"
            stmt		+= " ) ;"
            stmt	    += "CREATE UNIQUE INDEX Files_Pk    ON Files (Id) ;"
            stmt	    += "CREATE UNIQUE INDEX Files_Name  ON Files (FileName); "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()
#endregion
#region Table IncludeFiles
            stmt  		:= "CREATE TABLE IncludeFiles ("
            stmt     += " Id integer NOT NULL PRIMARY KEY, FileName text NOT NULL COLLATE NOCASE "
            stmt		 += " ) ;"
            stmt	    += "CREATE UNIQUE INDEX IncludeFiles_Pk    ON IncludeFiles (Id) ;"
            stmt	    += "CREATE UNIQUE INDEX IncludeFiles_Name  ON IncludeFiles (FileName); "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()
#endregion


#region Table IncludeFilesPerFile

            stmt    := "CREATE TABLE IncludeFilesPerFile ("
            stmt	+= " idFile integer NOT NULL, IdInclude integer NOT NULL, IdProject integer NOT NULL,"
            stmt    += " PRIMARY KEY (idFile, IdProject, IdInclude), "
            stmt	+= " FOREIGN KEY (idFile) 	 REFERENCES Files        (Id) ON DELETE CASCADE ON UPDATE CASCADE, "
            stmt    += " FOREIGN KEY (IdInclude) REFERENCES IncludeFiles (Id) ON DELETE CASCADE ON UPDATE CASCADE, "
            stmt    += " FOREIGN KEY (IdProject) REFERENCES Projects     (Id) ON DELETE CASCADE ON UPDATE CASCADE "
            stmt	+= " ) ;"
            stmt	+= "CREATE UNIQUE INDEX IncludeFilesPerFile_Pk  ON IncludeFilesPerFile (IdInclude, idFile); "
            stmt	+= "CREATE INDEX IncludeFilesPerFile_File       ON IncludeFilesPerFile (IdFile) ;"
            stmt	+= "CREATE INDEX IncludeFilesPerFile_Project    ON IncludeFilesPerFile (IdProject) ;"
            stmt	+= "CREATE INDEX IncludeFilesPerFile_Include    ON IncludeFilesPerFile (IdInclude); "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()
#endregion

#region Table FilesPerProject

            stmt    := "CREATE TABLE FilesPerProject ("
            stmt	+= " idFile integer NOT NULL, idProject integer NOT NULL, "
            stmt    += " PRIMARY KEY (idFile, idProject), "
            stmt	+= " FOREIGN KEY (idFile) 	 REFERENCES Files (Id)    ON DELETE CASCADE ON UPDATE CASCADE, "
            stmt    += " FOREIGN KEY (idProject) REFERENCES Projects (Id) ON DELETE CASCADE ON UPDATE CASCADE "
            stmt	+= " ) ;"
            stmt	+= "CREATE UNIQUE INDEX FilesPerProject_Pk  ON FilesPerProject (idFile, idProject); "
            stmt	+= "CREATE INDEX FilesPerProject_File       ON FilesPerProject (idFile) ;"
            stmt	+= "CREATE INDEX FilesPerProject_Project    ON FilesPerProject (idProject); "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

#endregion
#region Table Types

            stmt  	:= "CREATE TABLE Types ("
            stmt	+= " Id integer NOT NULL PRIMARY KEY, idFile integer NOT NULL, idProject integer NOT NULL, Name text NOT NULL COLLATE NOCASE, Namespace text NOT NULL COLLATE NOCASE, "
            stmt    += " Kind integer NOT NULL, BaseTypeName text COLLATE NOCASE, Attributes integer NOT NULL, "
            stmt    += " StartLine integer , StartColumn integer, EndLine integer , EndColumn integer, Start integer , Stop integer,  "
            stmt	+= " Sourcecode text , XmlComments text, ClassType integer NOT NULL, "
            stmt    += " FOREIGN KEY (idFile)    REFERENCES Files (Id)    ON DELETE CASCADE ON UPDATE CASCADE"
            stmt    += " FOREIGN KEY (idProject) REFERENCES Projects (Id) ON DELETE CASCADE ON UPDATE CASCADE"
            stmt	+= ") ;"
            stmt	+= "CREATE UNIQUE INDEX Types_Pk    ON Types (Id); "
            stmt	+= "CREATE INDEX Types_Name         ON Types (Name); "
            stmt	+= "CREATE INDEX Types_BaseTypeName ON Types (BaseTypeName); "
            stmt	+= "CREATE INDEX Types_Kind         ON Types (Kind); "
            stmt	+= "CREATE INDEX Types_Namespace    ON Types (Namespace); "
            // idFile and idProject are ON DELETE CASCADE foreign keys. Without an index SQLite has to
            // scan the whole table to enforce the cascade for every deleted Files / Projects row.
            stmt	+= "CREATE INDEX Types_File         ON Types (idFile); "
            stmt	+= "CREATE INDEX Types_Project      ON Types (idProject); "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

#endregion
#region Table Members

            stmt    := "CREATE TABLE Members ("
            stmt	+= " Id integer NOT NULL PRIMARY KEY, IdType integer NOT NULL , IdFile integer NOT NULL, "
            stmt	+= " Name text COLLATE NOCASE, Kind integer, Attributes integer NOT NULL, StartLine integer , StartColumn integer ,  "
            stmt	+= " EndLine integer , EndColumn integer , Start integer , Stop integer , Sourcecode text , XmlComments text,  ReturnType text, "
            stmt	+= " FOREIGN KEY (idType) REFERENCES Types (Id) ON DELETE CASCADE ON UPDATE CASCADE, "
            stmt    += " FOREIGN KEY (idFile) REFERENCES Files (Id) ON DELETE CASCADE ON UPDATE CASCADE"
            stmt	+= ");"
            stmt	+= "CREATE UNIQUE INDEX Members_Pk  ON Members (Id); "
            stmt	+= "CREATE INDEX Members_Name       ON Members (Name); "
            stmt	+= "CREATE INDEX Members_Type       ON Members (idType); "
            stmt	+= "CREATE INDEX Members_File       ON Members (idFile); "
            stmt	+= "CREATE INDEX Members_Kind       ON Members (Kind); "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

#endregion


#region Table Assemblies
            stmt    := "CREATE TABLE Assemblies ("
            stmt    += " Id integer NOT NULL PRIMARY KEY, Name text NOT NULL COLLATE NOCASE, AssemblyFileName text NOT NULL COLLATE NOCASE, "
            stmt    += " LastChanged DateTime NOT NULL, Size integer "
            stmt    += ") ;"
            stmt    += "CREATE UNIQUE INDEX Assemblies_Pk   ON Assemblies (Id);"
            stmt    += "CREATE INDEX Assemblies_Name        ON Assemblies (Name);"
            stmt    += "CREATE INDEX Assemblies_FileName    ON Assemblies (AssemblyFileName); "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

#endregion
#region Table AssembliesPerProject
            stmt    := "CREATE TABLE AssembliesPerProject ("
            stmt    += " Id integer NOT NULL PRIMARY KEY, idAssembly integer NOT NULL, idProject integer NOT NULL, "
            stmt    += " FOREIGN KEY (idAssembly) REFERENCES Assemblies (Id) ON DELETE CASCADE ON UPDATE CASCADE"
            stmt    += " FOREIGN KEY (idProject)  REFERENCES Projects (Id) ON DELETE CASCADE ON UPDATE CASCADE"
            stmt    += ") ;"
            stmt    += "CREATE UNIQUE INDEX AssembliesPerProject_Pk   ON AssembliesPerProject (Id);"
            stmt    += "CREATE INDEX AssembliesPerProject_Assembly    ON AssembliesPerProject (idAssembly);"
            stmt    += "CREATE INDEX AssembliesPerProject_Project     ON AssembliesPerProject (idProject);"
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

#endregion

#region Table ReferencedTypes
            stmt    := "CREATE TABLE ReferencedTypes ("
            stmt    += " Id integer NOT NULL PRIMARY KEY, idAssembly integer NOT NULL, Name text NOT NULL COLLATE NOCASE, Namespace text NOT NULL COLLATE NOCASE, "
            stmt    += " FullName text NOT NULL COLLATE NOCASE, Kind integer NOT NULL, BaseTypeName text COLLATE NOCASE, Attributes integer NOT NULL, "
            stmt    += " FOREIGN KEY (idAssembly) REFERENCES Assemblies (Id) ON DELETE CASCADE ON UPDATE CASCADE"
            stmt    += ") ;"
            stmt    += "CREATE UNIQUE INDEX ReferencedTypes_Pk      ON ReferencedTypes (Id); "
            stmt    += "CREATE INDEX ReferencedTypes_Name           ON ReferencedTypes (Name); "
            stmt    += "CREATE INDEX ReferencedTypes_BaseTypeName   ON ReferencedTypes (BaseTypeName); "
            stmt    += "CREATE INDEX ReferencedTypes_FullName       ON ReferencedTypes (FullName); "
            stmt    += "CREATE INDEX ReferencedTypes_Kind           ON ReferencedTypes (Kind); "
            stmt    += "CREATE INDEX ReferencedTypes_Namespace      ON ReferencedTypes (Namespace); "

            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()
#endregion

#region Table ReferencedGlobals
            stmt    := "CREATE TABLE ReferencedGlobals ("
            stmt    += " Id integer NOT NULL PRIMARY KEY, idAssembly integer NOT NULL, Name text NOT NULL COLLATE NOCASE, "
            stmt    += " FullName text NOT NULL COLLATE NOCASE, Kind integer NOT NULL, Attributes integer NOT NULL, Sourcecode text, ReturnType text, "
            stmt    += " FOREIGN KEY (idAssembly) REFERENCES Assemblies (Id) ON DELETE CASCADE ON UPDATE CASCADE"
            stmt    += ") ;"
            stmt    += "CREATE UNIQUE INDEX ReferencedGlobals_Pk      ON ReferencedGlobals (Id); "
            stmt    += "CREATE INDEX ReferencedGlobals_Name           ON ReferencedGlobals (Name); "
            stmt    += "CREATE INDEX ReferencedGlobals_Kind           ON ReferencedGlobals (Kind); "

            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()
#endregion


#region Table CommentTasks
            stmt    :=  "CREATE TABLE CommentTasks ("
            stmt    +=  " Id integer NOT NULL PRIMARY KEY, idFile integer NOT NULL, Line integer, Column integer, Priority integer,  "
            stmt    +=  " Comment text NOT NULL, "
            stmt    +=  " FOREIGN KEY (idFile) REFERENCES Files (Id) ON DELETE CASCADE ON UPDATE CASCADE"
            stmt    += ") ;"
            stmt    += "CREATE UNIQUE INDEX CommentTasks_Pk ON CommentTasks (Id); "
            stmt    += "CREATE INDEX CommentTasks_File      ON CommentTasks (idFile); "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()
#endregion

#region Table ExtensionMethods
            stmt    :=  "CREATE TABLE ExtensionMethods ("
            stmt    +=  " Id integer NOT NULL PRIMARY KEY, idMember integer NOT NULL, FullName text NOT NULL COLLATE NOCASE, "
            stmt    +=  " FOREIGN KEY (idMember) REFERENCES Members (Id) ON DELETE CASCADE ON UPDATE CASCADE"
            stmt    += ") ;"
            stmt    += "CREATE UNIQUE INDEX ExtensionMethods_Pk ON ExtensionMethods (Id); "
            stmt    += "CREATE INDEX ExtensionMethods_Type      ON ExtensionMethods (FullName); "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()
#endregion
#region Table ExtensionMethods
            stmt    :=  "CREATE TABLE OpenDesignerFiles ("
            stmt    +=  " Id integer NOT NULL PRIMARY KEY, FullName text NOT NULL COLLATE NOCASE "
            stmt    += ") ;"
            stmt    += "CREATE UNIQUE INDEX OpenDesignerFiles_Pk    ON OpenDesignerFiles (Id); "
            stmt    += "CREATE UNIQUE INDEX OpenDesignerFiles_Name  ON OpenDesignerFiles (FullName); "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()
#endregion

            cmd:Parameters:Clear()

#region views
            stmt := " CREATE VIEW ProjectFiles AS SELECT fp.IdFile, f.FileName, f.FileType, f.LastChanged, f.Size, fp.IdProject, p.ProjectFileName, p.Framework " + ;
                " FROM Files f JOIN FilesPerProject fp ON f.Id = fp.IdFile JOIN Projects p ON fp.IdProject = P.Id"
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()


            stmt := " CREATE VIEW FileIncludeFiles AS SELECT distinct iff.IdFile, f.FileName, i.FileName as Include " + ;
                " from Files f " + ;
                " JOIN IncludeFilesPerFile iff on f.id = iff.IdFile " + ;
                " JOIN IncludeFiles i ON iff.IdInclude = i.Id "

            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

            stmt := " CREATE VIEW ProjectIncludeFiles AS SELECT distinct ipf.IdProject, i.Id, i.FileName " + ;
                " FROM IncludeFilesPerFile ipf " + ;
                " JOIN IncludeFiles i ON ipf.IdInclude = i.Id "

            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

            stmt := " CREATE VIEW ProjectGlobalUsings AS "+;
                " SELECT distinct pf.IdProject, u.Name, u.ReturnType, u.Sourcecode, u.Attributes "+;
                " FROM ProjectFiles pf JOIN Members u ON pf.IdFile = u.IdFile where kind = " + ((Int) Kind.Using).ToString() +;
                " and sourcecode like '%Global%' "

            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

            stmt := "CREATE VIEW TypeMembers AS SELECT m.*, t.Name AS TypeName, t.Namespace, t.BaseTypeName, t.ClassType " + ;
                " FROM members m JOIN Types t ON m.IdType = t.Id"
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

            stmt := "CREATE VIEW ProjectTypes AS SELECT t.*, pf.FileName, pf.ProjectFileName, pf.Framework " +;
                " FROM Types t  JOIN ProjectFiles pf ON t.IdFile = pf.IdFile and t.IdProject = pf.IdProject "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

            stmt := " CREATE VIEW ProjectNamespaces AS Select distinct p.idProject, t.Namespace FROM Types t  Inner JOIN Files f ON t.idfile = f.id inner JOIN FilesPerProject p ON p.idFile = f.Id WHERE t.namespace != '' "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

            stmt := "CREATE VIEW ProjectMembers AS SELECT m.*, pf.IdProject, pf.FileName, pf.ProjectFileName, pf.Framework " +;
                " FROM TypeMembers m  JOIN ProjectFiles pf ON m.IdFile = pf.IdFile " + ;
                " JOIN ProjectTypes pt ON pf.IdProject = pt.IdProject and m.IdType = pt.Id "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

            stmt := "CREATE VIEW AssemblyTypes AS SELECT rt.*, rt.IdAssembly, a.AssemblyFileName " +;
                " FROM ReferencedTypes rt  JOIN Assemblies a ON rt.IdAssembly = a.Id "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

            stmt := "CREATE VIEW AssemblyGlobals AS SELECT rg.*, rg.IdAssembly, a.AssemblyFileName " +;
                " FROM ReferencedGlobals rg  JOIN Assemblies a ON rg.IdAssembly = a.Id "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

            stmt := "CREATE VIEW AssemblyNamespaces AS select distinct T.IdAssembly, T.AssemblyFileName, T.Namespace FROM AssemblyTypes T "
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

            stmt := " CREATE VIEW ProjectCommentTasks AS SELECT c.*, pf.IdProject, pf.ProjectFileName, pf.Framework, pf.FileName FROM CommentTasks c" + ;
                " JOIN ProjectFiles pf ON c.IdFile = pf.IdFile JOIN Projects p ON pf.IdProject = p.Id"
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

            stmt := " CREATE VIEW ProjectExtensionMethods as SELECT em.FullName, pm.*  FROM ExtensionMethods em" + ;
                " JOIN ProjectMembers pm ON em.IdMember = pm.Id"
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()
#endregion

#region Table DB_Version
            stmt  	:= 	"CREATE TABLE Db_Version ("
            stmt	   += 	" Id integer NOT NULL PRIMARY KEY, Version REAL not null,"
            stmt	   += 	" MsSqlite integer NOT NULL"
            stmt	   +=  ")"
            cmd:CommandText := stmt
            cmd:ExecuteNonQuery()

            stmt	:=  "INSERT INTO Db_Version(Version, MsSqlite) values ($version, $mssqlite)"
            cmd:CommandText := stmt
            cmd:Parameters:Clear()
            cmd:Parameters:AddWithValue("$version",CurrentDbVersion)
            cmd:Parameters:AddWithValue("$mssqlite",iif(UseMicrosoftSQLite, 1,0))
            cmd:ExecuteNonQuery()
#endregion

#region Table DB_Parser
            // the parser that fills the database (IDE integration): a different one at the next open rebuilds it
            stmt  	:= 	"CREATE TABLE Db_Parser (Id integer NOT NULL PRIMARY KEY, Parser TEXT)"
            cmd:CommandText := stmt
            cmd:Parameters:Clear()
            cmd:ExecuteNonQuery()
            cmd:CommandText := "INSERT INTO Db_Parser(Parser) values ($parser)"
            cmd:Parameters:Clear()
            cmd:Parameters:AddWithValue("$parser", ActiveParserName)
            cmd:ExecuteNonQuery()
#endregion
        CATCH e as Exception
            Log("Error creating database schema")
            XSettings.Exception(e)
        END TRY



    END LOCK
    RETURN

STATIC METHOD ValidateSchema( Connection AS DbConnection) AS LOGIC
    LOCAL lOk AS LOGIC
    lOk := TRUE
    BEGIN LOCK Connection
        Log("Validate database schema start")
        DO WHILE lOk
            USING VAR cmd  := CreateCommand("SELECT 1", Connection)
            VAR stmt := "SELECT count(name) from Sqlite_master WHERE type='table' AND name=$table"
            cmd:CommandText := stmt
            VAR Tables := <STRING> {"Projects","FilesPerProject","Files", "Types", "Members", "Db_Version","Assemblies","ReferencedTypes","CommentTasks", "ReferencedGlobals"}
            FOREACH VAR Table IN Tables
                cmd:Parameters:Clear()
                cmd:Parameters:AddWithValue("$table",Table)
                VAR num := (INT64) cmd:ExecuteScalar()
                IF num != 1
                    lOk := FALSE
                    EXIT
                ENDIF
            NEXT
            IF lOk
                cmd:CommandText := "SELECT Max(Version) from Db_version"
                VAR vers := (System.Double) 0.0
                TRY
                    vers := (System.Double) cmd:ExecuteScalar()
                CATCH  as Exception
                    vers := (System.Double) 0.0
                END TRY
                IF vers != CurrentDbVersion
                    lOk := FALSE
                ENDIF
                IF lOk
                    cmd:CommandText := "SELECT Max(MsSqlite) from Db_version"
                    var useMs := (Int64) 0
                    useMs := (Int64) cmd:ExecuteScalar()
                    if UseMicrosoftSQLite
                        lOk := useMs != 0
                    else
                        lOk := useMs == 0
                    endif
                ENDIF
            ENDIF
            IF lOk
                // A database written by the other parser is rebuilt; a database without Db_Parser is XsParser's
                cmd:CommandText := "SELECT count(name) from Sqlite_master WHERE type='table' AND name='Db_Parser'"
                cmd:Parameters:Clear()
                VAR stored := "XsParser"
                IF (INT64) cmd:ExecuteScalar() == 1
                    cmd:CommandText := "SELECT Parser from Db_Parser"
                    VAR value := cmd:ExecuteScalar()
                    IF value IS STRING VAR parser
                        stored := parser
                    ENDIF
                ENDIF
                IF ! String.Equals(stored, ActiveParserName, StringComparison.OrdinalIgnoreCase)
                    Log(i"Database written by {stored}, the active parser is {ActiveParserName}: rebuild")
                    lOk := FALSE
                ENDIF
            ENDIF
            EXIT
        ENDDO
    END LOCK
    Log(i"Validate database schema: {lOk}")
    RETURN lOk

STATIC PRIVATE METHOD ExecuteSimpleSql(cSql AS STRING) AS VOID
    // For statements that take no parameters and return nothing, such as BEGIN and COMMIT.
    // The caller is expected to hold the lock on oConn.
    USING VAR cmd := CreateCommand(cSql, oConn)
    cmd:ExecuteNonQuery()
    RETURN

STATIC METHOD DeleteOrphanIncludeFiles() AS VOID
    // Drop IncludeFiles rows that no longer belong to any file.
    // This used to run inside UpdateFileContents, once for every file written: a full anti
    // join over IncludeFilesPerFile, while holding the lock that serializes the whole code
    // model. A cold walk of a large VO solution does that 39387 times. Orphan rows are harmless
    // until they are cleaned up - nothing reads them, and UpdateIncludeFiles reuses a row
    // when the include comes back - so once per project walk is enough.
    CHECKIFOPEN
    BEGIN LOCK dbLock
        CHECKIFOPEN
        TRY
            Log("Delete orphan include files")
            USING VAR cmd := CreateCommand("Delete from IncludeFiles where Id not in (select IdInclude from IncludeFilesPerFile)", oConn)
            cmd:ExecuteNonQuery()
        CATCH e AS Exception
            Log("Error deleting orphaned include files")
            XSettings.Exception(e)
        END TRY
    END LOCK
    RETURN

STATIC METHOD DeleteOrphanFiles() AS List<STRING>
    VAR result := List<STRING>{}
    CHECKIFOPEN result
    Log("Delete Orphan files")
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            var project := XSolution.OrphanedFilesProject
            Read(project)
            USING VAR cmd := CreateCommand("Delete from FilesPerProject where IdProject = "+project:Id:ToString(), oConn)
            cmd:ExecuteScalar()
            cmd:CommandText := "Delete from Files where Id not in (select IdFile from FilesPerProject)"
            cmd:ExecuteScalar()

            cmd:CommandText := "Delete from IncludeFiles where Id not in (select IdInclude from IncludeFilesPerFile)"
            cmd:ExecuteScalar()

            // Assemblies that no project references any more, with their types and globals (cascade).
            // Only here: no XAssembly has read its Id from the database yet.
            cmd:CommandText := "Delete from Assemblies where Id not in (select IdAssembly from AssembliesPerProject)"
            cmd:ExecuteScalar()

        CATCH e AS Exception
            Log("Error deleting orphaned files")
            XSettings.Exception(e)
        END TRY

    END LOCK
    MarkChanged()
    Log(i" Deleted Orphan Files")
    RETURN result

STATIC METHOD DeleteMissingFiles() AS VOID
    CHECKIFOPEN
    Log("Delete Missing files from database")
    BEGIN LOCK dbLock
        CHECKIFOPEN
        TRY
            VAR missingIds := List<INT64>{}
            USING VAR cmd := CreateCommand("SELECT FileName, ID FROM Files", oConn)
            USING VAR rdr := cmd:ExecuteReader()
            DO WHILE rdr:Read()
                VAR filename := rdr:GetString(0)
                if ! System.IO.File.Exists(filename)
                    Log(i"Delete missing file '{filename}' from the database ")
                    missingIds:Add(rdr:GetInt64(1))
                endif
            ENDDO
            rdr:Close()
            cmd:CommandText := "Delete from Files where Id in (" + String.Join(",", missingIds) + ")"
            cmd:ExecuteScalar()
        CATCH e AS Exception
            Log("Error deleting missing files")
            XSettings.Exception(e)
        END TRY

    END LOCK
    MarkChanged()
    Log(i" Deleted Missing Files")
    RETURN


STATIC METHOD GetOpenDesignerFiles() AS List<STRING>
    VAR result := List<STRING>{}
    CHECKIFOPEN result
    Log("Get Open Designer files")
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR cmd := CreateCommand("SELECT FullName from OpenDesignerFiles", oConn)
            USING VAR rdr := cmd:ExecuteReader()
            DO WHILE rdr:Read()
                VAR name := rdr:GetString(0)
                result:Add(name)
            ENDDO
        CATCH e AS Exception
            Log("Error reading open designer files")
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetOpenDesignerFiles returned {result.Count} names")
    RETURN result
STATIC METHOD SaveOpenDesignerFiles(Files AS List<STRING>) AS LOGIC
    VAR result := TRUE
    CHECKIFOPEN result
    Log("Start Save")
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR cmd := CreateCommand("DELETE from OpenDesignerFiles", oConn)
            cmd:ExecuteNonQuery()
            cmd:CommandText := "Insert into OpenDesignerFiles(FullName) values ($name);"
            FOREACH VAR File IN Files
                cmd:Parameters:Clear()
                cmd:Parameters:AddWithValue("$name",File)
                cmd:ExecuteNonQuery()
            NEXT
        CATCH e AS Exception
            XSettings.Exception(e)
            result := FALSE
        END TRY
    END LOCK
    Log(i"returned {result}")
    RETURN result

STATIC METHOD GetProjectsPerFile(File as XFile) AS List<Int64>
    VAR result := List<INT64>{}
    CHECKIFOPEN result
    Log("Get Projects for file: "+File:FullPath)
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR cmd := CreateCommand("SELECT DISTINCT IdProject from FilesPerProject where IdFile = $file", oConn)
            cmd:Parameters:AddWithValue("$file",File:Id)
            USING VAR rdr := cmd:ExecuteReader()
            DO WHILE rdr:Read()
                result:Add(rdr:GetInt64(0))
            ENDDO
        CATCH e AS Exception
            Log("Error reading projects")
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetProjectsPerFile returned {result.Count} names")
    RETURN result

STATIC METHOD GetProjectFileNames() AS List<STRING>
    VAR result := List<STRING>{}
    CHECKIFOPEN result
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR cmd := CreateCommand("SELECT DISTINCT ProjectFileName, Framework from Projects", oConn)
            USING VAR rdr := cmd:ExecuteReader()
            DO WHILE rdr:Read()
                VAR name        := DbToString(rdr:GetString(0))
                VAR framework   := DbToString(rdr:GetString(1))
                result:Add(name+"|"+framework)
            ENDDO
        CATCH e AS Exception
            Log("Error reading project filenames ")
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetProjectNames returned {result.Count} names")
    RETURN result

#region CRUD projects
STATIC METHOD Read(oProject AS XProject) AS VOID
    CHECKIFOPEN
    IF String.IsNullOrEmpty(oProject:FileName)
        Log("Empty filename for project")
        RETURN
    ENDIF
    VAR file        := oProject:FileName
    var framework   := oProject:Framework
    VAR lUpdated := FALSE
    Log(i"Read Project info for project {file}")
    BEGIN LOCK dbLock
        CHECKIFOPEN
        TRY
            USING VAR cmd := CreateCommand("", oConn)
            cmd:CommandText := "SELECT Id, ProjectFileName from Projects WHERE ProjectFileName = $file and Framework = $framework"
            cmd:Parameters:AddWithValue("$file",file)
            cmd:Parameters:AddWithValue("$framework",framework)
            VAR lOk := FALSE
            BEGIN USING VAR rdr := cmd:ExecuteReader()
                IF rdr:Read()
                    oProject:Id := rdr:GetInt64(0)
                    lOk := TRUE
                ENDIF
            END USING
            IF ! lOk
                cmd:CommandText := "INSERT INTO Projects( ProjectFileName, Startup, Framework ) values ($file, 0, $framework); SELECT last_insert_rowid() "
                VAR Id := (INT64) cmd:ExecuteScalar()
                oProject:Id := Id
                lUpdated := TRUE
            ENDIF
            projectsInSession:Add(oProject:Id)
            if (! String.IsNullOrEmpty(framework))
                cmd:CommandText := "DELETE FROM Projects where ProjectFileName = $file and FrameWork = ''"
                cmd:ExecuteNonQuery()
            endif
        CATCH e AS Exception
            Log("Error reading project : "+oProject:FileName+" "+oProject:Id:ToString())
            XSettings.Exception(e)
        END TRY
    END LOCK
    IF lUpdated
        CommitWhenNeeded()
    ENDIF
    RETURN
STATIC METHOD SaveStartuprojects(Projects as List<String>) as VOID
    CHECKIFOPEN
    Log("Update startup projects")
    BEGIN LOCK dbLock
        CHECKIFOPEN
        USING var cmd := CreateCommand("Update projects set Startup = 0", oConn)
        cmd:ExecuteNonQuery()
        foreach var proj in Projects
            cmd:CommandText := "Update projects set Startup = 1 where ProjectFileName = $file"
            cmd:Parameters:Clear()
            cmd:Parameters:AddWithValue("$file",proj)
            cmd:ExecuteNonQuery()
        next
    END LOCK
    RETURN
STATIC METHOD GetStartupProjects() as List<string>
    VAR result := List<STRING>{}
    CHECKIFOPEN result
    Log("Load startup projects")
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING var cmd := CreateCommand("Select ProjectFileName from projects where Startup = 1", oConn)
            USING VAR rdr := cmd:ExecuteReader()
            DO WHILE rdr:Read()
                VAR name := rdr:GetString(0)
                result:Add(name)
            ENDDO
        CATCH e as Exception
            Log("Error getting startup Projects")
            XSettings.Exception(e)
        END TRY

    END LOCK
    RETURN result

STATIC METHOD GetFileNames(oProject AS XProject) AS List<STRING>
    VAR result := List<STRING>{}
    CHECKIFOPEN result
    Log("Get File Names for "+oProject:Name)
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR cmd := CreateCommand("SELECT FileName from ProjectFiles where idProject = "+oProject:Id:ToString(), oConn)
            USING VAR rdr := cmd:ExecuteReader()
            DO WHILE rdr:Read()
                VAR name := rdr:GetString(0)
                result:Add(name)
            ENDDO
        CATCH e as Exception
            Log("Error getting file names for project   : "+oProject:Name)
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetFileNames returned {result.Count} names")
    RETURN result


STATIC METHOD GetProjectIncludeFiles(oProject AS XProject) AS List<STRING>
    VAR result := List<STRING>{}
    CHECKIFOPEN result
    Log("Get Includes for "+oProject:Name)
    TRY
        BEGIN LOCK dbLock
            CHECKIFOPEN result
            USING VAR cmd := CreateCommand("SELECT FileName from ProjectIncludeFiles where idProject = "+oProject:Id:ToString(), oConn)
            USING VAR rdr := cmd:ExecuteReader()
            DO WHILE rdr:Read()
                VAR name := rdr:GetString(0)
                result:Add(name)
            ENDDO
        END LOCK
    CATCH e as Exception
        Log("Error getting include files for project   : "+oProject:Name)
        XSettings.Exception(e)
    END TRY
    Log(i"GetFileNames returned {result.Count} names")
    RETURN result

STATIC METHOD DeleteProject(cFileName AS STRING) AS VOID
    CHECKIFOPEN
    // Not when the solution is opened: the code models of CPS projects (one per TargetFramework) are created
    // after AfterOpen(), so this deleted their files and types on every load. See DeleteProjectsNotInSession.
    // IF String.IsNullOrEmpty(cFileName)
        // Log("Empty cFilename")
        // RETURN
    // ENDIF
    // Log(i"Delete Project {cFileName}")
    // BEGIN LOCK oConn
        // TRY
            // USING VAR cmd := CreateCommand("", oConn)
            // local cFramework := "" as STRING
            // if cFileName:Contains("|")
                // VAR parts := cFileName:Split('|')
                // cFileName := parts[1]
                // cFramework := parts[2]
            // endif
            // cmd:CommandText := "delete from Projects where ProjectFileName = $file and Framework = $framework"
            // cmd:Parameters:AddWithValue("$file",cFileName)
            // cmd:Parameters:AddWithValue("$framework",cFramework)
            // cmd:ExecuteNonQuery()
        // CATCH e as Exception
            // Log("Error deleting project   : "+cFileName)
            // XSettings.Exception(e)
        // END TRY
    // END LOCK
    // CommitWhenNeeded()

/// <summary>
/// Deletes the projects that no XProject has read since the database was opened, with their files, types
/// and assembly references (cascade): projects removed from the solution and TargetFrameworks that are
/// no longer used. Call when the solution closes, before the database is saved.
/// </summary>
STATIC METHOD DeleteProjectsNotInSession() AS VOID
    CHECKIFOPEN
    BEGIN LOCK dbLock
        CHECKIFOPEN
        IF projectsInSession:Count == 0
            // Nothing was read: deleting would empty the database
            RETURN
        ENDIF
        TRY
            VAR sIds := String.Join(",", projectsInSession)
            USING VAR cmd := CreateCommand("Delete from Projects where Id not in ("+sIds+")", oConn)
            VAR deleted := cmd:ExecuteNonQuery()
            Log(i"Deleted {deleted} projects that were not used in this session")
        CATCH e AS Exception
            Log("Error deleting projects that were not used in this session")
            XSettings.Exception(e)
        END TRY
    END LOCK
    MarkChanged()

    STATIC METHOD SaveProjectAssemblyReferences(oProject as XProject, Assemblies as List<XAssembly>) AS VOID
        CHECKIFOPEN
        IF oProject == NULL .or. oProject:Id <= 0
            Log("Invalid project for saving assembly references")
            RETURN
        endif
        Log(i"Update Assembly References for Project {oProject:Name}")
        BEGIN LOCK dbLock
            CHECKIFOPEN
            TRY
                USING VAR cmd := CreateCommand("", oConn)
                var current := List<Int64>{}
                cmd:CommandText := "select idAssembly from AssembliesPerProject where idProject = "+oProject:Id:ToString()
                USING VAR rdr := cmd:ExecuteReader()
                DO WHILE rdr:Read()
                    VAR id := rdr:GetInt64(0)
                    current:Add(id)
                ENDDO
                rdr:Close()
                var sIds := ""
                var first := TRUE
                cmd:CommandText := "insert into AssembliesPerProject(idAssembly, idProject) values ($idAssembly, $idProject)"
                cmd:Parameters:AddWithValue("$idProject",oProject:Id)
                cmd:Parameters:AddWithValue("$idAssembly",0)
                FOREACH var asm in Assemblies
                    IF ! first
                        sIds += ","
                    ELSE
                        first := false
                    ENDIF
                    sIds += asm:Id:ToString()
                    if (! current:Contains(asm:Id))
                        cmd:Parameters["$idAssembly"].Value := asm:Id
                        cmd:ExecuteNonQuery()
                    endif
                NEXT
                cmd:CommandText := "delete from AssembliesPerProject where idProject = "+oProject:Id:ToString() + " and idAssembly not in ("+sIds+")"
                cmd:ExecuteNonQuery()
                // Assemblies that no project references any more are deleted in DeleteOrphanFiles, when the
                // database is opened. Not here: the projects resolve their references on many threads, and an
                // assembly another project has just read is not linked to it yet. Deleting it here removed its
                // types, and every later save of the references of every project failed (FOREIGN KEY) on it.
            CATCH e as Exception
                Log("Error updating project assembly references for "+oProject:Name)
                XSettings.Exception(e)
            END TRY

        END LOCK
        CommitWhenNeeded()

#endregion

#region CRUD files

STATIC METHOD DeleteFile(cFileName AS STRING) AS VOID
    CHECKIFOPEN
    IF String.IsNullOrEmpty(cFileName)
        Log("Empty cFilename")
        RETURN
    ENDIF
    Log(i"Delete File {cFileName}")
    BEGIN LOCK dbLock
        CHECKIFOPEN
        TRY
            USING VAR cmd := CreateCommand("", oConn)
            cmd:CommandText := "DELETE FROM Files WHERE FileName = $file"
            cmd:Parameters:AddWithValue("$file",cFileName)
            cmd:ExecuteNonQuery()
        CATCH e as Exception
            Log("Error deleting file   : "+cFileName)
            XSettings.Exception(e)
        END TRY
    END LOCK
    MarkChanged()
    CommitWhenNeeded()

STATIC METHOD GetFilename(idFile as Int64) AS STRING
    local result := "" as string
    CHECKIFOPEN result
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR cmd := CreateCommand("", oConn)
            cmd:CommandText := "SELECT FileName from Files where id = "+idFile:ToString()
            USING VAR rdr := cmd:ExecuteReader()
            if rdr:Read()
                result := rdr:GetString(0)
            endif
        CATCH e AS Exception
            Log("Error getting file name for : "+idFile:ToString())
            XSettings.Exception(e)

        END TRY
    END LOCK
    return result


STATIC METHOD Read(oFile AS XFile) AS VOID
    CHECKIFOPEN
    IF String.IsNullOrEmpty(oFile:FullPath)
        Log("Empty file name")
        RETURN
    ENDIF
    VAR file    := oFile:FullPath
    Log(i"Read File info for file {file}")
    /*
    "Create Table Files ("
    " Id integer NOT NULL PRIMARY KEY, FileName text NOT NULL COLLATE NOCASE "
    " FileType integer NOT NULL, LastChanged DateTime NOT NULL, Size integer"
    " )"

    "Create Table FilesPerProject ("
    " idFile integer NOT NULL, idProject integer NOT NULL, "
    " PRIMARY KEY (idFile, idProject), "
    " FOREIGN KEY (idFile) 	  REFERENCES Files (Id)    ON DELETE CASCADE ON UPDATE CASCADE, "
    " FOREIGN KEY (idProject) REFERENCES Projects (Id) ON DELETE CASCADE ON UPDATE CASCADE "
    " )"


    */
    LOCAL lUpdated := FALSE AS LOGIC
    BEGIN LOCK dbLock
        CHECKIFOPEN
        TRY
            USING VAR cmd := CreateCommand("", oConn)
            cmd:CommandText := "SELECT Id, LastChanged, Size FROM Files WHERE FileName = $file"
            cmd:Parameters:AddWithValue("$file",file)
            VAR lOk := FALSE
            BEGIN USING VAR rdr := cmd:ExecuteReader()
                IF rdr:Read()
                    oFile:Id                := rdr:GetInt64(0)
                    oFile:LastChanged       := rdr:GetDateTime(1)
                    // these can be NULL
                    oFile:Size              := DbToInt(rdr[2])

                    lOk := TRUE
                ENDIF
            END USING
            IF ! lOk
                cmd:Parameters:AddWithValue("$type",(INT) oFile:XFileType)
                cmd:Parameters:AddWithValue("$last", DateTime.MinValue)
                cmd:CommandText := "INSERT INTO Files( FileName, FileType, LastChanged, Size ) VALUES ( $file, $type, $last, 0); "+ ;
                    "SELECT last_insert_rowid() "
                VAR Id := (INT64) cmd:ExecuteScalar()
                oFile:Id := Id
                oFile:LastChanged := DateTime.MinValue
                oFile:Size        := 0
                lUpdated := TRUE
            ENDIF
            cmd:CommandText := "SELECT count(idFile) FROM FilesPerProject WHERE idFile = $idFile and idProject = $idProject"
            cmd:Parameters:Clear()
            cmd:Parameters:AddWithValue("$idFile",oFile:Id)
            cmd:Parameters:AddWithValue("$idProject",oFile:Project:Id)
            VAR count := (INT64) cmd:ExecuteScalar()
            IF (count == 0)
                cmd:CommandText := "INSERT INTO FilesPerProject(idFile, idProject) VALUES ($idFile, $idProject)"
                cmd:ExecuteNonQuery()
                IF lOk .AND. oFile:LastChanged != DateTime.MinValue
                    // LastChanged and Size belong to the file, not to the project. Another project (for example the
                    // other TargetFramework of a cross targeting project) has already parsed the file, so this project
                    // has no types for it yet. Mark the file as not parsed in the database, not only in this XFile:
                    // the walk reads the file again through FindXFile. The next parse writes the types for all
                    // projects of the file (UpdateFileContents).
                    cmd:CommandText := "UPDATE Files SET LastChanged = $last, Size = 0 WHERE Id = $idFile"
                    cmd:Parameters:Clear()
                    cmd:Parameters:AddWithValue("$idFile",oFile:Id)
                    cmd:Parameters:AddWithValue("$last", DateTime.MinValue)
                    cmd:ExecuteNonQuery()
                    oFile:LastChanged := DateTime.MinValue
                    oFile:Size        := 0
                    lUpdated := TRUE
                ENDIF
            ENDIF

        CATCH e AS Exception
            Log("Error reading file : "+oFile:FullPath+" "+oFile:Id:ToString())
            XSettings.Exception(e)

        END TRY
    END LOCK
    IF lUpdated
        CommitWhenNeeded()
    ENDIF
    RETURN

STATIC PRIVATE METHOD UpdateFileData(oFile AS XFile) AS VOID
    CHECKIFOPEN
    Log(i"Update File info for file {oFile.FullPath}")
    lastFileDataHoldMs := 0
    // the file system is asked in front of the lock, not while every other walker thread waits for it
    IF ! ReadFileStamp(oFile)
        RETURN
    ENDIF
    BEGIN LOCK dbLock
        VAR holdWatch := System.Diagnostics.Stopwatch.StartNew()
        CHECKIFOPEN
        TRY
            WriteFileStamp(oFile)
        CATCH e AS Exception
            Log("Error updating File data : "+oFile:FullPath+" "+oFile:Id:ToString())
            XSettings.Exception(e)
        END TRY
        lastFileDataHoldMs := holdWatch:Elapsed:TotalMilliseconds
    END LOCK
    RETURN

/// <summary>Adds the ticks since the last call to section <paramref name="section"/> (1 to 6) and restarts the watch. Under dbLock.</summary>
STATIC PRIVATE METHOD AddSectionTicks(section AS INT, watch AS System.Diagnostics.Stopwatch) AS VOID
    sectionTicks[section] += watch:ElapsedTicks
    watch:Restart()
    RETURN

/// <summary>Starts the dbLock sampler once (a background thread that tries the lock about every millisecond and counts how
/// often it is held by another thread); TakeSectionTimes reports and resets the share. Diagnostic of the walk timing only.</summary>
STATIC METHOD StartLockSampling() AS VOID
    IF lockSampler != NULL
        RETURN
    ENDIF
    lockSampler := System.Threading.Thread{{ =>
        DO WHILE TRUE
            IF System.Threading.Monitor.TryEnter(dbLock)
                System.Threading.Monitor.Exit(dbLock)
            ELSE
                System.Threading.Interlocked.Increment(REF lockBusySamples)
            ENDIF
            System.Threading.Interlocked.Increment(REF lockSamples)
            System.Threading.Thread.Sleep(1)
        ENDDO
    }}
    lockSampler:IsBackground := TRUE
    lockSampler:Name := "X# CodeModel dbLock sampler"
    lockSampler:Start()
    RETURN

/// <summary>The summed section times of UpdateFileContents since the last call, as "files=n select= delete= types= locals=
/// includes= commit=" in milliseconds, and resets them (the walker writes them per project with the walk timing).</summary>
STATIC METHOD TakeSectionTimes() AS STRING
    BEGIN LOCK dbLock
        VAR f := System.Diagnostics.Stopwatch.Frequency / 1000.0
        VAR result := String.Format(System.Globalization.CultureInfo.InvariantCulture, "files={0} select={1:F1} delete={2:F1} types={3:F1} locals={4:F1} includes={5:F1} commit={6:F1} lockbusy={7}/{8}", ;
            sectionFiles, sectionTicks[1] / f, sectionTicks[2] / f, sectionTicks[3] / f, sectionTicks[4] / f, sectionTicks[5] / f, sectionTicks[6] / f, ;
            System.Threading.Interlocked.Exchange(REF lockBusySamples, 0), System.Threading.Interlocked.Exchange(REF lockSamples, 0))
        System.Array.Clear(sectionTicks, 0, sectionTicks:Length)
        sectionFiles := 0
        RETURN result
    END LOCK

/// <summary>LastChanged and Size of <paramref name="oFile"/> from the disk; FALSE when the file does not exist (files from
/// SCC do not always exist), then nothing is to be written. No lock: it reads the file system only.</summary>
STATIC PRIVATE METHOD ReadFileStamp(oFile AS XFile) AS LOGIC
    IF ! File.Exists(oFile:FullPath)
        RETURN FALSE
    ENDIF
    VAR fi            := FileInfo{oFile:FullPath}
    oFile:LastChanged := fi:LastWriteTime
    oFile:Size        := fi:Length
    RETURN TRUE

/// <summary>Writes LastChanged and Size of <paramref name="oFile"/> (<see cref="ReadFileStamp"/>) to its Files row. The caller holds dbLock.</summary>
STATIC PRIVATE METHOD WriteFileStamp(oFile AS XFile) AS VOID
    USING VAR oCmd := CreateCommand("UPDATE Files SET LastChanged = $last, Size = $size WHERE id = "+oFile:Id:ToString(), oConn)
    oCmd:Parameters:AddWithValue("$last", oFile:LastChanged)
    oCmd:Parameters:AddWithValue("$size", oFile:Size)
    oCmd:ExecuteNonQuery()
    RETURN

STATIC METHOD Update(oFile AS XFile) AS VOID
    // No need to do this in the background.
    // It is called on a background thread while editing
    // and also called on a background thread when scanning at startup
    CHECKIFOPEN
    IF oFile:Id == -1
        XDatabase.Read(oFile)
    ENDIF
    lastLockWaitMs := 0
    lastLockHoldMs := 0
    lastExtMs := 0
    lastFileDataHoldMs := 0
    IF oFile:HasCode
        // Before the lock: this may wait for a lock that another thread holds while it waits for dbLock
        ResolveExtensionMethodParameters(oFile)
    ENDIF
    // The file system is asked in front of the lock
    VAR lStamp := oFile:HasCode .AND. ReadFileStamp(oFile)
    VAR watch := System.Diagnostics.Stopwatch.StartNew()
    // One lock for both: Read(XFile) may add the file to another project in between. It then marks the file as
    // not parsed, because UpdateFileContents wrote no types for that project, and UpdateFileData must not undo that.
    // A code file's LastChanged and Size are written in the transaction of its contents; UpdateFileData only when
    // that did not write them.
    BEGIN LOCK dbLock
        lastLockWaitMs := watch:Elapsed:TotalMilliseconds
        VAR stampWritten := oFile:HasCode .AND. UpdateFileContents(oFile, lStamp)
        watch:Restart()
        IF ! stampWritten
            UpdateFileData(oFile)
        ENDIF
        lastFileDataMs := watch:Elapsed:TotalMilliseconds
    END LOCK
    MarkChanged()
    watch:Restart()
    CommitWhenNeeded()
    lastCommitMs := watch:Elapsed:TotalMilliseconds
    RETURN

STATIC PRIVATE METHOD AddMembers(typedef as XSourceTypeSymbol, oFile as XFile) AS VOID
    /*
    "Create Table Members ("
    " Id integer NOT NULL PRIMARY KEY, IdType integer NOT NULL , IdFile integer NOT NULL, "
    " Name text COLLATE NOCASE, Kind integer , Attributes integer , "
    " SourceCode text, XmlComments text, StartLine integer , StartColumn integer ,  "
    " EndLine integer , EndColumn integer , Start integer , Stop integer , ReturnType text "
    " FOREIGN KEY (idType) REFERENCES Types (Id) ON DELETE CASCADE ON UPDATE CASCADE, "
    " FOREIGN KEY (idFile) REFERENCES Files (Id) ON DELETE CASCADE ON UPDATE CASCADE"
    ")"
    */
    USING VAR oCmdExtens := CreateCommand("select 1", oConn)
    oCmdExtens:CommandText := "insert into ExtensionMethods (IdMember, FullName) Values ($idmember,$fullname)"

    USING var oCmd:= CreateCommand("Select 1", oConn)
    oCmd:CommandText := "INSERT INTO Members (idFile, idType, Name, Kind, Attributes, Sourcecode , XMLComments, " + ;
        " StartLine, StartColumn, EndLine, EndColumn, Start, Stop, ReturnType) " +;
        " VALUES ($file, $type, $name, $kind, $attributes,$sourcecode, $xmlcomments," + ;
        "           $startline, $startcolumn, $endline, $endcolumn, $start, $stop, $returntype) ;" +;
        " SELECT last_insert_rowid()"
    oCmd:Parameters:Clear()
    var pars := List<DbParameter>{} { ;
        oCmd:Parameters:AddWithValue("$file", oFile:Id),;
        oCmd:Parameters:AddWithValue("$type", 0),;
        oCmd:Parameters:AddWithValue("$name", ""),;
        oCmd:Parameters:AddWithValue("$kind", 0),;
        oCmd:Parameters:AddWithValue("$attributes", 0),;
        oCmd:Parameters:AddWithValue("$startline", 0),;
        oCmd:Parameters:AddWithValue("$startcolumn", 0),;
        oCmd:Parameters:AddWithValue("$endline", 0),;
        oCmd:Parameters:AddWithValue("$endcolumn", 0),;
        oCmd:Parameters:AddWithValue("$start", 0),;
        oCmd:Parameters:AddWithValue("$stop", 0),;
        oCmd:Parameters:AddWithValue("$sourcecode", ""),;
        oCmd:Parameters:AddWithValue("$xmlcomments", ""),;
        oCmd:Parameters:AddWithValue("$returntype", "")}
    FOREACH VAR xmember IN typedef:XMembers
        TRY
            pars[0]:Value := oFile:Id
            pars[1]:Value := typedef:Id
            pars[2]:Value := xmember:Name
            pars[3]:Value := (INT) xmember:Kind
            pars[4]:Value := (INT) xmember:Attributes
            pars[5]:Value := xmember:StartLine
            pars[6]:Value := xmember:StartColumn
            pars[7]:Value := xmember:EndLine
            pars[8]:Value := xmember:EndColumn
            pars[9]:Value := xmember:Start
            pars[10]:Value := xmember:Stop
            pars[11]:Value := xmember:SourceCode default ""
            pars[12]:Value := xmember:XmlComments default ""
            pars[13]:Value := xmember:ReturnType default ""
            VAR Id := (INT64) oCmd:ExecuteScalar()
            xmember:Id := Id
            if xmember:Signature:IsExtension .and. xmember:Parameters:Count > 0
                oCmdExtens:Parameters:Clear()
                local parameter := (XSourceParameterSymbol) xmember:Parameters[0] as XSourceParameterSymbol
                oCmdExtens:Parameters:AddWithValue("$idmember", xmember:Id)
                oCmdExtens:Parameters:AddWithValue("$fullname", parameter:FullName)
                oCmdExtens:ExecuteNonQuery()
            endif
        CATCH e AS Exception

            Log("File   : "+oFile:FullPath+" "+oFile:Id:ToString())
            Log("Typedef: "+typedef:Name+" "+typedef:Id:ToString())
            Log("Member : "+xmember:Name)
            Log("Kind   : "+xmember:Kind:ToString())
            Log("Line :   "+xmember:Range:StartLine:ToString())
            Log("Column : "+xmember:Range:StartColumn:ToString())
            XSettings.Exception(e)
        END TRY
    NEXT
    RETURN
STATIC PRIVATE METHOD AddTypes(typedefs as IEnumerable<XSourceTypeSymbol>,oFile AS XFile, idProject as INT64) AS VOID
    /*
    "Create Table Types ("
    " Id integer NOT NULL PRIMARY KEY, idFile integer NOT NULL, Name text NOT NULL COLLATE NOCASE, Namespace text NOT NULL COLLATE NOCASE, "
    " Kind integer NOT NULL, BaseTypeName text COLLATE NOCASE, Attributes integer NOT NULL, "
    " Sourcecode text , XmlComments text"
    " StartLine integer , StartColumn integer, EndLine integer , EndColumn integer,   "
    " Start integer , Stop integer,  ClassType integer NOT NULL, "
    " FOREIGN KEY (idFile) REFERENCES Files (Id) ON DELETE CASCADE ON UPDATE CASCADE"
    ")"
    */
    USING VAR oCmd := CreateCommand("Select 1", oConn)
    oCmd:CommandText := "INSERT INTO Types (Name, IdFile, IdProject, Namespace, Kind,  BaseTypeName, Attributes,  Sourcecode, XmlComments, " + ;
        "                 StartLine,  StartColumn,  EndLine,  EndColumn,  Start,  Stop, ClassType) " +;
        " VALUES ($name, $file, $project, $namespace, $kind, $baseTypeName,  $attributes, $sourcecode, $xmlcomments, " +;
        "           $startline, $startcolumn, $endline, $endcolumn, $start, $stop, $classtype) ;" +;
        " SELECT last_insert_rowid()"
    VAR pars := List<DbParameter>{} { ;
        oCmd:Parameters:AddWithValue("$name", ""),;
        oCmd:Parameters:AddWithValue("$file", 0),;
        oCmd:Parameters:AddWithValue("$project", 0),;
        oCmd:Parameters:AddWithValue("$namespace", ""),;
        oCmd:Parameters:AddWithValue("$kind", 0),;
        oCmd:Parameters:AddWithValue("$baseTypeName", ""),;
        oCmd:Parameters:AddWithValue("$attributes", 0),;
        oCmd:Parameters:AddWithValue("$sourcecode", ""),;
        oCmd:Parameters:AddWithValue("$xmlcomments", ""),;
        oCmd:Parameters:AddWithValue("$startline", 0),;
        oCmd:Parameters:AddWithValue("$startcolumn", 0),;
        oCmd:Parameters:AddWithValue("$endline", 0),;
        oCmd:Parameters:AddWithValue("$endcolumn", 0),;
        oCmd:Parameters:AddWithValue("$start", 0),;
        oCmd:Parameters:AddWithValue("$stop", 0),;
        oCmd:Parameters:AddWithValue("$classtype", 0)}
    FOREACH VAR typedef IN typedefs
        TRY
            pars[0]:Value := typedef:Name
            pars[1]:Value := oFile:Id
            pars[2]:Value := idProject
            pars[3]:Value := typedef:Namespace default ""
            pars[4]:Value := (INT) typedef:Kind
            pars[5]:Value := typedef:BaseTypeName default ""
            pars[6]:Value := (INT) typedef:Attributes
            pars[7]:Value := typedef:SourceCode default ""
            pars[8]:Value := typedef:XmlComments default ""
            pars[9]:Value := typedef:StartLine
            pars[10]:Value := typedef:StartColumn
            pars[11]:Value := typedef:EndLine
            pars[12]:Value := typedef:EndColumn
            pars[13]:Value := typedef:Start
            pars[14]:Value := typedef:Stop
            pars[15]:Value := (INT) typedef:ClassType
            VAR Id := (INT64) oCmd:ExecuteScalar()
            typedef:Id := Id
            AddMembers(typedef, oFile)
        CATCH e AS Exception
            Log("File   : "+oFile:FullPath+" "+oFile:Id:ToString())
            Log("Typedef: "+typedef:Name)
            Log("Kind   : "+typedef:Kind:ToString())
            XSettings.Exception(e)
        END TRY
    NEXT

STATIC PRIVATE METHOD WriteCommentTasks(oFile as XFile) AS VOID
    if oFile:CommentTasks != NULL
        USING VAR oCmd := CreateCommand("Select 1", oConn)
        oCmd:CommandText := "INSERT INTO CommentTasks (idFile, Line, Column, Priority,Comment) " +;
            " VALUES ($file, $line, $column, $priority, $comment) ;" +;
            " SELECT last_insert_rowid()"
        oCmd:Parameters:Clear()
        var pars := List<DbParameter>{} { ;
            oCmd:Parameters:AddWithValue("$file", oFile:Id),;
            oCmd:Parameters:AddWithValue("$line", 0),;
            oCmd:Parameters:AddWithValue("$column", 0),;
            oCmd:Parameters:AddWithValue("$priority", 0),;
            oCmd:Parameters:AddWithValue("$comment", "")}
        FOREACH task AS XCommentTask IN oFile:CommentTasks
            pars[0]:Value := oFile:Id
            pars[1]:Value := task:Line
            pars[2]:Value := task:Column
            pars[3]:Value := task:Priority
            pars[4]:Value := task:Comment default ""
            oCmd:ExecuteScalar()
        NEXT
    endif
    RETURN

STATIC PRIVATE METHOD WriteLocalFunctions(localfuncs as IEnumerable<XSourceEntity>, oFile as XFile) AS VOID
    // Save local functions and procedure
    if !localfuncs:Any()
        return
    endif
    USING VAR oCmd := CreateCommand("Select 1", oConn)
    var pars := List<DbParameter>{} { ;
        oCmd:Parameters:AddWithValue("$file", oFile:Id),;
        oCmd:Parameters:AddWithValue("$type", 0),;
        oCmd:Parameters:AddWithValue("$name", ""),;
        oCmd:Parameters:AddWithValue("$kind", 0),;
        oCmd:Parameters:AddWithValue("$attributes", 0),;
        oCmd:Parameters:AddWithValue("$startline", 0),;
        oCmd:Parameters:AddWithValue("$startcolumn", 0),;
        oCmd:Parameters:AddWithValue("$endline", 0),;
        oCmd:Parameters:AddWithValue("$endcolumn", 0),;
        oCmd:Parameters:AddWithValue("$start", 0),;
        oCmd:Parameters:AddWithValue("$stop", 0),;
        oCmd:Parameters:AddWithValue("$sourcecode", ""),;
        oCmd:Parameters:AddWithValue("$xmlcomments", ""),;
        oCmd:Parameters:AddWithValue("$returntype", "")}
    FOREACH xmember as XSourceMemberSymbol in localfuncs
        TRY
            // file is constant

            pars[0]:Value := oFile:Id
            pars[1]:Value := ((XSourceTypeSymbol) xmember:ParentType):Id
            pars[2]:Value := xmember:Name
            pars[3]:Value := (INT) xmember:Kind
            pars[4]:Value := (INT) xmember:Attributes
            pars[5]:Value := xmember:Range:StartLine
            pars[6]:Value := xmember:Range:StartColumn
            pars[7]:Value := xmember:Range:EndLine
            pars[8]:Value := xmember:Range:EndColumn
            pars[9]:Value := xmember:Interval:Start
            pars[10]:Value := xmember:Interval:Stop
            pars[11]:Value := xmember:SourceCode default ""
            pars[12]:Value := xmember:XmlComments default ""
            pars[13]:Value := xmember:ReturnType default ""
            VAR Id := (INT64) oCmd:ExecuteScalar()
            xmember:Id := Id
        CATCH e AS Exception
            Log("File   : "+oFile:FullPath+" "+oFile:Id:ToString())
            Log("Member : "+xmember:Name)
            Log("Kind   : "+xmember:Kind:ToString())
            Log("Line :   "+xmember:Range:StartLine:ToString())
            Log("Column : "+xmember:Range:StartColumn:ToString())
            XSettings.Exception(e)

        END TRY
    NEXT
    RETURN
static private method UpdateIncludeFiles(oFile as XFile) AS VOID
    if oFile:IncludeFiles == null
        return
    endif
    USING VAR oCmd := CreateCommand("Select 1", oConn)
    foreach include as XInclude in oFile:IncludeFiles:ToArray()
        if include:Id == -1
            oCmd:CommandText := "SELECT Id from IncludeFiles where fileName = $fileName"
            oCmd:Parameters:Clear()
            var fn := include:FileName
            if fn:Contains(".\")
                fn := System.IO.Path.GetFullPath(fn)
            endif
            oCmd:Parameters:AddWithValue("$fileName",fn)
            using var rdr := oCmd:ExecuteReader()
            if rdr:Read()
                include:Id := rdr.GetInt64(0)
            else
                rdr:Close()
                oCmd:CommandText := "INSERT INTO IncludeFiles (FileName) " +;
                    " VALUES ($fileName) ;" +;
                    " SELECT last_insert_rowid()"
                oCmd:Parameters:Clear()
                oCmd:Parameters:AddWithValue("$fileName", fn)
                VAR Id := (INT64) oCmd:ExecuteScalar()
                include:Id := Id
            endif
        endif
        // OR IGNORE, the list can name an include twice (two applies of one buffer filled it at the same time); the
        // unique index (IdInclude, IdFile) then rejected the second row and the update of the file was logged as an error
        oCmd:CommandText := "INSERT OR IGNORE INTO IncludeFilesPerFile (IdInclude, IdFile, IdProject) " +;
            " VALUES ($idInclude, $idFile, $idProject) "
        oCmd:Parameters:Clear()
        oCmd:Parameters:AddWithValue("$idInclude", include:Id)
        oCmd:Parameters:AddWithValue("$idFile", oFile:Id)
        oCmd:Parameters:AddWithValue("$idProject", oFile:Project:Id)
        oCmd:ExecuteNonQuery()
    next

    RETURN
STATIC PRIVATE METHOD ResolveExtensionMethodParameters(oFile AS XFile) AS VOID
    IF oFile:TypeList == null
        RETURN
    ENDIF
    Log(i"Look for extension methods in file {oFile.FullPath}")
    VAR extWatch := System.Diagnostics.Stopwatch.StartNew()
    // update parameters for extension methods before we lock the database
    // This may also trigger another lock from another thread!
    VAR xtypes := oFile:TypeList:Values:Where({ t=> t.Kind != Kind.Namespace })
    FOREACH VAR typedef IN xtypes
        FOREACH VAR xmember IN typedef:XMembers
            if xmember:Signature:IsExtension .and. xmember:Parameters:Count > 0
                local parameter := (XSourceParameterSymbol) xmember:Parameters[0] as XSourceParameterSymbol
                // a built-in type (INT64, System.Int64, STRING, ...) gets its system name directly. Resolve looks it up with
                // FindSystemType, which first resolves the project's references: the first such extension method of a project paid that
                // on its walker thread (0.9 to 2.4 s on base A), and the project's walk waited for it. The stored key is the same name.
                VAR systemName := parameter:TypeName:GetSystemTypeName(oFile:Project:ParseOptions:XSharpRuntime)
                if parameter:ResolvedType == null .and. TypeExtensions.SystemToXSharp:ContainsKey(systemName)
                    parameter:TypeName := systemName
                elseif parameter:ResolvedType == null
                    VAR resolveWatch := System.Diagnostics.Stopwatch.StartNew()
                    parameter:Resolve()
                    // a slow extension parameter resolve, with its type, for the walk timing
                    IF resolveWatch:ElapsedMilliseconds > 100
                        SourceWalker.WriteWalkTiming(i"walk slow extension resolve type={parameter.TypeName} resolved={parameter.ResolvedType != NULL} ms={resolveWatch.ElapsedMilliseconds} method={xmember.Name} file={oFile.FullPath}")
                    ENDIF
                endif
            endif
        NEXT
    NEXT
    lastExtMs := extWatch:Elapsed:TotalMilliseconds

/// <summary>Writes the types, members, local functions, comment tasks and include files of <paramref name="oFile"/>, and when
/// <paramref name="lStamp"/> is TRUE its LastChanged and Size (<see cref="ReadFileStamp"/>) in the same transaction; TRUE when that
/// transaction was committed with them. Update calls it under dbLock.</summary>
STATIC PRIVATE METHOD UpdateFileContents(oFile AS XFile, lStamp AS LOGIC) AS LOGIC
    CHECKIFOPEN FALSE
    IF oFile:TypeList == null
        Log("Empty typelist")
        RETURN FALSE
    ENDIF
    Log(i"Start Updating File contents for file {oFile.FullPath} : # of Entities {oFile.EntityList.Count}")
    LOCAL lInTransaction := FALSE AS LOGIC
    LOCAL lStampWritten := FALSE AS LOGIC
    BEGIN LOCK dbLock
        VAR lockWatch := System.Diagnostics.Stopwatch.StartNew()
        CHECKIFOPEN FALSE
        TRY
            // One transaction for the whole file. Without it every statement below is its
            // own implicit transaction, and AddTypes/AddMembers issue one INSERT per type
            // and per member: a file with 159 entities costs about 160 of them.
            // BEGIN/COMMIT are sent as plain SQL on purpose. Handing out a DbTransaction
            // would mean assigning it to every command created further down the call chain,
            // and Microsoft.Data.Sqlite throws when a command misses it.
            VAR sectionWatch := System.Diagnostics.Stopwatch.StartNew()
            ExecuteSimpleSql("BEGIN IMMEDIATE")
            lInTransaction := TRUE

            // Check to see if file is in multiple projects.
            // If so then generate a new type for each of the projects
            // to avoid reading duplicate members
            using var cmdProjects := CreateCommand("SELECT idProject FROM FilesPerProject WHERE idFile = "+oFile:Id:ToString(), oConn)
            var listProjects := List<INT64>{}
            BEGIN USING VAR rdr := cmdProjects:ExecuteReader()
                DO WHILE rdr:Read()
                    listProjects:Add(rdr:GetInt64(0))
                ENDDO
            END USING
            AddSectionTicks(1, sectionWatch)
            USING VAR oCmd := CreateCommand("DELETE FROM Members WHERE IdFile = "+oFile:Id:ToString(), oConn)
            oCmd:ExecuteNonQuery()

            oCmd:CommandText  := "DELETE FROM CommentTasks WHERE IdFile = "+oFile:Id:ToString()
            oCmd:ExecuteNonQuery()

            oCmd:CommandText  := "DELETE FROM Types WHERE IdFile = "+oFile:Id:ToString()
            oCmd:ExecuteNonQuery()

            oCmd:CommandText  := "DELETE FROM IncludeFilesPerFile WHERE IdFile = "+oFile:Id:ToString()
            oCmd:ExecuteNonQuery()
            AddSectionTicks(2, sectionWatch)

            VAR types := oFile:TypeList:Values:Where({ t=> t.Kind != Kind.Namespace })
            foreach var idProject in listProjects
                AddTypes(types, oFile, idProject)
            NEXT // IdProject
            AddSectionTicks(3, sectionWatch)

            // a snapshot taken under the list's lock (a parse may replace the entities at the same time)
            WriteLocalFunctions(oFile:EntitiesSnapshot():Where ( {m => m != NULL .AND. m.Kind.IsLocal() } ), oFile)
            if oFile:CommentTasks != NULL
                WriteCommentTasks(oFile)
            endif
            AddSectionTicks(4, sectionWatch)
            if !oFile:IsBuiltInFunctions
                // Update Includefile IDs and write to disk
                UpdateIncludeFiles(oFile)
            endif
            AddSectionTicks(5, sectionWatch)
            // Orphans in the IncludeFiles table are collected once per project walk, see
            // DeleteOrphanIncludeFiles(). Doing it here meant a full anti join per file.

            IF lStamp
                WriteFileStamp(oFile)
            ENDIF
            ExecuteSimpleSql("COMMIT")
            lInTransaction := FALSE
            lStampWritten := lStamp
            AddSectionTicks(6, sectionWatch)
            sectionFiles++

        CATCH e AS Exception
            Log("File   : "+oFile:FullPath+" "+oFile:Id:ToString())
            XSettings.Exception(e)

        FINALLY
            IF lInTransaction
                // The commit never happened. Undo the half written file and, more
                // importantly, leave the connection out of a transaction for the next one.
                TRY
                    ExecuteSimpleSql("ROLLBACK")
                CATCH
                    NOP
                END TRY
            ENDIF
        END TRY
        lastLockHoldMs := lockWatch:Elapsed:TotalMilliseconds
    END LOCK
    Log(i"End Updating File contents for file {oFile.FullPath} : # of Entities {oFile.EntityList.Count}")

    RETURN lStampWritten



#endregion


#region CRUD Assemblies
STATIC METHOD Read(oAssembly AS XAssembly) AS VOID
    CHECKIFOPEN
    IF String.IsNullOrEmpty(oAssembly:FullName) .OR. String.IsNullOrEmpty(oAssembly:FileName)
        Log("Empty assembly name")
        RETURN
    ENDIF
    /*
    stmt  	:=  "Create Table Assemblies ("
    stmt	   +=  " Id integer NOT NULL PRIMARY KEY, Name text NOT NULL COLLATE NOCASE, FileName text NOT NULL COLLATE NOCASE, "
    stmt     +=  " LastChanged DateTime NOT NULL, Size integer "
    stmt	   += ")"
    */
    Log(i"Read Assembly info for assembly {oAssembly.FileName}")
    VAR File    := oAssembly:FileName
    VAR name    := oAssembly:FullName
    VAR lUpdated := FALSE
    BEGIN LOCK dbLock
        CHECKIFOPEN
        TRY
            USING VAR cmd := CreateCommand("", oConn)
            cmd:CommandText := "SELECT Id, Name, AssemblyFileName, LastChanged, Size from Assemblies where  AssemblyFileName = $file"
            cmd:Parameters:AddWithValue("$file",File)
            VAR lOk := FALSE
            BEGIN USING VAR rdr := cmd:ExecuteReader()
                IF rdr:Read()
                    oAssembly:Id            := rdr:GetInt64(0)
                    oAssembly:LastChanged   := rdr:GetDateTime(3)
                    oAssembly:Size          := rdr:GetInt64(4)
                    lOk := TRUE
                ENDIF
            END USING
            IF ! lOk
                cmd:CommandText := "INSERT INTO Assemblies(Name, AssemblyFileName,LastChanged, Size ) values ($name, $file,$last,0); SELECT last_insert_rowid() "
                cmd:Parameters:AddWithValue("$name",name)
                cmd:Parameters:AddWithValue("$last", DateTime.MinValue)
                VAR Id := (INT64) cmd:ExecuteScalar()
                oAssembly:Id := Id
                lUpdated := TRUE
            ENDIF
        CATCH e AS Exception
            Log("Assembly : "+oAssembly:FileName+" "+oAssembly:Id:ToString())
            XSettings.Exception(e)
        END TRY

    END LOCK
    IF lUpdated
        CommitWhenNeeded()
    ENDIF
    RETURN

STATIC METHOD Delete(oAssembly as XAssembly) AS VOID
    CHECKIFOPEN
    IF String.IsNullOrEmpty(oAssembly:FullName) .OR. String.IsNullOrEmpty(oAssembly:FileName)
        Log("Empty assemblyname")
        RETURN
    ENDIF
    BEGIN LOCK dbLock
        CHECKIFOPEN
        TRY
            USING VAR oCmd := CreateCommand("Delete From Assemblies where Id = "+oAssembly:Id:ToString(), oConn)
            oCmd:ExecuteNonQuery()
        CATCH e AS Exception
            Log("Assembly : "+oAssembly:FileName+" "+oAssembly:Id:ToString())
            XSettings.Exception(e)

        END TRY
    END LOCK
    RETURN


STATIC METHOD Update(oAssembly AS XAssembly) AS VOID
    CHECKIFOPEN
    IF String.IsNullOrEmpty(oAssembly:FullName) .OR. String.IsNullOrEmpty(oAssembly:FileName)
        Log("Empty assemblyname")
        RETURN
    ENDIF
    Log(i"Update Assembly info for assembly {oAssembly.FileName}")
    BEGIN LOCK dbLock
        CHECKIFOPEN
        TRY
            USING VAR oCmd := CreateCommand("SELECT 1", oConn)
            LOCAL globalType := NULL as XPETypeSymbol
            LOCAL hasGlobalClass as LOGIC
            hasGlobalClass := !String.IsNullOrEmpty(oAssembly:GlobalClassName)
            oCmd:CommandText := "Delete From ReferencedTypes Where idAssembly = "+oAssembly:Id:ToString()
            oCmd:ExecuteNonQuery()
            oCmd:CommandText := "Delete From ReferencedGlobals Where idAssembly = "+oAssembly:Id:ToString()
            oCmd:ExecuteNonQuery()
            // Updated TypeReferences
            //	   "Create Table ReferencedTypes ("
            //	   " Id integer NOT NULL PRIMARY KEY, idAssembly integer NOT NULL, Name text NOT NULL COLLATE NOCASE, Namespace text NOT NULL COLLATE NOCASE, "
            //	   " FullName text NOT NULL COLLATE NOCASE, Kind integer NOT NULL, BaseTypeName text COLLATE NOCASE, Attributes integer NOT NULL, "
            //	   " FOREIGN KEY (idAssembly) REFERENCES Assemblies (Id) ON DELETE CASCADE ON UPDATE CASCADE"
            //	  ")"
            oCmd:CommandText := "INSERT INTO ReferencedTypes (idAssembly, Name, Namespace, Kind, BaseTypeName, Attributes,FullName) " + ;
                " values ($id, $name, $namespace, $kind, $basetypename, $attributes,$fullname) "
            oCmd:Parameters:Clear()
            VAR pars := List<DbParameter>{} { ;
                oCmd:Parameters:AddWithValue("$id", 0),;
                oCmd:Parameters:AddWithValue("$name", ""),;
                oCmd:Parameters:AddWithValue("$namespace", ""),;
                oCmd:Parameters:AddWithValue("$fullname", ""),;
                oCmd:Parameters:AddWithValue("$kind", 0),;
                oCmd:Parameters:AddWithValue("$basetypename", ""),;
                oCmd:Parameters:AddWithValue("$attributes",0)}
            FOREACH VAR typeref IN oAssembly:Types:Values
                pars[0]:Value := oAssembly:Id
                pars[1]:Value := typeref:TickedName DEFAULT ""// when generic then the name followed with `<n>
                pars[2]:Value := typeref:Namespace DEFAULT ""
                pars[3]:Value := typeref:FullTickedName DEFAULT ""
                pars[4]:Value := (INT) typeref:Kind
                pars[5]:Value := typeref:BaseTypeName default ""
                pars[6]:Value := (INT) typeref:Attributes
                oCmd:ExecuteNonQuery()
                IF hasGlobalClass .and. typeref:FullName == oAssembly:GlobalClassName
                    globalType := typeref
                ENDIF
            NEXT
            IF oAssembly:GlobalMembers:Count > 0
                // "CREATE TABLE ReferencedGlobals ("
                // " Id integer NOT NULL PRIMARY KEY, idAssembly integer NOT NULL, Name text NOT NULL COLLATE NOCASE, "
                // " FullName text NOT NULL, Kind integer NOT NULL, Attributes integer NOT NULL, Sourcecode text, ReturnType text, "
                oCmd:CommandText := "INSERT INTO ReferencedGlobals(IdAssembly, Name, FullName, Kind, Attributes, Sourcecode, ReturnType) " + ;
                    " Values ($id, $name, $fullname, $kind, $attributes, $source, $return) "

                oCmd:Parameters:Clear()
                pars := List<DbParameter>{} { ;
                    oCmd:Parameters:AddWithValue("$id", 0),;
                    oCmd:Parameters:AddWithValue("$name", ""),;
                    oCmd:Parameters:AddWithValue("$fullname", ""),;
                    oCmd:Parameters:AddWithValue("$kind", 0),;
                    oCmd:Parameters:AddWithValue("$attributes", 0),;
                    oCmd:Parameters:AddWithValue("$source", ""),;
                    oCmd:Parameters:AddWithValue("$return", "")}
                FOREACH VAR item IN oAssembly:GlobalMembers
                    var xmember := item:Value
                    pars[0]:Value := oAssembly:Id
                    pars[1]:Value := xmember:Name
                    pars[2]:Value := xmember:FullName DEFAULT ""
                    pars[3]:Value := (int) xmember:Kind
                    pars[4]:Value := (INT) xmember:Attributes
                    pars[5]:Value := xmember:GetProtoType() DEFAULT ""
                    pars[6]:Value := xmember:TypeName DEFAULT ""
                    oCmd:ExecuteNonQuery()
                NEXT
            ENDIF

            oCmd:CommandText := "Update Assemblies set LastChanged = $last, Size = $size where id = "+oAssembly:Id:ToString()
            VAR fi            := FileInfo{oAssembly:FileName}
            oAssembly:LastChanged := fi:LastWriteTime
            oAssembly:Size        := fi:Length
            oCmd:Parameters:Clear()
            oCmd:Parameters:AddWithValue("$last", oAssembly:LastChanged)
            oCmd:Parameters:AddWithValue("$size", oAssembly:Size)
            oCmd:ExecuteNonQuery()
        CATCH e AS Exception
            Log("Assembly : "+oAssembly:FileName+" "+oAssembly:Id:ToString())
            XSettings.Exception(e)

        END TRY

    END LOCK
    RETURN
#endregion

PRIVATE STATIC METHOD _FindFunctionWorker(sName AS STRING, sProjectIds AS STRING, lUseLike as LOGIC) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    VAR sLike := sName
    CHECKIFOPEN result
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand("SELECT 1", oConn)
            var crit := "name = $name"
            if lUseLike
                sLike += "%"
                crit := "name like $name"
            ENDIF
            oCmd:CommandText := "SELECT DISTINCT * FROM ProjectMembers WHERE " + crit +  ;
                " and typeName = $typename AND Kind in ($kind1, $kind2, $kind3, $kind4,$kind5,$kind6) AND IdProject in ("+sProjectIds+") "+ ;
                " Order by FileName"
            oCmd:Parameters:AddWithValue("$name", sLike)
            oCmd:Parameters:AddWithValue("$typename", XLiterals.GlobalName)
            oCmd:Parameters:AddWithValue("$kind1", (INT) Kind.Function)
            oCmd:Parameters:AddWithValue("$kind2", (INT) Kind.Procedure)
            oCmd:Parameters:AddWithValue("$kind3", (INT) Kind.Method)
            oCmd:Parameters:AddWithValue("$kind4", (INT) Kind.VODLL)
            oCmd:Parameters:AddWithValue("$kind5", (INT) Kind.LocalFunc)
            oCmd:Parameters:AddWithValue("$kind6", (INT) Kind.LocalProc)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                var mem := CreateMemberInfo(rdr)
                if lUseLike
                    if mem:MemberName:StartsWith(sName, StringComparison.OrdinalIgnoreCase)
                        result:Add(mem)
                    endif
                else
                    result:Add(mem)
                endif
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)

        END TRY
    END LOCK
    RETURN result



STATIC METHOD FindFunction(sName AS STRING, sProjectIds AS STRING) AS IList<XDbResult>
    // search class members in the Types list
    var result := _FindFunctionWorker(sName, sProjectIds, FALSE)
    Log(i"FindFunction '{sName}' returns {result.Count} matches")
    RETURN result

STATIC METHOD FindFunctionLike(sName AS STRING, sProjectIds AS STRING) AS IList<XDbResult>
    // search class members in the Types list
    var result := _FindFunctionWorker(sName, sProjectIds, TRUE)
    Log(i"FindFunctionLike '{sName}' returns {result.Count} matches")
    RETURN result

STATIC METHOD _FindGlobalOrDefineWorker(sName AS STRING, sProjectIds AS STRING, lUseLike as LOGIC) AS IList<XDbResult>
    // search class members in the Types list
    VAR result := List<XDbResult>{}
    VAR sLike  := sName
    CHECKIFOPEN result
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand("SELECT 1", oConn)
            var crit := "name = $name"
            if lUseLike
                sLike += "%"
                crit := "name like $name"
            ENDIF
            oCmd:CommandText := "SELECT * FROM ProjectMembers WHERE "+crit+"  AND TypeName = $typename " + ;
                " AND Kind in ($kind1, $kind2, $kind3) AND IdProject in ("+sProjectIds+")" +;
                " Order by FileName"
            oCmd:Parameters:AddWithValue("$name", sLike)
            oCmd:Parameters:AddWithValue("$kind1", (INT) Kind.VOGlobal)
            oCmd:Parameters:AddWithValue("$kind2", (INT) Kind.VODefine)
            oCmd:Parameters:AddWithValue("$kind3", (INT) Kind.Define)
            oCmd:Parameters:AddWithValue("$typename", XLiterals.GlobalName)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                var mem := CreateMemberInfo(rdr)
                if lUseLike
                    if mem:MemberName:StartsWith(sName, StringComparison.OrdinalIgnoreCase)
                        result:Add(mem)
                    endif
                else
                    result:Add(mem)
                endif
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    RETURN result


STATIC METHOD GetProjectGlobalUsings(nProjectId as INT64) AS IList<XDbResult>

    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand("SELECT 1", oConn)
            oCmd:CommandText := "SELECT Name, Attributes, ReturnType FROM ProjectGlobalUsings WHERE IdProject = "+nProjectId:ToString()
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                var dbResult := CreateUsing(rdr)
                result:Add(dbResult)
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    RETURN result


STATIC METHOD FindProjectGlobalOrDefine(sName AS STRING, sProjectIds AS STRING) AS IList<XDbResult>
    // search class members in the Types list
    VAR result := _FindGlobalOrDefineWorker(sName, sProjectIds, FALSE)
    Log(i"FindGlobalOrDefine '{sName}' returns {result.Count} matches")
    RETURN result


STATIC METHOD FindProjectGlobalOrDefineLike(sName AS STRING, sProjectIds AS STRING) AS IList<XDbResult>
    // search class members in the Types list
    VAR result := _FindGlobalOrDefineWorker(sName, sProjectIds, TRUE)
    Log(i"FindGlobalOrDefineLike '{sName}' returns {result.Count} matches")
    RETURN result

STATIC METHOD _FindAssemblyWorker(sName AS STRING, sAssemblyIds AS STRING, nKind1 as Kind, nKind2 as Kind,nKind3 as Kind,like as LOGIC) AS IList<XDbResult>
    // search class members in the Types list
    VAR result := List<XDbResult>{}
    VAR sLike  := sName
    CHECKIFOPEN result
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            IF like .and. ! sLike:EndsWith("%")
                sLike += "%"
            ENDIF
            USING VAR oCmd := CreateCommand("SELECT 1", oConn)
            oCmd:CommandText := "SELECT * FROM AssemblyGlobals WHERE name like $name " + ;
                " AND Kind in ($kind1,$kind2,$kind3) AND IdAssembly in ("+sAssemblyIds+")"
            oCmd:Parameters:AddWithValue("$name", sLike)
            oCmd:Parameters:AddWithValue("$kind1", (INT) nKind1)
            oCmd:Parameters:AddWithValue("$kind2", (INT) nKind2)
            oCmd:Parameters:AddWithValue("$kind3", (INT) nKind3)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                // extra filter because they may be seeking for "FO_" and we do not want the _ character to be seen as wildcard
                var mem := CreateAssemblyMemberInfo(rdr)
                if mem:MemberName:StartsWith(sName, StringComparison.OrdinalIgnoreCase)
                    result:Add(mem)
                endif
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    RETURN result


STATIC METHOD FindAssemblyGlobalOrDefine(sName AS STRING, sAssemblyIds AS STRING, lLike as LOGIC) AS IList<XDbResult>
    // search class members in the Types list
    VAR result := _FindAssemblyWorker(sName, sAssemblyIds, Kind.Field, Kind.VODefine, Kind.VOGlobal, lLike)
    Log(i"FindAssemblyGlobalOrDefine '{sName}' returns {result.Count} matches")

    RETURN result

STATIC METHOD FindAssemblyFunction(sName AS STRING, sAssemblyIds AS STRING, lLike as LOGIC) AS IList<XDbResult>
    // search class members in the Types list
    VAR result := _FindAssemblyWorker(sName, sAssemblyIds, Kind.Function, Kind.Procedure, Kind.Procedure, lLike)
    Log(i"FindAssemblyFunction '{sName}' returns {result.Count} matches")
    RETURN result

STATIC METHOD GetProjectTypes(sName AS STRING, sProjectIds AS STRING) AS IList<XDbResult>
    VAR stmt := "Select * from ProjectTypes where name = $name AND IdProject in ("+sProjectIds+")"
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            oCmd:Parameters:AddWithValue("$name", sName)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                result:Add(CreateTypeInfo(rdr))
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetProjectTypes '{sName}' returns {result.Count} matches")
    RETURN result

STATIC METHOD GetProjectTypesLike(sName AS STRING, sProjectIds AS STRING) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    var sLike := sName + "%"
    VAR stmt := "Select * from ProjectTypes where name like $name or namespace like $name AND IdProject in ("+sProjectIds+")"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            oCmd:Parameters:AddWithValue("$name", sLike)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                var type := CreateTypeInfo(rdr)
                if type:FullName:StartsWith(sName, StringComparison.OrdinalIgnoreCase) .or. type:TypeName:StartsWith(sName, StringComparison.OrdinalIgnoreCase)
                    result:Add(type)
                endif
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetProjectTypesLike '{sName}' returns {result.Count} matches")
    RETURN result

/// <summary>
/// The classes, structures and interfaces whose declaration line mentions this name, in all projects. Only a
/// prefilter for Go To Implementation: the caller reads the IMPLEMENTS list and resolves each interface.
/// </summary>
STATIC METHOD GetProjectTypesMentioning(sShortName AS STRING) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    VAR stmt := "Select * from ProjectTypes where Sourcecode like '%' || $name || '%' and Kind in (" + ;
        ((INT) Kind.Class):ToString() + ", " + ((INT) Kind.Structure):ToString() + ", " + ((INT) Kind.Interface):ToString() + ")"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            oCmd:Parameters:AddWithValue("$name", sShortName)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read()
                result:Add(CreateTypeInfo(rdr))
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetProjectTypesMentioning '{sShortName}' returns {result.Count} matches")
    RETURN result

/// <summary>
/// All types with a base class, in all projects, in one query: Go To Implementation builds the derived-class tree in
/// memory from these rows instead of querying per level.
/// </summary>
STATIC METHOD GetProjectTypesWithBase() AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    VAR stmt := "Select * from ProjectTypes where BaseTypeName is not null and BaseTypeName <> ''"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read()
                result:Add(CreateTypeInfo(rdr))
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetProjectTypesWithBase returns {result.Count} matches")
    RETURN result

/// <summary>The types (name, namespace, project file) that declare a member with this name, in all projects.</summary>
STATIC METHOD GetProjectTypesWithMember(sName AS STRING) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    VAR stmt := "Select distinct TypeName, Namespace, ProjectFileName from ProjectMembers where Name = $name"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            oCmd:Parameters:AddWithValue("$name", sName)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read()
                VAR res := XDbResult{}
                res:TypeName  := DbToString(rdr["TypeName"])
                res:Namespace := DbToString(rdr["Namespace"])
                res:Project   := DbToString(rdr["ProjectFileName"])
                result:Add(res)
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetProjectTypesWithMember '{sName}' returns {result.Count} matches")
    RETURN result

STATIC METHOD GetProjectTypesInNamespace(sName AS STRING, sProjectIds AS STRING) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    VAR stmt := "Select * from ProjectTypes where namespace = $name AND idProject in ("+sProjectIds+")"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            oCmd:Parameters:AddWithValue("$name", sName)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                var type := CreateTypeInfo(rdr)
                result:Add(type)
            ENDDO

        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetProjectTypesInNamespace '{sName}' returns {result.Count} matches")
    RETURN result

STATIC METHOD GetAssemblyTypes(sName AS STRING, sAssemblyIds AS STRING) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    VAR stmt := "Select * from AssemblyTypes where name = $name or fullname = $name AND IdAssembly in ("+sAssemblyIds+")"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            oCmd:Parameters:AddWithValue("$name", sName)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                result:Add(CreateRefTypeInfo(rdr))
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetAssemblyTypes '{sName}' returns {result.Count} matches")
    RETURN result
STATIC METHOD GetAssemblyTypesLike(sName AS STRING, sAssemblyIds AS STRING) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    var sLike := sName + "%"
    VAR stmt := "Select * from AssemblyTypes where name like $name or fullname like $name AND IdAssembly in ("+sAssemblyIds+")"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            oCmd:Parameters:AddWithValue("$name", sLike)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                var type := CreateRefTypeInfo(rdr)
                if type:FullName:StartsWith(sName, StringComparison.OrdinalIgnoreCase) .or. type:TypeName:StartsWith(sName, StringComparison.OrdinalIgnoreCase)
                    result:Add(type)
                endif
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetAssemblyTypesLike '{sName}' returns {result.Count} matches")
    RETURN result
STATIC METHOD GetAssemblyTypesInNamespace(sName AS STRING, sAssemblyIds AS STRING) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    VAR stmt := "Select * from AssemblyTypes where namespace = $name AND idAssembly in ("+sAssemblyIds+")"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            oCmd:Parameters:AddWithValue("$name", sName)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                var type := CreateRefTypeInfo(rdr)
                if type:TypeName:StartsWith(sName, StringComparison.OrdinalIgnoreCase)
                    result:Add(type)
                elseif type:FullName:StartsWith(sName, StringComparison.OrdinalIgnoreCase)
                    result:Add(type)
                endif
            ENDDO

        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetAssemblyTypesInNamespace '{sName}' returns {result.Count} matches")
    RETURN result

STATIC METHOD GetCommentTasks(sProjectIds AS STRING) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    VAR stmt := "Select Line, Column, Priority, Comment, FileName from " + ;
        " ProjectCommentTasks where IdProject in ("+sProjectIds+") Order BY IdProject, IdFile "
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read()
                result:Add(CreateCommentTask(rdr))
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetCommentTasks returns {result.Count} matches")
    RETURN result

STATIC METHOD GetFilesOfType(type as XFileType, sProjectIds as STRING) AS IList<STRING>
    VAR result := List<String>{}
    CHECKIFOPEN result
    VAR stmt := "Select distinct FileName from ProjectFiles where FileType = $type AND IdProject in ("+sProjectIds+")"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            oCmd:Parameters:AddWithValue("$type",(INT) type)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                result:Add(DbToString(rdr[0]))
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    RETURN result

STATIC METHOD GetProjectNamespaces(sProjectIds AS STRING) AS IList<STRING>
    VAR result := List<STRING>{}
    CHECKIFOPEN result
    VAR stmt := "Select distinct Namespace from ProjectTypes where IdProject in ("+sProjectIds+")"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            // No limit on the # of Namespaces
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                VAR ns := DbToString(rdr[0])
                IF ! String.IsNullOrEmpty(ns)
                    result:Add(ns)
                ENDIF
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetProjectNamespaces returns {result.Count} matches")
    RETURN result

STATIC METHOD GetAssemblyNamespaces(sAssemblyIds AS STRING) AS IList<STRING>
    VAR result := List<STRING>{}
    CHECKIFOPEN result
    VAR stmt := "Select distinct Namespace from AssemblyNamespaces where IdAssembly in ("+sAssemblyIds+")"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            // No limit on the # of Namespaces
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                VAR ns := DbToString(rdr[0])
                IF ! String.IsNullOrEmpty(ns)
                    result:Add(ns)
                ENDIF
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetAssemblyNamespaces returns {result.Count} matches")
    RETURN result


STATIC METHOD GetAssembliesContainingNamespace(sNamespace as string, sAssemblyIds as string) AS IList<String>
    var result := List<string>{}
    CHECKIFOPEN result
    VAR stmt := "Select distinct AssemblyFileName from AssemblyNamespaces where Namespace='"+sNamespace+;
        "' and idAssembly in ("+sAssemblyIds+")"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            // No limit on the # of Namespaces
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                result:Add(rdr:GetString(0))
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetAssemblyNamespaceFiles returns {result.Count} matches")
    RETURN result


STATIC METHOD GetNamespacesInFile(sFileId AS STRING) AS IList<XDbResult>
    RETURN GetNamespacesInFile( sFileId, FALSE )

STATIC METHOD GetNamespacesInFile(sFileId AS STRING, keepEmptyName AS LOGIC ) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    VAR stmt := "Select distinct Namespace from ProjectTypes where Namespace != '' and IdFile = "+sFileId
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            // No limit on the # of Namespaces
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                VAR res := XDbResult{}
                IF rdr[0] != DBNull.Value
                    res:Kind         := Kind.Namespace
                    res:Namespace    := DbToString(rdr[0])
                    res:TypeName     := res:Namespace
                    IF !String.IsNullOrEmpty(res:Namespace) .OR. keepEmptyName
                        result:Add(res)
                    ENDIF
                ENDIF
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetNamespacesInFile returns {result.Count} matches")
    RETURN result

STATIC METHOD GetTypesInFile(XFile AS XFile) AS IList<XDbResult>
    VAR stmt := "Select * from ProjectTypes where IdFile = "+XFile:Id:ToString()+" and IdProject = "+XFile:Project:Id:ToString()
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                result:Add(CreateTypeInfo(rdr))
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetTypesInFile returns {result.Count} matches")
    RETURN result


STATIC METHOD GetExtensionMethods (sProjectIds AS STRING, TypeName as STRING) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    VAR stmt := "Select * from ProjectExtensionMethods where idProject IN ("+sProjectIds+") AND fullName = '"+TypeName+"'"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                result:Add(CreateMemberInfo(rdr))
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY

    END LOCK
    Log(i"GetExtensionMethods '{TypeName}' returns {result.Count} matches")
    RETURN result

STATIC METHOD GetMembers(idType AS INT64, idProject as INT64) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    VAR stmt := "Select * from ProjectMembers where IdType ="+idType:ToString()+" and IdProject = "+idProject:ToString()
    stmt     += " order by idFile, idType"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                result:Add(CreateMemberInfo(rdr))
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY

    END LOCK
    Log(i"GetMembers '{idType}' returns {result.Count} matches")
    RETURN result


STATIC METHOD HasRCFiles(projectFile as string) AS LOGIC
    CHECKIFOPEN FALSE
    BEGIN LOCK dbLock
        CHECKIFOPEN FALSE
        TRY
            var fileType := (Int) XFileType.NativeResource
            var stmt := "select count(*) from ProjectFiles where fileType = "+fileType:ToString()+" and ProjectFileName like '%" +projectFile+"'"
            USING VAR oCmd := CreateCommand(stmt, oConn)
            var count := (Int64) oCmd:ExecuteScalar()
            RETURN count > 0
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    RETURN FALSE

STATIC METHOD GetStartupClasses(projectFile as string) AS List<String>
    var result := List<String>{}
    CHECKIFOPEN result
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            var stmt := "select distinct TypeName, Name, Attributes, Kind from ProjectMembers where Name like 'Start%' and ProjectFileName like '%" +projectFile+"'"
            USING VAR oCmd := CreateCommand(stmt, oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read()  .and. result:Count < XEditorSettings.MaxCompletionEntries
                var atts := (Modifiers) (INT64) rdr["Attributes"]
                var Kind := (Kind) (INT64) rdr["Kind"]
                var m := rdr["Name"]:ToString()
                if m:Trim():ToLower() == "start" .and. atts:HasFlag(Modifiers.Static) .and. Kind:HasFlag(Kind.Method)
                    result:Add(rdr["TypeName"]:ToString())
                endif
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY

    END LOCK
    return result

STATIC METHOD GetMembers(idTypes AS STRING) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    VAR stmt := "Select distinct * from ProjectMembers where IdType IN ("+idTypes+") "
    stmt     += " order by idFile, idType"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                result:Add(CreateMemberInfo(rdr))
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY

    END LOCK
    Log(i"GetMembers '{idTypes}' returns {result.Count} matches")
    RETURN result


STATIC METHOD GetProjectMembersLike(sName AS STRING, sProjectIds AS STRING) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    var sLike := sName + "%"
    VAR stmt := "Select * from ProjectMembers where name like $name AND typeName != $globalname AND IdProject in ("+sProjectIds+")"
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand(stmt, oConn)
            oCmd:Parameters:AddWithValue("$name", sLike)
            oCmd:Parameters:AddWithValue("$globalname", XLiterals.GlobalName)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                var mem := CreateMemberInfo(rdr)
                if mem:MemberName:StartsWith(sName, StringComparison.OrdinalIgnoreCase)
                    result:Add(mem)
                endif
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetProjectMembersLike '{sName}' returns {result.Count} matches")
    RETURN result

/// <summary>Every type of every project, for Navigate To: only name, kind, place and project (the load holds dbLock).
/// A file in several projects gives a row per project.</summary>
STATIC METHOD GetAllProjectTypes() AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand("Select Name, Namespace, Kind, Attributes, FileName, ProjectFileName, StartLine, StartColumn from ProjectTypes", oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read()
                VAR res := XDbResult{}
                res:TypeName     := DbToString(rdr[0])
                res:Namespace    := DbToString(rdr[1])
                res:Kind         := (Kind) (INT64) rdr[2]
                res:Attributes   := (Modifiers) (INT64) rdr[3]
                res:FileName     := DbToString(rdr[4])
                res:Project      := DbToString(rdr[5])
                res:StartLine    := DbToInt(rdr[6])
                res:StartColumn  := DbToInt(rdr[7])
                result:Add(res)
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetAllProjectTypes returns {result.Count} rows")
    RETURN result

/// <summary>Every member of every project (also of the global type), for Navigate To: only name, kind, type, place
/// and project (the load holds dbLock).</summary>
STATIC METHOD GetAllProjectMembers() AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand("Select Name, TypeName, Kind, Attributes, FileName, ProjectFileName, StartLine, StartColumn from ProjectMembers", oConn)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read()
                VAR res := XDbResult{}
                res:MemberName   := DbToString(rdr[0])
                res:TypeName     := DbToString(rdr[1])
                res:Kind         := (Kind) (INT64) rdr[2]
                res:Attributes   := (Modifiers) (INT64) rdr[3]
                res:FileName     := DbToString(rdr[4])
                res:Project      := DbToString(rdr[5])
                res:StartLine    := DbToInt(rdr[6])
                res:StartColumn  := DbToInt(rdr[7])
                result:Add(res)
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetAllProjectMembers returns {result.Count} rows")
    RETURN result

STATIC METHOD GetFunctions( nFileId AS Int64, nProjectId as Int64) AS IList<XDbResult>
    VAR result := List<XDbResult>{}
    CHECKIFOPEN result
    BEGIN LOCK dbLock
        CHECKIFOPEN result
        TRY
            USING VAR oCmd := CreateCommand("SELECT 1", oConn)
            oCmd:CommandText := "SELECT * FROM ProjectMembers WHERE IdFile = $idfile AND IdProject = $idproject and TypeName = $typename " + ;
                " AND Kind in ($kind1, $kind2, $kind3, $kind4, $kind5)"
            oCmd:Parameters:AddWithValue("$idfile", nFileId)
            oCmd:Parameters:AddWithValue("$idproject", nProjectId)
            oCmd:Parameters:AddWithValue("$kind1", (INT) Kind.Function)
            oCmd:Parameters:AddWithValue("$kind2", (INT) Kind.Procedure)
            oCmd:Parameters:AddWithValue("$kind3", (INT) Kind.VODLL)
            oCmd:Parameters:AddWithValue("$kind4", (INT) Kind.VOGlobal)
            oCmd:Parameters:AddWithValue("$kind5", (INT) Kind.VODefine)
            oCmd:Parameters:AddWithValue("$typename", XLiterals.GlobalName)
            USING VAR rdr := oCmd:ExecuteReader()
            DO WHILE rdr:Read() .and. result:Count < XEditorSettings.MaxCompletionEntries
                result:Add(CreateMemberInfo(rdr))
            ENDDO
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
    END LOCK
    Log(i"GetFunctions returns {result.Count} matches")
    RETURN result



STATIC METHOD CreateTypeInfo(rdr AS DbDataReader) AS XDbResult
    VAR res := XDbResult{}
    res:TypeName     := DbToString(rdr["Name"])
    res:Namespace    := DbToString(rdr["NameSpace"])
    res:BaseTypeName := DbToString(rdr["BaseTypeName"])
    res:Kind         := (Kind) (INT64) rdr["Kind"]
    res:ClassType    := DbToInt( rdr["ClassType"])
    res:Attributes   := (Modifiers) (INT64) rdr["Attributes"]
    res:FileName     := DbToString(rdr["FileName"])
    res:Project      := DbToString(rdr["ProjectFileName"])
    res:StartLine    := DbToInt(rdr["StartLine"])
    res:StartColumn  := DbToInt(rdr["StartColumn"])
    res:EndLine      := DbToInt(rdr["EndLine"])
    res:EndColumn    := DbToInt(rdr["EndColumn"])
    res:Start        := DbToInt(rdr["Start"])
    res:Stop         := DbToInt(rdr["Stop"])
    res:SourceCode   := DbToString(rdr["SourceCode"])
    res:XmlComments  := DbToString(rdr["XmlComments"])
    res:IdType       := (INT64) rdr["Id"]
    res:IdFile       := (INT64) rdr["IdFile"]
    res:IdProject    := (INT64) rdr["IdProject"]
    RETURN res

STATIC METHOD CreateRefTypeInfo(rdr AS DbDataReader) AS XDbResult
    VAR res := XDbResult{}
    res:TypeName     := DbToString(rdr["Name"])
    res:Namespace    := DbToString(rdr["NameSpace"])
    res:Kind         := (Kind) (INT64) rdr["Kind"]
    res:Attributes   := (Modifiers) (INT64) rdr["Attributes"]
    res:FullName     := DbToString(rdr["FullName"])
    res:Assembly     := DbToString(rdr["AssemblyFileName"])
    res:IdType       := (INT64) rdr["Id"]
    res:IdAssembly   := (INT64) rdr["IdAssembly"]
    RETURN res

STATIC METHOD CreateCommentTask(rdr AS DbDataReader) AS XDbResult
    VAR res := XDbResult{}
    res:Line         := DbToInt(rdr["Line"])
    res:Column       := DbToInt(rdr["Column"])
    res:Priority     := DbToInt(rdr["Priority"])
    res:Comment      := DbToString(rdr["Comment"])
    res:FileName     := DbToString(rdr["FileName"])
    RETURN res

STATIC METHOD CreateUsing(rdr AS DbDataReader) AS XDbResult
    VAR res := XDbResult{}
    res:Namespace    := DbToString(rdr["Name"])
    res:Attributes   := (Modifiers) (INT64) rdr["Attributes"]
    res:ReturnType   := DbToString(rdr["ReturnType"])
    RETURN res
STATIC METHOD CreateMemberInfo(rdr AS DbDataReader) AS XDbResult
    VAR res := XDbResult{}
    res:TypeName     := DbToString(rdr["TypeName"])
    res:MemberName   := DbToString(rdr["Name"])
    res:ClassType    := DbToInt( rdr["ClassType"])
    res:Kind         := (Kind) (INT64) rdr["Kind"]
    res:Attributes   := (Modifiers) (INT64) rdr["Attributes"]
    res:FileName     := DbToString(rdr["FileName"])
    res:Project      := DbToString(rdr["ProjectFileName"])
    res:Framework    := DbToString(rdr["Framework"])
    res:StartLine    := DbToInt(rdr["StartLine"])
    res:StartColumn  := DbToInt(rdr["StartColumn"])
    res:EndLine      := DbToInt(rdr["EndLine"])
    res:EndColumn    := DbToInt(rdr["EndColumn"])
    res:Start        := DbToInt(rdr["Start"])
    res:Stop         := DbToInt(rdr["Stop"])
    res:SourceCode   := DbToString(rdr["SourceCode"])
    res:XmlComments  := DbToString(rdr["XmlComments"])
    res:IdType       := (INT64) rdr["IdType"]
    res:IdFile       := (INT64) rdr["IdFile"]
    res:IdProject    := (INT64) rdr["IdProject"]
    res:ReturnType   := DbToString(rdr["ReturnType"])
    RETURN res

STATIC METHOD CreateAssemblyMemberInfo(rdr AS DbDataReader) AS XDbResult
    VAR res := XDbResult{}
    res:MemberName   := DbToString(rdr["Name"])
    res:Kind         := (Kind) (INT64) rdr["Kind"]
    res:Attributes   := (Modifiers) (INT64) rdr["Attributes"]
    res:FullName     := DbToString(rdr["FullName"])
    res:Assembly     := DbToString(rdr["AssemblyFileName"])
    res:IdAssembly   := (INT64) rdr["IdAssembly"]
    res:SourceCode   := DbToString(rdr["SourceCode"])
    res:ReturnType   := DbToString(rdr["ReturnType"])
    RETURN res

STATIC METHOD DbToString(oValue AS OBJECT) AS STRING
    IF oValue == DBNull.Value
        RETURN ""
    ENDIF
    IF oValue IS STRING
        RETURN (STRING) oValue
    ENDIF
    RETURN ""
STATIC METHOD DbToInt(oValue AS OBJECT) AS LONG
    IF oValue == DBNull.Value
        RETURN 0
    ENDIF
    IF oValue IS INT64 VAR i64
        RETURN (INT) i64
    ENDIF
    IF oValue IS LONG VAR l
        RETURN l
    ENDIF
    RETURN 0


STATIC PROPERTY IsDbOpen AS LOGIC
    GET
        // Read the field once: CloseDatabase may set it to NULL on another thread
        VAR conn := oConn
        RETURN conn != NULL_OBJECT .AND. conn:State == ConnectionState.Open
    END GET
END PROPERTY
STATIC PROPERTY Connection as DbConnection GET oConn

END CLASS

STATIC CLASS SqlExtensions

STATIC METHOD AddWithValue(SELF oColl as DbParameterCollection, name as string, oValue as object) AS DbParameter
    IF XDatabase.UseMicrosoftSQLite
        RETURN AddMicrosoft(oColl, name, oValue)
    ELSE
        RETURN AddSystem(oColl, name, oValue)
    ENDIF

STATIC METHOD AddSystem(oColl as DbParameterCollection, name as string, oValue as object) AS DbParameter
    var coll := (System.Data.SQLite.SQLiteParameterCollection) oColl
    return coll:AddWithValue(name, oValue)

STATIC METHOD AddMicrosoft(oColl as DbParameterCollection, name as string, oValue as object) AS DbParameter
    var coll := (Microsoft.Data.Sqlite.SqliteParameterCollection) oColl
    return coll:AddWithValue(name, oValue)

STATIC METHOD BackupDatabase(SELF oConn as DbConnection, oDest as DbConnection, name as string) AS VOID
    IF XDatabase.UseMicrosoftSQLite
        BackupDatabaseMicrosoft(oConn, oDest, name)
    ELSE
        BackupDatabaseSystem(oConn, oDest, name)
    ENDIF
STATIC METHOD BackupDatabaseSystem(oConn as DbConnection, oDest as DbConnection, name as string) AS VOID
    var conn := (System.Data.SQLite.SQLiteConnection) oConn
    var dest := (System.Data.SQLite.SQLiteConnection) oDest
    conn:BackupDatabase(dest, name, name, -1, NULL, 0)

STATIC METHOD BackupDatabaseMicrosoft(oConn as DbConnection, oDest as DbConnection, name as string) AS VOID
    var conn := (Microsoft.Data.Sqlite.SqliteConnection) oConn
    var dest := (Microsoft.Data.Sqlite.SqliteConnection) oDest
    conn:BackupDatabase(dest, name, name)

STATIC METHOD SetCollation(SELF oConn AS DbConnection) AS VOID
    IF XDatabase.UseMicrosoftSQLite
        SetCollationMicrosoft(oConn)
    ELSE
        SetCollationSystem(oConn)
    ENDIF

    RETURN
STATIC METHOD SetCollationSystem(oConn AS DbConnection) AS VOID
    RETURN
STATIC METHOD SetCollationMicrosoft(SELF oConn AS DbConnection) AS VOID
    // We overrule the NOCASE collation, to allow Unicode comparisons
    // the default collation only "knows" the characters A-Z.
    // see https://github.com/dotnet/docs/blob/main/samples/snippets/standard/data/sqlite/CollationSample/Program.cs
    var conn := (Microsoft.Data.Sqlite.SqliteConnection) oConn
    conn:CreateCollation("NOCASE", { x, y => String.Compare(x, y, ignoreCase:= true) } )
    RETURN

END CLASS

