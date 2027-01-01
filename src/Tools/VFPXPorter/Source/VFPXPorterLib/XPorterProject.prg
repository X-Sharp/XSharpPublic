// ExportProjectTool.prg
// Created by    : fabri
// Creation Date : 11/5/2019 1:31:48 PM
// Created for   :
// WorkStation   : FABPORTABLE


USING System
USING System.Collections.Generic
USING System.Text
USING System.IO
USING System.Xml.Serialization
USING System.Xml
USING System.ComponentModel
USING Serilog
USING Newtonsoft.Json
USING System.Linq
USING XSharp.RDD


BEGIN NAMESPACE VFPXPorterLib


    /// <summary>
    /// The XPorterProject class.
    /// </summary>
    CLASS XPorterProject


        /// <summary>
        /// File path to the .pjx file to process
        /// </summary>
        PRIVATE pjxFilePath AS STRING

        /// <summary>
        /// Output "Root" Folder where the generated files will be stored
        /// </summary>
        PRIVATE outputPath AS STRING

        /// <summary>
        /// Folder where the .sln (and, when PlaceSolutionInSameDirectory is FALSE, the
        /// per-project subfolders) are written. Defaults to outputPath when not set.
        /// </summary>
        PROPERTY SolutionPath AS STRING AUTO

        PROPERTY Project AS VFPProject AUTO

        /// <summary>
        /// Folder where all "injected" files are coming from (like the StartBlock, or any helper Tools)
        /// </summary>
        PROPERTY ToolsFolder AS STRING AUTO

        PROPERTY Settings AS XPorterSettings AUTO

        /// <summary>
        /// The list of all files that are included in the generated Project
        /// </summary>
        PROPERTY GeneratedFiles AS List<GeneratedFile> AUTO

        /// <summary>
        /// The list of all files that comes from external libraries in the generated Project
        /// </summary>
        PROPERTY GeneratedLibFiles AS List<GeneratedFile> AUTO
        PROPERTY ReferenceLibFiles AS List<Reference> AUTO

        // Per-VCX dependency map: absolute VCX path → set of absolute VCX paths it directly depends on.
        // Populated during ExportProject(); consumed by GenerateSolution() when SeparateLibraryProjects=TRUE.
        PRIVATE _vcxDependencies AS Dictionary<STRING, HashSet<STRING>>

        // Per-VCX generated files: absolute VCX path → files produced by exporting that VCX.
        // Populated during ExportProject(); consumed by GenerateSolution() when SeparateLibraryProjects=TRUE.
        PRIVATE _libFilesByVCX AS Dictionary<STRING, List<GeneratedFile>>

        // Per-VCX namespace: absolute VCX path -> namespace of its generated classes (see NamespaceDefine).
        PRIVATE _libNamespaceByVCX AS Dictionary<STRING, STRING>

        // All generated namespaces (forms and libraries), in export order.
        PRIVATE _generatedNamespaces AS List<STRING>

        PROPERTY ReferenceFiles AS List<Reference> AUTO

        PROPERTY SaveAsXIDE AS LOGIC AUTO

        PROTECTED StartBlockFile AS STRING
        PROPERTY StartBlock AS STRING GET File.ReadAllText( StartBlockFile )

        PROPERTY CurrentFileName AS STRING AUTO GET PRIVATE SET

        /// <summary>
        /// Full paths of the compiled .prg files among generated files.
        /// </summary>
        PRIVATE STATIC METHOD CompiledFiles( files AS IEnumerable<GeneratedFile> ) AS List<STRING>
            VAR result := List<STRING>{}
            FOREACH VAR f IN files
                IF f:Action == FileAction.Compile .AND. f:FileName:EndsWith( ".prg", StringComparison.OrdinalIgnoreCase )
                    result:Add( f:FileName )
                ENDIF
            NEXT
            RETURN result

        /// <summary>
        /// Preprocessor symbol that enables the USING of a generated namespace in VFPXPorter.xh:
        /// VFPX_NS_ followed by the namespace, with every character other than a letter, digit or '_' replaced by '_'.
        /// </summary>
        PUBLIC STATIC METHOD NamespaceDefine( nameSpace AS STRING ) AS STRING
            VAR sb := System.Text.StringBuilder{ "VFPX_NS_" }
            FOREACH c AS CHAR IN nameSpace
                sb:Append( IIF( Char.IsLetterOrDigit( c ) .OR. c == '_', c, '_' ) )
            NEXT
            RETURN sb:ToString()

        /// <summary>
        /// Namespaces visible from the project of a library: its own and those of the libraries it depends on,
        /// directly or not (its ProjectReferences, and theirs).
        /// </summary>
        PRIVATE METHOD VisibleLibraryNamespaces( libPath AS STRING ) AS List<STRING>
            VAR result := List<STRING>{}
            VAR seen := HashSet<STRING>{ StringComparer.OrdinalIgnoreCase }
            VAR todo := Stack<STRING>{}
            todo:Push( libPath )
            DO WHILE todo:Count > 0
                VAR current := todo:Pop()
                IF !seen:Add( current )
                    LOOP
                ENDIF
                IF SELF:_libNamespaceByVCX:ContainsKey( current )
                    VAR ns := SELF:_libNamespaceByVCX[current]
                    IF !result:Contains( ns )
                        result:Add( ns )
                    ENDIF
                ENDIF
                IF SELF:_vcxDependencies:ContainsKey( current )
                    FOREACH dep AS STRING IN SELF:_vcxDependencies[current]
                        todo:Push( dep )
                    NEXT
                ENDIF
            ENDDO
            RETURN result

        CONSTRUCTOR( projectFullFilePath AS STRING, destinationRootFolder AS STRING )
            //
            SELF:pjxFilePath := projectFullFilePath
            SELF:outputPath := destinationRootFolder
            //
            SELF:ToolsFolder := XPorterSettings.ToolsFolder
            SELF:StartBlockFile := XPorterSettings.StartFile
            //
            SELF:GeneratedFiles := List<GeneratedFile>{}
            SELF:GeneratedLibFiles := List<GeneratedFile>{}
            SELF:ReferenceFiles := List<Reference>{}
            SELF:ReferenceLibFiles := List<Reference>{}
            SELF:_vcxDependencies := Dictionary<STRING, HashSet<STRING>>{ StringComparer.OrdinalIgnoreCase }
            SELF:_libFilesByVCX   := Dictionary<STRING, List<GeneratedFile>>{ StringComparer.OrdinalIgnoreCase }
            SELF:_libNamespaceByVCX := Dictionary<STRING, STRING>{ StringComparer.OrdinalIgnoreCase }
            SELF:_generatedNamespaces := List<STRING>{}
            SELF:SaveAsXIDE := FALSE
            //

        METHOD ClearResultText() AS VOID
            BufferedSink.Instance:Clear()
        PROPERTY ResultText AS STRING
            GET
                VAR log := BufferedSink.Instance:Log
                BufferedSink.Instance:Clear()
                RETURN log
            END GET
        END PROPERTY

        PROPERTY ErrorText AS STRING
            GET
                VAR log := BufferedSink.Instance:Errors
                RETURN log
            END GET
        END PROPERTY

        /// <summary>
        /// Process the PJX files :
        /// Enumerate the content
        /// Export the content
        /// Serialize/Save the .pjx content
        /// </summary>
        METHOD ProcessPJX() AS LOGIC
            LOCAL success AS LOGIC
            //
            success := TRUE
            VAR items := List<PJXItem>{}
            //
            TRY
                // Open the PJX (DBF) File
                VAR alias := System.IO.Path.GetFileNameWithoutExtension(SELF:pjxFilePath)
                IF !DbUseArea(TRUE, "DBFVFP", SELF:pjxFilePath, alias, FALSE, TRUE )
                    XPorterLogger.Instance:Error("LoadProject: DbUseArea failed to open: " + SELF:pjxFilePath)
                    RETURN FALSE
                ENDIF
                SetDeleted(TRUE)
                // Now load with data
                DbGoTop()
                DO WHILE ! Eof()
                    LOCAL item AS PJXItem
                    //
                    item := PJXItem{}
                    // Items can be Excluded from the Projects. Kept anyway: tables (data), and header
                    // files, which VFP always marks as excluded because they are compiled in.
                    IF "dD":Contains( item:TYPE ) .OR. !item:EXCLUDE .OR. XPorterProject.IsHeaderItem( item )
                        //
                        items:Add( item )
                    ENDIF
                    // Move to next record
                    DbSkip()
                ENDDO
            CATCH ex AS Exception
                success := FALSE
                XPorterLogger.Instance:Error("LoadProject: Failed to process PJX file: " + SELF:pjxFilePath)
                XPorterLogger.Instance:Error("Exception: " + ex:ToString())
            FINALLY
                DbCloseArea()
            END TRY
            IF success
                // Create an internal Project object that will map the ItemsList
                SELF:Project := SELF:CreateVFPProject( items )
                // Export the PJX file in an XML file
                SELF:SerializePJX(items)
                // Build some Result Info
                XPorterLogger.Instance:Information( "Project : " + SELF:Project:Name )
                XPorterLogger.Instance:Information( "HomeDir : " + SELF:Project:HomeDir )
                XPorterLogger.Instance:Information( "Forms : " + SELF:Project:Forms:Count:ToString() )
                FOREACH form AS ProjectItem IN SELF:Project:Forms
                    XPorterLogger.Instance:Verbose( "  - " + form:Name )
                NEXT
                //
                XPorterLogger.Instance:Information( "Libraries/Dependencies : " + SELF:Project:Libraries:Count:ToString() )
                FOREACH lib AS ProjectItem IN SELF:Project:Libraries
                    XPorterLogger.Instance:Verbose( "  - " + lib:Name )
                NEXT
                //
                XPorterLogger.Instance:Information( "Menus : " + SELF:Project:Menus:Count:ToString() )
                FOREACH lib AS ProjectItem IN SELF:Project:Menus
                    XPorterLogger.Instance:Verbose( "  - " + lib:Name )
                NEXT
                //
                XPorterLogger.Instance:Information( "Reports : " + SELF:Project:Reports:Count:ToString() )
                FOREACH report AS ProjectItem IN SELF:Project:Reports
                    XPorterLogger.Instance:Verbose( "  - " + report:Name )
                NEXT
                //
                XPorterLogger.Instance:Information( "Programs : " + SELF:Project:Programs:Count:ToString() )
                FOREACH prg AS ProjectItem IN SELF:Project:Programs
                    XPorterLogger.Instance:Verbose( "  - " + prg:Name )
                NEXT
                //
                XPorterLogger.Instance:Information( "DataBases : " + SELF:Project:Databases:Count:ToString() )
                FOREACH dbc AS ProjectItem IN SELF:Project:Databases
                    XPorterLogger.Instance:Verbose( "  - " + dbc:Name )
                NEXT
                //
                XPorterLogger.Instance:Information( "FreeTables : " + SELF:Project:FreeTables:Count:ToString() )
                FOREACH dbf AS ProjectItem IN SELF:Project:FreeTables
                    XPorterLogger.Instance:Verbose( "  - " + dbf:Name )
                NEXT
                //
                XPorterLogger.Instance:Information( "Headers : " + SELF:Project:Headers:Count:ToString() )
                FOREACH header AS ProjectItem IN SELF:Project:Headers
                    XPorterLogger.Instance:Verbose( "  - " + header:Name )
                NEXT
            ENDIF
            RETURN success

        /// <summary>
        /// TRUE for a PJX text item (type T) that is a header file (.h), used by #include.
        /// </summary>
        PRIVATE STATIC METHOD IsHeaderItem( item AS PJXItem ) AS LOGIC
            RETURN item:TYPE == "T" .AND. !String.IsNullOrEmpty( item:NAME ) .AND. ;
                String.Compare( Path.GetExtension( item:NAME:Trim( <CHAR>{ c' ', c'\0' } ) ), ".h", TRUE ) == 0

        PRIVATE METHOD CreateVFPProject( items AS List<PJXItem> ) AS VFPProject
            LOCAL project AS VFPProject
            project := VFPProject{}
            //
            FOREACH item AS PJXItem IN items
                VAR pjItem := ProjectItem{ project, item:NAME }
                IF item:MAINPROG
                    project:Main := pjItem
                ENDIF
                //
                SWITCH item:TYPE
                    /*
                    "Q"  // Query (.QPR)
                    "B"  // Label (.LBX)
                    "L"  // API Library (.FLL)
                    "Z"  // Application (.APP)
                    "T"  // Text (.TXT, .H., etc.)
                    */
                    CASE "V"
                        // Class Library (.VCX)
                        project:Libraries:Add( pjItem )
                    CASE "K"
                        // Form (.SCX)
                        project:Forms:Add( pjItem )
                    CASE "M"
                        // Menu (.MNX)
                        project:Menus:Add( pjItem )
                    CASE "H"
                        // Project (.PJX)
                        project:Name := item:NAME
                        // Relocate to the PJX File Directory
                        project:HomeDir := Path.GetDirectoryName( SELF:pjxFilePath ) // item:HomeDir
                        //
                    CASE "P"
                        // External PRG (.PRG)
                        project:Programs:Add( pjItem )
                        //
                    CASE "x"
                        // Others
                        project:Others:Add( pjItem )
                        //
                    CASE "i"
                        // Icon -> Others
                        project:Others:Add( pjItem )
                        //
                    CASE "d"
                        // Database (.dbc)
                        project:Databases:Add( pjItem )
                        //
                    CASE "D"
                        // Free table (.DBF)
                        project:FreeTables:Add( pjItem )
                        //
                    CASE "R"
                        // Report (.FRX)
                        project:Reports:Add( pjItem )
                    CASE "T"
                        // Text file: only the #include headers are exported
                        IF XPorterProject.IsHeaderItem( item )
                            project:Headers:Add( pjItem )
                        ENDIF
                END
            NEXT
            RETURN project


        METHOD ExportProject( doBackup AS LOGIC, asyncWorker AS BackgroundWorker ) AS LOGIC
            LOCAL result := TRUE AS LOGIC
            LOCAL exitExport := FALSE AS LOGIC
            VAR Dependencies := SELF:EnumerateDependencies( )
            //
            TRY
                // All strings written to ResultText will be written to the log File
                XPorterLogger.SetLoggerToFile( Path.Combine( SELF:outputPath, "VFPXPorter.log" )  )
                // Before, we need to enumerate all Controls that belongs to Libraries
                // These definitions will be used when converting Control Properties
                VAR newControls := Dictionary<STRING, SCXVCXItem>{StringComparer.InvariantCultureIgnoreCase}
                VAR generatedNamespaces := List<STRING>{}
                FOREACH libName AS STRING IN Dependencies
                    //
                    VAR xPorter := XPorterSCXVCX{}
                    xPorter:Worker := asyncWorker
                    VAR output := SELF:ComputeLibOutputFolder( libName )
                    Directory.CreateDirectory( output )
                    xPorter:Initialize( libName, output, SELF:Settings )
                    SELF:CurrentFileName := xPorter:FileName
                    IF xPorter:Analyze(FALSE)
                        // Add all the new Custom Controls
                        newControls:AddRangeNewOnly<STRING,SCXVCXItem>( xPorter:DefiningControls )
                        // Capture per-VCX dependency set for graph-based project generation
                        _vcxDependencies:Add(libName, xPorter:DependsOn)
                    ENDIF
                NEXT

                // Header files first: the code exported next includes them (#INCLUDE in code,
                // per-class include file of the VCX/SCX records), and finds them through this registry
                VAR headers := HeaderFiles{}{ ExpandElif := SELF:Settings:ExpandElif, DisableFunctionIf := SELF:Settings:DisableFunctionIf, ExpandAbbreviations := SELF:Settings:ExpandAbbreviations }
                FOREACH header AS ProjectItem IN SELF:Project:Headers
                    VAR headerName := header:Name:Trim( <CHAR>{ c' ', c'\0' } )
                    VAR output := SELF:ComputeItemOutputFolder( headerName, "Code" )
                    headers:Export( Path.Combine( SELF:Project:HomeDir, headerName ), ;
                        Path.Combine( output, Path.GetFileName( headerName ) ) )
                NEXT
                FOREACH headerFile AS STRING IN headers:TakeNewFiles()
                    SELF:GeneratedFiles:Add( GeneratedFile{ headerFile, FileAction.DoNotCopy } )
                NEXT

                // First, the Forms
                FOREACH form AS ProjectItem IN SELF:Project:Forms
                    //
                    VAR xPorter := XPorterSCXVCX{ }
                    xPorter:Worker := asyncWorker
                    VAR output := SELF:ComputeItemOutputFolder( form:Name, "Forms" )
                    Directory.CreateDirectory( output )
                    xPorter:Initialize( Path.Combine( SELF:Project:HomeDir, form:Name), output, SELF:Settings )
                    SELF:CurrentFileName := xPorter:FileName
                    XPorterLogger.Instance:Information( "Export Form " + Path.Combine( SELF:Project:HomeDir, form:Name))
                    xPorter:CustomControls := newControls
                    xPorter:Headers := headers
                    result := xPorter:Export( doBackup )
                    XPorterLogger.Instance:Information( xPorter:ResultText )
                    IF (!result .AND. !SELF:Settings:IgnoreErrors) .OR. ( xPorter:Canceled )
                        exitExport := TRUE
                        EXIT
                    ENDIF
                    IF result
                        IF !String.IsNullOrEmpty( xPorter:NamespaceDefinition )
                            generatedNamespaces:Add( xPorter:NamespaceDefinition )
                        ENDIF
                        SELF:GeneratedFiles:AddRange( xPorter:GeneratedFiles )
                        ELSE
                            XPorterLogger.Instance:Error("ExportProject: Failed to export form: " + form:Name)
                            XPorterLogger.Instance:Error("Details: " + xPorter:ResultText)
                        ENDIF
                NEXT
                IF !exitExport
                    // Then the libraries
                    FOREACH libName AS STRING IN Dependencies
                        //
                        VAR xPorter := XPorterSCXVCX{ }
                        xPorter:Worker := asyncWorker
                        VAR output := SELF:ComputeLibOutputFolder( libName )
                        Directory.CreateDirectory( output )
                        xPorter:Initialize( libName, output, SELF:Settings )
                        SELF:CurrentFileName := xPorter:FileName
                        XPorterLogger.Instance:Information( "Export Lib " + libName )
                        xPorter:CustomControls := newControls
                        xPorter:Headers := headers
                        result := xPorter:Export( doBackup )
                        XPorterLogger.Instance:Information( xPorter:ResultText )
                        IF (!result .AND. !SELF:Settings:IgnoreErrors) .OR. ( xPorter:Canceled )
                            exitExport := TRUE
                            EXIT
                        ENDIF
                        IF result
                            IF !String.IsNullOrEmpty( xPorter:NamespaceDefinition )
                                generatedNamespaces:Add( xPorter:NamespaceDefinition )
                                SELF:_libNamespaceByVCX[libName] := xPorter:NamespaceDefinition
                            ENDIF
                            SELF:GeneratedLibFiles:AddRange( xPorter:GeneratedFiles )
                            // Bucket files by VCX for per-library project generation
                            _libFilesByVCX:Add(libName, xPorter:GeneratedFiles)
                        ELSE
                            XPorterLogger.Instance:Error("ExportProject: Failed to export library: " + libName)
                            XPorterLogger.Instance:Error("Details: " + xPorter:ResultText)
                        ENDIF
                    NEXT
                    IF !exitExport
                        // Export Menus
                        FOREACH menu AS ProjectItem IN SELF:Project:Menus
                            //
                            VAR xPorter := VFPXPorterMenu{ }
                            xPorter:Worker := asyncWorker
                            VAR output := SELF:ComputeItemOutputFolder( menu:Name, "Menus" )
                            Directory.CreateDirectory( output )
                            xPorter:Initialize( Path.Combine( SELF:Project:HomeDir, menu:Name), output, SELF:Settings )
                            SELF:CurrentFileName := xPorter:FileName
                            XPorterLogger.Instance:Information( "Export Menu " + Path.Combine( SELF:Project:HomeDir, menu:Name))
                            result := xPorter:Export( doBackup )
                            XPorterLogger.Instance:Information( xPorter:ResultText )
                            IF (!result .AND. !SELF:Settings:IgnoreErrors) .OR. ( xPorter:Canceled )
                                exitExport := TRUE
                                EXIT
                            ENDIF
                            IF result
                                SELF:GeneratedFiles:AddRange( xPorter:GeneratedFiles )
                            ENDIF
                        NEXT
                        IF !exitExport
                            // Export Prgs
                            FOREACH prg AS ProjectItem IN SELF:Project:Programs
                                //
                                VAR output := SELF:ComputeItemOutputFolder( prg:Name, "Code" )
                                Directory.CreateDirectory(output)
                                LOCAL orgFile AS STRING
                                orgFile := Path.Combine( SELF:Project:HomeDir, prg:Name)
                                LOCAL destFile AS STRING
                                destFile := Path.GetFileName( prg:Name )
                                destFile := Path.Combine(output, destFile )
                                IF File.Exists( orgFile )
                                    LOCAL sttmnts AS List<STRING>
                                    // Todo Use a Extension Method, in order to centralize
                                    sttmnts := JsonConvert.DeserializeObject<List<STRING>>( File.ReadAllText(XPorterSettings.StatementsFile) )
                                    LOCAL colorProps AS List<STRING>
                                    colorProps := JsonConvert.DeserializeObject<List<STRING>>( File.ReadAllText(XPorterSettings.ColorPropertiesFile) )
                                    // Suspended along with ChangeAliasTypeCollisions() itself, kept for reference (2026-07-27)
                                    // LOCAL aliasTypeCollisions AS List<STRING>
                                    // aliasTypeCollisions := JsonConvert.DeserializeObject<List<STRING>>( File.ReadAllText(XPorterSettings.AliasTypeCollisionsFile) )
                                    // Now, copy
                                    VAR converter := CodeConverter{ SELF:Settings:KeepOriginal, FALSE, SELF:Settings:ConvertStatement, SELF:Settings:ConvertStatementOnlyIfLast, SELF:Settings:ExpandWithEndWith, SELF:Settings:ExpandElif, SELF:Settings:DisableFunctionIf, SELF:Settings:ExpandAbbreviations, SELF:Settings:HoistLocals, SELF:Settings:PrefixTypeNameFields }
                                    converter:Statements := sttmnts
                                    converter:ColorProperties := colorProps
                                    // converter:AliasTypeCollisions := aliasTypeCollisions
                                    converter:ProcessProcedure( File.ReadAllText(orgFile), Path.GetFileNameWithoutExtension( orgFile ) )
                                    File.WriteAllText( destFile, converter:ToString() )
                                    //File.Copy(orgFile, destFile, TRUE )
                                    // and add to Project
                                    SELF:GeneratedFiles:Add( GeneratedFile{destFile })
                                ELSE
                                    XPorterLogger.Instance:Information( "Unknown file " + orgFile )
                                ENDIF
                            NEXT
                            // Export Databases
                            FOREACH dbc AS ProjectItem IN SELF:Project:Databases
                                //
                                VAR output := SELF:ComputeItemOutputFolder( dbc:Name, "Databases" )
                                Directory.CreateDirectory(output)
                                LOCAL orgFile AS STRING
                                orgFile := Path.Combine( SELF:Project:HomeDir, dbc:Name)
                                LOCAL destFile AS STRING
                                destFile := Path.GetFileName( dbc:Name )
                                destFile := Path.Combine(output, destFile )
                                IF File.Exists( orgFile )
                                    File.Copy(orgFile, destFile, TRUE )
                                    SELF:GeneratedFiles:Add( GeneratedFile{destFile, FileAction.CopyAlways })
                                    // Copy .dct (memo) and .dcx (index) companions
                                    SELF:CopyCompanion(orgFile, output, ".dct")
                                    SELF:CopyCompanion(orgFile, output, ".dcx")
                                    // Copy tables owned by this DBC
                                    SELF:CopyDbcOwnedTables(orgFile, output)
                                ELSE
                                    XPorterLogger.Instance:Information( "Unknown file " + orgFile )
                                ENDIF
                            NEXT
                            // Free Tables
                            FOREACH dbf AS ProjectItem IN SELF:Project:FreeTables
                                //
                                VAR output := SELF:ComputeItemOutputFolder( dbf:Name, "FreeTables" )
                                Directory.CreateDirectory(output)
                                LOCAL orgFile AS STRING
                                orgFile := Path.Combine( SELF:Project:HomeDir, dbf:Name)
                                LOCAL destFile AS STRING
                                destFile := Path.GetFileName( dbf:Name )
                                destFile := Path.Combine(output, destFile )
                                IF File.Exists( orgFile )
                                    File.Copy(orgFile, destFile, TRUE )
                                    SELF:GeneratedFiles:Add( GeneratedFile{destFile, FileAction.CopyAlways })
                                    // Copy .fpt (memo) and .cdx (index) companions
                                    SELF:CopyCompanion(orgFile, output, ".fpt")
                                    SELF:CopyCompanion(orgFile, output, ".cdx")
                                ELSE
                                    XPorterLogger.Instance:Information( "Unknown file " + orgFile )
                                ENDIF
                            NEXT
                            // Others
                            FOREACH other AS ProjectItem IN SELF:Project:Others
                                //
                                VAR output := SELF:ComputeItemOutputFolder( other:Name, "Others" )
                                Directory.CreateDirectory(output)
                                LOCAL orgFile AS STRING
                                orgFile := Path.Combine( SELF:Project:HomeDir, other:Name)
                                LOCAL destFile AS STRING
                                destFile := Path.GetFileName( other:Name )
                                destFile := Path.Combine(output, destFile )
                                IF File.Exists( orgFile )
                                    // Now, copy
                                    TRY
                                        File.Copy(orgFile, destFile, TRUE )
                                        // and add to Project
                                        SELF:GeneratedFiles:Add( GeneratedFile{destFile, FileAction.CopyAlways })
                                    CATCH e AS Exception
                                        // Log any trouble
                                        XPorterLogger.Instance:Error("ExportProject: Failed to copy file: " + orgFile)
                                        XPorterLogger.Instance:Error("Destination: " + destFile)
                                        XPorterLogger.Instance:Error("Exception: " + e:ToString())
                                    END TRY
                                ELSE
                                    XPorterLogger.Instance:Information( "Unknown file " + orgFile )
                                ENDIF
                            NEXT
                            // Now, inject external Tools/Helper if any
                            VAR toolFiles := List<STRING>{}
                            toolFiles:AddRange( Directory.GetFiles( SELF:ToolsFolder, "*.prg") )
                            toolFiles:AddRange( Directory.GetFiles( SELF:ToolsFolder, "*.xh") )
                            toolFiles:AddRange( Directory.GetFiles( SELF:ToolsFolder, "*.dll") )
                            //
                            LOCAL stdDef := "" AS STRING
                            LOCAL vfpxporterPath := "" AS STRING
                            FOREACH VAR toolFile IN toolFiles
                                VAR output := SELF:outputPath
                                IF SELF:Settings:StoreInFolders
                                    output := Path.Combine( output, "XSharp")
                                    Directory.CreateDirectory(output)
                                ENDIF
                                LOCAL destFile AS STRING
                                destFile := Path.GetFileName( toolFile )
                                destFile := Path.Combine(output, destFile )
                                // Now, copy
                                File.Copy(toolFile, destFile, TRUE )
                                IF toolFile:EndsWith( ".xh" )
                                    IF !stdDef:ToLower():EndsWith( "vfpxporter.xh" )
                                        stdDef := "$(projectdir)"+GetRelativePath(SELF:outputPath,destFile)
                                        vfpxporterPath := destFile
                                    ENDIF
                                ENDIF
                                // and add to Project
                                IF toolFile:EndsWith( ".prg" )
                                    SELF:GeneratedFiles:Add( GeneratedFile{destFile })
                                    // and to libs
                                    IF SELF:GeneratedLibFiles:Count > 0
                                        SELF:GeneratedLibFiles:Add( GeneratedFile{destFile})
                                    ENDIF
                                ELSEIF toolFile:EndsWith( ".dll" )
                                    SELF:ReferenceFiles:Add( Reference{GetRelativePath( SELF:outputPath,destFile),FALSE,TRUE })
                                    IF SELF:GeneratedLibFiles:Count > 0
                                        SELF:ReferenceLibFiles:Add( Reference{GetRelativePath( SELF:outputPath,destFile),FALSE,TRUE })
                                    ENDIF
                                ELSE
                                    SELF:GeneratedFiles:Add( GeneratedFile{destFile, FileAction.DoNotCopy })
                                    // Add that also the libs if needed
                                    IF SELF:GeneratedLibFiles:Count > 0
                                        SELF:GeneratedLibFiles:Add( GeneratedFile{destFile, FileAction.DoNotCopy })
                                    ENDIF
                                ENDIF
                            NEXT
                            // If we have generated some Namespaces, add them at the end of the VFPXPorter.xh
                            IF !String.IsNullOrEmpty( vfpxporterPath )
                                VAR uniqueNamespaces := generatedNamespaces:Distinct():ToList()
                                VAR headerText := File.ReadAllText( vfpxporterPath )
                                VAR comment := "// "
                                IF Settings:AddLibraryNamespace
                                    comment := ""
                                ENDIF
                                //
                                headerText += Environment.NewLine
                                headerText += Environment.NewLine + "// VFPXPorter - Generated Namespaces"
                                headerText += Environment.NewLine + "// Each project defines VFPX_NS_<namespace> for the namespaces it can see (its own and"
                                headerText += Environment.NewLine + "// those of the projects it references), so a USING never names an unknown namespace."
                                FOREACH VAR definition IN uniqueNamespaces
                                    headerText += Environment.NewLine + "#ifdef " + XPorterProject.NamespaceDefine( definition )
                                    headerText += Environment.NewLine + comment + "USING " + definition
                                    headerText += Environment.NewLine + "#endif"
                                NEXT
                                SELF:_generatedNamespaces:Clear()
                                SELF:_generatedNamespaces:AddRange( uniqueNamespaces )
                                headerText += Environment.NewLine
                                // Class name prefix, available to UDCs (DO FORM, CreateObject, ...) as a
                                // compile-time constant. Emitted even when empty ("") so the UDCs always
                                // have a value to concatenate — no runtime cost, no mutable global state.
                                headerText += Environment.NewLine + "// VFPXPorter - Class Name Prefix"
                                headerText += Environment.NewLine + e"#define VFPX_CLASS_PREFIX \"" + XPorterSettings.ClassNamePrefix + e"\""
                                headerText += Environment.NewLine
                                File.WriteAllText( vfpxporterPath, headerText )
                            ENDIF
                            // And Don't forget the Starting block
                            IF SELF:Project:Main != NULL .AND. SELF:Settings:OutputType == ProjectType.WindowsExe
                                // The File to be created
                                LOCAL destFile AS STRING
                                destFile := Path.GetFileName( SELF:StartBlockFile )
                                destFile := Path.Combine(SELF:outputPath, destFile  )
                                destFile := Path.ChangeExtension( destFile, ".prg")
                                VAR dest := StreamWriter{ destFile }
                                // The Code template file
                                LOCAL code AS StringBuilder
                                code := StringBuilder{}
                                code:Append( SELF:StartBlock )
                                //
                                VAR projectReplacements := Dictionary<STRING, STRING>{}
                                LOCAL start AS StringBuilder
                                start := StringBuilder{}
                                // A prg with a Procedure ?
                                IF SELF:Project:Main:Name:EndsWith(".prg")
                                    start:Append( Path.GetFileNameWithoutExtension( SELF:Project:Main:Name ) )
                                    start:Append( "()" )
                                    projectReplacements["startcode"] := start:ToString()
                                    projectReplacements["startform"] := ""
                                    projectReplacements["startmenu"] := ""
                                ELSE
                                    // A Form ? A Menu ?
                                    start:Append( Path.GetFileNameWithoutExtension( SELF:Project:Main:Name ) )
                                    // start:Append( "{}" )
                                    projectReplacements["startcode"] := ""
                                    IF SELF:Project:Main:Name:EndsWith(".mnx")
                                        projectReplacements["startmenu"] := XPorterSettings.ClassNamePrefix + start:ToString()
                                        projectReplacements["startform"] := ""
                                    ELSE
                                        projectReplacements["startmenu"] := ""
                                        projectReplacements["startform"] := XPorterSettings.ClassNamePrefix + start:ToString()
                                    ENDIF
                                ENDIF
                                //

                                VAR resultCode := TemplateHelper.ReplaceAndValidate(code:ToString(), "StartBlock", projectReplacements)
                                dest:Write( resultCode )
                                dest:Close()
                                //
                                SELF:GeneratedFiles:Add( GeneratedFile{destFile})
                            ENDIF
                            // Export the informations in an Visual Studio xsproj file
                            SELF:GenerateSolution( vfpxporterPath )
                        ENDIF
                    ENDIF
                ENDIF
            CATCH e AS Exception
                //
                XPorterLogger.Instance:Error("ExportProject: Failed to complete project export")
                XPorterLogger.Instance:Error("Exception: " + e:ToString())
                THROW e
            FINALLY
                XPorterLogger.CloseLogger()
                XPorterLogger.SetLoggerToFile( NULL )
            END TRY

            RETURN !exitExport


        // Compute the destination folder for a project item, given its path relative to the
        // project's HomeDir (ProjectItem.Name) and the FolderNames key used in "dispatch by type" mode.
        // When Settings:KeepFolderStructure is TRUE, the item's original subfolder (relative to
        // HomeDir) is preserved and StoreInFolders/FolderNames are ignored.
        PRIVATE METHOD ComputeItemOutputFolder(itemRelativeName AS STRING, folderKey AS STRING) AS STRING
            LOCAL output AS STRING
            output := SELF:outputPath
            IF SELF:Settings:KeepFolderStructure
                VAR relDir := Path.GetDirectoryName(itemRelativeName)
                IF !String.IsNullOrEmpty(relDir)
                    output := Path.Combine(output, relDir)
                ENDIF
            ELSEIF SELF:Settings:StoreInFolders
                output := Path.Combine(output, SELF:Settings:FolderNames[folderKey])
            ENDIF
            RETURN output

        // Same as ComputeItemOutputFolder, but for class libraries, whose path (libFullPath) is
        // an absolute path rather than one relative to HomeDir. Under KeepFolderStructure, each
        // library ALWAYS gets its own subfolder named after the library file — several VCXs commonly
        // share one physical folder (e.g. a project-wide "LIBS" folder), and without a per-library
        // subfolder, same-named classes defined in different libraries would overwrite each other.
        // If the library lives outside the project's HomeDir tree entirely (an "external" dependency,
        // e.g. classes pulled in from a different VFP project altogether), its original relative path
        // would contain "..\" segments that could make the export escape the output folder — such
        // libraries are redirected to a flat "Libs\<LibName>" folder instead of mirroring their
        // (unrelated) original location.
        PRIVATE METHOD ComputeLibOutputFolder(libFullPath AS STRING) AS STRING
            LOCAL output AS STRING
            output := SELF:outputPath
            IF SELF:Settings:KeepFolderStructure
                LOCAL relPath := "" AS STRING
                LOCAL isExternal := FALSE AS LOGIC
                TRY
                    relPath := GetRelativePath(SELF:Project:HomeDir, libFullPath)
                    isExternal := relPath:StartsWith("..")
                CATCH
                    isExternal := TRUE
                END TRY
                IF isExternal
                    output := Path.Combine(output, "Libs")
                ELSE
                    VAR relDir := Path.GetDirectoryName(relPath)
                    IF !String.IsNullOrEmpty(relDir)
                        output := Path.Combine(output, relDir)
                    ENDIF
                ENDIF
                output := Path.Combine(output, Path.GetFileNameWithoutExtension(libFullPath))
            ELSE
                IF SELF:Settings:StoreInFolders
                    output := Path.Combine(output, SELF:Settings:FolderNames["Libs"])
                ENDIF
                IF SELF:Settings:LibInSubFolder
                    output := Path.Combine(output, Path.GetFileNameWithoutExtension(libFullPath))
                ENDIF
            ENDIF
            RETURN output

        // Copy a companion file (same base name, different extension) to the destination folder.
        // Silently skipped when the companion does not exist.
        PRIVATE METHOD CopyCompanion(orgFile AS STRING, destFolder AS STRING, ext AS STRING) AS VOID
            VAR companion := Path.ChangeExtension(orgFile, ext)
            IF File.Exists(companion)
                VAR destCompanion := Path.Combine(destFolder, Path.GetFileName(companion))
                TRY
                    File.Copy(companion, destCompanion, TRUE)
                    SELF:GeneratedFiles:Add(GeneratedFile{destCompanion, FileAction.CopyAlways})
                CATCH e AS Exception
                    XPorterLogger.Instance:Warning("CopyCompanion: failed to copy '" + companion + "': " + e:Message)
                END TRY
            ENDIF

        // Enumerate all tables owned by a DBC and copy each .dbf + companions to destFolder.
        // Table paths in the DBC can be empty (same dir as DBC), relative, or absolute.
        PRIVATE METHOD CopyDbcOwnedTables(dbcPath AS STRING, destFolder AS STRING) AS VOID
            TRY
                Dbc.Open(dbcPath, TRUE, TRUE, FALSE)
                VAR oDb := Dbc.FindDatabase(dbcPath)
                IF oDb == NULL
                    RETURN
                ENDIF
                VAR dbcDir := Path.GetDirectoryName(dbcPath)
                FOREACH VAR oTable IN oDb:Tables
                    // Resolve the table's .dbf path
                    VAR tablePath := oTable:Path
                    LOCAL dbfPath AS STRING
                    IF String.IsNullOrEmpty(tablePath)
                        dbfPath := Path.Combine(dbcDir, oTable:ObjectName)
                    ELSEIF Path.IsPathRooted(tablePath)
                        dbfPath := tablePath
                    ELSE
                        dbfPath := Path.GetFullPath(Path.Combine(dbcDir, tablePath))
                    ENDIF
                    // Ensure .dbf extension
                    IF String.IsNullOrEmpty(Path.GetExtension(dbfPath))
                        dbfPath := Path.ChangeExtension(dbfPath, ".dbf")
                    ENDIF
                    IF File.Exists(dbfPath)
                        VAR destDbf := Path.Combine(destFolder, Path.GetFileName(dbfPath))
                        File.Copy(dbfPath, destDbf, TRUE)
                        SELF:GeneratedFiles:Add(GeneratedFile{destDbf, FileAction.CopyAlways})
                        SELF:CopyCompanion(dbfPath, destFolder, ".fpt")
                        SELF:CopyCompanion(dbfPath, destFolder, ".cdx")
                    ELSE
                        XPorterLogger.Instance:Warning("CopyDbcOwnedTables: table not found: " + dbfPath)
                    ENDIF
                NEXT
            CATCH e AS Exception
                XPorterLogger.Instance:Warning("CopyDbcOwnedTables: cannot read '" + dbcPath + "': " + e:Message)
            END TRY

        // X# package version of SDK projects, resolved by the first CreateVSProject() of an export
        PRIVATE _xsharpPackageVersion := NULL AS STRING

        /// <summary>
        /// Create the project object used to write one exported .xsproj, with its standard references.
        /// Single place that decides the project format.
        /// </summary>
        /// <param name="name">Project name.</param>
        /// <param name="isLibrary">TRUE for a class library project.</param>
        PRIVATE METHOD CreateVSProject( name AS STRING, isLibrary AS LOGIC ) AS VSProject
            LOCAL prj AS VSProject
            IF SELF:Settings:ProjectFormat == ProjectFormat.Sdk
                // Resolved once per export (registry + Nuget folder lookup, warning on "*")
                IF SELF:_xsharpPackageVersion == NULL
                    SELF:_xsharpPackageVersion := SELF:Settings:ResolveXSharpPackageVersion()
                ENDIF
                prj := VSSDKProject{ name, SELF:Settings:TargetFramework, SELF:Settings:XSharpReferences, SELF:_xsharpPackageVersion }
            ELSE
                prj := VSProject{ name }
                prj:FrameworkVersion := IIF( String.IsNullOrWhiteSpace( SELF:Settings:FrameworkVersion ), ;
                    XPorterSettings.DefaultFrameworkVersion, SELF:Settings:FrameworkVersion:Trim() )
            ENDIF
            prj:IsLibrary := isLibrary
            prj:PlatformTarget := SELF:Settings:TargetPlatform:ToString()
            prj:FoxArraySupport := SELF:Settings:FoxArraySupport
            prj:AddStandardReferences()
            RETURN prj
        END METHOD

        /// <summary>
        /// Create the solution object used to write the exported solution file.
        /// Single place that decides the solution format, based on the settings.
        /// </summary>
        PRIVATE METHOD CreateVSSolution() AS VSSolution
            IF SELF:Settings:SolutionFormat == SolutionFormat.Slnx
                RETURN VSSlnxSolution{}
            ENDIF
            RETURN VSSolution{}
        END METHOD

        // Returns VCX paths in dependency-first order (a library comes before every library that depends on it).
        // Uses Kahn's BFS algorithm. Logs a warning and appends remaining nodes if a cycle is detected.
        PRIVATE METHOD TopologicalSort(deps AS Dictionary<STRING, HashSet<STRING>>) AS List<STRING>
            // Seed every node (both keys and their dependencies)
            VAR inDegree := Dictionary<STRING, INT>{ StringComparer.OrdinalIgnoreCase }
            VAR outEdges := Dictionary<STRING, List<STRING>>{ StringComparer.OrdinalIgnoreCase }
            FOREACH VAR kv IN deps
                IF !inDegree:ContainsKey(kv:Key)
                    inDegree:Add(kv:Key, 0)
                ENDIF
                FOREACH dep AS STRING IN kv:Value
                    IF !inDegree:ContainsKey(dep)
                        inDegree:Add(dep, 0)
                    ENDIF
                NEXT
            NEXT
            // Set in-degree of each node = number of libraries it depends on;
            // build outEdges so that processing dep decrements its dependents.
            FOREACH VAR kv IN deps
                inDegree[kv:Key] := kv:Value:Count
                FOREACH dep AS STRING IN kv:Value
                    IF !outEdges:ContainsKey(dep)
                        outEdges:Add(dep, List<STRING>{})
                    ENDIF
                    outEdges[dep]:Add(kv:Key)
                NEXT
            NEXT
            // BFS from all zero-in-degree nodes (libraries with no dependencies)
            VAR queue := Queue<STRING>{}
            FOREACH VAR kv IN inDegree
                IF kv:Value == 0
                    queue:Enqueue(kv:Key)
                ENDIF
            NEXT
            VAR result := List<STRING>{}
            DO WHILE queue:Count > 0
                VAR node := queue:Dequeue()
                result:Add(node)
                IF outEdges:ContainsKey(node)
                    FOREACH dependent AS STRING IN outEdges[node]
                        inDegree[dependent] := inDegree[dependent] - 1
                        IF inDegree[dependent] == 0
                            queue:Enqueue(dependent)
                        ENDIF
                    NEXT
                ENDIF
            ENDDO
            // If nodes remain, a cycle exists — append them with a warning
            IF result:Count < inDegree:Count
                XPorterLogger.Instance:Warning("TopologicalSort: circular dependency detected among VCX files; build order may be incorrect.")
                FOREACH VAR kv IN inDegree
                    IF !result:Contains(kv:Key)
                        result:Add(kv:Key)
                    ENDIF
                NEXT
            ENDIF
            RETURN result
        END METHOD

        // Generate a MSBuild file
        // vfpxporterPath : full path of the copied VFPXPorter.xh header (empty if none); each project
        //                  makes its own StandardDefs value relative to its folder.
        PRIVATE METHOD GenerateSolution( vfpxporterPath AS STRING ) AS VOID
            LOCAL xsLibs := NULL AS VSProject
            VAR vcxProjects := Dictionary<STRING, VSProject>{ StringComparer.OrdinalIgnoreCase }
            SELF:_xsharpPackageVersion := NULL   // resolve again for this export

            // Compute solution location upfront — needed for per-library RelativePath calculation
            LOCAL solutionBasePath AS STRING
            IF !String.IsNullOrEmpty( SELF:SolutionPath )
                solutionBasePath := SELF:SolutionPath
            ELSE
                solutionBasePath := SELF:outputPath
            ENDIF
            Directory.CreateDirectory( solutionBasePath )

            IF SELF:GeneratedLibFiles:Count > 0
                IF SELF:Settings:SeparateLibraryProjects
                    // ── Per-library projects (one .xsproj per VCX) ─────────────
                    // Identify shared tool .prg files: in GeneratedLibFiles but not owned by any VCX bucket.
                    // These mirror what ClassLibraries received in monolithic mode.
                    VAR allVcxFiles := HashSet<STRING>{ StringComparer.OrdinalIgnoreCase }
                    FOREACH VAR bucket IN _libFilesByVCX:Values
                        FOREACH f AS GeneratedFile IN bucket
                            allVcxFiles:Add( f:FileName )
                        NEXT
                    NEXT
                    VAR toolLibFiles := SELF:GeneratedLibFiles:Where({ f => f:Action == FileAction.Compile .AND. !allVcxFiles:Contains( f:FileName ) }):ToList()

                    VAR sortedVCXs := SELF:TopologicalSort( _vcxDependencies )
                    FOREACH libPath AS STRING IN sortedVCXs
                        IF !_libFilesByVCX:ContainsKey( libPath )
                            LOOP  // no generated files for this VCX (export failed)
                        ENDIF
                        VAR libName := Path.GetFileNameWithoutExtension( libPath ):Replace(" ", "_")
                        VAR xsLib := SELF:CreateVSProject( libName, TRUE )

                        // Compute library output folder early — needed for all path rebasing below
                        VAR libFolder := SELF:ComputeLibOutputFolder( libPath )

                        // Add local references rebased to this library's project folder
                        FOREACH refFile AS Reference IN SELF:ReferenceLibFiles
                            IF refFile:IsLocal
                                VAR absRef := Path.GetFullPath( Path.Combine( SELF:outputPath, refFile:Include ) )
                                xsLib:AddReference( Reference{ GetRelativePath( libFolder, absRef ), refFile:IsXSharp, TRUE } )
                            ELSE
                                xsLib:AddReference( refFile )
                            ENDIF
                        NEXT

                        // Add this VCX's generated files (paths relative to the library's project folder)
                        FOREACH codeFile AS GeneratedFile IN _libFilesByVCX[libPath]
                            IF codeFile:Action != FileAction.Compile
                                xsLib:AddFile( GetRelativePath( libFolder, codeFile:FileName ), codeFile:Action )
                            ELSEIF String.IsNullOrEmpty( codeFile:DependsOn )
                                xsLib:AddFile( GetRelativePath( libFolder, codeFile:FileName ), codeFile:Type )
                            ELSE
                                xsLib:AddFile( GetRelativePath( libFolder, codeFile:FileName ), codeFile:Type, GetRelativePath( libFolder, codeFile:DependsOn ) )
                            ENDIF
                        NEXT

                        // Add shared tool .prg files (rebased to the library's project folder)
                        FOREACH toolFile AS GeneratedFile IN toolLibFiles
                            xsLib:AddFile( GetRelativePath( libFolder, toolFile:FileName ), toolFile:Type )
                        NEXT

                        // Wire ProjectReferences to direct deps (topo order guarantees they are already in vcxProjects)
                        IF _vcxDependencies:ContainsKey( libPath )
                            FOREACH depPath AS STRING IN _vcxDependencies[libPath]
                                IF vcxProjects:ContainsKey( depPath )
                                    xsLib:ProjectReferenceList:Add( vcxProjects[depPath] )
                                ENDIF
                            NEXT
                        ENDIF

                        // DLL functions declared in this library's code (VFP DECLARE ... IN)
                        VAR libDllFile := DllDeclarations.WriteForProject( libName, libFolder, XPorterProject.CompiledFiles( _libFilesByVCX[libPath] ) )
                        IF libDllFile != NULL
                            xsLib:AddFile( GetRelativePath( libFolder, libDllFile ), "" )
                        ENDIF

                        // USINGs of the shared header: this library's namespace and those of its (indirect) dependencies
                        FOREACH VAR ns IN SELF:VisibleLibraryNamespaces( libPath )
                            xsLib:Defines:Add( XPorterProject.NamespaceDefine( ns ) )
                        NEXT

                        // StandardDefs relative to this library's subfolder so VFPXPorter.xh resolves
                        VAR libProjPath := Path.Combine( libFolder, libName + ".xsproj" )
                        xsLib:Save( libProjPath, xsLib:FormatStandardDefs( vfpxporterPath, libFolder ) )
                        xsLib:RelativePath := GetRelativePath( solutionBasePath, libProjPath )
                        vcxProjects:Add( libPath, xsLib )
                    NEXT
                ELSE
                    // ── Monolithic ClassLibraries (existing behaviour) ───────────
                    xsLibs := SELF:CreateVSProject( "ClassLibraries", TRUE )
                    FOREACH refFile AS Reference IN SELF:ReferenceLibFiles
                        xsLibs:AddReference( refFile )
                    NEXT
                    FOREACH codeFile AS GeneratedFile IN SELF:GeneratedLibFiles
                        IF codeFile:Action != FileAction.Compile
                            xsLibs:AddFile( GetRelativePath( SELF:outputPath, codeFile:FileName ), codeFile:Action )
                        ELSE
                            IF String.IsNullOrEmpty( codeFile:DependsOn )
                                xsLibs:AddFile( GetRelativePath( SELF:outputPath, codeFile:FileName ), codeFile:Type )
                            ELSE
                                xsLibs:AddFile( GetRelativePath( SELF:outputPath, codeFile:FileName ), codeFile:Type, GetRelativePath( SELF:outputPath, codeFile:DependsOn ) )
                            ENDIF
                        ENDIF
                    NEXT
                    VAR libsDllFile := DllDeclarations.WriteForProject( "ClassLibraries", SELF:outputPath, XPorterProject.CompiledFiles( SELF:GeneratedLibFiles ) )
                    IF libsDllFile != NULL
                        xsLibs:AddFile( GetRelativePath( SELF:outputPath, libsDllFile ), "" )
                    ENDIF
                    FOREACH VAR ns IN SELF:_libNamespaceByVCX:Values:Distinct()
                        xsLibs:Defines:Add( XPorterProject.NamespaceDefine( ns ) )
                    NEXT
                    VAR libProjPath := Path.Combine( SELF:outputPath, "ClassLibraries.xsproj" )
                    xsLibs:Save( libProjPath, xsLibs:FormatStandardDefs( vfpxporterPath, SELF:outputPath ) )
                    xsLibs:RelativePath := GetRelativePath( solutionBasePath, libProjPath )
                ENDIF
            ENDIF

            // ── Main project ─────────────────────────────────────────────────
            VAR projectName := Path.GetFileNameWithoutExtension( SELF:pjxFilePath )
            VAR projectPath := Path.Combine( SELF:outputPath, projectName + ".xsproj" )
            VAR xsProj := SELF:CreateVSProject( projectName, FALSE )
            xsProj:ProjectType := SELF:Settings:OutputType
            FOREACH refFile AS Reference IN SELF:ReferenceFiles
                xsProj:AddReference( refFile )
            NEXT
            FOREACH codeFile AS GeneratedFile IN SELF:GeneratedFiles
                IF codeFile:Action != FileAction.Compile
                    xsProj:AddFile( GetRelativePath( SELF:outputPath, codeFile:FileName ), codeFile:Action )
                ELSE
                    IF String.IsNullOrEmpty( codeFile:DependsOn )
                        xsProj:AddFile( GetRelativePath( SELF:outputPath, codeFile:FileName ), codeFile:Type )
                    ELSE
                        xsProj:AddFile( GetRelativePath( SELF:outputPath, codeFile:FileName ), codeFile:Type, GetRelativePath( SELF:outputPath, codeFile:DependsOn ) )
                    ENDIF
                ENDIF
            NEXT
            // Reference the monolithic lib project (legacy) or all per-library projects
            IF xsLibs != NULL
                xsProj:ProjectReferenceList:Add( xsLibs )
            ENDIF
            FOREACH prj AS VSProject IN vcxProjects:Values
                xsProj:ProjectReferenceList:Add( prj )
            NEXT
            // DLL functions declared in the code of the main project (VFP DECLARE ... IN)
            VAR dllFile := DllDeclarations.WriteForProject( projectName, SELF:outputPath, XPorterProject.CompiledFiles( SELF:GeneratedFiles ) )
            IF dllFile != NULL
                xsProj:AddFile( GetRelativePath( SELF:outputPath, dllFile ), "" )
            ENDIF
            // The main project sees every generated namespace
            FOREACH VAR ns IN SELF:_generatedNamespaces
                xsProj:Defines:Add( XPorterProject.NamespaceDefine( ns ) )
            NEXT
            xsProj:Save( projectPath, xsProj:FormatStandardDefs( vfpxporterPath, SELF:outputPath ) )

            // ── Solution ──────────────────────────────────────────────────────
            VAR xsSolution := SELF:CreateVSSolution()

            LOCAL solutionName AS STRING
            IF !String.IsNullOrWhiteSpace( SELF:Settings:SolutionName )
                solutionName := SELF:Settings:SolutionName
            ELSE
                solutionName := projectName
            ENDIF

            VAR solutionFile := Path.Combine( solutionBasePath, solutionName + xsSolution:FileExtension )

            IF SELF:Settings:AppendToSolution .AND. File.Exists( solutionFile )
                xsSolution:Load( solutionFile )
            ENDIF

            VAR existing := xsSolution:Projects:Find({ p => String.Compare( p:Name, xsProj:Name, TRUE ) == 0 })
            IF existing != NULL
                xsSolution:Projects:Remove( existing )
            ENDIF

            xsProj:RelativePath := GetRelativePath( solutionBasePath, projectPath )
            xsSolution:Projects:Add( xsProj )

            IF xsLibs != NULL .AND. !xsSolution:Projects:Any({ p => String.Compare( p:Name, xsLibs:Name, TRUE ) == 0 })
                xsSolution:Projects:Add( xsLibs )
            ENDIF
            FOREACH prj AS VSProject IN vcxProjects:Values
                IF !xsSolution:Projects:Any({ p => String.Compare( p:Name, prj:Name, TRUE ) == 0 })
                    xsSolution:Projects:Add( prj )
                ENDIF
            NEXT

            xsSolution:Save( solutionFile )

            IF SELF:SaveAsXIDE
                XideProject.Save( xsSolution, solutionFile )
            ENDIF

            RETURN

            // Backup the PJX Items : Create an XML File with Items info, and export the associated Code
        METHOD SerializePJX( itemList AS List<PJXItem> ) AS VOID
            // Now, extract all Code into this Folder
            VAR tempPath := Path.Combine( SELF:outputPath, "Backup" )
            // Warning, we may NOT be able to create the Directory
            Directory.CreateDirectory( tempPath )
            // Save the Serialization
            LOCAL destFile AS STRING
            destFile := Path.GetFileName( SELF:pjxFilePath )
            destFile := Path.Combine(tempPath, destFile )
            destFile := Path.ChangeExtension( destFile, "xml")
            //
            LOCAL writer AS StreamWriter
            writer := StreamWriter{ destFile }
            VAR result := XmlSerializer{ TYPEOF( XmlExportProject ) }
            VAR xPorter := XmlExportProject{ itemList }
            result:Serialize( writer, xPorter )
            writer:Close()
            RETURN

        /// <summary>
        /// For each Form, retrieve the Libraries it depends on.
        /// Then enumerate the Libraries : For each Library, retrieve the Libraries it depends on.
        /// </summary>
        /// <returns>Returns a HashSet<String> with all the dependencies.</returns>
        PRIVATE METHOD EnumerateDependencies() AS HashSet<STRING>
            LOCAL Dependencies AS HashSet<STRING>
            Dependencies := HashSet<STRING>{}
            // Enumerate Forms and search for Dependencies
            FOREACH form AS ProjectItem IN SELF:Project:Forms
                //
                VAR xPorter := XPorterSCXVCX{  }
                xPorter:Initialize( Path.Combine( SELF:Project:HomeDir, form:Name), SELF:outputPath, SELF:Settings )
                xPorter:Analyze(FALSE)
                Dependencies:UnionWith( xPorter:DependsOn )
            NEXT
            // Then the libraries
            FOREACH lib AS ProjectItem IN SELF:Project:Libraries
                // The Library is a dependency
                Dependencies:Add( lib:Name )
            NEXT
            // Ok, then, look for All dependencies, and Dependencies of dependencies, and ...
            Dependencies := SELF:EnumerateDependencies( Dependencies )
            RETURN Dependencies

        PRIVATE METHOD EnumerateDependencies( Dependencies AS HashSet<STRING> ) AS HashSet<STRING>
            LOCAL toCheck AS HashSet<STRING>
            LOCAL finalList AS HashSet<STRING>

            finalList := HashSet<STRING>{  }
            //
            DO WHILE Dependencies:Count > 0
                toCheck := HashSet<STRING>{}
                FOREACH VAR classLib IN Dependencies
                    //
                    VAR xPorter := XPorterSCXVCX{ }
                    //
                    VAR libPath  := classLib
                    IF ! IsFullPath( classLib )
                        libPath := Path.Combine( SELF:Project:HomeDir, libPath )
                    ENDIF
                    finalList:Add( libPath )
                    //
                    xPorter:Initialize( libPath, SELF:outputPath,SELF:Settings )
                    IF xPorter:Analyze(FALSE)
                        // Add Found Dependencies
                        toCheck:UnionWith( xPorter:DependsOn )
                    ENDIF
                NEXT
                // Save what we have done
                //finalList:UnionWith( Dependencies )
                // Build the list we need to check
                // Are in toCheck and not in finalList
                toCheck:ExceptWith( finalList )
                // Done ?
                IF ( toCheck:Count == 0 )
                    EXIT
                ENDIF
                // So, the new list is ...
                Dependencies := toCheck
            ENDDO
            //
            RETURN finalList
    END CLASS

    ENUM FileAction
        MEMBER Compile
        MEMBER DoNotCopy
        MEMBER PreserveNewest
        MEMBER CopyAlways
    END ENUM

    CLASS GeneratedFile
        PROPERTY FileName AS STRING AUTO
        PROPERTY Type AS STRING AUTO
        PROPERTY DependsOn AS STRING AUTO
        PROPERTY Action AS FileAction AUTO

        CONSTRUCTOR( fName AS STRING )
            SELF:FileName := fName
            SELF:Type := ""
            SELF:DependsOn := ""
            SELF:Action := FileAction.Compile

        CONSTRUCTOR( fName AS STRING, faAction AS FileAction )
            SELF:FileName := fName
            SELF:Type := ""
            SELF:DependsOn := ""
            SELF:Action := faAction

        CONSTRUCTOR( fName AS STRING, fType AS STRING )
            SELF:FileName := fName
            SELF:Type := fType
            SELF:DependsOn := ""
            SELF:Action := FileAction.Compile

        CONSTRUCTOR( fName AS STRING, fType AS STRING, depends AS STRING )
            SELF:FileName := fName
            SELF:Type := fType
            SELF:DependsOn := depends
            SELF:Action := FileAction.Compile

    END CLASS


END NAMESPACE // FabVFPXPorter
