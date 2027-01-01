// XPorterSettings.prg
// Created by    : fabri
// Creation Date : 9/14/2022 9:32:47 AM
// Created for   :
// WorkStation   : FABXPS


USING System
USING System.Collections.Generic
USING System.Text

BEGIN NAMESPACE VFPXPorterLib

/// <summary>
/// Specifies the type of project to generate for the exported code.
/// Use <see cref="ProjectType.WindowsExe" /> for a Windows GUI executable,
/// <see cref="ProjectType.ClassLibrary" /> for a reusable class library (DLL),
/// or <see cref="ProjectType.Console" /> for a console application.
/// </summary>
ENUM ProjectType
    /// <summary>
    /// Windows GUI executable project (Win32/desktop application without a console window).
    /// </summary>
    MEMBER WindowsExe := 0
    /// <summary>
    /// Class library project that produces a reusable DLL.
    /// </summary>
    MEMBER ClassLibrary := 1
    /// <summary>
    /// Console application project that runs in a command-line window.
    /// </summary>
    MEMBER Console := 2
END ENUM

/// <summary>
/// Format of the generated .xsproj project files. Classic or SDK
/// </summary>
ENUM ProjectFormat
    /// <summary>
    /// Classic MSBuild 2003 project (ToolsVersion 4.0, explicit framework references).
    /// </summary>
    MEMBER Classic := 0
    /// <summary>
    /// SDK-style project (&lt;Project Sdk="Microsoft.NET.Sdk"&gt;).
    /// </summary>
    MEMBER Sdk := 1
END ENUM

/// <summary>
/// How an SDK-style project references the X# runtime : NuGet or References ?
/// </summary>
ENUM XSharpReferenceMode
    /// <summary>
    /// PackageReference to the X# NuGet packages (XSharp.Core, XSharp.RT, XSharp.VFP).
    /// </summary>
    MEMBER NuGet := 0
    /// <summary>
    /// Reference with a HintPath to the assemblies of the X# installation.
    /// </summary>
    MEMBER InstalledAssemblies := 1
END ENUM

/// <summary>
/// Platform target of the generated projects (PlatformTarget). The names are written as-is.
/// </summary>
ENUM TargetPlatform
    /// <summary>
    /// AnyCPU: the program runs as a 64-bit process on 64-bit Windows.
    /// </summary>
    MEMBER AnyCPU := 0
    /// <summary>
    /// x86: the program runs as a 32-bit process, like VFP. Needed by VFP code that reads memory
    /// with 4-byte addresses or fixed structure offsets (SYS(2600), DECLARE ... IN), or loads 32-bit DLLs.
    /// </summary>
    MEMBER x86 := 1
END ENUM

/// <summary>
/// Format of the generated solution file. Sln or Slnx ?
/// </summary>
ENUM SolutionFormat
    /// <summary>
    /// Text solution file (.sln).
    /// </summary>
    MEMBER Sln := 0
    /// <summary>
    /// XML solution file (.slnx, Visual Studio 2022 17.13 and later).
    /// </summary>
    MEMBER Slnx := 1
END ENUM

/// <summary>
/// The XPorterSettings class.
/// </summary>
CLASS XPorterSettings

	/// <summary>
	/// Default Folders names (See StoreInFolders).
	/// "Forms=Forms;Libs=Libs;..."
	/// </summary>
	/// <value></value>
	PUBLIC STATIC PROPERTY DefaultFolders AS STRING
		GET
			RETURN "Forms=Forms;Libs=Libs;Menus=Menus;Code=Code;Databases=Databases;FreeTables=FreeTables;Others=Others"
		END GET
	END PROPERTY

#region Various Folders definitions
    PRIVATE STATIC _DataFolder := String.Empty AS STRING
    PUBLIC STATIC PROPERTY DataFolder AS STRING
        GET
            IF _DataFolder == String.Empty
                RETURN System.IO.Path.Combine( AppDomain.CurrentDomain.BaseDirectory, "Data" )
            ELSE
                RETURN _DataFolder
            ENDIF
        END GET
        SET
            _DataFolder := VALUE
        END SET
	END PROPERTY

    /// <summary>
    /// Namespace of the library that contains VFP-support controls/classes/tools
    /// </summary>
    PUBLIC STATIC SuppportLib := "XSharp.VFP.UI" AS STRING

	PUBLIC STATIC PROPERTY TemplateFolder		AS STRING GET XPorterSettings.DataFolder + "\\Templates"
	PUBLIC STATIC PROPERTY ToolsFolder			AS STRING GET XPorterSettings.TemplateFolder + "\\Tools"
	PUBLIC STATIC PROPERTY OthersFolder			AS STRING GET XPorterSettings.TemplateFolder + "\\Others"
	PUBLIC STATIC PROPERTY MenuFolder			AS STRING GET XPorterSettings.TemplateFolder + "\\Menu"
	PUBLIC STATIC PROPERTY DesignerFolder		AS STRING GET XPorterSettings.TemplateFolder + "\\Designer"
	PUBLIC STATIC PROPERTY FormFolder			AS STRING GET XPorterSettings.TemplateFolder + "\\Form"
	PUBLIC STATIC PROPERTY SingleFolder			AS STRING GET XPorterSettings.TemplateFolder + "\\SingleFile"

	PUBLIC STATIC PROPERTY PropRulesFile		AS STRING GET XPorterSettings.DataFolder + "\\PropRules.json"
	PUBLIC STATIC PROPERTY EventRulesFile		AS STRING GET XPorterSettings.DataFolder + "\\EventRules.json"
	PUBLIC STATIC PROPERTY ConvertTableFile		AS STRING GET XPorterSettings.DataFolder + "\\TypeConvert.json"
	PUBLIC STATIC PROPERTY StatementsFile		AS STRING GET XPorterSettings.DataFolder + "\\Statements.json"
	PUBLIC STATIC PROPERTY VFPElementsFile		AS STRING GET XPorterSettings.DataFolder + "\\VFP2WinForms.json"
	PUBLIC STATIC PROPERTY ColorPropertiesFile	AS STRING GET XPorterSettings.DataFolder + "\\ColorProperties.json"

	/// <summary>
	/// List of cursor/alias names that collide with a resolvable .NET/X# type (e.g. "Currency"),
	/// so `alias.field` would bind to the type instead of the DBF field. For these names the
	/// converter emits `alias->field` instead of `alias.field` to force alias-field resolution.
	/// </summary>
	PUBLIC STATIC PROPERTY AliasTypeCollisionsFile AS STRING GET XPorterSettings.DataFolder + "\\AliasTypeCollisions.json"

	/// <summary>
	/// The names of the VFP functions, used to expand the abbreviated function names of VFP code (TRANS() for TRANSFORM()).
	/// </summary>
	PUBLIC STATIC PROPERTY VfpFunctionsFile AS STRING GET XPorterSettings.DataFolder + "\\VFPFunctions.json"

	/// <summary>
	/// The names of the types X# can see in exported code (Type, Double, Label...), used by PrefixTypeNameFields.
	/// </summary>
	PUBLIC STATIC PROPERTY FieldTypeNamesFile AS STRING GET XPorterSettings.DataFolder + "\\FieldTypeNames.json"

    /// <summary>
    /// The name of the file used as the main entry point of the generated project, containing the Main method that initializes and runs the application.
    /// VFPStart.prg per default.
    /// </summary>
    /// <value></value>
	PUBLIC STATIC PROPERTY StartFile				AS STRING GET XPorterSettings.OthersFolder + "\\VFPStart.prg"

	PUBLIC STATIC PROPERTY MenuContainerFile		AS STRING GET XPorterSettings.MenuFolder + "\\MenuContainer.prg"

	PUBLIC STATIC PROPERTY DesignerPrefixFile		AS STRING GET XPorterSettings.DesignerFolder + "\\prefix.prg"
	PUBLIC STATIC PROPERTY DesignerStartTypeFile	AS STRING GET XPorterSettings.DesignerFolder + "\\starttype.prg"
	PUBLIC STATIC PROPERTY DesignerEndTypeFile		AS STRING GET XPorterSettings.DesignerFolder + "\\endtype.prg"
	PUBLIC STATIC PROPERTY DesignerInitTypeFile		AS STRING GET XPorterSettings.DesignerFolder + "\\inittype.prg"
	PUBLIC STATIC PROPERTY FormPrefixFile			AS STRING GET XPorterSettings.FormFolder + "\\prefix.prg"
	PUBLIC STATIC PROPERTY FormStartTypeFile		AS STRING GET XPorterSettings.FormFolder + "\\starttype.prg"
	PUBLIC STATIC PROPERTY FormEndTypeFile			AS STRING GET XPorterSettings.FormFolder + "\\endtype.prg"
	PUBLIC STATIC PROPERTY FormInitTypeFile			AS STRING GET XPorterSettings.FormFolder + "\\inittype.prg"

	PUBLIC STATIC PROPERTY SingleFormPrefixFile		AS STRING GET XPorterSettings.SingleFolder + "\\prefix.prg"
	PUBLIC STATIC PROPERTY SingleFormStartTypeFile	AS STRING GET XPorterSettings.SingleFolder + "\\starttype.prg"
	PUBLIC STATIC PROPERTY SingleFormEndTypeFile	AS STRING GET XPorterSettings.SingleFolder + "\\endtype.prg"
	PUBLIC STATIC PROPERTY SingleFormInitTypeFile	AS STRING GET XPorterSettings.SingleFolder + "\\inittype.prg"
	PUBLIC STATIC PROPERTY BindingCodeFile			AS STRING GET XPorterSettings.SingleFolder + "\\inittypeBinding.prg"

	PUBLIC STATIC PROPERTY SingleNoContainerFormPrefixFile			AS STRING GET XPorterSettings.SingleFolder + "\\prefixNotContainer.prg"
	PUBLIC STATIC PROPERTY SingleNoContainerFormStartTypeFile		AS STRING GET XPorterSettings.SingleFolder + "\\starttypeNotContainer.prg"
	PUBLIC STATIC PROPERTY SingleNoContainerFormEndTypeFile			AS STRING GET XPorterSettings.SingleFolder + "\\endtypeNotContainer.prg"
	PUBLIC STATIC PROPERTY SingleNoContainerFormInitTypeFile		AS STRING GET XPorterSettings.SingleFolder + "\\inittypeNotContainer.prg"

	/// <summary>Templates for non-visual classes (XSharp.VFP.Custom based): no WinForms, defaults in _InitProperties().</summary>
	PUBLIC STATIC PROPERTY NonVisualFolder			AS STRING GET XPorterSettings.TemplateFolder + "\\NonVisual"
	PUBLIC STATIC PROPERTY NonVisualPrefixFile		AS STRING GET XPorterSettings.NonVisualFolder + "\\prefix.prg"
	PUBLIC STATIC PROPERTY NonVisualStartTypeFile	AS STRING GET XPorterSettings.NonVisualFolder + "\\StartType.prg"
	PUBLIC STATIC PROPERTY NonVisualEndTypeFile		AS STRING GET XPorterSettings.NonVisualFolder + "\\EndType.prg"
	PUBLIC STATIC PROPERTY NonVisualInitTypeFile	AS STRING GET XPorterSettings.NonVisualFolder + "\\InitType.prg"


    #endregion

    /// <summary>
    /// Gets or sets the type of .NET project to be generated (for example Windows executable, class library, or console application).
    /// </summary>
    PROPERTY OutputType AS ProjectType AUTO

    /// <summary>
    /// Gets or sets a value indicating whether the generated project should be appended to an existing solution instead of creating a new one.
    /// </summary>
    PROPERTY AppendToSolution AS LOGIC AUTO

    /// <summary>
    /// Gets or sets a value indicating whether the solution file should be placed in the same directory as the generated project.
    /// </summary>
    PROPERTY PlaceSolutionInSameDirectory AS LOGIC AUTO

    /// <summary>
    /// Gets or sets the name of the generated solution when creating or updating a solution.
    /// </summary>
    PROPERTY SolutionName AS STRING AUTO

    /// <summary>
    /// Format of the generated .xsproj files. Classic by default.
    /// </summary>
    PROPERTY ProjectFormat AS ProjectFormat AUTO

    /// <summary>
    /// Target framework moniker of SDK-style projects (e.g. "net472", "net8.0-windows").
    /// Written as-is, without validation (It is XPorter responsability) . Not used by classic projects.
    /// </summary>
    PROPERTY TargetFramework AS STRING AUTO

    /// <summary>
    /// TargetFrameworkVersion of classic projects (e.g. "4.7.2"). Not used by SDK-style projects.
    /// </summary>
    PROPERTY FrameworkVersion AS STRING AUTO

    /// <summary>
    /// How SDK-style projects reference the X# runtime. Not used by classic projects.
    /// </summary>
    PROPERTY XSharpReferences AS XSharpReferenceMode AUTO

    /// <summary>
    /// Version written on the X# PackageReferences of SDK-style projects.
    /// Empty = the version of the X# installation (see <see cref="ResolveXSharpPackageVersion" />).
    /// </summary>
    PROPERTY XSharpPackageVersion AS STRING AUTO

    /// <summary>
    /// Format of the generated solution file. .sln by default.
    /// </summary>
    PROPERTY SolutionFormat AS SolutionFormat AUTO

    /// <summary>
    /// Platform target of the generated projects. x86 by default: VFP programs are 32-bit.
    /// </summary>
    PROPERTY TargetPlatform AS TargetPlatform AUTO

	CONSTRUCTOR()

		SELF:OutputPath := ""
		SELF:ItemsPath := ""
		SELF:ConvertThisObject := TRUE
		SELF:ConvertStatement := TRUE
		SELF:ConvertStatementOnlyIfLast := TRUE
		SELF:KeepOriginal := TRUE
		SELF:NameUDF := FALSE
		SELF:RemoveSet := TRUE
		SELF:PrefixClassFile := FALSE
		SELF:Modifier := "PUBLIC"
		SELF:ItemsType := XPorterSettings.DefaultFolders
        SELF:LibInSubFolder := TRUE
        SELF:SeparateLibraryProjects := FALSE
        SELF:AddLibraryNamespace := TRUE
		SELF:IgnoreErrors := TRUE
		SELF:StoreInFolders := TRUE
        SELF:KeepFolderStructure := TRUE
		SELF:EmptyFolder := TRUE
		SELF:PrefixEvent := TRUE
        SELF:KeepFoxProEventName := TRUE
        SELF:GenerateOnlyHandledEvent := TRUE
        SELF:OutputType := ProjectType.WindowsExe // Exe by default
        SELF:AppendToSolution := FALSE // New Solution by default
        SELF:PlaceSolutionInSameDirectory := FALSE // New Solution folder by default
        SELF:SeparateLibraryProjects := TRUE // Separate ClassLibrary projects by default
        SELF:ExpandWithEndWith := FALSE
        SELF:ExpandElif := TRUE // X# has no #ELIF
        SELF:DisableFunctionIf := TRUE // X# #IF cannot call functions
        SELF:ExpandAbbreviations := TRUE // VFP accepts TRANS() for TRANSFORM(), X# does not
        SELF:HoistLocals := TRUE // VFP LOCALs are procedure-wide, X# LOCALs belong to their block
        SELF:PrefixTypeNameFields := TRUE // LOCATE FOR Type = 1: X# would bind System.Type
        SELF:FoxArraySupport := TRUE // /fox2: arr = value fills the array, as in VFP
        SELF:SolutionName := ""
        SELF:ProjectFormat := ProjectFormat.Classic
        SELF:TargetFramework := XPorterSettings.DefaultTargetFramework
        SELF:FrameworkVersion := XPorterSettings.DefaultFrameworkVersion
        SELF:XSharpReferences := XSharpReferenceMode.NuGet
        SELF:XSharpPackageVersion := ""
        SELF:SolutionFormat := SolutionFormat.Sln
        SELF:TargetPlatform := TargetPlatform.x86 // VFP programs are 32-bit
		RETURN

    /// <summary>Default <see cref="TargetFramework" /> of SDK-style projects.</summary>
    PUBLIC CONST DefaultTargetFramework := "net472" AS STRING
    /// <summary>Default <see cref="FrameworkVersion" /> of classic projects.</summary>
    PUBLIC CONST DefaultFrameworkVersion := "4.7.2" AS STRING

    /// <summary>
    /// The X# package version to write in SDK-style projects:
    /// <see cref="XSharpPackageVersion" /> when set, otherwise the version of the X# installation,
    /// otherwise "*" (with a Warning: a floating version may resolve to an older nuget.org package).
    /// </summary>
    PUBLIC METHOD ResolveXSharpPackageVersion() AS STRING
        IF !String.IsNullOrWhiteSpace( SELF:XSharpPackageVersion )
            RETURN SELF:XSharpPackageVersion:Trim()
        ENDIF
        VAR installFolder := XPorterSettings.XSharpInstallFolder
        VAR version := ""
        IF !String.IsNullOrEmpty( installFolder )
            version := XPorterSettings.FindXSharpPackageVersion( System.IO.Path.Combine( installFolder, "Nuget" ) )
        ENDIF
        IF String.IsNullOrEmpty( version )
            XPorterLogger.Instance:Warning( "ResolveXSharpPackageVersion: no XSharp.VFP package found in the X# installation; " + ;
                "using Version=""*"", which may resolve to an older package from nuget.org." )
            RETURN "*"
        ENDIF
        RETURN version

    /// <summary>
    /// Folder of the X# installation, read from the registry (the key the X# MSBuild support uses).
    /// Empty when X# is not installed.
    /// </summary>
    PUBLIC STATIC PROPERTY XSharpInstallFolder AS STRING
        GET
            TRY
                // 32-bit view: HKLM\SOFTWARE\WOW6432Node\XSharpBV\XSharp from a 64-bit process
                BEGIN USING VAR hklm := Microsoft.Win32.RegistryKey.OpenBaseKey( Microsoft.Win32.RegistryHive.LocalMachine, Microsoft.Win32.RegistryView.Registry32 )
                    BEGIN USING VAR key := hklm:OpenSubKey( "SOFTWARE\XSharpBV\XSharp" )
                        IF key != NULL
                            VAR path := key:GetValue( "XSharpPath" ) ASTYPE STRING
                            IF !String.IsNullOrEmpty( path )
                                RETURN path
                            ENDIF
                        ENDIF
                    END USING
                END USING
            CATCH e AS Exception
                XPorterLogger.Instance:Warning( "XSharpInstallFolder: cannot read the registry: " + e:Message )
            END TRY
            RETURN ""
        END GET
    END PROPERTY

    /// <summary>
    /// Highest version among the XSharp.VFP.&lt;version&gt;.nupkg files of a folder (e.g. "3.1.0").
    /// XSharp.VFP is used because it is the package that contains XSharp.VFP.UI.
    /// </summary>
    /// <param name="nugetFolder">Folder holding the X# offline packages.</param>
    /// <returns>The version as written in the file name, or an empty string if none is found.</returns>
    PUBLIC STATIC METHOD FindXSharpPackageVersion( nugetFolder AS STRING ) AS STRING
        IF String.IsNullOrEmpty( nugetFolder ) .OR. !System.IO.Directory.Exists( nugetFolder )
            RETURN ""
        ENDIF
        LOCAL best := NULL AS System.Version
        LOCAL bestText := "" AS STRING
        LOCAL prefix := "XSharp.VFP." AS STRING
        FOREACH VAR file IN System.IO.Directory.GetFiles( nugetFolder, prefix + "*.nupkg" )
            VAR text := System.IO.Path.GetFileNameWithoutExtension( file ):Substring( prefix:Length )
            // "XSharp.VFP.UI.x.nupkg" or pre-release suffixes do not parse: ignored
            IF System.Version.TryParse( text, OUT VAR current ) .AND. ( best == NULL .OR. current > best )
                best := current
                bestText := text
            ENDIF
        NEXT
        RETURN bestText

	/// <summary>
	/// Output Folder
	/// </summary>
	/// <value></value>
	PROPERTY OutputPath AS STRING AUTO

	/// <summary>
	/// Folder where are stored the VFP Items.
	/// Used as FileName when exporting
	/// </summary>
	/// <value></value>
	PROPERTY ItemsPath AS STRING AUTO

	/// <summary>
	/// Put the original code in comments when exporting
	/// </summary>
	/// <value></value>
	PROPERTY KeepOriginal AS LOGIC AUTO

	/// <summary>
	/// With User-Defined Method... Keep the Original name, or the one the XPorter has built ?
	/// When False, keep the original
	/// </summary>
	/// <value></value>
	PROPERTY NameUDF AS LOGIC AUTO

	/// <summary>
	/// Remove the "Set_" prefix, if any, in EventHandlers
	/// </summary>
	/// <value></value>
	PROPERTY RemoveSet AS LOGIC AUTO

	/// <summary>
	/// Prefix FileName with the name of the currently processed Form/Library/...
	/// </summary>
	/// <value></value>
	PROPERTY PrefixClassFile AS LOGIC AUTO

	/// <summary>
	/// Default modifier for fields : Public, Protected, Private
	/// </summary>
	/// <value></value>
	PROPERTY Modifier AS STRING AUTO

	/// <summary>
	/// Folders names (See StoreInFolders) setting.
	/// </summary>
	/// <value></value>
	PROPERTY FolderNames AS Dictionary<STRING,STRING>
		GET
			VAR FolderNames := SELF:ItemsType
			VAR names := FolderNames:Split( <CHAR>{ ';' } )
			IF names:Length != 7
				FolderNames := XPorterSettings.DefaultFolders
				names := FolderNames:Split( <CHAR>{ ';' } )
			ENDIF
			VAR Folders := Dictionary<STRING,STRING>{}
			FOREACH VAR name IN names
				VAR data := name:Split( <CHAR>{ '=' } )
				Folders:Add( data[1], data[2])
			NEXT
			RETURN Folders
		END GET
	END PROPERTY

	/// <summary>
	/// Folders names (See StoreInFolders) setting.
	/// "Forms=Forms;Libs=Libs;..."
	/// </summary>
	/// <value></value>
	PROPERTY ItemsType AS STRING AUTO



	/// <summary>
	/// Each Item type is stored in is own Folder ( Form, Menu, ... )
	/// </summary>
	/// <value></value>
	PROPERTY StoreInFolders AS LOGIC AUTO

	/// <summary>
	/// Master switch: when TRUE (default), the original VFP project folder structure
	/// (subfolder of each item, relative to the project's HomeDir) is preserved on export,
	/// and StoreInFolders/LibInSubFolder/FolderNames are ignored.
	/// When FALSE, StoreInFolders selects between "dispatch by type" and "single folder".
	/// </summary>
	/// <value></value>
	PROPERTY KeepFolderStructure AS LOGIC AUTO

	/// <summary>
	/// Empty the destination Folder before exporting
	/// </summary>
	/// <value></value>
	PROPERTY EmptyFolder AS LOGIC AUTO

	/// <summary>
	/// Indicate if Lib Files are exported in the same folder as Project files (and Form), or in a SubFolder
	/// </summary>
    PROPERTY LibInSubFolder AS LOGIC AUTO

    /// <summary>
    /// When TRUE, each VCX dependency is exported as its own .xsproj (ClassLibrary) with proper
    /// ProjectReference entries for cross-library dependencies, instead of the single monolithic
    /// ClassLibraries.xsproj. Requires LibInSubFolder to be TRUE for best results.
    /// Default is FALSE to preserve existing behaviour.
    /// </summary>
    PROPERTY SeparateLibraryProjects AS LOGIC AUTO

    /// <summary>
	/// Indicate if ClassLibrary namespace name must be added to the common Header : VFPXPorter.xh
	/// </summary>
	PROPERTY AddLibraryNamespace AS LOGIC AUTO

	/// <summary>
	/// When a Form is a member of a FormSet, VFPXPorter always shadows the inherited
	/// ThisFormSet property with a NEW override so ThisFormSet-based code can compile.
	/// By default (FALSE) that override is typed as OBJECT (late-bound, like ThisForm).
	/// When TRUE, the override is instead typed with the FormSet's real generated class
	/// name, giving compile-time checking on ThisFormSet member access.
	/// </summary>
	PROPERTY TypedThisFormSet AS LOGIC AUTO

	/// <summary>
	/// Keep trying to export
	/// </summary>
	/// <value></value>
	PROPERTY IgnoreErrors AS LOGIC AUTO

	/// <summary>
	/// Convert Statement to Method Call
	/// </summary>
	/// <value></value>
	PROPERTY ConvertStatement AS LOGIC AUTO

	/// <summary>
	/// Convert Statement only if it is the last on line
	/// </summary>
	/// <value></value>
	PROPERTY ConvertStatementOnlyIfLast AS LOGIC AUTO

	/// <summary>
	/// Apply ThisObject CodeConverter to all Methods
	/// </summary>
	PROPERTY ConvertThisObject AS LOGIC AUTO

	/// <summary>
	/// Prefix Event methods with the name of the FORM
	/// </summary>
	PROPERTY PrefixEvent AS LOGIC AUTO

	/// <summary>
	/// Keep the FoxPro Event name when generating EventHandlers
	/// </summary>
	/// <value></value>
	PROPERTY KeepFoxProEventName AS LOGIC AUTO


	/// <summary>
	/// Generate EventHandlers only for Event that appears in EventRules.json
	/// </summary>
	/// <value></value>
	PROPERTY GenerateOnlyHandledEvent AS LOGIC AUTO

	/// <summary>
	/// Expand WITH...ENDWITH blocks by replacing dotted member references with fully qualified
	/// object paths. Works around X# compiler issues with nested WITH blocks.
	/// The original WITH/ENDWITH lines are kept as comments.
	/// </summary>
	PROPERTY ExpandWithEndWith AS LOGIC AUTO

	/// <summary>
	/// Rewrite the VFP #ELIF directive, which X# does not support, as #ELSE followed by a nested #IF
	/// (and one more #ENDIF at the end of the block). In code and in the copied header files.
	/// </summary>
	PROPERTY ExpandElif AS LOGIC AUTO
	/// <summary>
	/// A #IF whose condition calls a function (VFP evaluates it when compiling, e.g. #IF "4" $ OS()) becomes #IF .F.
	/// </summary>
	PROPERTY DisableFunctionIf AS LOGIC AUTO
	/// <summary>
	/// A call to an abbreviated VFP function name (4 letters or more, e.g. TRANS() or EVAL()) is changed to the full
	/// name (TRANSFORM(), EVALUATE()) when only one VFP function starts with it.
	/// </summary>
	PROPERTY ExpandAbbreviations AS LOGIC AUTO
	/// <summary>
	/// VFP LOCALs belong to the whole procedure: a LOCAL written in a block (IF, FOR, DO WHILE...) is declared at the
	/// start of the procedure, and a name a LOCAL repeats is removed from it.
	/// </summary>
	PROPERTY HoistLocals AS LOGIC AUTO
	/// <summary>
	/// A field whose name is also the name of a type (Type, Double, Label...) used in the FOR or WHILE clause of a
	/// command gets _FIELD-> (X# would bind the type). Data\FieldTypeNames.json lists the names.
	/// </summary>
	PROPERTY PrefixTypeNameFields AS LOGIC AUTO
	/// <summary>
	/// Exported projects are compiled with /fox2 (FoxPro compatible arrays): arr = value fills the array, and
	/// Name(1,2) can be an array access, as in VFP. Costs some extra code at run time.
	/// </summary>
	PROPERTY FoxArraySupport AS LOGIC AUTO

	PRIVATE STATIC _ClassNamePrefix := String.Empty AS STRING
	/// <summary>
	/// Prefix prepended to every exported class name (form, library, FormSet sub-form, Page, ...)
	/// to avoid collisions between VFP class names and cursor aliases sharing the same name
	/// (e.g. a class and a work area both named "Customers"). Default is empty (no prefix,
	/// backward-compatible).
	/// Static (like <see cref="SuppportLib"/> and <see cref="DataFolder"/>) because classes
	/// such as <c>BaseItem</c> and <c>SCXVCXFile</c> need to read it and hold no
	/// <see cref="XPorterSettings"/> instance reference. Access class-qualified
	/// (<c>XPorterSettings.ClassNamePrefix</c>), not through an instance.
	/// </summary>
	PUBLIC STATIC PROPERTY ClassNamePrefix AS STRING
		GET
			RETURN _ClassNamePrefix
		END GET
		SET
			_ClassNamePrefix := VALUE
		END SET
	END PROPERTY

END CLASS
END NAMESPACE // VFPXPorterLib
