// ExporterSettings.prg
// Created by    : fabri
// Creation Date : 7/18/2022 4:05:50 PM
// Created for   :
// WorkStation   : FABXPS


USING System
USING System.Collections.Generic
USING System.Text
USING System.IO
USING System.Windows.Forms
USING VFPXPorterLib

BEGIN NAMESPACE VFPXPorter

	/// <summary>
	/// The ExporterSettings class.
	/// </summary>
	CLASS ExporterSettings
		PRIVATE fileName AS STRING
		PRIVATE iniSettings AS FabIniFileAsJSON

		CONSTRUCTOR( fullPath AS STRING )
			SELF:fileName := fullPath
			SELF:iniSettings := FabIniFileAsJSON{ SELF:fileName }
			RETURN

		/// <summary>
		/// Builds a memory-only instance, seeded from an existing <see cref="XPorterSettings"/>
		/// snapshot. Nothing is read from or written to disk : any change made through this
		/// instance (e.g. via SettingsDialog) is scoped to the caller and lost once discarded.
		/// </summary>
		CONSTRUCTOR( source AS XPorterSettings )
			SELF:fileName := ""
			SELF:iniSettings := FabIniFileAsJSON{}
			SELF:Output := source:OutputPath
			SELF:Items := source:ItemsPath
			SELF:ItemsType := source:ItemsType
			SELF:ConvertThisObject := source:ConvertThisObject
			SELF:ConvertStatement := source:ConvertStatement
			SELF:ConvertStatementOnlyIfLast := source:ConvertStatementOnlyIfLast
			SELF:KeepOriginal := source:KeepOriginal
			SELF:NameUDF := source:NameUDF
			SELF:RemoveSet := source:RemoveSet
			SELF:PrefixEvent := source:PrefixEvent
			SELF:KeepFoxProEventName := source:KeepFoxProEventName
			SELF:GenerateOnlyHandledEvent := source:GenerateOnlyHandledEvent
			SELF:PrefixClassFile := source:PrefixClassFile
			SELF:Modifier := source:Modifier
			SELF:LibInSubFolder := source:LibInSubFolder
			SELF:PlaceSolutionInSameDirectory := source:PlaceSolutionInSameDirectory
			SELF:SeparateLibraryProjects := source:SeparateLibraryProjects
			SELF:AddLibraryNamespace := source:AddLibraryNamespace
			SELF:TypedThisFormSet := source:TypedThisFormSet
			SELF:IgnoreErrors := source:IgnoreErrors
			SELF:StoreInFolders := source:StoreInFolders
			SELF:KeepFolderStructure := source:KeepFolderStructure
			SELF:EmptyFolder := source:EmptyFolder
			SELF:ExpandWithEndWith := source:ExpandWithEndWith
			SELF:ExpandElif := source:ExpandElif
			SELF:DisableFunctionIf := source:DisableFunctionIf
			SELF:ExpandAbbreviations := source:ExpandAbbreviations
			SELF:HoistLocals := source:HoistLocals
			SELF:PrefixTypeNameFields := source:PrefixTypeNameFields
			SELF:FoxArraySupport := source:FoxArraySupport
			SELF:ProjectFormat := source:ProjectFormat
			SELF:TargetFramework := source:TargetFramework
			SELF:FrameworkVersion := source:FrameworkVersion
			SELF:XSharpReferences := source:XSharpReferences
			SELF:XSharpPackageVersion := source:XSharpPackageVersion
			SELF:SolutionFormat := source:SolutionFormat
			SELF:TargetPlatform := source:TargetPlatform
			SELF:ClassNamePrefix := XPorterSettings.ClassNamePrefix
			SELF:RessourcesFolder := XPorterSettings.DataFolder
			RETURN

		PROPERTY FullPath AS STRING GET SELF:fileName

		METHOD Reset() AS VOID
			SELF:iniSettings:Reset()
		END METHOD

        METHOD ResetWarning() AS VOID
            SELF:iniSettings:ReadValue( "Startup", "Warning", TRUE )

		PROPERTY Warning AS LOGIC GET SELF:iniSettings:ReadValue( "Startup", "Warning", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Startup", "Warning", VALUE )

		PROPERTY Output AS STRING GET SELF:iniSettings:ReadValue( "Folders", "Output" ) ;
			SET SELF:iniSettings:WriteValue( "Folders", "Output", VALUE )

		PROPERTY Items AS STRING GET SELF:iniSettings:ReadValue( "Folders", "Items" ) ;
			SET SELF:iniSettings:WriteValue( "Folders", "Items", VALUE )

		// PROPERTY ConvertHandlers AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "ConvertHandlers", FALSE ) ;
			// SET SELF:iniSettings:WriteValue( "Items", "ConvertHandlers", VALUE )
		// PROPERTY ConvertUserDef AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "ConvertUserDef", FALSE ) ;
			// SET SELF:iniSettings:WriteValue( "Items", "ConvertUserDef", VALUE )
		PROPERTY ConvertThisObject AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "ConvertThisObject", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "ConvertThisObject", VALUE )
		PROPERTY ConvertStatement AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "ConvertStatement", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "ConvertStatement", VALUE )
		PROPERTY ConvertStatementOnlyIfLast AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "ConvertStatementOnlyIfLast", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "ConvertStatementOnlyIfLast", VALUE )
		PROPERTY KeepOriginal AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "KeepOriginal", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "KeepOriginal", VALUE )
		PROPERTY NameUDF AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "NameUDF", FALSE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "NameUDF", VALUE )
		PROPERTY RemoveSet AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "RemoveSet", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "RemoveSet", VALUE )
		PROPERTY PrefixEvent AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "PrefixEvent", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "PrefixEvent", VALUE )
		PROPERTY KeepFoxProEventName AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "KeepFoxProEventName", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "KeepFoxProEventName", VALUE )
		PROPERTY GenerateOnlyHandledEvent AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "GenerateOnlyHandledEvent", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "GenerateOnlyHandledEvent", VALUE )

		PROPERTY PrefixClassFile AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "PrefixClassFile", false ) ;
			SET SELF:iniSettings:WriteValue( "Items", "PrefixClassFile", VALUE )

		PROPERTY Modifier AS STRING GET SELF:iniSettings:ReadValue( "Items", "Modifier", "PUBLIC" ) ;
			SET SELF:iniSettings:WriteValue( "Items", "Modifier", VALUE )

		PROPERTY ItemsType AS STRING GET SELF:iniSettings:ReadValue( "Folders", "ItemsType", self:DefaultFolders ) ;
			SET SELF:iniSettings:WriteValue( "Folders", "ItemsType", VALUE )

		PROPERTY DefaultFolders AS STRING GET XPorterSettings.DefaultFolders

		PROPERTY LibInSubFolder AS LOGIC GET SELF:iniSettings:ReadValue( "Project", "LibInSubFolder", TRUE ) ;
            SET SELF:iniSettings:WriteValue( "Project", "LibInSubFolder", VALUE )

    	PROPERTY PlaceSolutionInSameDirectory AS LOGIC GET SELF:iniSettings:ReadValue( "Project", "PlaceSolutionInSameDirectory", FALSE ) ;
            SET SELF:iniSettings:WriteValue( "Project", "PlaceSolutionInSameDirectory", VALUE )

        PROPERTY SeparateLibraryProjects AS LOGIC GET SELF:iniSettings:ReadValue( "Project", "SeparateLibraryProjects", TRUE ) ;
            SET SELF:iniSettings:WriteValue( "Project", "SeparateLibraryProjects", VALUE )

        PROPERTY AddLibraryNamespace AS LOGIC GET SELF:iniSettings:ReadValue( "Project", "AddLibraryNamespace", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Project", "AddLibraryNamespace", VALUE )

		PROPERTY TypedThisFormSet AS LOGIC GET SELF:iniSettings:ReadValue( "Project", "TypedThisFormSet", FALSE ) ;
			SET SELF:iniSettings:WriteValue( "Project", "TypedThisFormSet", VALUE )
		PROPERTY IgnoreErrors AS LOGIC GET SELF:iniSettings:ReadValue( "Project", "IgnoreErrors", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Project", "IgnoreErrors", VALUE )
		PROPERTY StoreInFolders AS LOGIC GET SELF:iniSettings:ReadValue( "Project", "StoreInFolders", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Project", "StoreInFolders", VALUE )
		PROPERTY KeepFolderStructure AS LOGIC GET SELF:iniSettings:ReadValue( "Project", "KeepFolderStructure", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Project", "KeepFolderStructure", VALUE )
		PROPERTY EmptyFolder AS LOGIC GET SELF:iniSettings:ReadValue( "Project", "EmptyFolder", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Project", "EmptyFolder", VALUE )

		PROPERTY ExpandWithEndWith AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "ExpandWithEndWith", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "ExpandWithEndWith", VALUE )

		PROPERTY ExpandElif AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "ExpandElif", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "ExpandElif", VALUE )

		PROPERTY DisableFunctionIf AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "DisableFunctionIf", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "DisableFunctionIf", VALUE )

		PROPERTY ExpandAbbreviations AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "ExpandAbbreviations", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "ExpandAbbreviations", VALUE )

		PROPERTY HoistLocals AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "HoistLocals", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "HoistLocals", VALUE )

		PROPERTY PrefixTypeNameFields AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "PrefixTypeNameFields", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "PrefixTypeNameFields", VALUE )

		PROPERTY FoxArraySupport AS LOGIC GET SELF:iniSettings:ReadValue( "Items", "FoxArraySupport", TRUE ) ;
			SET SELF:iniSettings:WriteValue( "Items", "FoxArraySupport", VALUE )

		// ── Project file format (stored as names, so the settings file stays readable) ──
		PROPERTY ProjectFormat AS ProjectFormat ;
			GET ParseEnum<ProjectFormat>( SELF:iniSettings:ReadValue( "Project", "ProjectFormat", "Classic" ), ProjectFormat.Classic ) ;
			SET SELF:iniSettings:WriteValue( "Project", "ProjectFormat", VALUE:ToString() )
		PROPERTY TargetFramework AS STRING GET SELF:iniSettings:ReadValue( "Project", "TargetFramework", XPorterSettings.DefaultTargetFramework ) ;
			SET SELF:iniSettings:WriteValue( "Project", "TargetFramework", VALUE )
		PROPERTY FrameworkVersion AS STRING GET SELF:iniSettings:ReadValue( "Project", "FrameworkVersion", XPorterSettings.DefaultFrameworkVersion ) ;
			SET SELF:iniSettings:WriteValue( "Project", "FrameworkVersion", VALUE )
		PROPERTY XSharpReferences AS XSharpReferenceMode ;
			GET ParseEnum<XSharpReferenceMode>( SELF:iniSettings:ReadValue( "Project", "XSharpReferences", "NuGet" ), XSharpReferenceMode.NuGet ) ;
			SET SELF:iniSettings:WriteValue( "Project", "XSharpReferences", VALUE:ToString() )
		/// <summary>Empty = version of the X# installation.</summary>
		PROPERTY XSharpPackageVersion AS STRING GET SELF:iniSettings:ReadValue( "Project", "XSharpPackageVersion", "" ) ;
			SET SELF:iniSettings:WriteValue( "Project", "XSharpPackageVersion", VALUE )
		PROPERTY SolutionFormat AS SolutionFormat ;
			GET ParseEnum<SolutionFormat>( SELF:iniSettings:ReadValue( "Project", "SolutionFormat", "Sln" ), SolutionFormat.Sln ) ;
			SET SELF:iniSettings:WriteValue( "Project", "SolutionFormat", VALUE:ToString() )
		/// <summary>x86 by default: VFP programs are 32-bit.</summary>
		PROPERTY TargetPlatform AS TargetPlatform ;
			GET ParseEnum<TargetPlatform>( SELF:iniSettings:ReadValue( "Project", "TargetPlatform", "x86" ), TargetPlatform.x86 ) ;
			SET SELF:iniSettings:WriteValue( "Project", "TargetPlatform", VALUE:ToString() )

		// Enum stored by name; an unknown or empty value gives the default
		PRIVATE STATIC METHOD ParseEnum<T>( text AS STRING, defValue AS T ) AS T WHERE T IS STRUCT
			IF !String.IsNullOrEmpty( text ) .AND. Enum.TryParse<T>( text, TRUE, OUT VAR result ) .AND. Enum.IsDefined( TYPEOF(T), result )
				RETURN result
			ENDIF
			RETURN defValue

		PROPERTY ClassNamePrefix AS STRING GET SELF:iniSettings:ReadValue( "Items", "ClassNamePrefix", "" ) ;
			SET SELF:iniSettings:WriteValue( "Items", "ClassNamePrefix", VALUE )

		PROPERTY RessourcesFolder AS STRING GET SELF:iniSettings:ReadValue( "Folders", "Ressources", Path.Combine(Path.GetDirectoryName( Application.ExecutablePath ),XPorterSettings.DataFolder) ) ;
			SET SELF:iniSettings:WriteValue( "Folders", "Ressources", VALUE )

		METHOD ToXPorterSettings() AS XPorterSettings
			LOCAL settings AS XPorterSettings
			//
			settings := XPorterSettings{}
			settings:ConvertStatement := SELF:ConvertStatement
			settings:ConvertStatementOnlyIfLast := SELF:ConvertStatementOnlyIfLast
			settings:ConvertThisObject := SELF:ConvertThisObject
			settings:EmptyFolder	:= SELF:EmptyFolder
			settings:IgnoreErrors	:= SELF:IgnoreErrors
			settings:ItemsPath		:= SELF:Items
			settings:ItemsType		:= SELF:ItemsType
			settings:KeepOriginal	:= SELF:KeepOriginal
            settings:LibInSubFolder	:= SELF:LibInSubFolder
            settings:AddLibraryNamespace := SELF:AddLibraryNamespace
            settings:TypedThisFormSet := SELF:TypedThisFormSet
			settings:Modifier		:= SELF:Modifier
			settings:NameUDF		:= SELF:NameUDF
			settings:OutputPath		:= SELF:Output
			settings:PrefixClassFile:= SELF:PrefixClassFile
			settings:RemoveSet		:= SELF:RemoveSet
			settings:StoreInFolders	:= SELF:StoreInFolders
			settings:KeepFolderStructure := SELF:KeepFolderStructure
			settings:PrefixEvent	:= SELF:PrefixEvent
			settings:KeepFoxProEventName := SELF:KeepFoxProEventName
            settings:GenerateOnlyHandledEvent := SELF:GenerateOnlyHandledEvent

            settings:SeparateLibraryProjects := SELF:SeparateLibraryProjects
            settings:PlaceSolutionInSameDirectory := SELF:PlaceSolutionInSameDirectory
            settings:ExpandWithEndWith := SELF:ExpandWithEndWith
            settings:ExpandElif := SELF:ExpandElif
            settings:DisableFunctionIf := SELF:DisableFunctionIf
            settings:ExpandAbbreviations := SELF:ExpandAbbreviations
            settings:HoistLocals := SELF:HoistLocals
            settings:PrefixTypeNameFields := SELF:PrefixTypeNameFields
            settings:FoxArraySupport := SELF:FoxArraySupport

            settings:ProjectFormat := SELF:ProjectFormat
            settings:TargetFramework := SELF:TargetFramework
            settings:FrameworkVersion := SELF:FrameworkVersion
            settings:XSharpReferences := SELF:XSharpReferences
            settings:XSharpPackageVersion := SELF:XSharpPackageVersion
            settings:SolutionFormat := SELF:SolutionFormat
            settings:TargetPlatform := SELF:TargetPlatform

            XPorterSettings.ClassNamePrefix := SELF:ClassNamePrefix
			//
			XPorterSettings.DataFolder := SELF:RessourcesFolder
			//
			RETURN settings

	END CLASS
END NAMESPACE // VFPXPorter
