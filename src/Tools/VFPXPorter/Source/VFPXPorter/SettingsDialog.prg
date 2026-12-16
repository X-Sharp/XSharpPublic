USING System
USING System.Collections.Generic
USING System.ComponentModel
USING System.Data
USING System.Drawing
USING System.Text
USING System.Windows.Forms
USING System.IO
USING VFPXPorterLib

BEGIN NAMESPACE VFPXPorter
	PUBLIC PARTIAL CLASS SettingsDialog ;
        INHERIT System.Windows.Forms.Form
		PRIVATE iniSettings AS ExporterSettings

		PUBLIC CONSTRUCTOR( ini AS ExporterSettings ) STRICT //SettingsDialog
			SELF:InitializeComponent()
			SELF:iniSettings := ini
			SELF:comboProjectFormat:SelectedIndexChanged += System.EventHandler{ SELF, @comboProjectFormat_SelectedIndexChanged() }
			SELF:comboXSharpReferences:SelectedIndexChanged += System.EventHandler{ SELF, @comboProjectFormat_SelectedIndexChanged() }
			SELF:comboTargetFramework:TextChanged += System.EventHandler{ SELF, @comboProjectFormat_SelectedIndexChanged() }
			SELF:toolTipCtrl:SetToolTip( SELF:comboTargetFramework, "SDK-style projects: any target framework, written as-is (net8.0-windows for .NET 8)" )
			SELF:toolTipCtrl:SetToolTip( SELF:textFrameworkVersion, "Classic projects: TargetFrameworkVersion (e.g. 4.7.2)" )
			SELF:toolTipCtrl:SetToolTip( SELF:textXSharpPackageVersion, "Leave empty to use the version of the installed X#" )
			SELF:toolTipCtrl:SetToolTip( SELF:comboXSharpReferences, "Installed assemblies only exist for .NET Framework targets" )

			RETURN

		/// <summary>
		/// Enable the project-file controls that apply to the selected format, and show the X# package
		/// version that an empty version field resolves to.
		/// </summary>
		PRIVATE METHOD comboProjectFormat_SelectedIndexChanged(sender AS OBJECT, e AS System.EventArgs) AS VOID STRICT
			VAR isSdk := SELF:comboProjectFormat:SelectedIndex == (INT) ProjectFormat.Sdk
			SELF:comboTargetFramework:Enabled := isSdk
			SELF:comboXSharpReferences:Enabled := isSdk
			SELF:textFrameworkVersion:Enabled := !isSdk
			// The package version is used in NuGet mode, which is also the fallback for non-.NET Framework targets
			VAR usesPackage := isSdk .AND. ( SELF:comboXSharpReferences:SelectedIndex != (INT) XSharpReferenceMode.InstalledAssemblies ;
				.OR. !VSSDKProject.IsNetFrameworkTarget( SELF:comboTargetFramework:Text:Trim() ) )
			SELF:textXSharpPackageVersion:Enabled := usesPackage
			SELF:labelXSharpVersionFound:Enabled := usesPackage
			RETURN
		PRIVATE METHOD outputButton_Click(sender AS OBJECT, e AS System.EventArgs) AS VOID STRICT
			LOCAL fbd AS FolderBrowserDialog
			//
			fbd := FolderBrowserDialog{}
			fbd:RootFolder := Environment.SpecialFolder.Desktop //System.Environment.SpecialFolder.MyComputer
			fbd:SelectedPath := SELF:outputPathTextBox:Text
			fbd:ShowNewFolderButton := TRUE
			IF ( fbd:ShowDialog() == DialogResult.OK )
				SELF:outputPathTextBox:Text := fbd:SelectedPath
			ENDIF
			RETURN
		PRIVATE METHOD okButton_Click(sender AS OBJECT, e AS System.EventArgs) AS VOID STRICT
			SELF:iniSettings:Output := SELF:outputPathTextBox:Text
			SELF:iniSettings:Items := SELF:vfpPathTextBox:Text
			//SELF:iniSettings:WriteValue( "Items", "SeparateFile", SELF:checkItemAsFile:Checked )
			SELF:iniSettings:LibInSubFolder := SELF:checkLibraryAsSubFolder:Checked
			SELF:iniSettings:AddLibraryNamespace := SELF:checkAddLibraryNamespace:Checked
			SELF:iniSettings:TypedThisFormSet := SELF:checkTypedThisFormSet:Checked
			SELF:iniSettings:IgnoreErrors := SELF:checkIgnoreExportError:Checked
			SELF:iniSettings:StoreInFolders := SELF:checkStoreInFolders:Checked
			SELF:iniSettings:KeepFolderStructure := SELF:checkKeepFolderStructure:Checked
			SELF:iniSettings:EmptyFolder := SELF:checkEmptyFolder:Checked
			// SELF:iniSettings:ConvertHandlers := SELF:checkConvertHandlers:Checked
			// SELF:iniSettings:ConvertUserDef := SELF:checkConvertUserDef:Checked
			SELF:iniSettings:ConvertThisObject := SELF:checkConvertThisObject:Checked
			SELF:iniSettings:ConvertStatement := SELF:checkStatement:Checked
			SELF:iniSettings:ConvertStatementOnlyIfLast := SELF:checkStatementLast:Checked
			SELF:iniSettings:PrefixClassFile := SELF:checkPrefix:Checked
			SELF:iniSettings:KeepOriginal := SELF:checkKeepOriginal:Checked
			SELF:iniSettings:Modifier := SELF:comboModifiers:SelectedItem:ToString()
			SELF:iniSettings:NameUDF := SELF:checkNameUDF:Checked
			SELF:iniSettings:RemoveSet := SELF:checkSetEvent:Checked
			SELF:iniSettings:PrefixEvent := SELF:checkPrefixEventInForm:Checked
			SELF:iniSettings:KeepFoxProEventName := SELF:checkKeepFoxProEventName:Checked
			SELF:iniSettings:RessourcesFolder := SELF:ressourcesTextBox:Text
            SELF:iniSettings:GenerateOnlyHandledEvent := SELF:checkGenerateOnlyHandledEvent:Checked
            SELF:iniSettings:ExpandWithEndWith := SELF:checkExpandWithEndWith:Checked
            SELF:iniSettings:ExpandElif := SELF:checkExpandElif:Checked
            SELF:iniSettings:DisableFunctionIf := SELF:checkDisableFunctionIf:Checked
            SELF:iniSettings:ExpandAbbreviations := SELF:checkExpandAbbreviations:Checked
            SELF:iniSettings:HoistLocals := SELF:checkHoistLocals:Checked
            SELF:iniSettings:PrefixTypeNameFields := SELF:checkPrefixTypeNameFields:Checked
            SELF:iniSettings:FoxArraySupport := SELF:checkFoxArraySupport:Checked

            SELF:iniSettings:SeparateLibraryProjects := SELF:checkLibraryAsProject:Checked
            SELF:iniSettings:PlaceSolutionInSameDirectory := SELF:checkSlnWithProject:Checked
            SELF:iniSettings:ClassNamePrefix := SELF:classNamePrefixTextBox:Text
            // Project file format (combo indexes follow the enum values)
            SELF:iniSettings:ProjectFormat := (ProjectFormat) Math.Max( 0, SELF:comboProjectFormat:SelectedIndex )
            SELF:iniSettings:TargetFramework := IIF( String.IsNullOrWhiteSpace( SELF:comboTargetFramework:Text ), ;
                XPorterSettings.DefaultTargetFramework, SELF:comboTargetFramework:Text:Trim() )
            SELF:iniSettings:FrameworkVersion := IIF( String.IsNullOrWhiteSpace( SELF:textFrameworkVersion:Text ), ;
                XPorterSettings.DefaultFrameworkVersion, SELF:textFrameworkVersion:Text:Trim() )
            SELF:iniSettings:XSharpReferences := (XSharpReferenceMode) Math.Max( 0, SELF:comboXSharpReferences:SelectedIndex )
            SELF:iniSettings:XSharpPackageVersion := SELF:textXSharpPackageVersion:Text:Trim()
            SELF:iniSettings:SolutionFormat := (SolutionFormat) Math.Max( 0, SELF:comboSolutionFormat:SelectedIndex )
            SELF:iniSettings:TargetPlatform := (TargetPlatform) Math.Max( 0, SELF:comboTargetPlatform:SelectedIndex )
			//
			VAR defFolders := ""
			FOREACH lvi AS ListViewItem IN SELF:listFolders:Items
				defFolders += lvi:SubItems[1]:Text + "=" + lvi:SubItems[0]:Text + ";"
			NEXT
			// Remove the trailing ";"
			defFolders := defFolders:Substring( 0, defFolders:Length-1)
			SELF:iniSettings:ItemsType := defFolders
			//
			SELF:DialogResult := DialogResult.OK
			RETURN
		END METHOD


		PRIVATE METHOD SettingsDialog_Load(sender AS OBJECT, e AS System.EventArgs) AS VOID STRICT
			SELF:LoadSettings()
		END METHOD


		PROTECTED METHOD LoadSettings() AS VOID
			SELF:outputPathTextBox:Text := SELF:iniSettings:Output
			SELF:vfpPathTextBox:Text := SELF:iniSettings:Items
			SELF:ressourcesTextBox:Text := SELF:iniSettings:RessourcesFolder
            SELF:checkLibraryAsSubFolder:Checked := SELF:iniSettings:LibInSubFolder
            SELF:checkAddLibraryNamespace:Checked := SELF:iniSettings:AddLibraryNamespace
            SELF:checkTypedThisFormSet:Checked := SELF:iniSettings:TypedThisFormSet
			//SELF:checkItemAsFile:Checked := SELF:iniSettings:ReadValue( "Items", "SeparateFile", FALSE )
			SELF:checkIgnoreExportError:Checked := SELF:iniSettings:IgnoreErrors
			SELF:checkStoreInFolders:Checked := SELF:iniSettings:StoreInFolders
			SELF:checkKeepFolderStructure:Checked := SELF:iniSettings:KeepFolderStructure
			SELF:UpdateFolderStructureControlsState()
			SELF:checkEmptyFolder:Checked := SELF:iniSettings:EmptyFolder
			// SELF:checkConvertHandlers:Checked := SELF:iniSettings:ConvertHandlers
			// SELF:checkConvertUserDef:Checked := SELF:iniSettings:ConvertUserDef
			SELF:checkConvertThisObject:Checked := SELF:iniSettings:ConvertThisObject
			SELF:checkStatement:Checked := SELF:iniSettings:ConvertStatement
			SELF:checkStatementLast:Checked := SELF:iniSettings:ConvertStatementOnlyIfLast
			SELF:checkPrefix:Checked := SELF:iniSettings:PrefixClassFile
			SELF:checkKeepOriginal:Checked := SELF:iniSettings:KeepOriginal
			SELF:comboModifiers:SelectedItem := SELF:iniSettings:Modifier
			SELF:checkNameUDF:Checked := SELF:iniSettings:NameUDF
			SELF:checkSetEvent:Checked := SELF:iniSettings:RemoveSet
			SELF:checkPrefixEventInForm:Checked := SELF:iniSettings:PrefixEvent
			SELF:checkKeepFoxProEventName:Checked := SELF:iniSettings:KeepFoxProEventName
            SELF:checkGenerateOnlyHandledEvent:Checked := SELF:iniSettings:GenerateOnlyHandledEvent
            SELF:checkExpandWithEndWith:Checked := SELF:iniSettings:ExpandWithEndWith
            SELF:checkExpandElif:Checked := SELF:iniSettings:ExpandElif
            SELF:checkDisableFunctionIf:Checked := SELF:iniSettings:DisableFunctionIf
            SELF:checkExpandAbbreviations:Checked := SELF:iniSettings:ExpandAbbreviations
            SELF:checkHoistLocals:Checked := SELF:iniSettings:HoistLocals
            SELF:checkPrefixTypeNameFields:Checked := SELF:iniSettings:PrefixTypeNameFields
            SELF:checkFoxArraySupport:Checked := SELF:iniSettings:FoxArraySupport

            SELF:checkLibraryAsProject:Checked := SELF:iniSettings:SeparateLibraryProjects
            SELF:checkSlnWithProject:Checked := SELF:iniSettings:PlaceSolutionInSameDirectory
            SELF:classNamePrefixTextBox:Text := SELF:iniSettings:ClassNamePrefix
            // Project file format
            SELF:comboProjectFormat:SelectedIndex := (INT) SELF:iniSettings:ProjectFormat
            SELF:comboTargetFramework:Text := SELF:iniSettings:TargetFramework
            SELF:textFrameworkVersion:Text := SELF:iniSettings:FrameworkVersion
            SELF:comboXSharpReferences:SelectedIndex := (INT) SELF:iniSettings:XSharpReferences
            SELF:textXSharpPackageVersion:Text := SELF:iniSettings:XSharpPackageVersion
            SELF:comboSolutionFormat:SelectedIndex := (INT) SELF:iniSettings:SolutionFormat
            SELF:comboTargetPlatform:SelectedIndex := (INT) SELF:iniSettings:TargetPlatform
            VAR installFolder := XPorterSettings.XSharpInstallFolder
            VAR installed := IIF( String.IsNullOrEmpty( installFolder ), "", ;
                XPorterSettings.FindXSharpPackageVersion( System.IO.Path.Combine( installFolder, "Nuget" ) ) )
            SELF:labelXSharpVersionFound:Text := IIF( String.IsNullOrEmpty( installed ), ;
                "Empty version = * (X# installation not found)", "Empty version = installed X# (" + installed + ")" )
            SELF:comboProjectFormat_SelectedIndexChanged( SELF, EventArgs.Empty )
			// Fill Folders Name
			// The order is : "Forms,Libs,Menus,Code,Databases,FreeTables,Others"
			VAR defFolders := SELF:iniSettings:DefaultFolders
			VAR folderNames := SELF:iniSettings:ItemsType
			VAR names := folderNames:Split( <CHAR>{ ';' } )
			IF names:Length != 7
				folderNames := defFolders
				names := folderNames:Split( <CHAR>{ ';' } )
			ENDIF
			FOREACH VAR name IN names
				VAR data := name:Split( <CHAR>{ '=' } )
				VAR lvi := ListViewItem{ data[2] }
				lvi:SubItems:Add( data[1])
				SELF:listFolders:Items:Add( lvi )
			NEXT

			RETURN

		END METHOD


		PRIVATE METHOD vfpButton_Click(sender AS OBJECT, e AS System.EventArgs) AS VOID STRICT
			LOCAL fbd AS FolderBrowserDialog
			//
			fbd := FolderBrowserDialog{}
			fbd:RootFolder := Environment.SpecialFolder.Desktop //System.Environment.SpecialFolder.MyComputer
			fbd:SelectedPath := SELF:vfpPathTextBox:Text
			fbd:ShowNewFolderButton := TRUE
			IF ( fbd:ShowDialog() == DialogResult.OK )
				SELF:vfpPathTextBox:Text := fbd:SelectedPath
			ENDIF
			RETURN
		PRIVATE METHOD cancelButton1_Click(sender AS OBJECT, e AS System.EventArgs) AS VOID STRICT
			SELF:DialogResult := DialogResult.Cancel
			RETURN
		PRIVATE METHOD itemsButton_Click(sender AS OBJECT, e AS System.EventArgs) AS VOID STRICT
			IF SELF:itemsButton:Text == "<<"
				SELF:listFolders:Visible := FALSE
				SELF:itemsButton:Text := ">>"
				RETURN
			ENDIF
			// Show the itemsType List
			SELF:listFolders:Visible := TRUE
			SELF:itemsButton:Text := "<<"
			RETURN
		PRIVATE METHOD checkConvertHandlers_CheckedChanged(sender AS System.Object, e AS System.EventArgs) AS VOID STRICT
			// IF SELF:checkConvertHandlers:Checked
				// SELF:checkConvertThisObject.Checked := false
			// ENDIf
			RETURN
		PRIVATE METHOD checkConvertThisObject_CheckedChanged(sender AS System.Object, e AS System.EventArgs) AS VOID STRICT
			// if SELF:checkConvertThisObject.Checked
				// SELF:checkConvertHandlers:Checked := false
				// self:checkConvertUserDef:Checked := false
			// ENDIf
			RETURN
		PRIVATE METHOD checkConvertUserDef_CheckedChanged(sender AS System.Object, e AS System.EventArgs) AS VOID STRICT
			// IF SELF:checkConvertUserDef:Checked
				// SELF:checkConvertThisObject.Checked := false
			// ENDIf
			RETURN
		PRIVATE METHOD editButton_Click(sender AS System.Object, e AS System.EventArgs) AS VOID STRICT
			VAR statementsFile := Path.Combine( Path.GetDirectoryName( Application.ExecutablePath ), XPorterSettings.StatementsFile )
			System.Diagnostics.Process.Start( "notepad.exe", statementsFile )
			RETURN
		END METHOD
		PRIVATE METHOD buttonReset_Click(sender AS System.Object, e AS System.EventArgs) AS VOID STRICT
			IF MessageBox.Show( "Are you sure ?", "Reset Settings", MessageBoxButtons.YesNo, MessageBoxIcon.Warning ) == DialogResult.Yes
				SELF:iniSettings:Reset()
				SELF:LoadSettings()
                SELF:iniSettings:ResetWarning()
			ENDIF
			RETURN
		END METHOD
		PRIVATE METHOD buttonFolder_Click(sender AS System.Object, e AS System.EventArgs) AS VOID STRICT
			VAR outputPath := Path.GetDirectoryName( SELF:iniSettings:FullPath )
			System.Diagnostics.Process.Start( "explorer.exe", outputPath )
			RETURN
		END METHOD
		PRIVATE METHOD ressourcesButton_Click(sender AS System.Object, e AS System.EventArgs) AS VOID STRICT
			LOCAL fbd AS FolderBrowserDialog
			//
			fbd := FolderBrowserDialog{}
			//fbd:RootFolder := Environment.SpecialFolder.Desktop
			fbd:SelectedPath := SELF:ressourcesTextBox:Text
			fbd:ShowNewFolderButton := TRUE
			IF ( fbd:ShowDialog() == DialogResult.OK )
				SELF:ressourcesTextBox:Text := fbd:SelectedPath

			ENDIF
			RETURN
		END METHOD
PRIVATE METHOD checkKeepFoxProEventName_CheckedChanged(sender AS System.Object, e AS System.EventArgs) AS VOID STRICT
			RETURN
		END METHOD
		PRIVATE METHOD checkKeepFolderStructure_Click(sender AS System.Object, e AS System.EventArgs) AS VOID STRICT
			SELF:UpdateFolderStructureControlsState()
			RETURN
		END METHOD
		// StoreInFolders/LibInSubFolder/the folder-name editor are only meaningful when
		// the original VFP folder structure is NOT being preserved.
		PRIVATE METHOD UpdateFolderStructureControlsState() AS VOID
			VAR enableSubOptions := !SELF:checkKeepFolderStructure:Checked
			SELF:checkStoreInFolders:Enabled := enableSubOptions
			SELF:checkLibraryAsSubFolder:Enabled := enableSubOptions
			SELF:itemsButton:Enabled := enableSubOptions
			IF !enableSubOptions
				SELF:listFolders:Visible := FALSE
				SELF:itemsButton:Text := ">>"
			ENDIF
            RETURN

	END CLASS
END NAMESPACE
