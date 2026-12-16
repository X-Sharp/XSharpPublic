USING System
USING System.Collections.Generic
USING System.Linq
USING System.Text
USING System.IO
USING VFPXPorterLib

BEGIN NAMESPACE FabVFPXPorterCmd

	FUNCTION Start( args AS STRING[] ) AS INT STRICT
		Console.WriteLine("VFPXPorter")
		//
		IF args:Length == 0
			Usage()
			RETURN 1
		ENDIF
		//
		VAR inputList      := List<STRING>{}
		LOCAL pjxFile      := "" AS STRING
		LOCAL outputFolder := "" AS STRING
		LOCAL logFile      := NULL AS STRING
		LOCAL doBackup     := FALSE AS LOGIC
		LOCAL hasError     := FALSE AS LOGIC
		VAR settings       := XPorterSettings{}
		//
		FOREACH VAR arg IN args
			IF arg:StartsWith("-f:", StringComparison.InvariantCultureIgnoreCase)
				inputList:Add(StripQuotes(arg:Substring(3)))
			ELSEIF arg:StartsWith("-p:", StringComparison.InvariantCultureIgnoreCase)
				pjxFile := StripQuotes(arg:Substring(3))
			ELSEIF arg:StartsWith("-o:", StringComparison.InvariantCultureIgnoreCase)
				outputFolder := StripQuotes(arg:Substring(3))
			ELSEIF arg:StartsWith("-l:", StringComparison.InvariantCultureIgnoreCase)
				logFile := StripQuotes(arg:Substring(3))
			ELSEIF arg:StartsWith("-dataFolder:", StringComparison.InvariantCultureIgnoreCase)
				XPorterSettings.DataFolder := StripQuotes(arg:Substring(12))
			ELSEIF arg:StartsWith("-folderNames:", StringComparison.InvariantCultureIgnoreCase)
				settings:ItemsType := StripQuotes(arg:Substring(13))
			ELSEIF arg:StartsWith("-outputType:", StringComparison.InvariantCultureIgnoreCase)
				VAR typeName := StripQuotes(arg:Substring(12))
				IF !Enum.TryParse<ProjectType>(typeName, TRUE, OUT VAR pt)
					Console.ForegroundColor := ConsoleColor.Yellow
					Console.WriteLine("Warning: unknown -outputType value '" + typeName + "' — using default WindowsExe.")
					Console.ResetColor()
				ELSE
					settings:OutputType := pt
				ENDIF
			ELSEIF arg:StartsWith("-modifier:", StringComparison.InvariantCultureIgnoreCase)
				settings:Modifier := StripQuotes(arg:Substring(10)):ToUpperInvariant()
			ELSEIF arg:StartsWith("-classNamePrefix:", StringComparison.InvariantCultureIgnoreCase)
				XPorterSettings.ClassNamePrefix := StripQuotes(arg:Substring(17))
			ELSEIF String.Compare(arg, "-b", TRUE) == 0
				doBackup := TRUE
			// ── KeepOriginal ──────────────────────────────────────────────
			ELSEIF String.Compare(arg, "-keepOriginal", TRUE) == 0
				settings:KeepOriginal := TRUE
			ELSEIF String.Compare(arg, "-noKeepOriginal", TRUE) == 0
				settings:KeepOriginal := FALSE
			// ── StoreInFolders ────────────────────────────────────────────
			ELSEIF String.Compare(arg, "-storeInFolders", TRUE) == 0
				settings:StoreInFolders := TRUE
			ELSEIF String.Compare(arg, "-noStoreInFolders", TRUE) == 0
				settings:StoreInFolders := FALSE
			// ── KeepFolderStructure ───────────────────────────────────────
			ELSEIF String.Compare(arg, "-keepFolderStructure", TRUE) == 0
				settings:KeepFolderStructure := TRUE
			ELSEIF String.Compare(arg, "-noKeepFolderStructure", TRUE) == 0
				settings:KeepFolderStructure := FALSE
			// ── EmptyFolder ───────────────────────────────────────────────
			ELSEIF String.Compare(arg, "-emptyFolder", TRUE) == 0
				settings:EmptyFolder := TRUE
			ELSEIF String.Compare(arg, "-noEmptyFolder", TRUE) == 0
				settings:EmptyFolder := FALSE
			// ── LibInSubFolder ────────────────────────────────────────────
			ELSEIF String.Compare(arg, "-libInSubFolder", TRUE) == 0
				settings:LibInSubFolder := TRUE
			ELSEIF String.Compare(arg, "-noLibInSubFolder", TRUE) == 0
				settings:LibInSubFolder := FALSE
			// ── SeparateLibraryProjects ───────────────────────────────────
			ELSEIF String.Compare(arg, "-separateLibraryProjects", TRUE) == 0
				settings:SeparateLibraryProjects := TRUE
			ELSEIF String.Compare(arg, "-noSeparateLibraryProjects", TRUE) == 0
				settings:SeparateLibraryProjects := FALSE
			// ── AddLibraryNamespace ───────────────────────────────────────
			ELSEIF String.Compare(arg, "-addLibraryNamespace", TRUE) == 0
				settings:AddLibraryNamespace := TRUE
			ELSEIF String.Compare(arg, "-noAddLibraryNamespace", TRUE) == 0
				settings:AddLibraryNamespace := FALSE
			// ── TypedThisFormSet ──────────────────────────────────────────
			ELSEIF String.Compare(arg, "-typedThisFormSet", TRUE) == 0
				settings:TypedThisFormSet := TRUE
			ELSEIF String.Compare(arg, "-noTypedThisFormSet", TRUE) == 0
				settings:TypedThisFormSet := FALSE
			// ── IgnoreErrors ──────────────────────────────────────────────
			ELSEIF String.Compare(arg, "-ignoreErrors", TRUE) == 0
				settings:IgnoreErrors := TRUE
			ELSEIF String.Compare(arg, "-noIgnoreErrors", TRUE) == 0
				settings:IgnoreErrors := FALSE
			// ── PrefixClassFile ───────────────────────────────────────────
			ELSEIF String.Compare(arg, "-prefixClassFile", TRUE) == 0
				settings:PrefixClassFile := TRUE
			ELSEIF String.Compare(arg, "-noPrefixClassFile", TRUE) == 0
				settings:PrefixClassFile := FALSE
			// ── PrefixEvent ───────────────────────────────────────────────
			ELSEIF String.Compare(arg, "-prefixEvent", TRUE) == 0
				settings:PrefixEvent := TRUE
			ELSEIF String.Compare(arg, "-noPrefixEvent", TRUE) == 0
				settings:PrefixEvent := FALSE
			// ── KeepFoxProEventName ───────────────────────────────────────
			ELSEIF String.Compare(arg, "-keepFoxProEventName", TRUE) == 0
				settings:KeepFoxProEventName := TRUE
			ELSEIF String.Compare(arg, "-noKeepFoxProEventName", TRUE) == 0
				settings:KeepFoxProEventName := FALSE
			// ── GenerateOnlyHandledEvent ──────────────────────────────────
			ELSEIF String.Compare(arg, "-generateOnlyHandledEvent", TRUE) == 0
				settings:GenerateOnlyHandledEvent := TRUE
			ELSEIF String.Compare(arg, "-noGenerateOnlyHandledEvent", TRUE) == 0
				settings:GenerateOnlyHandledEvent := FALSE
			// ── ConvertThisObject ─────────────────────────────────────────
			ELSEIF String.Compare(arg, "-convertThisObject", TRUE) == 0
				settings:ConvertThisObject := TRUE
			ELSEIF String.Compare(arg, "-noConvertThisObject", TRUE) == 0
				settings:ConvertThisObject := FALSE
			// ── ConvertStatement ──────────────────────────────────────────
			ELSEIF String.Compare(arg, "-convertStatement", TRUE) == 0
				settings:ConvertStatement := TRUE
			ELSEIF String.Compare(arg, "-noConvertStatement", TRUE) == 0
				settings:ConvertStatement := FALSE
			// ── ConvertStatementOnlyIfLast ────────────────────────────────
			ELSEIF String.Compare(arg, "-convertStatementOnlyIfLast", TRUE) == 0
				settings:ConvertStatementOnlyIfLast := TRUE
			ELSEIF String.Compare(arg, "-noConvertStatementOnlyIfLast", TRUE) == 0
				settings:ConvertStatementOnlyIfLast := FALSE
			// ── NameUDF ───────────────────────────────────────────────────
			ELSEIF String.Compare(arg, "-nameUDF", TRUE) == 0
				settings:NameUDF := TRUE
			ELSEIF String.Compare(arg, "-noNameUDF", TRUE) == 0
				settings:NameUDF := FALSE
			// ── RemoveSet ─────────────────────────────────────────────────
			ELSEIF String.Compare(arg, "-removeSet", TRUE) == 0
				settings:RemoveSet := TRUE
			ELSEIF String.Compare(arg, "-noRemoveSet", TRUE) == 0
				settings:RemoveSet := FALSE
			// ── ExpandWithEndWith ─────────────────────────────────────────
			ELSEIF String.Compare(arg, "-expandWithEndWith", TRUE) == 0
				settings:ExpandWithEndWith := TRUE
			ELSEIF String.Compare(arg, "-noExpandWithEndWith", TRUE) == 0
				settings:ExpandWithEndWith := FALSE
			// ── ExpandElif ────────────────────────────────────────────────
			ELSEIF String.Compare(arg, "-expandElif", TRUE) == 0
				settings:ExpandElif := TRUE
			ELSEIF String.Compare(arg, "-noExpandElif", TRUE) == 0
				settings:ExpandElif := FALSE
			// ── DisableFunctionIf ─────────────────────────────────────────
			ELSEIF String.Compare(arg, "-disableFunctionIf", TRUE) == 0
				settings:DisableFunctionIf := TRUE
			ELSEIF String.Compare(arg, "-noDisableFunctionIf", TRUE) == 0
				settings:DisableFunctionIf := FALSE
			// ── ExpandAbbreviations ─────────────────────────────────────
			ELSEIF String.Compare(arg, "-expandAbbreviations", TRUE) == 0
				settings:ExpandAbbreviations := TRUE
			ELSEIF String.Compare(arg, "-noExpandAbbreviations", TRUE) == 0
				settings:ExpandAbbreviations := FALSE
			// ── HoistLocals ─────────────────────────────────────────────
			ELSEIF String.Compare(arg, "-hoistLocals", TRUE) == 0
				settings:HoistLocals := TRUE
			ELSEIF String.Compare(arg, "-noHoistLocals", TRUE) == 0
				settings:HoistLocals := FALSE
			// ── PrefixTypeNameFields ─────────────────────────────────────
			ELSEIF String.Compare(arg, "-prefixTypeNameFields", TRUE) == 0
				settings:PrefixTypeNameFields := TRUE
			ELSEIF String.Compare(arg, "-noPrefixTypeNameFields", TRUE) == 0
				settings:PrefixTypeNameFields := FALSE
			// ── FoxArraySupport (/fox2) ──────────────────────────────────
			ELSEIF String.Compare(arg, "-foxArraySupport", TRUE) == 0
				settings:FoxArraySupport := TRUE
			ELSEIF String.Compare(arg, "-noFoxArraySupport", TRUE) == 0
				settings:FoxArraySupport := FALSE
			// ── Project file format ───────────────────────────────────────
			ELSEIF arg:StartsWith("-projectFormat:", StringComparison.InvariantCultureIgnoreCase)
				VAR value := StripQuotes(arg:Substring(15))
				IF Enum.TryParse<ProjectFormat>(value, TRUE, OUT VAR pf) .AND. Enum.IsDefined(TYPEOF(ProjectFormat), pf)
					settings:ProjectFormat := pf
				ELSE
					WarnBadValue("-projectFormat", value, "Classic | Sdk", settings:ProjectFormat:ToString())
				ENDIF
			ELSEIF arg:StartsWith("-targetFramework:", StringComparison.InvariantCultureIgnoreCase)
				VAR value := StripQuotes(arg:Substring(17)):Trim()
				IF value:Length > 0
					settings:TargetFramework := value
				ELSE
					WarnBadValue("-targetFramework", value, "a target framework, e.g. net472 or net8.0-windows", settings:TargetFramework)
				ENDIF
			ELSEIF arg:StartsWith("-frameworkVersion:", StringComparison.InvariantCultureIgnoreCase)
				VAR value := StripQuotes(arg:Substring(18)):Trim()
				IF value:Length > 0
					settings:FrameworkVersion := value
				ELSE
					WarnBadValue("-frameworkVersion", value, "a .NET Framework version, e.g. 4.7.2", settings:FrameworkVersion)
				ENDIF
			ELSEIF arg:StartsWith("-xsharpReferences:", StringComparison.InvariantCultureIgnoreCase)
				VAR value := StripQuotes(arg:Substring(18))
				IF Enum.TryParse<XSharpReferenceMode>(value, TRUE, OUT VAR xr) .AND. Enum.IsDefined(TYPEOF(XSharpReferenceMode), xr)
					settings:XSharpReferences := xr
				ELSE
					WarnBadValue("-xsharpReferences", value, "NuGet | InstalledAssemblies", settings:XSharpReferences:ToString())
				ENDIF
			ELSEIF arg:StartsWith("-xsharpVersion:", StringComparison.InvariantCultureIgnoreCase)
				// Empty value = version of the X# installation (the default)
				settings:XSharpPackageVersion := StripQuotes(arg:Substring(15)):Trim()
			ELSEIF arg:StartsWith("-solutionFormat:", StringComparison.InvariantCultureIgnoreCase)
				VAR value := StripQuotes(arg:Substring(16))
				IF Enum.TryParse<SolutionFormat>(value, TRUE, OUT VAR sf) .AND. Enum.IsDefined(TYPEOF(SolutionFormat), sf)
					settings:SolutionFormat := sf
				ELSE
					WarnBadValue("-solutionFormat", value, "Sln | Slnx", settings:SolutionFormat:ToString())
				ENDIF
			ELSEIF arg:StartsWith("-platform:", StringComparison.InvariantCultureIgnoreCase)
				VAR value := StripQuotes(arg:Substring(10))
				IF Enum.TryParse<TargetPlatform>(value, TRUE, OUT VAR tp) .AND. Enum.IsDefined(TYPEOF(TargetPlatform), tp)
					settings:TargetPlatform := tp
				ELSE
					WarnBadValue("-platform", value, "x86 | AnyCPU", settings:TargetPlatform:ToString())
				ENDIF
			ELSE
				Console.ForegroundColor := ConsoleColor.Yellow
				Console.WriteLine("Warning: unknown argument '" + arg + "'")
				Console.ResetColor()
			ENDIF
		NEXT
		//
		// Validate output folder — create it if missing
		IF String.IsNullOrEmpty(outputFolder)
			Console.ForegroundColor := ConsoleColor.Red
			Console.WriteLine("Error: -o:<output folder> is required.")
			Console.ResetColor()
			RETURN 1
		ENDIF
		IF !Directory.Exists(outputFolder)
			TRY
				Directory.CreateDirectory(outputFolder)
			CATCH e AS Exception
				Console.ForegroundColor := ConsoleColor.Red
				Console.WriteLine("Error: cannot create output folder: " + e:Message)
				Console.ResetColor()
				RETURN 1
			END TRY
		ENDIF
		//
		// Configure logger
        IF String.IsNullOrEmpty(logFile)
            logFile := Path.Combine(outputFolder, "VFPXPorter.log")
        ENDIF
        XPorterLogger.SetLoggerToFile(logFile)
		//
		// Project export (-p)
		IF !String.IsNullOrEmpty(pjxFile)
			IF !File.Exists(pjxFile)
				pjxFile := Path.Combine(Directory.GetCurrentDirectory(), pjxFile)
			ENDIF
			IF !File.Exists(pjxFile)
				Console.ForegroundColor := ConsoleColor.Red
				Console.WriteLine("Error: project file not found: " + pjxFile)
				Console.ResetColor()
				hasError := TRUE
			ELSE
				IF !PJXExport(pjxFile, outputFolder, doBackup, settings)
					hasError := TRUE
				ENDIF
			ENDIF
		ENDIF
		//
		// Single-file export (-f)
		FOREACH VAR inputFile IN inputList
			VAR resolvedFile := inputFile
			IF !File.Exists(resolvedFile)
				resolvedFile := Path.Combine(Directory.GetCurrentDirectory(), inputFile)
			ENDIF
			IF !File.Exists(resolvedFile)
				Console.ForegroundColor := ConsoleColor.Red
				Console.WriteLine("Error: input file not found: " + inputFile)
				Console.ResetColor()
				hasError := TRUE
				LOOP
			ENDIF
			VAR ext := Path.GetExtension(resolvedFile)
			IF String.Compare(ext, ".scx", TRUE) == 0 .OR. String.Compare(ext, ".vcx", TRUE) == 0
				IF !SCXExport(resolvedFile, outputFolder, doBackup, settings)
					hasError := TRUE
				ENDIF
			ELSE
				Console.ForegroundColor := ConsoleColor.Yellow
				Console.WriteLine("Warning: unsupported file type '" + ext + "' — skipped: " + resolvedFile)
				Console.ResetColor()
			ENDIF
		NEXT
		//
		IF hasError
			Console.ForegroundColor := ConsoleColor.Red
			Console.WriteLine("Completed with errors.")
			Console.ResetColor()
			RETURN 1
		ENDIF
		Console.WriteLine("Done.")
		RETURN 0

	// Strip leading and trailing double-quote characters from a path value.
	// Handles the case where the shell passes quotes through to the argument string.
	FUNCTION StripQuotes( value AS STRING ) AS STRING
		RETURN value:Trim():Trim( <CHAR>{ '"' } ):Trim()

	// Warn about an invalid switch value; the setting keeps its current (default) value.
	FUNCTION WarnBadValue( switchName AS STRING, value AS STRING, expected AS STRING, kept AS STRING ) AS VOID
		Console.ForegroundColor := ConsoleColor.Yellow
		Console.WriteLine("Warning: invalid " + switchName + " value '" + value + "' (expected " + expected + ") — using " + kept + ".")
		Console.ResetColor()
		RETURN

END NAMESPACE

