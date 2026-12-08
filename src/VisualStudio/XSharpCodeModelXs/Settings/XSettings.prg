//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System.Runtime.CompilerServices
USING System.Collections.Concurrent
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System
USING XSharpModel
NAMESPACE XSharp.Settings
STATIC CLASS XSettings
    // Fields

    PUBLIC STATIC PROPERTY EnableLogging                      AS LOGIC GET EnableFileLogging .or. EnableOutputWindowLogging .or. EnableDebugLogging
    PUBLIC STATIC PROPERTY EnableBraceMatchLog                AS LOGIC AUTO
    PUBLIC STATIC PROPERTY EnableCodeCompletionLog            AS LOGIC AUTO
    PUBLIC STATIC PROPERTY EnableDatabaseLog                  AS LOGIC AUTO
    PUBLIC STATIC PROPERTY EnableParameterLog                 AS LOGIC AUTO
    PUBLIC STATIC PROPERTY EnableParseLog                     AS LOGIC AUTO
    PUBLIC STATIC PROPERTY EnableQuickInfoLog                 AS LOGIC AUTO
    PUBLIC STATIC PROPERTY EnableReferenceInfoLog             AS LOGIC AUTO
    PUBLIC STATIC PROPERTY EnableTypelookupLog                AS LOGIC AUTO

    PUBLIC STATIC PROPERTY EnableOutputWindowLogging          AS LOGIC AUTO
    PUBLIC STATIC PROPERTY EnableFileLogging                  AS LOGIC AUTO
    PUBLIC STATIC PROPERTY EnableDebugLogging                 AS LOGIC AUTO

    PUBLIC STATIC PROPERTY DisableAssemblyReferences          AS LOGIC AUTO
    PUBLIC STATIC PROPERTY DisableCaseSynchronization         AS LOGIC AUTO
    PUBLIC STATIC PROPERTY DisableClassViewObjectView         AS LOGIC AUTO
    PUBLIC STATIC PROPERTY DisableEditorDropDowns             AS LOGIC AUTO
    PUBLIC STATIC PROPERTY DisableEntityParsing               AS LOGIC AUTO
    /// <summary>The Roslyn-style parser (XSharp.Syntax.Ide) instead of XsParser for Core and VO files; fixed at package start (IDE integration).</summary>
    PUBLIC STATIC PROPERTY UseNewParser                       AS LOGIC AUTO
    /// <summary>
    /// The new parser lexes with its native lexer instead of today's lexer; effective only with
    /// <see cref="UseNewParser"/> on, fixed per session like it (FixUseNativeLexer).
    /// </summary>
    PUBLIC STATIC PROPERTY UseNativeLexer                     AS LOGIC AUTO := TRUE
    /// <summary>The number of parses this session that fell back from the new parser to XsParser.</summary>
    PUBLIC STATIC PROPERTY NewParserFallbacks                 AS LONG AUTO
    /// <summary>
    /// Test hook: with the parse log on, the new parser fails for every file whose name contains ".forcefail.".
    /// Set by the tools, or in VS by the environment variable XSHARP_FORCE_NEW_PARSER_FAILURE=1 (read in FixUseNewParser).
    /// </summary>
    PUBLIC STATIC PROPERTY ForceNewParserFailure              AS LOGIC AUTO
    /// <summary>
    /// Test hook for the cold-walk measurement: the walker writes its "walk old" / "walk new" timing lines with the
    /// parse log off, so that the walker's cold parse still skims entity bodies (the parse log turns skimming off).
    /// Set in VS by the environment variable XSHARP_WALK_TIMING=1 (read in FixUseNewParser).
    /// </summary>
    PUBLIC STATIC PROPERTY EnableWalkTimingLog                AS LOGIC AUTO
    PRIVATE STATIC _useNewParserFixed AS LOGIC
    PRIVATE STATIC _useNativeLexerFixed AS LOGIC

    /// <summary>Sets <see cref="UseNativeLexer"/> the first time per session; later calls change nothing (a change needs a restart).</summary>
    PUBLIC STATIC METHOD FixUseNativeLexer(value AS LOGIC) AS VOID
        IF ! _useNativeLexerFixed
            UseNativeLexer := value
            _useNativeLexerFixed := TRUE
        ENDIF

    /// <summary>IntellisenseOptions.UseNativeLexer in the text of EditorSettings.json; TRUE (the default) when it is absent.</summary>
    PUBLIC STATIC METHOD NativeLexerFromJson(json AS STRING) AS LOGIC
        VAR m := System.Text.RegularExpressions.Regex.Match(IIF(json == NULL, "", json), e"\"UseNativeLexer\"\\s*:\\s*(true|false)", ;
            System.Text.RegularExpressions.RegexOptions.IgnoreCase)
        RETURN ! m:Success .OR. String.Equals(m:Groups[1]:Value, "true", StringComparison.OrdinalIgnoreCase)

    /// <summary>Sets <see cref="UseNewParser"/> the first time per session; later calls change nothing (a change needs a restart).</summary>
    PUBLIC STATIC METHOD FixUseNewParser(value AS LOGIC) AS VOID
        IF ! _useNewParserFixed
            UseNewParser := value
            _useNewParserFixed := TRUE
            // the manual fallback check in the experimental instance, like XSHARP_REPLAY_EDITS for the replay
            IF String.Equals(Environment.GetEnvironmentVariable("XSHARP_FORCE_NEW_PARSER_FAILURE"), "1")
                ForceNewParserFailure := TRUE
            ENDIF
            // the walker's timing lines without the parse log (cold-walk measurement)
            IF String.Equals(Environment.GetEnvironmentVariable("XSHARP_WALK_TIMING"), "1")
                EnableWalkTimingLog := TRUE
            ENDIF
        ENDIF

    /// <summary>
    /// Fixes <see cref="UseNewParser"/> and <see cref="UseNativeLexer"/> from IntellisenseOptions.UseNewParser and
    /// UseNativeLexer in EditorSettings.json. The code model calls it before it opens a solution's database: the language
    /// package, which reads the options too, may load after that.
    /// </summary>
    PUBLIC STATIC METHOD FixUseNewParserFromSettingsFile() AS VOID
        IF _useNewParserFixed .AND. _useNativeLexerFixed
            RETURN
        ENDIF
        TRY
            VAR file := System.IO.Path.Combine(OptionsBase.GetPath(), "EditorSettings.json")
            IF System.IO.File.Exists(file)
                VAR json := System.IO.File.ReadAllText(file)
                VAR m := System.Text.RegularExpressions.Regex.Match(json, e"\"UseNewParser\"\\s*:\\s*(true|false)", ;
                    System.Text.RegularExpressions.RegexOptions.IgnoreCase)
                FixUseNewParser(m:Success .AND. String.Equals(m:Groups[1]:Value, "true", StringComparison.OrdinalIgnoreCase))
                FixUseNativeLexer(NativeLexerFromJson(json))
            ENDIF
        CATCH e AS Exception
            Exception(e)
        END TRY
    PUBLIC STATIC PROPERTY DisableForeignProjectReferences    AS LOGIC AUTO
    PUBLIC STATIC PROPERTY DisableXSharpProjectReferences     AS LOGIC AUTO

    PUBLIC STATIC PROPERTY CodeGeneratorShowXmlComments     AS LOGIC AUTO
    PUBLIC STATIC PROPERTY CodeGeneratorPublicStyle         AS PublicStyle AUTO
    PUBLIC STATIC PROPERTY CodeGeneratorPrivateStyle        AS PrivateStyle AUTO

    PUBLIC STATIC PROPERTY ShellLink                        AS IXVsShellLink AUTO
    PUBLIC STATIC PROPERTY Logger                           AS XSharpModel.ILogger AUTO 
    PUBLIC STATIC PROPERTY CodeDomProviderClass             AS System.Type AUTO
    PUBLIC STATIC PROPERTY Disassembler AS STRING AUTO
    PUBLIC STATIC PROPERTY HideIncludes AS LOGIC AUTO
    PUBLIC STATIC PROPERTY UseMicrosoftSQLite AS LOGIC AUTO
    PUBLIC STATIC PROPERTY IsArm  AS LOGIC
        GET
            var arch := System.Runtime.InteropServices.RuntimeInformation.ProcessArchitecture
            RETURN arch == System.Runtime.InteropServices.Architecture.Arm .or. ;
                   arch == System.Runtime.InteropServices.Architecture.Arm64
        END GET
    END PROPERTY

    STATIC CONSTRUCTOR
		Logger := DummyLogger{}
        HideIncludes := FALSE
        Disassembler := ""
        IF IsArm
            UseMicrosoftSQLite := TRUE
        ELSE
            UseMicrosoftSQLite := (int)Constants.GetSetting(nameof(UseMicrosoftSQLite), 0) != 0
        ENDIF
        RETURN

    /// <summary>
    /// The logger's start (file or debug logging) turns the per-area logs on until the language package applies the options.
    /// Not the parse log: it also changes how the walker parses (no skim, unsupported constructs), and a solution
    /// opened at VS start is walked before the options come; EditorSettings.json (EnableParserLog) still switches it on.
    /// </summary>
    PUBLIC STATIC METHOD EnableAll() AS VOID
        EnableBraceMatchLog           := TRUE
        EnableCodeCompletionLog       := TRUE
        EnableDatabaseLog             := TRUE
        EnableParameterLog            := TRUE
        EnableQuickInfoLog            := TRUE
        EnableReferenceInfoLog        := TRUE
        EnableTypelookupLog           := TRUE
        RETURN

    PUBLIC STATIC METHOD Information(message AS STRING) AS VOID
        IF EnableLogging
            Logger:Information(message)
        ENDIF
        RETURN

    STATIC METHOD Log(cMessage AS STRING) AS VOID
        IF XSettings.EnableDatabaseLog .AND. XSettings.EnableLogging
            Logger.Information(cMessage)
        ENDIF
        RETURN


    PUBLIC STATIC METHOD Exception(ex AS Exception, [CallerMemberName] caller := "" as STRING) AS VOID
        Logger:Exception(ex, caller)
        RETURN

    PUBLIC STATIC METHOD Debug(msg as STRING) AS VOID
        Logger:Debug(msg)
        RETURN

    PUBLIC STATIC METHOD ShowMessageBox(cMessage as STRING) AS INT
        IF ShellLink != NULL
            RETURN ShellLink:ShowMessageBox(cMessage)
        ENDIF
        RETURN 0



    PUBLIC STATIC METHOD SetStatusBarText(cText AS STRING) AS VOID
        IF ShellLink != NULL_OBJECT
            ShellLink:SetStatusBarText(cText)
        ENDIF


    PUBLIC STATIC METHOD ClearIntellisenseErrors(file AS STRING) AS VOID
        IF ShellLink != NULL_OBJECT
            ShellLink:ClearIntellisenseErrors(file)
        ENDIF
        RETURN

    PUBLIC STATIC METHOD SynchronizeKeywordCase(code as string, fileName as string) AS string
        IF ShellLink != NULL_OBJECT
            return ShellLink:SynchronizeKeywordCase(code, fileName)
        ENDIF
        RETURN code


    PUBLIC STATIC METHOD SetStatusBarProgress(cMessage as STRING, nItem AS LONG, nTotal as LONG) AS VOID
        IF ShellLink != NULL_OBJECT
            ShellLink:SetStatusBarProgress(cMessage, nItem, nTotal)
        ENDIF

    PUBLIC STATIC METHOD SetStatusBarAnimation(onOff AS LOGIC, id AS SHORT) AS VOID
        IF ShellLink != NULL_OBJECT
            ShellLink:SetStatusBarAnimation(onOff, id)
        ENDIF

    PUBLIC STATIC PROPERTY IsVsBuilding AS LOGIC GET IIF(ShellLink != NULL, ShellLink:IsVsBuilding, FALSE)


    PUBLIC STATIC METHOD RunInForeGroundThread( a as Action) AS VOID
        IF ShellLink != NULL_OBJECT
            ShellLink:RunInForeGroundThread(a)
        ENDIF
        a()
        RETURN

END CLASS


STATIC CLASS XDocuments
  PUBLIC STATIC METHOD IsOpen(file AS STRING) AS LOGIC
        IF XSettings.ShellLink != NULL
            RETURN XSettings.ShellLink:IsDocumentOpen(file)
        ENDIF
        RETURN FALSE

    PUBLIC STATIC METHOD GetText(file AS STRING, isOpen ref LOGIC) AS STRING
        IF XSettings.ShellLink != NULL
            RETURN XSettings.ShellLink:DocumentGetText(file, ref isOpen )
        ENDIF
        RETURN ""
    PUBLIC STATIC METHOD SetText(file AS STRING, text as string) AS LOGIC
        IF XSettings.ShellLink != NULL
            RETURN XSettings.ShellLink:DocumentSetText(file, text)
        ENDIF
        RETURN FALSE
    PUBLIC STATIC METHOD InsertLine(file AS STRING, line AS LONG, text AS STRING) AS LOGIC
        IF XSettings.ShellLink != NULL
            RETURN XSettings.ShellLink:DocumentInsertLine(file, line, text)
        ENDIF
        RETURN FALSE
   PUBLIC STATIC METHOD Open(file AS STRING, line AS LONG, column AS LONG, lPreview as LOGIC) AS VOID
        IF XSettings.ShellLink != NULL
            XSettings.ShellLink:OpenDocument(file, line, column, lPreview)
        ENDIF


END CLASS


CLASS DummyLogger IMPLEMENTS XSharpModel.ILogger

#region Implement ILogger

    PUBLIC METHOD Information(sMsg AS STRING) AS VOID
        RETURN

    PUBLIC METHOD Debug(sMsg AS STRING) AS VOID
        RETURN

    PUBLIC METHOD Start() AS VOID
        RETURN

    PUBLIC METHOD Stop() AS VOID
        RETURN

    PUBLIC PROPERTY Active AS LOGIC GET FALSE


    PUBLIC METHOD SingleLine() AS VOID
        RETURN

    PUBLIC METHOD DoubleLine() AS VOID
        RETURN
    METHOD Exception (e as Exception, sMsg as STRING) AS VOID
        RETURN
#endregion

    #region Implement ILogger

    PUBLIC METHOD Error(sMsg As STRING) As VOID
        RETURN


    #endregion
END CLASS


