//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#undef USEANTLR
#ifndef USEANTLR
#pragma warnings disable 414 // field _source not used
#endif
USING System.Text
USING LanguageService.SyntaxTree
USING LanguageService.CodeAnalysis.XSharp
USING LanguageService.CodeAnalysis.XSharp.SyntaxParser
USING LanguageService.CodeAnalysis.Text
USING LanguageService.CodeAnalysis
USING XSharp.Parser
USING XSharp.Settings

NAMESPACE XSharpModel
PARTIAL CLASS SourceWalker IMPLEMENTS IDisposable , VsParser.IErrorListener
#region fields
    PRIVATE _errors     AS IList<XError>
    PRIVATE _file       AS XFile
    PRIVATE _entities   AS IList<XSourceEntity>
    PRIVATE _blocks     AS IList<XSourceBlock>
    PRIVATE _locals     AS IList<XSourceVariableSymbol>
    PRIVATE _includeFiles as IList<string>
    PRIVATE _source     as string

#endregion
#region Properties
    PROPERTY HasParseErrors AS LOGIC AUTO

    PRIVATE ParseOptions AS XParseOptions

    PROPERTY SourcePath AS STRING AUTO  // Save it because calculation the XAML source path is a bit expensive
    PROPERTY IncludeFiles AS IList<string>      GET _includeFiles
    PROPERTY EntityList AS IList<XSourceEntity> GET _entities
    PROPERTY BlockList  AS IList<XSourceBlock>  GET _blocks
    PROPERTY File AS XFile GET _file
    PROPERTY SaveToDisk AS LOGIC AUTO
#endregion

CONSTRUCTOR(file AS XFile, lSaveResults := TRUE AS LOGIC )
    SUPER()
    SELF:SaveToDisk := lSaveResults
    IF (file != NULL)
        SELF:_file := file
        SELF:ParseOptions   := file:Project:ProjectNode:ParseOptions
        SELF:SourcePath := SELF:_file:SourcePath
        SELF:_errors   := List<XError>{}
        SELF:_entities := List<XSourceEntity>{}
        SELF:_blocks   := List<XSourceBlock>{}
        SELF:_locals   := List<XSourceVariableSymbol>{}

    ENDIF

VIRTUAL METHOD Dispose() AS VOID
    SELF:Dispose(TRUE)

PROTECTED VIRTUAL METHOD Dispose(disposing AS LOGIC) AS VOID
    IF disposing
        //
        SELF:_errors := NULL
        SELF:_file := NULL
        SELF:_blocks   := NULL
        SELF:_locals   := NULL
    ENDIF
    IF SELF:SaveToDisk
        SELF:_entities := NULL
    ENDIF



METHOD Lex(cSource AS STRING) AS BufferedTokenStream
    LOCAL lOk := FALSE AS LOGIC
    _source := cSource
    WriteOutputMessage("-->> Lex() "+SourcePath+" ("+cSource:Length:ToString()+")")
    SELF:_errors := List<XError>{}
    LOCAL stream := NULL AS ITokenStream
    TRY
        var parseOptions := SELF:ParseOptions
        if SELF:File?:Project?:ParseOptions != NULL
            parseOptions := SELF:File:Project:ParseOptions
        ENDIF
        XSharp.Parser.VsParser.Lex(cSource, SELF:SourcePath, (XSharpParseOptions) parseOptions , SELF, OUT stream, OUT VAR includeFiles)
        SELF:AddIncludes(includeFiles)
    CATCH e AS Exception
        WriteOutputMessage("Lex() Failed:")
        WriteOutputMessage(SELF:SourcePath)
        XSettings.Exception(e)
    END TRY
    WriteOutputMessage("<<-- Lex() "+SELF:SourcePath)
    RETURN (BufferedTokenStream) stream

METHOD AddIncludes(includeFiles as IList<string>) AS VOID
    self:_includeFiles := null
    if includeFiles != null
        self:_includeFiles := includeFiles
        SELF:_file:IncludeFiles:Clear()
        foreach var fileName in includeFiles
            SELF:_file:IncludeFiles:Add(XInclude{fileName})
        next
    endif

METHOD ParseLocals(source AS STRING, xmember AS XSourceMemberSymbol) AS List<XSourceVariableSymbol>
    // This is JUST the source of the method. The locations in the variables need to be adjusted

    VAR owner := xmember:Parent
    VAR startLine := xmember:Range:StartLine
    VAR startIndex := xmember:Interval:Start+1
    VAR sb := StringBuilder{}
    _source := source
    local nLines := 0 as INT
    // get the includes and defines from the start of the file
    // until the entity that we are inspecting
    foreach var entity in xmember:File:EntityList
        if entity:Kind:IsPPSymbol()
            var ppentity := (XSourceMemberSymbol) entity
            sb:AppendLine(ppentity:SourceCode)
            ++nLines
        endif
        if entity:Range:StartLine >= xmember:Range:StartLine
            exit
        endif
    next

    IF owner IS XSourceTypeSymbol VAR td .AND. td:Name != XLiterals.GlobalName .AND. td:Kind == Kind.Class
        sb:AppendLine(td:SourceCode)
        nLines += 1
        startIndex  -= sb:Length
        startLine   -= nLines
        sb:AppendLine(source)
        sb:AppendLine()
        IF td:ClassType == XDialect.XPP
            sb:AppendLine("ENDCLASS")
        ELSEIF td:ClassType == XDialect.FoxPro
            sb:AppendLine("ENDDEFINE")
        ELSE
            sb:AppendLine("END CLASS")
        ENDIF
    ELSE
        startIndex  -= sb:Length
        startLine   -= nLines
        sb:Append(source)
    ENDIF

    SELF:Parse(sb:ToString(), TRUE)
    VAR result := List<XSourceVariableSymbol>{}
    FOREACH VAR xVar IN SELF:_locals
        xVar:Range     := xVar:Range:AddLine(startLine)
        xVar:Interval  := xVar:Interval:AddPos(startIndex)
        result:Add(xVar)
    NEXT
    RETURN result

METHOD ParseBlocks(tokens AS IList<IToken>) AS VOID
    SELF:ParseTokens(tokens, TRUE, FALSE)

INTERNAL METHOD ParseTokens(tokens AS IList<IToken> , lIncludeRegions AS LOGIC, lIncludeLocals AS LOGIC) AS VOID
    IF SELF:ParseOptions == NULL
        RETURN
    ENDIF
    WriteOutputMessage("-->> ParseTokens() "+SELF:SourcePath+" locals "+lIncludeLocals:ToString()+" )")

    // Initialize collections for this parse
    SELF:_entities:Clear()
    SELF:_blocks:Clear()
    SELF:_locals:Clear()

    TRY
#ifdef USEANTLR
        var tree := SELF:AntlrParse(_source, out var stream)
        var useAntlr := self:_errors:Count == 0
        if !useAntlr
            self:_errors:Clear()
        endif
#endif
        VAR useManualParser := FALSE
#ifdef USEANTLR
        IF useAntlr
            // Try to use the ANTLR parse tree
            if !SELF:ConvertParseTree(tree)
                // ConvertParseTree failed, fall back to manual parser
                useManualParser := TRUE
                SELF:_entities:Clear()
                SELF:_blocks:Clear()
            endif
        ELSE
            // Had parse errors, use manual parser
            useManualParser := TRUE
        ENDIF
#else
        useManualParser := TRUE
#endif

        if useManualParser
            VAR parser := XsParser{_file, SELF:ParseOptions:Dialect}
            parser:SaveToDisk := SELF:SaveToDisk
            WriteOutputMessage("-->> ParseTokens() "+SELF:SourcePath+" ManualParse Start")
            parser:Parse(tokens , lIncludeRegions, lIncludeLocals)
            WriteOutputMessage("-->> ParseTokens() "+SELF:SourcePath+" ManualParse End")
            SELF:_entities := parser:EntityList
            SELF:_blocks   := parser:BlockList
            SELF:_locals   := parser:Locals
            SELF:LastApplyMs := parser:ApplyMs
            SELF:LastSetTypesMs := parser:SetTypesMs
            SELF:LastSaveMs     := parser:SaveMs
            SELF:LastNotifyMs   := parser:NotifyMs
        endif
    CATCH e AS Exception
        WriteOutputMessage(SELF:SourcePath)
        XSettings.Exception(e)
    END TRY
    WriteOutputMessage("<<-- ParseTokens() "+SELF:SourcePath)

METHOD Parse(cSource AS STRING) AS VOID
    SELF:Parse(cSource, FALSE)
    RETURN

METHOD Parse(lIncludeLocals AS LOGIC) AS VOID
    IF System.IO.File.Exists(SELF:SourcePath)
        VAR cSource      := System.IO.File.ReadAllText(SELF:SourcePath)
        SELF:Parse(cSource, lIncludeLocals)
    ENDIF

METHOD Parse(cSource AS STRING, lIncludeLocals AS LOGIC) AS VOID
    SELF:Parse(cSource, lIncludeLocals, NULL)
    RETURN

/// <summary>
/// Parse(cSource, lIncludeLocals) that takes over <paramref name="parse"/> on the new path instead of parsing again (S2:
/// Find All References hands over the token bridge's parse): a full parse of <paramref name="cSource"/> with this file's project
/// options (XSharp.Syntax.Ide.IdeParseResult, Comments on, blocks and locals off). It is taken only when the new parser applies
/// and its path is this walker's SourcePath (else the walker parses as before); NULL or anything else: as before. An object, so
/// that the signature names no XSharp.Syntax.Ide type (with the option off that assembly is never loaded).
/// </summary>
METHOD Parse(cSource AS STRING, lIncludeLocals AS LOGIC, parse AS OBJECT) AS VOID
    IF SELF:_file == NULL
        RETURN
    ENDIF
    IF SELF:UsesNewParser()
        // With the new parser a failed parse (counted and logged by TryNewParser) leaves the file's entities alone (the last
        // good ones, or none): no VSParser lex and no XsParser (no old-lexer fallback)
        SELF:TryNewParser(cSource, lIncludeLocals, parse)
        RETURN
    ENDIF
    WriteOutputMessage("-->> Parse() "+SELF:SourcePath+" locals "+lIncludeLocals:ToString()+" )")
    VAR watch := System.Diagnostics.Stopwatch.StartNew()
    LOCAL lexMs := 0 AS REAL8
    SELF:LastApplyMs := 0
    SELF:LastSetTypesMs := 0
    SELF:LastSaveMs     := 0
    SELF:LastNotifyMs   := 0
    TRY
#ifdef USEANTLR
        VAR tree := SELF:AntlrParse(cSource, out var oStream)
#endif
        VAR stream   := SELF:Lex(cSource)
        lexMs := watch:Elapsed:TotalMilliseconds
        if stream != null
            SELF:ParseTokens(stream:GetTokens(), FALSE, lIncludeLocals)
        endif
    CATCH e AS Exception
        WriteOutputMessage("Parse() Failed:")
        WriteOutputMessage(SELF:SourcePath)
        XSettings.Exception(e)

    END TRY
#ifdef NOTUSED
    SELF:ShowErrors()
#endif
    IF ! lIncludeLocals
        // per-file timing of the walker; parse is XsParser without its side effects
        WriteWalkTiming(String.Format(System.Globalization.CultureInfo.InvariantCulture, "walk old lex={0:F3} parse={1:F3} apply={2:F3} settypes={3:F3} save={4:F3} notify={5:F3} file={6}", ;
            lexMs, watch:Elapsed:TotalMilliseconds - lexMs - SELF:LastApplyMs, SELF:LastApplyMs, ;
            SELF:LastSetTypesMs, SELF:LastSaveMs, SELF:LastNotifyMs, SELF:SourcePath))
    ENDIF
    WriteOutputMessage("<<-- Parse() "+SELF:SourcePath)

#region New parser (IDE integration)
    PRIVATE STATIC _fallbackFiles := HashSet<STRING>{StringComparer.OrdinalIgnoreCase} AS HashSet<STRING>
    PRIVATE STATIC _loadLogged := FALSE AS LOGIC

    /// <summary>The number of files whose fallback to XsParser was logged this session (one log entry per file).</summary>
    STATIC PROPERTY FallbackFilesLogged AS INT GET _fallbackFiles:Count

    /// <summary>The parse options the new parser parses this file with (NewDocument); the classifier's UDC header warm-up uses the same.</summary>
    PROPERTY ActiveParseOptions AS XParseOptions
        GET
            IF SELF:File?:Project?:ParseOptions != NULL
                RETURN SELF:File:Project:ParseOptions
            ENDIF
            RETURN SELF:ParseOptions
        END GET
    END PROPERTY

    /// <summary>The new parser is on (XSettings.UseNewParser) and supports the dialect of this file's project.</summary>
    METHOD UsesNewParser() AS LOGIC
        IF ! XSettings.UseNewParser .OR. SELF:ParseOptions == NULL
            RETURN FALSE
        ENDIF
        RETURN NewParserSupports(SELF:ActiveParseOptions:Dialect:ToString())

    /// <summary>
    /// Kept out of UsesNewParser, which runs on every parse: on .NET Framework the JIT of a method that calls the facade
    /// loads XSharp.Syntax.Ide, so with the option off the assembly is never loaded (and need not be deployed).
    /// </summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)];
    PRIVATE STATIC METHOD NewParserSupports(dialect AS STRING) AS LOGIC
        RETURN XSharp.Syntax.Ide.XsIdeDocument.Supports(dialect)

    /// <summary>A full parse of <paramref name="cSource"/> with the new parser, with this file's project options.</summary>
    METHOD ParseText(cSource AS STRING, lBlocks AS LOGIC, lIncludeLocals AS LOGIC) AS XSharp.Syntax.Ide.IdeParseResult
        RETURN SELF:NewDocument(cSource, lBlocks, lIncludeLocals):Current

    /// <summary>
    /// The new parser's document of <paramref name="cSource"/> (a full parse), which an editor buffer keeps and updates
    /// incrementally (XSharpClassifier).
    /// </summary>
    METHOD NewDocument(cSource AS STRING, lBlocks AS LOGIC, lIncludeLocals AS LOGIC) AS XSharp.Syntax.Ide.XsIdeDocument
        VAR parseOptions := SELF:ActiveParseOptions
        VAR options := XSharp.Syntax.Ide.IdeParseOptions{}
        options:Dialect := parseOptions:Dialect:ToString()
        options:VsValues := List<STRING>{parseOptions:VsValues}
        options:SourcePath := SELF:SourcePath
        // XsParser collects the blocks whenever it collects locals
        options:Blocks := lBlocks .OR. lIncludeLocals
        options:Locals := lIncludeLocals
        options:Comments := TRUE
        // The lexer of the session (fixed like UseNewParser); the document's incremental reparses keep it
        options:NativeLexer := XSettings.UseNativeLexer
        // one read of the setting, so Unsupported and SkipBodies stay exclusive even if it changes in between
        VAR lParseLog := XSettings.EnableParseLog
        // the code model reads Unsupported only for the parse log (ParseDocument)
        options:Unsupported := lParseLog
        // the walker's cold parse (no blocks, no locals, parse log off) skims entity bodies, which it never reads;
        // the classifier asks for blocks and the parse log for Unsupported, so both parse in full
        options:SkipBodies := ! lBlocks .AND. ! lIncludeLocals .AND. ! lParseLog
        IF XSettings.ForceNewParserFailure .AND. XSettings.EnableParseLog .AND. ;
                SELF:SourcePath != NULL .AND. SELF:SourcePath:IndexOf(".forcefail.", StringComparison.OrdinalIgnoreCase) >= 0
            THROW InvalidOperationException{"ForceNewParserFailure: " + SELF:SourcePath}
        ENDIF
        SELF:LogLoadOnce()
        RETURN XSharp.Syntax.Ide.XsIdeDocument.Parse(cSource, options)

    /// <summary>The conversion (IdeModelConverter) of the last ParseDocument, in milliseconds.</summary>
    PROPERTY LastConvertMs AS REAL8 AUTO
    /// <summary>The side effects (XsParser.ApplyParseResult: types, database, clients) of the last ParseDocument or XsParser parse, in milliseconds.</summary>
    PROPERTY LastApplyMs AS REAL8 AUTO
    /// <summary>The parts of LastApplyMs: SetTypes, SaveToDatabase and NotifyClients, in milliseconds (0 for a part that did not run).</summary>
    PROPERTY LastSetTypesMs AS REAL8 AUTO
    PROPERTY LastSaveMs     AS REAL8 AUTO
    PROPERTY LastNotifyMs   AS REAL8 AUTO

    /// <summary>
    /// Takes over a result of the new parser (a full parse or an editor buffer's update): the code model's lists from
    /// IdeModelConverter and the same side effects as XsParser (XsParser.ApplyParseResult).
    /// </summary>
    METHOD ParseDocument(result AS XSharp.Syntax.Ide.IdeParseResult, cSource AS STRING, lIncludeLocals AS LOGIC) AS VOID
        VAR watch := System.Diagnostics.Stopwatch.StartNew()
        VAR conversion := IdeModelConverter.Convert(result, cSource, SELF:_file, lIncludeLocals)
        SELF:LastConvertMs := watch:Elapsed:TotalMilliseconds
        watch:Restart()
        SELF:_entities := conversion:Entities
        SELF:_blocks   := conversion:Blocks
        SELF:_locals   := conversion:Locals
        SELF:AddIncludes(conversion:IncludeFiles)
        IF XSettings.EnableParseLog .AND. result:File:Unsupported:Count > 0
            WriteOutputMessage("New parser: " + result:File:Unsupported:Count:ToString() + " unsupported regions in " + SELF:SourcePath)
        ENDIF
        XsParser.ApplyParseResult(SELF:_file, conversion:Types, conversion:Usings, conversion:Entities, conversion:CommentTasks, lIncludeLocals, SELF:SaveToDisk, ;
            OUT VAR setTypesMs, OUT VAR saveMs, OUT VAR notifyMs)
        SELF:LastApplyMs    := watch:Elapsed:TotalMilliseconds
        SELF:LastSetTypesMs := setTypesMs
        SELF:LastSaveMs     := saveMs
        SELF:LastNotifyMs   := notifyMs

    /// <summary>
    /// Parse with the new parser; FALSE when it failed (an exception or IdeFile.Crash), after counting and logging the
    /// failure (once per file and session): the caller keeps the entities of the last good parse. The entity lists are cleared
    /// only after every failure check, right before ParseDocument fills them (a failure inside ParseDocument is not rolled back).
    /// </summary>
    PRIVATE METHOD TryNewParser(cSource AS STRING, lIncludeLocals AS LOGIC, given AS OBJECT) AS LOGIC
        TRY
            LOCAL result AS XSharp.Syntax.Ide.IdeParseResult
            IF given IS XSharp.Syntax.Ide.IdeParseResult VAR handed .AND. SELF:CanTakeParse(handed, lIncludeLocals)
                // S2: the caller's parse of the same text (Find All References: the token bridge's)
                result := handed
            ELSE
                result := SELF:ParseText(cSource, FALSE, lIncludeLocals)
            ENDIF
            IF ! String.IsNullOrEmpty(result:File:Crash)
                SELF:NoteFallback(result:File:Crash)
                RETURN FALSE
            ENDIF
            SELF:_entities:Clear()
            SELF:_blocks:Clear()
            SELF:_locals:Clear()
            SELF:ParseDocument(result, cSource, lIncludeLocals)
            IF ! lIncludeLocals
                // per-file timing of the walker, next to the old path's "walk old" line; the
                // lexer route only with the native lexer on (switched off, the line is today's)
                VAR lexField := IIF(XSettings.UseNativeLexer, " lex=" + result:LexRoute, "")
                // The parts of save: dbwait / dbhold the wait for the code model database lock and its hold in UpdateFileContents,
                // dbext the extension parameter resolve in front of it, dbdata UpdateFileData (dbdatahold its hold), dbcommit CommitWhenNeeded
                WriteWalkTiming(String.Format(System.Globalization.CultureInfo.InvariantCulture, "walk new parse={0:F3} adapter={1:F3} convert={2:F3} apply={3:F3} settypes={4:F3} save={5:F3} notify={6:F3} dbwait={11:F3} dbhold={12:F3} dbext={13:F3} dbdata={14:F3} dbdatahold={16:F3} dbcommit={15:F3} skipped={7} fullbodies={8}{9} file={10}", ;
                    result:Stats:ReparseMs, result:Stats:AdapterMs, SELF:LastConvertMs, SELF:LastApplyMs, ;
                    SELF:LastSetTypesMs, SELF:LastSaveMs, SELF:LastNotifyMs, ;
                    result:Stats:SkippedBodies, result:Stats:FullBodies, lexField, SELF:SourcePath, XDatabase.LastLockWaitMs, XDatabase.LastLockHoldMs, XDatabase.LastExtMs, XDatabase.LastFileDataMs, XDatabase.LastCommitMs, XDatabase.LastFileDataHoldMs))
            ENDIF
            RETURN TRUE
        CATCH e AS Exception
            SELF:NoteFallback(e:ToString())
            RETURN FALSE
        END TRY

    /// <summary>
    /// S2: <paramref name="handed"/> may stand in for the walker's own parse (ParseText without blocks and locals): no
    /// locals are asked for, it was parsed for this walker's SourcePath, and the ForceNewParserFailure test hook (which makes
    /// NewDocument throw for this path) is not on.
    /// </summary>
    PRIVATE METHOD CanTakeParse(handed AS XSharp.Syntax.Ide.IdeParseResult, lIncludeLocals AS LOGIC) AS LOGIC
        IF lIncludeLocals .OR. handed:File == NULL
            RETURN FALSE
        ENDIF
        IF ! String.Equals(handed:File:Path, SELF:SourcePath, StringComparison.Ordinal)
            RETURN FALSE
        ENDIF
        IF XSettings.ForceNewParserFailure .AND. XSettings.EnableParseLog .AND. ;
                SELF:SourcePath != NULL .AND. SELF:SourcePath:IndexOf(".forcefail.", StringComparison.OrdinalIgnoreCase) >= 0
            RETURN FALSE
        ENDIF
        RETURN TRUE

    /// <summary>Counts a failure of the new parser (the old XsParser fallback is gone, the last good entities stay) and logs it once per file and session.</summary>
    METHOD NoteFallback(reason AS STRING) AS VOID
        XSettings.NewParserFallbacks += 1
        VAR path := IIF(SELF:SourcePath == NULL, "", SELF:SourcePath)
        LOCAL first AS LOGIC
        BEGIN LOCK _fallbackFiles
            first := _fallbackFiles:Add(path)
        END LOCK
        IF first
            XSettings.Information("XModel.SourceWalker new parser fallback " + path + ": " + reason)
        ENDIF

    /// <summary>Logs where XSharp.CodeAnalysis and XSharp.Syntax.Ide were loaded from, once per session.</summary>
    PRIVATE METHOD LogLoadOnce() AS VOID
        IF _loadLogged
            RETURN
        ENDIF
        _loadLogged := TRUE
        TRY
            VAR facade := typeof(XSharp.Syntax.Ide.XsIdeDocument):Assembly
            FOREACH VAR reference IN facade:GetReferencedAssemblies()
                IF reference:Name == "XSharp.CodeAnalysis"
                    VAR codeAnalysis := System.Reflection.Assembly.Load(reference)
                    XSettings.Information("XModel.SourceWalker new parser: " + facade:Location + " " + facade:GetName():Version:ToString() + ;
                        "; " + codeAnalysis:Location + " " + codeAnalysis:GetName():Version:ToString())
                ENDIF
            NEXT
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
#endregion

#region Errors
VIRTUAL METHOD ReportError(fileName AS STRING, span AS LinePositionSpan, errorCode AS STRING, message AS STRING, args AS OBJECT[]) AS VOID
    SELF:_errors:Add(XError{fileName, span, errorCode, message, args})

VIRTUAL METHOD ReportWarning(fileName AS STRING, span AS LinePositionSpan, errorCode AS STRING, message AS STRING, args AS OBJECT[]) AS VOID
    SELF:_errors:Add(XWarning{fileName, span, errorCode, message, args})

#ifdef NOTUSED
PRIVATE METHOD ShowErrors() AS VOID
    var prjNode := SELF:_file:Project:ProjectNode
    var sourcePath := SELF:_file:SourcePath
    IF prjNode != NULL .and. XSettings.ShellLink:IsDocumentOpen(sourcePath)
        //
        WriteOutputMessage("-->> ShowErrors() "+sourcePath)
        var list := List<XError>{}
        list:AddRange(SELF:_errors)

        prjNode:ClearIntellisenseErrors(sourcePath)
        FOREACH error AS XError IN list
            //
            prjNode:AddIntellisenseError(error)
        NEXT
        WriteOutputMessage("<<-- ShowErrors() "+sourcePath)
    ENDIF
    #endif

STATIC METHOD WriteOutputMessage(message AS STRING) AS VOID
    IF XSettings.EnableParseLog .AND. XSettings.EnableLogging
        XSettings.Information("XModel.SourceWalker "+message)
    ENDIF

/// <summary>
/// Writes a walker timing line ("walk old" / "walk new") with the parse log on, or with XSettings.EnableWalkTimingLog,
/// which leaves the parse log and so the walker's skimming off; same prefix as WriteOutputMessage (walkstats.py).
/// </summary>
STATIC METHOD WriteWalkTiming(message AS STRING) AS VOID
    IF (XSettings.EnableParseLog .OR. XSettings.EnableWalkTimingLog) .AND. XSettings.EnableLogging
        XSettings.Information("XModel.SourceWalker "+message)
    ENDIF

#endregion

END CLASS

