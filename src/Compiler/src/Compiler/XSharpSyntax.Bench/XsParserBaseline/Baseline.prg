//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// XsParser baseline. Three commands, each writes one JSON object to stdout:
//
//   XsParserBaseline parse <corpus-list> [warmups] [runs]
//       corpus-list: one line per file, "<path><TAB><dialect>" (Core or VO).
//       Today's IDE parse path per file: SourceWalker.Lex (XSharp.VSParser lexer + preprocessor) followed by
//       XsParser.Parse(tokens, TRUE, TRUE). Warm-up passes over the whole corpus, then the median of the measured passes.
//       Also measures the retained memory of the parse results (entities and blocks).
//   XsParserBaseline udc <position-list>
//       position-list: one line per edit position, "<path><TAB><dialect><TAB><offset>".
//       Counts the positions whose line contains a UDC-marked token (the VSParser preprocessor marks the source tokens
//       it matched with a user-defined command as UDC_KEYWORD) or a preprocessor directive.
//   XsParserBaseline load <XSharp.CodeAnalysis.dll> <probe-dir>
//       Assembly.LoadFrom of XSharp.CodeAnalysis plus the first XsSyntaxTree.ParseText of a 10-line file (by
//       reflection). Missing dependencies are resolved from probe-dir. This command does not touch XSharp.VSParser or
//       XSharp.CodeModel (they define the same type names as XSharp.CodeAnalysis).
//   XsParserBaseline newparse <XSharp.CodeAnalysis.dll> <probe-dir> <corpus-list> [warmups] [runs]
//       XsSyntaxTree.ParseText of every corpus file on .NET Framework (netstandard2.0 build, by reflection), same
//       procedure as parse: the like-for-like comparison with SourceWalker.Lex + XsParser.
//   XsParserBaseline keystroke <edit-list> <csv>
//       The old editor path per keystroke. For every edit of the list (written by the bench: the gate
//       edits of incrementalMsRealCorpus10k) the whole new text is lexed (SourceWalker.Lex) and parsed with
//       XsParser.Parse(tokens, TRUE, FALSE), as XSharpClassifier.ClassifyBuffer + ParseAsync (ParseBlocks) do per buffer
//       change. Not included: building the snapshot text, the colour classification, outlining, the database write.
//   XsParserBaseline newkeystroke <XSharp.CodeAnalysis.dll> <probe-dir> <edit-list> <csv> [chain]
//       The new parser per keystroke on .NET Framework: WithChangedText on the full-parse tree of the
//       document (as the bench does on .NET 9), then GetParseDiagnostics of the new tree, each timed (by reflection).
//       With "chain" (the editor pattern) every edit starts from the text and tree of the document's previous
//       edit, and every insert is undone untimed right after it, so the text is the original again before each
//       timed insert; a position beyond the current text is clamped to its end, one between CR and LF moves before the CR.
//   XsParserBaseline facadekeystroke <probe-dir> <edit-list> <csv>
//       The insert-undo chain of newkeystroke chain through the public facade the VS code model
//       uses (XsIdeDocument.Update with blocks and comments, no locals), timed as a whole and split into reparse and
//       adapter (IdeUpdateStats). XSharp.CodeAnalysis and its dependencies resolve from probe-dir.
//   XsParserBaseline facadewalk <probe-dir> <list-file> <csv>
//       One full XsIdeDocument.Parse per file of the list ("Core|VO" TAB absolute path per line) with the options
//       of the code model walker (no blocks, no locals, comments, no unsupported regions), split into parse and adapter
//       (IdeUpdateStats). One untimed parse of the first file warms up the code paths. The CSV holds the row index, not the path.
//   XsParserBaseline breakdown <csv>
//       The breakdown members of the newkeystroke JSON over the rows of a keystroke-new.csv (a test of the counts).
//   XsParserBaseline dump <listfile> <outdir>
//       Differential runner, old side: writes what XsParser produces per file as JSON (BaselineDump.prg).
//   XsParserBaseline colorseam <listfile> <outdir> [probe-dir | -] [notext] [pieces] [scope=<file>] [chain=<edit list>]
//       Color seam: colors, line flags and lexer regions of the old lexer and of the new tree's token view through
//       the same colorizer core (XSharp.Syntax.Color.ColorSeam); writes colorseam.tsv and colorseam-causes.txt (BaselineDump.prg).
//       First the region chain: incremental lexer regions equal the whole-file walk (built-in document; chain= adds the
//       documents and edits of a keystroke edit list).
//
// XsParserBaseline.exe.config (App.config) switches on developmentMode, so that the dev-built XSharp.VSParser is
// loaded instead of the GAC copy with the same identity. Every command must therefore be started with the environment
// variable DEVPATH set (a developmentMode process without DEVPATH crashes at startup): DEVPATH=<repo>\Artifacts\Shared\<Config>\
// for dump, the folder of XsParserBaseline.exe for the bench commands (Measurements.RunBaseline).
//
USING System
USING System.Collections.Generic
USING System.Diagnostics
USING System.Globalization
USING System.IO
USING System.Reflection
USING System.Runtime.InteropServices
USING System.Text

FUNCTION Start(args AS STRING[]) AS INT
    TRY
        // Opt this process out of EcoQoS (Windows power throttling) before anything else; every failure is ignored
        // (dump must keep working on any machine, and it never prints anything about this)
        XsParserBaseline.PowerThrottling.OptOut()
        IF args:Length >= 2
            VAR command := args[0]:ToLowerInvariant()
            IF command == "parse"
                RETURN XsParserBaseline.BaselineParse.Run(args)
            ELSEIF command == "udc"
                RETURN XsParserBaseline.BaselineUdc.Run(args)
            ELSEIF command == "load" .AND. args:Length >= 3
                RETURN XsParserBaseline.CodeAnalysisLoad.Run(args)
            ELSEIF command == "newparse" .AND. args:Length >= 4
                RETURN XsParserBaseline.CodeAnalysisLoad.RunParse(args)
            ELSEIF command == "keystroke" .AND. args:Length >= 3
                RETURN XsParserBaseline.Keystroke.RunOld(args)
            ELSEIF command == "newkeystroke" .AND. args:Length >= 5
                RETURN XsParserBaseline.Keystroke.RunNew(args)
            ELSEIF command == "facadekeystroke" .AND. args:Length >= 4
                RETURN XsParserBaseline.FacadeKeystroke.Run(args)
            ELSEIF command == "facadewalk" .AND. args:Length >= 4
                RETURN XsParserBaseline.FacadeWalk.Run(args)
            ELSEIF command == "breakdown"
                RETURN XsParserBaseline.Keystroke.RunBreakdown(args)
            ELSEIF command == "dump" .AND. args:Length >= 3
                RETURN XsParserBaseline.BaselineDump.Run(args)
            ELSEIF command == "roundtrip" .AND. args:Length >= 3
                RETURN XsParserBaseline.BaselineDump.RunRoundtrip(args)
            ELSEIF command == "seam" .AND. args:Length >= 3
                RETURN XsParserBaseline.BaselineDump.RunSeam(args)
            ELSEIF command == "colorseam" .AND. args:Length >= 3
                RETURN XsParserBaseline.BaselineDump.RunColorSeam(args)
            ENDIF
        ENDIF
        Console.Error:WriteLine("usage: XsParserBaseline parse <corpus-list> [warmups] [runs] | udc <position-list> | load <XSharp.CodeAnalysis.dll> <probe-dir> | newparse <XSharp.CodeAnalysis.dll> <probe-dir> <corpus-list> [warmups] [runs] | facadewalk <probe-dir> <list-file> <csv> | dump <listfile> <outdir> | colorseam <listfile> <outdir> [probe-dir | -] [notext] [pieces] [scope=<file>] [chain=<edit list>]")
        RETURN 2
    CATCH e AS Exception
        Console.Error:WriteLine(e:ToString())
        RETURN 1
    END TRY

BEGIN NAMESPACE XsParserBaseline

    /// <summary>JSON helpers (invariant culture).</summary>
    STATIC CLASS Json
        STATIC METHOD Num(value AS REAL8) AS STRING
            RETURN value:ToString("0.###", CultureInfo.InvariantCulture)

        STATIC METHOD Str(value AS STRING) AS STRING
            RETURN e"\"" + value:Replace(e"\\", e"\\\\"):Replace(e"\"", e"\\\"") + e"\""

        STATIC METHOD Median(values AS List<REAL8>) AS REAL8
            IF values:Count == 0
                RETURN 0
            ENDIF
            VAR sorted := List<REAL8>{values}
            sorted:Sort()
            VAR mid := sorted:Count / 2
            IF sorted:Count % 2 == 1
                RETURN sorted[mid]
            ENDIF
            RETURN (sorted[mid - 1] + sorted[mid]) / 2

        /// <summary>Nearest-rank percentile (same method as the bench).</summary>
        STATIC METHOD Percentile(values AS List<REAL8>, p AS REAL8) AS REAL8
            IF values:Count == 0
                RETURN 0
            ENDIF
            VAR sorted := List<REAL8>{values}
            sorted:Sort()
            VAR rank := (INT) Math.Ceiling(p * sorted:Count)
            RETURN sorted[Math.Max(0, Math.Min(sorted:Count - 1, rank - 1))]

        /// <summary>p50, p95, max and mean of a list of counts, as a JSON object: <see cref="Dist"/> without the count above 10 ms.</summary>
        STATIC METHOD CountDist(values AS List<REAL8>) AS STRING
            LOCAL sum := 0 AS REAL8
            LOCAL maxValue := 0 AS REAL8
            FOREACH VAR v IN values
                sum += v
                maxValue := Math.Max(maxValue, v)
            NEXT
            VAR mean := IIF(values:Count == 0, 0.0, sum / values:Count)
            RETURN e"{\"p50\": " + Num(Percentile(values, 0.5)) + e", \"p95\": " + Num(Percentile(values, 0.95)) + ;
                e", \"max\": " + Num(maxValue) + e", \"mean\": " + Num(mean) + "}"

        /// <summary>p50, p95, max, mean and the count above 10 ms of a list of milliseconds, as a JSON object.</summary>
        STATIC METHOD Dist(values AS List<REAL8>) AS STRING
            LOCAL over := 0 AS INT
            LOCAL sum := 0 AS REAL8
            LOCAL maxValue := 0 AS REAL8
            FOREACH VAR v IN values
                IF v > 10
                    over++
                ENDIF
                sum += v
                maxValue := Math.Max(maxValue, v)
            NEXT
            VAR mean := IIF(values:Count == 0, 0.0, sum / values:Count)
            RETURN e"{\"p50\": " + Num(Percentile(values, 0.5)) + e", \"p95\": " + Num(Percentile(values, 0.95)) + ;
                e", \"max\": " + Num(maxValue) + e", \"mean\": " + Num(mean) + e", \"editsOver10Ms\": " + over:ToString() + "}"

        STATIC METHOD List(values AS List<REAL8>) AS STRING
            VAR sb := StringBuilder{}
            sb:Append("[")
            FOR VAR i := 0 TO values:Count - 1
                IF i > 0
                    sb:Append(", ")
                ENDIF
                sb:Append(Num(values[i]))
            NEXT
            sb:Append("]")
            RETURN sb:ToString()

        /// <summary>
        /// The `"process": {...}` member every bench command appends to its JSON at the end of its run: the affinity mask and
        /// the EcoQoS opt-out as the child itself reads them (the bench compares them with its own).
        /// </summary>
        STATIC METHOD Process() AS STRING
            LOCAL mask := 0 AS INT64
            TRY
                mask := System.Diagnostics.Process.GetCurrentProcess():ProcessorAffinity:ToInt64()
            CATCH
                mask := 0
            END TRY
            RETURN e"\"process\": {\"affinityMask\": " + Str("0x" + mask:ToString("X")) + e", \"ecoQosOptedOut\": " + ;
                IIF(PowerThrottling.IsOptedOut(), "true", "false") + "}"
    END CLASS

    /// <summary>The PROCESS_POWER_THROTTLING_STATE of SetProcessInformation / GetProcessInformation.</summary>
    [StructLayout(LayoutKind.Sequential)];
    STRUCTURE PowerThrottlingState
        PUBLIC Version AS DWORD
        PUBLIC ControlMask AS DWORD
        PUBLIC StateMask AS DWORD
    END STRUCTURE

    /// <summary>
    /// Opts the current process out of Windows power throttling (EcoQoS), as XSharp.Syntax.Bench does for itself: on a hybrid
    /// CPU Windows may run this process on the efficiency cores otherwise. Failures are ignored.
    /// </summary>
    STATIC CLASS PowerThrottling
        PRIVATE CONST ProcessPowerThrottling := 4 AS INT
        PRIVATE CONST ExecutionSpeed := 1 AS DWORD

        [DllImport("kernel32.dll", SetLastError := TRUE)];
        STATIC EXTERN METHOD SetProcessInformation(hProcess AS IntPtr, informationClass AS INT, information REF PowerThrottlingState, size AS DWORD) AS LOGIC

        [DllImport("kernel32.dll", SetLastError := TRUE)];
        STATIC EXTERN METHOD GetProcessInformation(hProcess AS IntPtr, informationClass AS INT, information REF PowerThrottlingState, size AS DWORD) AS LOGIC

        [DllImport("kernel32.dll")];
        STATIC EXTERN METHOD GetCurrentProcess() AS IntPtr

        /// <summary>ControlMask = ExecutionSpeed, StateMask = 0: the system must not throttle the execution speed (HighQoS).</summary>
        STATIC METHOD OptOut() AS LOGIC
            TRY
                LOCAL state AS PowerThrottlingState
                state := PowerThrottlingState{}
                state:Version := 1
                state:ControlMask := ExecutionSpeed
                state:StateMask := 0
                RETURN SetProcessInformation(GetCurrentProcess(), ProcessPowerThrottling, REF state, (DWORD) Marshal.SizeOf(typeof(PowerThrottlingState)))
            CATCH
                RETURN FALSE
            END TRY

        /// <summary>The execution-speed throttling control is set and the throttling state is off.</summary>
        STATIC METHOD IsOptedOut() AS LOGIC
            TRY
                LOCAL state AS PowerThrottlingState
                state := PowerThrottlingState{}
                state:Version := 1
                IF ! GetProcessInformation(GetCurrentProcess(), ProcessPowerThrottling, REF state, (DWORD) Marshal.SizeOf(typeof(PowerThrottlingState)))
                    RETURN FALSE
                ENDIF
                RETURN (state:ControlMask & ExecutionSpeed) != 0 .AND. (state:StateMask & ExecutionSpeed) == 0
            CATCH
                RETURN FALSE
            END TRY
    END CLASS

    /// <summary>
    /// Minimal VS project for the code model: XsParser and SourceWalker need an XFile whose XProject has a project node
    /// with parse options. Nothing is written to the code model database (SaveToDisk is FALSE, no solution is open).
    /// </summary>
    CLASS StubProject IMPLEMENTS XSharpModel.IXSharpProject
        PRIVATE _options AS XSharpModel.XParseOptions
        PRIVATE _url AS STRING

        CONSTRUCTOR(options AS XSharpModel.XParseOptions, url AS STRING)
            _options := options
            _url := url

        METHOD AddFileNode(fileName AS STRING) AS VOID
            RETURN
        METHOD DeleteFileNode(fileName AS STRING) AS VOID
            RETURN
        METHOD ClearIntellisenseErrors(fileName AS STRING) AS VOID
            RETURN
        METHOD GetIntellisenseErrors(filename AS STRING) AS List<XSharpModel.IXErrorPosition>
            RETURN List<XSharpModel.IXErrorPosition>{}
        METHOD AddIntellisenseError(error AS XSharpModel.XError) AS VOID
            RETURN
        METHOD HasFileNode(fileName AS STRING) AS LOGIC
            RETURN TRUE
        PROPERTY BaseIntermediateOutputPath AS STRING GET Path.GetTempPath()
        PROPERTY DisplayName AS STRING GET "XsParserBaseline"
        PROPERTY GeneratedSourceFileNames AS IList<STRING> GET List<STRING>{}
        PROPERTY IntermediateOutputPath AS STRING GET Path.GetTempPath()
        PROPERTY OutputFile AS STRING GET "XsParserBaseline.dll"
        PROPERTY ParseOptions AS XSharpModel.XParseOptions GET _options
        PROPERTY PrefixClassesWithDefaultNamespace AS LOGIC GET FALSE
        PROPERTY RootNameSpace AS STRING GET "XsParserBaseline"
        PROPERTY Url AS STRING GET _url
    END CLASS

    /// <summary>One XProject per dialect; XFile objects for the corpus files.</summary>
    STATIC CLASS BaselineModel
        STATIC PRIVATE _projects := Dictionary<STRING, XSharpModel.XProject>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING, XSharpModel.XProject>

        STATIC METHOD FileFor(path AS STRING, dialect AS STRING) AS XSharpModel.XFile
            RETURN FileFor(path, dialect, NULL)

        /// <summary>
        /// An XFile in a stub project with <paramref name="vsValues"/> as its option values (an external corpus file), or only "dialect:&lt;dialect&gt;" when there are none. One project per set of values.
        /// </summary>
        STATIC METHOD FileFor(path AS STRING, dialect AS STRING, vsValues AS IList<STRING>) AS XSharpModel.XFile
            LOCAL project AS XSharpModel.XProject
            VAR opts := List<STRING>{}
            IF vsValues != NULL .AND. vsValues:Count > 0
                opts:AddRange(vsValues)
            ELSE
                opts:Add("dialect:" + dialect)
            ENDIF
            VAR key := String.Join(e"\t", opts)
            IF ! _projects:TryGetValue(key, OUT project)
                // XParseOptions.FromVsValues keeps the values (VsValues), which the new parser maps itself
                VAR options := XSharpModel.XParseOptions.FromVsValues(opts)
                project := XSharpModel.XProject{StubProject{options, Path.Combine(Path.GetTempPath(), "XsParserBaseline" + dialect + ".xsproj")}}
                _projects[key] := project
            ENDIF
            RETURN XSharpModel.XFile{path, project}

        /// <summary>The option values of a list line: the columns after "&lt;dialect&gt;&lt;TAB&gt;&lt;path&gt;" (an external corpus), or null.</summary>
        STATIC METHOD OptionsOf(parts AS STRING[]) AS IList<STRING>
            IF parts:Length <= 2
                RETURN NULL
            ENDIF
            VAR result := List<STRING>{}
            FOR VAR i := 2 TO parts:Length - 1
                result:Add(parts[i])
            NEXT
            RETURN result

        /// <summary>SourceWalker.Lex (lexer + preprocessor, as in the IDE) of one file.</summary>
        STATIC METHOD Lex(file AS XSharpModel.XFile, source AS STRING) AS IList<LanguageService.SyntaxTree.IToken>
            VAR walker := XSharpModel.SourceWalker{file, FALSE}
            VAR stream := walker:Lex(source)
            IF stream == NULL
                RETURN NULL
            ENDIF
            RETURN stream:GetTokens()

        /// <summary>SourceWalker.Lex + XsParser.Parse(tokens, lBlocks, lLocals). Returns the parser (holds EntityList, BlockList, Locals).</summary>
        STATIC METHOD LexAndParse(file AS XSharpModel.XFile, source AS STRING, lBlocks AS LOGIC, lLocals AS LOGIC, tokens OUT IList<LanguageService.SyntaxTree.IToken>) AS XSharpModel.XsParser
            tokens := Lex(file, source)
            IF tokens == NULL
                RETURN NULL
            ENDIF
            VAR parser := XSharpModel.XsParser{file, file:Project:ParseOptions:Dialect}
            parser:SaveToDisk := FALSE
            parser:Parse(tokens, lBlocks, lLocals)
            RETURN parser
    END CLASS

    CLASS BaselineParse
        STATIC METHOD Run(args AS STRING[]) AS INT
            VAR warmups := IIF(args:Length > 2, Int32.Parse(args[2], CultureInfo.InvariantCulture), 3)
            VAR runs    := IIF(args:Length > 3, Int32.Parse(args[3], CultureInfo.InvariantCulture), 10)
            VAR paths   := List<STRING>{}
            VAR sources := List<STRING>{}
            VAR files   := List<XSharpModel.XFile>{}
            LOCAL lines := 0 AS INT64
            FOREACH VAR line IN File.ReadAllLines(args[1])
                IF String.IsNullOrWhiteSpace(line)
                    LOOP
                ENDIF
                VAR parts := line:Split(<CHAR>{c'\t'})
                VAR source := File.ReadAllText(parts[0])
                paths:Add(parts[0])
                sources:Add(source)
                files:Add(BaselineModel.FileFor(parts[0], parts[1]))
                lines += CountLines(source)
            NEXT

            LOCAL failures := 0 AS INT
            VAR failedFiles := List<STRING>{}
            LOCAL entities := 0 AS INT64
            LOCAL blocks := 0 AS INT64
            // the measured path: Lex + Parse(tokens, TRUE, TRUE)
            VAR fullRuns := List<REAL8>{}
            FOR VAR pass := 1 TO warmups + runs
                failures := 0
                failedFiles:Clear()
                entities := 0
                blocks := 0
                VAR sw := Stopwatch.StartNew()
                FOR VAR i := 0 TO files:Count - 1
                    TRY
                        VAR parser := BaselineModel.LexAndParse(files[i], sources[i], TRUE, TRUE, OUT VAR tokens)
                        IF parser == NULL
                            failures++
                            failedFiles:Add(paths[i] + ": no token stream")
                        ELSE
                            entities += parser:EntityList:Count
                            blocks += parser:BlockList:Count
                        ENDIF
                    CATCH e AS Exception
                        failures++
                        failedFiles:Add(paths[i] + ": " + e:GetType():Name + " " + e:Message)
                    END TRY
                NEXT
                sw:Stop()
                IF pass > warmups
                    fullRuns:Add(sw:Elapsed:TotalMilliseconds)
                ENDIF
            NEXT

            // context: lex only, and the plain file parse of the IDE (XFile.ParseContents: no blocks, no locals); 1 warm-up, median of 5
            VAR lexRuns := List<REAL8>{}
            VAR plainRuns := List<REAL8>{}
            FOR VAR pass := 1 TO 6
                VAR sw := Stopwatch.StartNew()
                FOR VAR i := 0 TO files:Count - 1
                    TRY
                        BaselineModel.Lex(files[i], sources[i])
                    CATCH
                        NOP
                    END TRY
                NEXT
                sw:Stop()
                IF pass > 1
                    lexRuns:Add(sw:Elapsed:TotalMilliseconds)
                ENDIF
                sw := Stopwatch.StartNew()
                FOR VAR i := 0 TO files:Count - 1
                    TRY
                        BaselineModel.LexAndParse(files[i], sources[i], FALSE, FALSE, OUT VAR tokens)
                    CATCH
                        NOP
                    END TRY
                NEXT
                sw:Stop()
                IF pass > 1
                    plainRuns:Add(sw:Elapsed:TotalMilliseconds)
                ENDIF
            NEXT

            // retained memory: the parse results of all files are held, the source strings are held before and after
            VAR memEntities := RetainedBytes(files, sources, FALSE)
            VAR memWithTokens := RetainedBytes(files, sources, TRUE)

            VAR sb := StringBuilder{}
            sb:Append("{")
            sb:Append(e"\"files\": "):Append(files:Count)
            sb:Append(e", \"lines\": "):Append(lines)
            sb:Append(e", \"warmups\": "):Append(warmups)
            sb:Append(e", \"runs\": "):Append(runs)
            sb:Append(e", \"lexPlusXsParserMs\": "):Append(Json.Num(Json.Median(fullRuns)))
            sb:Append(e", \"lexPlusXsParserRunsMs\": "):Append(Json.List(fullRuns))
            sb:Append(e", \"lexOnlyMs\": "):Append(Json.Num(Json.Median(lexRuns)))
            sb:Append(e", \"lexPlusXsParserNoBlocksNoLocalsMs\": "):Append(Json.Num(Json.Median(plainRuns)))
            sb:Append(e", \"failures\": "):Append(failures)
            sb:Append(e", \"failedFiles\": [")
            FOR VAR i := 0 TO failedFiles:Count - 1
                sb:Append(IIF(i > 0, ", ", "")):Append(Json.Str(failedFiles[i]))
            NEXT
            sb:Append("]")
            sb:Append(e", \"entities\": "):Append(entities)
            sb:Append(e", \"blocks\": "):Append(blocks)
            sb:Append(e", \"retainedBytesEntitiesBlocks\": "):Append(memEntities)
            sb:Append(e", \"retainedBytesEntitiesBlocksTokens\": "):Append(memWithTokens)
            sb:Append(e", \"runtime\": "):Append(Json.Str(System.Runtime.InteropServices.RuntimeInformation.FrameworkDescription))
            sb:Append(e", \"vsParser\": "):Append(Json.Str(typeof(XSharpModel.XsParser):Assembly:Location))
            sb:Append(e", \"vsParserLexer\": "):Append(Json.Str(typeof(LanguageService.CodeAnalysis.XSharp.XSharpParseOptions):Assembly:Location))
            sb:Append(", "):Append(Json.Process())
            sb:Append("}")
            Console.WriteLine(sb:ToString())
            RETURN 0

        STATIC METHOD CountLines(source AS STRING) AS INT
            LOCAL count := 1 AS INT
            FOREACH VAR ch IN source
                IF ch == c'\n'
                    count++
                ENDIF
            NEXT
            RETURN count

        STATIC METHOD RetainedBytes(files AS List<XSharpModel.XFile>, sources AS List<STRING>, keepTokens AS LOGIC) AS INT64
            VAR before := GC.GetTotalMemory(TRUE)
            VAR keep := List<OBJECT>{}
            FOR VAR i := 0 TO files:Count - 1
                TRY
                    VAR parser := BaselineModel.LexAndParse(files[i], sources[i], TRUE, TRUE, OUT VAR tokens)
                    IF parser != NULL
                        keep:Add(parser:EntityList)
                        keep:Add(parser:BlockList)
                        keep:Add(parser:Locals)
                        IF keepTokens
                            keep:Add(tokens)
                        ENDIF
                    ENDIF
                CATCH
                    NOP
                END TRY
            NEXT
            VAR after := GC.GetTotalMemory(TRUE)
            GC.KeepAlive(keep)
            GC.KeepAlive(sources)
            RETURN after - before
    END CLASS

    CLASS BaselineUdc
        STATIC METHOD Run(args AS STRING[]) AS INT
            // group the positions by file, keeping the file order of the list
            VAR order := List<STRING>{}
            VAR dialects := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
            VAR positions := Dictionary<STRING, List<INT>>{StringComparer.OrdinalIgnoreCase}
            FOREACH VAR line IN File.ReadAllLines(args[1])
                IF String.IsNullOrWhiteSpace(line)
                    LOOP
                ENDIF
                VAR parts := line:Split(<CHAR>{c'\t'})
                IF ! positions:ContainsKey(parts[0])
                    order:Add(parts[0])
                    dialects[parts[0]] := parts[1]
                    positions[parts[0]] := List<INT>{}
                ENDIF
                positions[parts[0]]:Add(Int32.Parse(parts[2], CultureInfo.InvariantCulture))
            NEXT
            LOCAL total := 0 AS INT
            LOCAL udc := 0 AS INT
            LOCAL directive := 0 AS INT
            LOCAL either := 0 AS INT
            LOCAL disabled := 0 AS INT
            LOCAL udcTokens := 0 AS INT
            LOCAL filesWithUdc := 0 AS INT
            FOREACH VAR path IN order
                VAR source := File.ReadAllText(path)
                VAR lineStarts := LineStarts(source)
                VAR udcLine := LOGIC[]{lineStarts:Count}
                VAR ppLine := LOGIC[]{lineStarts:Count}
                VAR defoutLine := LOGIC[]{lineStarts:Count}
                VAR tokens := BaselineModel.Lex(BaselineModel.FileFor(path, dialects[path]), source)
                LOCAL fileUdc := 0 AS INT
                IF tokens != NULL
                    FOREACH token AS LanguageService.SyntaxTree.IToken IN tokens
                        IF token:Type == LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer.EOF .OR. token:StartIndex < 0
                            LOOP
                        ENDIF
                        VAR first := LineOf(lineStarts, token:StartIndex)
                        VAR last := LineOf(lineStarts, Math.Max(token:StartIndex, token:StopIndex))
                        IF token:Type == LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer.UDC_KEYWORD
                            fileUdc++
                            udcLine[first] := TRUE
                        ENDIF
                        IF token:Channel == LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer.PREPROCESSORCHANNEL .OR. ;
                                LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer.IsPPKeyword(token:Type)
                            FOR VAR l := first TO last
                                ppLine[l] := TRUE
                            NEXT
                        ENDIF
                        IF token:Channel == LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer.DEFOUTCHANNEL
                            FOR VAR l := first TO last
                                defoutLine[l] := TRUE
                            NEXT
                        ENDIF
                    NEXT
                ENDIF
                udcTokens += fileUdc
                IF fileUdc > 0
                    filesWithUdc++
                ENDIF
                FOREACH VAR pos IN positions[path]
                    VAR l := LineOf(lineStarts, pos)
                    total++
                    IF udcLine[l]
                        udc++
                    ENDIF
                    IF ppLine[l]
                        directive++
                    ENDIF
                    IF udcLine[l] .OR. ppLine[l]
                        either++
                    ENDIF
                    IF defoutLine[l]
                        disabled++
                    ENDIF
                NEXT
            NEXT
            VAR sb := StringBuilder{}
            sb:Append("{")
            sb:Append(e"\"positions\": "):Append(total)
            sb:Append(e", \"files\": "):Append(order:Count)
            sb:Append(e", \"udcKeywordLine\": "):Append(udc)
            sb:Append(e", \"directiveLine\": "):Append(directive)
            sb:Append(e", \"udcOrDirectiveLine\": "):Append(either)
            sb:Append(e", \"disabledTextLine\": "):Append(disabled)
            sb:Append(e", \"udcKeywordTokensInFiles\": "):Append(udcTokens)
            sb:Append(e", \"filesWithUdcKeywordTokens\": "):Append(filesWithUdc)
            sb:Append(", "):Append(Json.Process())
            sb:Append("}")
            Console.WriteLine(sb:ToString())
            RETURN 0

        STATIC METHOD LineStarts(source AS STRING) AS List<INT>
            VAR result := List<INT>{}
            result:Add(0)
            FOR VAR i := 0 TO source:Length - 1
                IF source[i] == c'\n'
                    result:Add(i + 1)
                ENDIF
            NEXT
            RETURN result

        /// <summary>0-based line of a character offset (the line that starts at or before it).</summary>
        STATIC METHOD LineOf(lineStarts AS List<INT>, offset AS INT) AS INT
            VAR index := lineStarts:BinarySearch(offset)
            IF index < 0
                index := ~index - 1
            ENDIF
            RETURN Math.Max(0, Math.Min(index, lineStarts:Count - 1))
    END CLASS

    /// <summary>
    /// The lexer switch of the new-parser children: the bench appends lexer=native or lexer=antlr; without it the
    /// children call today's public ParseText overload (Antlr). With it they call the internal 7-parameter overload by reflection.
    /// </summary>
    CLASS LexerSwitch
        /// <summary>"native", "antlr", or "" when args has no lexer= argument; anything else after lexer= is an error.</summary>
        STATIC METHOD Of(args AS STRING[]) AS STRING
            FOREACH VAR a IN args
                IF a:StartsWith("lexer=", StringComparison.Ordinal)
                    VAR lexerName := a:Substring(6)
                    IF lexerName != "native" .AND. lexerName != "antlr"
                        THROW Exception{"unknown lexer argument " + a}
                    ENDIF
                    RETURN lexerName
                ENDIF
            NEXT
            RETURN ""

        /// <summary>
        /// ParseText(text, options, mode, path) as a call: for lexer "" the public overload with the path (withPath) or without it,
        /// else the internal overload (text, options, mode, path, skipBodies FALSE, XsUdcRulesMode.Build, XsLexerKind of lexer).
        /// </summary>
        STATIC METHOD Resolve(asm AS Assembly, lexer AS STRING, withPath AS LOGIC) AS ParseCall
            VAR sourceTextType := asm:GetType("LanguageService.CodeAnalysis.Text.SourceText", TRUE)
            VAR optionsType := asm:GetType("LanguageService.CodeAnalysis.XSharp.XSharpParseOptions", TRUE)
            VAR treeType := asm:GetType("XSharp.Syntax.XsSyntaxTree", TRUE)
            VAR modeType := asm:GetType("XSharp.Syntax.XsParseMode", TRUE)
            IF lexer == ""
                VAR types := IIF(withPath, <Type>{sourceTextType, optionsType, modeType, typeof(STRING)}, <Type>{sourceTextType, optionsType, modeType})
                RETURN ParseCall{treeType:GetMethod("ParseText", BindingFlags.Public | BindingFlags.Static, NULL, types, NULL), withPath, NULL, NULL}
            ENDIF
            VAR udcType := asm:GetType("XSharp.Syntax.InternalSyntax.XsUdcRulesMode", TRUE)
            VAR kindType := asm:GetType("XSharp.Syntax.InternalSyntax.XsLexerKind", TRUE)
            VAR internalParse := treeType:GetMethod("ParseText", BindingFlags.NonPublic | BindingFlags.Static, NULL, ;
                <Type>{sourceTextType, optionsType, modeType, typeof(STRING), typeof(LOGIC), udcType, kindType}, NULL)
            IF internalParse == NULL
                THROW Exception{"the internal 7-parameter XsSyntaxTree.ParseText was not found"}
            ENDIF
            RETURN ParseCall{internalParse, TRUE, Enum.Parse(udcType, "Build"), Enum.Parse(kindType, IIF(lexer == "native", "Native", "Antlr"))}
    END CLASS

    /// <summary>One resolved ParseText overload (see <see cref="LexerSwitch.Resolve"/>).</summary>
    CLASS ParseCall
        PRIVATE _method AS MethodInfo
        PRIVATE _withPath AS LOGIC
        PRIVATE _udc AS OBJECT
        PRIVATE _kind AS OBJECT

        CONSTRUCTOR(parseMethod AS MethodInfo, withPath AS LOGIC, udc AS OBJECT, kind AS OBJECT)
            SELF:_method := parseMethod
            SELF:_withPath := withPath
            SELF:_udc := udc
            SELF:_kind := kind

        /// <summary>The tree of text; path is ignored by the overload without a path.</summary>
        METHOD Invoke(text AS OBJECT, options AS OBJECT, mode AS OBJECT, path AS STRING) AS OBJECT
            IF SELF:_kind != NULL
                RETURN SELF:_method:Invoke(NULL, <OBJECT>{text, options, mode, path, FALSE, SELF:_udc, SELF:_kind})
            ENDIF
            IF SELF:_withPath
                RETURN SELF:_method:Invoke(NULL, <OBJECT>{text, options, mode, path})
            ENDIF
            RETURN SELF:_method:Invoke(NULL, <OBJECT>{text, options, mode})
    END CLASS

    /// <summary>Load time of XSharp.CodeAnalysis in a fresh net472 process (no VSParser / CodeModel types are used here).</summary>
    CLASS CodeAnalysisLoad
        STATIC PRIVATE _probeDir AS STRING

        /// <summary>Resolves missing dependencies of XSharp.CodeAnalysis from probeDir (newkeystroke).</summary>
        STATIC METHOD UseProbeDir(probeDir AS STRING) AS VOID
            _probeDir := probeDir
            AppDomain.CurrentDomain:AssemblyResolve += { sender, e => Resolve(e:Name) }

        STATIC METHOD Run(args AS STRING[]) AS INT
            _probeDir := args[2]
            AppDomain.CurrentDomain:AssemblyResolve += { sender, e => Resolve(e:Name) }
            VAR source := e"FUNCTION Start() AS VOID\r\n    LOCAL x AS INT\r\n    x := 1\r\n    IF x > 0\r\n        x := x + 1\r\n    ENDIF\r\n    RETURN\r\n\r\nFUNCTION Two() AS INT\r\n    RETURN 2\r\n"
            VAR sw := Stopwatch.StartNew()
            VAR asm := Assembly.LoadFrom(args[1])
            VAR loadFromMs := sw:Elapsed:TotalMilliseconds
            VAR sourceTextType := asm:GetType("LanguageService.CodeAnalysis.Text.SourceText", TRUE)
            VAR optionsType := asm:GetType("LanguageService.CodeAnalysis.XSharp.XSharpParseOptions", TRUE)
            VAR treeType := asm:GetType("XSharp.Syntax.XsSyntaxTree", TRUE)
            VAR modeType := asm:GetType("XSharp.Syntax.XsParseMode", TRUE)
            // SourceText.From(string text, Encoding encoding = null, SourceHashAlgorithm checksumAlgorithm = Sha1)
            LOCAL fromMethod := NULL AS MethodInfo
            FOREACH VAR m IN sourceTextType:GetMethods(BindingFlags.Public | BindingFlags.Static)
                IF m:Name == "From" .AND. m:GetParameters():Length == 3 .AND. m:GetParameters()[0]:ParameterType == typeof(STRING)
                    fromMethod := m
                ENDIF
            NEXT
            VAR fromParams := fromMethod:GetParameters()
            VAR fromArgs := OBJECT[]{fromParams:Length}
            FOR VAR i := 0 TO fromParams:Length - 1
                fromArgs[i] := IIF(fromParams[i]:HasDefaultValue, fromParams[i]:DefaultValue, NULL)
            NEXT
            fromArgs[0] := source
            VAR text := fromMethod:Invoke(NULL, fromArgs)
            VAR options := optionsType:GetProperty("Default", BindingFlags.Public | BindingFlags.Static):GetValue(NULL)
            // ParseText(SourceText, XSharpParseOptions, XsParseMode); a by-name lookup is ambiguous with the overload that takes a path
            VAR parseText := treeType:GetMethod("ParseText", BindingFlags.Public | BindingFlags.Static, NULL, <Type>{sourceTextType, optionsType, modeType}, NULL)
            VAR tree := parseText:Invoke(NULL, <OBJECT>{text, options, Enum.ToObject(modeType, 0)})
            sw:Stop()
            VAR totalMs := sw:Elapsed:TotalMilliseconds
            VAR length := (INT) treeType:GetProperty("Length"):GetValue(tree)
            LOCAL vsParserLoaded := FALSE AS LOGIC
            FOREACH VAR loaded IN AppDomain.CurrentDomain:GetAssemblies()
                VAR name := loaded:GetName():Name
                IF name == "XSharp.VSParser" .OR. name == "XSharp.CodeModel"
                    vsParserLoaded := TRUE
                ENDIF
            NEXT
            VAR sb := StringBuilder{}
            sb:Append("{")
            sb:Append(e"\"loadAndFirstParseMs\": "):Append(Json.Num(totalMs))
            sb:Append(e", \"loadFromMs\": "):Append(Json.Num(loadFromMs))
            sb:Append(e", \"treeLength\": "):Append(length)
            sb:Append(e", \"sourceLength\": "):Append(source:Length)
            sb:Append(e", \"vsParserOrCodeModelLoaded\": "):Append(IIF(vsParserLoaded, "true", "false"))
            sb:Append(e", \"codeAnalysis\": "):Append(Json.Str(asm:Location))
            sb:Append(e", \"runtime\": "):Append(Json.Str(System.Runtime.InteropServices.RuntimeInformation.FrameworkDescription))
            sb:Append(", "):Append(Json.Process())
            sb:Append("}")
            Console.WriteLine(sb:ToString())
            RETURN 0

        /// <summary>
        /// newparse: full-corpus passes of XsSyntaxTree.ParseText on .NET Framework, from the netstandard2.0
        /// XSharp.CodeAnalysis.dll (by reflection, one Invoke per file). Same method as the parse command: files
        /// pre-read, warm-up passes, median of the measured passes. No VSParser or CodeModel type is touched.
        /// </summary>
        STATIC METHOD RunParse(args AS STRING[]) AS INT
            _probeDir := args[2]
            AppDomain.CurrentDomain:AssemblyResolve += { sender, e => Resolve(e:Name) }
            VAR warmups := IIF(args:Length > 4, Int32.Parse(args[4], CultureInfo.InvariantCulture), 3)
            VAR runs    := IIF(args:Length > 5, Int32.Parse(args[5], CultureInfo.InvariantCulture), 10)
            VAR asm := Assembly.LoadFrom(args[1])
            VAR sourceTextType := asm:GetType("LanguageService.CodeAnalysis.Text.SourceText", TRUE)
            VAR optionsType := asm:GetType("LanguageService.CodeAnalysis.XSharp.XSharpParseOptions", TRUE)
            VAR specificType := asm:GetType("LanguageService.CodeAnalysis.XSharp.XSharpSpecificCompilationOptions", TRUE)
            VAR dialectType := asm:GetType("LanguageService.CodeAnalysis.XSharp.XSharpDialect", TRUE)
            VAR treeType := asm:GetType("XSharp.Syntax.XsSyntaxTree", TRUE)
            VAR modeType := asm:GetType("XSharp.Syntax.XsParseMode", TRUE)
            LOCAL fromMethod := NULL AS MethodInfo
            FOREACH VAR m IN sourceTextType:GetMethods(BindingFlags.Public | BindingFlags.Static)
                IF m:Name == "From" .AND. m:GetParameters():Length == 3 .AND. m:GetParameters()[0]:ParameterType == typeof(STRING)
                    fromMethod := m
                ENDIF
            NEXT
            VAR fromParams := fromMethod:GetParameters()
            VAR fromArgs := OBJECT[]{fromParams:Length}
            FOR VAR i := 0 TO fromParams:Length - 1
                fromArgs[i] := IIF(fromParams[i]:HasDefaultValue, fromParams[i]:DefaultValue, NULL)
            NEXT
            VAR coreOptions := optionsType:GetProperty("Default", BindingFlags.Public | BindingFlags.Static):GetValue(NULL)
            // VO options: XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = VO }); the setter is internal
            VAR specific := Activator.CreateInstance(specificType)
            specificType:GetProperty("Dialect"):GetSetMethod(TRUE):Invoke(specific, <OBJECT>{Enum.Parse(dialectType, "VO")})
            VAR voOptions := optionsType:GetMethod("WithXSharpSpecificOptions"):Invoke(coreOptions, <OBJECT>{specific})
            // ParseText(SourceText, XSharpParseOptions, XsParseMode, STRING path): the full parse with the file's path, as in the editor
            // lexer=native|antlr: the internal 7-parameter overload; without it today's public overload
            VAR parseText := LexerSwitch.Resolve(asm, LexerSwitch.Of(args), TRUE)
            VAR ideMode := Enum.ToObject(modeType, 0)

            VAR sources := List<STRING>{}
            VAR paths := List<STRING>{}
            VAR options := List<OBJECT>{}
            FOREACH VAR line IN File.ReadAllLines(args[3])
                IF String.IsNullOrWhiteSpace(line)
                    LOOP
                ENDIF
                VAR parts := line:Split(<CHAR>{c'\t'})
                sources:Add(File.ReadAllText(parts[0]))
                paths:Add(Path.GetFullPath(parts[0]))
                options:Add(IIF(String.Equals(parts[1], "VO", StringComparison.OrdinalIgnoreCase), voOptions, coreOptions))
            NEXT

            LOCAL failures := 0 AS INT
            VAR passRuns := List<REAL8>{}
            FOR VAR pass := 1 TO warmups + runs
                failures := 0
                VAR sw := Stopwatch.StartNew()
                FOR VAR i := 0 TO sources:Count - 1
                    TRY
                        fromArgs[0] := sources[i]
                        VAR text := fromMethod:Invoke(NULL, fromArgs)
                        parseText:Invoke(text, options[i], ideMode, paths[i])
                    CATCH
                        failures++
                    END TRY
                NEXT
                sw:Stop()
                IF pass > warmups
                    passRuns:Add(sw:Elapsed:TotalMilliseconds)
                ENDIF
            NEXT
            LOCAL vsParserLoaded := FALSE AS LOGIC
            FOREACH VAR loaded IN AppDomain.CurrentDomain:GetAssemblies()
                VAR name := loaded:GetName():Name
                IF name == "XSharp.VSParser" .OR. name == "XSharp.CodeModel"
                    vsParserLoaded := TRUE
                ENDIF
            NEXT
            VAR sb := StringBuilder{}
            sb:Append("{")
            sb:Append(e"\"files\": "):Append(sources:Count)
            sb:Append(e", \"newParserMs\": "):Append(Json.Num(Json.Median(passRuns)))
            sb:Append(e", \"newParserRunsMs\": "):Append(Json.List(passRuns))
            sb:Append(e", \"failures\": "):Append(failures)
            sb:Append(e", \"vsParserOrCodeModelLoaded\": "):Append(IIF(vsParserLoaded, "true", "false"))
            sb:Append(e", \"codeAnalysis\": "):Append(Json.Str(asm:Location))
            sb:Append(e", \"runtime\": "):Append(Json.Str(System.Runtime.InteropServices.RuntimeInformation.FrameworkDescription))
            sb:Append(", "):Append(Json.Process())
            sb:Append("}")
            Console.WriteLine(sb:ToString())
            RETURN 0

        STATIC METHOD Resolve(fullName AS STRING) AS Assembly
            VAR name := AssemblyName{fullName}:Name
            VAR candidate := Path.Combine(_probeDir, name + ".dll")
            IF File.Exists(candidate)
                RETURN Assembly.LoadFrom(candidate)
            ENDIF
            RETURN NULL
    END CLASS

    /// <summary>One document of a keystroke edit list.</summary>
    CLASS KeystrokeDoc
        PUBLIC Name AS STRING
        PUBLIC FilePath AS STRING
        PUBLIC Dialect AS STRING
        PUBLIC Text AS STRING
    END CLASS

    /// <summary>One edit of a keystroke edit list: an insert; Timed is FALSE for the warm-up edits.</summary>
    CLASS KeystrokeEdit
        PUBLIC Doc AS INT
        PUBLIC Position AS INT
        PUBLIC Insert AS STRING
        PUBLIC Timed AS LOGIC
    END CLASS

    /// <summary>
    /// One timed edit: total time, the time of one part (lex, or GetParseDiagnostics), GC collections, outcome.
    /// Gen0..Gen2 count the collections of the whole edit; Gen0d..Gen2d those inside GetParseDiagnostics (new parser only).
    /// </summary>
    CLASS KeystrokeRow
        PUBLIC Doc AS INT
        PUBLIC Position AS INT
        PUBLIC Ms AS REAL8
        PUBLIC PartMs AS REAL8
        PUBLIC Gen0 AS INT
        PUBLIC Gen1 AS INT
        PUBLIC Gen2 AS INT
        PUBLIC Gen0d AS INT
        PUBLIC Gen1d AS INT
        PUBLIC Gen2d AS INT
        PUBLIC Outcome AS STRING
    END CLASS

    /// <summary>keystroke and newkeystroke: per-keystroke timing of the gate edits on .NET Framework.</summary>
    CLASS Keystroke
        STATIC METHOD ReadEdits(path AS STRING, docs AS List<KeystrokeDoc>, edits AS List<KeystrokeEdit>) AS VOID
            FOREACH VAR line IN File.ReadAllLines(path)
                IF String.IsNullOrWhiteSpace(line)
                    LOOP
                ENDIF
                VAR parts := line:Split(<CHAR>{c'\t'})
                IF parts[0] == "doc"
                    VAR doc := KeystrokeDoc{}
                    doc:Name := parts[1]
                    doc:FilePath := parts[2]
                    doc:Dialect := parts[3]
                    doc:Text := File.ReadAllText(parts[2])
                    IF doc:Text:Length != Int32.Parse(parts[4], CultureInfo.InvariantCulture)
                        THROW Exception{"the text of " + parts[2] + " does not have the length of the edit list"}
                    ENDIF
                    docs:Add(doc)
                ELSE
                    VAR edit := KeystrokeEdit{}
                    edit:Timed := parts[0] == "E"
                    edit:Doc := Int32.Parse(parts[1], CultureInfo.InvariantCulture)
                    edit:Position := Int32.Parse(parts[2], CultureInfo.InvariantCulture)
                    edit:Insert := parts[3]
                    edits:Add(edit)
                ENDIF
            NEXT

        /// <summary>The old editor path: SourceWalker.Lex of the whole new text + XsParser.Parse(tokens, TRUE, FALSE).</summary>
        STATIC METHOD RunOld(args AS STRING[]) AS INT
            VAR docs := List<KeystrokeDoc>{}
            VAR edits := List<KeystrokeEdit>{}
            ReadEdits(args[1], docs, edits)
            VAR files := List<XSharpModel.XFile>{}
            FOREACH VAR doc IN docs
                files:Add(BaselineModel.FileFor(doc:FilePath, doc:Dialect))
            NEXT
            VAR rows := List<KeystrokeRow>{}
            FOREACH VAR edit IN edits
                VAR source := docs[edit:Doc]:Text:Insert(edit:Position, edit:Insert)
                VAR file := files[edit:Doc]
                VAR g0 := GC.CollectionCount(0)
                VAR g1 := GC.CollectionCount(1)
                VAR g2 := GC.CollectionCount(2)
                VAR sw := Stopwatch.StartNew()
                VAR tokens := BaselineModel.Lex(file, source)
                VAR lexMs := sw:Elapsed:TotalMilliseconds
                IF tokens == NULL
                    THROW Exception{"no token stream for " + docs[edit:Doc]:FilePath}
                ENDIF
                VAR parser := XSharpModel.XsParser{file, file:Project:ParseOptions:Dialect}
                parser:SaveToDisk := FALSE
                parser:Parse(tokens, TRUE, FALSE)
                sw:Stop()
                IF edit:Timed
                    VAR row := KeystrokeRow{}
                    row:Doc := edit:Doc
                    row:Position := edit:Position
                    row:Ms := sw:Elapsed:TotalMilliseconds
                    row:PartMs := lexMs
                    row:Gen0 := GC.CollectionCount(0) - g0
                    row:Gen1 := GC.CollectionCount(1) - g1
                    row:Gen2 := GC.CollectionCount(2) - g2
                    row:Outcome := ""
                    rows:Add(row)
                ENDIF
            NEXT
            WriteCsv(args[2], docs, rows, FALSE)
            VAR total := List<REAL8>{}
            VAR lex := List<REAL8>{}
            VAR parse := List<REAL8>{}
            FOREACH VAR row IN rows
                total:Add(row:Ms)
                lex:Add(row:PartMs)
                parse:Add(row:Ms - row:PartMs)
            NEXT
            VAR sb := StringBuilder{}
            sb:Append("{")
            sb:Append(e"\"edits\": "):Append(rows:Count)
            sb:Append(e", \"lexPlusParse\": "):Append(Json.Dist(total))
            sb:Append(e", \"lexOnly\": "):Append(Json.Dist(lex))
            sb:Append(e", \"parseOnly\": "):Append(Json.Dist(parse))
            sb:Append(e", \"perDoc\": "):Append(PerDoc(docs, rows, FALSE))
            sb:Append(e", \"editsWithGc\": "):Append(CountGc(rows))
            sb:Append(e", \"runtime\": "):Append(Json.Str(System.Runtime.InteropServices.RuntimeInformation.FrameworkDescription))
            sb:Append(e", \"is64Bit\": "):Append(IIF(Environment.Is64BitProcess, "true", "false"))
            sb:Append(e", \"vsParser\": "):Append(Json.Str(typeof(XSharpModel.XsParser):Assembly:Location))
            sb:Append(e", \"vsParserLexer\": "):Append(Json.Str(typeof(LanguageService.CodeAnalysis.XSharp.XSharpParseOptions):Assembly:Location))
            sb:Append(", "):Append(Json.Process())
            sb:Append("}")
            Console.WriteLine(sb:ToString())
            RETURN 0

        /// <summary>
        /// The new parser: WithChangedText on the full-parse tree, then GetParseDiagnostics of the new tree (by reflection).
        /// With args[5] "chain" each edit starts from the previous edit's text and tree of the document (editor pattern), and
        /// each insert is undone untimed after it.
        /// </summary>
        STATIC METHOD RunNew(args AS STRING[]) AS INT
            LOCAL chained := FALSE AS LOGIC
            // after the four fixed arguments: "chain" and/or lexer=native|antlr
            FOR VAR a := 5 TO args:Length - 1
                IF args[a] == "chain"
                    chained := TRUE
                ELSEIF ! args[a]:StartsWith("lexer=", StringComparison.Ordinal)
                    THROW Exception{"newkeystroke: unknown argument " + args[a]}
                ENDIF
            NEXT
            VAR lexerName := LexerSwitch.Of(args)
            CodeAnalysisLoad.UseProbeDir(args[2])
            VAR docs := List<KeystrokeDoc>{}
            VAR edits := List<KeystrokeEdit>{}
            ReadEdits(args[3], docs, edits)
            VAR asm := Assembly.LoadFrom(args[1])
            VAR sourceTextType := asm:GetType("LanguageService.CodeAnalysis.Text.SourceText", TRUE)
            VAR textSpanType := asm:GetType("LanguageService.CodeAnalysis.Text.TextSpan", TRUE)
            VAR textChangeType := asm:GetType("LanguageService.CodeAnalysis.Text.TextChange", TRUE)
            VAR optionsType := asm:GetType("LanguageService.CodeAnalysis.XSharp.XSharpParseOptions", TRUE)
            VAR specificType := asm:GetType("LanguageService.CodeAnalysis.XSharp.XSharpSpecificCompilationOptions", TRUE)
            VAR dialectType := asm:GetType("LanguageService.CodeAnalysis.XSharp.XSharpDialect", TRUE)
            VAR treeType := asm:GetType("XSharp.Syntax.XsSyntaxTree", TRUE)
            VAR modeType := asm:GetType("XSharp.Syntax.XsParseMode", TRUE)
            LOCAL fromMethod := NULL AS MethodInfo
            FOREACH VAR m IN sourceTextType:GetMethods(BindingFlags.Public | BindingFlags.Static)
                IF m:Name == "From" .AND. m:GetParameters():Length == 3 .AND. m:GetParameters()[0]:ParameterType == typeof(STRING)
                    fromMethod := m
                ENDIF
            NEXT
            VAR fromParams := fromMethod:GetParameters()
            VAR fromArgs := OBJECT[]{fromParams:Length}
            FOR VAR i := 0 TO fromParams:Length - 1
                fromArgs[i] := IIF(fromParams[i]:HasDefaultValue, fromParams[i]:DefaultValue, NULL)
            NEXT
            VAR coreOptions := optionsType:GetProperty("Default", BindingFlags.Public | BindingFlags.Static):GetValue(NULL)
            VAR specific := Activator.CreateInstance(specificType)
            specificType:GetProperty("Dialect"):GetSetMethod(TRUE):Invoke(specific, <OBJECT>{Enum.Parse(dialectType, "VO")})
            VAR voOptions := optionsType:GetMethod("WithXSharpSpecificOptions"):Invoke(coreOptions, <OBJECT>{specific})
            // ParseText(SourceText, XSharpParseOptions, XsParseMode); a by-name lookup is ambiguous with the overload that takes a path
            VAR parseText := LexerSwitch.Resolve(asm, lexerName, FALSE)
            VAR withChanges := sourceTextType:GetMethod("WithChanges", <Type>{textChangeType:MakeArrayType()})
            VAR withChangedText := treeType:GetMethod("WithChangedText", <Type>{sourceTextType})
            VAR getDiagnostics := treeType:GetMethod("GetParseDiagnostics", Type.EmptyTypes)
            VAR outcomeProperty := treeType:GetProperty("LastReparseOutcome", BindingFlags.Instance | BindingFlags.NonPublic)
            VAR textLength := sourceTextType:GetProperty("Length")
            VAR textChar := sourceTextType:GetProperty("Item", typeof(CHAR), <Type>{typeof(INT)})
            VAR ideMode := Enum.ToObject(modeType, 0)

            VAR texts := List<OBJECT>{}
            VAR trees := List<OBJECT>{}
            FOREACH VAR doc IN docs
                fromArgs[0] := doc:Text
                VAR text := fromMethod:Invoke(NULL, fromArgs)
                texts:Add(text)
                trees:Add(parseText:Invoke(text, IIF(String.Equals(doc:Dialect, "VO", StringComparison.OrdinalIgnoreCase), voOptions, coreOptions), ideMode, String.Empty))
            NEXT

            VAR rows := List<KeystrokeRow>{}
            VAR outcomes := Dictionary<STRING, INT>{}
            FOREACH VAR edit IN edits
                VAR position := edit:Position
                IF chained
                    // guards (the undo below restores the text, so the bench's lists never reach them): a position beyond the
                    // current text goes to its end, one between CR and LF in front of the CR
                    VAR current := texts[edit:Doc]
                    VAR length := (INT) textLength:GetValue(current)
                    position := Math.Min(position, length)
                    IF position > 0 .AND. position < length .AND. (CHAR) textChar:GetValue(current, <OBJECT>{position - 1}) == c'\r' ;
                        .AND. (CHAR) textChar:GetValue(current, <OBJECT>{position}) == c'\n'
                        position--
                    ENDIF
                ENDIF
                VAR span := Activator.CreateInstance(textSpanType, <OBJECT>{position, 0})
                VAR change := Activator.CreateInstance(textChangeType, <OBJECT>{span, edit:Insert})
                VAR changes := System.Array.CreateInstance(textChangeType, 1)
                changes:SetValue(change, 0)
                VAR newText := withChanges:Invoke(texts[edit:Doc], <OBJECT>{changes})
                VAR callArgs := <OBJECT>{newText}
                VAR tree := trees[edit:Doc]
                VAR g0 := GC.CollectionCount(0)
                VAR g1 := GC.CollectionCount(1)
                VAR g2 := GC.CollectionCount(2)
                VAR sw := Stopwatch.StartNew()
                VAR newTree := withChangedText:Invoke(tree, callArgs)
                sw:Stop()
                // The counts between the calls attribute each collection to WithChangedText or GetParseDiagnostics
                VAR d0 := GC.CollectionCount(0)
                VAR d1 := GC.CollectionCount(1)
                VAR d2 := GC.CollectionCount(2)
                VAR swDiag := Stopwatch.StartNew()
                getDiagnostics:Invoke(newTree, NULL)
                swDiag:Stop()
                VAR e0 := GC.CollectionCount(0)
                VAR e1 := GC.CollectionCount(1)
                VAR e2 := GC.CollectionCount(2)
                IF edit:Timed
                    VAR row := KeystrokeRow{}
                    row:Doc := edit:Doc
                    row:Position := position
                    row:Ms := sw:Elapsed:TotalMilliseconds
                    row:PartMs := swDiag:Elapsed:TotalMilliseconds
                    row:Gen0 := e0 - g0
                    row:Gen1 := e1 - g1
                    row:Gen2 := e2 - g2
                    row:Gen0d := e0 - d0
                    row:Gen1d := e1 - d1
                    row:Gen2d := e2 - d2
                    row:Outcome := outcomeProperty:GetValue(newTree):ToString()
                    rows:Add(row)
                    LOCAL count AS INT
                    outcomes:TryGetValue(row:Outcome, OUT count)
                    outcomes[row:Outcome] := count + 1
                ENDIF
                IF chained
                    // The insert is undone untimed (an editor's Backspace, with its diagnostics), so the next insert starts
                    // from the original text again and from the chained tree; the text collects no syntax errors
                    VAR undoSpan := Activator.CreateInstance(textSpanType, <OBJECT>{position, edit:Insert:Length})
                    VAR undoChange := Activator.CreateInstance(textChangeType, <OBJECT>{undoSpan, ""})
                    VAR undoChanges := System.Array.CreateInstance(textChangeType, 1)
                    undoChanges:SetValue(undoChange, 0)
                    VAR undoText := withChanges:Invoke(newText, <OBJECT>{undoChanges})
                    VAR undoTree := withChangedText:Invoke(newTree, <OBJECT>{undoText})
                    getDiagnostics:Invoke(undoTree, NULL)
                    texts[edit:Doc] := undoText
                    trees[edit:Doc] := undoTree
                ENDIF
            NEXT
            WriteCsv(args[4], docs, rows, TRUE)
            // the undos must have restored every text (a full comparison, outside the timed parts)
            LOCAL restored := TRUE AS LOGIC
            FOR VAR d := 0 TO docs:Count - 1
                IF ! String.Equals(texts[d]:ToString(), docs[d]:Text, StringComparison.Ordinal)
                    restored := FALSE
                ENDIF
            NEXT

            // cost of one MethodInfo.Invoke (the timed calls go through reflection): median of 5 x 100,000 calls of a getter
            VAR getter := treeType:GetProperty("Length"):GetGetMethod()
            VAR invokeRuns := List<REAL8>{}
            FOR VAR run := 1 TO 5
                VAR swInvoke := Stopwatch.StartNew()
                FOR VAR i := 1 TO 100000
                    getter:Invoke(trees[0], NULL)
                NEXT
                swInvoke:Stop()
                invokeRuns:Add(swInvoke:Elapsed:TotalMilliseconds * 1000 / 100000)
            NEXT

            VAR incremental := List<REAL8>{}
            VAR withDiagnostics := List<REAL8>{}
            VAR diagnosticsOnly := List<REAL8>{}
            FOREACH VAR row IN rows
                incremental:Add(row:Ms)
                withDiagnostics:Add(row:Ms + row:PartMs)
                diagnosticsOnly:Add(row:PartMs)
            NEXT
            VAR sb := StringBuilder{}
            sb:Append("{")
            sb:Append(e"\"pattern\": "):Append(Json.Str(IIF(chained, "chained", "fixed")))
            IF chained
                sb:Append(e", \"chainEdit\": \"insert-undo\", \"chainRestored\": "):Append(IIF(restored, "true", "false"))
            ENDIF
            sb:Append(e", \"edits\": "):Append(rows:Count)
            sb:Append(e", \"withChangedText\": "):Append(Json.Dist(incremental))
            sb:Append(e", \"withDiagnostics\": "):Append(Json.Dist(withDiagnostics))
            sb:Append(e", \"diagnosticsOnly\": "):Append(Json.Dist(diagnosticsOnly))
            sb:Append(e", \"perDoc\": "):Append(PerDoc(docs, rows, TRUE))
            sb:Append(", "):Append(Breakdown(rows))
            sb:Append(e", \"outcomes\": {")
            LOCAL first := TRUE AS LOGIC
            FOREACH VAR pair IN outcomes
                sb:Append(IIF(first, "", ", ")):Append(Json.Str(pair:Key)):Append(": "):Append(pair:Value)
                first := FALSE
            NEXT
            sb:Append("}")
            sb:Append(e", \"editsWithGc\": "):Append(CountGc(rows))
            sb:Append(e", \"reflectionInvokeUs\": "):Append(Json.Num(Json.Median(invokeRuns)))
            sb:Append(e", \"runtime\": "):Append(Json.Str(System.Runtime.InteropServices.RuntimeInformation.FrameworkDescription))
            sb:Append(e", \"is64Bit\": "):Append(IIF(Environment.Is64BitProcess, "true", "false"))
            sb:Append(e", \"codeAnalysis\": "):Append(Json.Str(asm:Location))
            sb:Append(", "):Append(Json.Process())
            sb:Append("}")
            Console.WriteLine(sb:ToString())
            RETURN 0

        /// <summary>Per document: the distribution of the total time (with GetParseDiagnostics for the new parser: withDiagnostics too).</summary>
        STATIC METHOD PerDoc(docs AS List<KeystrokeDoc>, rows AS List<KeystrokeRow>, newParser AS LOGIC) AS STRING
            VAR sb := StringBuilder{}
            sb:Append("{")
            FOR VAR d := 0 TO docs:Count - 1
                VAR total := List<REAL8>{}
                VAR sum := List<REAL8>{}
                VAR docRows := List<KeystrokeRow>{}
                FOREACH VAR row IN rows
                    IF row:Doc == d
                        total:Add(row:Ms)
                        sum:Add(row:Ms + row:PartMs)
                        docRows:Add(row)
                    ENDIF
                NEXT
                sb:Append(IIF(d > 0, ", ", "")):Append(Json.Str(docs[d]:Name)):Append(": ")
                IF newParser
                    sb:Append(e"{\"withChangedText\": "):Append(Json.Dist(total)):Append(e", \"withDiagnostics\": "):Append(Json.Dist(sum))
                    sb:Append(", "):Append(Breakdown(docRows)):Append("}")
                ELSE
                    sb:Append(Json.Dist(total))
                ENDIF
            NEXT
            sb:Append("}")
            RETURN sb:ToString()

        /// <summary>{"edits": n, "withChangedText": Dist, "withDiagnostics": Dist} of a set of rows (zero distributions for no row).</summary>
        STATIC PRIVATE METHOD EditsDist(rows AS List<KeystrokeRow>) AS STRING
            VAR total := List<REAL8>{}
            VAR sum := List<REAL8>{}
            FOREACH VAR row IN rows
                total:Add(row:Ms)
                sum:Add(row:Ms + row:PartMs)
            NEXT
            RETURN e"{\"edits\": " + rows:Count:ToString() + e", \"withChangedText\": " + Json.Dist(total) + e", \"withDiagnostics\": " + Json.Dist(sum) + "}"

        /// <summary>
        /// The members "byOutcome" (only the outcomes that occurred), "withoutGc" (the edits with Gen0 + Gen1 + Gen2 == 0),
        /// "gcEdits" (edits with a collection of that generation), "gcEditsInReparse" and "gcEditsInDiagnostics" (the same,
        /// counted per call) and "withoutGcInReparse" (the edits without a collection inside WithChangedText) of a set of
        /// rows, without the enclosing braces.
        /// </summary>
        STATIC METHOD Breakdown(rows AS List<KeystrokeRow>) AS STRING
            VAR byOutcome := Dictionary<STRING, List<KeystrokeRow>>{StringComparer.Ordinal}
            VAR withoutGc := List<KeystrokeRow>{}
            VAR withoutGcInReparse := List<KeystrokeRow>{}
            LOCAL anyGc := 0 AS INT
            LOCAL gen0 := 0 AS INT
            LOCAL gen1 := 0 AS INT
            LOCAL gen2 := 0 AS INT
            FOREACH VAR row IN rows
                LOCAL bucket AS List<KeystrokeRow>
                IF ! byOutcome:TryGetValue(row:Outcome, OUT bucket)
                    bucket := List<KeystrokeRow>{}
                    byOutcome[row:Outcome] := bucket
                ENDIF
                bucket:Add(row)
                IF row:Gen0 + row:Gen1 + row:Gen2 == 0
                    withoutGc:Add(row)
                ELSE
                    anyGc++
                ENDIF
                IF row:Gen0 > 0
                    gen0++
                ENDIF
                IF row:Gen1 > 0
                    gen1++
                ENDIF
                IF row:Gen2 > 0
                    gen2++
                ENDIF
                IF (row:Gen0 - row:Gen0d) + (row:Gen1 - row:Gen1d) + (row:Gen2 - row:Gen2d) == 0
                    withoutGcInReparse:Add(row)
                ENDIF
            NEXT
            VAR names := List<STRING>{byOutcome:Keys}
            names:Sort(StringComparer.Ordinal)
            VAR sb := StringBuilder{}
            sb:Append(e"\"byOutcome\": {")
            FOR VAR i := 0 TO names:Count - 1
                sb:Append(IIF(i > 0, ", ", "")):Append(Json.Str(names[i])):Append(": "):Append(EditsDist(byOutcome[names[i]]))
            NEXT
            sb:Append("}")
            sb:Append(e", \"withoutGc\": "):Append(EditsDist(withoutGc))
            sb:Append(e", \"gcEdits\": {\"any\": "):Append(anyGc):Append(e", \"gen0\": "):Append(gen0)
            sb:Append(e", \"gen1\": "):Append(gen1):Append(e", \"gen2\": "):Append(gen2):Append("}")
            sb:Append(e", \"gcEditsInReparse\": "):Append(GcEditsInCall(rows, FALSE))
            sb:Append(e", \"gcEditsInDiagnostics\": "):Append(GcEditsInCall(rows, TRUE))
            sb:Append(e", \"withoutGcInReparse\": "):Append(EditsDist(withoutGcInReparse))
            RETURN sb:ToString()

        /// <summary>
        /// {"any", "gen0", "gen1", "gen2"}: the edits with a collection inside GetParseDiagnostics (diagnostics) or inside
        /// WithChangedText (the collections of the whole edit minus those of GetParseDiagnostics), counted as gcEdits is.
        /// </summary>
        STATIC PRIVATE METHOD GcEditsInCall(rows AS List<KeystrokeRow>, diagnostics AS LOGIC) AS STRING
            LOCAL anyGc := 0 AS INT
            LOCAL gen0 := 0 AS INT
            LOCAL gen1 := 0 AS INT
            LOCAL gen2 := 0 AS INT
            FOREACH VAR row IN rows
                VAR c0 := IIF(diagnostics, row:Gen0d, row:Gen0 - row:Gen0d)
                VAR c1 := IIF(diagnostics, row:Gen1d, row:Gen1 - row:Gen1d)
                VAR c2 := IIF(diagnostics, row:Gen2d, row:Gen2 - row:Gen2d)
                IF c0 + c1 + c2 > 0
                    anyGc++
                ENDIF
                IF c0 > 0
                    gen0++
                ENDIF
                IF c1 > 0
                    gen1++
                ENDIF
                IF c2 > 0
                    gen2++
                ENDIF
            NEXT
            RETURN e"{\"any\": " + anyGc:ToString() + e", \"gen0\": " + gen0:ToString() + e", \"gen1\": " + gen1:ToString() + e", \"gen2\": " + gen2:ToString() + "}"

        /// <summary>
        /// breakdown &lt;csv&gt;: the Breakdown members of the rows of a keystroke-new.csv, for a deterministic test of
        /// the counts; a CSV without the per-call columns (the old path's keystroke.csv) is refused instead of read as zeros.
        /// </summary>
        STATIC METHOD RunBreakdown(args AS STRING[]) AS INT
            VAR lines := File.ReadAllLines(args[1])
            VAR header := List<STRING>{lines[0]:Split(<CHAR>{c';'})}
            FOREACH VAR name IN <STRING>{"ms", "partMs", "gen0", "gen1", "gen2", "outcome", "gen0d", "gen1d", "gen2d"}
                IF ! header:Contains(name)
                    Console.Error:WriteLine("breakdown: " + args[1] + " has no column " + name)
                    RETURN 1
                ENDIF
            NEXT
            VAR rows := List<KeystrokeRow>{}
            FOR VAR i := 1 TO lines:Length - 1
                IF String.IsNullOrWhiteSpace(lines[i])
                    LOOP
                ENDIF
                VAR parts := lines[i]:Split(<CHAR>{c';'})
                VAR row := KeystrokeRow{}
                row:Ms := Double.Parse(parts[header:IndexOf("ms")], CultureInfo.InvariantCulture)
                row:PartMs := Double.Parse(parts[header:IndexOf("partMs")], CultureInfo.InvariantCulture)
                row:Gen0 := Int32.Parse(parts[header:IndexOf("gen0")], CultureInfo.InvariantCulture)
                row:Gen1 := Int32.Parse(parts[header:IndexOf("gen1")], CultureInfo.InvariantCulture)
                row:Gen2 := Int32.Parse(parts[header:IndexOf("gen2")], CultureInfo.InvariantCulture)
                row:Gen0d := Int32.Parse(parts[header:IndexOf("gen0d")], CultureInfo.InvariantCulture)
                row:Gen1d := Int32.Parse(parts[header:IndexOf("gen1d")], CultureInfo.InvariantCulture)
                row:Gen2d := Int32.Parse(parts[header:IndexOf("gen2d")], CultureInfo.InvariantCulture)
                row:Outcome := parts[header:IndexOf("outcome")]
                rows:Add(row)
            NEXT
            Console.WriteLine("{" + Breakdown(rows) + "}")
            RETURN 0

        STATIC METHOD CountGc(rows AS List<KeystrokeRow>) AS INT
            LOCAL count := 0 AS INT
            FOREACH VAR row IN rows
                IF row:Gen0 + row:Gen1 + row:Gen2 > 0
                    count++
                ENDIF
            NEXT
            RETURN count

        /// <summary>The CSV of the timed edits; the new parser's CSV appends the collections inside GetParseDiagnostics.</summary>
        STATIC METHOD WriteCsv(path AS STRING, docs AS List<KeystrokeDoc>, rows AS List<KeystrokeRow>, newParser AS LOGIC) AS VOID
            VAR sb := StringBuilder{}
            sb:Append("index;doc;position;ms;partMs;gen0;gen1;gen2;outcome"):Append(IIF(newParser, e";gen0d;gen1d;gen2d\r\n", e"\r\n"))
            FOR VAR i := 0 TO rows:Count - 1
                VAR row := rows[i]
                sb:Append(i):Append(";"):Append(docs[row:Doc]:Name):Append(";"):Append(row:Position):Append(";")
                sb:Append(Json.Num(row:Ms)):Append(";"):Append(Json.Num(row:PartMs)):Append(";")
                sb:Append(row:Gen0):Append(";"):Append(row:Gen1):Append(";"):Append(row:Gen2):Append(";"):Append(row:Outcome)
                IF newParser
                    sb:Append(";"):Append(row:Gen0d):Append(";"):Append(row:Gen1d):Append(";"):Append(row:Gen2d)
                ENDIF
                sb:Append(e"\r\n")
            NEXT
            File.WriteAllText(path, sb:ToString())
    END CLASS

    /// <summary>One timed insert of facadekeystroke.</summary>
    CLASS FacadeRow
        PUBLIC Doc AS INT
        PUBLIC ReparseMs AS REAL8
        PUBLIC AdapterMs AS REAL8
        PUBLIC TotalMs AS REAL8
        PUBLIC Incremental AS LOGIC
        PUBLIC Gen0 AS INT
        PUBLIC Gen1 AS INT
        PUBLIC Gen2 AS INT
        PUBLIC Reused AS INT
        PUBLIC Built AS INT
        PUBLIC ReuseFallbacks AS INT
        // The collections during the adapter build, and the parts of the build (IdeUpdateStats, in PartNames order)
        PUBLIC AdapterGen0 AS INT
        PUBLIC AdapterGen1 AS INT
        PUBLIC AdapterGen2 AS INT
        PUBLIC Parts AS REAL8[]

        /// <summary>The parts of IdeUpdateStats, as the JSON and CSV name them.</summary>
        STATIC PUBLIC PartNames := <STRING>{"lines", "walk", "build", "shift", "eof", "pseudoJoin", "entityJoin", "followingRule", "blockJoin", "unsupported", "commentSort"} AS STRING[]

        STATIC METHOD PartsOf(stats AS XSharp.Syntax.Ide.IdeUpdateStats) AS REAL8[]
            RETURN <REAL8>{stats:LinesMs, stats:WalkMs, stats:BuildMs, stats:ShiftMs, stats:EofMs, stats:PseudoJoinMs, stats:EntityJoinMs, ;
                stats:FollowingRuleMs, stats:BlockJoinMs, stats:UnsupportedMs, stats:CommentSortMs}
    END CLASS

    /// <summary>facadekeystroke: the insert-undo chain through XsIdeDocument, the facade of the VS code model.</summary>
    CLASS FacadeKeystroke
        STATIC METHOD Run(args AS STRING[]) AS INT
            // the resolver must be in place before the first XSharp.Syntax.Ide type is JIT-compiled (in Measure)
            CodeAnalysisLoad.UseProbeDir(args[1])
            // lexer=antlr switches the native lexer off; native (the product default) without the argument
            RETURN Measure(args[2], args[3], LexerSwitch.Of(args) != "antlr")

        PRIVATE STATIC METHOD Measure(editList AS STRING, csv AS STRING, nativeLexer AS LOGIC) AS INT
            VAR docs := List<KeystrokeDoc>{}
            VAR edits := List<KeystrokeEdit>{}
            Keystroke.ReadEdits(editList, docs, edits)
            VAR documents := List<XSharp.Syntax.Ide.XsIdeDocument>{}
            FOREACH VAR doc IN docs
                VAR options := XSharp.Syntax.Ide.IdeParseOptions{}
                options:Dialect := doc:Dialect
                options:VsValues := <STRING>{"dialect:" + doc:Dialect}
                options:SourcePath := doc:FilePath
                options:Blocks := TRUE
                options:Locals := FALSE
                options:Comments := TRUE
                options:NativeLexer := nativeLexer
                documents:Add(XSharp.Syntax.Ide.XsIdeDocument.Parse(doc:Text, options))
            NEXT
            VAR rows := List<FacadeRow>{}
            FOREACH VAR edit IN edits
                // the text is the original before every insert (the undo restores it), so the guards of newkeystroke chain
                // can use the document's original text
                VAR text := docs[edit:Doc]:Text
                VAR position := Math.Min(edit:Position, text:Length)
                IF position > 0 .AND. position < text:Length .AND. text[position - 1] == c'\r' .AND. text[position] == c'\n'
                    position--
                ENDIF
                VAR document := documents[edit:Doc]
                VAR insert := <XSharp.Syntax.Ide.IdeTextChange>{XSharp.Syntax.Ide.IdeTextChange{position, 0, edit:Insert}}
                VAR sw := Stopwatch.StartNew()
                VAR result := document:Update(insert)
                sw:Stop()
                IF ! String.IsNullOrEmpty(result:File:Crash)
                    THROW Exception{"facadekeystroke: the facade failed on " + docs[edit:Doc]:FilePath + ": " + result:File:Crash}
                ENDIF
                IF edit:Timed
                    VAR row := FacadeRow{}
                    row:Doc := edit:Doc
                    row:ReparseMs := result:Stats:ReparseMs
                    row:AdapterMs := result:Stats:AdapterMs
                    row:TotalMs := sw:Elapsed:TotalMilliseconds
                    row:Incremental := result:Stats:Incremental
                    row:Gen0 := result:Stats:Gen0
                    row:Gen1 := result:Stats:Gen1
                    row:Gen2 := result:Stats:Gen2
                    row:Reused := result:Stats:FragmentsReused
                    row:Built := result:Stats:FragmentsBuilt
                    row:ReuseFallbacks := result:Stats:ReuseFallbacks
                    row:AdapterGen0 := result:Stats:AdapterGen0
                    row:AdapterGen1 := result:Stats:AdapterGen1
                    row:AdapterGen2 := result:Stats:AdapterGen2
                    row:Parts := FacadeRow.PartsOf(result:Stats)
                    rows:Add(row)
                ENDIF
                VAR undo := <XSharp.Syntax.Ide.IdeTextChange>{XSharp.Syntax.Ide.IdeTextChange{position, edit:Insert:Length, ""}}
                document:Update(undo)
            NEXT
            LOCAL restored := TRUE AS LOGIC
            FOR VAR d := 0 TO docs:Count - 1
                IF ! String.Equals(documents[d]:Text, docs[d]:Text, StringComparison.Ordinal)
                    restored := FALSE
                ENDIF
            NEXT
            WriteCsv(csv, docs, rows)
            VAR sb := StringBuilder{}
            sb:Append("{")
            sb:Append(e"\"pattern\": \"chained\", \"chainEdit\": \"insert-undo\", \"chainRestored\": "):Append(IIF(restored, "true", "false"))
            sb:Append(e", "):Append(Fields(rows))
            sb:Append(e", \"perDoc\": {")
            FOR VAR d := 0 TO docs:Count - 1
                VAR docRows := List<FacadeRow>{}
                FOREACH VAR row IN rows
                    IF row:Doc == d
                        docRows:Add(row)
                    ENDIF
                NEXT
                sb:Append(IIF(d > 0, ", ", "")):Append(Json.Str(docs[d]:Name)):Append(": {"):Append(Fields(docRows)):Append("}")
            NEXT
            sb:Append("}")
            sb:Append(e", \"facade\": "):Append(Json.Str(typeof(XSharp.Syntax.Ide.XsIdeDocument):Assembly:Location))
            sb:Append(e", \"runtime\": "):Append(Json.Str(System.Runtime.InteropServices.RuntimeInformation.FrameworkDescription))
            sb:Append(", "):Append(Json.Process())
            sb:Append("}")
            Console.WriteLine(sb:ToString())
            RETURN 0

        /// <summary>
        /// edits, reparse, adapter, total (distributions), gcEdits (a collection inside the reparse), incremental; adapterGcEdits (a
        /// collection inside the adapter build) and parts (the build parts, distributions).
        /// </summary>
        PRIVATE STATIC METHOD Fields(rows AS List<FacadeRow>) AS STRING
            VAR reparse := List<REAL8>{}
            VAR adapter := List<REAL8>{}
            VAR total := List<REAL8>{}
            LOCAL gcEdits := 0 AS INT
            LOCAL adapterGcEdits := 0 AS INT
            VAR parts := List<List<REAL8>>{}
            FOREACH VAR name IN FacadeRow.PartNames
                parts:Add(List<REAL8>{})
            NEXT
            LOCAL incremental := 0 AS INT
            VAR reused := List<REAL8>{}
            VAR built := List<REAL8>{}
            LOCAL reusedSum := 0 AS INT
            LOCAL builtSum := 0 AS INT
            LOCAL fallbackSum := 0 AS INT
            FOREACH VAR row IN rows
                reparse:Add(row:ReparseMs)
                adapter:Add(row:AdapterMs)
                total:Add(row:TotalMs)
                reused:Add(row:Reused)
                built:Add(row:Built)
                reusedSum += row:Reused
                builtSum += row:Built
                fallbackSum += row:ReuseFallbacks
                IF row:Gen0 + row:Gen1 + row:Gen2 > 0
                    gcEdits++
                ENDIF
                IF row:AdapterGen0 + row:AdapterGen1 + row:AdapterGen2 > 0
                    adapterGcEdits++
                ENDIF
                FOR VAR p := 0 TO FacadeRow.PartNames:Length - 1
                    parts[p]:Add(row:Parts[p])
                NEXT
                IF row:Incremental
                    incremental++
                ENDIF
            NEXT
            VAR partFields := StringBuilder{}
            FOR VAR p := 0 TO FacadeRow.PartNames:Length - 1
                partFields:Append(IIF(p > 0, ", ", "")):Append(Json.Str(FacadeRow.PartNames[p])):Append(": "):Append(Json.Dist(parts[p]))
            NEXT
            RETURN e"\"edits\": " + rows:Count:ToString() + e", \"reparse\": " + Json.Dist(reparse) + e", \"adapter\": " + Json.Dist(adapter) + ;
                e", \"adapterGcEdits\": " + adapterGcEdits:ToString() + e", \"parts\": {" + partFields:ToString() + "}" + ;
                e", \"total\": " + Json.Dist(total) + e", \"gcEdits\": " + gcEdits:ToString() + e", \"incrementalEdits\": " + incremental:ToString() + ;
                e", \"fragmentsReused\": " + reusedSum:ToString() + e", \"fragmentsBuilt\": " + builtSum:ToString() + ;
                e", \"reuseFallbacks\": " + fallbackSum:ToString() + e", \"reusedPerEdit\": " + Json.CountDist(reused) + e", \"builtPerEdit\": " + Json.CountDist(built)

        PRIVATE STATIC METHOD WriteCsv(path AS STRING, docs AS List<KeystrokeDoc>, rows AS List<FacadeRow>) AS VOID
            VAR sb := StringBuilder{}
            sb:Append(e"doc;reparseMs;adapterMs;totalMs;incremental;gen0;gen1;gen2;adapterGen0;adapterGen1;adapterGen2;built")
            FOREACH VAR name IN FacadeRow.PartNames
                sb:Append(";"):Append(name):Append("Ms")
            NEXT
            sb:Append(e"\r\n")
            FOREACH VAR row IN rows
                sb:Append(docs[row:Doc]:Name):Append(";"):Append(Json.Num(row:ReparseMs)):Append(";"):Append(Json.Num(row:AdapterMs)):Append(";")
                sb:Append(Json.Num(row:TotalMs)):Append(";"):Append(IIF(row:Incremental, "true", "false")):Append(";")
                sb:Append(row:Gen0):Append(";"):Append(row:Gen1):Append(";"):Append(row:Gen2):Append(";")
                sb:Append(row:AdapterGen0):Append(";"):Append(row:AdapterGen1):Append(";"):Append(row:AdapterGen2):Append(";"):Append(row:Built)
                FOREACH VAR part IN row:Parts
                    sb:Append(";"):Append(Json.Num(part))
                NEXT
                sb:Append(e"\r\n")
            NEXT
            File.WriteAllText(path, sb:ToString())
    END CLASS

    /// <summary>One timed full parse of facadewalk.</summary>
    CLASS FacadeWalkRow
        PUBLIC Dialect AS STRING
        PUBLIC Lines AS INT
        PUBLIC ParseMs AS REAL8
        PUBLIC AdapterMs AS REAL8
    END CLASS

    /// <summary>facadewalk: one full XsIdeDocument.Parse per file with the options of the code model walker.</summary>
    CLASS FacadeWalk
        STATIC METHOD Run(args AS STRING[]) AS INT
            // the resolver must be in place before the first XSharp.Syntax.Ide type is JIT-compiled (in Measure)
            CodeAnalysisLoad.UseProbeDir(args[1])
            // lexer=antlr switches the native lexer off; native (the product default) without the argument
            RETURN Measure(args[2], args[3], LexerSwitch.Of(args) != "antlr")

        /// <summary>The options of the walker: blocks and locals off, comments on, the unsupported regions off.</summary>
        PRIVATE STATIC METHOD WalkerOptions(dialect AS STRING, nativeLexer AS LOGIC) AS XSharp.Syntax.Ide.IdeParseOptions
            VAR options := XSharp.Syntax.Ide.IdeParseOptions{}
            options:Dialect := dialect
            options:VsValues := <STRING>{"dialect:" + dialect}
            options:Blocks := FALSE
            options:Locals := FALSE
            options:Comments := TRUE
            options:Unsupported := FALSE
            options:NativeLexer := nativeLexer
            RETURN options

        PRIVATE STATIC METHOD Measure(listFile AS STRING, csv AS STRING, nativeLexer AS LOGIC) AS INT
            VAR dialects := List<STRING>{}
            VAR paths := List<STRING>{}
            FOREACH VAR line IN File.ReadAllLines(listFile)
                IF String.IsNullOrWhiteSpace(line)
                    LOOP
                ENDIF
                VAR parts := line:Split(<CHAR>{c'\t'})
                dialects:Add(parts[0])
                paths:Add(parts[1])
            NEXT
            VAR rows := List<FacadeWalkRow>{}
            FOR VAR i := 0 TO paths:Count - 1
                VAR text := File.ReadAllText(paths[i])
                VAR options := WalkerOptions(dialects[i], nativeLexer)
                options:SourcePath := paths[i]
                IF i == 0
                    // the first parse pays for the JIT of the parser and the adapter; it is not timed
                    XSharp.Syntax.Ide.XsIdeDocument.Parse(text, options)
                ENDIF
                VAR document := XSharp.Syntax.Ide.XsIdeDocument.Parse(text, options)
                VAR result := document:Current
                IF ! String.IsNullOrEmpty(result:File:Crash)
                    // the row index, not the path: the file may belong to a code base that must not show up in any output
                    THROW Exception{"facadewalk: the facade failed on file " + i:ToString() + ": " + result:File:Crash}
                ENDIF
                VAR row := FacadeWalkRow{}
                row:Dialect := dialects[i]
                row:Lines := CountLines(text)
                row:ParseMs := result:Stats:ReparseMs
                row:AdapterMs := result:Stats:AdapterMs
                rows:Add(row)
            NEXT
            WriteCsv(csv, rows)
            VAR parse := List<REAL8>{}
            VAR adapter := List<REAL8>{}
            FOREACH VAR row IN rows
                parse:Add(row:ParseMs)
                adapter:Add(row:AdapterMs)
            NEXT
            VAR sb := StringBuilder{}
            sb:Append("{")
            sb:Append(e"\"files\": "):Append(rows:Count)
            sb:Append(e", \"parse\": "):Append(Fields(parse))
            sb:Append(e", \"adapter\": "):Append(Fields(adapter))
            sb:Append(e", \"facade\": "):Append(Json.Str(typeof(XSharp.Syntax.Ide.XsIdeDocument):Assembly:Location))
            sb:Append(e", \"runtime\": "):Append(Json.Str(System.Runtime.InteropServices.RuntimeInformation.FrameworkDescription))
            sb:Append(", "):Append(Json.Process())
            sb:Append("}")
            Console.WriteLine(sb:ToString())
            RETURN 0

        /// <summary>sum, p50, p95 and max of a list of milliseconds.</summary>
        PRIVATE STATIC METHOD Fields(values AS List<REAL8>) AS STRING
            LOCAL sum := 0 AS REAL8
            LOCAL maxValue := 0 AS REAL8
            FOREACH VAR v IN values
                sum += v
                maxValue := Math.Max(maxValue, v)
            NEXT
            RETURN e"{\"sum\": " + Json.Num(sum) + e", \"p50\": " + Json.Num(Json.Percentile(values, 0.5)) + ;
                e", \"p95\": " + Json.Num(Json.Percentile(values, 0.95)) + e", \"max\": " + Json.Num(maxValue) + "}"

        PRIVATE STATIC METHOD CountLines(text AS STRING) AS INT
            LOCAL count := 1 AS INT
            FOREACH VAR c IN text
                IF c == c'\n'
                    count++
                ENDIF
            NEXT
            RETURN count

        PRIVATE STATIC METHOD WriteCsv(path AS STRING, rows AS List<FacadeWalkRow>) AS VOID
            VAR sb := StringBuilder{}
            sb:Append(e"index;dialect;lines;parseMs;adapterMs\r\n")
            FOR VAR i := 0 TO rows:Count - 1
                VAR row := rows[i]
                sb:Append(i):Append(";"):Append(row:Dialect):Append(";"):Append(row:Lines):Append(";")
                sb:Append(Json.Num(row:ParseMs)):Append(";"):Append(Json.Num(row:AdapterMs)):Append(e"\r\n")
            NEXT
            File.WriteAllText(path, sb:ToString())
    END CLASS

END NAMESPACE
