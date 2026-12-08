//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// XsParserBaseline dump <listfile> <outdir>
//
// The old side of the differential runner. Every line of <listfile> is "<dialect><TAB><path>" (Core or VO; an absolute path, or one relative to the
// current directory, written to the JSON as given). For line N (0-based) it writes <outdir>\<N as 5 digits>.json in the
// format of XSharpSyntax.Ide\ide-schema.md, describing what XsParser produced, as the code model's public API shows it:
//   - entities: XsParser.Parse(tokens, FALSE, FALSE) (the model walker and database mode): EntityList, in document order;
//   - blocks:   XsParser.Parse(tokens, TRUE, FALSE) (the ParseBlocks mode of the classifier): BlockList;
//   - localsByEntity: SourceWalker.ParseLocals(memberSource, member) for every member whose Kind has a body, as
//     MemberExtensions.GetLocals in the language service does; keyed by the member's entity key (IdeKeys.EntityKey).
// The file is lexed once (SourceWalker.Lex). An exception is written to the file's "crash" field; the exit code stays 0.
// <outdir>\dump-info.json records the XSharp.VSParser and XSharp.CodeModel assemblies that were loaded.
//
// XSharp.VSParser 3.0.2.0 is also in the GAC with the same identity. XsParserBaseline.exe.config switches on
// developmentMode so that the dev build is loaded: start the process with DEVPATH=<repo>\Artifacts\Shared\<Config>\
// (a developmentMode process without DEVPATH crashes at startup). The dump refuses to run on a GAC copy.
//
USING System
USING System.Collections.Generic
USING System.Globalization
USING System.IO
USING System.Reflection
USING System.Text
USING LanguageService.SyntaxTree
USING LanguageService.CodeAnalysis.XSharp.SyntaxParser
USING XSharpModel
USING XSharp.Settings

BEGIN NAMESPACE XsParserBaseline

    CLASS BaselineDump
        PRIVATE STATIC _enumNames := Dictionary<System.Type, Dictionary<INT64, STRING>>{} AS Dictionary<System.Type, Dictionary<INT64, STRING>>
        /// <summary>
        /// The seam's local details: when set, WriteLocal adds each local's ImpliedKind and the token types of
        /// its expression, which the language service's implied-type lookup reads and the JSON contract does not carry.
        /// </summary>
        PRIVATE STATIC _localDetails AS StringBuilder

        STATIC METHOD Run(args AS STRING[]) AS INT
            IF String.IsNullOrEmpty(Environment.GetEnvironmentVariable("DEVPATH"))
                Console.Error:WriteLine("XsParserBaseline dump: DEVPATH is not set. Start it with DEVPATH=<repo>\Artifacts\Shared\<Configuration>\ so that the dev-built XSharp.VSParser is loaded, not the GAC copy.")
                RETURN 2
            ENDIF
            RETURN Dump(args[1], args[2])

        PRIVATE STATIC METHOD Dump(listFile AS STRING, outDir AS STRING) AS INT
            VAR vsParser := typeof(XSharpLexer):Assembly:Location
            VAR codeModel := typeof(XsParser):Assembly:Location
            Console.WriteLine("XSharp.VSParser:  " + vsParser + "  " + Stamp(vsParser))
            Console.WriteLine("XSharp.CodeModel: " + codeModel + "  " + Stamp(codeModel))
            IF IsGac(vsParser) .OR. IsGac(codeModel)
                Console.Error:WriteLine("XsParserBaseline dump: a GAC copy was loaded; check DEVPATH and developmentMode in XsParserBaseline.exe.config")
                RETURN 3
            ENDIF
            Directory.CreateDirectory(outDir)
            VAR utf8 := UTF8Encoding{FALSE}
            LOCAL files := 0 AS INT
            VAR lines := File.ReadAllLines(listFile)
            FOR VAR index := 0 TO lines:Length - 1
                VAR line := lines[index]
                IF String.IsNullOrWhiteSpace(line)
                    LOOP
                ENDIF
                VAR tab := line:IndexOf(c'\t')
                IF tab < 0
                    Console.Error:WriteLine("XsParserBaseline dump: line " + (index + 1):ToString() + " is not <dialect><TAB><path>: " + line)
                    RETURN 2
                ENDIF
                VAR columns := line:Split(<CHAR>{c'\t'})
                VAR json := DumpFile(columns[1], columns[0], BaselineModel.OptionsOf(columns))
                File.WriteAllText(Path.Combine(outDir, index:ToString("D5", CultureInfo.InvariantCulture) + ".json"), json, utf8)
                files++
            NEXT

            VAR info := IdeJsonWriter{}
            info:BeginObject()
            info:S("vsParserDll", vsParser)
            info:S("vsParserTime", Stamp(vsParser))
            info:S("codeModelDll", codeModel)
            info:S("codeModelTime", Stamp(codeModel))
            info:I("files", files)
            info:EndObject()
            File.WriteAllText(Path.Combine(outDir, "dump-info.json"), info:ToString(), utf8)
            Console.WriteLine(files:ToString() + " files dumped to " + outDir)
            RETURN 0

        /// <summary>
        /// XsParserBaseline roundtrip &lt;listfile&gt; &lt;outdir&gt; [probe-dir]: for every "&lt;dialect&gt;&lt;TAB&gt;&lt;path&gt;" line,
        /// XsIdeDocument.Parse (blocks, locals and comments on), IdeModelConverter.Convert to the code model's objects, and the
        /// dump's writer over those objects; the text must equal IdeJson.Write of the facade's IdeFile. roundtrip.tsv lists
        /// path, equal and the first differing line; both texts of a differing file are kept. Exit 1 when a file differs.
        /// </summary>
        STATIC METHOD RunRoundtrip(args AS STRING[]) AS INT
            IF String.IsNullOrEmpty(Environment.GetEnvironmentVariable("DEVPATH"))
                Console.Error:WriteLine("XsParserBaseline roundtrip: DEVPATH is not set (see dump).")
                RETURN 2
            ENDIF
            IF args:Length >= 4
                // the dependencies of the netstandard2.0 XSharp.CodeAnalysis (System.Memory, ...): XSharp.Syntax.Bench --prepare-probe
                CodeAnalysisLoad.UseProbeDir(args[3])
            ENDIF
            RETURN Roundtrip(args[1], args[2])

        PRIVATE STATIC METHOD Roundtrip(listFile AS STRING, outDir AS STRING) AS INT
            Directory.CreateDirectory(outDir)
            VAR utf8 := UTF8Encoding{FALSE}
            VAR report := StringBuilder{}
            report:Append(e"path\tequal\tfirstDiffLine\tstrictEqual\r\n")
            LOCAL differing := 0 AS INT
            LOCAL files := 0 AS INT
            VAR lines := File.ReadAllLines(listFile)
            FOR VAR index := 0 TO lines:Length - 1
                VAR line := lines[index]
                IF String.IsNullOrWhiteSpace(line)
                    LOOP
                ENDIF
                VAR parts := line:Split(<CHAR>{c'\t'})
                VAR dialect := parts[0]
                VAR fullPath := Path.GetFullPath(parts[1])
                VAR vsValues := BaselineModel.OptionsOf(parts)
                VAR source := File.ReadAllText(fullPath)
                VAR options := FacadeOptions(dialect, vsValues, fullPath)
                VAR result := XSharp.Syntax.Ide.XsIdeDocument.Parse(source, options):Current
                VAR facadeWriter := StringWriter{}
                XSharp.Syntax.Ide.IdeJson.Write(result:File, facadeWriter)
                VAR facadeJson := facadeWriter:ToString()
                LOCAL convertedJson AS STRING
                TRY
                    convertedJson := ConvertedJson(result, source, fullPath, dialect, vsValues)
                CATCH e AS Exception
                    convertedJson := "converter crash: " + e:ToString()
                END TRY
                files++
                VAR strict := String.Equals(facadeJson, convertedJson, StringComparison.Ordinal)
                VAR equal := String.Equals(CodeModelForm(facadeJson), CodeModelForm(convertedJson), StringComparison.Ordinal)
                VAR firstDiff := 0
                IF ! equal
                    differing++
                    VAR a := CodeModelForm(facadeJson):Split(<CHAR>{c'\n'})
                    VAR b := CodeModelForm(convertedJson):Split(<CHAR>{c'\n'})
                    firstDiff := Math.Min(a:Length, b:Length) + 1
                    FOR VAR i := 0 TO Math.Min(a:Length, b:Length) - 1
                        IF a[i] != b[i]
                            firstDiff := i + 1
                            EXIT
                        ENDIF
                    NEXT
                    VAR stem := Path.Combine(outDir, index:ToString("D5", CultureInfo.InvariantCulture))
                    File.WriteAllText(stem + ".facade.json", facadeJson, utf8)
                    File.WriteAllText(stem + ".converted.json", convertedJson, utf8)
                ENDIF
                report:Append(parts[1]):Append(c'\t'):Append(IIF(equal, "true", "false")):Append(c'\t'):Append(firstDiff)
                report:Append(c'\t'):Append(IIF(strict, "true", "false")):Append(e"\r\n")
            NEXT
            File.WriteAllText(Path.Combine(outDir, "roundtrip.tsv"), report:ToString(), utf8)
            Console.WriteLine(files:ToString() + " files, " + differing:ToString() + " differ; " + Path.Combine(outDir, "roundtrip.tsv"))
            RETURN IIF(differing == 0, 0, 1)

        /// <summary>
        /// XsParserBaseline seam &lt;listfile&gt; &lt;outdir&gt; &lt;old-dump-dir | -&gt; [probe-dir]: the
        /// real SourceWalker with XSettings.UseNewParser off and on, through the code model's three paths: the walker's
        /// Parse(text, FALSE) (entities), the editor path (off: Lex + ParseBlocks; on: ParseDocument(ParseText(...))) for the
        /// blocks, and ParseLocals per member with a body; written as the dump writes them. seam.tsv: on equals the facade's
        /// JSON without the locals in the code model's form (a file without entities: on equals off, the global scope entity),
        /// off equals the old dump (byte for byte), the ParseLocals locals of on equal those of off. extras.tsv: usings, comment
        /// tasks, include files (as a set) and type list (names and member counts) of the off and the on XFile, judged only
        /// where the JSON of off and on is equal. impliedKindsEqual (judged where the locals are equal) and
        /// expressionTokensEqual (reported; the differences go to details.txt): the ParseLocals locals' ImpliedKind and the token
        /// types of their expressions, which the JSON does not carry. Exit 1 when a judged check fails (the locals themselves are
        /// reported, not judged).
        /// </summary>
        STATIC METHOD RunSeam(args AS STRING[]) AS INT
            IF String.IsNullOrEmpty(Environment.GetEnvironmentVariable("DEVPATH"))
                Console.Error:WriteLine("XsParserBaseline seam: DEVPATH is not set (see dump).")
                RETURN 2
            ENDIF
            IF args:Length >= 5
                CodeAnalysisLoad.UseProbeDir(args[4])
            ENDIF
            RETURN Seam(args[1], args[2], IIF(args:Length >= 4 .AND. args[3] != "-", args[3], NULL))

        PRIVATE STATIC METHOD Seam(listFile AS STRING, outDir AS STRING, oldDumpDir AS STRING) AS INT
            Directory.CreateDirectory(Path.Combine(outDir, "off"))
            Directory.CreateDirectory(Path.Combine(outDir, "on"))
            VAR utf8 := UTF8Encoding{FALSE}
            VAR seam := StringBuilder{}
            seam:Append(e"path\tonEqualsFacadeJson\toffEqualsOldDump\tlocalsOnEqualOff\timpliedKindsEqual\texpressionTokensEqual\r\n")
            VAR extras := StringBuilder{}
            extras:Append(e"path\tusingsEqual\tcommentTasksEqual\tincludesEqual\ttypesEqual\tjsonEqual\r\n")
            LOCAL failures := 0 AS INT
            LOCAL files := 0 AS INT
            XSettings.EnableParseLog := TRUE
            XSettings.ForceNewParserFailure := TRUE
            // the task tokens of a default VS installation (Tools/Options, Task List), else neither side makes a comment task
            XSolution.SetCommentTokens(List<XCommentToken>{}{XCommentToken{"TODO", 2}, XCommentToken{"HACK", 2}, XCommentToken{"UNDONE", 2}})
            VAR lines := File.ReadAllLines(listFile)
            FOR VAR index := 0 TO lines:Length - 1
                VAR line := lines[index]
                IF String.IsNullOrWhiteSpace(line)
                    LOOP
                ENDIF
                VAR parts := line:Split(<CHAR>{c'\t'})
                VAR dialect := parts[0]
                VAR fullPath := Path.GetFullPath(parts[1])
                VAR vsValues := BaselineModel.OptionsOf(parts)
                VAR source := File.ReadAllText(fullPath)
                VAR name := index:ToString("D5", CultureInfo.InvariantCulture) + ".json"
                files++

                XSettings.UseNewParser := FALSE
                _localDetails := StringBuilder{}
                VAR offFile := BaselineModel.FileFor(fullPath, dialect, vsValues)
                VAR offJson := SeamJson(parts[1], dialect, vsValues, source, fullPath, offFile, FALSE)
                VAR offDetails := _localDetails:ToString()
                XSettings.UseNewParser := TRUE
                _localDetails := StringBuilder{}
                VAR onFile := BaselineModel.FileFor(fullPath, dialect, vsValues)
                VAR onJson := SeamJson(parts[1], dialect, vsValues, source, fullPath, onFile, TRUE)
                VAR onDetails := _localDetails:ToString()
                _localDetails := NULL
                XSettings.UseNewParser := FALSE
                File.WriteAllText(Path.Combine(outDir, "off", name), offJson, utf8)
                File.WriteAllText(Path.Combine(outDir, "on", name), onJson, utf8)

                // the facade's own JSON (unsupported regions left out: the code model has none)
                VAR facade := XSharp.Syntax.Ide.XsIdeDocument.Parse(source, FacadeOptions(dialect, vsValues, fullPath)):Current:File
                facade:Path := parts[1]
                facade:Unsupported := List<XSharp.Syntax.Ide.IdeUnsupported>{}
                VAR facadeWriter := StringWriter{}
                XSharp.Syntax.Ide.IdeJson.Write(facade, facadeWriter)
                Directory.CreateDirectory(Path.Combine(outDir, "facade"))
                File.WriteAllText(Path.Combine(outDir, "facade", name), facadeWriter:ToString(), utf8)
                LOCAL onEqualsFacade AS LOGIC
                IF facade:Entities:Count == 0
                    // the global scope entity: the converter adds it as XsParser does, so on must equal off here
                    onEqualsFacade := String.Equals(WithoutLocals(onJson), WithoutLocals(offJson), StringComparison.Ordinal)
                ELSE
                    onEqualsFacade := String.Equals(CodeModelForm(WithoutLocals(onJson)), CodeModelForm(WithoutLocals(facadeWriter:ToString())), StringComparison.Ordinal)
                ENDIF
                // ParseLocals (the member wrapped in its class) gives the same locals on both paths; not the
                // facade's whole-file locals, which ParseLocals' position shift (Interval:Start + 1) moves by one
                VAR localsEqual := String.Equals(CodeModelForm(LocalsPart(onJson)), CodeModelForm(LocalsPart(offJson)), StringComparison.Ordinal)
                LOCAL offEqualsOld := TRUE AS LOGIC
                IF oldDumpDir != NULL
                    VAR oldPath := Path.Combine(oldDumpDir, name)
                    offEqualsOld := File.Exists(oldPath) .AND. String.Equals(File.ReadAllText(oldPath, utf8), offJson, StringComparison.Ordinal)
                ENDIF
                // Where the locals are equal, their implied kinds must be too (judged); the token types of
                // their expressions are reported: lexed from the expression alone, a keyword used as an identifier or a UDC
                // token can differ from the whole file's preprocessed lex
                VAR kindsEqual := String.Equals(KindsOnly(offDetails), KindsOnly(onDetails), StringComparison.Ordinal)
                VAR tokensEqual := String.Equals(offDetails, onDetails, StringComparison.Ordinal)
                IF ! tokensEqual
                    File.AppendAllText(Path.Combine(outDir, "details.txt"), "== " + parts[1] + e"\n-- off\n" + offDetails + e"-- on\n" + onDetails, utf8)
                ENDIF
                IF ! onEqualsFacade .OR. ! offEqualsOld .OR. (localsEqual .AND. ! kindsEqual)
                    failures++
                ENDIF
                seam:Append(parts[1]):Append(c'\t'):Append(IIF(onEqualsFacade, "true", "false")):Append(c'\t')
                seam:Append(IIF(offEqualsOld, "true", "false")):Append(c'\t'):Append(IIF(localsEqual, "true", "false"))
                seam:Append(c'\t'):Append(IIF(kindsEqual, "true", "false")):Append(c'\t'):Append(IIF(tokensEqual, "true", "false")):Append(e"\r\n")

                VAR jsonEqual := String.Equals(CodeModelForm(WithoutLocals(onJson)), CodeModelForm(WithoutLocals(offJson)), StringComparison.Ordinal)
                VAR usingsEqual := String.Join("|", offFile:Usings) == String.Join("|", onFile:Usings)
                VAR tasksEqual := CommentTasksText(offFile) == CommentTasksText(onFile)
                VAR includesEqual := IncludesText(offFile) == IncludesText(onFile)
                VAR typesEqual := TypesText(offFile) == TypesText(onFile)
                IF jsonEqual .AND. ! (usingsEqual .AND. tasksEqual .AND. includesEqual .AND. typesEqual)
                    failures++
                ENDIF
                extras:Append(parts[1]):Append(c'\t'):Append(IIF(usingsEqual, "true", "false")):Append(c'\t'):Append(IIF(tasksEqual, "true", "false"))
                extras:Append(c'\t'):Append(IIF(includesEqual, "true", "false")):Append(c'\t'):Append(IIF(typesEqual, "true", "false"))
                extras:Append(c'\t'):Append(IIF(jsonEqual, "true", "false"))
                extras:Append(e"\ttasks "):Append(IIF(offFile:CommentTasks == NULL, 0, offFile:CommentTasks:Count))
                IF ! includesEqual
                    extras:Append(e"\toff includes: "):Append(IncludesText(offFile)):Append(e"\ton includes: "):Append(IncludesText(onFile))
                ENDIF
                IF ! tasksEqual
                    extras:Append(e"\toff tasks: "):Append(CommentTasksText(offFile)):Append(e"\ton tasks: "):Append(CommentTasksText(onFile))
                ENDIF
                IF ! usingsEqual
                    extras:Append(e"\toff usings: "):Append(String.Join("|", offFile:Usings)):Append(e"\ton usings: "):Append(String.Join("|", onFile:Usings))
                ENDIF
                IF ! typesEqual
                    extras:Append(e"\toff types: "):Append(TypesText(offFile)):Append(e"\ton types: "):Append(TypesText(onFile))
                ENDIF
                extras:Append(e"\r\n")
            NEXT
            File.WriteAllText(Path.Combine(outDir, "seam.tsv"), seam:ToString(), utf8)
            File.WriteAllText(Path.Combine(outDir, "extras.tsv"), extras:ToString(), utf8)
            Console.WriteLine(files:ToString() + " files, " + failures:ToString() + " failed checks, fallbacks " + XSettings.NewParserFallbacks:ToString() + ;
                ", fallback files logged " + SourceWalker.FallbackFilesLogged:ToString() + "; " + Path.Combine(outDir, "seam.tsv"))
            RETURN IIF(failures == 0, 0, 1)

        /// <summary>
        /// XsParserBaseline colorseam &lt;listfile&gt; &lt;outdir&gt; [probe-dir | -] [notext] [pieces] [scope=&lt;file&gt;] [chain=&lt;edit list&gt;]:
        /// per "&lt;dialect&gt;&lt;TAB&gt;&lt;path&gt;[&lt;TAB&gt;option values]" line, the colors, line flags and lexer regions
        /// of the old path (SourceWalker.Lex, as the classifier's ClassifyBuffer) and of the new path (SourceWalker.NewDocument(text,
        /// TRUE, FALSE), as the classifier's ParseWithNewParserAsync, then IdeParseResult.Tokens), and (area lines) the
        /// consumers' IToken lines of both sources, with the old lexer over a line alone for the context fixes; compared by
        /// XSharp.Syntax.Color.ColorSeam (its class comment holds the comparison and the causes). Writes colorseam.tsv,
        /// colorseam-causes.txt and colorseam-summary.txt.
        /// <list type="bullet">
        /// <item>notext (counts-only mode, the external code bases): the list index instead of the path, no text of the pieces;</item>
        /// <item>pieces: both sources' pieces per line to &lt;outdir&gt;\pieces\&lt;n&gt;.txt (a diagnostic; holds code);</item>
        /// <item>scope=&lt;file&gt;: the scope class of every list path, "&lt;path&gt;&lt;TAB&gt;&lt;class&gt;[&lt;TAB&gt;reason]" as
        /// "XSharp.Syntax.Diff --write-lists" writes it (scope.tsv, the diff runner's CorpusScope classification); unexplained
        /// differences of a foreign-dialect file are out-of-scope-dialect. A list path the file lacks is a setup error.</item>
        /// <item>chain=&lt;edit list&gt;: the region chain (RegionChains) also over the documents and edits of a keystroke edit
        /// list; the built-in document's chain runs always, before the files.</item>
        /// </list>
        /// Exit 1 when a difference has cause other or an old self-check failed, 2 for a usage or setup error.
        /// </summary>
        STATIC METHOD RunColorSeam(args AS STRING[]) AS INT
            IF String.IsNullOrEmpty(Environment.GetEnvironmentVariable("DEVPATH"))
                Console.Error:WriteLine("XsParserBaseline colorseam: DEVPATH is not set (see dump).")
                RETURN 2
            ENDIF
            IF args:Length >= 4 .AND. args[3] != "-"
                CodeAnalysisLoad.UseProbeDir(args[3])
            ENDIF
            LOCAL withText := TRUE AS LOGIC
            LOCAL pieces := FALSE AS LOGIC
            LOCAL scopeFile := NULL AS STRING
            LOCAL chainFile := NULL AS STRING
            FOR VAR i := 4 TO args:Length - 1
                VAR flag := args[i]:ToLowerInvariant()
                IF flag == "notext"
                    withText := FALSE
                ELSEIF flag == "pieces"
                    pieces := TRUE
                ELSEIF flag:StartsWith("scope=")
                    scopeFile := args[i]:Substring(6)
                ELSEIF flag:StartsWith("chain=")
                    chainFile := args[i]:Substring(6)
                    IF ! File.Exists(chainFile)
                        Console.Error:WriteLine("XsParserBaseline colorseam: the chain file " + chainFile + " does not exist.")
                        RETURN 2
                    ENDIF
                ELSE
                    Console.Error:WriteLine("XsParserBaseline colorseam: unknown option " + args[i])
                    RETURN 2
                ENDIF
            NEXT
            LOCAL scopes := NULL AS Dictionary<STRING, STRING>
            IF scopeFile != NULL
                IF ! File.Exists(scopeFile)
                    Console.Error:WriteLine("XsParserBaseline colorseam: the scope file " + scopeFile + " does not exist.")
                    RETURN 2
                ENDIF
                scopes := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
                FOREACH VAR scopeLine IN File.ReadAllLines(scopeFile)
                    VAR columns := scopeLine:Split(<CHAR>{c'\t'})
                    IF columns:Length >= 2
                        scopes[columns[0]] := columns[1]
                    ENDIF
                NEXT
            ENDIF
            IF pieces .AND. ! withText
                Console.Error:WriteLine("XsParserBaseline colorseam: pieces writes code; it cannot be combined with notext.")
                RETURN 2
            ENDIF
            RETURN ColorSeamRun(args[1], args[2], withText, pieces, scopes, chainFile)

        /// <summary>
        /// Region chain proof (XSharp.Syntax.Color.ColorSeam.CheckRegionChain): the incremental lexer regions of every version of an
        /// edit chain equal the whole-file walk, on the built-in document and, with chain=&lt;file&gt;, on every document of a
        /// keystroke edit list (Measurements.WriteKeystrokeEdits format: its W and E edits, then the typing edits; a doc line may
        /// carry option values after its length column). Per version the LineTokens of the changed lines also
        /// equal those of a full parse. Prints one line per document (counts only) and the first failures; returns the number of
        /// failing versions.
        /// </summary>
        PRIVATE STATIC METHOD RegionChains(chainFile AS STRING) AS INT
            LOCAL failures := 0 AS INT
            failures += RegionChain("built-in", XSharp.Syntax.Color.ColorSeam.RegionChainText, "Core", "regionchain.prg", List<ValueTuple<INT, STRING>>{}, 25)
            IF chainFile != NULL
                VAR lines := File.ReadAllLines(chainFile)
                VAR docs := List<STRING[]>{}
                FOREACH VAR line IN lines
                    VAR parts := line:Split(<CHAR>{c'\t'})
                    IF parts:Length >= 4 .AND. parts[0] == "doc"
                        docs:Add(parts)
                    ENDIF
                NEXT
                FOR VAR d := 0 TO docs:Count - 1
                    VAR edits := List<ValueTuple<INT, STRING>>{}
                    VAR index := d:ToString(CultureInfo.InvariantCulture)
                    FOREACH VAR line IN lines
                        VAR parts := line:Split(<CHAR>{c'\t'})
                        IF parts:Length >= 4 .AND. (parts[0] == "W" .OR. parts[0] == "E") .AND. parts[1] == index
                            edits:Add(ValueTuple<INT, STRING>{Int32.Parse(parts[2], CultureInfo.InvariantCulture), parts[3]})
                        ENDIF
                    NEXT
                    // option values after the length column (e.g. dialect:FoxPro, memvar+ for the FoxPro fixtures)
                    VAR values := List<STRING>{}
                    FOR VAR c := 5 TO docs[d]:Length - 1
                        values:Add(docs[d][c])
                    NEXT
                    failures += RegionChain(docs[d][1], File.ReadAllText(docs[d][2]), docs[d][3], docs[d][2], edits, 25, values)
                NEXT
            ENDIF
            RETURN failures

        PRIVATE STATIC METHOD RegionChain(label AS STRING, text AS STRING, dialect AS STRING, path AS STRING, edits AS List<ValueTuple<INT, STRING>>, typing AS INT) AS INT
            RETURN RegionChain(label, text, dialect, path, edits, typing, NULL)

        PRIVATE STATIC METHOD RegionChain(label AS STRING, text AS STRING, dialect AS STRING, path AS STRING, edits AS List<ValueTuple<INT, STRING>>, typing AS INT, values AS IList<STRING>) AS INT
            VAR file := BaselineModel.FileFor(Path.GetFullPath(path), dialect, values)
            VAR parse := {source AS STRING => SourceWalker{file, FALSE}:NewDocument(source, TRUE, FALSE)}
            VAR watch := System.Diagnostics.Stopwatch.StartNew()
            VAR result := XSharp.Syntax.Color.ColorSeam.CheckRegionChain(label, text, parse, edits, typing, 20261009)
            Console.WriteLine("region chain " + label + ": " + result:ToString() + " seconds=" + ((INT) watch:Elapsed:TotalSeconds):ToString(CultureInfo.InvariantCulture))
            FOREACH VAR detail IN result:Details
                Console.WriteLine("  " + detail)
            NEXT
            RETURN result:Failures + result:SetFailures + result:LineFailures

        PRIVATE STATIC METHOD ColorSeamRun(listFile AS STRING, outDir AS STRING, withText AS LOGIC, pieces AS LOGIC, scopes AS Dictionary<STRING, STRING>, chainFile AS STRING) AS INT
            VAR vsParser := typeof(XSharpLexer):Assembly:Location
            VAR syntaxIde := typeof(XSharp.Syntax.Ide.XsIdeDocument):Assembly:Location
            VAR color := typeof(XSharp.Syntax.Color.ColorSeam):Assembly:Location
            Console.WriteLine("XSharp.VSParser:     " + vsParser + "  " + Stamp(vsParser))
            Console.WriteLine("XSharp.Syntax.Ide:   " + syntaxIde + "  " + Stamp(syntaxIde))
            Console.WriteLine("XSharp.Syntax.Color: " + color + "  " + Stamp(color))
            IF IsGac(vsParser)
                Console.Error:WriteLine("XsParserBaseline colorseam: a GAC copy was loaded; check DEVPATH and developmentMode in XsParserBaseline.exe.config")
                RETURN 3
            ENDIF
            // An installed LexerTokenSource owns its tokens
            VAR ownership := XSharp.Syntax.Color.ColorSeam.CheckSourceOwnsItsTokens()
            IF ownership != NULL
                Console.Error:WriteLine("XsParserBaseline colorseam: " + ownership)
                RETURN 1
            ENDIF
            // region chain proof: incremental lexer regions equal the whole-file walk over an edit chain
            IF RegionChains(chainFile) != 0
                Console.Error:WriteLine("XsParserBaseline colorseam: the incremental lexer regions differ from the whole-file walk")
                RETURN 1
            ENDIF
            VAR seam := XSharp.Syntax.Color.ColorSeam{withText}
            IF pieces
                seam:PiecesDir := Path.Combine(outDir, "pieces")
            ENDIF
            VAR lines := File.ReadAllLines(listFile)
            FOR VAR index := 0 TO lines:Length - 1
                VAR line := lines[index]
                IF String.IsNullOrWhiteSpace(line)
                    LOOP
                ENDIF
                VAR parts := line:Split(<CHAR>{c'\t'})
                VAR dialect := parts[0]
                VAR fullPath := Path.GetFullPath(parts[1])
                VAR vsValues := BaselineModel.OptionsOf(parts)
                // counts-only mode: the list index, never the path
                VAR label := IIF(withText, parts[1], index:ToString("D5", CultureInfo.InvariantCulture))
                LOCAL scope := "" AS STRING
                IF scopes != NULL .AND. ! scopes:TryGetValue(parts[1], OUT scope)
                    Console.Error:WriteLine("XsParserBaseline colorseam: the scope file has no line for list line " + (index + 1):ToString() + IIF(withText, ": " + parts[1], ""))
                    RETURN 2
                ENDIF
                VAR source := File.ReadAllText(fullPath)
                VAR file := BaselineModel.FileFor(fullPath, dialect, vsValues)
                VAR tokens := BaselineModel.Lex(file, source)
                LOCAL result AS XSharp.Syntax.Ide.IdeParseResult
                TRY
                    result := SourceWalker{file, FALSE}:NewDocument(source, TRUE, FALSE):Current
                CATCH e AS Exception
                    seam:AddCrash(label, scope, e:Message)
                    LOOP
                END TRY
                IF result:Tokens == NULL
                    seam:AddCrash(label, scope, result:File:Crash)
                ELSE
                    // the old lexer over a line alone, as XDocument.GetTokens (the context fixes of area lines)
                    seam:Add(label, scope, source, tokens, result:Tokens, {text AS STRING => BaselineModel.Lex(file, text)})
                ENDIF
            NEXT
            VAR summary := seam:Write(outDir)
            Console.WriteLine(summary)
            Console.WriteLine(Path.Combine(outDir, "colorseam.tsv"))
            RETURN seam:ExitCode

        /// <summary>The dump's JSON of one file through the real SourceWalker (the setting decides the parser).</summary>
        PRIVATE STATIC METHOD SeamJson(givenPath AS STRING, dialect AS STRING, vsValues AS IList<STRING>, source AS STRING, fullPath AS STRING, file AS XFile, newParser AS LOGIC) AS STRING
            VAR walker := SourceWalker{file, FALSE}
            walker:Parse(source, FALSE)
            VAR entities := List<XSourceEntity>{walker:EntityList}
            VAR blockWalker := SourceWalker{BaselineModel.FileFor(fullPath, dialect, vsValues), FALSE}
            LOCAL done := FALSE AS LOGIC
            IF newParser .AND. blockWalker:UsesNewParser()
                // the editor path (the classifier falls back the same way)
                TRY
                    VAR result := blockWalker:ParseText(source, TRUE, FALSE)
                    IF String.IsNullOrEmpty(result:File:Crash)
                        blockWalker:ParseDocument(result, source, FALSE)
                        done := TRUE
                    ELSE
                        blockWalker:NoteFallback(result:File:Crash)
                    ENDIF
                CATCH e AS Exception
                    blockWalker:NoteFallback(e:Message)
                END TRY
            ENDIF
            IF ! done
                VAR stream := blockWalker:Lex(source)
                blockWalker:ParseBlocks(stream:GetTokens())
            ENDIF
            VAR w := IdeJsonWriter{}
            w:BeginObject()
            w:S("path", givenPath)
            w:S("dialect", dialect)
            VAR keys := List<STRING>{}
            VAR counts := Dictionary<STRING, INT>{StringComparer.Ordinal}
            w:Name("entities")
            w:BeginArray()
            FOREACH VAR entity IN entities
                VAR parentPath := ParentPath(entity)
                VAR key := parentPath + "|" + EnumName(typeof(Kind), (INT) entity:Kind) + "|" + entity:Name
                LOCAL occurrence AS INT
                IF ! counts:TryGetValue(key, OUT occurrence)
                    occurrence := 0
                ENDIF
                counts[key] := occurrence + 1
                keys:Add(key + "|" + occurrence:ToString(CultureInfo.InvariantCulture))
                w:Item()
                WriteEntity(w, entity, parentPath)
            NEXT
            w:EndArray()
            w:Name("blocks")
            w:BeginArray()
            FOREACH VAR block IN blockWalker:BlockList
                w:Item()
                WriteBlock(w, block)
            NEXT
            w:EndArray()
            VAR locals := SortedDictionary<STRING, List<XSourceVariableSymbol>>{StringComparer.Ordinal}
            FOR VAR i := 0 TO entities:Count - 1
                IF entities[i] IS XSourceMemberSymbol VAR xMember .AND. xMember:Kind:HasBody()
                    locals[keys[i]] := ParseLocals(fullPath, dialect, vsValues, source, xMember)
                ENDIF
            NEXT
            w:Name("localsByEntity")
            w:BeginObject()
            FOREACH VAR pair IN locals
                w:Name(pair:Key)
                w:BeginArray()
                FOREACH VAR xVar IN pair:Value
                    w:Item()
                    WriteLocal(w, xVar)
                NEXT
                w:EndArray()
            NEXT
            w:EndObject()
            w:Name("unsupported")
            w:BeginArray()
            w:EndArray()
            w:EndObject()
            RETURN w:ToString()

        /// <summary>The localsByEntity member of a JSON text, from its name to the line before "unsupported".</summary>
        PRIVATE STATIC METHOD LocalsPart(json AS STRING) AS STRING
            VAR start := json:IndexOf(e"\n  \"localsByEntity\"")
            VAR stop := json:IndexOf(e"\n  \"unsupported\"")
            IF start < 0 .OR. stop < start
                RETURN ""
            ENDIF
            RETURN json:Substring(start, stop - start)

        PRIVATE STATIC METHOD WithoutLocals(json AS STRING) AS STRING
            VAR part := LocalsPart(json)
            RETURN IIF(part:Length == 0, json, json:Replace(part, ""))

        PRIVATE STATIC METHOD CommentTasksText(file AS XFile) AS STRING
            VAR sb := StringBuilder{}
            IF file:CommentTasks != NULL
                FOREACH VAR task IN file:CommentTasks
                    sb:Append(task:Line):Append(c':'):Append(task:Column):Append(c':'):Append(task:Priority):Append(c':'):Append(task:Comment):Append(c'|')
                NEXT
            ENDIF
            RETURN sb:ToString()

        PRIVATE STATIC METHOD IncludesText(file AS XFile) AS STRING
            VAR names := List<STRING>{}
            FOREACH VAR include IN file:IncludeFiles
                names:Add(include:FileName:ToLowerInvariant())
            NEXT
            // a set: the new tree lists its includes in ordinal order, XsParser's lexer in the preprocessor's order
            names:Sort(StringComparer.Ordinal)
            RETURN String.Join("|", names)

        /// <summary>
        /// The type list: per type its member count and its members (kind, name, modifiers, parameters, span, block tokens,
        /// source). The members of the entity list are in the JSON too; the members outside it are only here (a delegate's
        /// Invoke: the primary-constructor member of XsParser.ParseTypeDef).
        /// </summary>
        PRIVATE STATIC METHOD TypesText(file AS XFile) AS STRING
            VAR names := List<STRING>{}
            FOREACH VAR pair IN file:TypeList
                VAR sb := StringBuilder{}
                sb:Append(pair:Key:ToUpperInvariant()):Append(c'='):Append(pair:Value:XMembers:Count:ToString())
                FOREACH VAR xm IN pair:Value:XMembers
                    sb:Append(c'['):Append(EnumName(typeof(Kind), (INT) xm:Kind)):Append(c' '):Append(xm:Name)
                    sb:Append(c' '):Append(String.Join(",", ModifierNames(xm:Attributes))):Append(c'(')
                    FOREACH p AS IXParameterSymbol IN xm:Parameters
                        VAR sp := (XSourceParameterSymbol) p
                        sb:Append(sp:Name):Append(c':'):Append(sp:TypeName):Append(c':'):Append(EnumName(typeof(ParamType), (INT) sp:ParamType))
                        sb:Append(c':'):Append(sp:Value):Append(c'@'):Append(sp:Range:ToString()):Append(c'/'):Append(sp:Interval:ToString()):Append(c';')
                    NEXT
                    sb:Append(") "):Append(xm:Range:ToString()):Append(c'/'):Append(xm:Interval:ToString())
                    sb:Append(" tokens ")
                    FOREACH token AS IToken IN xm:BlockTokens
                        sb:Append(token:Type):Append(c'@'):Append(token:StartIndex):Append(c',')
                    NEXT
                    sb:Append(" source "):Append(xm:SourceCode):Append(c']')
                NEXT
                names:Add(sb:ToString())
            NEXT
            names:Sort(StringComparer.Ordinal)
            RETURN String.Join("|", names)

        /// <summary>
        /// The JSON as the code model can represent it: TextInterval clamps a negative offset to 0, and the type list merges
        /// partial classes whose names differ only in case, so a member's parentPath names the first of them (as with XsParser).
        /// </summary>
        PRIVATE STATIC METHOD CodeModelForm(json AS STRING) AS STRING
            VAR lines := json:Split(<CHAR>{c'\n'})
            FOR VAR i := 0 TO lines:Length - 1
                VAR trimmed := lines[i]:TrimStart()
                IF trimmed:StartsWith(e"\"start\": -") .OR. trimmed:StartsWith(e"\"stop\": -")
                    lines[i] := lines[i]:Substring(0, lines[i]:IndexOf(c':') + 2) + "0" + IIF(lines[i]:EndsWith(","), ",", "")
                ELSEIF trimmed:StartsWith(e"\"parentPath\": ")
                    lines[i] := lines[i]:ToUpperInvariant()
                ENDIF
            NEXT
            RETURN String.Join(e"\n", lines)

        /// <summary>The facade's options as the code model builds them: the option values of the file's project (or only the dialect).</summary>
        PRIVATE STATIC METHOD FacadeOptions(dialect AS STRING, vsValues AS IList<STRING>, fullPath AS STRING) AS XSharp.Syntax.Ide.IdeParseOptions
            VAR options := XSharp.Syntax.Ide.IdeParseOptions{}
            options:Dialect := dialect
            options:VsValues := IIF(vsValues != NULL, List<STRING>{vsValues}, List<STRING>{}{"dialect:" + dialect})
            options:SourcePath := fullPath
            options:Blocks := TRUE
            options:Locals := TRUE
            options:Comments := TRUE
            RETURN options

        /// <summary>The dump's JSON over the code model objects that IdeModelConverter builds from the facade's result.</summary>
        PRIVATE STATIC METHOD ConvertedJson(result AS XSharp.Syntax.Ide.IdeParseResult, source AS STRING, fullPath AS STRING, dialect AS STRING, vsValues AS IList<STRING>) AS STRING
            VAR conversion := IdeModelConverter.Convert(result, source, BaselineModel.FileFor(fullPath, dialect, vsValues), FALSE)
            VAR w := IdeJsonWriter{}
            w:BeginObject()
            w:S("path", result:File:Path)
            w:S("dialect", result:File:Dialect)
            w:S("crash", result:File:Crash)
            VAR keys := List<STRING>{}
            VAR counts := Dictionary<STRING, INT>{StringComparer.Ordinal}
            w:Name("entities")
            w:BeginArray()
            FOREACH VAR entity IN conversion:Entities
                IF result:File:Entities:Count == 0 .AND. entity:Kind == Kind.Namespace .AND. entity:Name == XLiterals.GlobalName
                    // the global scope entity the converter adds as XsParser does (the seam check compares it with XsParser)
                    LOOP
                ENDIF
                VAR parentPath := ParentPath(entity)
                VAR key := parentPath + "|" + EnumName(typeof(Kind), (INT) entity:Kind) + "|" + entity:Name
                LOCAL occurrence AS INT
                IF ! counts:TryGetValue(key, OUT occurrence)
                    occurrence := 0
                ENDIF
                counts[key] := occurrence + 1
                keys:Add(key + "|" + occurrence:ToString(CultureInfo.InvariantCulture))
                w:Item()
                WriteEntity(w, entity, parentPath)
            NEXT
            w:EndArray()
            w:Name("blocks")
            w:BeginArray()
            FOREACH VAR block IN conversion:Blocks
                w:Item()
                WriteBlock(w, block)
            NEXT
            w:EndArray()
            VAR sorted := SortedDictionary<STRING, List<XSharp.Syntax.Ide.IdeLocal>>{StringComparer.Ordinal}
            FOREACH VAR pair IN result:File:LocalsByEntity
                sorted[pair:Key] := pair:Value
            NEXT
            w:Name("localsByEntity")
            w:BeginObject()
            FOREACH VAR pair IN sorted
                LOCAL owner := NULL AS XSourceEntity
                VAR at := keys:IndexOf(pair:Key)
                IF at >= 0
                    owner := conversion:Entities[at]
                ENDIF
                w:Name(pair:Key)
                w:BeginArray()
                FOREACH VAR xVar IN IdeModelConverter.ConvertLocals(pair:Value, owner, source)
                    w:Item()
                    WriteLocal(w, xVar)
                NEXT
                w:EndArray()
            NEXT
            w:EndObject()
            w:Name("unsupported")
            w:BeginArray()
            FOREACH VAR u IN result:File:Unsupported
                w:Item()
                w:BeginObject()
                w:S("construct", u:Construct)
                w:I("start", u:Start)
                w:I("stop", u:Stop)
                w:EndObject()
            NEXT
            w:EndArray()
            w:EndObject()
            RETURN w:ToString()

        PRIVATE STATIC METHOD Stamp(path AS STRING) AS STRING
            RETURN File.GetLastWriteTime(path):ToString("yyyy-MM-dd HH:mm:ss", CultureInfo.InvariantCulture)

        PRIVATE STATIC METHOD IsGac(path AS STRING) AS LOGIC
            RETURN path:IndexOf("\GAC_MSIL\", StringComparison.OrdinalIgnoreCase) >= 0

        /// <summary>The JSON of one source file. A crash replaces all parse results with the exception.</summary>
        PRIVATE STATIC METHOD DumpFile(path AS STRING, dialect AS STRING, vsValues AS IList<STRING>) AS STRING
            TRY
                VAR w := IdeJsonWriter{}
                w:BeginObject()
                w:S("path", path)
                w:S("dialect", dialect)
                WriteResults(w, path, dialect, vsValues)
                w:EndObject()
                RETURN w:ToString()
            CATCH e AS Exception
                VAR w := IdeJsonWriter{}
                w:BeginObject()
                w:S("path", path)
                w:S("dialect", dialect)
                w:S("crash", e:GetType():FullName + ": " + e:Message)
                w:Name("entities")
                w:BeginArray()
                w:EndArray()
                w:Name("blocks")
                w:BeginArray()
                w:EndArray()
                w:Name("localsByEntity")
                w:BeginObject()
                w:EndObject()
                w:Name("unsupported")
                w:BeginArray()
                w:EndArray()
                w:EndObject()
                RETURN w:ToString()
            END TRY

        PRIVATE STATIC METHOD WriteResults(w AS IdeJsonWriter, path AS STRING, dialect AS STRING, vsValues AS IList<STRING>) AS VOID
            VAR fullPath := Path.GetFullPath(path)
            VAR source := File.ReadAllText(fullPath)
            VAR tokens := BaselineModel.Lex(BaselineModel.FileFor(fullPath, dialect, vsValues), source)
            IF tokens == NULL
                THROW InvalidOperationException{"SourceWalker.Lex returned no token stream"}
            ENDIF
            VAR entityParser := Parse(fullPath, dialect, vsValues, tokens, FALSE)
            VAR blockParser := Parse(fullPath, dialect, vsValues, tokens, TRUE)

            // entities, and their keys: ParentPath|Kind|Name|occurrence (IdeKeys.EntityKey)
            VAR entities := List<XSourceEntity>{entityParser:EntityList}
            VAR keys := List<STRING>{}
            VAR counts := Dictionary<STRING, INT>{StringComparer.Ordinal}
            w:Name("entities")
            w:BeginArray()
            FOREACH VAR entity IN entities
                VAR parentPath := ParentPath(entity)
                VAR key := parentPath + "|" + EnumName(typeof(Kind), (INT) entity:Kind) + "|" + entity:Name
                LOCAL occurrence AS INT
                IF ! counts:TryGetValue(key, OUT occurrence)
                    occurrence := 0
                ENDIF
                counts[key] := occurrence + 1
                keys:Add(key + "|" + occurrence:ToString(CultureInfo.InvariantCulture))
                w:Item()
                WriteEntity(w, entity, parentPath)
            NEXT
            w:EndArray()

            w:Name("blocks")
            w:BeginArray()
            FOREACH VAR block IN blockParser:BlockList
                w:Item()
                WriteBlock(w, block)
            NEXT
            w:EndArray()

            VAR locals := SortedDictionary<STRING, List<XSourceVariableSymbol>>{StringComparer.Ordinal}
            FOR VAR i := 0 TO entities:Count - 1
                IF entities[i] IS XSourceMemberSymbol VAR xMember .AND. xMember:Kind:HasBody()
                    locals[keys[i]] := ParseLocals(fullPath, dialect, vsValues, source, xMember)
                ENDIF
            NEXT
            w:Name("localsByEntity")
            w:BeginObject()
            FOREACH VAR pair IN locals
                w:Name(pair:Key)
                w:BeginArray()
                FOREACH VAR xVar IN pair:Value
                    w:Item()
                    WriteLocal(w, xVar)
                NEXT
                w:EndArray()
            NEXT
            w:EndObject()

            // the old side has no unsupported constructs
            w:Name("unsupported")
            w:BeginArray()
            w:EndArray()

        /// <summary>XsParser.Parse on its own XFile (SaveToDisk FALSE), without locals.</summary>
        PRIVATE STATIC METHOD Parse(path AS STRING, dialect AS STRING, vsValues AS IList<STRING>, tokens AS IList<IToken>, lBlocks AS LOGIC) AS XsParser
            VAR file := BaselineModel.FileFor(path, dialect, vsValues)
            VAR parser := XsParser{file, file:Project:ParseOptions:Dialect}
            parser:SaveToDisk := FALSE
            parser:Parse(tokens, lBlocks, FALSE)
            RETURN parser

        /// <summary>The locals of a member, as MemberExtensions.GetLocals gets them: ParseLocals on the member's source text.</summary>
        PRIVATE STATIC METHOD ParseLocals(path AS STRING, dialect AS STRING, vsValues AS IList<STRING>, source AS STRING, xMember AS XSourceMemberSymbol) AS List<XSourceVariableSymbol>
            VAR start := xMember:Interval:Start
            VAR width := xMember:Interval:Width
            IF start + width > source:Length
                width := source:Length - start
            ENDIF
            LOCAL memberSource AS STRING
            IF start < source:Length .AND. width > 0
                memberSource := source:Substring(start, width)
            ELSE
                memberSource := source
            ENDIF
            VAR walker := SourceWalker{BaselineModel.FileFor(path, dialect, vsValues), FALSE}
            RETURN walker:ParseLocals(memberSource, xMember)

        /// <summary>The names of the enclosing types (not namespaces, not members), outermost first, joined by "/".</summary>
        PRIVATE STATIC METHOD ParentPath(entity AS XSourceEntity) AS STRING
            VAR names := List<STRING>{}
            VAR parent := entity:Parent
            LOCAL depth := 0 AS INT
            DO WHILE parent != NULL .AND. depth < 100
                IF parent IS XSourceTypeSymbol VAR type .AND. ! XSourceTypeSymbol.IsGlobalType(type) .AND. type:Kind != Kind.Namespace
                    names:Insert(0, type:Name)
                ENDIF
                parent := parent:Parent
                depth++
            ENDDO
            RETURN String.Join("/", names)

        PRIVATE STATIC METHOD WriteEntity(w AS IdeJsonWriter, entity AS XSourceEntity, parentPath AS STRING) AS VOID
            VAR xMember := entity ASTYPE XSourceMemberSymbol
            VAR type := entity ASTYPE XSourceTypeSymbol
            w:BeginObject()
            w:S("kind", EnumName(typeof(Kind), (INT) entity:Kind))
            w:S("name", entity:Name)
            w:S("parentPath", parentPath)
            w:S("namespace", entity:Namespace)
            w:Strings("modifiers", ModifierNames(entity:Attributes))
            w:S("typeName", entity:TypeName)
            IF type != NULL
                w:S("baseTypeName", type:BaseTypeName)
                w:Strings("interfaces", type:Interfaces)
                w:Strings("typeParameters", type:TypeParameters)
                w:Strings("constraints", type:TypeParameterConstraints)
            ELSEIF xMember != NULL
                w:Strings("interfaces", NULL)
                w:Strings("typeParameters", xMember:TypeParameters)
                w:Strings("constraints", xMember:TypeParameterConstraints)
                // CallingConvention.None (0) means: not set
                IF xMember:CallingConvention != CallingConvention.None
                    w:S("callingConvention", EnumName(typeof(CallingConvention), (INT) xMember:CallingConvention))
                ENDIF
            ELSE
                w:Strings("interfaces", NULL)
                w:Strings("typeParameters", NULL)
                w:Strings("constraints", NULL)
            ENDIF
            w:B("isExtension", xMember != NULL .AND. xMember:IsExtension)
            w:B("isPartial", type != NULL .AND. type:IsPartial)
            IF type != NULL
                w:S("classType", EnumName(typeof(XDialect), (INT) type:ClassType))
            ENDIF
            // SubType is only set for _DLL entities; 0 (Kind.Namespace) means: not set
            IF xMember != NULL .AND. xMember:SubType != (Kind) 0
                w:S("subType", EnumName(typeof(Kind), (INT) xMember:SubType))
            ENDIF
            w:S("value", entity:Value)
            w:Name("parameters")
            w:BeginArray()
            IF xMember != NULL
                FOREACH p AS IXParameterSymbol IN xMember:Parameters
                    w:Item()
                    WriteParameter(w, (XSourceParameterSymbol) p)
                NEXT
            ENDIF
            w:EndArray()
            w:S("customAttributes", entity:CustomAttributes)
            w:B("singleLine", entity:SingleLine)
            w:S("xmlComments", entity:XmlComments)
            w:I("startOfXmlComments", entity:StartOfXmlComments)
            IF type != NULL
                w:S("sourceCode", type:SourceCode)
            ELSEIF xMember != NULL
                w:S("sourceCode", xMember:SourceCode)
            ENDIF
            w:Name("blockTokens")
            w:BeginArray()
            FOREACH VAR token IN entity:BlockTokens
                w:Item()
                WriteToken(w, token)
            NEXT
            w:EndArray()
            WriteSpan(w, entity:Range, entity:Interval)
            w:EndObject()

        PRIVATE STATIC METHOD WriteParameter(w AS IdeJsonWriter, p AS XSourceParameterSymbol) AS VOID
            w:BeginObject()
            w:S("name", p:Name)
            w:S("typeName", p:TypeName)
            w:S("paramKind", EnumName(typeof(ParamType), (INT) p:ParamType))
            w:S("defaultValue", p:Value)
            WriteSpan(w, p:Range, p:Interval)
            w:EndObject()

        PRIVATE STATIC METHOD WriteBlock(w AS IdeJsonWriter, block AS XSourceBlock) AS VOID
            w:BeginObject()
            w:S("keyword", KeywordName(block:XKeyword))
            IF block:Token != NULL
                w:Name("token")
                WriteToken(w, block:Token)
            ENDIF
            w:Name("children")
            w:BeginArray()
            FOREACH VAR child IN block:Children
                w:Item()
                w:BeginObject()
                w:S("keyword", KeywordName(child:Keyword))
                IF child:Token != NULL
                    w:Name("token")
                    WriteToken(w, child:Token)
                ENDIF
                w:EndObject()
            NEXT
            w:EndArray()
            w:B("closed", block:Closed)
            w:B("canJump", block:CanJump)
            w:EndObject()

        PRIVATE STATIC METHOD WriteLocal(w AS IdeJsonWriter, xVar AS XSourceVariableSymbol) AS VOID
            LOCAL localKind AS STRING
            IF xVar IS XSourceImpliedVariableSymbol
                localKind := "Var"
            ELSEIF xVar:Kind == Kind.Undeclared
                localKind := "Undeclared"
            ELSE
                localKind := EnumName(typeof(LocalType), (INT) xVar:LocalType)
            ENDIF
            w:BeginObject()
            w:S("name", xVar:Name)
            w:S("typeName", xVar:TypeName)
            w:S("localKind", localKind)
            w:B("isArray", xVar:IsArray)
            w:S("expression", TokensText(xVar:Expression))
            WriteSpan(w, xVar:Range, xVar:Interval)
            w:EndObject()
            IF _localDetails != NULL
                _localDetails:Append(xVar:Name):Append(c'|')
                IF xVar IS XSourceImpliedVariableSymbol VAR implied
                    _localDetails:Append(implied:ImpliedKind:ToString())
                ENDIF
                _localDetails:Append(c'|')
                IF xVar:Expression != NULL
                    FOREACH token AS IToken IN xVar:Expression
                        _localDetails:Append(token:Type:ToString(CultureInfo.InvariantCulture)):Append(c' ')
                    NEXT
                ENDIF
                _localDetails:Append(e"\n")
            ENDIF

        /// <summary>An IdeToken object: XSharpLexer symbolic name, start offset, 0-based line.</summary>
        PRIVATE STATIC METHOD WriteToken(w AS IdeJsonWriter, token AS IToken) AS VOID
            w:BeginObject()
            w:S("type", XSharpLexer.DefaultVocabulary:GetSymbolicName(token:Type))
            w:I("start", token:StartIndex)
            w:I("line", token:Line - 1)
            w:EndObject()

        PRIVATE STATIC METHOD WriteSpan(w AS IdeJsonWriter, range AS TextRange, interval AS TextInterval) AS VOID
            w:Name("span")
            w:BeginObject()
            w:I("startLine", range:StartLine)
            w:I("startColumn", range:StartColumn)
            w:I("endLine", range:EndLine)
            w:I("endColumn", range:EndColumn)
            w:I("start", interval:Start)
            w:I("stop", interval:Stop)
            w:EndObject()

        /// <summary>Kw1, or Kw1 + " " + Kw2, as XTokenType names.</summary>
        PRIVATE STATIC METHOD KeywordName(keyword AS XKeyword) AS STRING
            VAR name := EnumName(typeof(XTokenType), (INT) keyword:Kw1)
            IF keyword:Kw2 != XTokenType.None
                name += " " + EnumName(typeof(XTokenType), (INT) keyword:Kw2)
            ENDIF
            RETURN name

        /// <summary>The text of an expression's tokens, as XsParser.TokensAsString(tokens, TRUE) builds it.</summary>
        /// <summary>The "name|kind" part of each line of the local details (without the expression's token types).</summary>
        PRIVATE STATIC METHOD KindsOnly(details AS STRING) AS STRING
            VAR sb := StringBuilder{}
            FOREACH VAR line IN details:Split(<CHAR>{c'\n'}, StringSplitOptions.RemoveEmptyEntries)
                sb:Append(line:Substring(0, line:LastIndexOf(c'|'))):Append(c'\n')
            NEXT
            RETURN sb:ToString()

        PRIVATE STATIC METHOD TokensText(tokens AS IList<IToken>) AS STRING
            IF tokens == NULL .OR. tokens:Count == 0
                RETURN NULL
            ENDIF
            VAR sb := StringBuilder{}
            FOREACH token AS IToken IN tokens
                IF token IS XSharpToken VAR xt .AND. xt:HasTrivia
                    sb:Append(xt:TriviaAsText)
                ENDIF
                sb:Append(token:CleanText())
            NEXT
            RETURN sb:ToString():Trim()

        /// <summary>The flag names of a Modifiers value, one per set bit (first-declared name: Private, not Hidden), sorted ordinally.</summary>
        PRIVATE STATIC METHOD ModifierNames(value AS Modifiers) AS List<STRING>
            VAR names := List<STRING>{}
            // Modifiers is a 32-bit enum (AS LONG)
            VAR bits := (INT) value
            FOR VAR bit := 0 TO 31
                VAR flag := 1 << bit
                IF _AND(bits, flag) != 0
                    names:Add(EnumName(typeof(Modifiers), flag))
                ENDIF
            NEXT
            names:Sort(StringComparer.Ordinal)
            RETURN names

        /// <summary>The first-declared member name of an enum value (aliases share a value), or the number.</summary>
        PRIVATE STATIC METHOD EnumName(enumType AS System.Type, value AS INT64) AS STRING
            LOCAL names AS Dictionary<INT64, STRING>
            IF ! _enumNames:TryGetValue(enumType, OUT names)
                names := Dictionary<INT64, STRING>{}
                FOREACH field AS FieldInfo IN enumType:GetFields(BindingFlags.Public | BindingFlags.Static)
                    VAR number := Convert.ToInt64(field:GetValue(NULL), CultureInfo.InvariantCulture)
                    IF ! names:ContainsKey(number)
                        names:Add(number, field:Name)
                    ENDIF
                NEXT
                _enumNames:Add(enumType, names)
            ENDIF
            LOCAL name AS STRING
            IF names:TryGetValue(value, OUT name)
                RETURN name
            ENDIF
            RETURN value:ToString(CultureInfo.InvariantCulture)
    END CLASS

END NAMESPACE
