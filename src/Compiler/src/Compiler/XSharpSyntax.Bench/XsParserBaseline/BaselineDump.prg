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
        /// The seam's local details (final review C1): when set, WriteLocal adds each local's ImpliedKind and the token types of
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
