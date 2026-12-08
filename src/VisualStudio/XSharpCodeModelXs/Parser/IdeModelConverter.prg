//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING LanguageService.SyntaxTree
USING LanguageService.CodeAnalysis.XSharp
USING LanguageService.CodeAnalysis.XSharp.SyntaxParser
USING XSharp.Syntax.Ide
USING XSharp.Settings

BEGIN NAMESPACE XSharpModel

    /// <summary>What <see cref="IdeModelConverter.Convert"/> builds: the lists XsParser.Parse hands to the code model.</summary>
    CLASS IdeConversion
        PROPERTY Entities     AS IList<XSourceEntity>                     AUTO := List<XSourceEntity>{}
        PROPERTY Blocks       AS IList<XSourceBlock>                      AUTO := List<XSourceBlock>{}
        PROPERTY Locals       AS IList<XSourceVariableSymbol>             AUTO := List<XSourceVariableSymbol>{}
        PROPERTY Types        AS XDictionary<STRING, XSourceTypeSymbol>   AUTO := XDictionary<STRING, XSourceTypeSymbol>{StringComparer.InvariantCultureIgnoreCase}
        PROPERTY Usings       AS IList<XSourceUsing>                      AUTO := List<XSourceUsing>{}
        PROPERTY CommentTasks AS IList<XCommentTask>                      AUTO := List<XCommentTask>{}
        PROPERTY IncludeFiles AS IList<STRING>                            AUTO := List<STRING>{}
    END CLASS

    /// <summary>
    /// The new parser's outline model (XSharp.Syntax.Ide) as the code model's own objects: the
    /// inverse of the old side's dump (XsParserBaseline BaselineDump), field by field. What the outline model does not carry
    /// is rebuilt the way XsParser builds it: the parent links (from ParentPath, the local functions' enclosing member and the
    /// namespace that contains a type), the type list and the namespace usings (XsParser.Parse after its token loop), and the
    /// comment tasks (XsParser.AddCommentLine). Tokens are Antlr tokens with the type, text, offsets, line and column of the
    /// source; the outline model gives type, start and line, the text is the word at the start.
    /// </summary>
    STATIC CLASS IdeModelConverter
        PRIVATE STATIC _tokenTypes AS Dictionary<STRING, INT>

        STATIC METHOD Convert(result AS IdeParseResult, source AS STRING, file AS XFile, lLocals AS LOGIC) AS IdeConversion
            VAR conversion := IdeConversion{}
            VAR lineStarts := LineStarts(source)
            VAR globalType := file:GlobalType
            IF globalType != NULL
                globalType:ClearMembers()
            ENDIF
            VAR typesByPath := Dictionary<STRING, XSourceTypeSymbol>{StringComparer.Ordinal}
            VAR namespaces := List<XSourceTypeSymbol>{}
            LOCAL lastMember := NULL AS XSourceEntity
            VAR keys := List<STRING>{}
            VAR counts := Dictionary<STRING, INT>{StringComparer.Ordinal}
            FOREACH ide AS IdeEntity IN result:File:Entities
                VAR entity := NewEntity(ide, file, source, lineStarts)
                conversion:Entities:Add(entity)
                VAR key := ide:ParentPath + "|" + ide:Kind + "|" + ide:Name
                LOCAL occurrence AS INT
                IF ! counts:TryGetValue(key, OUT occurrence)
                    occurrence := 0
                ENDIF
                counts[key] := occurrence + 1
                keys:Add(key + "|" + occurrence:ToString())
                VAR parentPath := IIF(ide:ParentPath == NULL, "", ide:ParentPath)
                IF entity IS XSourceUsing VAR xUsing
                    conversion:Usings:Add(xUsing)
                    globalType?:AddMember(xUsing)
                ELSEIF entity:Kind:IsGlobalTypeMember() .AND. entity IS XSourceMemberSymbol VAR xGlobal
                    globalType?:AddMember(xGlobal)
                ELSEIF entity:Kind:IsLocal()
                    entity:Parent := lastMember
                ELSEIF entity IS XSourceTypeSymbol VAR xType
                    LOCAL parentType := NULL AS XSourceTypeSymbol
                    IF parentPath:Length > 0
                        typesByPath:TryGetValue(parentPath, OUT parentType)
                    ELSE
                        parentType := InnermostNamespace(namespaces, xType)
                    ENDIF
                    parentType?:AddChild(xType)
                ELSEIF entity IS XSourceMemberSymbol VAR xMember
                    LOCAL owner := NULL AS XSourceTypeSymbol
                    IF parentPath:Length > 0 .AND. typesByPath:TryGetValue(parentPath, OUT owner)
                        owner:AddMember(xMember)
                    ELSEIF parentPath:Length == 0 .AND. entity:Kind == Kind.Namespace
                        globalType?:AddMember(xMember)
                    ENDIF
                ENDIF
                IF entity IS XSourceTypeSymbol VAR type
                    IF type:Kind == Kind.Namespace
                        namespaces:Add(type)
                    ELSE
                        typesByPath[IIF(parentPath:Length > 0, parentPath + "/", "") + type:Name] := type
                    ENDIF
                ELSEIF ! entity:Kind:IsLocal() .AND. entity IS XSourceMemberSymbol
                    lastMember := entity
                ENDIF
            NEXT

            IF conversion:Entities:Count == 0 .AND. globalType != NULL
                // XsParser adds at least one entity that represents the global namespace: from the first to the last token
                conversion:Entities:Add(GlobalScopeEntity(globalType, file, source))
            ENDIF

            // the type list and the namespace usings, as XsParser builds them after its token loop
            IF globalType != NULL
                conversion:Types:Add(globalType:Name, globalType)
            ENDIF
            FOREACH VAR entity IN conversion:Entities
                IF entity IS XSourceTypeSymbol VAR type
                    IF type:Kind == Kind.Namespace
                        AddNameSpaceToUsing(conversion:Usings, type:Name)
                    ELSE
                        VAR ns := DottedNamePart(type)
                        IF ns:Length > 0
                            AddNameSpaceToUsing(conversion:Usings, ns)
                        ENDIF
                    ENDIF
                    IF ! conversion:Types:ContainsKey(type:FullName)
                        conversion:Types:Add(type:FullName, type)
                    ELSE
                        conversion:Types[type:FullName]:AddMembers(type:XMembers)
                    ENDIF
                ENDIF
            NEXT

            FOREACH VAR ideBlock IN result:File:Blocks
                VAR block := XSourceBlock{KeywordOf(ideBlock:Keyword), TokenOf(ideBlock:Token, source, lineStarts)}
                FOREACH VAR child IN ideBlock:Children
                    block:Children:Add(XBlockChild{KeywordOf(child:Keyword), TokenOf(child:Token, source, lineStarts)})
                NEXT
                conversion:Blocks:Add(block)
            NEXT

            IF lLocals
                // keys: the facade's entities (the global scope entity has no locals)
                FOR VAR i := 0 TO keys:Count - 1
                    LOCAL ideLocals AS List<IdeLocal>
                    IF result:File:LocalsByEntity:TryGetValue(keys[i], OUT ideLocals)
                        conversion:Locals:AddRange(ConvertLocals(ideLocals, conversion:Entities[i], source))
                    ENDIF
                NEXT
            ENDIF

            FOREACH VAR comment IN result:Comments
                AddCommentTasks(conversion:CommentTasks, comment, file)
            NEXT
            conversion:IncludeFiles:AddRange(result:IncludeFiles)
            RETURN conversion

        /// <summary>The locals of one member (IdeFile.LocalsByEntity), with <paramref name="parent"/> as their parent.</summary>
        STATIC METHOD ConvertLocals(locals AS IList<IdeLocal>, parent AS XSourceEntity, source AS STRING) AS List<XSourceVariableSymbol>
            VAR result := List<XSourceVariableSymbol>{}
            FOREACH VAR ideLocal IN locals
                VAR range := RangeOf(ideLocal:Span)
                VAR interval := IntervalOf(ideLocal:Span)
                LOCAL xVar AS XSourceVariableSymbol
                SWITCH ideLocal:LocalKind
                CASE "Var"
                    VAR implied := XSourceImpliedVariableSymbol{parent, ideLocal:Name, range, interval}
                    // the implied-type lookup of the language service switches on it (XSharpLookup.ResolveImpliedType)
                    IF ! String.IsNullOrEmpty(ideLocal:ImpliedKind)
                        implied:ImpliedKind := (ImpliedKind) Enum.Parse(typeof(ImpliedKind), ideLocal:ImpliedKind)
                    ENDIF
                    xVar := implied
                    xVar:TypeName := ideLocal:TypeName
                CASE "Undeclared"
                    xVar := XSourceUndeclaredVariableSymbol{parent, ideLocal:Name, range, interval}
                    xVar:TypeName := ideLocal:TypeName
                OTHERWISE
                    xVar := XSourceVariableSymbol{parent, ideLocal:Name, range, interval, ideLocal:TypeName}
                    IF ! String.IsNullOrEmpty(ideLocal:LocalKind)
                        xVar:LocalType := (LocalType) Enum.Parse(typeof(LocalType), ideLocal:LocalKind)
                    ENDIF
                END SWITCH
                xVar:IsArray := ideLocal:IsArray
                IF ! String.IsNullOrEmpty(ideLocal:Expression)
                    xVar:Expression := ExpressionTokens(ideLocal:Expression, parent)
                    xVar:Value := ideLocal:Expression
                ENDIF
                xVar:File := parent?:File
                result:Add(xVar)
            NEXT
            RETURN result

        /// <summary>
        /// A local's expression as XsParser hands it to the code model (ParseExpressionAsTokens: the tokens of the default
        /// channel), lexed from its text with the project's options: the implied-type lookup of the language service walks
        /// them by type (LPAREN, TO, nested braces). The lexer tells keywords from identifiers by their place in the statement
        /// (EVENT at its start, an identifier after :=), so the text is lexed after "x :=", where XsParser met it.
        /// </summary>
        PRIVATE STATIC METHOD ExpressionTokens(text AS STRING, parent AS XSourceEntity) AS List<IToken>
            VAR options := XSharpParseOptions.Default
            IF parent?:File?:Project?:ParseOptions != NULL
                options := (XSharpParseOptions) parent:File:Project:ParseOptions
            ENDIF
            VAR result := List<IToken>{}
            // as VsParser.LexerHelper lexes (the options decide the dialect's keywords)
            VAR lexer := XSharpLexer.Create("x := " + text, "", options)
            lexer:Options := options
            VAR stream := (BufferedTokenStream) lexer:GetTokenStream()
            stream:Fill()
            LOCAL prefix := 2 AS INT
            FOREACH token AS IToken IN stream:GetTokens()
                // EOF is -1
                IF token:Channel == 0 .AND. token:Type > 0 .AND. token:Type != XSharpLexer.EOS
                    IF prefix > 0
                        prefix--
                    ELSE
                        result:Add(token)
                    ENDIF
                ENDIF
            NEXT
            RETURN result

        PRIVATE STATIC METHOD NewEntity(ide AS IdeEntity, file AS XFile, source AS STRING, lineStarts AS List<INT>) AS XSourceEntity
            VAR kind := (Kind) Enum.Parse(typeof(Kind), ide:Kind)
            VAR mods := ModifiersOf(ide:Modifiers)
            VAR range := RangeOf(ide:Span)
            VAR interval := IntervalOf(ide:Span)
            LOCAL entity AS XSourceEntity
            IF kind == Kind.Using
                VAR xUsing := XSourceUsing{ide:Name, mods, range, interval, ide:TypeName}
                xUsing:SourceCode := ide:SourceCode
                entity := xUsing
            ELSEIF ! String.IsNullOrEmpty(ide:ClassType)
                // only types have a class type (the dump writes it for XSourceTypeSymbol only)
                VAR xType := XSourceTypeSymbol{ide:Name, kind, mods, range, interval, file, NULL}
                IF ! String.IsNullOrEmpty(ide:BaseTypeName)
                    xType:BaseTypeName := ide:BaseTypeName
                ENDIF
                FOREACH VAR name IN ide:Interfaces
                    xType:AddInterface(name)
                NEXT
                FOREACH VAR name IN ide:TypeParameters
                    xType:AddTypeParameter(name)
                NEXT
                FOREACH VAR name IN ide:Constraints
                    xType:AddConstraints(name)
                NEXT
                xType:ClassType := (XDialect) Enum.Parse(typeof(XDialect), ide:ClassType)
                xType:IsPartial := ide:IsPartial
                xType:SourceCode := ide:SourceCode
                IF ! String.IsNullOrEmpty(ide:TypeName)
                    xType:TypeName := ide:TypeName
                ENDIF
                IF ide:Invoke != NULL .AND. NewEntity(ide:Invoke, file, source, lineStarts) IS XSourceMemberSymbol VAR invoke
                    // a delegate's signature is its Invoke member, a member of the type outside the entity list (XsParser.ParseDelegate)
                    xType:AddMember(invoke)
                ENDIF
                IF ide:PrimaryConstructor != NULL .AND. NewEntity(ide:PrimaryConstructor, file, source, lineStarts) IS XSourceMemberSymbol VAR ctor
                    // The constructor of the primary-constructor parameters, a member outside the entity list (XsParser.ParseTypeDef)
                    xType:AddMember(ctor)
                ENDIF
                entity := xType
            ELSE
                VAR sig := XMemberSignature{}
                sig:Id := ide:Name
                sig:DataType := ide:TypeName
                sig:IsExtension := ide:IsExtension
                IF ! String.IsNullOrEmpty(ide:CallingConvention)
                    sig:CallingConvention := (CallingConvention) Enum.Parse(typeof(CallingConvention), ide:CallingConvention)
                ENDIF
                FOREACH VAR name IN ide:TypeParameters
                    sig:TypeParameters:Add(name)
                NEXT
                FOREACH VAR name IN ide:Constraints
                    sig:TypeParameterContraints:Add(name)
                NEXT
                FOREACH VAR ideParameter IN ide:Parameters
                    VAR parameter := XSourceParameterSymbol{NULL, ideParameter:Name, RangeOf(ideParameter:Span), IntervalOf(ideParameter:Span), ideParameter:TypeName}
                    IF ! String.IsNullOrEmpty(ideParameter:ParamKind)
                        parameter:ParamType := (ParamType) Enum.Parse(typeof(ParamType), ideParameter:ParamKind)
                    ENDIF
                    parameter:Value := ideParameter:DefaultValue
                    parameter:File := file
                    sig:Parameters:Add(parameter)
                NEXT
                VAR xMember := XSourceMemberSymbol{sig, kind, mods, range, interval, NULL, mods:HasFlag(Modifiers.Static)}
                IF ! String.IsNullOrEmpty(ide:SubType)
                    xMember:SubType := (Kind) Enum.Parse(typeof(Kind), ide:SubType)
                ENDIF
                xMember:SourceCode := ide:SourceCode
                entity := xMember
            ENDIF
            entity:Namespace := IIF(ide:Namespace == NULL, "", ide:Namespace)
            entity:CustomAttributes := ide:CustomAttributes
            entity:SingleLine := ide:SingleLine
            entity:Value := ide:Value
            entity:XmlComments := ide:XmlComments
            entity:StartOfXmlComments := ide:StartOfXmlComments
            entity:File := file
            FOREACH VAR ideToken IN ide:BlockTokens
                entity:BlockTokens:Add(TokenOf(ideToken, source, lineStarts))
            NEXT
            RETURN entity

        /// <summary>
        /// XsParser's entity for a file without entities: a Namespace member named like the global type, Export, over the whole
        /// text (its first token to its last: the line break that ends the text, or the last character).
        /// </summary>
        PRIVATE STATIC METHOD GlobalScopeEntity(globalType AS XSourceTypeSymbol, file AS XFile, source AS STRING) AS XSourceMemberSymbol
            LOCAL lineBreaks := 0 AS INT
            LOCAL lastLineStart := 0 AS INT
            FOR VAR i := 0 TO source:Length - 1
                IF source[i] == c'\n'
                    lineBreaks++
                    lastLineStart := i + 1
                ENDIF
            NEXT
            VAR endColumn := IIF(lastLineStart >= source:Length, 0, source:Length - lastLineStart - 1)
            VAR range := TextRange{0, 0, lineBreaks, endColumn}
            VAR interval := TextInterval{0, source:Length - 1}
            VAR xMember := XSourceMemberSymbol{globalType:Name, Kind.Namespace, Modifiers.Export, range, interval, "", NULL, FALSE}
            xMember:File := file
            xMember:SourceCode := source
            globalType:AddMember(xMember)
            RETURN xMember

        /// <summary>The namespace (a non-single-line Namespace entity) whose span contains the type's start, innermost first.</summary>
        PRIVATE STATIC METHOD InnermostNamespace(namespaces AS List<XSourceTypeSymbol>, type AS XSourceTypeSymbol) AS XSourceTypeSymbol
            FOR VAR i := namespaces:Count - 1 DOWNTO 0
                VAR ns := namespaces[i]
                IF ! ns:SingleLine .AND. ns:Interval:Start < type:Interval:Start .AND. type:Interval:Start <= ns:Interval:Stop
                    RETURN ns
                ENDIF
            NEXT
            RETURN NULL

        /// <summary>
        /// The namespace part a dotted type name added to its namespace (XsParser: "CLASS A.B.Foo" adds "A.B" to the usings):
        /// the type's namespace without the namespace it is declared in.
        /// </summary>
        PRIVATE STATIC METHOD DottedNamePart(type AS XSourceTypeSymbol) AS STRING
            VAR ns := IIF(type:Namespace == NULL, "", type:Namespace)
            VAR parent := type:Parent ASTYPE XSourceTypeSymbol
            IF parent == NULL .OR. XSourceTypeSymbol.IsGlobalType(parent)
                RETURN ns
            ENDIF
            IF parent:Kind != Kind.Namespace
                RETURN ""
            ENDIF
            VAR outer := parent:FullName
            IF ns:StartsWith(outer + ".", StringComparison.OrdinalIgnoreCase)
                RETURN ns:Substring(outer:Length + 1)
            ENDIF
            RETURN ""

        /// <summary>XsParser.AddNameSpaceToUsing: the name and every prefix of it, each once (case-insensitive).</summary>
        PRIVATE STATIC METHOD AddNameSpaceToUsing(usings AS IList<XSourceUsing>, name AS STRING) AS VOID
            VAR pos := name:LastIndexOf(".")
            AddUniqueUsing(usings, name)
            DO WHILE pos > 0
                name := name:Substring(0, pos)
                AddUniqueUsing(usings, name)
                pos := name:LastIndexOf(".")
            ENDDO

        PRIVATE STATIC METHOD AddUniqueUsing(usings AS IList<XSourceUsing>, name AS STRING) AS VOID
            FOREACH VAR u IN usings
                IF String.Compare(u:Name, name, TRUE) == 0
                    RETURN
                ENDIF
            NEXT
            usings:Add(XSourceUsing{name, Modifiers.None})

        /// <summary>XsParser.AddCommentLine for one comment and every comment token of the solution.</summary>
        PRIVATE STATIC METHOD AddCommentTasks(tasks AS IList<XCommentTask>, comment AS IdeComment, file AS XFile) AS VOID
            FOREACH VAR cmtToken IN XSolution.CommentTokens
                IF comment:Text:IndexOf(cmtToken:Text, StringComparison.OrdinalIgnoreCase) < 0
                    LOOP
                ENDIF
                IF ! comment:MultiLine
                    AddCommentLine(tasks, comment:Text:Substring(2):Trim(), comment, cmtToken, file)
                ELSE
                    VAR text := comment:Text:Substring(2, comment:Text:Length - 4)
                    FOREACH VAR line IN text:Split(<CHAR>{c'\r', c'\n'}, StringSplitOptions.RemoveEmptyEntries)
                        AddCommentLine(tasks, line, comment, cmtToken, file)
                    NEXT
                ENDIF
            NEXT

        PRIVATE STATIC METHOD AddCommentLine(tasks AS IList<XCommentTask>, text AS STRING, comment AS IdeComment, cmtToken AS XCommentToken, file AS XFile) AS VOID
            text := text:Trim()
            IF text:IndexOf(cmtToken:Text, StringComparison.OrdinalIgnoreCase) == 0 .AND. text:Length > cmtToken:Text:Length
                VAR nextChar := text[cmtToken:Text:Length]
                IF ! Char.IsLetterOrDigit(nextChar)
                    tasks:Add(XCommentTask{}{File := file, Line := comment:Line, Column := comment:Column, Priority := cmtToken:Priority, Comment := text})
                ENDIF
            ENDIF

        PRIVATE STATIC METHOD KeywordOf(name AS STRING) AS XKeyword
            VAR parts := name:Split(<CHAR>{c' '}, StringSplitOptions.RemoveEmptyEntries)
            // arrays are 1-based in this project (no /az)
            VAR kw1 := (XTokenType) Enum.Parse(typeof(XTokenType), parts[1])
            VAR kw2 := IIF(parts:Length > 1, (XTokenType) Enum.Parse(typeof(XTokenType), parts[2]), XTokenType.None)
            RETURN XKeyword{kw1, kw2}

        /// <summary>A token of the source: the lexer type of its symbolic name, the word at its start as text.</summary>
        PRIVATE STATIC METHOD TokenOf(ideToken AS IdeToken, source AS STRING, lineStarts AS List<INT>) AS IToken
            IF ideToken == NULL
                RETURN NULL
            ENDIF
            VAR start := ideToken:Start
            VAR stop := start
            DO WHILE stop < source:Length .AND. (Char.IsLetterOrDigit(source[stop]) .OR. source[stop] == c'_' .OR. source[stop] == c'#')
                stop++
            ENDDO
            IF stop == start
                DO WHILE stop < source:Length .AND. ! Char.IsWhiteSpace(source[stop]) .AND. ! Char.IsLetterOrDigit(source[stop])
                    stop++
                ENDDO
            ENDIF
            IF stop == start .AND. start < source:Length
                stop++
            ENDIF
            VAR token := CommonToken{TokenType(ideToken:Type), IIF(start < source:Length, source:Substring(start, stop - start), "")}
            token:StartIndex := start
            token:StopIndex := stop - 1
            token:Line := ideToken:Line + 1
            token:Column := start - lineStarts[Math.Min(Math.Max(ideToken:Line, 0), lineStarts:Count - 1)]
            RETURN token

        PRIVATE STATIC METHOD TokenType(symbolicName AS STRING) AS INT
            IF _tokenTypes == NULL
                VAR types := Dictionary<STRING, INT>{StringComparer.Ordinal}
                VAR vocabulary := XSharpLexer.DefaultVocabulary
                FOR VAR i := 0 TO vocabulary:MaxTokenType
                    VAR name := vocabulary:GetSymbolicName(i)
                    IF name != NULL .AND. ! types:ContainsKey(name)
                        types:Add(name, i)
                    ENDIF
                NEXT
                _tokenTypes := types
            ENDIF
            LOCAL type AS INT
            IF symbolicName != NULL .AND. _tokenTypes:TryGetValue(symbolicName, OUT type)
                RETURN type
            ENDIF
            RETURN 0

        PRIVATE STATIC METHOD ModifiersOf(names AS IList<STRING>) AS Modifiers
            LOCAL result := Modifiers.None AS Modifiers
            FOREACH VAR name IN names
                result := _OR(result, (Modifiers) Enum.Parse(typeof(Modifiers), name))
            NEXT
            RETURN result

        PRIVATE STATIC METHOD RangeOf(span AS IdeSpan) AS TextRange
            IF span == NULL
                RETURN TextRange.Empty
            ENDIF
            RETURN TextRange{span:StartLine, span:StartColumn, span:EndLine, span:EndColumn}

        PRIVATE STATIC METHOD IntervalOf(span AS IdeSpan) AS TextInterval
            IF span == NULL
                RETURN TextInterval.Empty
            ENDIF
            RETURN TextInterval{span:Start, span:Stop}

        /// <summary>The offset of the first character of every line (0-based line numbers).</summary>
        PRIVATE STATIC METHOD LineStarts(source AS STRING) AS List<INT>
            VAR result := List<INT>{}
            result:Add(0)
            FOR VAR i := 0 TO source:Length - 1
                IF source[i] == c'\n'
                    result:Add(i + 1)
                ELSEIF source[i] == c'\r' .AND. (i + 1 >= source:Length .OR. source[i + 1] != c'\n')
                    result:Add(i + 1)
                ENDIF
            NEXT
            RETURN result
    END CLASS

END NAMESPACE
