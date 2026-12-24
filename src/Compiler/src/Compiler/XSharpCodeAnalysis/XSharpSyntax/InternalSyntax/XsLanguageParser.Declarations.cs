//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System.Collections.Generic;
using System.Diagnostics.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Syntax.InternalSyntax;

namespace XSharp.Syntax.InternalSyntax
{
    // Entities: XSharp.g4 rules entity (47), funcproc (79), signature (93), vodll (124), dllcallconv (135), parameter (162), parameterDeclMods (166),
    // using_ (177), voglobal (183), method (192), vodefine (207), vostruct (211), vostructmember (217), vounion (222),
    // namespace_ (232), interface_ (239), class_ (252),
    // typeparameters (273), typeparameterconstraintsclause (279), structure_ (290), delegate_ (304), enum_ (315), enummember (321), classvars (366),
    // classvar (374), property (408; its accessors in XsLanguageParser.Accessors.cs), propertyParameterList (418),
    // classmember (481), constructor (498), destructor (518), overloadedOps (540), conversionOps (546), operator_ (549),
    // attributes (566..581), globalAttributes (583) and nameDot (1048); event_ (324) is in XsLanguageParser.Accessors.cs.
    // Core and VO only.
    // Every entity starts at the beginning of a line; its body ends at the next member boundary (IsAtMemberBoundary).
    internal sealed partial class XsLanguageParser
    {
        /// <summary>
        /// Parses the whole token stream: the members (entities) of the file and the end-of-file token. Blank lines
        /// between entities become trivia; lines that are not an entity the parser parses become a SkippedEntity.
        /// </summary>
        public CompilationUnitSyntax ParseCompilationUnit()
        {
            var members = _pool.Allocate<MemberDeclarationSyntax>();
            if (_options.Kind == Microsoft.CodeAnalysis.SourceCodeKind.Script && _options.MacroScript)
            {
                // the full macro compiler: the whole input is one macro (XSharp.g4 macroScript)
                members.Add(ParseMacroScript());
                return XsSyntaxFactory.CompilationUnit(_pool.ToListAndFree(members), EatEndOfFile());
            }
            // FoxPro reads the main program (XSharp.g4 foxsource) at the first member that is no file-wide variable
            bool mainProgram = _options.Dialect == XSharpDialect.FoxPro;
            while (true)
            {
                if (mainProgram)
                {
                    SkipBlankLines();
                    if (!IsAtEnd && !IsAtFileWideVariableLine())
                    {
                        mainProgram = false;
                        if (IsAtFoxMainProgramStart())
                        {
                            members.Add(ParseFoxMainProgram());
                            continue;
                        }
                    }
                }
                var member = ParseMemberDeclaration();
                if (member == null)
                {
                    break;
                }
                members.Add(member);
            }
            return XsSyntaxFactory.CompilationUnit(_pool.ToListAndFree(members), EatEndOfFile());
        }

        /// <summary>
        /// XSharp.g4 macroScript: ( CbExpr=codeblock | Code=codeblockCode ) EOS EOF. The macro is parsed as a codeblock body
        /// (codeblockExprList, <see cref="ParseCodeblockExpressions"/>); when that is one codeblock or lambda and nothing else, it is
        /// the macro's codeblock, as ANTLR takes the codeblock alternative only for a macro that is one codeblock ({|| 1} + 2 is a
        /// body). codeblockCode's 'eos statementBlock' cannot match: a macro never starts with an EOS token (a leading line break or
        /// ';' is trivia), so a statement in a macro is an error, as in ANTLR. An empty macro is an error too (ANTLR misses the EOS
        /// macroScript needs): its body is a missing name. Tokens left in front of the end are skipped.
        /// </summary>
        private MacroScriptSyntax ParseMacroScript()
        {
            var expressions = _pool.AllocateSeparated<ExpressionSyntax>();
            if (IsEndOfStatement)
            {
                expressions.Add(CreateMissingName());
            }
            else
            {
                ParseCodeblockExpressions(expressions);
            }
            var list = _pool.ToListAndFree(expressions);
            ExpressionSyntax? codeblock = null;
            if (list.Count == 1 && list[0] is CodeblockExpressionSyntax or LambdaExpressionSyntax && IsEndOfStatement)
            {
                codeblock = list[0];
                list = default;
            }
            var eos = IsAtEnd ? null : EatEos();
            return XsSyntaxFactory.MacroScript(codeblock, list, eos);
        }

        /// <summary>The line at the cursor is a file-wide variable line (XSharp.g4 filewidevar: MEMVAR, FIELD, PUBLIC; <see cref="IsFileWideVariableAt"/>).</summary>
        private bool IsAtFileWideVariableLine()
        {
            int head = 0;
            while (IsModifierAt(head))
            {
                head++;
            }
            return IsFileWideVariableAt(head);
        }

        /// <summary>
        /// In front of the first entity of a FoxPro file, the line at the cursor starts the main program: it is no line at which a
        /// member of the compilation unit starts (an entity, an attribute line, an END line: <see cref="IsAtMemberBoundary"/> as a body
        /// at file level sees it), so in a body it would be a statement.
        /// </summary>
        private bool IsAtFoxMainProgramStart()
            => _options.Dialect == XSharpDialect.FoxPro && !IsAtEnd && !IsAtMemberBoundary(inBody: true, inTypeMember: false);

        /// <summary>
        /// The FoxPro main program at the cursor (<see cref="IsAtFoxMainProgramStart"/>): a body up to the first member boundary, as
        /// the body of a function at file level (<see cref="ParseEntityBody"/>: the nesting budget, the block terminators, the UDC
        /// statement decision and the skim apply), the nesting levels of the member as <see cref="ParseMember"/> takes it.
        /// </summary>
        private FoxMainProgramSyntax ParseFoxMainProgram()
        {
            EnterLevel(MemberLevels);
            try
            {
                return XsSyntaxFactory.FoxMainProgram(ParseEntityBody());
            }
            finally
            {
                LeaveLevel(MemberLevels);
            }
        }

        /// <summary>
        /// Parses one top-level entity at the cursor (blank lines and attribute lines of their own in front of it are folded
        /// into its first token). Returns null at end of file. Always consumes at least one token when it returns a member.
        /// Incremental parsing can call this on a parser over the tokens of one entity.
        /// </summary>
        internal MemberDeclarationSyntax? ParseMemberDeclaration() => ParseMember(inClass: false);

        /// <summary>
        /// XSharp.g4 47 entity / 481 classmember: one member at the cursor. Attribute lines of their own (without ';') are
        /// skipped tokens on what follows; at file and namespace level (<paramref name="inClass"/> false) a global attribute
        /// line is a member (XSharp.g4 globalAttributes); the attribute groups on the entity line are its AttributeLists.
        /// With <paramref name="xppMember"/> (<see cref="ParseXppMember"/>) the member is an XBase++ method declaration, property
        /// declaration or inline method (<see cref="XppMemberFormAt"/>); with <paramref name="foxForm"/> (<see cref="ParseFoxMember"/>,
        /// which decides the form once) the member is one of a FoxPro class (<see cref="_inFoxClass"/>): the FoxPro member line of that form
        /// (<see cref="FoxMemberFormAt"/>), or for <see cref="FoxMemberForm.None"/> any other type member (constructor, destructor, a
        /// skipped line). Outside a type, in the XPP dialect, every [ACCESS|ASSIGN] [modifiers] METHOD line is a file-level XBase++ method
        /// implementation (<see cref="IsAtXppMethod"/>).
        /// </summary>
        private MemberDeclarationSyntax? ParseMember(bool inClass, bool xppMember = false, FoxMemberForm? foxForm = null)
        {
            EnsureStack();
            SkipBlankLines();
            SkipOwnLineAttributes(stopAtGlobal: !inClass);
            if (IsAtEnd)
            {
                return null;
            }
            // The member takes nesting levels (MaxNestingDepth). A NestingTooDeepException that no body of the member caught
            // (ParseMemberBody: a deep header, a deep field or GLOBAL initializer, nested namespaces or types beyond the budget, also this
            // member itself when no level is left for it) ends here: the member becomes one run of tokens (ParseTooDeepMember)
            int start = _index;
            var state = SaveState();
            try
            {
                MemberDeclarationSyntax member;
                EnterLevel(MemberLevels);
                try
                {
                    member = ParseMemberAt(inClass, xppMember, foxForm);
                }
                finally
                {
                    LeaveLevel(MemberLevels);
                }
                CloseCheckpoint();
                return member;
            }
            catch (NestingTooDeepException limit)
            {
                RestoreState(state);
                _inTypeMember = inClass;            // as ParseMemberAt sets them for a skipped member (IsAtMemberBoundary)
                _inFoxClass = foxForm != null;
                var member = ParseTooDeepMember(start, limit.TokenIndex);
                _inTypeMember = state.InTypeMember;
                _inFoxClass = state.InFoxClass;
                CloseCheckpoint();
                return member;
            }
        }

        /// <summary><see cref="ParseMember"/> behind the blank and attribute lines in front of the member (the cursor is not at the end of the file).</summary>
        private MemberDeclarationSyntax ParseMemberAt(bool inClass, bool xppMember, FoxMemberForm? foxForm)
        {
            if (!inClass && IsGlobalAttributeAt(0))
            {
                return ParseGlobalAttributeDeclaration();
            }
            int start = _index;
            if (IsClaimedAt(start, out bool startsText))
            {
                // A line that a command-type rule claims is the opaque UDC line, read without parsing it as a member
                return XsSyntaxFactory.UdcMemberDeclaration(ParseUdcStatement(known: true, memberLevel: true, text: startsText));
            }
            int log = _udc != null ? OpenCheckpoint() : 0;
            int skippedBodies = SkippedBodies, fullBodies = FullBodies;     // the bodies of a member that is rewound are not bodies of the tree
            bool xppMethod = !inClass && !xppMember && IsAtXppMethod();
            bool foxMember = foxForm is not (null or FoxMemberForm.None);
            var attributeLists = ParseAttributeLists(xppMember || xppMethod ? AttributeOwner.XppMember
                : foxMember ? AttributeOwner.FoxMember
                : AttributeOwner.Member);
            bool outerInTypeMember = _inTypeMember;
            bool outerInFoxClass = _inFoxClass;
            _inTypeMember = inClass;        // the bodies of this member are type member bodies (IsAtMemberBoundary)
            _inFoxClass = foxForm != null;  // ... and those of a FoxPro class member (IsAtFoxMemberBoundary)
            var member = xppMember ? ParseXppMemberCore(attributeLists)
                : foxMember ? ParseFoxMemberCore(attributeLists, foxForm!.Value)
                : xppMethod ? ParseXppMethod(attributeLists)
                : ParseMemberCore(inClass, attributeLists);
            if (_index == start)
            {
                Reset(start);
                member = ParseSkippedEntity();          // safety net: every member consumes at least one token
            }
            if (_udc != null)
            {
                if (IsUdcMemberLine(member, start))
                {
                    // A line on which a rule matches and that does not parse as a member (C431 PROPERTY
                    // testprop2 AS INT GETSET _n2 under its #command PROPERTY: a keyword first, so never claimed) is the opaque UDC line,
                    // without a diagnostic and without an entity (XsParser has none either); a skipped run of lines gives up its first line only
                    Rewind(start, log);
                    SkippedBodies = skippedBodies;      // the one-line member can have had an (empty) body, skimmed or not (the statement
                    FullBodies = fullBodies;            // rewind in ParseStatement cannot: statements never reach ParseEntityBody)
                    member = XsSyntaxFactory.UdcMemberDeclaration(ParseUdcStatement(known: true, memberLevel: true));
                }
                CloseCheckpoint();
            }
            _inTypeMember = outerInTypeMember;      // no try/finally: recovery is by resync; the one exception (NestingTooDeepException)
            _inFoxClass = outerInFoxClass;          // is caught by ParseMember, which restores them
            return member;
        }

        /// <summary>
        /// Ide mode with the UDC oracle: the member just parsed from token <paramref name="start"/> is a skipped entity, or one line with a
        /// reported syntax error, and a rule of the rule set matches on its first statement (<see cref="XsUdcAnswer.AnyMatch"/>, any first
        /// token).
        /// </summary>
        private bool IsUdcMemberLine(MemberDeclarationSyntax member, int start)
        {
            if (_tokens[start].Kind is XsSyntaxKind.END or XsSyntaxKind.ENDCLASS or XsSyntaxKind.ENDFUNC or XsSyntaxKind.ENDPROC or XsSyntaxKind.ENDDEFINE)
            {
                return false;       // a stray END line stays a skipped entity: XsParser ends entities at it (EntityBuilder.IsEndLine)
            }
            if (member is SkippedEntitySyntax)
            {
                return AskUdc(start).AnyMatch;
            }
            return IsOneLineWithError(member, start) && AskUdc(start).AnyMatch;
        }

        /// <summary>
        /// XSharp.g4 583 globalAttributes: '[' ID ':' attribute {',' attribute} ']' eos (the caller checked
        /// <see cref="IsGlobalAttributeAt"/>). At the end of the file the Eos has zero width (EatEos).
        /// </summary>
        private MemberDeclarationSyntax ParseGlobalAttributeDeclaration()
        {
            int start = _index;
            var list = ParseAttributeList(_index + BracketGroupEnd(0) - 1);
            if (list == null)
            {
                Reset(start);
                return ParseSkippedEntity();
            }
            return XsSyntaxFactory.GlobalAttributeDeclaration(list, EatEos());
        }

        /// <summary>What follows the attribute lists of <see cref="ParseAttributeLists"/>.</summary>
        private enum AttributeOwner
        {
            /// <summary>An entity or class member: a modifier or an entity keyword (IsEntityKeywordAt).</summary>
            Member,
            /// <summary>A parameter: SELF or its name.</summary>
            Parameter,
            /// <summary>A type parameter: IN, OUT or its name.</summary>
            TypeParameter,
            /// <summary>An enum member: MEMBER or its name (any keyword).</summary>
            EnumMember,
            /// <summary>A property or event accessor: an accessor modifier or GET, SET, INIT, ADD, REMOVE or '=&gt;'.</summary>
            Accessor,
            /// <summary>An XBase++ method declaration, property declaration or inline method (<see cref="XppMemberFormAt"/>).</summary>
            XppMember,
            /// <summary>A FoxPro class variable, field or DIMENSION line (<see cref="FoxMemberFormAt"/>).</summary>
            FoxMember,
        }

        /// <summary>
        /// XSharp.g4 566 attributes: the bracket groups at the cursor as attribute lists, when the same logical line goes on
        /// behind them with what <paramref name="owner"/> starts with (a ';' continuation is trivia, so [A];⏎METHOD M() is one
        /// line); otherwise an empty list and nothing is consumed. Each list ends at its matching ']' (nested brackets
        /// counted, string tokens opaque); tokens of a group that do not parse are skipped tokens on its ']'.
        /// </summary>
        private SyntaxList<AttributeListSyntax> ParseAttributeLists(AttributeOwner owner)
        {
            int end = BracketGroupsEnd(0);
            if (end <= 0 || !IsAttributeOwnerAt(owner, end))
            {
                return default;
            }
            int last = _index + end;
            var lists = _pool.Allocate<AttributeListSyntax>();
            while (_index < last)
            {
                if (CurrentKind == XsSyntaxKind.BRACKETED_STRING_CONST)
                {
                    // XSharp.g4 attributeBlock: String=BRACKETED_STRING_CONST (VO [ParamArray] behind '(', C677): one token, no attributes
                    lists.Add(XsSyntaxFactory.AttributeList(EatToken(), null, default, null));
                    continue;
                }
                int groupStart = _index;
                var list = ParseAttributeList(_index + BracketGroupEnd(0) - 1);
                if (list == null)
                {
                    // the group did not end at its ']' (defensive: a balanced group always does): the rest are skipped tokens
                    Reset(groupStart);
                    SkipAsSkippedTokens(last - groupStart);
                    break;
                }
                lists.Add(list);
            }
            return _pool.ToListAndFree(lists);
        }

        /// <summary>The token at <paramref name="offset"/> starts what <paramref name="owner"/> starts with (<see cref="ParseAttributeLists"/>).</summary>
        private bool IsAttributeOwnerAt(AttributeOwner owner, int offset)
        {
            var kind = PeekKind(offset);
            switch (owner)
            {
                case AttributeOwner.Member:
                    return IsModifierAt(offset) || IsEntityKeywordAt(offset);
                case AttributeOwner.XppMember:
                    return XppMemberFormAt(offset) is XppMemberForm.Method or XppMemberForm.Property or XppMemberForm.Inline;
                case AttributeOwner.FoxMember:
                    return FoxMemberFormAt(offset) != FoxMemberForm.None;
                case AttributeOwner.EnumMember:
                    return IsNameLike(kind);
                case AttributeOwner.Parameter:
                    return IsIdentifier(kind) || kind == XsSyntaxKind.SELF;     // [attributes] SELF name (extension method)
                case AttributeOwner.Accessor:
                    return IsAccessorModifier(kind) || kind is XsSyntaxKind.GET or XsSyntaxKind.SET or XsSyntaxKind.INIT or XsSyntaxKind.ADD
                        or XsSyntaxKind.REMOVE or XsSyntaxKind.UDCSEP;
                default:
                    return IsIdentifier(kind);       // IN and OUT are soft keywords
            }
        }

        /// <summary>
        /// XSharp.g4 569 attributeBlock: '[' [attributeTarget] attribute {',' attribute} ']' for the group whose ']' is token
        /// <paramref name="close"/> (absolute index). Tokens in front of that ']' that the list does not use are skipped tokens on
        /// it. Returns null (nothing folded, the caller resets) when the parse ran past <paramref name="close"/>.
        /// </summary>
        private AttributeListSyntax? ParseAttributeList(int close)
        {
            var open = EatToken();
            AttributeTargetSpecifierSyntax? target = null;
            if (IsAttributeTarget(CurrentKind) && PeekKind(1) == XsSyntaxKind.COLON && _index + 1 < close)
            {
                var identifier = EatToken();
                target = XsSyntaxFactory.AttributeTargetSpecifier(identifier, EatToken());
            }
            var attributes = _pool.AllocateSeparated<AttributeSyntax>();
            while (true)
            {
                attributes.Add(ParseAttribute(close));
                if (CurrentKind != XsSyntaxKind.COMMA || _index >= close)
                {
                    break;
                }
                attributes.AddSeparator(EatToken());
            }
            var attributeList = _pool.ToListAndFree(attributes);
            if (_index > close)
            {
                return null;
            }
            if (_index < close)
            {
                var skipped = new List<XsGreenToken>(close - _index);
                while (_index < close)
                {
                    skipped.Add(EatToken());
                }
                FoldIntoCurrentToken(skipped, asSkipped: true);
            }
            return XsSyntaxFactory.AttributeList(open, target, attributeList, EatToken());
        }

        /// <summary>XSharp.g4 573 attributeTarget: ID | CLASS | CONSTRUCTOR | DELEGATE | ENUM | EVENT | FIELD | INTERFACE | METHOD | PROPERTY | RETURN | STRUCTURE.</summary>
        private static bool IsAttributeTarget(XsSyntaxKind kind)
            => kind is XsSyntaxKind.ID or XsSyntaxKind.CLASS or XsSyntaxKind.CONSTRUCTOR or XsSyntaxKind.DELEGATE or XsSyntaxKind.ENUM
                or XsSyntaxKind.EVENT or XsSyntaxKind.FIELD or XsSyntaxKind.INTERFACE or XsSyntaxKind.METHOD or XsSyntaxKind.PROPERTY
                or XsSyntaxKind.RETURN or XsSyntaxKind.STRUCTURE;

        /// <summary>XSharp.g4 576 attribute: name ['(' [attributeParam {',' attributeParam}] ')'], inside a group that closes at token <paramref name="close"/>.</summary>
        private AttributeSyntax ParseAttribute(int close)
        {
            var name = ParseNameOrMissing();
            AttributeArgumentListSyntax? argumentList = null;
            if (CurrentKind == XsSyntaxKind.LPAREN && _index < close)
            {
                var open = EatToken();
                var arguments = _pool.AllocateSeparated<AttributeArgumentSyntax>();
                if (CurrentKind != XsSyntaxKind.RPAREN && _index < close)
                {
                    while (true)
                    {
                        arguments.Add(ParseAttributeArgument(close));
                        if (CurrentKind != XsSyntaxKind.COMMA || _index >= close)
                        {
                            break;
                        }
                        arguments.AddSeparator(EatToken());
                    }
                }
                var closeParen = _index < close ? EatToken(XsSyntaxKind.RPAREN) : XsGreenToken.Missing(XsSyntaxKind.RPAREN);
                argumentList = XsSyntaxFactory.AttributeArgumentList(open, _pool.ToListAndFree(arguments), closeParen);
            }
            return XsSyntaxFactory.Attribute(name, argumentList);
        }

        /// <summary>
        /// XSharp.g4 579 attributeParam: identifierName (:= | =) expression (#propertyAttributeParam) | expression
        /// (#exprAttributeParam), inside a group that closes at token <paramref name="close"/>.
        /// </summary>
        private AttributeArgumentSyntax ParseAttributeArgument(int close)
        {
            IdentifierNameSyntax? name = null;
            XsGreenToken? assign = null;
            if (IsIdentifierAt(0) && PeekKind(1) is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ && _index + 1 < close)
            {
                name = XsSyntaxFactory.IdentifierName(EatToken());
                assign = EatToken();
            }
            var expression = _index < close && CurrentKind is not (XsSyntaxKind.COMMA or XsSyntaxKind.RPAREN) && !IsEndOfStatement
                ? ParseExpression()
                : CreateMissingName();
            return XsSyntaxFactory.AttributeArgument(name, assign, expression);
        }

        private MemberDeclarationSyntax ParseMemberCore(bool inClass, SyntaxList<AttributeListSyntax> attributeLists)
        {
            int head = 0;
            while (IsModifierAt(head))
            {
                head++;
            }
            if (IsEntityKeywordAt(head))
            {
                switch (PeekKind(head))
                {
                    case XsSyntaxKind.FUNCTION:
                    case XsSyntaxKind.PROCEDURE:
                    case XsSyntaxKind.INIT:
                    case XsSyntaxKind.EXIT:
                        // INIT and EXIT are entity keywords only in front of FUNCTION or PROCEDURE (IsEntityKeywordAt)
                        return ParseFunction(attributeLists);
                    case XsSyntaxKind.CLASS when IsXppClassAt(head):
                        // XPP dialect: a class whose forward scan meets ENDCLASS, INLINE or a visibility section (XSharp.g4 xppclass)
                        return ParseXppClass(attributeLists);
                    case XsSyntaxKind.CLASS:
                    case XsSyntaxKind.RECORD:
                    case XsSyntaxKind.STRUCTURE:
                    case XsSyntaxKind.INTERFACE:
                        // inside a type: a nested type (XSharp.g4 classmember #nestedClass ...), see ParseTypeMemberInLoop
                        return ParseTypeDeclaration(attributeLists);
                    case XsSyntaxKind.ENUM:
                        return ParseEnum(attributeLists);
                    case XsSyntaxKind.DELEGATE:
                        return ParseDelegate(attributeLists);
                    case XsSyntaxKind.METHOD:
                    case XsSyntaxKind.ACCESS:
                    case XsSyntaxKind.ASSIGN:
                        return ParseMethod(attributeLists);
                    case XsSyntaxKind.CONSTRUCTOR:
                        return ParseConstructor(attributeLists);
                    case XsSyntaxKind.PROPERTY:
                        return ParseProperty(attributeLists);
                    case XsSyntaxKind.EVENT:
                        return ParseEvent(attributeLists);
                    case XsSyntaxKind.OPERATOR:
                        return ParseOperator(attributeLists);
                    case XsSyntaxKind.DESTRUCTOR:
                        return ParseDestructor(attributeLists);
                    case XsSyntaxKind.BEGIN when head == 0:
                    case XsSyntaxKind.NAMESPACE:
                        // XSharp.g4 namespace_ and using_ take no attributes: lists in front of BEGIN NAMESPACE or GLOBAL USING
                        // (IsEntityKeywordAt accepts both behind them) become skipped-tokens trivia on the keyword
                        FoldAttributeListsAsSkipped(attributeLists);
                        return ParseNamespace();
                    case XsSyntaxKind.USING:
                        FoldAttributeListsAsSkipped(attributeLists);
                        return ParseUsingDirective();
                    case XsSyntaxKind.GLOBAL when head == 0 && PeekKind(1) == XsSyntaxKind.USING:
                        FoldAttributeListsAsSkipped(attributeLists);
                        return ParseUsingDirective();
                    case XsSyntaxKind.GLOBAL when PeekKind(head + 1) == XsSyntaxKind.USING:
                        // modifiers in front of GLOBAL USING (head > 0): XSharp.g4 using_ takes none and voglobal has no variable named
                        // USING; the line is a skipped entity with one diagnostic (not a GLOBAL with a variable USING)
                        return ParseSkippedEntity(attributeLists);
                    case XsSyntaxKind.GLOBAL:
                        return ParseGlobal(attributeLists, fileWideStatic: false);
                    case XsSyntaxKind.DEFINE when head == 0 && IsFoxClassAt(0):
                        // FoxPro dialect: DEFINE [modifiers] CLASS (XSharp.g4 foxclass; modifiers in front of DEFINE are no foxclass)
                        return ParseFoxClass(attributeLists);
                    case XsSyntaxKind.DEFINE when !IsDefineClassAt(head):
                        // XSharp.g4 vodefine takes no attributes: lists in front of DEFINE become skipped-tokens trivia
                        FoldAttributeListsAsSkipped(attributeLists);
                        return ParseDefine();
                    case XsSyntaxKind.DECLARE when IsFoxDllAt(head):
                        // FoxPro dialect: DECLARE [type] name IN dll (XSharp.g4 entity {IsFox}? foxdll), also behind modifiers
                        return ParseFoxDll(attributeLists);
                    case XsSyntaxKind.DECLARE when inClass && head == 0:
                        // XSharp.g4 vodeclare takes no attributes: lists in front of DECLARE become skipped-tokens trivia; outside a
                        // type (classmember #clsdeclare only) and behind modifiers it stays a skipped entity, as ANTLR rejects it
                        FoldAttributeListsAsSkipped(attributeLists);
                        return ParseVoDeclare();
                    case XsSyntaxKind.DLL when PeekKind(head + 1) is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE:
                        // _DLL METHOD, ACCESS and ASSIGN match no grammar rule (IsEntityKeywordAt accepts them): skipped entities
                        return ParseDll(attributeLists);
                    case XsSyntaxKind.VOSTRUCT:
                    case XsSyntaxKind.UNION:
                        // XSharp.g4 vostruct and vounion take no attributes: lists in front become skipped-tokens trivia
                        FoldAttributeListsAsSkipped(attributeLists);
                        return ParseVoStruct();
                }
            }
            else if (inClass && head > 0 && IsNameLike(PeekKind(head)))
            {
                return ParseField(attributeLists);
            }
            else if (!inClass && IsFileWideStaticAt(head))
            {
                return ParseGlobal(attributeLists, fileWideStatic: true);
            }
            else if ((!inClass || head == 0) && IsFileWideVariableAt(head))
            {
                // XSharp.g4 filewidevar takes no attributes: lists in front of PUBLIC become skipped-tokens trivia on the keyword.
                // Inside a type only MEMVAR and FIELD get here (PUBLIC name is a field, above):
                // the line is a member of the type that ends nothing (XsParser has no entity for it), no skipped member
                FoldAttributeListsAsSkipped(attributeLists);
                // Compiler mode: ANTLR's classmember has no filewidevar, so inside a type with its END line the line is
                // an error (probes b01, b02); behind an END-less VO class it ends the class for ANTLR, whose missing END CLASS is
                // reported already, so the line itself is accepted there (b03, b04)
                bool reported = inClass && _mode == XsParseMode.Compiler && OuterTypeHasEnd();
                if (_options.Dialect == XSharpDialect.FoxPro && PeekKind(0) == XsSyntaxKind.PUBLIC)
                {
                    // XSharp.g4 filewidevar {IsFox}? PUBLIC foxmemvar {, foxmemvar} eos, with or without memvars
                    var publicKeyword = EatToken();
                    return XsSyntaxFactory.FoxFileWideVariableDeclaration(publicKeyword, ParseFoxMemvars(parameter: false), EatEos());
                }
                return ParseFileWideVariables(reported);
            }
            return ParseSkippedEntity(attributeLists);
        }

        /// <summary>
        /// XSharp.g4 589 filewidevar: the line at the cursor starts MEMVAR or FIELD (<paramref name="head"/> 0) or PUBLIC (the only
        /// modifier) followed by a variable name; for PUBLIC also by '&amp;'. In FoxPro PUBLIC is the foxmemvar form ({IsFox}?,
        /// <see cref="FoxFileWideVariableDeclarationSyntax"/>), not followed by an array with dims (PUBLIC [ARRAY]
        /// name(dims) is the array statement, foxdimvardecl). PUBLIC at file and namespace level only (inside a type PUBLIC name is a
        /// field); MEMVAR and FIELD also among the members of a type. Not an entity keyword
        /// (IsEntityKeywordAt is decided first). It is no top-level-only entity (<see cref="IsAtTopLevelOnlyEntity"/>): behind a VO
        /// class without END CLASS it ends nothing, and inside a function body such lines are statements.
        /// </summary>
        private bool IsFileWideVariableAt(int head)
        {
            var first = PeekKind(0);
            if (first is XsSyntaxKind.MEMVAR or XsSyntaxKind.FIELD)
            {
                return head == 0 && IsVariableNameAt(1);
            }
            if (first != XsSyntaxKind.PUBLIC || head != 1 || !(IsVariableNameAt(1) || PeekKind(1) == XsSyntaxKind.AMP))
            {
                return false;
            }
            // FoxPro: the foxmemvar form; PUBLIC [ARRAY] name(dims) is no filewidevar (foxmemvar takes no dims)
            return _options.Dialect != XSharpDialect.FoxPro || (PeekKind(1) != XsSyntaxKind.ARRAY && !IsFoxDimVarNameAt(1));
        }

        /// <summary>XSharp.g4 identifierName for a memvar: an identifier, a soft keyword or a type keyword.</summary>
        private bool IsVariableNameAt(int offset)
        {
            var kind = PeekKind(offset);
            return IsIdentifierLike(kind) || IsTypeKeyword(kind);
        }

        /// <summary>
        /// XSharp.g4 589 filewidevar: MEMVAR name {, name} eos | FIELD name {, name} [IN alias] eos | PUBLIC memvar {, memvar} eos (the
        /// non-FoxPro form). A missing name (behind a ',' or the alias behind IN) is a missing token with one diagnostic. Tokens of
        /// the line that the declaration does not use are skipped tokens on its Eos. With <paramref name="unexpected"/> (a member of a
        /// type with its END line in Compiler mode) the keyword is marked unexpected: one diagnostic, as ANTLR rejects
        /// the line there.
        /// </summary>
        private FileWideVariableDeclarationSyntax ParseFileWideVariables(bool unexpected = false)
        {
            // XSharp.g4: filewidevar
            var keyword = EatToken();
            if (unexpected)
            {
                keyword = keyword.AsUnexpected();
            }
            bool plainNames = keyword.Kind != XsSyntaxKind.PUBLIC;
            var variables = _pool.AllocateSeparated<MemvarDeclaratorSyntax>();
            while (true)
            {
                variables.Add(ParseMemvarDeclarator(plainNames));
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                variables.AddSeparator(EatToken());
            }
            XsGreenToken? inKeyword = null;
            XsGreenToken? alias = null;
            if (keyword.Kind == XsSyntaxKind.FIELD && CurrentKind == XsSyntaxKind.IN)
            {
                inKeyword = EatToken();
                alias = EatIdentifier();
            }
            return XsSyntaxFactory.FileWideVariableDeclaration(keyword, _pool.ToListAndFree(variables), inKeyword, alias, EatEos());
        }

        /// <summary>
        /// XSharp.g4 793 memvar: ['&amp;'] name ['[' arraysub ']'] [(:= | =) expression]. With <paramref name="plainName"/> (MEMVAR and
        /// FIELD, XSharp.g4 identifierName) only the name is taken. The dimensions are those of 379 arraysub (x,y or x][y,
        /// <see cref="ParseArraySub"/>), as for class variables (<see cref="ParseVariableDeclarator"/>); the memvar
        /// statements as well.
        /// </summary>
        private MemvarDeclaratorSyntax ParseMemvarDeclarator(bool plainName)
        {
            // XSharp.g4: memvar
            var amp = !plainName && CurrentKind == XsSyntaxKind.AMP ? EatToken() : null;
            var identifier = IsTypeKeyword(CurrentKind) ? EatToken() : EatIdentifier();
            XsGreenToken? openBracket = null;
            XsGreenToken? closeBracket = null;
            SeparatedSyntaxList<ArgumentSyntax> dimensions = default;
            XsGreenToken? assign = null;
            ExpressionSyntax? initializer = null;
            if (!plainName)
            {
                if (CurrentKind == XsSyntaxKind.LBRKT)
                {
                    openBracket = EatToken();
                    dimensions = ParseArraySub();
                    closeBracket = EatToken(XsSyntaxKind.RBRKT);
                }
                if (CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ)
                {
                    assign = EatToken();
                    initializer = IsEndOfStatement ? CreateMissingName() : ParseExpression();
                }
            }
            return XsSyntaxFactory.MemvarDeclarator(amp, identifier, openBracket, dimensions, closeBracket, assign, initializer);
        }

        /// <summary>
        /// XSharp.g4 379 arraysub, after the '[': expression {'][' expression} | expression {',' expression} | expression. The x][y
        /// form keeps the dimensions in one separated list whose separator is one RBRKT token with the text of both
        /// brackets and the trivia between them ("][", "] ["). One form per list as in ANTLR: a separator of the other form ends the
        /// list (the caller's ']' is then missing or the rest of the line is skipped). An omitted dimension is an empty argument,
        /// as in <see cref="ParseArguments"/>.
        /// </summary>
        private SeparatedSyntaxList<ArgumentSyntax> ParseArraySub()
        {
            // XSharp.g4: arraysub
            var builder = _pool.AllocateSeparated<ArgumentSyntax>();
            if (CurrentKind != XsSyntaxKind.RBRKT)
            {
                var separatorKind = XsSyntaxKind.None;
                while (true)
                {
                    var expression = CurrentKind is XsSyntaxKind.COMMA or XsSyntaxKind.RBRKT || IsEndOfStatement ? null : ParseExpression();
                    builder.Add(XsSyntaxFactory.Argument(null, null, null, null, null, null, null, expression));
                    if (CurrentKind == XsSyntaxKind.COMMA && separatorKind != XsSyntaxKind.RBRKT)
                    {
                        separatorKind = XsSyntaxKind.COMMA;
                        builder.AddSeparator(EatToken());
                    }
                    else if (CurrentKind == XsSyntaxKind.RBRKT && PeekKind(1) == XsSyntaxKind.LBRKT && separatorKind != XsSyntaxKind.COMMA)
                    {
                        separatorKind = XsSyntaxKind.RBRKT;
                        var close = EatToken();
                        var open = EatToken();
                        var between = (close.TrailingTrivia?.ToFullString() ?? "") + (open.LeadingTrivia?.ToFullString() ?? "");
                        builder.AddSeparator(new XsGreenToken(XsSyntaxKind.RBRKT, close.Text + between + open.Text, close.LeadingTrivia, open.TrailingTrivia));
                    }
                    else
                    {
                        break;
                    }
                }
            }
            return _pool.ToListAndFree(builder);
        }

        /// <summary>
        /// The DEFINE at <paramref name="head"/> starts DEFINE CLASS name (no vodefine): it stays a skipped entity. In FoxPro
        /// <see cref="IsFoxClassAt"/> is decided first (a FoxPro class), so this is the DEFINE CLASS outside FoxPro (or behind
        /// modifiers in front of DEFINE). Outside FoxPro the lexer makes CLASS behind DEFINE an ID, so the text decides; a DEFINE
        /// whose name is Class (followed by its ':=') is a vodefine.
        /// </summary>
        private bool IsDefineClassAt(int head)
            => string.Equals(PeekToken(head + 1).Text, "CLASS", System.StringComparison.OrdinalIgnoreCase)
                && PeekKind(head + 2) is not (XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ);

        /// <summary>
        /// XSharp.g4 183 voglobal, second alternative: the line at the cursor is STATIC [CONST] followed by a variable name
        /// (<paramref name="head"/> is the index behind the modifiers). Only at file and namespace level: inside a type such a
        /// line is a field, inside a body a static local. LOCAL, VAR and IMPLIED behind STATIC declare locals.
        /// </summary>
        private bool IsFileWideStaticAt(int head)
        {
            if (PeekKind(0) != XsSyntaxKind.STATIC || !(head == 1 || (head == 2 && PeekKind(1) == XsSyntaxKind.CONST)))
            {
                return false;
            }
            var name = PeekKind(head);
            return IsNameLike(name) && name is not (XsSyntaxKind.LOCAL or XsSyntaxKind.VAR or XsSyntaxKind.IMPLIED);
        }

        /// <summary>
        /// XSharp.g4 515 vodeclare: DECLARE ACCESS|ASSIGN|METHOD (~EOS)+ eos, a member of a type (classmember #clsdeclare; the caller
        /// and <see cref="IsEntityKeywordAt"/> have checked the keyword pair). ANTLR checks nothing behind the keyword but that a token
        /// follows: the tokens up to the end of the line are kept as they are (the names and their commas); a missing name
        /// when the line ends behind the keyword.
        /// </summary>
        private VoDeclareDeclarationSyntax ParseVoDeclare()
        {
            var declareKeyword = EatToken();
            var keyword = EatToken();
            var tokens = _pool.Allocate<XsGreenToken>();
            while (!IsEndOfStatement)
            {
                tokens.Add(EatToken());
            }
            if (tokens.Count == 0)
            {
                tokens.Add(XsGreenToken.Missing(XsSyntaxKind.ID));
            }
            return XsSyntaxFactory.VoDeclareDeclaration(declareKeyword, keyword, _pool.ToListAndFree(tokens), EatEos());
        }

        /// <summary>
        /// XSharp.g4 207 vodefine: [funcprocModifiers] DEFINE name (:= | =) expression [AS datatype] eos. The name may be any
        /// keyword (as for other entities). A missing ':=' gives a missing token and a missing value; a missing value is a
        /// missing name expression (one diagnostic). Tokens of the line that the DEFINE does not use are skipped tokens on its Eos.
        /// </summary>
        private DefineDeclarationSyntax ParseDefine()
        {
            // XSharp.g4: vodefine
            var modifiers = ParseModifiers();
            var keyword = EatToken();
            var identifier = EatEntityName();
            XsGreenToken assign;
            ExpressionSyntax value;
            if (CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ)
            {
                assign = EatToken();
                value = IsEndOfStatement ? CreateMissingName() : ParseExpression();
            }
            else
            {
                assign = XsGreenToken.Missing(XsSyntaxKind.ASSIGN_OP);
                value = CreateMissingName();
            }
            var asKeyword = TryEatToken(XsSyntaxKind.AS);
            var type = asKeyword != null ? ParseType() : null;
            return XsSyntaxFactory.DefineDeclaration(modifiers, keyword, identifier, assign, value, asKeyword, type, EatEos());
        }

        /// <summary>
        /// XSharp.g4 183 voglobal: [attributes] [funcprocModifiers] GLOBAL [CONST] classvar {, classvar} eos, or (with
        /// <paramref name="fileWideStatic"/>, see <see cref="IsFileWideStaticAt"/>) [attributes] STATIC [CONST] classvar
        /// {, classvar} eos without GLOBAL. The declarators are those of class variables (XSharp.g4 374 classvar, as
        /// <see cref="ParseField"/>: DIM, [dims], any keyword as name). CONST is the declaration's ConstKeyword when a name
        /// follows it.
        /// </summary>
        private GlobalDeclarationSyntax ParseGlobal(SyntaxList<AttributeListSyntax> attributeLists, bool fileWideStatic)
        {
            // XSharp.g4: voglobal
            SyntaxList<XsGreenToken> modifiers;
            XsGreenToken? globalKeyword = null;
            if (fileWideStatic)
            {
                var staticKeyword = _pool.Allocate<XsGreenToken>();
                staticKeyword.Add(EatToken());
                modifiers = _pool.ToListAndFree(staticKeyword);
            }
            else
            {
                modifiers = ParseModifiers();
                globalKeyword = EatToken();
            }
            var constKeyword = CurrentKind == XsSyntaxKind.CONST && IsNameLike(PeekKind(1)) ? EatToken() : null;
            var declarators = _pool.AllocateSeparated<VariableDeclaratorSyntax>();
            while (true)
            {
                declarators.Add(ParseVariableDeclarator(anyKeywordAsName: true));
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                declarators.AddSeparator(EatToken());
            }
            return XsSyntaxFactory.GlobalDeclaration(attributeLists, modifiers, globalKeyword, constKeyword, _pool.ToListAndFree(declarators), EatEos());
        }

        /// <summary>
        /// XSharp.g4 124 vodll: [attributes] [funcprocModifiers] _DLL FUNCTION|PROCEDURE name [(params)] [AS type] [convention] ':'
        /// target eos. Without the ':' the token is missing (one diagnostic) and the target is parsed when a name follows it,
        /// otherwise it is absent. Tokens of the line that the declaration does not use are skipped tokens on its Eos.
        /// </summary>
        private DllDeclarationSyntax ParseDll(SyntaxList<AttributeListSyntax> attributeLists)
        {
            // XSharp.g4: vodll
            var modifiers = ParseModifiers();
            var dllKeyword = EatToken();
            var keyword = EatToken();           // FUNCTION or PROCEDURE: the caller checked
            var identifier = EatEntityName();
            var parameters = CurrentKind == XsSyntaxKind.LPAREN ? ParseParameterList() : null;
            var asKeyword = TryEatToken(XsSyntaxKind.AS);
            var returnType = asKeyword != null ? ParseType() : null;
            var convention = IsCallingConvention(CurrentKind) ? EatToken() : null;
            XsGreenToken colon;
            DllTargetSyntax? target;
            if (CurrentKind == XsSyntaxKind.COLON)
            {
                colon = EatToken();
                target = ParseDllTarget();
            }
            else
            {
                colon = XsGreenToken.Missing(XsSyntaxKind.COLON);
                target = IsDllNameAt(0) ? ParseDllTarget() : null;
            }
            return XsSyntaxFactory.DllDeclaration(attributeLists, modifiers, dllKeyword, keyword, identifier, parameters, asKeyword, returnType, convention,
                colon, target, EatEos());
        }

        /// <summary>
        /// XSharp.g4 vodll, the part behind the ':': Dll=identifierString (DOT Extension=identifierString)? ( Ordinal=REAL_CONST |
        /// DOT Entrypoint=identifierString [ADDROF] [INT_CONST] [NEQ2 INT_CONST] ) [AUTO | ID]. The first DOT starts the extension
        /// only when a second DOT or the ordinal follows the name behind it (KERNEL32.GetTickCount has no extension, my.dll.Entry
        /// has). A missing dll name, a missing '.' (nothing but the dll name) or a missing entry point behind the '.' is one missing
        /// token; a '#' without its number is not part of the target (it is skipped on the Eos of the line).
        /// </summary>
        private DllTargetSyntax ParseDllTarget()
        {
            // XSharp.g4: vodll
            if (!IsDllNameAt(0))
            {
                return XsSyntaxFactory.DllTarget(XsGreenToken.Missing(XsSyntaxKind.ID), null, null, null, null, null, null, null, null, null, null);
            }
            var dllName = EatToken();
            XsGreenToken? extensionDot = null, extension = null, ordinal = null, entryDot = null, entryPoint = null;
            XsGreenToken? address = null, number = null, hintToken = null, hintNumber = null;
            if (CurrentKind == XsSyntaxKind.DOT && IsDllNameAt(1) && PeekKind(2) is XsSyntaxKind.DOT or XsSyntaxKind.REAL_CONST)
            {
                extensionDot = EatToken();
                extension = EatToken();
            }
            if (CurrentKind == XsSyntaxKind.REAL_CONST)
            {
                ordinal = EatToken();
            }
            else if (CurrentKind == XsSyntaxKind.DOT)
            {
                entryDot = EatToken();
                entryPoint = IsDllNameAt(0) ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.ID);
                address = TryEatToken(XsSyntaxKind.ADDROF);
                number = TryEatToken(XsSyntaxKind.INT_CONST);
                if (CurrentKind == XsSyntaxKind.NEQ2 && PeekKind(1) == XsSyntaxKind.INT_CONST)
                {
                    hintToken = EatToken();
                    hintNumber = EatToken();
                }
            }
            else
            {
                entryDot = XsGreenToken.Missing(XsSyntaxKind.DOT);
            }
            var charSet = CurrentKind is XsSyntaxKind.AUTO or XsSyntaxKind.ID ? EatToken() : null;
            return XsSyntaxFactory.DllTarget(dllName, extensionDot, extension, ordinal, entryDot, entryPoint, address, number, hintToken, hintNumber, charSet);
        }

        /// <summary>
        /// XSharp.g4 1221 identifierString: ID, STRING_CONST, a soft keyword or a type keyword. Stricter than XsParser.ParseVODLL
        /// (no corpus effect): XsParser checks no token kind behind the signature, it consumes the next token as
        /// the ':' and the one after as the dll name whatever they are (the SourceCode of <c>_DLL FUNCTION F() AS INT PASCAL
        /// KERNEL32.GetTickCount</c> ends at the dot, Q78, golden <c>vo_dll_nocolon.prg</c>), and for a header without a target it
        /// swallows the first two tokens of the next line, which hides the entity that starts there from XsParser. The new parser takes
        /// only a name as the target and reports the missing ':' or target; the adapter output differs from XsParser's only on invalid code.
        /// </summary>
        private bool IsDllNameAt(int offset)
        {
            var kind = PeekKind(offset);
            return kind == XsSyntaxKind.STRING_CONST || IsIdentifierLike(kind) || IsTypeKeyword(kind);
        }

        /// <summary>
        /// XSharp.g4 211 vostruct: [votypeModifiers] VOSTRUCT [nameDot] name [ALIGN INT_CONST] eos {vostructmember}+ [END VOSTRUCT
        /// eos], and 222 vounion: [votypeModifiers] UNION [nameDot] name eos {vostructmember}+ [END UNION eos]. The members are
        /// the lines that start with MEMBER; the first other line ends them (an entity, a statement, END ..., the end of the
        /// file; a preprocessor line is trivia and ends nothing). Without members (the grammar wants one) the list holds one
        /// placeholder member whose MEMBER keyword is missing: one diagnostic. ALIGN behind a UNION and the tokens of a header
        /// line that the declaration does not use are skipped tokens on its Eos. The END line is taken only with the keyword
        /// of this declaration; END UNION behind a VOSTRUCT stays for the caller (a skipped entity). A header without a name
        /// (<c>VOSTRUCT</c> alone on its line) is no struct for XsParser either (IsStartOfEntity wants a name behind the keyword);
        /// XsParser reads the MEMBER lines behind it as Field entities without a parent, the new parser reports the lines and builds
        /// no entity (golden <c>vo_structs_nameless.prg</c>, pinned in expected-unsupported.json).
        /// </summary>
        private VoStructDeclarationSyntax ParseVoStruct()
        {
            // XSharp.g4: vostruct, vounion
            var modifiers = ParseModifiers();
            var keyword = EatToken();
            bool isUnion = keyword.Kind == XsSyntaxKind.UNION;
            ParseNamePrefix(out var namespacePrefix, out var namespaceDot);
            var identifier = EatEntityName();
            XsGreenToken? alignKeyword = null;
            XsGreenToken? alignment = null;
            if (!isUnion && CurrentKind == XsSyntaxKind.ALIGN)
            {
                alignKeyword = EatToken();
                alignment = EatToken(XsSyntaxKind.INT_CONST);
            }
            var eos = EatEos();
            var members = _pool.Allocate<VoStructMemberDeclarationSyntax>();
            while (true)
            {
                SkipBlankLines();
                if (CurrentKind != XsSyntaxKind.MEMBER)
                {
                    break;
                }
                members.Add(ParseVoStructMember());
            }
            if (members.Count == 0)
            {
                members.Add(XsSyntaxFactory.VoStructMemberDeclaration(XsGreenToken.Missing(XsSyntaxKind.MEMBER), null, null, null, default, null, null, null,
                    XsGreenToken.Missing(XsSyntaxKind.EOS)));
            }
            var endKeyword = isUnion ? XsSyntaxKind.UNION : XsSyntaxKind.VOSTRUCT;
            var end = ParseOptionalEntityEnd(XsSyntaxKind.None, XsSyntaxKind.None, endKeyword);
            var kind = isUnion ? XsSyntaxKind.VoUnionDeclaration : XsSyntaxKind.VoStructDeclaration;
            return XsSyntaxFactory.VoStructDeclaration(kind, modifiers, keyword, namespacePrefix, namespaceDot, identifier, alignKeyword, alignment, eos,
                _pool.ToListAndFree(members), end);
        }

        /// <summary>
        /// XSharp.g4 217 vostructmember: MEMBER DIM name '[' arraysub ']' [(AS | IS) type] eos | MEMBER name [(AS | IS) type] eos.
        /// DIM is the keyword only when a name follows it (a member may be named Dim). The dimensions are those of 379 arraysub (x,y
        /// or x][y, <see cref="ParseArraySub"/>), as for class variables (<see cref="ParseVariableDeclarator"/>); a DIM without '['
        /// has a missing '['.
        /// Brackets without DIM and other tokens the member does not use are skipped tokens on its Eos.
        /// </summary>
        private VoStructMemberDeclarationSyntax ParseVoStructMember()
        {
            // XSharp.g4: vostructmember
            var memberKeyword = EatToken();
            var dimKeyword = CurrentKind == XsSyntaxKind.DIM && IsIdentifierLike(PeekKind(1)) ? EatToken() : null;
            var identifier = EatIdentifier();
            XsGreenToken? openBracket = null;
            XsGreenToken? closeBracket = null;
            SeparatedSyntaxList<ArgumentSyntax> dimensions = default;
            if (dimKeyword != null)
            {
                if (CurrentKind == XsSyntaxKind.LBRKT)
                {
                    openBracket = EatToken();
                    dimensions = ParseArraySub();
                    closeBracket = EatToken(XsSyntaxKind.RBRKT);
                }
                else
                {
                    openBracket = XsGreenToken.Missing(XsSyntaxKind.LBRKT);
                }
            }
            XsGreenToken? asKeyword = null;
            TypeSyntax? type = null;
            if (CurrentKind is XsSyntaxKind.AS or XsSyntaxKind.IS)
            {
                asKeyword = EatToken();
                type = ParseType();
            }
            return XsSyntaxFactory.VoStructMemberDeclaration(memberKeyword, dimKeyword, identifier, openBracket, dimensions, closeBracket, asKeyword, type,
                EatEos());
        }

        private SyntaxList<XsGreenToken> ParseModifiers()
        {
            var modifiers = _pool.Allocate<XsGreenToken>();
            while (IsModifierAt(0))
            {
                modifiers.Add(EatToken());
            }
            return _pool.ToListAndFree(modifiers);
        }

        /// <summary>The name of an entity: an identifier or any keyword (the lexer leaves some names as keywords, VO: EXPORT class).</summary>
        private XsGreenToken EatEntityName()
            => IsNameLike(CurrentKind) ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.ID);

        /// <summary>
        /// Body of a function, method or constructor: statements up to the next member boundary. Whether it is the body of a
        /// type member (class-variable lines end it, <see cref="IsAtMemberBoundary"/>) is taken from <see cref="_inTypeMember"/>
        /// when the body starts. In skim mode (<see cref="_skipBodies"/>, Ide mode only) the body is skimmed when it can be
        /// (<see cref="TrySkimEntityBody"/>). With <paramref name="xppInline"/> (the body of an XBase++ inline method) every XBase++
        /// class member line ends the body as well (<see cref="IsAtXppMemberLine"/>).
        /// </summary>
        private StatementBlockSyntax ParseEntityBody(bool xppInline = false)
        {
            bool inTypeMember = _inTypeMember;
            System.Func<XsSyntaxKind, bool> terminator = xppInline
                ? _ => IsAtXppMemberLine() || IsAtMemberBoundary(inBody: true, inTypeMember)
                : _ => IsAtMemberBoundary(inBody: true, inTypeMember);
            if (_skipBodies && _mode == XsParseMode.Ide && TrySkimEntityBody(terminator, out var block))
            {
                return block;
            }
            return ParseMemberBody(BodyKind.Entity, terminator);
        }

        /// <summary>
        /// <see cref="ParseBodyBlock"/> for the body of a member (an entity body, <see cref="ParseEntityBody"/>, or an accessor body), with the
        /// catch of the nesting budget (<see cref="MaxNestingDepth"/>): when the body nests deeper than the budget, the parse of
        /// the body is undone (<see cref="RestoreState"/>) and the whole body becomes one <see cref="XsSyntaxKind.NestingTooDeepTrivia"/>
        /// (<see cref="ParseTooDeepBody"/>); the member keeps its header and its END line, and the file goes on at the body's end.
        /// </summary>
        private StatementBlockSyntax ParseMemberBody(BodyKind kind, System.Func<XsSyntaxKind, bool> terminator)
        {
            var state = SaveState();
            try
            {
                var block = ParseBodyBlock(kind, terminator);
                CloseCheckpoint();
                return block;
            }
            catch (NestingTooDeepException limit)
            {
                RestoreState(state);
                var block = ParseTooDeepBody(kind, terminator, limit.TokenIndex);
                CloseCheckpoint();
                return block;
            }
        }

        /// <summary>
        /// The body at the cursor whose parse ran out of the nesting budget (<see cref="ParseMemberBody"/>), without parsing it: the scan of
        /// <see cref="TrySkimEntityBody"/> finds its end (a statement start at which <see cref="IsAtBlockTerminator"/> holds with the body's
        /// <paramref name="terminator"/> on the stack). A LOCAL FUNCTION / LOCAL PROCEDURE line opens a local function, whose END FUNCTION /
        /// END PROCEDURE (also ENDFUNC, ENDPROC) the scan passes as the parse does (<see cref="IsInLocalFunctionBody"/>). The tokens become
        /// one <see cref="UnparsedStatementsSyntax"/> with one token that carries them as a <see cref="XsSyntaxKind.NestingTooDeepTrivia"/>
        /// (<see cref="FoldAsTooDeep"/>): one XS9002 at token <paramref name="limitIndex"/>, which is nested too deeply. An empty body (nothing in front of the terminator) stays empty.
        /// </summary>
        private StatementBlockSyntax ParseTooDeepBody(BodyKind kind, System.Func<XsSyntaxKind, bool> terminator, int limitIndex)
        {
            int start = _index;
            int outer = _bodyBlockBase;
            var outerKind = _bodyBlockKind;
            int outerLocalFunctions = _localFunctionDepth;
            _bodyBlockBase = _blockTerminators.Count;
            _bodyBlockKind = kind;
            _blockTerminators.Add(terminator);
            _blockStarts.Add(_index);
            try
            {
                while (!IsAtEnd)
                {
                    if (_localFunctionDepth > outerLocalFunctions && BlockEndKindAtCursor() is XsSyntaxKind.ENDFUNC or XsSyntaxKind.ENDPROC)
                    {
                        _localFunctionDepth--;      // the END line of a local function in the body
                    }
                    else if (WithinBudget(IsAtBlockTerminator))
                    {
                        break;
                    }
                    else if (WithinBudget(() => IsLocalFunctionStartAt(0)))
                    {
                        _localFunctionDepth++;
                    }
                    // to the next statement start: behind the next EOS; the end-of-file token (always the last one) is not passed
                    while (!IsEndOfStatementKind(_tokens[_index].Kind))
                    {
                        _index++;
                    }
                    if (_tokens[_index].Kind == XsSyntaxKind.EOS)
                    {
                        _index++;
                    }
                }
            }
            finally
            {
                _blockTerminators.RemoveAt(_blockTerminators.Count - 1);
                _blockStarts.RemoveAt(_blockStarts.Count - 1);
                _bodyBlockBase = outer;
                _bodyBlockKind = outerKind;
                _localFunctionDepth = outerLocalFunctions;
            }
            SyntaxList<StatementSyntax> statements = default;
            if (FoldAsTooDeep(start, limitIndex) is { } carrier)
            {
                var tokens = _pool.Allocate<XsGreenToken>();
                tokens.Add(carrier);
                var list = _pool.Allocate<StatementSyntax>();
                list.Add(XsSyntaxFactory.UnparsedStatements(_pool.ToListAndFree(tokens)));
                statements = _pool.ToListAndFree(list);
            }
            return XsSyntaxFactory.StatementBlock(statements);
        }

        /// <summary>
        /// Skim mode (walker parse without member bodies): the body that <see cref="ParseEntityBody"/> parses, found without
        /// parsing it. Every nested block of the full parse stops at a line on which any terminator on <see cref="_blockTerminators"/>
        /// holds, the body's own included, so the body ends at the first statement start (its first token, every token behind an EOS)
        /// at which <see cref="IsAtBlockTerminator"/> holds with the body's terminator on the stack: the predicate of
        /// <see cref="ParseEntityBody"/>, <paramref name="terminator"/> (<see cref="IsAtMemberBoundary"/>). The scan checks it there
        /// with the state <see cref="ParseBodyBlock"/> and <see cref="ParseStatementBlock"/> set up for the body (its terminator and start
        /// on <see cref="_blockTerminators"/> and <see cref="_blockStarts"/>, <see cref="_bodyBlockBase"/>, <see cref="_bodyBlockKind"/>)
        /// and restores that state. The tokens are taken from <see cref="_tokens"/> as they are, without <see cref="EatToken()"/>: no
        /// contextual kind changes, no diagnostics. The block is empty for a body without tokens, else one
        /// <see cref="UnparsedStatementsSyntax"/> with all of them; it counts in <see cref="SkippedBodies"/>.
        /// A line that starts a local function (<see cref="IsLocalFunctionStartAt"/>) stops the scan: inside the local function END
        /// FUNCTION and ENDFUNC are no member boundary (<see cref="IsInLocalFunctionBody"/>), which the scan does not model. The cursor
        /// then goes back to the body's start, the body counts in <see cref="FullBodies"/> and the caller parses it in full. So does a
        /// body that starts while a block lambda is unclosed (<see cref="_unclosedBlockStop"/>; the header's EOS consumes that stop, so it
        /// does not happen): the scan reads <see cref="_tokens"/>, which the stop makes differ from <see cref="CurrentKind"/>.
        /// </summary>
        /// <returns>True when the body was skimmed (<paramref name="block"/>); false when it has to be parsed in full.</returns>
        private bool TrySkimEntityBody(System.Func<XsSyntaxKind, bool> terminator, [NotNullWhen(true)] out StatementBlockSyntax? block)
        {
            if (_unclosedBlockStop >= 0)
            {
                // not reached: the header's EOS consumes the stop of an unclosed block lambda; a guard, not an assert, so Debug and Release agree
                FullBodies++;
                block = null;
                return false;
            }
            int start = _index;
            int outer = _bodyBlockBase;
            var outerKind = _bodyBlockKind;
            _bodyBlockBase = _blockTerminators.Count;
            _bodyBlockKind = BodyKind.Entity;
            _blockTerminators.Add(terminator);
            _blockStarts.Add(_index);
            try
            {
                while (!IsAtEnd && !IsAtBlockTerminator())
                {
                    if (IsLocalFunctionStartAt(0))
                    {
                        _index = start;
                        FullBodies++;
                        block = null;
                        return false;
                    }
                    // to the next statement start: behind the next EOS; the end-of-file token (always the last one) is not passed
                    while (!IsEndOfStatementKind(_tokens[_index].Kind))
                    {
                        _index++;
                    }
                    if (_tokens[_index].Kind == XsSyntaxKind.EOS)
                    {
                        _index++;
                    }
                }
                SyntaxList<StatementSyntax> statements = default;
                if (_index > start)
                {
                    var tokens = _pool.Allocate<XsGreenToken>();
                    for (int i = start; i < _index; i++)
                    {
                        tokens.Add(_tokens[i]);
                    }
                    var list = _pool.Allocate<StatementSyntax>();
                    list.Add(XsSyntaxFactory.UnparsedStatements(_pool.ToListAndFree(tokens)));
                    statements = _pool.ToListAndFree(list);
                }
                block = XsSyntaxFactory.StatementBlock(statements);
                SkippedBodies++;
                return true;
            }
            finally
            {
                _blockTerminators.RemoveAt(_blockTerminators.Count - 1);
                _blockStarts.RemoveAt(_blockStarts.Count - 1);
                _bodyBlockBase = outer;
                _bodyBlockKind = outerKind;
            }
        }

        /// <summary>
        /// The optional end line of an entity: END followed by one of <paramref name="secondKeywords"/>, or a one-token
        /// end keyword (ENDFUNC, ENDPROC). Returns null when the entity has no end line (it is optional, except for CLASS).
        /// </summary>
        private EndClauseSyntax? ParseOptionalEntityEnd(XsSyntaxKind oneTokenEnd1, XsSyntaxKind oneTokenEnd2, params XsSyntaxKind[] secondKeywords)
            => TryEatEntityEnd(oneTokenEnd1, oneTokenEnd2, secondKeywords, out var end, out var keyword, out var eos)
                ? XsSyntaxFactory.EndClause(end!, keyword, eos!)
                : null;

        /// <summary>The keywords behind END that end a FUNCTION or PROCEDURE (and a FoxPro method, <see cref="ParseFoxMethod"/>).</summary>
        private static readonly XsSyntaxKind[] s_funcProcEndKeywords = { XsSyntaxKind.FUNCTION, XsSyntaxKind.PROCEDURE };

        /// <summary>
        /// The tokens of <see cref="ParseOptionalEntityEnd"/>: <paramref name="end"/> (END or the one-token end keyword),
        /// <paramref name="keyword"/> (the keyword behind END, else null) and the <paramref name="eos"/> of the end line; all null and false
        /// when the entity has no end line here.
        /// </summary>
        private bool TryEatEntityEnd(XsSyntaxKind oneTokenEnd1, XsSyntaxKind oneTokenEnd2, XsSyntaxKind[] secondKeywords,
            out XsGreenToken? end, out XsGreenToken? keyword, out XsGreenToken? eos)
        {
            end = keyword = eos = null;
            if (CurrentKind == XsSyntaxKind.END && System.Array.IndexOf(secondKeywords, PeekKind(1)) >= 0)
            {
                end = EatToken();
                keyword = EatToken();
            }
            else if (CurrentKind != XsSyntaxKind.None && (CurrentKind == oneTokenEnd1 || CurrentKind == oneTokenEnd2))
            {
                end = EatToken();
            }
            else
            {
                return false;
            }
            eos = EatEndLineEos(end);
            return true;
        }

        /// <summary>
        /// XSharp.g4 79 funcproc / 93 signature: [modifiers] [INIT|EXIT] FUNCTION|PROCEDURE name [typeparameters] [(params)] [AS type]
        /// {typeparameterconstraintsclause} [convention] [=&gt; expression] [INIT1|INIT2|INIT3|EXIT] vodummyclauses eos body [END ...]. INIT and EXIT
        /// in front of the keyword are the XPP style InitExitPrefix, only when FUNCTION or PROCEDURE follows; INIT1, INIT2, INIT3
        /// (also lexed from _INIT1 ...) and EXIT behind the signature are the VO style InitExitClause (EXIT at the start of a line is
        /// the EXIT statement, the clause only ever sits on the header line).
        /// </summary>
        private FunctionDeclarationSyntax ParseFunction(SyntaxList<AttributeListSyntax> attributeLists)
        {
            // XSharp.g4: funcproc
            var modifiers = ParseModifiers();
            bool hasInitExitPrefix = CurrentKind is XsSyntaxKind.INIT or XsSyntaxKind.EXIT
                && PeekKind(1) is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE;
            var initExitPrefix = hasInitExitPrefix ? EatToken() : null;
            var keyword = EatToken();
            var kind = keyword.Kind == XsSyntaxKind.PROCEDURE ? XsSyntaxKind.ProcedureDeclaration : XsSyntaxKind.FunctionDeclaration;
            var s = ParseSignature(EatEntityName());
            var initExitClause = CurrentKind is XsSyntaxKind.INIT1 or XsSyntaxKind.INIT2 or XsSyntaxKind.INIT3 or XsSyntaxKind.EXIT ? EatToken() : null;
            var dummy = ParseVoDummyClauses();
            var eos = EatEos();
            var body = ParseEntityBody();
            var end = ParseOptionalEntityEnd(XsSyntaxKind.ENDFUNC, XsSyntaxKind.ENDPROC, s_funcProcEndKeywords);
            return XsSyntaxFactory.FunctionDeclaration(kind, attributeLists, modifiers, initExitPrefix, keyword, s.Identifier, s.TypeParameters, s.Parameters, s.AsKeyword,
                s.ReturnType, s.Constraints, s.Convention, s.ExpressionBody, initExitClause, dummy.Export, dummy.Local, dummy.DllExport, dummy.DllExportName, eos, body, end);
        }

        /// <summary>The tokens of XSharp.g4 103 vodummyclauses (<see cref="ParseVoDummyClauses"/>).</summary>
        private readonly struct VoDummyClauses
        {
            public VoDummyClauses(XsGreenToken? export, XsGreenToken? local, XsGreenToken? dllExport, XsGreenToken? dllExportName)
            {
                Export = export;
                Local = local;
                DllExport = dllExport;
                DllExportName = dllExportName;
            }

            public XsGreenToken? Export { get; }
            public XsGreenToken? Local { get; }
            public XsGreenToken? DllExport { get; }
            public XsGreenToken? DllExportName { get; }
        }

        /// <summary>
        /// XSharp.g4 103 vodummyclauses: (EXPORT LOCAL)? (DLLEXPORT STRING_CONST)?, the VO clauses that X# ignores, behind the funcproc
        /// signature (and its INIT/EXIT clause, g4 84) and behind the method's CLASS clause (g4 195); C373
        /// <c>METHOD GoBottom( ) CLASS DbServer EXPORT LOCAL</c>). EXPORT starts the clause only when LOCAL follows; DLLEXPORT takes the
        /// string as its name (a missing string when none follows).
        /// </summary>
        private VoDummyClauses ParseVoDummyClauses()
        {
            // XSharp.g4: vodummyclauses
            XsGreenToken? export = null, local = null, dllExport = null, dllExportName = null;
            if (CurrentKind == XsSyntaxKind.EXPORT && PeekKind(1) == XsSyntaxKind.LOCAL)
            {
                export = EatToken();
                local = EatToken();
            }
            if (CurrentKind == XsSyntaxKind.DLLEXPORT)
            {
                dllExport = EatToken();
                dllExportName = EatToken(XsSyntaxKind.STRING_CONST);
            }
            return new VoDummyClauses(export, local, dllExport, dllExportName);
        }

        /// <summary>The parts of XSharp.g4 93 signature (<see cref="ParseSignature"/>).</summary>
        private readonly struct Signature
        {
            public Signature(XsGreenToken identifier, TypeParameterListSyntax? typeParameters, ParameterListSyntax? parameters, XsGreenToken? asKeyword,
                TypeSyntax? returnType, SyntaxList<TypeParameterConstraintClauseSyntax> constraints, XsGreenToken? convention, ArrowExpressionClauseSyntax? expressionBody)
            {
                Identifier = identifier;
                TypeParameters = typeParameters;
                Parameters = parameters;
                AsKeyword = asKeyword;
                ReturnType = returnType;
                Constraints = constraints;
                Convention = convention;
                ExpressionBody = expressionBody;
            }

            public XsGreenToken Identifier { get; }
            public TypeParameterListSyntax? TypeParameters { get; }
            public ParameterListSyntax? Parameters { get; }
            public XsGreenToken? AsKeyword { get; }
            public TypeSyntax? ReturnType { get; }
            public SyntaxList<TypeParameterConstraintClauseSyntax> Constraints { get; }
            public XsGreenToken? Convention { get; }
            public ArrowExpressionClauseSyntax? ExpressionBody { get; }
        }

        /// <summary>
        /// XSharp.g4 93 signature behind the name (<paramref name="identifier"/>, already read): [typeparameters] [(params)] [AS type]
        /// {typeparameterconstraintsclause} [convention] [=&gt; expression]. Shared by FUNCTION / PROCEDURE, METHOD / ACCESS / ASSIGN
        /// and LOCAL FUNCTION / LOCAL PROCEDURE (XSharp.g4 localfuncproc).
        /// </summary>
        private Signature ParseSignature(XsGreenToken identifier)
        {
            var typeParameters = CurrentKind == XsSyntaxKind.LT ? ParseTypeParameterList() : null;
            var parameters = CurrentKind == XsSyntaxKind.LPAREN ? ParseParameterList() : null;
            var asKeyword = TryEatToken(XsSyntaxKind.AS);
            var returnType = asKeyword != null ? ParseType() : null;
            var constraints = ParseConstraintClauses();
            var convention = IsCallingConvention(CurrentKind) ? EatToken() : null;
            var expressionBody = ParseOptionalExpressionBody();
            return new Signature(identifier, typeParameters, parameters, asKeyword, returnType, constraints, convention, expressionBody);
        }

        /// <summary>
        /// XSharp.g4 192 method / 93 signature: [modifiers] METHOD|ACCESS|ASSIGN [nameDot] name [typeparameters] [(params)]
        /// [AS type] {typeparameterconstraintsclause} [convention] [=&gt; expression] [CLASS name] vodummyclauses eos body
        /// [END METHOD|ACCESS|ASSIGN]. The expression body is part of the signature, so it comes before the VO CLASS clause.
        /// VO ACCESS and ASSIGN of the same name stay two separate declarations.
        /// </summary>
        private MethodDeclarationSyntax ParseMethod(SyntaxList<AttributeListSyntax> attributeLists)
        {
            var modifiers = ParseModifiers();
            var keyword = EatToken();
            var kind = keyword.Kind switch
            {
                XsSyntaxKind.ACCESS => XsSyntaxKind.AccessDeclaration,
                XsSyntaxKind.ASSIGN => XsSyntaxKind.AssignDeclaration,
                _ => XsSyntaxKind.MethodDeclaration,
            };
            var explicitInterface = ParseOptionalExplicitInterface();
            var s = ParseSignature(EatEntityName());
            var classKeyword = TryEatToken(XsSyntaxKind.CLASS);
            var className = classKeyword != null ? EatEntityName() : null;
            var dummy = ParseVoDummyClauses();
            var eos = EatEos();
            var body = ParseEntityBody();
            var end = ParseOptionalEntityEnd(XsSyntaxKind.None, XsSyntaxKind.None, XsSyntaxKind.METHOD, XsSyntaxKind.ACCESS, XsSyntaxKind.ASSIGN);
            return XsSyntaxFactory.MethodDeclaration(kind, attributeLists, modifiers, keyword, explicitInterface, s.Identifier, s.TypeParameters, s.Parameters, s.AsKeyword,
                s.ReturnType, s.Constraints, s.Convention, s.ExpressionBody, classKeyword, className, dummy.Export, dummy.Local, dummy.DllExport, dummy.DllExportName,
                eos, body, end);
        }

        /// <summary>
        /// XSharp.g4 498 constructor: [modifiers] CONSTRUCTOR [(params)] [AS VOID] [convention] [CLASS name] [=&gt; expression]
        /// eos body [END CONSTRUCTOR]. AS followed by anything but VOID gives a missing VOID (the type becomes skipped tokens).
        /// </summary>
        private ConstructorDeclarationSyntax ParseConstructor(SyntaxList<AttributeListSyntax> attributeLists)
        {
            var modifiers = ParseModifiers();
            var keyword = EatToken();
            var parameters = CurrentKind == XsSyntaxKind.LPAREN ? ParseParameterList() : null;
            var asKeyword = TryEatToken(XsSyntaxKind.AS);
            var voidKeyword = asKeyword != null ? EatToken(XsSyntaxKind.VOID) : null;
            var convention = IsCallingConvention(CurrentKind) ? EatToken() : null;
            var classKeyword = TryEatToken(XsSyntaxKind.CLASS);
            var className = classKeyword != null ? EatEntityName() : null;
            var expressionBody = ParseOptionalExpressionBody();
            var eos = EatEos();
            var body = ParseEntityBody();
            var end = ParseOptionalEntityEnd(XsSyntaxKind.None, XsSyntaxKind.None, XsSyntaxKind.CONSTRUCTOR);
            return XsSyntaxFactory.ConstructorDeclaration(attributeLists, modifiers, keyword, parameters, asKeyword, voidKeyword, convention, classKeyword, className,
                expressionBody, eos, body, end);
        }

        /// <summary>
        /// XSharp.g4 518 destructor: [modifiers] DESTRUCTOR ['(' ')'] [CLASS name] [=&gt; expression] eos body [END DESTRUCTOR].
        /// A '(' without its ')' gives a missing ')'.
        /// </summary>
        private DestructorDeclarationSyntax ParseDestructor(SyntaxList<AttributeListSyntax> attributeLists)
        {
            var modifiers = ParseModifiers();
            var keyword = EatToken();
            var openParen = TryEatToken(XsSyntaxKind.LPAREN);
            var closeParen = openParen != null ? EatToken(XsSyntaxKind.RPAREN) : null;
            var classKeyword = TryEatToken(XsSyntaxKind.CLASS);
            var className = classKeyword != null ? EatEntityName() : null;
            var expressionBody = ParseOptionalExpressionBody();
            var eos = EatEos();
            var body = ParseEntityBody();
            var end = ParseOptionalEntityEnd(XsSyntaxKind.None, XsSyntaxKind.None, XsSyntaxKind.DESTRUCTOR);
            return XsSyntaxFactory.DestructorDeclaration(attributeLists, modifiers, keyword, openParen, closeParen, classKeyword, className, expressionBody, eos,
                body, end);
        }

        /// <summary>XSharp.g4 540 overloadedOps: the operator tokens an OPERATOR can overload.</summary>
        private static bool IsOverloadableOperator(XsSyntaxKind kind)
            => kind is XsSyntaxKind.PLUS or XsSyntaxKind.MINUS or XsSyntaxKind.NOT or XsSyntaxKind.TILDE or XsSyntaxKind.INC or XsSyntaxKind.DEC
                or XsSyntaxKind.TRUE_CONST or XsSyntaxKind.FALSE_CONST or XsSyntaxKind.MULT or XsSyntaxKind.DIV or XsSyntaxKind.MOD or XsSyntaxKind.AMP
                or XsSyntaxKind.PIPE or XsSyntaxKind.LSHIFT or XsSyntaxKind.RSHIFT or XsSyntaxKind.EEQ or XsSyntaxKind.NEQ or XsSyntaxKind.NEQ2
                or XsSyntaxKind.GT or XsSyntaxKind.LT or XsSyntaxKind.GTE or XsSyntaxKind.LTE or XsSyntaxKind.AND or XsSyntaxKind.OR;

        /// <summary>
        /// XSharp.g4 549 operator_ (with 540 overloadedOps, 546 conversionOps): [modifiers] OPERATOR (overloadable operator |
        /// IMPLICIT | EXPLICIT) [GT] parameterList [AS type] [=&gt; expression] eos body [END OPERATOR]. The lexer never emits
        /// RSHIFT ('&gt;&gt;' is two GT tokens, a nested type argument list may close with them): a GT behind the GT operator
        /// token is the SecondGreaterThanToken (only for GT GT; the g4 Gt=GT? would also take it behind any other
        /// operator, which has no meaning). An RSHIFT token, should one come, is an operator token of its own. A missing
        /// operator gives a missing token, a missing parameter list a missing '(' and ')'.
        /// </summary>
        private OperatorDeclarationSyntax ParseOperator(SyntaxList<AttributeListSyntax> attributeLists)
        {
            var modifiers = ParseModifiers();
            var keyword = EatToken();
            var kind = XsSyntaxKind.OperatorDeclaration;
            XsGreenToken operatorToken;
            if (CurrentKind is XsSyntaxKind.IMPLICIT or XsSyntaxKind.EXPLICIT)
            {
                kind = XsSyntaxKind.ConversionOperatorDeclaration;
                operatorToken = EatToken();
            }
            else
            {
                operatorToken = IsOverloadableOperator(CurrentKind) ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.PLUS);
            }
            var secondGreaterThan = operatorToken.Kind == XsSyntaxKind.GT ? TryEatToken(XsSyntaxKind.GT) : null;
            var parameters = CurrentKind == XsSyntaxKind.LPAREN
                ? ParseParameterList()
                : XsSyntaxFactory.ParameterList(XsGreenToken.Missing(XsSyntaxKind.LPAREN), default, XsGreenToken.Missing(XsSyntaxKind.RPAREN));
            var asKeyword = TryEatToken(XsSyntaxKind.AS);
            var returnType = asKeyword != null ? ParseType() : null;
            var expressionBody = ParseOptionalExpressionBody();
            var eos = EatEos();
            var body = ParseEntityBody();
            var end = ParseOptionalEntityEnd(XsSyntaxKind.None, XsSyntaxKind.None, XsSyntaxKind.OPERATOR);
            return XsSyntaxFactory.OperatorDeclaration(kind, attributeLists, modifiers, keyword, operatorToken, secondGreaterThan, parameters, asKeyword, returnType,
                expressionBody, eos, body, end);
        }

        /// <summary>XSharp.g4 93 signature (ConstraintsClauses+=typeparameterconstraintsclause)*: the WHERE clauses at the cursor.</summary>
        private SyntaxList<TypeParameterConstraintClauseSyntax> ParseConstraintClauses()
        {
            var constraints = _pool.Allocate<TypeParameterConstraintClauseSyntax>();
            while (CurrentKind == XsSyntaxKind.WHERE)
            {
                constraints.Add(ParseTypeParameterConstraintClause());
            }
            return _pool.ToListAndFree(constraints);
        }

        /// <summary>XSharp.g4 93 signature / 498 constructor (UDCSEP ExpressionBody=expression)?: the '=&gt;' expression body at the cursor, or null.</summary>
        private ArrowExpressionClauseSyntax? ParseOptionalExpressionBody()
        {
            if (CurrentKind != XsSyntaxKind.UDCSEP)
            {
                return null;
            }
            var arrow = EatToken();
            return XsSyntaxFactory.ArrowExpressionClause(arrow, ParseExpression());
        }

        /// <summary>
        /// XSharp.g4 1048 nameDot in 192 method (ExplicitIface=nameDot): the interface name in front of the member name, when
        /// one or more names, each with optional generic arguments, are each followed by '.' and a name (METHOD
        /// IEnumerable&lt;T&gt;.GetEnumerator, ACCESS Ns.IFoo.Bar). The member name and the type parameters after it stay at the
        /// cursor: in METHOD M&lt;T&gt;( no '.' follows the '&gt;', so &lt;T&gt; is a type parameter list. Null when there is none.
        /// </summary>
        private ExplicitInterfaceSpecifierSyntax? ParseOptionalExplicitInterface()
        {
            int length = ExplicitInterfaceLength();
            if (length == 0)
            {
                return null;
            }
            int end = _index + length;      // the index of the last '.'
            NameSyntax? name = null;
            XsGreenToken? dot = null;
            while (_index < end)
            {
                var identifier = EatToken();
                NameSyntax part = CurrentKind == XsSyntaxKind.LT
                    ? XsSyntaxFactory.GenericName(identifier, ParseTypeArgumentList())
                    : XsSyntaxFactory.IdentifierName(identifier);
                name = name == null ? part : XsSyntaxFactory.QualifiedName(name, dot!, part);
                dot = EatToken(XsSyntaxKind.DOT);
            }
            return XsSyntaxFactory.ExplicitInterfaceSpecifier(name!, dot!);
        }

        /// <summary>
        /// The number of tokens of the nameDot at the cursor without its last '.' (see <see cref="ParseOptionalExplicitInterface"/>):
        /// a name, its generic arguments when <see cref="ScanTypeArgumentList"/> reaches their '&gt;', and a '.' followed by a name,
        /// repeated. 0 when there is none.
        /// </summary>
        private int ExplicitInterfaceLength()
        {
            int i = 0;
            int length = 0;
            while (IsNameLike(PeekKind(i)))
            {
                int next = i + 1;
                if (PeekKind(next) == XsSyntaxKind.LT && ScanTypeArgumentList(next, out int end))
                {
                    next = end;
                }
                if (PeekKind(next) != XsSyntaxKind.DOT || !IsNameLike(PeekKind(next + 1)))
                {
                    break;
                }
                length = next;
                i = next + 1;
            }
            return length;
        }

        /// <summary>
        /// XSharp.g4 252 class_, 290 structure_, 239 interface_: [modifiers] (CLASS | RECORD [CLASS] | [RECORD] STRUCTURE |
        /// INTERFACE) [prefix.]name [typeparameters] [parameterList] [INHERIT type | interface: (INHERIT|:) type {, type}]
        /// [IMPLEMENTS type {, type}] {typeparameterconstraintsclause} eos members END CLASS|RECORD|STRUCTURE|INTERFACE.
        /// As in the grammar, a structure has no INHERIT clause, an interface no primary constructor and no IMPLEMENTS
        /// (such tokens are skipped). The members end at the type's END line or at an entity that cannot be a member (a
        /// VO class without END CLASS); the missing END line is reported then. A type keyword in the body starts a nested
        /// type (classmember #nestedClass, #nestedStructure, #nestedInterface) when this type has its END line, otherwise it
        /// ends this type (<see cref="OuterTypeHasEnd"/>). The type's scan start (<see cref="_openTypes"/>) is the token behind
        /// its AttributeLists, the first modifier or keyword, as <see cref="ScanTypeEnds"/> records it.
        /// </summary>
        private TypeDeclarationSyntax ParseTypeDeclaration(SyntaxList<AttributeListSyntax> attributeLists)
        {
            int start = _index;     // behind the attribute lists (ParseMember parsed them)
            var modifiers = ParseModifiers();
            var recordKeyword = TryEatToken(XsSyntaxKind.RECORD);
            XsGreenToken? keyword = null;
            if (CurrentKind is XsSyntaxKind.CLASS or XsSyntaxKind.STRUCTURE || (recordKeyword == null && CurrentKind == XsSyntaxKind.INTERFACE))
            {
                keyword = EatToken();
            }
            var kind = keyword?.Kind switch
            {
                XsSyntaxKind.STRUCTURE => XsSyntaxKind.StructureDeclaration,
                XsSyntaxKind.INTERFACE => XsSyntaxKind.InterfaceDeclaration,
                _ => recordKeyword != null ? XsSyntaxKind.RecordDeclaration : XsSyntaxKind.ClassDeclaration,
            };
            bool isInterface = kind == XsSyntaxKind.InterfaceDeclaration;
            bool isStructure = kind == XsSyntaxKind.StructureDeclaration;
            var identifier = ParseTypeHeaderName(out var namePrefix, out var namePrefixDot, out var typeParameters);
            var parameters = !isInterface && CurrentKind == XsSyntaxKind.LPAREN ? ParseParameterList() : null;
            XsGreenToken? inherit = null;
            var baseTypes = _pool.AllocateSeparated<TypeSyntax>();
            if ((CurrentKind == XsSyntaxKind.INHERIT && !isStructure) || (isInterface && CurrentKind == XsSyntaxKind.COLON))
            {
                inherit = EatToken();
                baseTypes.Add(ParseType());
                while (isInterface && CurrentKind == XsSyntaxKind.COMMA)
                {
                    baseTypes.AddSeparator(EatToken());
                    baseTypes.Add(ParseType());
                }
            }
            XsGreenToken? implements = null;
            var interfaces = _pool.AllocateSeparated<TypeSyntax>();
            if (!isInterface && CurrentKind == XsSyntaxKind.IMPLEMENTS)
            {
                implements = EatToken();
                interfaces.Add(ParseType());
                while (CurrentKind == XsSyntaxKind.COMMA)
                {
                    interfaces.AddSeparator(EatToken());
                    interfaces.Add(ParseType());
                }
            }
            var constraints = ParseConstraintClauses();
            var eos = EatEos();
            var members = _pool.Allocate<MemberDeclarationSyntax>();
            _openTypes.Add((start, kind));      // OuterTypeHasEnd for the type keywords in the body
            while (true)
            {
                var member = ParseTypeMemberInLoop(kind);
                if (member == null)
                {
                    break;
                }
                members.Add(member);
            }
            _openTypes.RemoveAt(_openTypes.Count - 1);
            var end = ParseTypeEnd(kind);
            return XsSyntaxFactory.TypeDeclaration(kind, attributeLists, modifiers, recordKeyword, keyword, namePrefix, namePrefixDot, identifier, typeParameters,
                parameters, inherit, _pool.ToListAndFree(baseTypes), implements, _pool.ToListAndFree(interfaces), constraints,
                eos, _pool.ToListAndFree(members), end);
        }

        // ---------------------------------------------------------------------------------------------------------
        // XBase++ classes (XPP dialect only)
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>
        /// The CLASS at <paramref name="head"/> starts an XBase++ class (XSharp.g4 xppclass): the dialect is XPP and the forward
        /// scan from behind CLASS meets ENDCLASS, INLINE or a visibility word followed by ':' before END CLASS or the end of the
        /// tokens (after XsParser.HasXppEndClass, XsParser.prg:1562-1578). The visibility words are those of XSharp.g4 xppvisibility
        /// (<see cref="IsXppVisibility"/>), narrower than XsParser's any modifier followed by ':' (STATIC:, EXPORT:): a known
        /// divergence without a corpus case. Otherwise (END CLASS first, or no decision
        /// before the end) it is an ordinary class (<see cref="ParseTypeDeclaration"/>). A scan that runs into the end of the
        /// tokens sets <see cref="TypeEndScanReachedEnd"/>: over a truncated slice (incremental reparse) the answer may differ.
        /// </summary>
        private bool IsXppClassAt(int head)
        {
            if (_options.Dialect != XSharpDialect.XPP)
            {
                return false;
            }
            for (int i = head + 1; ; i++)
            {
                var kind = PeekKind(i);
                switch (kind)
                {
                    case XsSyntaxKind.EndOfFileToken:
                        TypeEndScanReachedEnd = true;
                        return false;
                    case XsSyntaxKind.ENDCLASS:
                    case XsSyntaxKind.INLINE:
                        return true;
                    case XsSyntaxKind.END when PeekKind(i + 1) == XsSyntaxKind.CLASS:
                        return false;
                    default:
                        if (IsXppVisibility(kind) && PeekKind(i + 1) == XsSyntaxKind.COLON)
                        {
                            return true;
                        }
                        break;
                }
            }
        }

        /// <summary>XSharp.g4 xppvisibility: HIDDEN | PROTECTED | EXPORTED | INTERNAL | PUBLIC | PRIVATE (the first three XBase++, the others X# synonyms).</summary>
        private static bool IsXppVisibility(XsSyntaxKind kind)
            => kind is XsSyntaxKind.HIDDEN or XsSyntaxKind.PROTECTED or XsSyntaxKind.EXPORTED or XsSyntaxKind.INTERNAL or XsSyntaxKind.PUBLIC
                or XsSyntaxKind.PRIVATE;

        /// <summary>
        /// XSharp.g4 xppmemberModifiers: DEFERRED | FINAL | INTRODUCE | OVERRIDE | CLASS | SYNC | STATIC (XBase++) | ABSTRACT | NEW | ASYNC |
        /// UNSAFE | EXTERN | VIRTUAL (X#).
        /// </summary>
        private static bool IsXppMemberModifier(XsSyntaxKind kind)
            => kind is XsSyntaxKind.DEFERRED or XsSyntaxKind.FINAL or XsSyntaxKind.INTRODUCE or XsSyntaxKind.OVERRIDE or XsSyntaxKind.CLASS
                or XsSyntaxKind.SYNC or XsSyntaxKind.STATIC or XsSyntaxKind.ABSTRACT or XsSyntaxKind.NEW or XsSyntaxKind.ASYNC
                or XsSyntaxKind.UNSAFE or XsSyntaxKind.EXTERN or XsSyntaxKind.VIRTUAL;

        /// <summary>
        /// XSharp.g4 xppclass: [attributes] [xppclassModifiers] CLASS [prefix.]name [typeparameters] [(FROM|SHARING) type {, type}]
        /// [IMPLEMENTS type {, type}] {typeparameterconstraintsclause} eos {xppclassMember} ENDCLASS eos (the caller checked
        /// <see cref="IsXppClassAt"/>). The header is parsed as <see cref="ParseTypeDeclaration"/> parses its header; FINAL and
        /// FREEZE are modifiers (<see cref="IsModifier"/>). The members run up to ENDCLASS or, without one, up to the stop rule of
        /// <see cref="ParseXppMember"/>. A missing ENDCLASS is a missing ENDCLASS token in Compiler mode (reported as a missing
        /// END CLASS, the code of a VO class without END CLASS); in Ide mode EndKeyword and EndEos are absent and nothing is reported.
        /// The class takes part in the nested-type scan as a class (<see cref="_openTypes"/>, <see cref="OuterTypeHasEnd"/>), with
        /// the scan start ParseTypeDeclaration uses: the token behind the AttributeLists.
        /// </summary>
        private XppClassDeclarationSyntax ParseXppClass(SyntaxList<AttributeListSyntax> attributeLists)
        {
            // XSharp.g4: xppclass
            int start = _index;     // behind the attribute lists (ParseMember parsed them)
            var modifiers = ParseModifiers();
            var keyword = EatToken();       // CLASS: the caller checked
            var identifier = ParseTypeHeaderName(out var namePrefix, out var namePrefixDot, out var typeParameters);
            XsGreenToken? fromKeyword = null;
            var baseTypes = _pool.AllocateSeparated<TypeSyntax>();
            if (CurrentKind is XsSyntaxKind.FROM or XsSyntaxKind.SHARING)
            {
                fromKeyword = EatToken();
                baseTypes.Add(ParseType());
                while (CurrentKind == XsSyntaxKind.COMMA)
                {
                    baseTypes.AddSeparator(EatToken());
                    baseTypes.Add(ParseType());
                }
            }
            XsGreenToken? implements = null;
            var interfaces = _pool.AllocateSeparated<TypeSyntax>();
            if (CurrentKind == XsSyntaxKind.IMPLEMENTS)
            {
                implements = EatToken();
                interfaces.Add(ParseType());
                while (CurrentKind == XsSyntaxKind.COMMA)
                {
                    interfaces.AddSeparator(EatToken());
                    interfaces.Add(ParseType());
                }
            }
            var constraints = ParseConstraintClauses();
            var eos = EatEos();
            var members = _pool.Allocate<MemberDeclarationSyntax>();
            _openTypes.Add((start, XsSyntaxKind.ClassDeclaration));     // OuterTypeHasEnd for the stop rule and the members
            while (true)
            {
                var member = ParseXppMember();
                if (member == null)
                {
                    break;
                }
                members.Add(member);
            }
            _openTypes.RemoveAt(_openTypes.Count - 1);
            ParseDialectClassEnd(IsAtXppClassEnd(out int attributes), attributes, XsSyntaxKind.ENDCLASS, out var endKeyword, out _, out var endEos);
            return XsSyntaxFactory.XppClassDeclaration(attributeLists, modifiers, keyword, namePrefix, namePrefixDot, identifier, typeParameters, fromKeyword,
                _pool.ToListAndFree(baseTypes), implements, _pool.ToListAndFree(interfaces), constraints, eos, _pool.ToListAndFree(members), endKeyword, endEos);
        }

        /// <summary>The ENDCLASS line of an XBase++ class starts at the cursor (behind attribute lines or groups, <see cref="EndLineAttributesLength"/>).</summary>
        private bool IsAtXppClassEnd(out int attributes)
        {
            attributes = EndLineAttributesLength();
            return PeekKind(attributes) == XsSyntaxKind.ENDCLASS;
        }

        /// <summary>
        /// XSharp.g4 xppclassMember: one step of the member loop of <see cref="ParseXppClass"/>: the next member, or null when the
        /// class body ends here: its ENDCLASS line, the end of the tokens, or an entity that is no member of any type
        /// (<see cref="IsAtTopLevelOnlyEntity"/>). Stop rule for a class without ENDCLASS (the nested-type scan,
        /// <see cref="OuterTypeHasEnd"/>, finds none): the body also ends in front of a file-level XBase++
        /// method line, one with the ClassName ':' prefix (<see cref="IsAtXppMethodImplementationLine"/>; a class body declares
        /// methods without it, XSharp.g4 xppdeclareMethod), and in front of a type keyword line (<see cref="TypeKeywordAtCursor"/>;
        /// xppclassMember has no nested types), as a VO class without END CLASS ends there. A METHOD line without the prefix stays
        /// a declaration of the class (no look-ahead for a body behind it), as in XsParser, whose open XBase++ class takes it as a
        /// declaration too. With its ENDCLASS the class keeps such lines (a type keyword line is a nested type or, for CLASS, a
        /// skipped entity, as before). Visibility sections
        /// (xppmethodvis) and VAR lines (xppclassvars) are parsed here; method declarations (xppdeclareMethod), property
        /// declarations (xppdeclareproperty) and inline methods (xppinlineMethod), also behind attribute groups
        /// (<see cref="XppMemberFormAt"/>), go through <see cref="ParseMember"/> as XBase++ members (<see cref="ParseXppMemberCore"/>).
        /// So every [modifiers] [CLASS] METHOD line is a method declaration, never a nested class. Any other line that starts with
        /// CLASS is a skipped entity (ParseMember would open a nested class that takes the ENDCLASS); other members go through
        /// <see cref="ParseMember"/>.
        /// </summary>
        internal MemberDeclarationSyntax? ParseXppMember()
        {
            SkipBlankLines();
            if (IsAtEnd || IsAtXppClassEnd(out _) || IsAtTopLevelOnlyEntity())
            {
                return null;
            }
            if ((TypeKeywordAtCursor(out _) != XsSyntaxKind.None || IsAtXppMethodImplementationLine()) && !OuterTypeHasEnd())
            {
                return null;        // a class without ENDCLASS ends at the next type or file-level method
            }
            if (IsXppVisibility(CurrentKind) && PeekKind(1) == XsSyntaxKind.COLON)
            {
                // XSharp.g4: xppmethodvis
                var visibility = EatToken();
                var colon = EatToken();
                return XsSyntaxFactory.XppVisibilitySection(visibility, colon, EatEos());
            }
            if (XppMemberFormAt(0) == XppMemberForm.ClassVars)
            {
                return ParseXppClassVars();
            }
            if (XppMemberFormAt(MemberLineHead()) is XppMemberForm.Method or XppMemberForm.Property or XppMemberForm.Inline)
            {
                return ParseMember(inClass: true, xppMember: true);
            }
            if (CurrentKind == XsSyntaxKind.CLASS)
            {
                return ParseSkippedEntity();
            }
            return ParseMember(inClass: true);
        }

        /// <summary>The XBase++ class member line forms that <see cref="XppMemberFormAt"/> tells apart.</summary>
        private enum XppMemberForm
        {
            /// <summary>No XBase++ member line (a visibility section is checked apart).</summary>
            None,
            /// <summary>XSharp.g4 xppclassvars: [modifiers] VAR.</summary>
            ClassVars,
            /// <summary>XSharp.g4 xppdeclareMethod: [modifiers] METHOD.</summary>
            Method,
            /// <summary>XSharp.g4 xppdeclareproperty: ACCESS|ASSIGN {ACCESS|ASSIGN} [modifiers] METHOD.</summary>
            Property,
            /// <summary>XSharp.g4 xppinlineMethod: INLINE.</summary>
            Inline,
        }

        /// <summary>
        /// The XBase++ class member form that starts at <paramref name="offset"/> (behind its attributes): INLINE an inline method;
        /// ACCESS|ASSIGN tokens, member modifiers (<see cref="IsXppMemberModifier"/>) and METHOD a property declaration; member
        /// modifiers and METHOD a method declaration; member modifiers and VAR a class variable line (CLASS VAR, STATIC VAR).
        /// </summary>
        private XppMemberForm XppMemberFormAt(int offset)
        {
            if (PeekKind(offset) == XsSyntaxKind.INLINE)
            {
                return XppMemberForm.Inline;
            }
            int i = offset;
            while (PeekKind(i) is XsSyntaxKind.ACCESS or XsSyntaxKind.ASSIGN)
            {
                i++;
            }
            bool accessors = i > offset;
            while (IsXppMemberModifier(PeekKind(i)))
            {
                i++;
            }
            return PeekKind(i) switch
            {
                XsSyntaxKind.METHOD => accessors ? XppMemberForm.Property : XppMemberForm.Method,
                XsSyntaxKind.VAR when !accessors => XppMemberForm.ClassVars,
                _ => XppMemberForm.None,
            };
        }

        /// <summary>The offset of the member keywords of the line at the cursor: behind its attribute lines of their own and its attribute groups.</summary>
        private int MemberLineHead()
        {
            int i = OwnLineAttributesLength(0, stopAtGlobal: false);
            int end = BracketGroupsEnd(i);
            return end > i ? end : i;
        }

        /// <summary>
        /// The line at the cursor is an XBase++ class member line (<see cref="XppMemberFormAt"/>, behind attributes) or a visibility
        /// section: it ends the body of an inline method (<see cref="ParseEntityBody"/>), no statement starts so there. A [STATIC] VAR line whose first name is followed by an assignment operator (XSharp.g4 localdecl
        /// #varLocalDecl, impliedvar = [CONST] name (:= | =) expression; also the VAR (a, b) := designation) is a local declaration
        /// statement and does not end the body (<see cref="IsImpliedVarLocalAt"/>). XsParser starts an entity at every VAR in an XPP
        /// class (XsParser.prg:984): a possible quirk, no corpus case.
        /// </summary>
        private bool IsAtXppMemberLine()
        {
            int head = MemberLineHead();
            var form = XppMemberFormAt(head);
            if (form == XppMemberForm.ClassVars && head == 0 && IsImpliedVarLocalAt(0))
            {
                return false;
            }
            return form != XppMemberForm.None || (IsXppVisibility(CurrentKind) && PeekKind(1) == XsSyntaxKind.COLON);
        }

        /// <summary>
        /// XSharp.g4 localdecl #varLocalDecl / #varLocalDesignation at <paramref name="offset"/>: [STATIC] VAR [CONST] name followed by
        /// ':=' or '=' (assignoperator), or [STATIC] VAR '(' (a designation).
        /// </summary>
        private bool IsImpliedVarLocalAt(int offset)
        {
            int i = offset;
            if (PeekKind(i) == XsSyntaxKind.STATIC)
            {
                i++;
            }
            if (PeekKind(i) != XsSyntaxKind.VAR)
            {
                return false;
            }
            i++;
            if (PeekKind(i) == XsSyntaxKind.LPAREN)
            {
                return true;
            }
            if (PeekKind(i) == XsSyntaxKind.CONST)
            {
                i++;
            }
            return IsVariableNameAt(i) && PeekKind(i + 1) is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ;
        }

        /// <summary>
        /// The XBase++ member at the cursor behind its <paramref name="attributeLists"/> (<see cref="ParseMember"/> with xppMember; the
        /// caller checked <see cref="XppMemberFormAt"/>).
        /// </summary>
        private MemberDeclarationSyntax ParseXppMemberCore(SyntaxList<AttributeListSyntax> attributeLists)
        {
            switch (XppMemberFormAt(0))
            {
                case XppMemberForm.Inline:
                    return ParseXppInlineMethod(attributeLists);
                case XppMemberForm.Property:
                    return ParseXppPropertyDeclaration(attributeLists);
                case XppMemberForm.Method:
                    return ParseXppMethodDeclaration(attributeLists);
                default:
                    // not reached: the caller checked the form behind the attributes; a guard, so Debug and Release agree
                    return ParseSkippedEntity();
            }
        }

        /// <summary>The XBase++ member modifiers at the cursor (<see cref="IsXppMemberModifier"/>).</summary>
        private SyntaxList<XsGreenToken> ParseXppMemberModifiers()
        {
            var modifiers = _pool.Allocate<XsGreenToken>();
            while (IsXppMemberModifier(CurrentKind))
            {
                modifiers.Add(EatToken());
            }
            return _pool.ToListAndFree(modifiers);
        }

        /// <summary>The ACCESS and ASSIGN tokens at the cursor (XSharp.g4 xppaccessors).</summary>
        private SyntaxList<XsGreenToken> ParseXppAccessors()
        {
            var accessors = _pool.Allocate<XsGreenToken>();
            while (CurrentKind is XsSyntaxKind.ACCESS or XsSyntaxKind.ASSIGN)
            {
                accessors.Add(EatToken());
            }
            return _pool.ToListAndFree(accessors);
        }

        /// <summary>
        /// XSharp.g4 xppdeclareMethod: [attributes] [xppmemberModifiers] METHOD name [xppdeclmethodparams] (xppisin | {, name
        /// [xppdeclmethodparams]}) eos, with xppisin = [IS name] [IN name]. A missing name is a missing identifier; tokens of the
        /// line that the declaration does not use are skipped tokens on its Eos.
        /// </summary>
        private XppMethodDeclarationSyntax ParseXppMethodDeclaration(SyntaxList<AttributeListSyntax> attributeLists)
        {
            // XSharp.g4: xppdeclareMethod
            var modifiers = ParseXppMemberModifiers();
            var keyword = EatToken();       // METHOD: the caller checked
            var names = _pool.AllocateSeparated<XppDeclaredNameSyntax>();
            names.Add(ParseXppDeclaredName());
            XsGreenToken? isKeyword = null, isName = null, inKeyword = null, inName = null;
            if (CurrentKind is XsSyntaxKind.IS or XsSyntaxKind.IN)
            {
                // XSharp.g4: xppisin
                if (CurrentKind == XsSyntaxKind.IS)
                {
                    isKeyword = EatToken();
                    isName = EatEntityName();
                }
                if (CurrentKind == XsSyntaxKind.IN)
                {
                    inKeyword = EatToken();
                    inName = EatEntityName();
                }
            }
            else
            {
                while (CurrentKind == XsSyntaxKind.COMMA)
                {
                    names.AddSeparator(EatToken());
                    names.Add(ParseXppDeclaredName());
                }
            }
            return XsSyntaxFactory.XppMethodDeclaration(attributeLists, modifiers, keyword, _pool.ToListAndFree(names), isKeyword, isName, inKeyword, inName,
                EatEos());
        }

        /// <summary>
        /// One name of <see cref="ParseXppMethodDeclaration"/>: XSharp.g4 identifier [xppdeclmethodparams], with xppdeclmethodparams =
        /// '(' [name {, name}] ')'. A missing name or ')' is a missing token.
        /// </summary>
        private XppDeclaredNameSyntax ParseXppDeclaredName()
        {
            var identifier = EatEntityName();
            XsGreenToken? openParen = null, closeParen = null;
            var parameters = _pool.AllocateSeparated<IdentifierNameSyntax>();
            if (CurrentKind == XsSyntaxKind.LPAREN)
            {
                // XSharp.g4: xppdeclmethodparams
                openParen = EatToken();
                if (CurrentKind != XsSyntaxKind.RPAREN)
                {
                    parameters.Add(XsSyntaxFactory.IdentifierName(EatVariableName()));
                    while (CurrentKind == XsSyntaxKind.COMMA)
                    {
                        parameters.AddSeparator(EatToken());
                        parameters.Add(XsSyntaxFactory.IdentifierName(EatVariableName()));
                    }
                }
                closeParen = EatToken(XsSyntaxKind.RPAREN);
            }
            return XsSyntaxFactory.XppDeclaredName(identifier, openParen, _pool.ToListAndFree(parameters), closeParen);
        }

        /// <summary>
        /// XSharp.g4 xppdeclareproperty: [attributes] xppaccessors [xppmemberModifiers] METHOD name [VAR name] [AS datatype] eos. A
        /// missing name is a missing identifier; tokens of the line that the declaration does not use are skipped tokens on its Eos.
        /// </summary>
        private XppPropertyDeclarationSyntax ParseXppPropertyDeclaration(SyntaxList<AttributeListSyntax> attributeLists)
        {
            // XSharp.g4: xppdeclareproperty
            var accessors = ParseXppAccessors();
            var modifiers = ParseXppMemberModifiers();
            var keyword = EatToken();       // METHOD: the caller checked
            var identifier = EatEntityName();
            var varKeyword = TryEatToken(XsSyntaxKind.VAR);
            var varName = varKeyword != null ? EatVariableName() : null;
            var asKeyword = TryEatToken(XsSyntaxKind.AS);
            var type = asKeyword != null ? ParseType() : null;
            return XsSyntaxFactory.XppPropertyDeclaration(attributeLists, accessors, modifiers, keyword, identifier, varKeyword, varName, asKeyword, type, EatEos());
        }

        /// <summary>
        /// XSharp.g4 xppinlineMethod: [attributes] INLINE [xppaccessors] [xppmemberModifiers] METHOD name [(parameters)] [AS type] eos
        /// body [END METHOD eos]. The body ends at ENDCLASS, a visibility section line, the next XBase++ member line or any other
        /// member boundary (<see cref="ParseEntityBody"/> with xppInline). The rest of the signature (type parameters, constraints,
        /// calling convention) is not taken: such tokens are skipped tokens on the Eos.
        /// </summary>
        private XppInlineMethodSyntax ParseXppInlineMethod(SyntaxList<AttributeListSyntax> attributeLists)
        {
            // XSharp.g4: xppinlineMethod
            var inlineKeyword = EatToken();     // INLINE: the caller checked
            var accessors = ParseXppAccessors();
            var modifiers = ParseXppMemberModifiers();
            var keyword = EatToken(XsSyntaxKind.METHOD);
            var s = ParseSignature(EatEntityName());    // Sig=signature, as in xppmethod
            var eos = EatEos();
            var body = ParseEntityBody(xppInline: true);
            var end = ParseOptionalEntityEnd(XsSyntaxKind.None, XsSyntaxKind.None, XsSyntaxKind.METHOD);
            return XsSyntaxFactory.XppInlineMethod(attributeLists, inlineKeyword, accessors, modifiers, keyword, s.Identifier, s.TypeParameters, s.Parameters,
                s.AsKeyword, s.ReturnType, s.Constraints, s.Convention, s.ExpressionBody, eos, body, end);
        }

        /// <summary>
        /// XSharp.g4 entity {IsXPP}? xppmethod: in the XPP dialect the line at the cursor (behind its attribute groups) is
        /// [ACCESS|ASSIGN] [xppmemberModifiers] METHOD (<see cref="XppMemberFormAt"/> Method or Property). In the XPP dialect the
        /// VO method (METHOD name CLASS Foo) does not exist ({!IsXPP}? method), so every such line outside a type is one.
        /// </summary>
        private bool IsAtXppMethod()
            => _options.Dialect == XSharpDialect.XPP && XppMemberFormAt(MemberLineHead()) is XppMemberForm.Method or XppMemberForm.Property;

        /// <summary>
        /// The line at the cursor is a file-level XBase++ method implementation that cannot be a class-body declaration: an
        /// <see cref="IsAtXppMethod"/> line whose METHOD is followed by identifier ':' (the ClassName prefix of XSharp.g4 xppmethod,
        /// as <see cref="ParseXppMethod"/> takes it). Stop rule of a class without ENDCLASS (<see cref="ParseXppMember"/>).
        /// </summary>
        private bool IsAtXppMethodImplementationLine()
        {
            if (!IsAtXppMethod())
            {
                return false;
            }
            int i = MemberLineHead();
            while (PeekKind(i) != XsSyntaxKind.METHOD)
            {
                i++;        // ACCESS|ASSIGN and member modifiers (XppMemberFormAt found the METHOD behind them)
            }
            return IsIdentifierLike(PeekKind(i + 1)) && PeekKind(i + 2) == XsSyntaxKind.COLON;
        }

        /// <summary>
        /// XSharp.g4 xppmethod: [attributes] [xppaccessors] [xppmemberModifiers] METHOD [ClassId ':'] signature eos statementBlock
        /// [END METHOD eos] (the caller checked <see cref="IsAtXppMethod"/>). The signature is the full XSharp.g4 signature
        /// (<see cref="ParseSignature"/>: type parameters, constraints, calling convention, '=&gt;' expression). The body ends at the
        /// next member boundary (<see cref="IsAtMemberBoundary"/>, which in XPP includes every XBase++ method line) or END METHOD.
        /// Tokens of the line that the signature does not use (a VO CLASS clause) are skipped tokens on the Eos.
        /// </summary>
        private XppMethodSyntax ParseXppMethod(SyntaxList<AttributeListSyntax> attributeLists)
        {
            // XSharp.g4: xppmethod
            var accessors = ParseXppAccessors();
            var modifiers = ParseXppMemberModifiers();
            var keyword = EatToken(XsSyntaxKind.METHOD);
            XsGreenToken? className = null, classColon = null;
            if (IsIdentifierLike(CurrentKind) && PeekKind(1) == XsSyntaxKind.COLON)
            {
                className = EatToken();
                classColon = EatToken();
            }
            var s = ParseSignature(EatEntityName());
            var eos = EatEos();
            var body = ParseEntityBody();
            var end = ParseOptionalEntityEnd(XsSyntaxKind.None, XsSyntaxKind.None, XsSyntaxKind.METHOD);
            return XsSyntaxFactory.XppMethod(attributeLists, accessors, modifiers, keyword, className, classColon, s.Identifier, s.TypeParameters, s.Parameters,
                s.AsKeyword, s.ReturnType, s.Constraints, s.Convention, s.ExpressionBody, eos, body, end);
        }

        /// <summary>
        /// XSharp.g4 xppclassvars: [xppmemberModifiers] VAR name (xppisin | {, name} [AS datatype]) [SHARED] [READONLY]
        /// [xppvarassignment] [NOSAVE] eos, with xppisin = [IS name] [IN name] and xppvarassignment = ASSIGNMENT xppvisibility. A
        /// missing name (behind VAR, a ',', IS or IN) is a missing identifier, a missing visibility behind ASSIGNMENT a missing
        /// EXPORTED; tokens of the line that the declaration does not use are skipped tokens on its Eos.
        /// </summary>
        private XppClassVarsSyntax ParseXppClassVars()
        {
            // XSharp.g4: xppclassvars
            var modifiers = _pool.Allocate<XsGreenToken>();
            while (IsXppMemberModifier(CurrentKind))
            {
                modifiers.Add(EatToken());
            }
            var varKeyword = EatToken();
            var identifiers = _pool.AllocateSeparated<IdentifierNameSyntax>();
            identifiers.Add(XsSyntaxFactory.IdentifierName(EatVariableName()));
            XsGreenToken? isKeyword = null, isName = null, inKeyword = null, inName = null, asKeyword = null;
            TypeSyntax? type = null;
            if (CurrentKind is XsSyntaxKind.IS or XsSyntaxKind.IN)
            {
                // XSharp.g4: xppisin
                if (CurrentKind == XsSyntaxKind.IS)
                {
                    isKeyword = EatToken();
                    isName = EatVariableName();
                }
                if (CurrentKind == XsSyntaxKind.IN)
                {
                    inKeyword = EatToken();
                    inName = EatVariableName();
                }
            }
            else
            {
                while (CurrentKind == XsSyntaxKind.COMMA)
                {
                    identifiers.AddSeparator(EatToken());
                    identifiers.Add(XsSyntaxFactory.IdentifierName(EatVariableName()));
                }
                asKeyword = TryEatToken(XsSyntaxKind.AS);
                type = asKeyword != null ? ParseType() : null;
            }
            var sharedKeyword = TryEatToken(XsSyntaxKind.SHARED);
            var readOnlyKeyword = TryEatToken(XsSyntaxKind.READONLY);
            XsGreenToken? assignmentKeyword = null, assignmentVisibility = null;
            if (CurrentKind == XsSyntaxKind.ASSIGNMENT)
            {
                // XSharp.g4: xppvarassignment
                assignmentKeyword = EatToken();
                assignmentVisibility = IsXppVisibility(CurrentKind) ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.EXPORTED);
            }
            var noSaveKeyword = TryEatToken(XsSyntaxKind.NOSAVE);
            return XsSyntaxFactory.XppClassVars(_pool.ToListAndFree(modifiers), varKeyword, _pool.ToListAndFree(identifiers), isKeyword, isName, inKeyword, inName,
                asKeyword, type, sharedKeyword, readOnlyKeyword, assignmentKeyword, assignmentVisibility, noSaveKeyword, EatEos());
        }

        /// <summary>
        /// XSharp.g4 identifier for a class variable (XBase++ VAR lines, FoxPro class variables and DIMENSION names): an identifier, a soft
        /// keyword or a type keyword (<see cref="IsVariableNameAt"/>); else a missing identifier.
        /// </summary>
        private XsGreenToken EatVariableName() => IsVariableNameAt(0) ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.ID);

        /// <summary>
        /// The end line of an XBase++ class (ENDCLASS) or of a FoxPro class (ENDDEFINE or END DEFINE), when <paramref name="found"/> (the
        /// caller's <see cref="IsAtXppClassEnd"/> or <see cref="IsAtFoxClassEnd"/>): the <paramref name="attributes"/> tokens of attribute
        /// lines above it and groups in front of it become skipped tokens on its first token, then the end keyword, the DEFINE behind END
        /// (<paramref name="endDefine"/>, FoxPro only) and the Eos. Without the end line the class has a missing
        /// <paramref name="missingKind"/> token and a missing Eos in Compiler mode (reported); in Ide mode all three are absent and nothing
        /// is reported.
        /// </summary>
        private void ParseDialectClassEnd(bool found, int attributes, XsSyntaxKind missingKind,
            out XsGreenToken? endKeyword, out XsGreenToken? endDefine, out XsGreenToken? endEos)
        {
            endKeyword = endDefine = endEos = null;
            if (found)
            {
                SkipAsSkippedTokens(attributes);
                endKeyword = EatToken();
                if (endKeyword.Kind == XsSyntaxKind.END)
                {
                    endDefine = EatToken();
                }
                endEos = EatEndLineEos(endKeyword);
            }
            else if (_mode == XsParseMode.Compiler)
            {
                endKeyword = XsGreenToken.Missing(missingKind);
                endEos = XsGreenToken.Missing(XsSyntaxKind.EOS);
            }
        }

        // ---------------------------------------------------------------------------------------------------------
        // FoxPro classes (FoxPro dialect only)
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>
        /// The DEFINE at <paramref name="head"/> starts a FoxPro class (XSharp.g4 entity {IsFox}? foxclass): the dialect is FoxPro and
        /// DEFINE is followed by class modifiers (<see cref="IsModifierAt"/>, as for the other type declarations) and CLASS, which is not
        /// followed by ':=' or '=' (a DEFINE of a constant named Class, as <see cref="IsDefineClassAt"/>). The lexer gives CLASS its keyword
        /// kind behind DEFINE in FoxPro only; outside FoxPro such a line stays a skipped entity (<see cref="IsDefineClassAt"/>). The lexer
        /// also makes every other word behind DEFINE an ID except STATIC (XSharpLexerCode fixPositionalKeyword), so of the class modifiers
        /// only STATIC gets here: DEFINE PUBLIC CLASS is a DEFINE named PUBLIC with a syntax error, as for ANTLR.
        /// </summary>
        private bool IsFoxClassAt(int head)
        {
            if (_options.Dialect != XSharpDialect.FoxPro || PeekKind(head) != XsSyntaxKind.DEFINE)
            {
                return false;
            }
            int i = head + 1;
            while (IsModifierAt(i))
            {
                i++;
            }
            return PeekKind(i) == XsSyntaxKind.CLASS && PeekKind(i + 1) is not (XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ);
        }

        /// <summary>
        /// XSharp.g4 foxclass: [attributes] DEFINE [classModifiers] CLASS [prefix.]name [typeparameters] [AS datatype] [foxclasslib]
        /// {typeparameterconstraintsclause} [OLEPUBLIC] eos {foxclassmember} (ENDDEFINE | END DEFINE) eos, with foxclasslib = OF
        /// identifierName (the caller checked <see cref="IsFoxClassAt"/>). The name and type parameters are those of the other classes
        /// (<see cref="ParseTypeHeaderName"/>). The members run up to the end line or, without one, up to the stop rule of
        /// <see cref="ParseFoxMember"/>; the end line is parsed by <see cref="ParseDialectClassEnd"/> (a missing ENDDEFINE in Compiler
        /// mode). The class takes part in the nested-type scan (<see cref="_openTypes"/>, <see cref="OuterTypeHasEnd"/>)
        /// as a FoxClassDeclaration, with the scan start ParseTypeDeclaration uses: the token behind the AttributeLists, here DEFINE.
        /// </summary>
        private FoxClassDeclarationSyntax ParseFoxClass(SyntaxList<AttributeListSyntax> attributeLists)
        {
            // XSharp.g4: foxclass
            int start = _index;     // behind the attribute lists (ParseMember parsed them)
            var defineKeyword = EatToken();
            var modifiers = ParseModifiers();
            var classKeyword = EatToken();      // CLASS: the caller checked
            var identifier = ParseTypeHeaderName(out var namePrefix, out var namePrefixDot, out var typeParameters);
            var asKeyword = TryEatToken(XsSyntaxKind.AS);
            var baseType = asKeyword != null ? ParseType() : null;
            // XSharp.g4: foxclasslib
            var ofKeyword = TryEatToken(XsSyntaxKind.OF);
            var classLib = ofKeyword != null ? EatIdentifier() : null;
            var constraints = ParseConstraintClauses();
            var olePublicKeyword = TryEatToken(XsSyntaxKind.OLEPUBLIC);
            var eos = EatEos();
            var members = _pool.Allocate<MemberDeclarationSyntax>();
            _openTypes.Add((start, XsSyntaxKind.FoxClassDeclaration));      // OuterTypeHasEnd for the stop rule and the members
            while (true)
            {
                var member = ParseFoxMember();
                if (member == null)
                {
                    break;
                }
                members.Add(member);
            }
            _openTypes.RemoveAt(_openTypes.Count - 1);
            ParseDialectClassEnd(IsAtFoxClassEnd(out int attributes), attributes, XsSyntaxKind.ENDDEFINE, out var endKeyword, out var endDefineKeyword, out var endEos);
            return XsSyntaxFactory.FoxClassDeclaration(attributeLists, defineKeyword, modifiers, classKeyword, namePrefix, namePrefixDot, identifier, typeParameters,
                asKeyword, baseType, ofKeyword, classLib, constraints, olePublicKeyword, eos, _pool.ToListAndFree(members), endKeyword, endDefineKeyword, endEos);
        }

        /// <summary>
        /// The end line of a FoxPro class, ENDDEFINE or END DEFINE, starts at the cursor (behind attribute lines or groups,
        /// <see cref="EndLineAttributesLength"/>).
        /// </summary>
        private bool IsAtFoxClassEnd(out int attributes)
        {
            attributes = EndLineAttributesLength();
            var kind = PeekKind(attributes);
            return kind == XsSyntaxKind.ENDDEFINE || (kind == XsSyntaxKind.END && PeekKind(attributes + 1) == XsSyntaxKind.DEFINE);
        }

        /// <summary>
        /// XSharp.g4 foxclassmember: one step of the member loop of <see cref="ParseFoxClass"/>: the next member, or null when the class
        /// body ends here. The stop rule: the body ends
        /// <list type="bullet">
        /// <item>at its end line, ENDDEFINE or END DEFINE (<see cref="IsAtFoxClassEnd"/>), or at the end of the tokens;</item>
        /// <item>in front of an entity that is no member of any type (<see cref="IsAtTopLevelOnlyEntity"/>: DEFINE and so the next DEFINE
        /// CLASS, _DLL, GLOBAL, VOSTRUCT, UNION, USING, namespace lines, INIT/EXIT PROCEDURE) other than a FoxPro method line or a method
        /// end line (<see cref="IsAtFoxMethodOrEndLine"/>): FUNCTION and PROCEDURE are methods here, also behind a class without ENDDEFINE,
        /// as XsParser's InFoxClass makes them (XsParser.prg:1505); a stray END FUNCTION / END PROCEDURE is a skipped member, as a stray
        /// ENDFUNC / ENDPROC. That differs from XsParser in invalid code: its entity-stack pop loop (XsParser.prg:334-357) pops
        /// entities up to one of the end line's kind, so a stray END FUNCTION / ENDPROC with no method open pops the FoxPro class and
        /// ends its range there;</item>
        /// <item>in front of a type keyword line (<see cref="TypeKeywordAtCursor"/>) when the class has no end line (the nested-type scan,
        /// <see cref="OuterTypeHasEnd"/>, finds none), as an XBase++ class without ENDCLASS (<see cref="ParseXppMember"/>) and a VO class
        /// without END CLASS end there. With its end line the class keeps such a line as a nested type (foxclassmember has none: ANTLR
        /// reports it).</item>
        /// </list>
        /// Without ENDDEFINE Compiler mode reports the missing end line (<see cref="ParseDialectClassEnd"/>), Ide mode nothing. The member
        /// form is decided here once, behind attribute lines and groups (<see cref="FoxMemberFormAt"/> at <see cref="MemberLineHead"/>), and
        /// passed to <see cref="ParseMember"/>: a FoxPro member line goes to <see cref="ParseFoxMemberCore"/>, any other line (constructor,
        /// destructor, a nested type, a skipped line) to ParseMember as a type member; both with the FoxPro member boundary
        /// (<see cref="_inFoxClass"/>).
        /// </summary>
        internal MemberDeclarationSyntax? ParseFoxMember()
        {
            SkipBlankLines();
            if (IsAtEnd || IsAtFoxClassEnd(out _) || (IsAtTopLevelOnlyEntity() && !IsAtFoxMethodOrEndLine()))
            {
                return null;
            }
            if (TypeKeywordAtCursor(out _) != XsSyntaxKind.None && !OuterTypeHasEnd())
            {
                return null;        // a class without ENDDEFINE ends at the next type
            }
            return ParseMember(inClass: true, foxForm: FoxMemberFormAt(MemberLineHead()));
        }

        /// <summary>
        /// The line at the cursor is a FoxPro method line (<see cref="FoxMemberFormAt"/> Method, behind attributes) or a method end line
        /// END FUNCTION / END PROCEDURE (behind attributes, <see cref="EndLineAttributesLength"/>): the top-level-only entities that do
        /// not end a FoxPro class (<see cref="ParseFoxMember"/>, the nested-type scan from a FoxPro class, <see cref="ScanTypeEnds"/>).
        /// </summary>
        private bool IsAtFoxMethodOrEndLine()
        {
            int end = EndLineAttributesLength();
            if (PeekKind(end) == XsSyntaxKind.END && PeekKind(end + 1) is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE)
            {
                return true;
            }
            return FoxMemberFormAt(MemberLineHead()) == FoxMemberForm.Method;
        }

        /// <summary>
        /// The FoxPro member boundary for the members of a FoxPro class (<see cref="_inFoxClass"/>),
        /// on top of <see cref="IsAtMemberBoundary"/>. The line at the cursor is a boundary when:
        /// <list type="bullet">
        /// <item>it is the end line of the class, ENDDEFINE or END DEFINE (<see cref="IsAtFoxClassEnd"/>, also behind attributes); XsParser
        /// ends every entity there (IsEndOfEntity, XsParser.prg:1244, :1318);</item>
        /// <item>inside a body (<paramref name="inBody"/>): it starts a FoxPro method, ADD OBJECT or IMPLEMENTS (<see cref="FoxMemberFormAt"/>
        /// behind attribute groups). XsParser starts an entity at FUNCTION / PROCEDURE, ADD OBJECT and IMPLEMENTS anywhere in a FoxPro class
        /// (IsStartOfEntity, XsParser.prg:939, :944, :948, :973); none of them can be a statement (XSharp.g4 statement).</item>
        /// <item>inside a body: a class variable or field line without modifiers that cannot be a statement (<see cref="IsFoxMemberOnlyLine"/>:
        /// a type clause, or FIELD with an assignment); ANTLR's statementBlock exits there and reads foxclassvars / foxfield (follows ANTLR).
        /// XsParser keeps such a line in the method (a quirk for the adapter, R10).</item>
        /// <item>outside a body (a skipped member, <see cref="ParseSkippedEntity"/>): it is any FoxPro member line (FoxMemberFormAt), so a line
        /// that is no member ends in front of the next member and of ENDDEFINE.</item>
        /// </list>
        /// The rest of the rule is IsAtMemberBoundary's for type member bodies: the method's end line (ENDFUNC, ENDPROC, END FUNCTION, END
        /// PROCEDURE), CONSTRUCTOR, DESTRUCTOR and other entity keywords, attribute lines, and a line of modifiers and a name (a class
        /// variable or field line led by modifiers; XsParser.prg:1018: modifiers and a name are a Field inside a type) unless it is STATIC
        /// name or, with the memvar option, PRIVATE / PUBLIC name (statements). A line without modifiers stays a statement in
        /// a body: name = expr and name (expression statements), FIELD name (fielddecl), DIMENSION name[n] (foxdimvardecl) and name[i] = x.
        /// XsParser agrees for name = expr, a bare name and FIELD (a Field only while the current entity is the class or a field,
        /// XsParser.prg:968, :1040), but starts a Field at DIMENSION anywhere in the class (XsParser.prg:977): there the grammar is
        /// followed (a quirk candidate for the adapter).
        /// </summary>
        private bool IsAtFoxMemberBoundary(bool inBody)
        {
            if (IsAtFoxClassEnd(out _))
            {
                return true;
            }
            int groups = BracketGroupsEnd(0);
            int head = groups > 0 ? groups : 0;
            var form = FoxMemberFormAt(head);
            if (!inBody)
            {
                return form != FoxMemberForm.None;
            }
            return form is FoxMemberForm.Method or FoxMemberForm.Implements or FoxMemberForm.AddObject || IsFoxMemberOnlyLine(head, form);
        }

        /// <summary>
        /// The class variable or field line of <paramref name="form"/> at <paramref name="head"/> has no modifiers (a modifier-led line is
        /// IsAtMemberBoundary's case) and is no XSharp.g4 statement: it has a type clause (<see cref="HasTypeClauseOnLine"/>: name AS T,
        /// a, b AS T, FIELD x AS T, name = expr AS T; X# has no AS operator and fielddecl takes no AS), or it is FIELD name followed by an
        /// assignment (fielddecl takes none). A plain FIELD a, b [IN alias] stays the fielddecl statement, name = expr and a bare name the
        /// expression statement.
        /// </summary>
        private bool IsFoxMemberOnlyLine(int head, FoxMemberForm form)
        {
            if (form is not (FoxMemberForm.ClassVars or FoxMemberForm.Field) || IsModifierAt(head))
            {
                return false;
            }
            bool field = PeekKind(head) == XsSyntaxKind.FIELD;
            return (field && form == FoxMemberForm.Field) || HasTypeClauseOnLine(field ? head + 1 : head);
        }

        /// <summary>The FoxPro class member line forms that <see cref="FoxMemberFormAt"/> tells apart.</summary>
        private enum FoxMemberForm
        {
            /// <summary>No FoxPro member line: a constructor, a destructor or a line that is no member.</summary>
            None,
            /// <summary>XSharp.g4 foxmethod: [modifiers] FUNCTION|PROCEDURE name.</summary>
            Method,
            /// <summary>XSharp.g4 foximplementsclause: IMPLEMENTS type.</summary>
            Implements,
            /// <summary>XSharp.g4 foxaddobjectclause: ADD OBJECT.</summary>
            AddObject,
            /// <summary>XSharp.g4 foxclassvars: [modifiers] [FIELD] name {, name} [AS type].</summary>
            ClassVars,
            /// <summary>XSharp.g4 foxfield: [modifiers] [FIELD] name (:= | =) expression [AS type].</summary>
            Field,
            /// <summary>XSharp.g4 foxpemcomattrib: DIMENSION name '[' or '(', or name '[' ... ']' (:= | =).</summary>
            PemComAttrib,
        }

        /// <summary>
        /// The FoxPro class member form that starts at <paramref name="offset"/> (behind its attributes). IMPLEMENTS followed by a name is
        /// the IMPLEMENTS form, ADD OBJECT the ADD OBJECT form (both words are names otherwise: implements := 1 is a field). DIMENSION, a
        /// name and '[' or '(' is the DIMENSION form, a name with a bracket group followed by ':=' or '=' the array element form
        /// (foxpemcomattrib). Otherwise, behind modifiers (<see cref="IsModifierAt"/>), FUNCTION or PROCEDURE followed by a name
        /// (<see cref="IsEntityName"/>) is a method (foxmethod); behind the modifiers and an optional FIELD a name
        /// (<see cref="IsVariableNameAt"/>), dotted or not, followed by ':=' or '=' is a field line (foxfield; the name is XSharp.g4 name),
        /// and a single name followed by ',', AS or the end of the statement a class variable line (foxclassvars).
        /// </summary>
        private FoxMemberForm FoxMemberFormAt(int offset)
        {
            switch (PeekKind(offset))
            {
                case XsSyntaxKind.IMPLEMENTS when IsNameLike(PeekKind(offset + 1)):
                    return FoxMemberForm.Implements;
                case XsSyntaxKind.ADD when PeekKind(offset + 1) == XsSyntaxKind.OBJECT:
                    return FoxMemberForm.AddObject;
            }
            if (PeekKind(offset) == XsSyntaxKind.DIMENSION)
            {
                return IsVariableNameAt(offset + 1) && PeekKind(offset + 2) is XsSyntaxKind.LBRKT or XsSyntaxKind.LPAREN ? FoxMemberForm.PemComAttrib : FoxMemberForm.None;
            }
            if (IsVariableNameAt(offset) && PeekKind(offset + 1) == XsSyntaxKind.LBRKT)
            {
                int end = BracketGroupEnd(offset + 1);
                return end > offset + 1 && PeekKind(end) is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ ? FoxMemberForm.PemComAttrib : FoxMemberForm.None;
            }
            int i = offset;
            while (IsModifierAt(i))
            {
                i++;
            }
            if (PeekKind(i) is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE)
            {
                return IsEntityName(PeekKind(i + 1)) ? FoxMemberForm.Method : FoxMemberForm.None;
            }
            if (PeekKind(i) == XsSyntaxKind.FIELD)
            {
                i++;
            }
            if (!IsVariableNameAt(i))
            {
                return FoxMemberForm.None;
            }
            int next = i + 1;
            while (PeekKind(next) == XsSyntaxKind.DOT && IsNameLike(PeekKind(next + 1)))
            {
                next += 2;
            }
            var kind = PeekKind(next);
            if (kind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ)
            {
                return FoxMemberForm.Field;
            }
            return next == i + 1 && (kind is XsSyntaxKind.COMMA or XsSyntaxKind.AS || IsEndOfStatementKind(kind)) ? FoxMemberForm.ClassVars : FoxMemberForm.None;
        }

        /// <summary>
        /// The FoxPro member of <paramref name="form"/> (decided by <see cref="ParseFoxMember"/>) at the cursor behind its
        /// <paramref name="attributeLists"/> (<see cref="ParseMember"/> with that form). XSharp.g4 foxpemcomattrib and foximplementsclause
        /// take no attributes: lists in front of them become skipped-tokens trivia on their first token.
        /// </summary>
        private MemberDeclarationSyntax ParseFoxMemberCore(SyntaxList<AttributeListSyntax> attributeLists, FoxMemberForm form)
        {
            switch (form)
            {
                case FoxMemberForm.Method:
                    return ParseFoxMethod(attributeLists);
                case FoxMemberForm.Implements:
                    FoldAttributeListsAsSkipped(attributeLists);
                    return ParseFoxImplements();
                case FoxMemberForm.AddObject:
                    return ParseFoxAddObject(attributeLists);
                case FoxMemberForm.ClassVars:
                    return ParseFoxFieldLine(attributeLists, initialized: false);
                case FoxMemberForm.Field:
                    return ParseFoxFieldLine(attributeLists, initialized: true);
                case FoxMemberForm.PemComAttrib:
                    FoldAttributeListsAsSkipped(attributeLists);
                    return ParseFoxPemComAttrib();
                default:
                    // not reached: the caller checked the form behind the attributes; a guard, so Debug and Release agree
                    return ParseSkippedEntity(attributeLists);
            }
        }

        /// <summary>
        /// XSharp.g4 foxclassvars: [attributes] [classvarModifiers] [FIELD] identifier {, identifier} [AS datatype] eos, or (with
        /// <paramref name="initialized"/>) foxfield: [attributes] [classvarModifiers] [FIELD] foxfieldinitializer [AS datatype] eos with
        /// foxfieldinitializer (<see cref="ParseFoxFieldInitializer"/>). A missing name behind a ',' is a missing identifier; tokens of the
        /// line that the declaration does not use are skipped tokens on its Eos.
        /// </summary>
        private MemberDeclarationSyntax ParseFoxFieldLine(SyntaxList<AttributeListSyntax> attributeLists, bool initialized)
        {
            // XSharp.g4: foxclassvars, foxfield
            var modifiers = ParseModifiers();
            var fieldKeyword = TryEatToken(XsSyntaxKind.FIELD);
            FoxFieldInitializerSyntax? initializer = null;
            SeparatedSyntaxList<IdentifierNameSyntax> identifiers = default;
            if (initialized)
            {
                initializer = ParseFoxFieldInitializer();
            }
            else
            {
                var names = _pool.AllocateSeparated<IdentifierNameSyntax>();
                names.Add(XsSyntaxFactory.IdentifierName(EatVariableName()));
                while (CurrentKind == XsSyntaxKind.COMMA)
                {
                    names.AddSeparator(EatToken());
                    names.Add(XsSyntaxFactory.IdentifierName(EatVariableName()));
                }
                identifiers = _pool.ToListAndFree(names);
            }
            var asKeyword = TryEatToken(XsSyntaxKind.AS);
            var type = asKeyword != null ? ParseType() : null;
            var eos = EatEos();
            return initialized
                ? XsSyntaxFactory.FoxField(attributeLists, modifiers, fieldKeyword, initializer!, asKeyword, type, eos)
                : XsSyntaxFactory.FoxClassVars(attributeLists, modifiers, fieldKeyword, identifiers, asKeyword, type, eos);
        }

        /// <summary>
        /// XSharp.g4 foxfieldinitializer: name assignoperator expression, of a field line (<see cref="ParseFoxFieldLine"/>) and of the WITH
        /// list of ADD OBJECT (<see cref="ParseFoxAddObject"/>). A missing name is a missing identifier name, a missing operator a missing
        /// ':=', a missing value (in front of ',' or the end of the statement) a missing name expression.
        /// </summary>
        private FoxFieldInitializerSyntax ParseFoxFieldInitializer()
        {
            // XSharp.g4: foxfieldinitializer
            var name = ParseNameOrMissing();
            var assign = CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.ASSIGN_OP);
            var value = CurrentKind == XsSyntaxKind.COMMA || IsEndOfStatement ? CreateMissingName() : ParseExpression();
            return XsSyntaxFactory.FoxFieldInitializer(name, assign, value);
        }

        /// <summary>
        /// XSharp.g4 foxmethod, funcproctype, signature: [attributes] [memberModifiers] FUNCTION|PROCEDURE name [typeparameters] [(params)]
        /// [AS type] {typeparameterconstraintsclause} [convention] [=&gt; expression] (<see cref="ParseSignature"/>) [HELPSTRING expression]
        /// [THIS_ACCESS '(' identifier ')'] eos body [(ENDFUNC | ENDPROC | END FUNCTION | END PROCEDURE) eos] (the caller checked
        /// <see cref="FoxMemberFormAt"/>). The body ends at the FoxPro member boundary (<see cref="IsAtFoxMemberBoundary"/>; the caller set
        /// <see cref="_inFoxClass"/>). A missing HELPSTRING text is a missing name expression, a missing '(' , identifier or ')' of THIS_ACCESS
        /// a missing token.
        /// </summary>
        private FoxMethodSyntax ParseFoxMethod(SyntaxList<AttributeListSyntax> attributeLists)
        {
            // XSharp.g4: foxmethod
            var modifiers = ParseModifiers();
            var keyword = EatToken();       // FUNCTION or PROCEDURE: FoxMemberFormAt checked
            var s = ParseSignature(EatEntityName());
            var helpStringKeyword = TryEatToken(XsSyntaxKind.HELPSTRING);
            var helpText = helpStringKeyword == null ? null : IsEndOfStatement ? CreateMissingName() : ParseExpression();
            var thisAccessKeyword = TryEatToken(XsSyntaxKind.THISACCESS);
            XsGreenToken? thisAccessOpen = null, thisAccessId = null, thisAccessClose = null;
            if (thisAccessKeyword != null)
            {
                thisAccessOpen = EatToken(XsSyntaxKind.LPAREN);
                thisAccessId = EatIdentifier();
                thisAccessClose = EatToken(XsSyntaxKind.RPAREN);
            }
            var eos = EatEos();
            var body = ParseEntityBody();
            TryEatEntityEnd(XsSyntaxKind.ENDFUNC, XsSyntaxKind.ENDPROC, s_funcProcEndKeywords, out var endKeyword, out var endKind, out var endEos);
            return XsSyntaxFactory.FoxMethod(attributeLists, modifiers, keyword, s.Identifier, s.TypeParameters, s.Parameters, s.AsKeyword, s.ReturnType,
                s.Constraints, s.Convention, s.ExpressionBody, helpStringKeyword, helpText, thisAccessKeyword, thisAccessOpen, thisAccessId, thisAccessClose,
                eos, body, endKeyword, endKind, endEos);
        }

        /// <summary>
        /// XSharp.g4 foximplementsclause: IMPLEMENTS datatype [EXCLUDE] [IN expression] eos (the caller checked <see cref="FoxMemberFormAt"/>).
        /// A missing library behind IN is a missing name expression; tokens of the line that the clause does not use are skipped tokens on
        /// its Eos.
        /// </summary>
        private FoxImplementsSyntax ParseFoxImplements()
        {
            // XSharp.g4: foximplementsclause
            var implementsKeyword = EatToken();
            var type = ParseType();
            var excludeKeyword = TryEatToken(XsSyntaxKind.EXCLUDE);
            var inKeyword = TryEatToken(XsSyntaxKind.IN);
            var library = inKeyword == null ? null : IsEndOfStatement ? CreateMissingName() : ParseExpression();
            return XsSyntaxFactory.FoxImplements(implementsKeyword, type, excludeKeyword, inKeyword, library, EatEos());
        }

        /// <summary>
        /// XSharp.g4 foxaddobjectclause: [attributes] ADD OBJECT [classvarModifiers] identifier AS datatype [NOINIT] [WITH foxfieldinitializer
        /// {, foxfieldinitializer}] eos (the caller checked <see cref="FoxMemberFormAt"/>). A missing name is a missing identifier, a missing
        /// AS a missing token; tokens of the line that the clause does not use are skipped tokens on its Eos.
        /// </summary>
        private FoxAddObjectSyntax ParseFoxAddObject(SyntaxList<AttributeListSyntax> attributeLists)
        {
            // XSharp.g4: foxaddobjectclause
            var addKeyword = EatToken();
            var objectKeyword = EatToken();     // ADD OBJECT: FoxMemberFormAt checked
            var modifiers = ParseModifiers();
            var identifier = EatVariableName();
            var asKeyword = EatToken(XsSyntaxKind.AS);
            var type = ParseType();
            var noInitKeyword = TryEatToken(XsSyntaxKind.NOINIT);
            var withKeyword = TryEatToken(XsSyntaxKind.WITH);
            var initializers = _pool.AllocateSeparated<FoxFieldInitializerSyntax>();
            if (withKeyword != null)
            {
                initializers.Add(ParseFoxFieldInitializer());
                while (CurrentKind == XsSyntaxKind.COMMA)
                {
                    initializers.AddSeparator(EatToken());
                    initializers.Add(ParseFoxFieldInitializer());
                }
            }
            return XsSyntaxFactory.FoxAddObject(attributeLists, addKeyword, objectKeyword, modifiers, identifier, asKeyword, type, noInitKeyword, withKeyword,
                _pool.ToListAndFree(initializers), EatEos());
        }

        /// <summary>
        /// XSharp.g4 foxpemcomattrib: DIMENSION identifier '[' expression [, expression] ']' eos | DIMENSION identifier '(' expression
        /// [, expression] ')' eos | identifier '[' expression ']' assignoperator expression eos (the caller checked
        /// <see cref="FoxMemberFormAt"/>). A missing dimension or value is a missing name expression, a missing ']' or ')' or assignment
        /// operator a missing token; tokens of the line that the declaration does not use are skipped tokens on its Eos.
        /// </summary>
        private FoxPemComAttribSyntax ParseFoxPemComAttrib()
        {
            // XSharp.g4: foxpemcomattrib
            var dimensionKeyword = TryEatToken(XsSyntaxKind.DIMENSION);
            var identifier = EatVariableName();
            var open = EatToken();      // '[' or '(': FoxMemberFormAt checked
            var expressions = _pool.AllocateSeparated<ExpressionSyntax>();
            expressions.Add(ParseFoxDimension());
            if (dimensionKeyword != null && CurrentKind == XsSyntaxKind.COMMA)
            {
                expressions.AddSeparator(EatToken());
                expressions.Add(ParseFoxDimension());
            }
            var close = EatToken(open.Kind == XsSyntaxKind.LPAREN ? XsSyntaxKind.RPAREN : XsSyntaxKind.RBRKT);
            XsGreenToken? assign = null;
            ExpressionSyntax? value = null;
            if (dimensionKeyword == null)
            {
                assign = CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.ASSIGN_OP);
                value = IsEndOfStatement ? CreateMissingName() : ParseExpression();
            }
            return XsSyntaxFactory.FoxPemComAttrib(dimensionKeyword, identifier, open, _pool.ToListAndFree(expressions), close, assign, value, EatEos());
        }

        /// <summary>One dimension of <see cref="ParseFoxPemComAttrib"/>: an expression, or a missing name expression in front of ',', ']', ')' or the end of the statement.</summary>
        private ExpressionSyntax ParseFoxDimension()
            => CurrentKind is XsSyntaxKind.COMMA or XsSyntaxKind.RBRKT or XsSyntaxKind.RPAREN || IsEndOfStatement ? CreateMissingName() : ParseExpression();

        // ---- DECLARE ... IN dll (FoxPro dialect only) ----

        /// <summary>
        /// The DECLARE at <paramref name="offset"/> starts a FoxPro DLL declaration (XSharp.g4 entity {IsFox}? foxdll): the dialect is FoxPro and
        /// DECLARE is followed by a name and IN, or by a datatype (<see cref="ScanType"/>), a name and IN. DECLARE name(dims) / name[dims] is the
        /// array statement (<see cref="IsFoxArrayStatementAt"/>), DECLARE METHOD / ACCESS / ASSIGN the VO declaration (vodeclare).
        /// </summary>
        private bool IsFoxDllAt(int offset)
        {
            if (_options.Dialect != XSharpDialect.FoxPro || PeekKind(offset) != XsSyntaxKind.DECLARE)
            {
                return false;
            }
            int i = offset + 1;
            if (IsIdentifierAt(i) && PeekKind(i + 1) == XsSyntaxKind.IN)
            {
                return true;
            }
            return ScanType(ref i) && IsIdentifierAt(i) && PeekKind(i + 1) == XsSyntaxKind.IN;
        }

        /// <summary>
        /// XSharp.g4 foxdll: [attributes] [funcprocModifiers] DECLARE [datatype] identifier IN identifier [. identifierString] [AS identifier]
        /// [foxdllparam {, foxdllparam}] EOS. The caller checked <see cref="IsFoxDllAt"/> behind the modifiers. Tokens of the line that the
        /// declaration does not use are skipped tokens on its Eos.
        /// </summary>
        private FoxDllDeclarationSyntax ParseFoxDll(SyntaxList<AttributeListSyntax> attributeLists)
        {
            // XSharp.g4: foxdll
            var modifiers = ParseModifiers();
            var declareKeyword = EatToken();
            var returnType = IsIdentifierAt(0) && PeekKind(1) == XsSyntaxKind.IN ? null : ParseType();
            var identifier = EatIdentifier();
            var inKeyword = EatToken(XsSyntaxKind.IN);
            var dllName = EatIdentifier();
            XsGreenToken? extensionDot = null;
            XsGreenToken? extension = null;
            if (CurrentKind == XsSyntaxKind.DOT && IsDllNameAt(1))
            {
                extensionDot = EatToken();
                extension = EatToken();
            }
            XsGreenToken? asKeyword = null;
            XsGreenToken? alias = null;
            if (CurrentKind == XsSyntaxKind.AS)
            {
                asKeyword = EatToken();
                alias = EatIdentifier();
            }
            var parameters = _pool.AllocateSeparated<FoxDllParameterSyntax>();
            if (!IsEndOfStatement)
            {
                while (true)
                {
                    parameters.Add(ParseFoxDllParameter());
                    if (CurrentKind != XsSyntaxKind.COMMA)
                    {
                        break;
                    }
                    parameters.AddSeparator(EatToken());
                }
            }
            return XsSyntaxFactory.FoxDllDeclaration(attributeLists, modifiers, declareKeyword, returnType, identifier, inKeyword, dllName, extensionDot, extension,
                asKeyword, alias, _pool.ToListAndFree(parameters), EatEos());
        }

        /// <summary>XSharp.g4 foxdllparam: [attributes] datatype ['@'] [identifier].</summary>
        private FoxDllParameterSyntax ParseFoxDllParameter()
        {
            // XSharp.g4: foxdllparam
            var attributeLists = ParseAttributeListsOrSkip(AttributeOwner.Parameter);
            var type = ParseType();
            var address = TryEatToken(XsSyntaxKind.ADDROF);
            var identifier = IsIdentifierAt(0) ? EatToken() : null;
            return XsSyntaxFactory.FoxDllParameter(attributeLists, type, address, identifier);
        }

        /// <summary>
        /// XSharp.g4 1048 nameDot (the Namespace=nameDot part of a type name): the dotted name in front of the last name,
        /// without its last dot. Ns.Sub.C gives the prefix Ns.Sub, the dot and leaves C; a name without dots gives no prefix.
        /// </summary>
        private void ParseNamePrefix(out NameSyntax? prefix, out XsGreenToken? dot)
        {
            prefix = null;
            dot = null;
            while (IsNameLike(CurrentKind) && PeekKind(1) == XsSyntaxKind.DOT)
            {
                NameSyntax part = XsSyntaxFactory.IdentifierName(EatToken());
                prefix = prefix == null ? part : XsSyntaxFactory.QualifiedName(prefix, dot!, part);
                dot = EatToken();
            }
        }

        /// <summary>
        /// The name of a type declaration (class_, structure_, interface_, xppclass, foxclass): [prefix.]name [typeparameters]
        /// (<see cref="ParseNamePrefix"/>, <see cref="EatEntityName"/>, <see cref="ParseTypeParameterList"/>). Returns the name.
        /// </summary>
        private XsGreenToken ParseTypeHeaderName(out NameSyntax? prefix, out XsGreenToken? dot, out TypeParameterListSyntax? typeParameters)
        {
            ParseNamePrefix(out prefix, out dot);
            var identifier = EatEntityName();
            typeParameters = CurrentKind == XsSyntaxKind.LT ? ParseTypeParameterList() : null;
            return identifier;
        }

        /// <summary>XSharp.g4 273 typeparameters: '&lt;' typeparameter {',' typeparameter} '&gt;'.</summary>
        private TypeParameterListSyntax ParseTypeParameterList()
        {
            var lessThan = EatToken();
            var parameters = _pool.AllocateSeparated<TypeParameterSyntax>();
            if (CurrentKind != XsSyntaxKind.GT && !IsEndOfStatement)
            {
                while (true)
                {
                    parameters.Add(ParseTypeParameter());
                    if (CurrentKind != XsSyntaxKind.COMMA)
                    {
                        break;
                    }
                    parameters.AddSeparator(EatToken());
                }
            }
            var greaterThan = EatToken(XsSyntaxKind.GT);
            return XsSyntaxFactory.TypeParameterList(lessThan, _pool.ToListAndFree(parameters), greaterThan);
        }

        /// <summary>
        /// XSharp.g4 276 typeparameter: [attributes] [IN|OUT] identifier. Bracket groups that no type parameter follows become
        /// skipped-tokens trivia (one diagnostic) on the token after them.
        /// </summary>
        private TypeParameterSyntax ParseTypeParameter()
        {
            var attributeLists = ParseAttributeListsOrSkip(AttributeOwner.TypeParameter);
            var variance = CurrentKind is XsSyntaxKind.IN or XsSyntaxKind.OUT && IsIdentifierAt(1) ? EatToken() : null;
            return XsSyntaxFactory.TypeParameter(attributeLists, variance, EatIdentifier());
        }

        /// <summary>
        /// <see cref="ParseAttributeLists"/>; when the groups at the cursor are not followed by what <paramref name="owner"/>
        /// starts with, they become skipped-tokens trivia (one diagnostic) on the token after them and the list is empty.
        /// </summary>
        private SyntaxList<AttributeListSyntax> ParseAttributeListsOrSkip(AttributeOwner owner)
        {
            var attributeLists = ParseAttributeLists(owner);
            if (attributeLists.Count == 0)
            {
                SkipAsSkippedTokens(BracketGroupsEnd(0));
            }
            return attributeLists;
        }

        /// <summary>XSharp.g4 279 typeparameterconstraintsclause: WHERE identifierName IS typeparameterconstraint {',' typeparameterconstraint}.</summary>
        private TypeParameterConstraintClauseSyntax ParseTypeParameterConstraintClause()
        {
            var where = EatToken();
            var name = XsSyntaxFactory.IdentifierName(EatIdentifier());
            var isKeyword = EatToken(XsSyntaxKind.IS);
            var constraints = _pool.AllocateSeparated<TypeParameterConstraintSyntax>();
            while (true)
            {
                constraints.Add(ParseTypeParameterConstraint());
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                constraints.AddSeparator(EatToken());
            }
            return XsSyntaxFactory.TypeParameterConstraintClause(where, name, isKeyword, _pool.ToListAndFree(constraints));
        }

        /// <summary>XSharp.g4 283 typeparameterconstraint: CLASS | STRUCTURE | NEW '(' ')' | typeName.</summary>
        private TypeParameterConstraintSyntax ParseTypeParameterConstraint()
        {
            switch (CurrentKind)
            {
                case XsSyntaxKind.CLASS:
                case XsSyntaxKind.STRUCTURE:
                    return XsSyntaxFactory.ClassOrStructConstraint(EatToken());
                case XsSyntaxKind.NEW when PeekKind(1) == XsSyntaxKind.LPAREN:
                    var newKeyword = EatToken();
                    var open = EatToken();
                    return XsSyntaxFactory.ConstructorConstraint(newKeyword, open, EatToken(XsSyntaxKind.RPAREN));
                default:
                    return XsSyntaxFactory.TypeConstraint(ParseType());
            }
        }

        /// <summary>
        /// The END line of a type: END CLASS, END RECORD or ENDCLASS for classes and records, END STRUCTURE, END INTERFACE.
        /// A missing one is a missing END CLASS (classes and records, as the VO class without END line) or a missing END.
        /// </summary>
        private EndClauseSyntax ParseTypeEnd(XsSyntaxKind typeKind)
        {
            if (IsAtTypeEndLine(typeKind, out int attributes))
            {
                SkipAsSkippedTokens(attributes);    // attribute lines above the END line, groups in front of END: skipped tokens on END
            }
            switch (typeKind)
            {
                case XsSyntaxKind.StructureDeclaration:
                    return ParseOptionalEntityEnd(XsSyntaxKind.None, XsSyntaxKind.None, XsSyntaxKind.STRUCTURE)
                        ?? XsSyntaxFactory.EndClause(XsGreenToken.Missing(XsSyntaxKind.END), null, XsGreenToken.Missing(XsSyntaxKind.EOS));
                case XsSyntaxKind.InterfaceDeclaration:
                    return ParseOptionalEntityEnd(XsSyntaxKind.None, XsSyntaxKind.None, XsSyntaxKind.INTERFACE)
                        ?? XsSyntaxFactory.EndClause(XsGreenToken.Missing(XsSyntaxKind.END), null, XsGreenToken.Missing(XsSyntaxKind.EOS));
                default:
                    return ParseOptionalEntityEnd(XsSyntaxKind.ENDCLASS, XsSyntaxKind.None, XsSyntaxKind.CLASS, XsSyntaxKind.RECORD)
                        ?? XsSyntaxFactory.EndClause(XsGreenToken.Missing(XsSyntaxKind.ENDCLASS), null, XsGreenToken.Missing(XsSyntaxKind.EOS));
            }
        }

        /// <summary>
        /// One step of the member loop of <see cref="ParseTypeDeclaration"/> for a type of kind <paramref name="typeKind"/>:
        /// the next member, or null when the type body ends here (its END line, an entity that cannot be a member, a type
        /// keyword while the type has no END line (<see cref="OuterTypeHasEnd"/>), end of file). Incremental parsing calls this
        /// to re-parse a range of type members exactly as the type loop would (<see cref="EnclosingTypeHasEnd"/> stands in for
        /// the type around them).
        /// </summary>
        internal MemberDeclarationSyntax? ParseTypeMemberInLoop(XsSyntaxKind typeKind)
        {
            SkipBlankLines();
            if (IsAtEnd || IsAtTypeEndLine(typeKind, out _) || IsAtTopLevelOnlyEntity())
            {
                return null;
            }
            if (TypeKeywordAtCursor(out _) != XsSyntaxKind.None && !OuterTypeHasEnd())
            {
                return null;        // a VO class without END CLASS ends at the next type
            }
            return ParseMember(inClass: true);
        }

        /// <summary>
        /// The END line of a type of kind <paramref name="typeKind"/> (see <see cref="ParseTypeEnd"/>) starts at token
        /// <paramref name="offset"/> from the cursor.
        /// </summary>
        private bool IsAtTypeEnd(XsSyntaxKind typeKind, int offset = 0)
        {
            var first = PeekKind(offset);
            var second = PeekKind(offset + 1);
            switch (typeKind)
            {
                case XsSyntaxKind.StructureDeclaration:
                    return first == XsSyntaxKind.END && second == XsSyntaxKind.STRUCTURE;
                case XsSyntaxKind.InterfaceDeclaration:
                    return first == XsSyntaxKind.END && second == XsSyntaxKind.INTERFACE;
                default:
                    return first == XsSyntaxKind.ENDCLASS || (first == XsSyntaxKind.END && second is XsSyntaxKind.CLASS or XsSyntaxKind.RECORD);
            }
        }

        /// <summary>
        /// The END line of a type of kind <paramref name="typeKind"/> starts at the cursor or behind attribute lines above it or
        /// attribute groups in front of it on its line (<see cref="EndLineAttributesLength"/>; <paramref name="attributes"/> is
        /// their token count). Such attributes belong to no member: they become skipped tokens on the END line
        /// (<see cref="ParseTypeEnd"/>), and the type keeps its END line. The parse (<see cref="ParseTypeMemberInLoop"/>) and the
        /// nested-type scans (<see cref="ScanTypeEnds"/>, <see cref="TypeScanEvents"/>) all decide this here, so they agree on
        /// where a type ends.
        /// </summary>
        private bool IsAtTypeEndLine(XsSyntaxKind typeKind, out int attributes)
        {
            attributes = EndLineAttributesLength();
            return IsAtTypeEnd(typeKind, attributes);
        }

        /// <summary>
        /// XSharp.g4 315 enum_: [modifiers] ENUM [prefix.]name [(AS|INHERIT) type] eos {enummember} END [ENUM] eos. The members
        /// run up to the END line (END ENUM, END, or END with a token that is no entity END keyword, which becomes skipped) or,
        /// without one, up to the next line that cannot be a member (<see cref="EnumBodyLineAtCursor"/>: an entity, END CLASS,
        /// ...); the End is a missing END then. Blank lines between members are trivia.
        /// </summary>
        private EnumDeclarationSyntax ParseEnum(SyntaxList<AttributeListSyntax> attributeLists)
        {
            var modifiers = ParseModifiers();
            var keyword = EatToken();
            ParseNamePrefix(out var namePrefix, out var namePrefixDot);
            var identifier = EatEntityName();
            var baseKeyword = CurrentKind is XsSyntaxKind.AS or XsSyntaxKind.INHERIT ? EatToken() : null;
            var baseType = baseKeyword != null ? ParseType() : null;
            var eos = EatEos();
            var members = _pool.Allocate<EnumMemberDeclarationSyntax>();
            while (true)
            {
                var member = ParseEnumMemberInLoop();
                if (member == null)
                {
                    break;
                }
                members.Add(member);
            }
            EndClauseSyntax end;
            // the loop stopped in front of the line (behind blank lines, which it folded): classify it again
            if (EnumBodyLineAtCursor(out int attributes) == EnumBodyLine.Boundary)
            {
                end = XsSyntaxFactory.EndClause(XsGreenToken.Missing(XsSyntaxKind.END), null, XsGreenToken.Missing(XsSyntaxKind.EOS));
            }
            else
            {
                SkipAsSkippedTokens(attributes);    // attributes in front of the END line belong to no member
                var endKeyword = EatToken();
                var enumKeyword = TryEatToken(XsSyntaxKind.ENUM);
                end = XsSyntaxFactory.EndClause(endKeyword, enumKeyword, EatEndLineEos(endKeyword));
            }
            return XsSyntaxFactory.EnumDeclaration(attributeLists, modifiers, keyword, namePrefix, namePrefixDot, identifier, baseKeyword, baseType, eos,
                _pool.ToListAndFree(members), end);
        }

        /// <summary>
        /// XSharp.g4 315 enum_ ({enummember} loop) / 321 enummember. One step of the member loop of <see cref="ParseEnum"/>: the
        /// next enum member, or null in front of the END line or a line that ends the enum without one
        /// (<see cref="EnumBodyLineAtCursor"/>). Attribute lines of their own in front of the member are skipped tokens on it, the
        /// groups on the member line are its AttributeLists. Incremental parsing calls this to re-parse a range of enum members
        /// exactly as the enum loop would.
        /// </summary>
        internal EnumMemberDeclarationSyntax? ParseEnumMemberInLoop()
        {
            SkipBlankLines();
            if (EnumBodyLineAtCursor(out _) != EnumBodyLine.Member)
            {
                return null;
            }
            SkipOwnLineAttributes(stopAtGlobal: false);
            return ParseEnumMember(ParseAttributeListsOrSkip(AttributeOwner.EnumMember));
        }

        /// <summary>
        /// XSharp.g4 321 enummember: [attributes] [MEMBER] name [(:= | =) expression] eos. The name may be any keyword (X#
        /// accepts many as identifiers); tokens the member does not use are skipped tokens on its EOS.
        /// </summary>
        private EnumMemberDeclarationSyntax ParseEnumMember(SyntaxList<AttributeListSyntax> attributeLists)
        {
            var memberKeyword = CurrentKind == XsSyntaxKind.MEMBER && IsNameLike(PeekKind(1)) ? EatToken() : null;
            var identifier = EatEntityName();
            XsGreenToken? assign = null;
            ExpressionSyntax? value = null;
            if (CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ)
            {
                assign = EatToken();
                value = ParseExpression();
            }
            return XsSyntaxFactory.EnumMemberDeclaration(attributeLists, memberKeyword, identifier, assign, value, EatEos());
        }

        /// <summary>
        /// XSharp.g4 304 delegate_: [modifiers] DELEGATE [prefix.]name [typeparameters] [parameterList] [AS type]
        /// {typeparameterconstraintsclause} [callingconvention] eos. A single line: never a container, and inside a type without
        /// END line it is a member (see <see cref="TypeKeywordAtCursor"/>).
        /// </summary>
        private DelegateDeclarationSyntax ParseDelegate(SyntaxList<AttributeListSyntax> attributeLists)
        {
            var modifiers = ParseModifiers();
            var keyword = EatToken();
            ParseNamePrefix(out var namePrefix, out var namePrefixDot);
            var identifier = EatEntityName();
            var typeParameters = CurrentKind == XsSyntaxKind.LT ? ParseTypeParameterList() : null;
            var parameters = CurrentKind == XsSyntaxKind.LPAREN ? ParseParameterList() : null;
            var asKeyword = TryEatToken(XsSyntaxKind.AS);
            var returnType = asKeyword != null ? ParseType() : null;
            var constraints = ParseConstraintClauses();
            var convention = IsCallingConvention(CurrentKind) ? EatToken() : null;
            return XsSyntaxFactory.DelegateDeclaration(attributeLists, modifiers, keyword, namePrefix, namePrefixDot, identifier, typeParameters, parameters,
                asKeyword, returnType, constraints, convention, EatEos());
        }

        /// <summary>
        /// XSharp.g4 232 namespace_: BEGIN NAMESPACE name eos {entity} [END NAMESPACE eos], or the file-wide form NAMESPACE
        /// name eos {entity}. The members are entities as at the top level (nested namespaces, USING, classes, functions);
        /// they end at END NAMESPACE or at the end of the file. END NAMESPACE is optional for the BEGIN form: a namespace
        /// that the end of the file closes has no End and no diagnostic. The file-wide form has no END line; an END
        /// NAMESPACE that follows its members belongs to an enclosing namespace or is a stray (skipped) line.
        /// </summary>
        private NamespaceDeclarationSyntax ParseNamespace()
        {
            var beginKeyword = CurrentKind == XsSyntaxKind.BEGIN ? EatToken() : null;
            var namespaceKeyword = EatToken();
            var name = ParseNameOrMissing();
            var eos = EatEos();
            var members = _pool.Allocate<MemberDeclarationSyntax>();
            while (true)
            {
                var member = ParseNamespaceMemberInLoop();
                if (member == null)
                {
                    break;
                }
                members.Add(member);
            }
            EndClauseSyntax? end = null;
            if (beginKeyword != null && IsAtNamespaceEndLine(out int attributes))
            {
                SkipAsSkippedTokens(attributes);    // attribute lines above END NAMESPACE belong to no member: skipped tokens on END
                end = ParseOptionalEntityEnd(XsSyntaxKind.None, XsSyntaxKind.None, XsSyntaxKind.NAMESPACE);
            }
            var kind = beginKeyword != null ? XsSyntaxKind.NamespaceDeclaration : XsSyntaxKind.FileScopedNamespaceDeclaration;
            return XsSyntaxFactory.NamespaceDeclaration(kind, beginKeyword, namespaceKeyword, name, eos, _pool.ToListAndFree(members), end);
        }

        /// <summary>
        /// One step of the member loop of <see cref="ParseNamespace"/>: the next entity, or null at END NAMESPACE (also behind
        /// attribute lines, <see cref="IsAtNamespaceEndLine"/>) or the end of the file. Incremental parsing calls this to re-parse
        /// a range of namespace members exactly as the namespace loop would.
        /// </summary>
        internal MemberDeclarationSyntax? ParseNamespaceMemberInLoop()
        {
            SkipBlankLines();
            if (IsAtEnd || IsAtNamespaceEndLine(out _))
            {
                return null;
            }
            return ParseMember(inClass: false);
        }

        /// <summary>
        /// XSharp.g4 177 using_: [GLOBAL] USING [STATIC] [UNSAFE] [alias (:= | =)] name eos. #using is lexed as USING.
        /// USING VAR / USING [LOCAL] IMPLIED are statements (IsEntityKeywordAt does not take them as an entity).
        /// </summary>
        private UsingDirectiveSyntax ParseUsingDirective()
        {
            var globalKeyword = CurrentKind == XsSyntaxKind.GLOBAL ? EatToken() : null;
            var usingKeyword = EatToken();
            var staticKeyword = TryEatToken(XsSyntaxKind.STATIC);
            var unsafeKeyword = TryEatToken(XsSyntaxKind.UNSAFE);
            IdentifierNameSyntax? alias = null;
            XsGreenToken? aliasAssign = null;
            if (IsIdentifierAt(0) && PeekKind(1) is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ)
            {
                alias = XsSyntaxFactory.IdentifierName(EatToken());
                aliasAssign = EatToken();
            }
            var name = ParseNameOrMissing();
            return XsSyntaxFactory.UsingDirective(globalKeyword, usingKeyword, staticKeyword, unsafeKeyword, alias, aliasAssign, name, EatEos());
        }

        /// <summary>XSharp.g4 366 classvars / 374 classvar: modifiers [DIM] name ['[' dims ']'] [:= init] [AS|IS type] {, ...} eos.</summary>
        private FieldDeclarationSyntax ParseField(SyntaxList<AttributeListSyntax> attributeLists)
        {
            var modifiers = ParseModifiers();
            var declarators = _pool.AllocateSeparated<VariableDeclaratorSyntax>();
            while (true)
            {
                declarators.Add(ParseVariableDeclarator(anyKeywordAsName: true));
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                declarators.AddSeparator(EatToken());
            }
            return XsSyntaxFactory.FieldDeclaration(attributeLists, modifiers, _pool.ToListAndFree(declarators), EatEos());
        }

        /// <summary>
        /// XSharp.g4 408 property: [modifiers] PROPERTY [nameDot] (SELF | name) [propertyParameterList] [AS type], then
        /// AUTO {propertyAutoAccessor} [(:= | =) initializer] eos, or {propertyLineAccessor}+ eos, or (multi-line, the header
        /// ends after the type: Multi=eos) {propertyAccessor} [END [PROPERTY] eos]. In Ide mode the END line is optional (VO style): the
        /// accessors end at the next member or at the END line of the type, without a diagnostic. Compiler mode follows XSharp.g4:
        /// at least one accessor and the END line are required. Tokens of the header line that do not parse are skipped tokens on its Eos.
        /// </summary>
        private PropertyDeclarationSyntax ParseProperty(SyntaxList<AttributeListSyntax> attributeLists)
        {
            var modifiers = ParseModifiers();
            var keyword = EatToken();
            var explicitInterface = ParseOptionalExplicitInterface();
            var identifier = EatEntityName();       // SELF (an indexed property) is name-like
            var parameters = CurrentKind is XsSyntaxKind.LBRKT or XsSyntaxKind.LPAREN ? ParseBracketedParameterList() : null;
            var asKeyword = TryEatToken(XsSyntaxKind.AS);
            var type = asKeyword != null ? ParseType() : null;
            var autoKeyword = TryEatToken(XsSyntaxKind.AUTO);
            XsGreenToken? assign = null;
            ExpressionSyntax? initializer = null;
            SyntaxList<AccessorDeclarationSyntax> lineAccessors;
            if (autoKeyword != null)
            {
                lineAccessors = ParseLineAccessors(LineAccessorForm.Auto);
                if (CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ)       // XSharp.g4 876 assignoperator
                {
                    assign = EatToken();
                    initializer = ParseExpression();
                }
            }
            else
            {
                lineAccessors = ParseLineAccessors(LineAccessorForm.Property);
            }
            var eos = EatEos();
            SyntaxList<AccessorDeclarationSyntax> accessors = default;
            EndClauseSyntax? end = null;
            if (autoKeyword == null && lineAccessors.Count == 0)
            {
                accessors = ParseAccessorList(events: false);
                if (accessors.Count == 0 && _mode == XsParseMode.Compiler)
                {
                    // Compiler mode: the multi-line form needs an accessor (Accessors+=propertyAccessor)+ (probes g04, g08):
                    // a missing accessor keyword, one diagnostic
                    var missing = _pool.Allocate<AccessorDeclarationSyntax>();
                    missing.Add(XsSyntaxFactory.AccessorDeclaration(XsSyntaxKind.GetAccessorDeclaration, default, default, XsGreenToken.Missing(XsSyntaxKind.GET),
                        default, null, null, null, null));
                    accessors = _pool.ToListAndFree(missing);
                }
                // Deliberate: END PROPERTY is taken even with 0 accessors (ParseEvent takes END EVENT only after accessors: g4 has a single-line event, no header-only property).
                // Compiler mode: the END [PROPERTY] line is required (probes g02, g09, g13): a missing END, one diagnostic
                end = ParseAccessorOwnerEnd(XsSyntaxKind.PROPERTY) ?? (_mode == XsParseMode.Compiler ? MissingEndClause() : null);
            }
            return XsSyntaxFactory.PropertyDeclaration(attributeLists, modifiers, keyword, explicitInterface, identifier, parameters, asKeyword, type, autoKeyword,
                lineAccessors, assign, initializer, eos, accessors, end);
        }

        /// <summary>XSharp.g4 parameterList: '(' [parameter {, parameter}] ')'.</summary>
        private ParameterListSyntax ParseParameterList()
        {
            var open = EatToken();
            var parameters = ParseParameters(XsSyntaxKind.RPAREN);
            return XsSyntaxFactory.ParameterList(open, parameters, EatToken(XsSyntaxKind.RPAREN));
        }

        /// <summary>
        /// XSharp.g4 418 propertyParameterList: '[' [parameter {, parameter}] ']' or the same in parentheses (the cursor is at
        /// the '[' or '(').
        /// </summary>
        private BracketedParameterListSyntax ParseBracketedParameterList()
        {
            var open = EatToken();
            var closeKind = open.Kind == XsSyntaxKind.LBRKT ? XsSyntaxKind.RBRKT : XsSyntaxKind.RPAREN;
            var parameters = ParseParameters(closeKind);
            return XsSyntaxFactory.BracketedParameterList(open, parameters, EatToken(closeKind));
        }

        /// <summary>The parameters of a parameter list up to (not including) <paramref name="closeKind"/> or the end of the statement.</summary>
        private SeparatedSyntaxList<ParameterSyntax> ParseParameters(XsSyntaxKind closeKind)
        {
            var parameters = _pool.AllocateSeparated<ParameterSyntax>();
            if (CurrentKind != closeKind && !IsEndOfStatement)
            {
                while (true)
                {
                    parameters.Add(ParseParameter());
                    if (CurrentKind != XsSyntaxKind.COMMA)
                    {
                        break;
                    }
                    parameters.AddSeparator(EatToken());
                }
            }
            return _pool.ToListAndFree(parameters);
        }

        /// <summary>
        /// XSharp.g4 162 parameter: [attributes] [SELF] name [:= default] [parameterDeclMods type] | ELLIPSIS, with 166
        /// parameterDeclMods: (AS|REF|OUT|IS|PARAMS|IN) [CONST]. SELF marks the first parameter of an extension method; the
        /// varargs '...' is a parameter whose Identifier is the ELLIPSIS token. CONST is taken only when a type follows it (it is
        /// a soft keyword, so a type named Const stays the type). Bracket groups that no name follows become skipped tokens.
        /// </summary>
        private ParameterSyntax ParseParameter()
        {
            if (CurrentKind == XsSyntaxKind.ELLIPSIS)
            {
                return XsSyntaxFactory.Parameter(default, null, EatToken(), null, null, null, null, null);
            }
            var attributeLists = ParseAttributeListsOrSkip(AttributeOwner.Parameter);
            var selfKeyword = TryEatToken(XsSyntaxKind.SELF);
            var identifier = EatIdentifier();
            XsGreenToken? assign = null;
            ExpressionSyntax? defaultValue = null;
            if (CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ)
            {
                assign = EatToken();
                defaultValue = ParseExpression();
            }
            XsGreenToken? asKeyword = null;
            XsGreenToken? constKeyword = null;
            TypeSyntax? type = null;
            if (CurrentKind is XsSyntaxKind.AS or XsSyntaxKind.REF or XsSyntaxKind.OUT or XsSyntaxKind.IS or XsSyntaxKind.PARAMS or XsSyntaxKind.IN)
            {
                asKeyword = EatToken();
                if (CurrentKind == XsSyntaxKind.CONST && (IsIdentifierLike(PeekKind(1)) || IsTypeKeyword(PeekKind(1))))
                {
                    constKeyword = EatToken();
                }
                type = ParseType();
            }
            return XsSyntaxFactory.Parameter(attributeLists, selfKeyword, identifier, assign, defaultValue, asKeyword, constKeyword, type);
        }
    }
}
