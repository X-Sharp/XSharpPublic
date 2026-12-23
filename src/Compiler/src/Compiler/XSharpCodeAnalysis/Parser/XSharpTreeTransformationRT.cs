//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Linq;
using Antlr4.Runtime;
using Antlr4.Runtime.Misc;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.PooledObjects;
using Roslyn.Utilities;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

namespace Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax
{
    using Microsoft.CodeAnalysis.Syntax.InternalSyntax;
    using static LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

    internal partial class XSharpTreeTransformationRT : XSharpTreeTransformationCore
    {
        #region Fields
        private readonly string _errorType;
        private readonly string _classLibraryType;
        private readonly string _wrappedExceptionType;
        private readonly string _compilerVersionType;
        private readonly string _runtimeStateType;
        private readonly string _defaultParameterType;
        private readonly string _actualType;
        private readonly string _clipperCallingConvention;

        private MemVarFieldInfoList _fileWideVars = null;
        private readonly Dictionary<string, FieldDeclarationSyntax> _literalSymbols;
        private readonly Dictionary<string, Tuple<string, FieldDeclarationSyntax>> _literalPSZs;
        #endregion

        #region Constructors and destructors
        protected override XSharpTreeTransformationCore CreateWalker(XSharpParser parser)
        {
            return new XSharpTreeTransformationRT(parser, _options, _pool, _syntaxFactory, _fileName);
        }

        protected override void MergeParseResults(XSharpTreeTransformationCore subparser)
        {
            base.MergeParseResults(subparser);
            if (subparser is XSharpTreeTransformationRT rt)
            {
                if (rt.LiteralSymbols.Count > 0)
                {
                    foreach (var sym in rt.LiteralSymbols)
                    {
                        if (!this.LiteralSymbols.ContainsKey(sym.Key))
                        {
                            this.LiteralSymbols.Add(sym.Key, sym.Value);
                        }
                    }
                }
                if (rt.LiteralPSZs.Count > 0)
                {
                    foreach (var psz in rt.LiteralPSZs)
                    {
                        if (!this.LiteralPSZs.ContainsKey(psz.Key))
                        {
                            this.LiteralPSZs.Add(psz.Key, psz.Value);
                        }
                    }
                }
                if (rt.GlobalEntities.HasPCall)
                {
                    this.GlobalEntities.HasPCall = true;
                }
            }
        }
        public XSharpTreeTransformationRT(XSharpParser parser, CSharpParseOptions options, SyntaxListPool pool,
            ContextAwareSyntax syntaxFactory, string fileName) :
            base(parser, options, pool, syntaxFactory, fileName)
        {
            if (options.XSharpRuntime)
            {
                _errorType = XSharpQualifiedTypeNames.Error;
                _wrappedExceptionType = XSharpQualifiedTypeNames.WrappedException;
                _classLibraryType = XSharpQualifiedTypeNames.ClassLibrary;
                _compilerVersionType = XSharpQualifiedTypeNames.CompilerVersion;
                _runtimeStateType = XSharpQualifiedTypeNames.RuntimeState;
                _defaultParameterType = XSharpQualifiedTypeNames.DefaultParameter;
                _actualType = XSharpQualifiedTypeNames.ActualType;
                _clipperCallingConvention = XSharpQualifiedTypeNames.ClipperCallingConvention;
            }

            _literalSymbols = new Dictionary<string, FieldDeclarationSyntax>();
            _literalPSZs = new Dictionary<string, Tuple<string, FieldDeclarationSyntax>>();
            // calculate the global class name;
            GlobalClassName = GetGlobalClassName(_options.TargetDLL);

            // calculate the default vo class attributes
            GetVOClassAttributes();
        }

        internal Dictionary<string, FieldDeclarationSyntax> LiteralSymbols => _literalSymbols;
        internal Dictionary<string, Tuple<string, FieldDeclarationSyntax>> LiteralPSZs => _literalPSZs;
        internal SyntaxList<AttributeListSyntax> VOClassAttribs { get { return GetVOClassAttributes(); } }


        protected void AddFileWideVar(MemVarFieldInfo var)
        {
            if (_fileWideVars == null)
                _fileWideVars = new MemVarFieldInfoList();
            _fileWideVars.Add(var);
            GlobalEntities.AddFileWidePublic(var);

        }
        public override string GetGlobalClassName(XSharpTargetDLL targetDLL)
        {
            // our runtime DLLs have a fixed Globals Class name
            if (targetDLL != XSharpTargetDLL.Other && targetDLL < XSharpTargetDLL.VOWin32Api)
            {
                return base.GetGlobalClassName(targetDLL);
            }
            string name = _options.CommandLineArguments?.CompilationOptions.ModuleName;
            string firstSource = _options.CommandLineArguments?.SourceFiles.FirstOrDefault().Path;
            if (string.IsNullOrEmpty(name))
            {
                name = firstSource;
            }

            if (!string.IsNullOrEmpty(name))
            {
                string filename = PathUtilities.GetFileName(name);
                filename = PathUtilities.RemoveExtension(filename);
                filename = filename.Replace('.', '_').Replace(' ', '_');
                if (_options.CommandLineArguments?.CompilationOptions.OutputKind.IsApplication() == true)
                    name = filename + XSharpSpecialNames.VOExeFunctionsClass;
                else
                    name = filename + XSharpSpecialNames.VODllFunctionsClass;
            }
            else
            {
                name = XSharpSpecialNames.FunctionsClass;
            }
            return name;
        }
        internal SyntaxList<AttributeListSyntax> GetVOClassAttributes()
        {
            SyntaxList<AttributeListSyntax> voClassAttribs;
            var attlist = _pool.Allocate<AttributeListSyntax>();
            var attargs = ArrayBuilder<AttributeArgumentSyntax>.GetInstance();
            attargs.Add(_syntaxFactory.AttributeArgument(null, null, GenerateQualifiedName(SystemQualifiedNames.LayoutSequential)));
            attargs.Add(_syntaxFactory.AttributeArgument(GenerateNameEquals("Charset"), null,
                            MakeSimpleMemberAccess(GenerateQualifiedName(SystemQualifiedNames.CharSet),
                                 _syntaxFactory.IdentifierName(SyntaxFactory.Identifier("Auto")))));
            var attrib = _syntaxFactory.Attribute(
                            name: GenerateQualifiedName(SystemQualifiedNames.StructLayout),
                            argumentList: MakeAttributeArgumentList(MakeSeparatedList(attargs.ToArrayAndFree()))
                            );
            attlist.Add(MakeAttributeList(null, MakeSeparatedList(attrib)));
            voClassAttribs = attlist.ToList();
            _pool.Free(attlist);
            return voClassAttribs;
        }

        private static XSharpTreeTransformationRT getTransform(CSharpParseOptions options)
        {
            return new XSharpTreeTransformationRT(null, options, new SyntaxListPool(), new ContextAwareSyntax(new SyntaxFactoryContext()), "");
        }

        #endregion

        #region SyntaxTree
        private SyntaxTree GenerateDefaultSyntaxTree(List<Tuple<int, String>> initprocs, bool hasPCall, MemVarFieldInfoList filewidepublics)
        {
            // Create Global Functions class with the Members to call the Init procedures
            // Vulcan only does this for DLLs. We do it for EXE too to make things more consistent
            // Methods $Init1() and $Exit() are always created, unless the /noinit compiler option is used.
            // This is compatible to Vulcan
            var isApp = _options.CommandLineArguments.CompilationOptions.OutputKind.IsApplication();
            var members = CreateInitMembers(initprocs, isApp, hasPCall, filewidepublics);
            var modulemembers = new List<MemberDeclarationSyntax>();
            if (isApp)
            {
                modulemembers.Add(CreateAppInit());
                modulemembers.Add(CreateAppExit());
            }
            else
            {
                modulemembers.Add(CreateRunInitProcs());
            }
            GlobalEntities.Members.Add(GenerateGlobalClass(GlobalClassName, false, true, members.ToArray()));
            // Add global attributes
            GlobalEntities.Members.Add(GenerateGlobalClass(XSharpSpecialNames.ModuleName, true, false, modulemembers.ToArray()));
            var arguments = _pool.AllocateSeparated<AttributeArgumentSyntax>();
            var attributes = _pool.AllocateSeparated<AttributeSyntax>();
            // VulcanClassLibrary
            arguments.Add(_syntaxFactory.AttributeArgument(null, null, GenerateLiteral(GlobalClassName)));
            arguments.AddSeparator(SyntaxFactory.CommaToken);
            arguments.Add(_syntaxFactory.AttributeArgument(null, null, GenerateLiteral(_options.DefaultNamespace)));
            attributes.Add(_syntaxFactory.Attribute(
                name: GenerateQualifiedName(_classLibraryType), argumentList: MakeAttributeArgumentList(arguments)));
            arguments.Clear();
            // VulcanVersion
            arguments.Add(_syntaxFactory.AttributeArgument(null, null, GenerateLiteral("X# " + global::XSharp.Constants.FileVersion + " - dialect:" + _options.Dialect.ToString())));
            attributes.AddSeparator(SyntaxFactory.CommaToken);
            attributes.Add(_syntaxFactory.Attribute(
                name: GenerateQualifiedName(_compilerVersionType), argumentList: MakeAttributeArgumentList(arguments)));

            var target = _syntaxFactory.AttributeTargetSpecifier(SyntaxFactory.Identifier("assembly"), SyntaxFactory.ColonToken);
            var attrlist = MakeAttributeList(
                target,
                attributes);
            GlobalEntities.Attributes.Add(attrlist);
            _pool.Free(arguments);
            _pool.Free(attributes);
            var eof = SyntaxFactory.Token(SyntaxKind.EndOfFileToken);
            var cu = _syntaxFactory.CompilationUnit(
                    GlobalEntities.Externs,
                    GlobalEntities.Usings,
                    GlobalEntities.Attributes,
                    GlobalEntities.Members, eof);
            cu.XGenerated = true;
            var red = (Syntax.CompilationUnitSyntax)cu.CreateRed();
            CSharpSyntaxTree tree = (CSharpSyntaxTree)CSharpSyntaxTree.Create(red, _options, XSharpSpecialNames.CompilerGeneratedCode, System.Text.Encoding.UTF8);
            tree.Generated = true;
            return tree;
        }
        public static SyntaxTree DefaultRTSyntaxTree(IEnumerable<SyntaxTree> trees, CSharpParseOptions options)
        {
            // Trees is NEVER empty !
            // Collect Init procedures in all trees
            var initprocs = new List<Tuple<int, string>>();
            var filewidepublics = new MemVarFieldInfoList();
            bool hasPCall = false;
            foreach (var tree in trees)
            {
                var root = tree.GetRoot();
                if (root != null)
                {
                    if (root.Green is CompilationUnitSyntax unit)
                    {
                        if (unit.InitProcedures != null)
                        {
                            initprocs.AddRange(unit.InitProcedures);
                        }
                        if (unit.FileWidePublics != null)
                        {
                            foreach (var kvp in unit.FileWidePublics)
                            {
                                filewidepublics[kvp.Key] = kvp.Value;
                            }
                        }

                        hasPCall = hasPCall || unit.HasPCall;
                    }
                }
            }

            var t = getTransform(options);
            return t.GenerateDefaultSyntaxTree(initprocs, hasPCall, filewidepublics);
        }

        public static string VOGlobalClassName(CSharpParseOptions options)
        {
            var t = getTransform(options);
            return t.GlobalClassName;
        }
        #endregion

        protected ExpressionSyntax MakePublicInitializer(string name)
        {
            // Assign FALSE to PUBLIC variables or TRUE when the name is CLIPPER
            bool publicValue;
            switch (name.ToUpperInvariant())
            {
                case "FOX":
                case "FOXPRO":
                    publicValue = _options.Dialect == XSharpDialect.FoxPro;
                    break;
                case "CLIPPER":
                    publicValue = _options.Dialect != XSharpDialect.FoxPro;
                    break;
                default:
                    return null;
            }
            return GenerateLiteral(publicValue);
        }

        #region Special app methods
        protected MethodDeclarationSyntax CreateInitFunction(IList<String> procnames, string functionName, bool isApp, MemVarFieldInfoList filewidepublics = null)
        {
            // create body for new Init procedure
            var stmts = _pool.Allocate<StatementSyntax>();
            foreach (var name in procnames)
            {
                var invoke = GenerateMethodCall(name, true);
                invoke.XGenerated = true;
                stmts.Add(GenerateExpressionStatement(invoke, null, true));
            }
            if (filewidepublics != null)
            {
                foreach (var memvar in filewidepublics.Values)
                {
                    var name = memvar.Name;
                    var exp = GenerateMemVarDecl(memvar.Context, GenerateLiteral(name), false);
                    exp.XNode = memvar.Context.LinkTarget();
                    stmts.Add(GenerateExpressionStatement(exp, memvar.Context, true));
                    ExpressionSyntax initializer = null;
                    if (memvar.Context is XP.MemvarContext context)
                    {
                        initializer = MemvarInitializer(context);
                    }
                    else if (memvar.Context is XP.FoxmemvarContext foxcontext)
                    {
                        var foxExpression = FoxmemvarParts(foxcontext).Expression;
                        if (foxExpression != null)
                        {
                            initializer = foxExpression.Get<ExpressionSyntax>();
                        }
                    }
                    if (initializer == null)
                    {
                        initializer = MakePublicInitializer(memvar.Name);
                    }
                    if (initializer != null)
                    {
                        initializer.XGenerated = true;
                        exp = GenerateMemVarPut(memvar.Context, GenerateLiteral(name), initializer);
                        exp.XNode = memvar.Context.LinkTarget();
                        stmts.Add(GenerateExpressionStatement(exp, memvar.Context, true));
                    }
                }
            }
            var mods = TokenList(isApp ? SyntaxKind.InternalKeyword : SyntaxKind.PublicKeyword, SyntaxKind.StaticKeyword);
            var pars = EmptyParameterList();
            var m = SyntaxFactory.MethodDeclaration(MakeCompilerGeneratedAttribute(), mods,
                VoidType, /*explicitif*/null,
                SyntaxFactory.Identifier(functionName), /*typeparams*/null, pars,/* constraints*/null, MakeBlock(stmts),/*exprbody*/null,
                SyntaxFactory.SemicolonToken);

            _pool.Free(stmts);
            m.XGenerated = true;
            return m;
        }

        private List<MemberDeclarationSyntax> CreateInitMembers(List<Tuple<int, String>> initprocs, bool isApp, bool hasPCall, MemVarFieldInfoList filewidepublics)
        {
            var members = new List<MemberDeclarationSyntax>();
            var init1 = new List<string>();
            var init2 = new List<string>();
            var init3 = new List<string>();
            var exit = new List<string>();
            foreach (var element in initprocs)
            {
                switch (element.Item1)
                {
                    case 1:
                        init1.Add(element.Item2);
                        break;
                    case 2:
                        init2.Add(element.Item2);
                        break;
                    case 3:
                        init3.Add(element.Item2);
                        break;
                    case -1:        // Exit procedures
                        exit.Add(element.Item2);
                        break;
                }
            }

            // Put Everything in separate methods $Init1 .. $Init3
            // Suppress generating $init1 when no methods are found and SuppressInit1 = true;

            var finit1 = CreateInitFunction(init1, XSharpSpecialNames.InitProc1, isApp);
            var finit2 = CreateInitFunction(init2, XSharpSpecialNames.InitProc2, isApp);
            var finit3 = CreateInitFunction(init3, XSharpSpecialNames.InitProc3, isApp, filewidepublics);

            // Join all the statements and create a class constructor
            var stmts = _pool.Allocate<StatementSyntax>();
            if (finit1.Body.Statements.Count > 0 || !_options.SuppressInit1)
            {
                stmts.Clear();
                // $Init1 is generated always, unless the /noinit compiler option is used. This is compatible to Vulcan
                stmts.AddRange(finit1.Body.Statements);
                finit1 = finit1.UpdateBody(MakeBlock(stmts));
                finit1.XGenerated = true;
                members.Add(finit1);

            }
            if (finit2.Body.Statements.Count > 0)
            {
                // $Init2 is only generated when there are methods. This is compatible to Vulcan
                stmts.Clear();
                stmts.AddRange(finit2.Body.Statements);
                finit2 = finit2.UpdateBody(MakeBlock(stmts));
                finit2.XGenerated = true;
                members.Add(finit2);
            }
            if (finit3.Body.Statements.Count > 0)
            {
                stmts.Clear();
                // $Init3 is only generated when there are methods. This is compatible to Vulcan
                stmts.AddRange(finit3.Body.Statements);
                finit3 = finit3.UpdateBody(MakeBlock(stmts));
                finit3.XGenerated = true;
                members.Add(finit3);
            }
            // now create a class constructor with the initialization code
            var ctor = _syntaxFactory.ConstructorDeclaration(
                attributeLists: MakeCompilerGeneratedAttribute(),
                modifiers: TokenList(SyntaxKind.StaticKeyword),
                identifier: SyntaxFactory.Identifier(GlobalClassName),
                parameterList: EmptyParameterList(),
                initializer: null,
                body: MakeBlock(),
                expressionBody: null,
                semicolonToken: SyntaxFactory.SemicolonToken);
            members.Add(ctor);
            _pool.Free(stmts);

            if (!_options.SuppressInit1 || exit.Count > 0)
            {
                // $Exit is generated always, unless the /noinit compiler option is used. This is compatible to Vulcan
                members.Add(CreateInitFunction(exit, XSharpSpecialNames.ExitProc, isApp));
            }
            if (hasPCall)
            {
                members.Add(CreatePCallFunction());
            }
            return members;
        }

        private MethodDeclarationSyntax CreateAppExit()
        {
            // Creates an empty $AppExit method.
            // The contents will be created in the LocalRewriter
            // This will contain the code to clear globals
            var body = MakeBlock();
            var appId = SyntaxFactory.Identifier(XSharpSpecialNames.AppExit);
            var modifiers = TokenList(SyntaxKind.InternalKeyword, SyntaxKind.StaticKeyword);

            var appExit = _syntaxFactory.MethodDeclaration(
                MakeCompilerGeneratedAttribute(), modifiers,
                VoidType, null, appId, null, EmptyParameterList(),
                null, body, null, SyntaxFactory.SemicolonToken);
            appExit.XGenerated = true;
            return appExit;
        }

        private MethodDeclarationSyntax CreateRunInitProcs()
        {
            var body = MakeBlock();
            var appId = SyntaxFactory.Identifier(ReservedNames.RunInitProcs);
            var modifiers = TokenList(SyntaxKind.PublicKeyword, SyntaxKind.StaticKeyword);
            var initProcs = _syntaxFactory.MethodDeclaration(
                MakeCompilerGeneratedAttribute(), modifiers,
                VoidType, null, appId, null, EmptyParameterList(),
                null, body, null, SyntaxFactory.SemicolonToken);
            initProcs.XGenerated = true;
            return initProcs;

        }
        private MethodDeclarationSyntax CreateAppInit()
        {
            // Creates a skeleton $AppInit method.
            // The rest of the contents will be created in the LocalRewriter
            var stmts = _pool.Allocate<StatementSyntax>();
            var appId = SyntaxFactory.Identifier(XSharpSpecialNames.AppInit);
            // try
            // {
            //      State.AppModule = typeof(Functions).Module          // stmt 1
            //      State.CompilerOptionVO11 = <value of VO11>          // optional stmt 2, generated in the LocalRewriter
            //      State.CompilerOptionOvf  = <value of OVF>           // optional stmt 3, generated in the LocalRewriter
            //      State.CompilerOptionFOvf = <value of OVF>           // optional stmt 4, generated in the LocalRewriter
            //      <Call Init procedures>                              // optional block is generated in the LocalRewriter
            // }
            // catch (Exception exception)
            // {
            //    throw new Exception("Error when executing code in INIT procedure", exception);
            // }

            var lhs = GenerateQualifiedName(_runtimeStateType + ".AppModule");

            ExpressionSyntax rhs = MakeTypeOf(GenerateQualifiedName(GlobalClassName));

            rhs = MakeSimpleMemberAccess(rhs, GenerateSimpleName("Module"));
            stmts.Add(GenerateExpressionStatement(MakeSimpleAssignment(lhs, rhs), null, true));
            var body = MakeBlock(stmts);
            stmts.Clear();

            // Create Exception
            var arg1 = MakeArgument(GenerateLiteral("Error when executing code in INIT procedure(s)"));
            var arg2 = MakeArgument(GenerateSimpleName(XSharpSpecialNames.ExVarName));
            var excType = GenerateQualifiedName(SystemQualifiedNames.Exception);
            var Exception = CreateObject(excType, MakeArgumentList(arg1, arg2));
            var throwstmt = _syntaxFactory.ThrowStatement(
                attributeLists: default,
                SyntaxFactory.MakeToken(SyntaxKind.ThrowKeyword),
                Exception, SyntaxFactory.SemicolonToken);
            stmts.Add(throwstmt);
            // Catch Clause
            var catchDecl = _syntaxFactory.CatchDeclaration(
                SyntaxFactory.OpenParenToken,
                excType, SyntaxFactory.Identifier(XSharpSpecialNames.ExVarName),
                SyntaxFactory.CloseParenToken);
            var catchClause = _syntaxFactory.CatchClause(
                SyntaxFactory.MakeToken(SyntaxKind.CatchKeyword), catchDecl, null, MakeBlock(stmts));

            var tryStmt = _syntaxFactory.TryStatement(
                    attributeLists: default,
                    SyntaxFactory.MakeToken(SyntaxKind.TryKeyword),
                    body, catchClause, null);
            tryStmt.XGenerated = true;
            stmts.Clear();
            stmts.Add(tryStmt);
            body = MakeBlock(stmts);
            body.XGenerated = true;
            // Body is ready now. Now create the method as a private method
            var modifiers = TokenList(SyntaxKind.InternalKeyword, SyntaxKind.StaticKeyword);

            var appInit = _syntaxFactory.MethodDeclaration(
                MakeCompilerGeneratedAttribute(), modifiers,
                VoidType, null, appId, null, EmptyParameterList(),
                null, body, null, SyntaxFactory.SemicolonToken);
            _pool.Free(stmts);
            appInit.XGenerated = true;
            return appInit;

        }

        private LocalDeclarationStatementSyntax GenerateReturnVar(TypeSyntax type, ExpressionSyntax expr = null)
        {
            var localdecl = GenerateLocalDecl(XSharpSpecialNames.ReturnName, type, expr);
            localdecl.Declaration.XGenerated = true;
            localdecl.XGenerated = true;
            return localdecl;

        }

        protected override BlockSyntax GenerateEntryPoint(SyntaxList<SyntaxToken> modifiers, [NotNull] XP.IMemberContext context, BlockSyntax body,
                     SyntaxList<AttributeListSyntax> attributeList, ParameterListSyntax parList)
        {
            // We handle the following:
            // 1) when the defined Start function has Clipper calling convention then we generate a new start function
            //    with string[] parameters and we call the defined start function
            // 2) we add a block

            var stmts = new List<StatementSyntax>();
            BlockSyntax epcall;
            var returntype = context.ReturnType.Get<TypeSyntax>() ?? VoidType;
            // XPP dialect has a procedure main as entrypoint
            if (context.Data.HasClipperCallingConvention && _options.Dialect == XSharpDialect.XPP)
            {
                // var Xs$Array := new List<USUAL>()
                var arrayId = SyntaxFactory.MakeIdentifier(XSharpSpecialNames.ArrayName);
                var arrayName = _syntaxFactory.IdentifierName(arrayId);
                var typeparam = _syntaxFactory.TypeArgumentList(SyntaxFactory.MakeToken(SyntaxKind.LessThanToken),
                    MakeSeparatedList(UsualType), SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken));
                AddUsingWhenMissing(GenerateQualifiedName("System.Collections.Generic"), false, false, false, null);

                var genlist = _syntaxFactory.GenericName(SyntaxFactory.Identifier("List"), typeparam);
                var createExpr = _syntaxFactory.ObjectCreationExpression(SyntaxFactory.MakeToken(SyntaxKind.NewKeyword),
                         genlist, EmptyArgumentList(), null);
                var init = _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, createExpr);
                var vd = _syntaxFactory.VariableDeclarator(arrayId, null, init);
                var decl = _syntaxFactory.VariableDeclaration(_impliedType, MakeSeparatedList(vd));
                stmts.Add(_syntaxFactory.LocalDeclarationStatement(
                    attributeLists: default,
                    awaitKeyword: null,
                    usingKeyword: null,
                    modifiers: default,
                    declaration: decl,
                    semicolonToken: SyntaxFactory.SemicolonToken));
                // create iterator that copies values to  the elements in the array
                var block = new List<StatementSyntax>();
                // iterator body : Xs$Array.Add(element)
                var addmethod = MakeSimpleMemberAccess(arrayName, GenerateSimpleName("Add"));
                var methcall = _syntaxFactory.InvocationExpression(addmethod, MakeArgumentList(MakeArgument(GenerateSimpleName("element"))));
                var clipperArgs = GenerateSimpleName(XSharpSpecialNames.ClipperArgs);
                block.Add(GenerateExpressionStatement(methcall, context.Context(), true));
                StatementSyntax forStmt = _syntaxFactory.ForEachStatement(
                    attributeLists: default,
                    awaitKeyword: null,
                    SyntaxFactory.MakeToken(SyntaxKind.ForEachKeyword),
                    SyntaxFactory.OpenParenToken,
                    _impliedType,
                    SyntaxFactory.Identifier("element"),
                    SyntaxFactory.MakeToken(SyntaxKind.InKeyword),
                    clipperArgs,
                    SyntaxFactory.CloseParenToken,
                    MakeBlock(block));
                var condition = _syntaxFactory.BinaryExpression(
                   SyntaxKind.NotEqualsExpression,
                   clipperArgs,
                   SyntaxFactory.MakeToken(SyntaxKind.ExclamationEqualsToken),
                   GenerateLiteralNull());
                var ifstmt = _syntaxFactory.IfStatement(default,
                    SyntaxFactory.MakeToken(SyntaxKind.IfKeyword),
                    SyntaxFactory.MakeToken(SyntaxKind.OpenParenToken),
                    condition,
                    SyntaxFactory.MakeToken(SyntaxKind.CloseParenToken),
                    forStmt, null);
                stmts.Add(ifstmt);
                // convert list to array
                // Start(Xs$Array.ToArray())
                var toarray = MakeSimpleMemberAccess(arrayName, GenerateSimpleName("ToArray"));
                var methodCall = _syntaxFactory.InvocationExpression(toarray, EmptyArgumentList());
                var arguments = MakeArgumentList(MakeArgument(methodCall));
                var methodcall = GenerateMethodCall(this._entryPoint, arguments, true);
                if (isVoidType(returntype))
                {
                    stmts.Add(GenerateExpressionStatement(methodcall, context.Context(), true));
                }
                else
                {
                    stmts.Add(GenerateReturn(methodcall));
                }
                epcall = MakeBlock(stmts);
                GenerateStartFunction(modifiers, context, epcall, attributeList, parList);
            }
            else if (XSharpString.Compare(this._entryPoint, WellKnownMemberNames.EntryPointMethodName) != 0)
            {
                var methodcall = GenerateMethodCall(this._entryPoint, EmptyArgumentList(), true);
                if (isVoidType(returntype))
                {
                    stmts.Add(GenerateExpressionStatement(methodcall, context.Context(), true));
                }
                else
                {
                    stmts.Add(GenerateReturn(methodcall));
                }
                epcall = MakeBlock(stmts);
                GenerateStartFunction(modifiers, context, epcall, attributeList, parList);
            }

            ExpressionSyntax call;
            stmts.Clear();
            call = GenerateMethodCall(XSharpSpecialNames.ModuleName + "." + XSharpSpecialNames.AppInit, true);
            stmts.Add(GenerateExpressionStatement(call, context.Context(), true));
            stmts.Add(body);
            //var ame = _syntaxFactory.AnonymousMethodExpression(
            //    null,
            //    SyntaxFactory.MakeToken(SyntaxKind.DelegateKeyword),
            //    EmptyParameterList(),
            //    body);
            //ame.XGenerated = true;
            //var variables = _pool.AllocateSeparated<VariableDeclaratorSyntax>();
            //var vardecl = _syntaxFactory.VariableDeclarator(SyntaxFactory.MakeIdentifier(XSharpSpecialNames.ActionVariable), null,
            //   _syntaxFactory.EqualsValueClause(SyntaxFactory.Equals, ame));
            //variables.Add(vardecl);
            //vardecl.XNode = stmts[0].XNode;
            //vardecl.XGenerated = true;
            //var varType = GenerateQualifiedName("System.Action");
            //if (!isVoidType(returntype))
            //{
            //    var typeArgs = _syntaxFactory.TypeArgumentList(
            //        SyntaxFactory.MakeToken(SyntaxKind.LessThanToken),
            //        MakeSeparatedList<TypeSyntax>(returntype),
            //        SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken)
            //        );
            //    varType = _syntaxFactory.GenericName(SyntaxFactory.MakeIdentifier("Func"), typeArgs);
            //}
            //var localdecl = _syntaxFactory.LocalDeclarationStatement(
            //        EmptyList<SyntaxToken>(),
            //        _syntaxFactory.VariableDeclaration(varType, variables),
            //        SyntaxFactory.SemiColon);
            ////localdecl.XGenerated = true;
            //localdecl.XNode = stmts[0].XNode;
            //stmts.Add(localdecl);
            //var invoke = _syntaxFactory.InvocationExpression(GenerateSimpleName(XSharpSpecialNames.ActionVariable), EmptyArgumentList());
            //invoke.XGenerated = true;
            //invoke.XNode = stmts[0].XNode;
            //if (isVoidType(returntype))
            //    stmts.Add(GenerateExpressionStatement(invoke));
            //else
            //    stmts.Add(GenerateReturn(invoke));
            var tryblock = MakeBlock(stmts);
            stmts.Clear();
            call = GenerateMethodCall(XSharpSpecialNames.ModuleName + "." + XSharpSpecialNames.AppExit, true);
            stmts.Add(GenerateExpressionStatement(call, context.Context(), true));
            stmts.Add(GenerateExpressionStatement(GenerateMethodCall(SystemQualifiedNames.GcCollect, true), context.Context(), true));
            stmts.Add(GenerateExpressionStatement(GenerateMethodCall(SystemQualifiedNames.GcWait, true), context.Context(), true));
            var finallyblock = MakeBlock(stmts);
            var finallyclause = _syntaxFactory.FinallyClause(SyntaxFactory.MakeToken(SyntaxKind.FinallyKeyword),
                    finallyblock);
            var trystmt = _syntaxFactory.TryStatement(
                 attributeLists: default,
                 SyntaxFactory.MakeToken(SyntaxKind.TryKeyword),
                 tryblock,
                 catches: default,
                 finallyclause);
            return MakeBlock(trystmt);
        }

        protected void GenerateStartFunction(SyntaxList<SyntaxToken> modifiers, [NotNull] XP.IMemberContext context, BlockSyntax body,
                    SyntaxList<AttributeListSyntax> attributeList, ParameterListSyntax parList)
        {
            // only
            var returntype = context.ReturnType.Get<TypeSyntax>() ?? VoidType;
            if (parList.Parameters.Count > 0)
            {
                var parameter = parList.Parameters[0];
                if (parameter.Type is ArrayTypeSyntax atype)
                {
                    var stringtype = _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.StringKeyword));
                    if (atype.ElementType != stringtype)
                    {
                        // need to convert parameters to string[]
                        atype = _syntaxFactory.ArrayType(stringtype, MakeEmptyRank());
                        parameter = parameter.Update(
                            default,
                            default,
                            atype, parameter.Identifier, null);
                        parList = _syntaxFactory.ParameterList(parList.OpenParenToken, MakeSeparatedList(parameter), parList.CloseParenToken);
                    }
                }
                else
                {
                    parList = EmptyParameterList();
                    parList = parList.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_NoEntryPoint));
                }
            }
            var attr = _pool.Allocate<AttributeListSyntax>();
            foreach (var att in attributeList.Nodes)
            {
                if (!att.ToString().Contains("ClipperCallingConventionAttribute"))
                {
                    attr.Add(att);
                }
            }
            GenerateAttributeList(attr, SystemQualifiedNames.CompilerGenerated);
            attributeList = attr.ToList();
            _pool.Free(attr);
            var id = SyntaxFactory.Identifier(WellKnownMemberNames.EntryPointMethodName);
            var ep = _syntaxFactory.MethodDeclaration(
                attributeLists: attributeList,
                modifiers: modifiers,
                returnType: returntype,
                explicitInterfaceSpecifier: null,
                identifier: id,
                typeParameterList: null,
                parameterList: parList,
                constraintClauses: null,
                body: body,
                expressionBody: null,
                semicolonToken: (body != null) ? null : SyntaxFactory.SemicolonToken);
            ep.XGenerated = true;
            ep.XNode = context.LinkTarget();
            GlobalEntities.GlobalClassMembers.Add(ep);
        }

        #endregion

        #region Expression Statement




        protected override StatementSyntax HandleExpressionStmt(IEnumerable<IXLowerNode> expressions)
        {
            var statements = _pool.Allocate<StatementSyntax>();
            StatementSyntax result;
            foreach (var exprCtx in expressions)
            {
                // check because there may already be statements in here, such as the IF statement generated for AltD()
                var node = exprCtx.CsNode;
                if (node is StatementSyntax sts)
                {
                    statements.Add(sts);
                }
                else
                {
                    // check for binary expression with '=' operator.
                    // convert to assignment and add a warning when not in FoxPro dialect
                    // please note that the expression
                    // x = y = z
                    // is represented as
                    //    Binary Expression
                    //       Left = Binary Expression x == y
                    //       Op   = ==
                    //       Right = Simple Name z
                    // so we need to 'rebuild' the expression
                    exprCtx.SetSequencePoint(exprCtx.Start, exprCtx.Stop);
                    var expr = exprCtx.Get<ExpressionSyntax>();
                    if (expr is BinaryExpressionSyntax || expr is InvocationExpressionSyntax)
                    {
                        // x = y = z, x = y > z and x = a AND b are parsed as (x = y) = z, (x = y) > z and (x = a) AND b
                        var RHS = RebuildOldStyleAssignment(expr, out var LHS);
                        var oldStyleAssign = RHS != null;
                        if (oldStyleAssign)
                        {
                            // check to see if the LHS is Late bound access
                            // because we need to generate a IVarPut() then
                            var left = LHS.XNode.ContextOf();
                            if (left is XP.AccessMemberLateContext)
                            {
                                // lhs is then an InvocationExpression
                                var invoke = LHS as InvocationExpressionSyntax;
                                string putMethod = XSharpQualifiedFunctionNames.IVarPut;
                                var obj = invoke.ArgumentList.Arguments[0];
                                var varName = invoke.ArgumentList.Arguments[1];
                                var args = MakeArgumentList(obj, varName, MakeArgument(RHS));
                                expr = GenerateMethodCall(putMethod, args, true);
                            }
                            else if (left is XP.PrimaryExpressionContext pec && pec.Expr is XP.MacroNameContext macro)
                            {
                                expr = GenerateMemVarPut(exprCtx, getMacroNameExpression(MacroNamePart(macro)), RHS);
                            }
                            else
                            {
                                expr = MakeSimpleAssignment(LHS, RHS);
                                RegisterParamAssign(LHS.XNode.GetText());
                            }
                        }
                        if (oldStyleAssign && !HasOptionAt(CompilerOption.AllowOldStyleAssignments, exprCtx))
                        {
                            expr = expr.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_AssignmentOperatorExpected));
                        }
                    }
                    var stmt = GenerateExpressionStatement(expr, exprCtx);
                    statements.Add(stmt);
                }
            }

            if (statements.Count == 1)
            {
                result = statements[0];
            }
            else
            {
                result = MakeBlock(statements);
            }
            _pool.Free(statements);
            return result;
        }
        #endregion

        #region MemVar and Fields
        internal ExpressionSyntax GenerateMemVarPut(IXParseTree context, ExpressionSyntax memvar, ExpressionSyntax right)
        {
            var arg1 = MakeArgument(memvar);
            arg1.XNode = memvar.XNode;
            var arg2 = MakeArgument(right);
            arg2.XNode = right.XNode;
            var args = MakeArgumentList(arg1, arg2);
            var name = XSharpQualifiedFunctionNames.MemVarPut;
            var expr = GenerateMethodCall(name, args, true);
            context.Put(expr);
            return expr;
        }

        internal ExpressionSyntax GenerateMemVarGet(XSharpParserRuleContext context, ExpressionSyntax memvar)
        {
            // this is now only used in the aliasedFieldLate rule.
            var arg1 = MakeArgument(memvar);
            arg1.XNode = memvar.XNode;
            var args = MakeArgumentList(arg1);
            var expr = GenerateMethodCall(XSharpQualifiedFunctionNames.MemVarGet, args, true);
            context.Put(expr);
            return expr;
        }
        internal ExpressionSyntax GenerateMemVarDecl(XSharpParserRuleContext context, ExpressionSyntax memvar, bool isprivate)
        {
            var arg1 = MakeArgument(memvar);
            arg1.XNode = memvar.XNode;
            var arg2 = MakeArgument(GenerateLiteral(isprivate));
            var args = MakeArgumentList(arg1, arg2);
            var expr = GenerateMethodCall(XSharpQualifiedFunctionNames.MemVarDecl, args, true);
            expr.XGenerated = true;
            context.Put(expr);
            return expr;
        }

        internal ExpressionSyntax GenerateFieldGet(XSharpParserRuleContext context, string alias, ExpressionSyntax field)
        {
            // this is now only used in the aliasedFieldLate rule.
            if (string.IsNullOrEmpty(alias))
            {
                var argField = MakeArgument(field);
                argField.XNode = field.XNode;
                var method = XSharpQualifiedFunctionNames.FieldGet;
                var args = MakeArgumentList(argField);
                var expr = GenerateMethodCall(method, args, true);
                context.Put(expr);
                return expr;
            }
            else
            {
                if (alias.ToUpperInvariant() == "M")
                {
                    return GenerateMemVarGet(context, field);
                }

                return GenerateFieldGetWa(context, GenerateLiteral(alias), field);
            }
        }

        internal ExpressionSyntax GenerateFieldGetWa(XSharpParserRuleContext context, ExpressionSyntax area, ExpressionSyntax field)
        {
            ArgumentListSyntax args;
            var argField = MakeArgument(field);
            argField.XNode = field.XNode;
            var argWA = MakeArgument(area);
            argWA.XNode = area.XNode;
            var method = XSharpQualifiedFunctionNames.FieldGetWa;
            args = MakeArgumentList(argWA, argField);
            var expr = GenerateMethodCall(method, args, true);
            context.Put(expr);
            return expr;
        }

        internal ExpressionSyntax GenerateFieldSetWa(XSharpParserRuleContext context, ExpressionSyntax area, ExpressionSyntax field, ExpressionSyntax value)
        {
            ArgumentListSyntax args;
            var argField = MakeArgument(field);
            argField.XNode = field.XNode;
            var argValue = MakeArgument(value);
            argValue.XNode = value.XNode;
            string method;
            if (area == null)
            {
                // the current workarea
                method = XSharpQualifiedFunctionNames.FieldSet;
                args = MakeArgumentList(argField, argValue);
            }
            else
            {
                var argWA = MakeArgument(area);
                argWA.XNode = area.XNode;
                method = XSharpQualifiedFunctionNames.FieldSetWa;
                args = MakeArgumentList(argWA, argField, argValue);
            }
            var expr = GenerateMethodCall(method, args, true);
            context.Put(expr);
            return expr;

        }

        protected ExpressionSyntax MakeMemVarField(MemVarFieldInfo fieldInfo)
        {
            if (fieldInfo.IsClipperParameter)
                return GenerateSimpleName(fieldInfo.Name);
            return GenerateSimpleName(fieldInfo.FullName);
        }

        public override void EnterNameExpression([NotNull] NameExpressionContext context)
        {
            var name = (context.XsOrigin != null ? SimpleNamePart(context.XsOrigin) : context.Name).GetText();
            RegisterParamAccess(name);
            base.EnterNameExpression(context);
        }

        public override void ExitNameExpression([NotNull] XP.NameExpressionContext context)
        {
            var nameContext = context.XsOrigin != null ? SimpleNamePart(context.XsOrigin) : context.Name;
            // Check to see if the name is a field or Memvar, registered with the FIELD or MemVar statement
            string Name = nameContext.GetText();

            ExpressionSyntax expr = nameContext.Get<NameSyntax>();
            // SomeVar(1,2) Can also be a FoxPro array access

            if (context.Parent.Parent is not XP.MethodCallContext ||
                   (_options.HasOption(CompilerOption.FoxArraySupport, context, PragmaOptions)))
            {
                MemVarFieldInfo fieldInfo = findVar(Name);
                var amc = context.Parent.Parent as XP.AccessMemberContext;
                var staticCall = amc?.Op.Type == XP.DOTCOLON;
                var methodCall = amc?.Parent is MethodCallContext;
                if (fieldInfo != null && !staticCall && !methodCall)
                {
                    // for code that looks like this we do not want to change the expression
                    // Foo(1,2)
                    // even when Foo is a private because this can never be a assignment
                    if (!fieldInfo.IsField)
                    {
                        if (context.Parent is XP.PrimaryExpressionContext pec &&
                            pec.Parent is XP.MethodCallContext mcc &&
                            mcc.Parent is XP.ExpressionStmtContext)
                        {
                            fieldInfo = null;
                        }
                    }
                    if (fieldInfo != null)
                    {
                        expr = MakeMemVarField(fieldInfo);
                    }
                }
            }
            context.Put(expr);
        }

        #endregion

        #region Expressions

        protected override ExpressionSyntax GenerateMissingExpression(bool AddError)
        {
            var result = GenerateNIL();
            if (AddError)
                result = result.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_MissingArgument));
            return result;
        }
        #endregion

        #region ClassVars and LocalVars
        protected override void VisitClassvar([NotNull] XP.ClassvarContext context, bool isFixed)
        {
            base.VisitClassvar(context, isFixed);
            if (context.ArraySub != null && context.Dim == null)
            {
                var vd = context.Get<VariableDeclarationSyntax>();
                var initializer = GenerateVOArrayInitializer(context.ArraySub);
                if (context.Initializer != null)
                {
                    // You cannot have both an  initializer initial Dimensions
                    initializer = initializer.WithAdditionalDiagnostics(
                            new SyntaxDiagnosticInfo(ErrorCode.ERR_VulcanArrayDimAndInit));
                }
                var variable = GenerateVariable(context.Id.GetText(), initializer);
                vd = vd.Update(vd.Type, MakeSeparatedList(variable));
                context.Put(vd);
            }
        }

        protected override ExpressionSyntax GenerateInitializer(IXLowerNode datatype, bool isLocal)
        {
            ExpressionSyntax value;
            if (isLocal && (datatype == null || datatype.Get<TypeSyntax>().IsUsualType()))
            {
                value = GenerateNIL();
                value.XGenerated = true;
                return value;
            }
            return base.GenerateInitializer(datatype, isLocal);
        }

        protected override void VisitLocalvar([NotNull] XP.LocalvarContext context)
        {
            if (context.ArraySub != null && context.Dim == null &&
                (context.DataType == null ||
                    context.DataType.Get<TypeSyntax>().IsArrayType() ||
                    context.DataType.Get<TypeSyntax>().IsUsualType()))
            {
                // Change LOCAL a[20]   to LOCAL a[20] AS ARRAY
                // Build the whole tree because when this is used in Start() then we try to determine if
                // the locals needs to be assigned with NULL and that code expects the complete tree
                if (context.DataType == null)
                {
                    var dataType = FixPosition(new XP.DatatypeContext(context, 0), context.Stop);
                    var sdt = new XP.SimpleDatatypeContext(dataType);
                    sdt.Put(ArrayType);
                    context.DataType = sdt;
                    context.AddChild(sdt);
                    var typeName = FixPosition(new XP.TypeNameContext(sdt, 0), context.Stop);
                    dataType.AddChild(typeName);
                    sdt.TypeName = typeName;
                    var xBaseType = FixPosition(new XP.XbaseTypeContext(typeName, 0), context.Stop);
                    typeName.AddChild(xBaseType);
                    var token = new XSharpToken(XP.ARRAY, "ARRAY");
                    xBaseType.Start = token;
                }
                if (context.DataType.Get<TypeSyntax>().IsUsualType())
                {
                    context.DataType.PutUnlinked(ArrayType);
                }
                var initializer = GenerateVOArrayInitializer(context.ArraySub);
                if (context.Expression != null)
                {
                    // You cannot have both an  initializer initial Dimensions
                    initializer = initializer.WithAdditionalDiagnostics(
                        new SyntaxDiagnosticInfo(ErrorCode.ERR_VulcanArrayDimAndInit));
                }
                else
                {
                    context.Expression = FixPosition(new XP.ExpressionContext(context, 0), context.Stop);
                }
                context.Expression.Put(initializer);
            }
            base.VisitLocalvar(context);
        }

        public override void ExitArrayOfType([NotNull] XP.ArrayOfTypeContext context)
        {
            var typeName = context.XsOrigin != null ? ElementTypeName(context.XsOrigin) : context.TypeName;
            var type = MakeGenericName(OurTypeNames.ArrayBaseType, typeName.Get<TypeSyntax>());
            var qtype = _syntaxFactory.QualifiedName(GenerateSimpleName("XSharp"),
                SyntaxFactory.DotToken,
                type);
            context.Put(qtype);
        }
        protected ExpressionSyntax GetAmpBasedName(IToken Amp, XP.IdentifierNameContext id)
        {
            if (Amp != null) // PUBLIC &cVarName
            {
                return getMacroNameExpression(id);
            }
            else // PUBLIC Bar
            {
                return GenerateLiteral(id.GetText());
            }
        }

        protected void AddAmpbasedMemvar(XSharpParserRuleContext context, string name, string alias, IToken amp, IToken modifier)
        {
            name = CleanVarName(name);
            if (amp == null) // normal DIMENSION foo (1,2)
            {
                addFieldOrMemvar(name, alias, context, modifier);
            }
            else // DIMENSION &foo(1,2)
            {
                // Make name unique because they can use &name multiple times
                name += ":" + context.Position.ToString();
                addFieldOrMemvar(name, "&", context, modifier);
            }
        }

        protected void AddLocalName(string name, XSharpParserRuleContext context)
        {
            CheckForFileWideVar(name, context, true);
            var fieldInfo = findVar(name);
            if (fieldInfo != null && fieldInfo.IsUnknown)
            {
                // FoxPro: name.member (/fox3) registered name as an unknown alias or variable. LOCAL name decides.
                CurrentMember?.Data.Fields?.Remove(fieldInfo.Name);
                fieldInfo = null;
            }
            if (fieldInfo == null || fieldInfo.IsFileWidePublic)
            {
                var alias = XSharpSpecialNames.LocalPrefix;
                var field = addFieldOrMemvar(name, alias, context, context.Start);
                if (field != null)
                    field.IsCreated = true;
            }
        }

        protected MemVarFieldInfo addFieldOrMemvar(string name, string prefix,
            XSharpParserRuleContext context, IToken modifier)
        {
            if (CurrentMember == null)
                return null;
            var field = CurrentMember.Data.GetField(name);
            if (field != null && field.IsUnknown)
            {
                // FoxPro: name.member (/fox3) registered name as an unknown alias or variable.
                // A later declaration (PUBLIC, PRIVATE, PARAMETERS ...) of that name decides what it is.
                CurrentMember.Data.Fields.Remove(field.Name);
                field = null;
            }
            if (field != null)
            {
                if (field.IsPublic)
                    return field;
                if (field.IsLocal && prefix == XSharpSpecialNames.LocalPrefix)
                    return null;
                ParseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_MemvarFieldWithSameName, name));
                return null;
            }
            else
            {
                var info = CurrentMember.Data.AddField(name, prefix, context);
                if (modifier != null)
                {
                    info.IsParameter = modifier.Type == XP.PARAMETERS || modifier.Type == XP.LPARAMETERS;
                    info.IsPublic = modifier.Type == XP.PUBLIC;
                }
                return info;
            }
        }
        protected string CleanVarName(string name)
        {
            if (name.EndsWith("."))
            {
                name = name.Substring(0, name.Length - 1);
            }
            return name;
        }

        public override void EnterAliasedExpr([NotNull] AliasedExprContext context)
        {
            // For expressions such as (SELF:Area)->FieldName := 1 we want to register
            // FieldName as Field to make sure that this is resolved correctly later
            base.EnterAliasedExpr(context);
            if (AliasedExprParts(context).Expr is AssignmentExpressionContext aec)
            {
                var left = aec.XsOrigin != null ? AssignmentParts(aec.XsOrigin).Left : aec.Left;
                if (left.IsIdentifier())
                {
                    addFieldOrMemvar(left.GetText(), XSharpSpecialNames.FieldPrefix, left, null);
                }
            }
        }
        public override void EnterAliasedMemvar([NotNull] AliasedMemvarContext context)
        {
            base.EnterAliasedMemvar(context);
            addFieldOrMemvar(context.VarName.GetText(), XSharpSpecialNames.MemVarPrefix, context.VarName, null);
        }

        public override void EnterMemvar([NotNull] XP.MemvarContext context)
        {
            if (CurrentMember == null || context.Parent is XP.FilewidevarContext)
            {
                return;
            }
            CurrentMember.Data.HasMemVars = true;
            var parts = MemvarParts(context);
            if (parts.T.Type == XP.MEMVAR || parts.T.Type == XP.PARAMETERS)
            {
                var name = CleanVarName(parts.Id.GetText());
                addFieldOrMemvar(name, "M", context, parts.T);
            }
            else if (parts.T.Type == XP.PUBLIC || parts.T.Type == XP.PRIVATE)
            {
                var name = parts.Id.GetText();
                AddAmpbasedMemvar(context, name, "M", amp: parts.Amp, parts.T);
            }
        }
        public override void EnterMemvardecl([NotNull] XP.MemvardeclContext context)
        {
            if (CurrentMember != null && MemvardeclParts(context).T.Type == XP.PARAMETERS)
            {
                // parameters assumes Clipper Calling Convention
                var member = CurrentMember;
                member.Data.HasClipperCallingConvention = true;
                if (member.Data.HasDeclaredParameters)
                {
                    // trigger error message by setting both
                    // that way 2 x PARAMETERS or 2x LPARAMETERS will also trigger an error
                    member.Data.HasParametersStmt = true;
                    member.Data.HasLParametersStmt = true;
                }
                else
                {
                    member.Data.HasParametersStmt = true;
                }
            }
        }

        public override void EnterFilewidevar([NotNull] XP.FilewidevarContext context)
        {
            var parts = FilewidevarParts(context);
            if (parts.Token.Type == XP.FIELD)
            {
                string alias = "";
                if (parts.Alias != null)
                    alias = parts.Alias.GetText();
                foreach (var field in parts.Names)
                {
                    var name = field.GetText();
                    if (FindFileWideMemVar(name) == null)
                    {
                        var mv = new MemVarFieldInfo(name, alias, field, filewidepublic: true);
                        AddFileWideVar(mv);
                    }
                }
            }
            else if (_options.HasOption(CompilerOption.MemVars, context, PragmaOptions))
            {
                if (parts.Token.Type == XP.PUBLIC)
                {
                    // PUBLIC
                    foreach (var memvar in parts.XVars)
                    {
                        var memvarParts = MemvarParts(memvar);
                        if (memvarParts.Amp == null)
                        {
                            var name = CleanVarName(memvarParts.Id.GetText());
                            if (FindFileWideMemVar(name) == null)
                            {
                                var mv = new MemVarFieldInfo(name, "M", memvar, filewidepublic: true)
                                {
                                    IsPublic = true
                                };
                                AddFileWideVar(mv);
                            }
                        }
                        // Code generation for initialization is done in CreateInitFunction()
                    }
                }
                else
                {
                    Debug.Assert(parts.Token.Type == XP.MEMVAR);
                    // MEMVAR
                    foreach (var memvar in parts.Names)
                    {
                        var name = CleanVarName(memvar.GetText());
                        if (FindFileWideMemVar(name) == null)
                        {
                            var mv = new MemVarFieldInfo(name, "M", memvar, filewidepublic: true)
                            {
                                IsPublic = false
                            };
                            AddFileWideVar(mv);
                        }
                    }
                }
            }
            else
            {

            }
        }
        public override void ExitFilewidevar([NotNull] XP.FilewidevarContext context)
        {
            // implemented in EnterFilewidevar
            return;
        }

        protected bool CheckForFileWideVar(string name, XSharpParserRuleContext context, bool local)
        {
            if (_fileWideVars?.Count > 0)
            {
                var filewide = FindFileWideMemVar(name);
                if (filewide != null)
                {
                    if (local)
                        _parseErrors.Add(new ParseErrorData(context, ErrorCode.WRN_FileWideMemVarName, name));
                    else
                        _parseErrors.Add(new ParseErrorData(context, ErrorCode.WRN_FileWideMemVarDuplicate, name));
                    return false;
                }
            }
            return true;
        }
        protected MemVarFieldInfo FindFileWideMemVar(string name)
        {
            MemVarFieldInfo memvar = null;
            if (_fileWideVars?.Count > 0)
            {
                name = CleanVarName(name);
                _fileWideVars.TryGetValue(name, out memvar);
            }
            return memvar;
        }
        protected MemVarFieldInfo findVar(string name)
        {

            name = CleanVarName(name);
            // First look in the FileWide Memvars
            MemVarFieldInfo memvar = null;
            if (_fileWideVars?.Count > 0)
            {
                _fileWideVars.TryGetValue(name, out memvar);
            }
            // the next is also needed when memvars are not supported, since name could be a field
            if (CurrentMember != null)
            {
                var curvar = CurrentMember.Data.GetField(name);
                if (curvar != null)
                    memvar = curvar;
            }
            return memvar;
        }
        protected MemVarFieldInfo findMemVar(string name)
        {
            MemVarFieldInfo memvar = findVar(name);
            if (memvar != null && !memvar.IsLocal)
                return memvar;
            return null;
        }

        public override void ExitMemvardeclStmt([NotNull] XP.MemvardeclStmtContext context)
        {
            context.PutUnlinked(MemvardeclPart(context).CsNode); // in the case of script LPARAMETERS this is a list
        }

        public override void ExitMemvardecl([NotNull] XP.MemvardeclContext context)
        {
            var (token, vars, end) = MemvardeclParts(context);
            context.SetSequencePoint(end);
            var stmts = _pool.Allocate<StatementSyntax>();
            switch (token.Type)
            {
                case XP.PARAMETERS:
                    int i = 0;
                    foreach (var memvar in vars)
                    {
                        var name = memvar.GetText();
                        ++i;
                        var exp = GenerateMemVarDecl(context, GenerateLiteral(name), true);
                        exp.XNode = context.LinkTarget();
                        stmts.Add(GenerateExpressionStatement(exp, context, true));

                        var val = GenerateGetClipperParam(GenerateLiteral(i), context);
                        exp = GenerateMemVarPut(context, GenerateLiteral(name), val);
                        var stmt = GenerateExpressionStatement(exp, context);
                        memvar.Put(stmt);
                        stmts.Add(stmt);
                    }
                    context.Put(MakeBlock(stmts));
                    break;
                case XP.PRIVATE:
                case XP.PUBLIC:
                    bool isprivate = token.Type == XP.PRIVATE;
                    foreach (var memvar in vars)
                    {
                        var parts = MemvarParts(memvar);
                        var varname = GetAmpBasedName(parts.Amp, parts.Id);
                        var exp = GenerateMemVarDecl(memvar, varname, isprivate);
                        exp.XNode = memvar.LinkTarget();
                        stmts.Add(GenerateExpressionStatement(exp, memvar, true));
                        var initializer = MemvarInitializer(memvar);
                        if (initializer == null && token.Type == XP.PUBLIC)
                        {
                            initializer = MakePublicInitializer(parts.Id.GetText());
                        }
                        if (initializer != null)
                        {
                            exp = GenerateMemVarPut(context, varname, initializer);
                            var stmt = GenerateExpressionStatement(exp, memvar);
                            memvar.Put(stmt);
                            stmts.Add(stmt);
                        }
                    }
                    context.Put(MakeBlock(stmts));
                    break;

                case XP.MEMVAR:
                    // handled in the Enter method
                    context.Put(GenerateEmptyStatement());
                    break;
                default:
                    Debug.Assert(false, "Unknown type in XbaseDecl", "Type = " + token.Text);
                    break;
            }
            _pool.Free(stmts);

        }

        /// <summary>The value or the array of the dimensions a memory variable is declared with, null without one.</summary>
        private ExpressionSyntax MemvarInitializer(XP.MemvarContext memvar)
        {
            var parts = MemvarParts(memvar);
            if (parts.Expression != null)
            {
                return parts.Expression.Get<ExpressionSyntax>();
            }
            if (parts.ArraySub != null)
            {
                var args = new List<ArgumentSyntax>();
                foreach (var index in parts.ArraySub.XsOrigin != null ? ArraySubParts(parts.ArraySub.XsOrigin) : parts.ArraySub._ArrayIndex)
                {
                    args.Add(MakeArgument(index.Get<ExpressionSyntax>()));
                }
                return GenerateMethodCall(XSharpQualifiedFunctionNames.ArrayNew, MakeArgumentList(args.ToArray()), true);
            }
            return null;
        }

        public override void ExitXbaseType([NotNull] XP.XbaseTypeContext context)
        {
            var token = context.XsOrigin != null ? context.XsOrigin.FirstToken : context.Token;
            TypeSyntax type;
            type = token.Type switch
            {
                XP.ARRAY => ArrayType,
                XP.BINARY => BinaryType,
                XP.CODEBLOCK => CodeblockType,
                XP.DATE => DateType,
                XP.FLOAT => FloatType,
                XP.CURRENCY => CurrencyType,
                XP.PSZ => PszType,
                XP.USUAL => UsualType,
                XP.SYMBOL => SymbolType,
                _ => null,
            };
            if (type == null)
            {
                type = NotInDialect(ObjectType, token.Text);
            }
            context.Put(type);
        }

        #endregion

        #region Helpers for Method Init and Method Axit (/vo1)
        protected ConstructorDeclarationSyntax createConstructor(
            XP.IMemberWithBodyContext context,
            SyntaxList<SyntaxToken> modifiers,
            IXParseTree atts,
            IXParseTree paramlist,
            int statementCount,
            XSharpParserRuleContext errorcontext,
            IXLowerNode chain = null,
            IXParseTree args = null
            )
        {
            var attributes = getAttributes(atts);
            var parameters = getParameters(paramlist);
            var body = processEntityBody(context);
            TypeSyntax returntype = null;
            if (chain != null && context.Data.HasClipperCallingConvention)
            {

                var chainArgs = args?.Get<ArgumentListSyntax>() ?? EmptyArgumentList();
                var chainExpr = MakeSimpleMemberAccess(
                    chain.Start.Type == XP.SELF ? GenerateSelf() : GenerateSuper(),
                    GenerateSimpleName(WellKnownMemberNames.InstanceConstructorName));
                chainExpr.XNode = chain.LinkTarget();
                body = MakeBlock(MakeList<StatementSyntax>(
                    GenerateExpressionStatement(_syntaxFactory.InvocationExpression(chainExpr, chainArgs), chain),
                    body));
                chain = null;
            }
            ImplementClipperAndPSZ(context, ref attributes, ref parameters, ref body, ref returntype);
            SyntaxToken typeId = null;
            if (context is XP.MethodContext)
            {
                var clsm = context as XP.MethodContext;
                if (clsm.ClassId != null)
                {
                    // Method Init Class Foo
                    typeId = clsm.ClassId.Get<SyntaxToken>();
                }
            }
            else if (context is XP.ConstructorContext)
            {
                var clsc = context as XP.ConstructorContext;
                if (clsc.ClassId != null)
                {
                    // Method Init Class Foo
                    typeId = clsc.ClassId.Get<SyntaxToken>();
                }
            }
            else if (context is XP.XppmethodContext clsm)
            {
                var classId = XppmethodParts(clsm).ClassId;
                if (classId != null)
                {
                    // Method Init Class Foo
                    typeId = classId.Get<SyntaxToken>();
                }
            }

            if (typeId == null)
            {
                typeId = getParentId(context as XSharpParserRuleContext);
            }
            if (typeId == null)
            {
                return null;
            }
            return _syntaxFactory.ConstructorDeclaration(
                attributeLists: attributes,
                modifiers: modifiers,
                identifier: typeId,
                parameterList: parameters,
                initializer: createInitializer(chain, args),
                body: body,
                expressionBody: null,
                semicolonToken: (statementCount > 0) ? null :
                SyntaxFactory.SemicolonToken);

        }

        protected DestructorDeclarationSyntax createDestructor(
            XP.IMemberWithBodyContext context,
            SyntaxList<SyntaxToken> modifiers,
            IXParseTree atts,
            IXParseTree stmtblock,
            XSharpParserRuleContext errorcontext,
            bool isInInterface = false,
            IList<object> localFunctions = null)
        {
            // this is not caught in the ParserErrorAnalysis because this is an Axit method
            // no return statement needed in DESTRUCTOR
            // body = AddMissingReturnStatement(body, context.StmtBlk, null);
            SyntaxToken parentId = null;
            if (context is XP.MethodContext)
            {
                var clsm = context as XP.MethodContext;
                if (clsm.ClassId != null)
                {
                    // Method Axit Class Foo
                    parentId = clsm.ClassId.Get<SyntaxToken>();
                }
            }
            if (parentId == null)
            {
                parentId = getParentId(context as XSharpParserRuleContext);
            }
            if (parentId == null)
                return null;
            var body = processEntityBody(context);

            return _syntaxFactory.DestructorDeclaration(
                attributeLists: getAttributes(atts),
                modifiers: modifiers,
                tildeToken: SyntaxFactory.MakeToken(SyntaxKind.TildeToken),
                identifier: parentId,
                parameterList: EmptyParameterList(),
                body: body,
                expressionBody: null,
                semicolonToken: (stmtblock != null) ? null : SyntaxFactory.SemicolonToken);
        }

        #endregion

        #region Helpers
        protected override TypeSyntax _getParameterType(IXParseTree datatype, IXLowerNode parameter)
        {
            TypeSyntax type = datatype?.Get<TypeSyntax>();
            if (type == null)
            {
                if (!HasOptionAt(CompilerOption.UntypedAllowed, parameter))
                    type = _getMissingType();
                else if (CurrentMember != null && CurrentMember.Data.HasTypedParameter)
                    type = UsualType;
                else
                    type = _getMissingType();
            }
            return type;
        }

        protected override TypeSyntax DefaultType()
        {
            return UsualType;
        }

        protected override TypeSyntax _getMissingType()
        {
            TypeSyntax varType;
            if (_options.HasOption(CompilerOption.UntypedAllowed, (XSharpParserRuleContext)CurrentEntity, PragmaOptions))
                varType = UsualType;
            else
                varType = MissingType();
            return varType;
        }

        public override ConstructorDeclarationSyntax GenerateDefaultCtor(SyntaxToken id, XSharpParserRuleContext classctx,
            SyntaxListBuilder<UsingDirectiveSyntax> usingslist, List<XSharpLanguageParser.PartialPropertyElement> elements)
        {
            ParameterListSyntax pars = GetClipperParameters();

            var arg = MakeArgument(GenerateSimpleName(XSharpSpecialNames.ClipperArgs));
            ArgumentListSyntax args = MakeArgumentList(arg);

            // add using statements
            if (elements != null)
            {
                foreach (var element in elements)
                {
                    foreach (var u in element.Usings)
                    {
                        var green = u.Green as UsingDirectiveSyntax;
                        this.AddUsingWhenMissing(usingslist, green);
                    }
                }
            }

            var chain = _syntaxFactory.ConstructorInitializer(SyntaxKind.BaseConstructorInitializer,
                                                                SyntaxFactory.MakeToken(SyntaxKind.ColonToken),
                                                                SyntaxFactory.MakeToken(SyntaxKind.BaseKeyword),
                                                                args
                                                                );
            var stmts = new List<StatementSyntax>();
            var body = MakeBlock(stmts);
            SyntaxListBuilder<AttributeListSyntax> attributeLists = _pool.Allocate<AttributeListSyntax>();
            GenerateAttributeList(attributeLists, SystemQualifiedNames.CompilerGenerated);
            attributeLists.Add(MakeClipperCallingConventionAttribute(new List<ExpressionSyntax>()));
            var mods = TokenList(SyntaxKind.PublicKeyword);
            var ctor = _syntaxFactory.ConstructorDeclaration(attributeLists, mods, id, pars, chain, body, null, null);
            ctor.XGenerated = true;
            _pool.Free(attributeLists);
            ctor.XNode = classctx.LinkTarget();
            return ctor;
        }

        #endregion

        #region Listener Methods
        public override void ExitClass_([NotNull] XP.Class_Context context)
        {
            base.ExitClass_(context);
            var csNode = context.Get<CSharpSyntaxNode>();
            ClassDeclarationSyntax classdecl;
            if (csNode is ClassDeclarationSyntax)
                classdecl = csNode as ClassDeclarationSyntax;
            else if (csNode is NamespaceDeclarationSyntax)
            {
                var ns = csNode as NamespaceDeclarationSyntax;
                classdecl = ns.Members[0] as ClassDeclarationSyntax;
            }
            else
            {
                return;
            }
            var members = classdecl.Members;
            // No need to create an instance constructor for a static class
            if (!classdecl.IsStatic())
            {
                context.TypeData.HasInstanceCtor = false;
                foreach (var m in members)
                {
                    if (m is ConstructorDeclarationSyntax cds && !cds.IsStatic())
                    {
                        context.TypeData.HasInstanceCtor = true;
                        break;
                    }
                }
                classdecl = GenerateDefaultClipperCtor(classdecl, context);
            }
        }

        protected ClassDeclarationSyntax GenerateDefaultClipperCtor(ClassDeclarationSyntax classdecl, XP.ITypeContext context)
        {
            if (!context.TypeData.Partial && !context.TypeData.HasInstanceCtor &&
                _options.HasOption(CompilerOption.DefaultClipperConstructors, (XSharpParserRuleContext)context, PragmaOptions))
            {
                var hasComImport = false;
                foreach (var attlist in classdecl.AttributeLists)
                {
                    for (int iAtt = 0; iAtt < attlist.Attributes.Count && !hasComImport; iAtt++)
                    {
                        var att = attlist.Attributes[iAtt];
                        if (XSharpString.Compare(att.Name.ToString(), "ComImport") == 0)
                        {
                            hasComImport = true;
                        }
                    }
                }
                //
                // generate new class constructor
                //
                if (!hasComImport)
                {
                    var ctor = GenerateDefaultCtor(classdecl.Identifier, (XSharpParserRuleContext)context, default, null);
                    var newmembers = _pool.Allocate<MemberDeclarationSyntax>();
                    newmembers.AddRange(classdecl.Members);
                    if (ctor != null)
                    {
                        newmembers.Add(ctor);
                    }
                    classdecl = classdecl.Update(
                        classdecl.AttributeLists,
                        classdecl.Modifiers,
                        classdecl.Keyword,
                        classdecl.Identifier,
                        classdecl.TypeParameterList,
                        classdecl.ParameterList,
                        classdecl.BaseList,
                        classdecl.ConstraintClauses,
                        classdecl.OpenBraceToken,
                        newmembers,
                        classdecl.CloseBraceToken,
                        classdecl.SemicolonToken);
                    _pool.Free(newmembers);
                    context.Put(classdecl);
                    context.TypeData.HasInstanceCtor = true;
                }
            }
            return classdecl;
        }

        public override void ExitConstructor([NotNull] XP.ConstructorContext context)
        {
            var parts = context.XsOrigin != null ? ConstructorParts(context.XsOrigin) : MemberParts.Of(context);
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility();
            if (mods.Any((int)SyntaxKind.StaticKeyword))
            {
                context.Data.HasClipperCallingConvention = false;
            }
            var ctor = createConstructor(context, mods, parts.Attributes, parts.ParamList, parts.StatementCount, context,
                parts.Chain, parts.ChainArgList);
            if (ctor != null)
            {
                context.Put(ctor);
            }
            else
            {
                context.StmtBlk = null;
            }
            return;
        }

        public override void ExitDestructor([NotNull] XP.DestructorContext context)
        {
            var parts = context.XsOrigin != null ? DestructorParts(context.XsOrigin) : MemberParts.Of(context);
            var modifiers = parts.Modifiers?.GetList<SyntaxToken>() ?? default;
            var dtor = createDestructor(context, modifiers,
                parts.Attributes, parts.StmtBlk, context, context.isInInterface(), context.LocalFunctions);
            if (dtor != null)
            {
                context.Put(dtor);
            }
            else
            {
                base.ExitDestructor(context);
            }
            return;
        }

        public override void ExitCallingconvention([NotNull] XP.CallingconventionContext context)
        {
            if (CurrentMember != null)
            {
                var convention = context.XsOrigin != null ? CallingConventionToken(context.XsOrigin) : context.Convention;
                if (convention.Type == XP.CLIPPER && context.Parent == CurrentEntity)
                {
                    CurrentMember.Data.HasClipperCallingConvention = true;
                }
            }
            base.ExitCallingconvention(context);
        }

        public override void ExitMethod([NotNull] XP.MethodContext context)
        {
            if (context.Data.IsInitAxit)
            {
                var parts = context.XsOrigin != null ? MethodParts(context.XsOrigin) : MemberParts.Of(context);
                var idName = parts.Name;
                if (XSharpString.Equals(idName, XSharpIntrinsicNames.InitMethod))
                {
                    // Convert method to constructor
                    var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? MakeList<SyntaxToken>(SyntaxFactory.MakeToken(SyntaxKind.PublicKeyword));
                    var ctor = createConstructor(context,
                        mods, parts.Attributes, parts.ParamList, parts.StatementCount, context, null, null);
                    if (ctor != null)
                    {
                        if (!context.isInClass() && parts.ClassId != null)
                        {
                            var cls = GenerateClassWrapper(parts.ClassId.Get<SyntaxToken>(), ctor);
                            context.Put(cls);
                        }
                        else
                        {
                            context.Put(ctor);
                        }
                    }
                    else
                    {
                        context.StmtBlk = null;
                    }
                    return;
                }
                else if (XSharpString.Equals(idName, XSharpIntrinsicNames.AxitMethod))
                {
                    // Convert method to destructor
                    var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? default;
                    var dtor = createDestructor(context,
                        mods, parts.Attributes, parts.StmtBlk, context, false, context.LocalFunctions);
                    if (dtor != null)
                    {
                        if (!context.isInClass() && parts.ClassId != null)
                        {
                            var cls = GenerateClassWrapper(parts.ClassId.Get<SyntaxToken>(), dtor);
                            context.Put(cls);
                        }
                        else
                        {
                            context.Put(dtor);
                        }
                    }
                    else
                    {
                        context.StmtBlk = null;
                    }
                    return;
                }
            }
            base.ExitMethod(context);
        }

        protected override void PutBinaryExpression(XP.BinaryExpressionContext context, XP.ExpressionContext left, IToken op, IToken gt,
            XP.ExpressionContext right)
        {
            if (op.Type == XP.SUBSTR)
            {
                string method = XSharpQualifiedFunctionNames.InStr;
                var argLeft = left.Get<ExpressionSyntax>();
                var argRight = right.Get<ExpressionSyntax>();
                var args = MakeArgumentList(MakeArgument(argLeft), MakeArgument(argRight));
                var expr = GenerateMethodCall(method, args, true);
                context.Put(expr);

                return;
            }
            else if (op.Type == XP.DIV && _options.HasOption(CompilerOption.ClipperIntegerDivisions, context, PragmaOptions))
            {
                var lhs = MakeCastTo(FloatType, left.Get<ExpressionSyntax>(), true);
                var rhs = MakeCastTo(FloatType, right.Get<ExpressionSyntax>(), true);
                context.Put(_syntaxFactory.BinaryExpression(
                    op.ExpressionKindBinaryOp(),
                    lhs,
                    op.SyntaxOp(),
                    rhs));
                return;
            }
            base.PutBinaryExpression(context, left, op, gt, right);
        }

        public override void ExitIntrinsicExpression([NotNull] XP.IntrinsicExpressionContext context)
        {
            // _And , _OR, _XOR, _NOT should be unchecked to be VO/Vulcan compatible
            base.ExitIntrinsicExpression(context);
            var expr = MakeChecked(context.Get<ExpressionSyntax>(), false);
            expr.XGenerated = true;
            context.Put(expr);
        }
        public override void ExitJumpStmt([NotNull] XP.JumpStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerJump(context.XsNode);
                return;
            }
            if (context.Key.Type == XP.BREAK)
            {
                ArgumentListSyntax args;
                context.SetSequencePoint(context.end);
                if (context.Expr != null)
                    args = MakeArgumentList(MakeArgument(context.Expr.Get<ExpressionSyntax>()));
                else
                    args = MakeArgumentList(MakeArgument(GenerateNIL()));
                var expr = CreateObject(GenerateQualifiedName(_wrappedExceptionType), args);
                context.Put(_syntaxFactory.ThrowStatement(attributeLists: default,
                    SyntaxFactory.MakeToken(SyntaxKind.ThrowKeyword),
                    expr,
                        SyntaxFactory.SemicolonToken));
            }
            else
            {
                base.ExitJumpStmt(context);
            }
        }

        public override void ExitQoutStmt([NotNull] XP.QoutStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerQout(context.XsNode);
                return;
            }
            // Simply generate call to Functions.QOut or QQOut
            // and pass list of expressions as argument
            ArgumentSyntax arg;
            string methodName;
            context.SetSequencePoint(context.end);
            if (context.Q.Type == XP.QQMARK)
                methodName = XSharpQualifiedFunctionNames.QQout;
            else
                methodName = XSharpQualifiedFunctionNames.Qout;
            ArgumentListSyntax args;
            if (context._Exprs != null && context._Exprs.Count > 0)
            {
                var al = new List<ArgumentSyntax>();
                foreach (var eCtx in context._Exprs)
                {
                    arg = MakeArgument(eCtx.Get<ExpressionSyntax>());
                    al.Add(arg);
                }
                args = MakeArgumentList(al.ToArray());
            }
            else
            {
                args = EmptyArgumentList();
            }
            var call = GenerateMethodCall(methodName, args, true);
            context.Put(GenerateExpressionStatement(call, context));
            return;
        }

        public override void ExitAccessMember([NotNull] XP.AccessMemberContext context)
        {
            base.ExitAccessMember(context);
        }

        // FoxPro: m.x names the variable x, also when x is a parameter.
        // Without this an assignment m.x = value would not be copied back to a parameter passed by reference.
        private MemVarFieldInfo GetParamField(string name)
        {
            var info = CurrentMember.Data.GetField(name);
            if (info == null && _options.Dialect == XSharpDialect.FoxPro && name.Length > 2 && (name[0] == 'm' || name[0] == 'M') && name[1] == '.')
            {
                info = CurrentMember.Data.GetField(name.Substring(2));
            }
            return info;
        }

        public override void ExitDoStmt([NotNull] XP.DoStmtContext context)
        {
            base.ExitDoStmt(context);
            // DO .. WITH passes variables by reference, so the called procedure may change them.
            // When such a variable is a parameter of the current function then it must be copied back to our caller.
            if (CurrentMember != null && context.ArgList != null)
            {
                foreach (var arg in context.ArgList._Args)
                {
                    if (arg.Expr != null && arg.Expr.Get<ExpressionSyntax>() is IdentifierNameSyntax)
                    {
                        RegisterParamAssign(arg.Expr.GetText());
                    }
                }
            }
        }
        protected void RegisterParamAssign(string name)
        {
            if (CurrentMember != null)
            {
                var info = GetParamField(name);
                if (info != null && info.IsParameter)
                {
                    CurrentMember.Data.ParameterAssign = true;
                    info.IsWritten = true;
                }
            }
        }
        protected void RegisterParamAccess(string name)
        {
            if (CurrentMember != null)
            {
                var info = GetParamField(name);
                if (info != null && info.IsParameter)
                {
                    CurrentMember.Data.ParameterAccess = true;
                    info.IsWritten = true;
                }
            }
        }

        protected override void PutPrefixExpression(XP.PrefixExpressionContext context, IToken op, XP.ExpressionContext operand)
        {
            ExpressionSyntax expr = operand.Get<ExpressionSyntax>();
            if (expr is IdentifierNameSyntax ins)
            {
                // if Left is a Clipper parameter then set the flag on the current entity
                if (CurrentEntity != null && (op.Type == XP.INC || op.Type == XP.DEC))
                {
                    RegisterParamAssign(ins.Identifier.Text);
                }
                base.PutPrefixExpression(context, op, operand);
                return;
            }

            var Op = op;
            // Check to see if the expression is a aliased field in the form of (nArea)->FIELD
            var fieldNode = getAliasedSubNode<XP.AliasedFieldContext>(operand);
            var fieldNodeLate = getAliasedSubNode<XP.AliasedFieldLateContext>(operand);

            if (fieldNode != null || fieldNodeLate != null)
            {
                // prefix on an aliased field
                ExpressionSyntax area;
                ExpressionSyntax field;
                if (fieldNode != null)
                {
                    // we only get here for the Area variant.
                    var parts = AliasedFieldParts(fieldNode);
                    area = parts.Area.Get<ExpressionSyntax>();
                    field = GenerateLiteral(parts.Field.GetText());
                }
                else
                {
                    area = LateFieldArea(fieldNodeLate);
                    field = AliasedFieldLateParts(fieldNodeLate).Field.Get<ExpressionSyntax>();
                }
                expr = GenerateAliasedFieldGet(context, fieldNodeLate, area, field);
                switch (Op.Type)
                {
                    case XSharpLexer.INC:
                        expr = GenerateAddOne(expr);
                        expr = GenerateAliasedFieldSet(context, fieldNodeLate, area, field, expr);
                        context.Put(expr);
                        return;
                    case XSharpLexer.DEC:
                        expr = GenerateSubtractOne(expr);
                        expr = GenerateAliasedFieldSet(context, fieldNodeLate, area, field, expr);
                        context.Put(expr);
                        return;
                    case XSharpLexer.TILDE:
                    case XSharpLexer.PLUS:
                    case XSharpLexer.MINUS:
                    case XSharpLexer.ADDROF:
                        // these all are normal operators and do not change the field
                        break;
                }
            }
            base.PutPrefixExpression(context, op, operand);
        }

        protected override void PutPostfixExpression(XP.PostfixExpressionContext context, XP.ExpressionContext operand, IToken op)
        {
            ExpressionSyntax expr = operand.Get<ExpressionSyntax>();
            //
            if (expr is IdentifierNameSyntax ins)
            {
                // if Left is a Clipper parameter then set the flag on the current entity
                if (CurrentEntity != null && (op.Type == XP.INC || op.Type == XP.DEC))
                {
                    RegisterParamAssign(ins.Identifier.Text);
                }
                base.PutPostfixExpression(context, operand, op);
                return;
            }
            var Op = op;
            var fieldNode = getAliasedSubNode<XP.AliasedFieldContext>(operand);
            var fieldNodeLate = getAliasedSubNode<XP.AliasedFieldLateContext>(operand);
            if (fieldNode != null || fieldNodeLate != null)
            {
                // postfix on an aliased field
                // but not of the simple alias->fieldName type
                ExpressionSyntax area;
                ExpressionSyntax field;
                if (fieldNode != null)
                {
                    // we only get here when the Alias is null and Area is set
                    var parts = AliasedFieldParts(fieldNode);
                    area = parts.Area.Get<ExpressionSyntax>();
                    field = GenerateLiteral(parts.Field.GetText());
                }
                else
                {
                    area = LateFieldArea(fieldNodeLate);
                    field = AliasedFieldLateParts(fieldNodeLate).Field.Get<ExpressionSyntax>();
                }
                expr = GenerateAliasedFieldGet(context, fieldNodeLate, area, field);
                if (Op.Type == XSharpLexer.INC)
                    expr = GenerateAddOne(expr);
                else
                    expr = GenerateSubtractOne(expr);
                expr = GenerateAliasedFieldSet(context, fieldNodeLate, area, field, expr);
                context.Put(expr);
                return;

            }
            base.PutPostfixExpression(context, operand, op);
        }

        /// <summary>The alias of ALIAS->&amp;FIELD, null for _FIELD->&amp;FIELD (the current workarea) and (AREA)->&amp;FIELD.</summary>
        private static string LateFieldAlias(XP.AliasedFieldLateContext context)
        {
            // compared by text: behind a comma _FIELD is no keyword (see MemVarFieldInfo)
            var alias = AliasedFieldLateParts(context).Alias?.GetText();
            return alias?.ToUpperInvariant() is "FIELD" or "_FIELD" ? null : alias;
        }

        /// <summary>The workarea of ALIAS->&amp;FIELD or (AREA)->&amp;FIELD, null for _FIELD->&amp;FIELD.</summary>
        private ExpressionSyntax LateFieldArea(XP.AliasedFieldLateContext context)
        {
            var area = AliasedFieldLateParts(context).Area;
            if (area != null)
                return area.Get<ExpressionSyntax>();
            var alias = LateFieldAlias(context);
            return alias != null ? GenerateLiteral(alias) : null;
        }

        /// <summary>Reads a field with its workarea; <paramref name="late"/> is the ->&amp; form, null for the form with a field name.</summary>
        private ExpressionSyntax GenerateAliasedFieldGet(XSharpParserRuleContext context, XP.AliasedFieldLateContext late, ExpressionSyntax area, ExpressionSyntax field)
            => late == null || AliasedFieldLateParts(late).Area != null ? GenerateFieldGetWa(context, area, field) : GenerateFieldGet(context, LateFieldAlias(late), field);

        /// <summary>The assignment for <see cref="GenerateAliasedFieldGet"/>.</summary>
        private ExpressionSyntax GenerateAliasedFieldSet(XSharpParserRuleContext context, XP.AliasedFieldLateContext late, ExpressionSyntax area, ExpressionSyntax field, ExpressionSyntax value)
        {
            // M->&name is a memvar, as in GenerateFieldGet
            if (late != null && AliasedFieldLateParts(late).Area == null && LateFieldAlias(late)?.ToUpperInvariant() == "M")
                return GenerateMemVarPut(context, field, value);
            return GenerateFieldSetWa(context, area, field, value);
        }

        private T getAliasedSubNode<T>(XSharpParserRuleContext xnode) where T : XSharpParserRuleContext
        {
            if (xnode is XP.PrimaryExpressionContext)
            {
                if (xnode.GetChild(0) is XP.AliasedExpressionContext aexp)
                {
                    if (aexp.GetChild(0) is T subnode)
                    {
                        return subnode;
                    }
                }
            }
            return null;
        }

        protected ExpressionSyntax getMacroNameExpression(XP.IdentifierNameContext nameContext)
        {
            string name = nameContext.GetText();
            int pos = name.IndexOf('.');
            if (pos == -1)
            {
                return nameContext.Get<IdentifierNameSyntax>();
            }
            var baseName = name.Substring(0, pos);
            var addition = name.Substring(pos + 1);
            MemVarFieldInfo fieldInfo = findMemVar(baseName);
            ExpressionSyntax lhs;
            if (fieldInfo != null)
            {
                lhs = MakeMemVarField(fieldInfo);
            }
            else
            {
                lhs = SyntaxFactory.IdentifierName(SyntaxFactory.Identifier(baseName));
            }
            // & var..Method() is also allowed.
            if (string.IsNullOrEmpty(addition))
            {
                return lhs;
            }
            var rhs = GenerateLiteral(addition);
            var expr = _syntaxFactory.BinaryExpression(SyntaxKind.AddExpression,
                lhs, SyntaxFactory.MakeToken(SyntaxKind.PlusToken), rhs);
            return expr;
        }

        protected override void PutAssignmentExpression(XP.AssignmentExpressionContext context, XP.ExpressionContext leftContext, IToken assignOp,
            XP.ExpressionContext rightContext)
        {
            // when /vo12 is used then for the types .ASSIGN_DIV add conversion for the LHS and RHS to Double
            // Check for Field or MemVar assignments
            ExpressionSyntax left = leftContext.Get<ExpressionSyntax>();
            XP.MacroNameContext macro = null;

            if (leftContext is XP.PrimaryExpressionContext pe1 && pe1.Expr is XP.MacroNameContext mnc)
            {
                macro = mnc;
            }
            // if Left is a Clipper parameter then set the flag on the current entity
            else if (CurrentEntity != null && left is IdentifierNameSyntax ins)
            {
                RegisterParamAssign(ins.Identifier.Text);
            }
            // Aliased fields and fields and memvars that were resolved are all stored as IdentifierNameSyntax
            if (left is IdentifierNameSyntax && !(context.Parent is XP.AliasedExprContext))
            {
                base.PutAssignmentExpression(context, leftContext, assignOp, rightContext);
                return;
            }

            ExpressionSyntax right = rightContext.Get<ExpressionSyntax>();
            var op = assignOp.ComplexToSimpleBinaryOp();
            var token = assignOp.ComplexToSimpleToken();
            if (assignOp.Type != XP.ASSIGN_OP && op == SyntaxKind.EmptyStatement)
            {
                var expr = GenerateLiteral(0);
                expr = NotInDialect(expr, "Complex operation: " + assignOp.Text);
                context.Put(expr);
                return;
            }

            if (macro != null && _options.HasOption(CompilerOption.MemVars, context, PragmaOptions))
            {
                ExpressionSyntax expr;
                var id = MacroNamePart(macro).Get<IdentifierNameSyntax>();
                if (assignOp.Type == XP.ASSIGN_OP)
                {
                    expr = GenerateMemVarPut(context, getMacroNameExpression(MacroNamePart(macro)), right);
                }
                else
                {
                    // left is already a MemVarGet
                    expr = _syntaxFactory.BinaryExpression(op, left, token, right);
                    expr = GenerateMemVarPut(context, id, expr);
                }
                context.Put(expr);
                return;
            }
            // check to see if LHS is ALIAS->FIELD or ALIAS->&FIELD

            if (leftContext.IsAliasedExpression())
            {
                var fieldNode = getAliasedSubNode<XP.AliasedFieldContext>(leftContext);
                var fieldNodeLate = getAliasedSubNode<XP.AliasedFieldLateContext>(leftContext);
                if (fieldNode != null || fieldNodeLate != null)
                {
                    // for fieldNode we only get here when the Area is set. Simple CUSTOMER->LASTNAME expressions are converted to an identifier
                    // for FieldNodeLate we always get here

                    ExpressionSyntax expr;
                    ExpressionSyntax field;
                    ExpressionSyntax area;
                    if (fieldNode != null)
                    {
                        var parts = AliasedFieldParts(fieldNode);
                        field = GenerateLiteral(parts.Field.GetText());
                        if (parts.Area != null)
                            area = parts.Area.Get<ExpressionSyntax>();
                        else
                            area = GenerateLiteral(parts.Alias.GetText());
                    }
                    else // fieldNodeLate
                    {
                        // the name of the field is the value of the expression
                        field = AliasedFieldLateParts(fieldNodeLate).Field.Get<ExpressionSyntax>();
                        area = LateFieldArea(fieldNodeLate);
                    }
                    expr = assignOp.Type == XP.ASSIGN_OP ? right : _syntaxFactory.BinaryExpression(op, left, token, right);
                    expr = GenerateAliasedFieldSet(context, fieldNodeLate, area, field, expr);
                    context.Put(expr);
                    return;
                }
                // Handle (SomeExpression)->FieldName := value
                if (left is IdentifierNameSyntax && context.Parent is XP.AliasedExprContext)
                {
                    string name = left.XNode.GetText();
                    MemVarFieldInfo fieldInfo = findMemVar(name);
                    ExpressionSyntax field;
                    if (fieldInfo != null)
                    {
                        field = MakeMemVarField(fieldInfo);
                    }
                    else
                    {
                        fieldInfo = new MemVarFieldInfo(name, "", leftContext, filewidepublic: false);
                        field = MakeMemVarField(fieldInfo);
                    }
                    leftContext.Put(field);
                }
                if (left.XNode.ContextOf() is XP.AccessMemberLateContext)
                {
                    var mcall = left as InvocationExpressionSyntax;
                    var obj = mcall.ArgumentList.Arguments[0].Expression;
                    var varName = mcall.ArgumentList.Arguments[1].Expression;
                    string putMethod = XSharpQualifiedFunctionNames.IVarPut;
                    if (assignOp.Type == XP.ASSIGN_OP)
                    {

                        var args = MakeArgumentList(MakeArgument(obj), MakeArgument(varName), MakeArgument(right));
                        var ivarput = GenerateMethodCall(putMethod, args, true);
                        context.Put(ivarput);
                    }
                    else
                    {
                        string getMethod = XSharpQualifiedFunctionNames.IVarGet;
                        var args = MakeArgumentList(MakeArgument(obj), MakeArgument(varName));
                        left = GenerateMethodCall(getMethod, args, true);
                        right = _syntaxFactory.BinaryExpression(op, left, token, right);
                        args = MakeArgumentList(MakeArgument(obj), MakeArgument(varName), MakeArgument(right));
                        var ivarput = GenerateMethodCall(putMethod, args, true);
                        context.Put(ivarput);
                    }
                    return;
                }
            }
            base.PutAssignmentExpression(context, leftContext, assignOp, rightContext);
        }

        public override void ExitSizeOfExpression([NotNull] XP.SizeOfExpressionContext context)
        {
            // cast result of sizeof to DWORD to be compatible
            base.ExitSizeOfExpression(context);
            var expr = context.Get<ExpressionSyntax>();
            expr = MakeCastTo(_syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.UIntKeyword)), expr);
            expr.XGenerated = true;
            context.Put(expr);
        }

        #endregion

        #region Error Handling
        public override void ExitSeqStmt([NotNull] XP.SeqStmtContext context)
        {
            // This generates 2 try statements:
            // 1) an inner try that controls the calls to CompilerServices.EnterBeginSequence();
            //    and CompilerServices.ExitBeginSequence();
            // 2) an outer try that has the try - catch - finally from the seq statement itself

            // If the compiler option vo17 is enabled then the runtime functions _SequenceRecover and _SequenceError
            // will be called to handle the sequence statements without RECOVER (_SequenceRecover) and to handle
            // "real" exceptions inside a BEGIN SEQUENCE (_SequenceError)
            // without this option the behavior is like the behavior of Vulcan
            //

            if (context.XsOrigin != null)
            {
                LowerSeq(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.end);
            var stmts = _pool.Allocate<StatementSyntax>();
            var call = GenerateMethodCall(XSharpQualifiedFunctionNames.EnterSequence, true);
            stmts.Add(GenerateExpressionStatement(call, context, true));
            stmts.Add(MakeBlock(context.StmtBlk.Get<BlockSyntax>()));
            var tryBlock = MakeBlock(stmts);
            stmts.Clear();
            call = GenerateMethodCall(XSharpQualifiedFunctionNames.ExitSequence, true);
            stmts.Add(GenerateExpressionStatement(call, context, true));
            if (context.FinBlock != null && context.F != null)
            {
                context.FinBlock.Start = context.F;
            }
            var innerTry = _syntaxFactory.TryStatement(
                attributeLists: default,
                SyntaxFactory.MakeToken(SyntaxKind.TryKeyword),
                 tryBlock,
                 catches: default,
                 _syntaxFactory.FinallyClause(SyntaxFactory.MakeToken(SyntaxKind.FinallyKeyword),
                     MakeBlock(stmts)));
            stmts.Clear();
            stmts.Add(innerTry);
            tryBlock = MakeBlock(stmts);
            stmts.Clear();
            CatchClauseSyntax catchClause;
            FinallyClauseSyntax finallyClause = null;
            if (context.RecoverBlock != null)
            {
                catchClause = context.RecoverBlock.Get<CatchClauseSyntax>();
            }
            else
            {
                // generate a default catch block
                // the code inside generateRecoverBlock
                // also takes care of compiler option /vo17
                var emptyStmt = GenerateEmptyStatement();
                catchClause = generateRecoverBlock(context, MakeBlock(emptyStmt), null);
            }
            if (context.FinBlock != null)
            {
                finallyClause = _syntaxFactory.FinallyClause(
                 SyntaxFactory.MakeToken(SyntaxKind.FinallyKeyword),
                 context.FinBlock.Get<BlockSyntax>());
            }
            StatementSyntax outerTry = _syntaxFactory.TryStatement(
                  attributeLists: default,
                  SyntaxFactory.MakeToken(SyntaxKind.TryKeyword),
                  tryBlock,
                  catchClause,
                  finallyClause);
            context.Put(outerTry);
            _pool.Free(stmts);
        }

        /// <summary>
        /// The catch clause of a RECOVER block: <paramref name="context"/> is the statement or the block (context or side object),
        /// <paramref name="Id"/> the variable of RECOVER USING (null when absent).
        /// </summary>
        public CatchClauseSyntax generateRecoverBlock(IXLowerNode context, BlockSyntax block, IXParseTree Id)
        {
            var stmts = _pool.Allocate<StatementSyntax>();
            var name = XSharpSpecialNames.RecoverVarName + "_" + context.Position.ToString();
            var catchVar = SyntaxFactory.Identifier(name);

            var objName = GenerateSimpleName(name);

            var condition1 = _syntaxFactory.BinaryExpression(SyntaxKind.IsExpression, objName,
                  SyntaxFactory.MakeToken(SyntaxKind.IsKeyword), GenerateQualifiedName(_wrappedExceptionType));

            var unwrapException = MakeSimpleMemberAccess(MakeCastTo(GenerateQualifiedName(_wrappedExceptionType), objName),
                            GenerateSimpleName("Value"));

            var callRtError = GenerateMethodCall(ReservedNames.SequenceError, MakeArgumentList(MakeArgument(objName)), true);
            var callRecover = GenerateMethodCall(ReservedNames.SequenceRecover, MakeArgumentList(MakeArgument(unwrapException)), true);

            var wrapRaw = GenerateMethodCall(
                        XSharpQualifiedFunctionNames.WrapException,
                        MakeArgumentList(MakeArgument(objName)), true);

            if (Id != null)
            {
                // The recover block has source code:
                //RECOVER USING uValue
                //  statements
                //
                // and gets converted to
                //
                // Catch obj as Exception                                                  // objName
                // if obj is VulcanWrappedException                                        // condition 1
                //   uValue := ((VulcanWrappedException) obj).Value                        // assign 1
                //
                // else if obj is Error                                                    // condition 2
                //   uValue :=  obj1                                                       // assign 2
                //
                // else                                                                    // else it is always an exception
                //   // wraps Exception in Vulcan.Error Object                             // Always true unless obj = NULL
                //
                //   uValue := (USUAL)  Error._WrapRawException(obj1))                     // assign 3
                // when /vo17 is enabled then this line will become
                //   uValue := _SequenceError(obj)
                //
                // endif
                // statements
                var idName = GenerateSimpleName(Id.GetText());
                idName.XNode = Id.LinkTarget();

                var condition2 = _syntaxFactory.BinaryExpression(SyntaxKind.IsExpression, objName,
                    SyntaxFactory.MakeToken(SyntaxKind.IsKeyword), GenerateQualifiedName(_errorType));

                var assign1 = MakeSimpleAssignment(idName, unwrapException);
                assign1.XGenerated = true;

                var assignstmt1 = GenerateExpressionStatement(assign1, context, true);
                assignstmt1.XGenerated = true;

                var assign2 = MakeSimpleAssignment(idName, objName);
                assign2.XGenerated = true;
                var assignstmt2 = GenerateExpressionStatement(assign2, context, true);
                assignstmt2.XGenerated = true;

                ExpressionSyntax assign3;
                if (HasOptionAt(CompilerOption.CompatibleBeginSequence, context))
                {
                    assign3 = MakeSimpleAssignment(idName, callRtError);
                }
                else
                {
                    assign3 = MakeSimpleAssignment(idName, MakeCastTo(UsualType, wrapRaw));
                }
                assign3.XGenerated = true;
                var assignstmt3 = GenerateExpressionStatement(assign3, context, true);
                assignstmt3.XGenerated = true;

                // else block that calls _SequenceError  or assigns the Exception to uValue
                var elseClause = GenerateElseClause(assignstmt3);

                // if 2
                var ifstmt = GenerateIfStatement(condition2, assignstmt2, elseClause);
                ifstmt.XGenerated = true;
                // if 2 is assigned to the else block of if 1
                elseClause = GenerateElseClause(ifstmt);
                // if 1
                ifstmt = GenerateIfStatement(condition1, assignstmt1, elseClause);
                ifstmt.XGenerated = true;
                stmts.Add(ifstmt);
            }
            else if (HasOptionAt(CompilerOption.CompatibleBeginSequence, context))
            {
                // A block with just RECOVER
                // will have the following contents
                // when /vo17 is enabled
                // Catch obj as Exception                                       // objName
                // if obj is WrappedException                                   // condition 1
                //   _SequenceRecover(((VulcanWrappedException) obj).Value)     // exprstmt 1
                //
                // else                                                         // else always an exception
                //   _SequenceError(obj)                                        // exprstmt 3
                //
                // endif
                var exprstmt3 = GenerateExpressionStatement(callRtError, context, true);
                var elseclause = GenerateElseClause(exprstmt3);
                var exprstmt1 = GenerateExpressionStatement(callRecover, context, true);

                var ifstmt = GenerateIfStatement(condition1, exprstmt1, elseclause);
                stmts.Add(ifstmt);
            }
            else
            {
                // without /vo17 the block will be empty
            }
            stmts.Add(block);
            var catchClause = _syntaxFactory.CatchClause(
                SyntaxFactory.MakeToken(SyntaxKind.CatchKeyword),
                _syntaxFactory.CatchDeclaration(
                    SyntaxFactory.OpenParenToken,
                    GenerateQualifiedName(SystemQualifiedNames.Exception),
                    catchVar,
                    SyntaxFactory.CloseParenToken),
                    null,
                    MakeBlock(stmts));

            _pool.Free(stmts);
            return catchClause;
        }

        public override void ExitRecoverBlock([NotNull] XP.RecoverBlockContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerRecover(context.XsNode);
                return;
            }
            var catchClause = generateRecoverBlock(context, context.StmtBlock.Get<BlockSyntax>(), context.Id);
            context.SetSequencePoint(context.end);
            context.Put(catchClause);
        }
        #endregion

        #region Return statements

        private bool NeedsReturn(IList<XP.StatementContext> stmts)
        {
            // This code checks only the last statement. When there is a return or throw
            // on another line then the system will report 'Unreachable code' anyway.
            if (stmts.Count == 0)
                return true;
            var stmt = stmts.Where(s => s is not XP.LocalFunctionStmtContext).Last();
            switch (stmt)
            {
                case XP.ReturnStmtContext:
                case XP.YieldStmtContext:
                    return false;

                case XP.JumpStmtContext jmpstmt:
                    if (jmpstmt.Key.Type == XP.THROW)
                        return false;
                    if (jmpstmt.Key.Type == XP.BREAK)
                        return false;
                    break;

                case XP.IfStmtContext ifstmt:
                    foreach (var block in ifstmt._IfBlocks)
                    {
                        if (NeedsReturn(block.StmtBlk._Stmts))
                            return true;
                    }
                    if (ifstmt.ElseStmtBlk == null)
                        return true;
                    return NeedsReturn(ifstmt.ElseStmtBlk._Stmts);

                case XP.CaseStmtContext docasestmt:
                    foreach (var block in docasestmt._CaseBlocks)
                    {
                        if (NeedsReturn(block.StmtBlk._Stmts))
                            return true;
                    }
                    if (docasestmt.OtherwiseStmtBlk == null)
                        return true;
                    return NeedsReturn(docasestmt.OtherwiseStmtBlk._Stmts);
                case XP.SwitchStmtContext swstmt:
                    bool hasdefault = false;
                    foreach (var swBlock in swstmt._SwitchBlock)
                    {
                        if (swBlock.StmtBlk._Stmts.Count > 0 && NeedsReturn(swBlock.StmtBlk._Stmts))
                            return true;
                        if (swBlock.Key.Type != XP.CASE)
                            hasdefault = true;
                    }
                    return !hasdefault;

                // make sure Try and Seq are before IBlock because they are also blocks
                case XP.TryStmtContext trystmt:
                    // no finally check each of the blocks
                    if (NeedsReturn(trystmt.StmtBlk._Stmts))
                        return true;
                    if (trystmt._CatchBlock?.Count == 0)
                        return true;
                    foreach (var cb in trystmt._CatchBlock)
                    {
                        // if one of the catches has no return then we need to add a return
                        if (NeedsReturn(cb.StmtBlk._Stmts))
                            return true;
                    }
                    // all catch blocks are terminated
                    return false;

                case XP.SeqStmtContext seqstmt:
                    if (NeedsReturn(seqstmt.StmtBlk._Stmts))
                        return true;
                    if (seqstmt.RecoverBlock == null)
                        return true;
                    return NeedsReturn(seqstmt.RecoverBlock.StmtBlock._Stmts);

                case XP.IBlockStmtContext blockstmt:
                    // For, Foreach, While, Repeat, but also BEGIN .. END and WITH .. END WITH
                    return NeedsReturn(blockstmt.Statements._Stmts);

            }

            return true;
        }
        private ExpressionSyntax GetReturnExpression(TypeSyntax returnType)
        {
            ExpressionSyntax result;
            if (isVoidType(returnType))
            {
                return null;
            }
            if (returnType.IsPszType() || returnType.IsSymbolType())
            {
                result = CreateObject(returnType, MakeArgumentList(MakeArgument(GenerateLiteral(""))));
            }
            else
            {
                result = MakeDefault(returnType);
            }
            return result;
        }

        protected override BlockSyntax AddMissingReturnStatement(BlockSyntax body, IXLowerNode stmtBlock, TypeSyntax returnType, bool warning = true)
        {
            if (CurrentMember != null && !CurrentMember.Data.HasYield)
            {
                // NeedsReturn reads the statement contexts: the TRY's catch blocks include the default CATCH that LowerTry adds as
                // generated contexts (S3)
                if (HasOptionAt(CompilerOption.AllowMissingReturns, stmtBlock) && stmtBlock != null &&
                    NeedsReturn(((XP.StatementBlockContext)stmtBlock.ContextOf())._Stmts))
                {

                    var result = GetReturnExpression(returnType);
                    if (result != null) // this happens for the Void Type
                    {
                        var statements = _pool.Allocate<StatementSyntax>();
                        statements.AddRange(body.Statements);
                        statements.Add(GenerateReturn(result));
                        body = MakeBlock(statements);
                        if (warning)
                        {
                            body = body.WithAdditionalDiagnostics(
                                    new SyntaxDiagnosticInfo(ErrorCode.WRN_MissingReturnStatement));
                        }
                        _pool.Free(statements);
                    }
                }
            }
            return body;
        }

        public override void ExitReturnStmt([NotNull] XP.ReturnStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerReturn(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.end);
            if (context.IsInLambdaOrCodeBlock() || (IsScript && CurrentMember == null))
            {
                base.ExitReturnStmt(context);
                return;
            }

            var expr = context.Expr?.CsNode as ExpressionSyntax;
            // when / vo9 is enabled then add missing Expression
            var ent = CurrentMember;
            ErrorCode errcode = (ErrorCode)0;

            if (ent != null)
            {
                // INIT and AXIT methods can not return values
                // Allow RETURN VOID
                if (context.Void != null && !ent.Data.MustBeVoid)
                {
                    expr = GenerateLiteral(0);
                    errcode = ErrorCode.WRN_MissingReturnValue;
                }
                if (expr == null && _options.HasOption(CompilerOption.AllowMissingReturns, context, PragmaOptions) && !ent.Data.MustBeVoid)
                {
                    if (ent is XP.PropertyAccessorContext pac && pac.Key.Type == XSharpLexer.GET)
                    {
                        errcode = ErrorCode.WRN_MissingReturnValue;
                    }
                    else if (_options.Dialect != XSharpDialect.FoxPro)
                    {
                        errcode = ErrorCode.WRN_MissingReturnValue;
                    }
                    if (ent is XP.IMemberWithBodyContext ientbody)
                    {
                        TypeSyntax dataType;
                        if (ent.Data.HasMissingReturnType)
                        {
                            dataType = _getMissingType();
                        }
                        else
                        {
                            if (ientbody.ReturnType != null)
                                dataType = ientbody.ReturnType.Get<TypeSyntax>();
                            else
                                dataType = _getMissingType();
                        }
                        // calculate a new return value with a warning
                        if (_options.Dialect == XSharpDialect.FoxPro && dataType.IsUsualType())
                        {
                            expr = GenerateLiteral(true);
                        }
                        else
                        {
                            expr = GetReturnExpression(dataType);
                        }
                    }
                }
                if (ent.Data.MustBeVoid && expr != null)
                {
                    // we cannot simply create an expression statement. Some expressions are not allowed as statement
                    // for example
                    // RETURN SELF:Field
                    // We change that to
                    // VAR Xs$Return := SELF:Field
                    // RETURN

                    if (ent.Data.IsInitAxit && context.Expr is XP.PrimaryExpressionContext && context.Expr.GetChild(0) is XP.SelfExpressionContext)
                    {
                        // allow return SELF and ignore SELF
                        context.Put(GenerateReturn(null));
                    }
                    else
                    {
                        errcode = ErrorCode.WRN_NoReturnValueAllowed;
                        if (context.Expr.GetLiteralToken() == null) // no  literal so we must evaluate the expression
                        {
                            StatementSyntax stmt;
                            if (expr.Kind == SyntaxKind.InvocationExpression)
                            {
                                stmt = GenerateExpressionStatement(expr, context.Expr, false);
                            }
                            else
                            {
                                var declstmt = GenerateReturnVar(_impliedType, expr);
                                declstmt.XGenerated = true;
                                declstmt.XNode = context;
                                stmt = declstmt;
                            }
                            var retstmt = GenerateReturn(null);
                            retstmt.XNode = context;
                            var block = MakeBlock(MakeList<StatementSyntax>(stmt, retstmt));
                            context.Put(block);
                        }
                        else
                        {
                            var stmt = GenerateReturn(null);
                            stmt.XNode = context;
                            context.Put(stmt);
                        }
                    }
                }
                else
                {
                    var stmt = GenerateReturn(expr);
                    stmt.XNode = context;
                    context.Put(stmt);
                }
                if ((int)errcode != 0)
                {
                    var stmt = context.CsNode as StatementSyntax;
                    stmt = stmt.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(errcode));
                    stmt.XNode = context;
                    context.Put(stmt);
                }
            }
        }
        #endregion

        #region Parameters
        private AttributeSyntax MakeDefaultParameter(ExpressionSyntax arg1, ExpressionSyntax arg2)
        {
            var args = MakeSeparatedList(
                        _syntaxFactory.AttributeArgument(null, null, arg1),
                        _syntaxFactory.AttributeArgument(null, null, arg2)
                        );
            var arglist = MakeAttributeArgumentList(args);

            var attr = _syntaxFactory.Attribute(GenerateQualifiedName(_defaultParameterType), arglist);
            return attr;
        }
        protected override TypeSyntax GetExpressionType(XP.ExpressionContext expr, ref bool isConst)
        {
            var token = expr.GetLiteralToken();
            isConst = false;
            if (token != null)
            {
                // Try to imply the type from the expression
                switch (token.Type)
                {
                    case XP.NIL:
                        return UsualType;
                    case XP.NULL_ARRAY:
                        return ArrayType;
                    case XP.NULL_DATE:
                    case XP.DATE_CONST:
                        return DateType;
                    case XP.DATETIME_CONST:
                        return GenerateQualifiedName(SystemQualifiedNames.DateTime);
                    case XP.NULL_SYMBOL:
                    case XP.SYMBOL_CONST:
                        return SymbolType;
                    case XP.NULL_FOX:
                        return GenerateQualifiedName(SystemQualifiedNames.DBNull);
                }
            }
            return base.GetExpressionType(expr, ref isConst);
        }
        private XP.LiteralExpressionContext GetLiteralExpression(XP.ExpressionContext expr)
        {
            if (expr is XP.PrimaryExpressionContext)
            {
                if (expr.GetChild(0) is XP.LiteralExpressionContext lit)
                {
                    return lit;
                }
                if (expr.GetChild(0) is XP.ParenExpressionContext paren)
                {
                    return GetLiteralExpression(paren.LastExpression);
                }
            }
            return null;
        }
        private AttributeSyntax EncodeDefaultParameter([NotNull] XP.ParameterContext context, XP.ExpressionContext initexpr, XP.DatatypeContext datatype)
        {
            bool negative = false;
            if (datatype == null)
            {
                // FUNCTION Test (a := NIL,b := NIL as USUAL)
                // find the next parameter and its datatype
                // When we get here then params have a type
                datatype = _getNextParameterDataType(context);
            }
            if (initexpr is XP.PrefixExpressionContext)
            {
                var prefix = initexpr as XP.PrefixExpressionContext;
                if (prefix.Op.Type == XP.PLUS || prefix.Op.Type == XP.MINUS)
                {
                    initexpr = prefix.Expr;
                    negative = prefix.Op.Type == XP.MINUS;
                }
            }
            var token = initexpr.GetLiteralToken();
            if (token == null)
            {
                return MakeDefaultParameter(initexpr.Get<ExpressionSyntax>(), GenerateLiteral(0));
            }
            else
            {
                var zero = GenerateLiteral(0);
                string text;
                switch (token.Type)
                {
                    case XP.NIL:
                        if (datatype != null)
                        {
                            bool Ok;
                            Ok = datatype is XP.SimpleDatatypeContext sdtc1 && sdtc1.TypeName.Start.Type == XP.USUAL;
                            var typename = datatype.GetText();
                            Ok = Ok || typename.ToLowerInvariant().EndsWith(OurTypeNames.UsualType.ToLowerInvariant());
                            if (!Ok)
                            {
                                _parseErrors.Add(new ParseErrorData(initexpr, ErrorCode.WRN_ConversionFromNilNotSupported, typename));
                            }
                        }
                        return MakeDefaultParameter(GenerateLiteral(0L), GenerateLiteral(1));               // 1 = NIL
                    case XP.NULL_DATE:
                        return MakeDefaultParameter(GenerateLiteral(0L), GenerateLiteral(2));               // 2 = Date
                    case XP.DATE_CONST:
                        DateTime dt;
                        int[] elements = DecodeDateConst(token.Text);
                        if (elements != null)
                            dt = new DateTime(elements[0], elements[1], elements[2]);
                        else
                            dt = new DateTime(0L);
                        return MakeDefaultParameter(GenerateLiteral(dt.Ticks), GenerateLiteral(2));    // 2 = Date, value in ticks
                    case XP.NULL_SYMBOL:
                        return MakeDefaultParameter(GenerateLiteralNull(), GenerateLiteral(3));        // 3 = Symbol, value is empty
                    case XP.SYMBOL_CONST:
                        var symvalue = token.Text.Substring(1);
                        return MakeDefaultParameter(GenerateLiteral(symvalue), GenerateLiteral(3));      // 3 = Symbol, value is a string
                    case XP.NULL_PSZ:
                        return MakeDefaultParameter(GenerateLiteralNull(), GenerateLiteral(4));                       // 4 = PSZ, null = empty
                    case XP.NULL_PTR:
                        return MakeDefaultParameter(GenerateLiteral(0L), GenerateLiteral(5));            // 5 = IntPtr
                    case XP.NULL_STRING:
                        if (_options.HasOption(CompilerOption.NullStrings, initexpr, PragmaOptions))
                        {
                            return MakeDefaultParameter(GenerateLiteral(""), zero);               // 0 = regular .Net Value
                        }
                        else
                        {
                            return MakeDefaultParameter(GenerateLiteralNull(), zero);                          // 0 = regular .Net Value
                        }

                    case XP.NULL_FOX:
                        return MakeDefaultParameter(GenerateQualifiedName(SystemQualifiedNames.DBNullValue), zero);

                    case XP.NULL_ARRAY:
                    case XP.NULL_OBJECT:
                    case XP.NULL_CODEBLOCK:
                        return MakeDefaultParameter(GenerateLiteralNull(), zero);                          // 0 = regular .Net Value
                    case XP.INT_CONST:
                        text = token.Text;
                        switch (text[text.Length - 1])
                        {
                            case 'L':
                            case 'l':
                            case 'U':
                            case 'u':
                                text = text.Substring(0, text.Length - 1);
                                break;
                        }
                        var iValue = long.Parse(text);
                        if (negative)
                        {
                            iValue = -iValue;
                        }
                        ExpressionSyntax expr1 = GenerateLiteral(iValue);
                        IToken startToken = null;
                        if (datatype is XP.SimpleDatatypeContext sdtc)
                        {
                            if (sdtc.TypeName.NativeType != null)
                                startToken = sdtc.TypeName.NativeType.Start;
                            if (sdtc.TypeName.XType != null)
                                startToken = sdtc.TypeName.XType.Start;
                            if (startToken != null)
                            {
                                switch (startToken.Type)
                                {
                                    case XP.REAL8:
                                    case XP.REAL4:
                                    case XP.DECIMAL:
                                    case XP.FLOAT:
                                    case XP.CURRENCY:
                                        expr1 = GenerateLiteral(Convert.ToDouble(iValue));
                                        break;
                                    default:
                                        var ts = datatype.Get<TypeSyntax>();
                                        if (sdtc.TypeName.NativeType != null)
                                            expr1 = MakeCastTo(ts, expr1);
                                        break;
                                }
                            }
                        }
                        return MakeDefaultParameter(expr1, zero);   // 0 = regular .Net Value
                    case XP.REAL_CONST:
                        double dValue;
                        text = token.Text;
                        if (text[0] == '$')
                        {
                            text = text.Substring(1, text.Length - 1);
                        }
                        else
                        {
                            switch (text.Last())
                            {
                                case 'M':
                                case 'm':
                                    // 6 = Decimal literal, stored as string without the 'M' suffix
                                    text = text.Substring(0, text.Length - 1);
                                    if (negative)
                                        text = "-" + text;
                                    return MakeDefaultParameter(GenerateLiteral(text), GenerateLiteral(6));
                                case 'S':
                                case 's':
                                case 'D':
                                case 'd':
                                    text = text.Substring(0, text.Length - 1);
                                    break;
                                default:
                                    break;
                            }
                        }
                        dValue = double.Parse(text, System.Globalization.CultureInfo.InvariantCulture);
                        if (negative)
                        {
                            dValue *= -1.0;   // 0 = regular .Net Value
                        }
                        return MakeDefaultParameter(GenerateLiteral(dValue), zero);   // 0 = regular .Net Value

                    default:
                        return MakeDefaultParameter(GenerateLiteral(token), zero);   // 0 = regular .Net Value
                }
            }
        }
        public override void ExitParameterList([NotNull] XP.ParameterListContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerParameterList(context.XsNode);
                return;
            }
            // Visit each of the parameters so we can determine if there
            // is a default.
            foreach (var param in context._Params)
            {
                VisitParameter(param);
            }
            base.ExitParameterList(context);
        }
        public void VisitParameter([NotNull] XP.ParameterContext context)
        {
            // Only apply the default parameter attribute when there
            // are no Attributes on the parameter, such as [CallerMember]
            var inLocalFuncProc = CurrentMember is XP.LocalfuncprocContext;
            // For local function we cannot use the VO compatible defaults and also no attributes
            if (!inLocalFuncProc && context.Default != null && context.Attributes == null)
            {
                if (CurrentMember.Data.HasClipperCallingConvention)
                {
                    var par = context.CsNode as ParameterSyntax;
                    par = par.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_DefaultParameterValueWithClipperCallingConvention, context.Start.StartIndex, context.FullWidth));
                    context.Put(par);
                    return;
                }
                AttributeSyntax attr = EncodeDefaultParameter(context, context.Default, context.Type);
                if (attr != null)
                {
                    ParameterSyntax par = context.Get<ParameterSyntax>();
                    var alist = par.AttributeLists;
                    var id = par.Identifier;
                    var type = par.Type;
                    var mod = par.Modifiers;
                    var attributeLists = _pool.Allocate<AttributeListSyntax>();
                    foreach (var attrib in alist)
                    {
                        attributeLists.Add(attrib);
                    }
                    var attrs = _pool.AllocateSeparated<AttributeSyntax>();
                    attrs.Add(attr);

                    var atlist = MakeAttributeList(
                        target: null,
                        attributes: attrs);
                    attributeLists.Add(atlist);
                    _pool.Free(attrs);
                    context.Put(_syntaxFactory.Parameter(attributeLists, mod, type, id, null));
                    _pool.Free(attributeLists);
                }
            }
        }
        protected AttributeListSyntax GetActualArgs()
        {
            var arguments = MakeSeparatedList(
                _syntaxFactory.AttributeArgument(null, null, MakeTypeOf(PszType)));

            var attribute = _syntaxFactory.Attribute(
                            name: GenerateQualifiedName(_actualType), argumentList: MakeAttributeArgumentList(arguments));
            var attributes = MakeSeparatedList(attribute);

            return MakeAttributeList(target: null, attributes: attributes);
        }
        internal override ParameterListSyntax UpdateVODLLParameters(ParameterListSyntax parameters)
        {
            // real work implemented in the subclass to check for PSZ parameters
            bool hasPsz = false;
            for (int i = 0; i < parameters.Parameters.Count; i++)
            {
                var p = parameters.Parameters[i];
                if (p.Type.IsPszType())
                {
                    hasPsz = true;
                    break;
                }
            }
            if (hasPsz)
            {
                bool isNet5 = _options.Net5orHigher;
                TypeSyntax type = isNet5 ? StringType : IntPtrType;

                var @params = new List<ParameterSyntax>();
                for (int i = 0; i < parameters.Parameters.Count; i++)
                {
                    var p = parameters.Parameters[i];
                    if (!p.Type.IsPszType())
                    {
                        @params.Add(p);
                    }
                    else
                    {
                        var newParam = _syntaxFactory.Parameter(
                            attributeLists: GetActualArgs(),
                            modifiers: p.Modifiers,
                            type: type,
                            identifier: p.Identifier,
                            @default: p.Default
                            );
                        @params.Add(newParam);
                    }
                }
                parameters = MakeParameterList(@params);
            }
            return parameters;
        }

        #endregion

        #region PCALL
        protected MethodDeclarationSyntax CreatePCallFunction()
        {
            var id = SyntaxFactory.Identifier(XSharpSpecialNames.PCallProc);
            var p = SyntaxFactory.Identifier("p");
            var t = SyntaxFactory.Identifier("T");
            // body
            var tname = GenerateSimpleName("T");
            var arg1 = MakeArgument(GenerateSimpleName("p"));
            var arg2 = MakeArgument(MakeTypeOf(tname));
            var args = MakeArgumentList(arg1, arg2);
            ExpressionSyntax expr = GenerateMethodCall(SystemQualifiedNames.GetDelegate, args);
            expr = MakeCastTo(ObjectType, expr);
            expr = MakeCastTo(tname, expr);
            var stmt = GenerateReturn(expr);
            var block = MakeBlock(stmt);
            var tparameters = _pool.AllocateSeparated<TypeParameterSyntax>();
            tparameters.Add(_syntaxFactory.TypeParameter(null, null, t));
            var typeparams = _syntaxFactory.TypeParameterList(SyntaxFactory.MakeToken(SyntaxKind.LessThanToken),
                tparameters,
                SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken));
            _pool.Free(tparameters);
            var mods = TokenList(SyntaxKind.InternalKeyword, SyntaxKind.StaticKeyword);
            var @params = new List<ParameterSyntax>();
            @params.Add(_syntaxFactory.Parameter(
                default,
                default,
                PtrType,
                p,
                null));
            var pars = MakeParameterList(@params);
            var m = SyntaxFactory.MethodDeclaration(MakeCompilerGeneratedAttribute(), mods,
                tname, /*explicitif*/null,
                id, typeparams, pars,/* constraints*/null, block,/*exprbody*/null,
                SyntaxFactory.SemicolonToken);
            return m;
        }

        private bool AddPCCallDelegate(XP.MethodCallContext context, XP.ExpressionContext exprContext, XP.ArgumentListContext argListContext, string prefix, TypeSyntax type, bool pcall)
        {
            // This method generates a delegate and adds it to the current class
            // the XNode for the delegate points back to the PCALL or PCALLNATIVE in the ANtlr Parse Tree
            // At this stage the parameters are generated based on the # of parameters in the call
            // They are of type OBJECT for now
            // The first argument is not used since this is used to create the delegate
            var entity = CurrentEntity;
            var name = prefix;
            if (entity != null)
            {
                name += "$" + entity.ShortName;
            }
            name += UniqueNameSuffix(context);
            if (argListContext == null || argListContext?._Args.Count < 1)
            {
                context.Put(GenerateLiteral(0).WithAdditionalDiagnostics(
                    new SyntaxDiagnosticInfo(ErrorCode.ERR_BadArgCount, exprContext.GetText(), 0)));
                return false;
            }
            // construct fake parameter list, all of type object
            var @params = new List<ParameterSyntax>();
            for (int i = 1; i < argListContext._Args.Count; i++)
            {
                var param = MakeParameter("$param" + i.ToString(), ObjectType);
                @params.Add(param);
            }
            var paramList = MakeParameterList(@params);
            var id = SyntaxFactory.Identifier(name);
            var mods = TokenList(SyntaxKind.InternalKeyword);
            SeparatedSyntaxListBuilder<AttributeSyntax> attributes = _pool.AllocateSeparated<AttributeSyntax>();
            attributes.Add(_syntaxFactory.Attribute(
                    name: GenerateQualifiedName(SystemQualifiedNames.CompilerGenerated),
                    argumentList: null));
            if (!pcall)
            {
                attributes.AddSeparator(SyntaxFactory.CommaToken);
                var arg = _syntaxFactory.AttributeArgument(null, null, GenerateQualifiedName(SystemQualifiedNames.Cdecl));
                var args = MakeSeparatedList(arg);
                var argList = _syntaxFactory.AttributeArgumentList(SyntaxFactory.OpenParenToken, args, SyntaxFactory.CloseParenToken);
                attributes.Add(_syntaxFactory.Attribute(
                        name: GenerateQualifiedName(SystemQualifiedNames.UnmanagedFunctionPointer),
                        argumentList: argList));
            }
            var delegateAttributes = MakeAttributeList(null, attributes.ToList());
            MemberDeclarationSyntax m = _syntaxFactory.DelegateDeclaration(
               delegateAttributes,
               mods,
               delegateKeyword: SyntaxFactory.MakeToken(SyntaxKind.DelegateKeyword),
               returnType: type,
               identifier: id,
               typeParameterList: null,
               parameterList: paramList,
               constraintClauses: null,
               semicolonToken: SyntaxFactory.SemicolonToken);
            m.XNode = context.LinkTarget(); // link the Delegate to the calling code
            ClassEntities.Peek().Members.Add(m);    // add to current class
            // Now change the context and create the call to the delegate
            return GeneratePCCallDelegateCall(context, argListContext, name);
        }
        private bool GeneratePCCallDelegateCall(XP.MethodCallContext context, XP.ArgumentListContext argListContext, string name)
        {
            // This method changes the PCALL(hFunc, a,b,c) call or CCALL(hFunc, a,b,c)
            // and converts it to a delegate call
            // hFunc = 1st argument
            // a,b,c etc are rest of the arguments
            // we assume that the # of parameters has been checked before
            GlobalEntities.HasPCall = true;
            var argname = GenerateQualifiedName(name);
            var methodName = MakeGenericName(XSharpSpecialNames.PCallProc, argname);
            var marshallargs = MakeArgumentList(argListContext._Args[0].Get<ArgumentSyntax>());
            // expr = Pcall$GetDelegate< <delegatename> >(hFunc)
            var expr = _syntaxFactory.InvocationExpression(methodName, marshallargs);
            expr.XPCall = true;         // This is used in the binder to locate the special generated invocation call
            //
            // Create the argumentlist that is passed to the delegate
            var delarglist = new List<ArgumentSyntax>();
            for (int i = 1; i < argListContext._Args.Count; i++)
            {
                delarglist.Add(argListContext._Args[i].Get<ArgumentSyntax>());
            }
            // expr = Delegate (a,b,c)
            expr = _syntaxFactory.InvocationExpression(expr, MakeArgumentList(delarglist.ToArray()));
            context.Put(expr);
            return true;
        }
        private ExpressionSyntax GenerateLiteralSymbol(string symbol)
        {
            //remove the # from the string
            symbol = symbol.Substring(1);
            var expr = CreateObject(SymbolType, MakeArgumentList(MakeArgument(GenerateLiteral(symbol.ToUpperInvariant()))));
            if (_options.MacroScript || _options.Kind == SourceCodeKind.Script)
                return expr;
            var lsym = "_" + symbol.ToLowerInvariant();
            if (!_literalSymbols.ContainsKey(lsym))
            {
                // create field declarator with inline assignment
                // INTERNAL STATIC INITONLY _symbol := __Symbol{"SYMBOL"} AS __Symbol
                var init = _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, expr);
                var vars = _syntaxFactory.VariableDeclarator(SyntaxFactory.MakeIdentifier(lsym), EmptyBracketedArgumentList(), init);
                var fielddecl = _syntaxFactory.FieldDeclaration(
                                            default(SyntaxList<AttributeListSyntax>),
                                            TokenList(SyntaxKind.InternalKeyword, SyntaxKind.StaticKeyword, SyntaxKind.ReadOnlyKeyword),
                                            _syntaxFactory.VariableDeclaration(SymbolType, MakeSeparatedList(vars)),
                                            SyntaxFactory.SemicolonToken);
                _literalSymbols.Add(lsym, fielddecl);
            }
            var name = MakeSimpleMemberAccess(GenerateSimpleName(XSharpSpecialNames.SymbolTable), GenerateSimpleName(lsym));
            return name;
        }

        private bool GenerateLiteralPsz(XP.ExpressionContext context, out ExpressionSyntax expr)
        {
            //remove the quotes from the string
            expr = null;
            if (!context.IsLiteralString())
                return false;
            expr = context.Get<ExpressionSyntax>();
            var args = MakeArgumentList(MakeArgument(expr));
            expr = CreateObject(PszType, args);
            expr.XGenerated = true;
            expr.XNode = context.LinkTarget();
            if (_options.MacroScript || _options.Kind == SourceCodeKind.Script)
                return false;
            var str = context.GetText();
            string fieldname = null;
            foreach (var pair in _literalPSZs)
            {
                // case sensitive always !
                if (String.Compare(pair.Value.Item1, str) == 0)
                {
                    fieldname = pair.Key;
                    break;
                }
            }
            if (String.IsNullOrEmpty(fieldname))
            {
                fieldname = "_$psz_" + UniqueNameSuffix(context);
                // create field declarator with inline assignment
                // INTERNAL STATIC INITONLY _psz := Psz{"value"} AS __PSZ
                var init = _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, expr);
                init.XGenerated = true;
                init.XNode = context.LinkTarget();
                var vars = _syntaxFactory.VariableDeclarator(SyntaxFactory.MakeIdentifier(fieldname), EmptyBracketedArgumentList(), init);
                vars.XGenerated = true;
                vars.XNode = context.LinkTarget();

                var fielddecl = _syntaxFactory.FieldDeclaration(
                                            default(SyntaxList<AttributeListSyntax>),
                                            TokenList(SyntaxKind.InternalKeyword, SyntaxKind.StaticKeyword, SyntaxKind.ReadOnlyKeyword),
                                            _syntaxFactory.VariableDeclaration(PszType, variables: MakeSeparatedList(vars)),
                                            SyntaxFactory.SemicolonToken);
                fielddecl.XNode = context.LinkTarget();
                fielddecl.XGenerated = true;
                _literalPSZs.Add(fieldname, new Tuple<string, FieldDeclarationSyntax>(str, fielddecl));
            }
            expr = MakeSimpleMemberAccess(GenerateSimpleName(XSharpSpecialNames.PSZTable), GenerateSimpleName(fieldname));
            //expr = expr.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.WRN_CompilerGeneratedPSZConversionGeneratesMemoryleak));
            return true;
        }

        private bool GeneratePCCall(XP.MethodCallContext context, XP.ExpressionContext exprContext, XP.ArgumentListContext argListContext, bool pcall)
        {
            // Return type and parameters should match the method prototype that the first parameter
            // For now we default to a return type of _objectType
            // points to. This is resolved in the binder and rewriter
            return AddPCCallDelegate(context, exprContext, argListContext, pcall ? XSharpSpecialNames.PCallPrefix : XSharpSpecialNames.CCallPrefix, ObjectType, pcall);
        }
        private bool GeneratePCallNative(XP.MethodCallContext context, XP.ExpressionContext exprContext, XP.ArgumentListContext argListContext, bool pcall)
        {
            // return type is specified in 1st generic parameter
            // other parameters are derived from the types of the actual parameters
            // this is resolved in the binder and rewriter
            var expr = exprContext.Get<ExpressionSyntax>();
            var gns = expr as GenericNameSyntax;
            // Check that # of generic parameters is exactly 1
            if (gns.TypeArgumentList.Arguments.Count != 1)
            {
                expr = GenerateLiteral(0).WithAdditionalDiagnostics(
                    new SyntaxDiagnosticInfo(ErrorCode.ERR_PCallNativeGenericType, gns.Identifier.Text));
                context.Put(expr);
                return true;
            }
            TypeSyntax arg = gns.TypeArgumentList.Arguments[0];
            return AddPCCallDelegate(context, exprContext, argListContext, pcall ? XSharpSpecialNames.PCallNativePrefix : XSharpSpecialNames.CCallNativePrefix, arg, pcall);
        }
        #endregion

        #region Method Calls and special methods
        public override void EnterMethodCall([NotNull] XP.MethodCallContext context)
        {
            base.EnterMethodCall(context);
            var exprContext = context.XsOrigin != null ? MethodCallParts(context.XsOrigin).Expr : context.Expr;
            var name = exprContext.GetText().ToUpperInvariant();
            switch (name)
            {
                case "MEXEC":
                case "MEMVARGET":
                case "MEMVARPUT":
                case "VARPUT":
                case "VARGET":
                case "__MEMVARPUT":
                case "__MEMVARGET":
                case "__VARPUT":
                case "__VARGET":
                    if (_options.HasOption(CompilerOption.MemVars, context, PragmaOptions) && CurrentMember != null)
                    {
                        CurrentMember.Data.HasMemVars = true;
                    }
                    break;
                case XSharpIntrinsicNames.ClipperArgs:
                    CurrentMember.Data.UsesArgs = true;
                    break;
            }
        }

        protected override void PutMethodCall(XP.MethodCallContext context, XP.ExpressionContext exprContext, XP.ArgumentListContext argListContext)
        {
            var expr = exprContext.Get<ExpressionSyntax>();
            if (argListContext != null)
            {
                var args = argListContext.CsNode as ArgumentListSyntax;
                if (HasRefArguments(args, context))
                {
                    foreach (var arg in argListContext._Args)
                    {
                        if (arg.RefOut != null && arg.Expr != null)
                        {
                            RegisterParamAssign(arg.Expr.GetText());
                        }
                        else if (arg.Expr is XP.PrefixExpressionContext pec && pec.Op.Type == XP.ADDROF)
                        {
                            RegisterParamAssign(pec.Expr.GetText());
                        }
                    }
                }
            }
            string name;
            if (expr is IdentifierNameSyntax ins)
            {
                // Intrinsic functions that depend on X# types
                name = ins.Identifier.Text.ToUpperInvariant();
                switch (name)
                {

                    case XSharpIntrinsicNames.PCall:
                    case XSharpIntrinsicNames.CCall:
                        if (GeneratePCCall(context, exprContext, argListContext, name == XSharpIntrinsicNames.PCall))
                            return;
                        break;
                    case XSharpIntrinsicNames.PCallNative:
                    case XSharpIntrinsicNames.CCallNative:
                        expr = GenerateLiteral(0).WithAdditionalDiagnostics(
                            new SyntaxDiagnosticInfo(ErrorCode.ERR_PCallNativeGenericType, ins.Identifier.Text));
                        context.Put(expr);
                        return;
                    case XSharpIntrinsicNames.String2Psz:
                    case XSharpIntrinsicNames.Cast2Psz:
                        if (GenerateString2Psz(context, argListContext, name))
                            return;
                        break;
                    case XSharpIntrinsicNames.Parameters when _options.Dialect == XSharpDialect.FoxPro:
                        // FoxPro: PARAMETERS() returns the number of parameters passed to the routine, like PCOUNT().
                        // A routine without the CLIPPER calling convention, such as FUNCTION f(), gets the number of its
                        // declared parameters (VFP returns 0 there). Otherwise the runtime function PARAMETERS() is called.
                        bool noArgs = true;
                        if (argListContext != null)
                        {
                            foreach (var arg in argListContext._Args)
                                noArgs = noArgs && arg.Expr == null;
                        }
                        if (CurrentEntity != null && CurrentMember != null && noArgs)
                        {
                            if (CurrentMember.Data.HasClipperCallingConvention || CurrentEntity.isScript())
                            {
                                if (GenerateClipCallFunc(context, argListContext, XSharpIntrinsicNames.PCount))
                                    return;
                            }
                            else
                            {
                                context.Put(GenerateLiteral(CurrentMember.Params?._Params.Count ?? 0));
                                return;
                            }
                        }
                        break;
                    case XSharpIntrinsicNames.PCount:
                    case XSharpIntrinsicNames.ArgCount:
                    case XSharpIntrinsicNames.ClipperArgs:
                    case XSharpIntrinsicNames.GetMParam:
                    case XSharpIntrinsicNames.GetFParam:
                        if (CurrentEntity != null && CurrentMember.Data.HasClipperCallingConvention)
                        {
                            if (GenerateClipCallFunc(context, argListContext, name))
                                return;
                        }

                        if (CurrentEntity?.isScript() == true)
                        {
                            if (GenerateClipCallFunc(context, argListContext, name))
                                return;
                        }

                        if (CurrentEntity is XP.MethodContext mc)
                        {
                            if (mc.T.Token.Type == XP.ACCESS || mc.T.Token.Type == XP.ASSIGN)
                            {
                                if (name == XSharpIntrinsicNames.PCount || name == XSharpIntrinsicNames.ArgCount)
                                {
                                    if (GenerateClipCallFunc(context, argListContext, XSharpIntrinsicNames.ArgCount))
                                        return;
                                }
                            }
                        }

                        expr = GenerateLiteral("", 0).WithAdditionalDiagnostics(
                            new SyntaxDiagnosticInfo(ErrorCode.ERR_OnlySupportedForClipperCallingConvention, ins.Identifier.Text));
                        context.Put(expr);
                        return;
                    default:
                        break;
                }
            }
            else if (expr is GenericNameSyntax)
            {
                var gns = expr as GenericNameSyntax;
                name = gns.Identifier.Text.ToUpperInvariant();
                switch (name)
                {
                    case XSharpIntrinsicNames.PCallNative:
                    case XSharpIntrinsicNames.CCallNative:
                        if (GeneratePCallNative(context, exprContext, argListContext, name == XSharpIntrinsicNames.PCallNative))
                            return;
                        break;
                }
            }
            else if (expr is ThisExpressionSyntax || expr is BaseExpressionSyntax)
            {
                // SUPER(..) and SELF(..)
                expr = MakeSimpleMemberAccess(expr, _syntaxFactory.IdentifierName(SyntaxFactory.Identifier(WellKnownMemberNames.InstanceConstructorName)));
                ArgumentListSyntax argList;
                if (argListContext != null)
                {
                    argList = argListContext.Get<ArgumentListSyntax>();
                }
                else
                {
                    argList = EmptyArgumentList();
                }
                context.Put(_syntaxFactory.InvocationExpression(expr, argList));
                return;
            }
            else if (expr is MemberAccessExpressionSyntax maes)
            {
                var memname = maes.Name.Identifier.Text.ToUpperInvariant();
                if (memname == "EVAL" && _options.HasOption(CompilerOption.MemVars, context, PragmaOptions) && CurrentMember != null)
                {
                    CurrentMember.Data.HasMemVars = true;
                }
            }
            if (_options.VoInitAxitMethods && expr is MemberAccessExpressionSyntax)
            {
                var mac = expr as MemberAccessExpressionSyntax;
                var mName = mac.Name as IdentifierNameSyntax;
                string methodName = mName?.Identifier.Text;
                if (string.Equals(methodName, XSharpIntrinsicNames.InitMethod, StringComparison.OrdinalIgnoreCase))
                {
                    var mExpr = mac.Expression;
                    if (mExpr is ThisExpressionSyntax || mExpr is BaseExpressionSyntax)
                    {
                        expr = MakeSimpleMemberAccess(mExpr, GenerateSimpleName(WellKnownMemberNames.InstanceConstructorName));
                        ArgumentListSyntax argList;
                        if (argListContext != null)
                        {
                            argList = argListContext.Get<ArgumentListSyntax>();
                        }
                        else
                        {
                            argList = EmptyArgumentList();
                        }
                        context.Put(_syntaxFactory.InvocationExpression(expr, argList));
                        return;

                    }
                }
                else if (string.Equals(methodName, XSharpIntrinsicNames.AxitMethod, StringComparison.OrdinalIgnoreCase))
                {
                    var result = GenerateNIL();
                    result = result.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_CallingFinalizeDeprecated));
                    context.Put(result);
                    return;
                }
            }
            // all other method names or syntaxes
            base.PutMethodCall(context, exprContext, argListContext);
            return;
        }

        public override void ExitXFunctionExpression([NotNull] XP.XFunctionExpressionContext context)
        {
            if (context.XsOrigin != null)
            {
                var (token, argListContext) = XFunctionParts(context.XsOrigin);
                PutXFunctionExpression(context, token, argListContext);
            }
            else
            {
                PutXFunctionExpression(context, context.XFunc.Token, context.ArgList);
            }
        }

        private void PutXFunctionExpression(XP.XFunctionExpressionContext context, IToken token, XP.ArgumentListContext argListContext)
        {
            // Date (aParam) will then be seen as a voconversion expression
            // Date() without and with 3 parameters exist in the Runtime
            // For(..), Array(..), DateTime(..) are detected in the Lexer rule handleSpecialFunctions()
            var args = argListContext?.Get<ArgumentListSyntax>();
            if (args == null)
            {
                args = EmptyArgumentList();
            }
            var count = args.Arguments.Count;
            if (token.Type == XP.DATE && count == 1) // cast number to date
            {
                ExpressionSyntax expr = args.Arguments[0].Expression;
                expr = MakeCastTo(DateType, expr);
                context.Put(expr);
            }
            else
            {
                var name = token.Text;
                context.Put(GenerateMethodCall(name, args, false));
            }
        }

        #endregion

        #region Entities and Clipper CC and PSZ support
        public AttributeListSyntax MakeClipperCallingConventionAttribute(List<ExpressionSyntax> names)
        {
            var argumentList = MakeAttributeArgumentList(
                                            MakeSeparatedList(
                                                _syntaxFactory.AttributeArgument(null, null,
                                                    _syntaxFactory.ArrayCreationExpression(
                                                        SyntaxFactory.MakeToken(SyntaxKind.NewKeyword),
                                                        ArrayOfString,
                                                        CreateArrayInitializer(names.ToArray())))));
            return MakeAttributeList(target: null,
                                    attributes: MakeSeparatedList(_syntaxFactory.Attribute(
                                        name: GenerateQualifiedName(_clipperCallingConvention),
                                        argumentList: argumentList)));
        }

        protected ParameterListSyntax GetClipperParameters()
        {
            ParameterListSyntax clipperParams;
            SyntaxListBuilder modifiers = _pool.Allocate();
            modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.ParamsKeyword));
            var par = _syntaxFactory.Parameter(
                            MakeCompilerGeneratedAttribute(),
                            modifiers.ToList(),
                            type: ArrayOfUsual,
                            identifier: SyntaxFactory.Identifier(XSharpSpecialNames.ClipperArgs),
                            @default: null);
            var pars = new List<ParameterSyntax>
                {
                    par
                };
            clipperParams = MakeParameterList(pars);
            _pool.Free(modifiers);
            return clipperParams;
        }
        protected void Check4ClipperCC(XP.IMemberContext context, IList<XP.ParameterContext> parameters, IToken Convention, XP.DatatypeContext returnType)
        {
            bool isEntryPoint = false;
            bool hasConvention = false;
            if (context is XP.FuncprocContext fc)
            {
                isEntryPoint = string.Equals(fc.Id.GetText(), "start", StringComparison.OrdinalIgnoreCase);
            }

            context.Data.HasTypedParameter = false;
            context.Data.HasMissingReturnType = (returnType == null);
            if (!context.Data.HasMissingReturnType)
            {
                string rtype = returnType.GetText();
                if (string.Equals(rtype, "void", StringComparison.OrdinalIgnoreCase) ||
                    string.Equals(rtype, "system.void", StringComparison.OrdinalIgnoreCase))
                {
                    context.Data.MustBeVoid = true;
                }
            }
            if (Convention != null)
            {
                context.Data.HasClipperCallingConvention = (Convention.Type == XP.CLIPPER);
                hasConvention = true;
            }
            int paramCount = 0;
            if (parameters != null && parameters != null)
                paramCount = parameters.Count;
            // Function Foo or Function Foo() without convention
            if (paramCount == 0 && !hasConvention)
            {
                context.Data.HasClipperCallingConvention =
                    _options.HasOption(CompilerOption.ClipperCallingConvention, (XSharpParserRuleContext)context, PragmaOptions) && !isEntryPoint;
            }
            if (paramCount > 0)
            {
                var bHasTypedParameter = false;
                foreach (var par in parameters)
                {
                    if (par.Type != null || par.Self != null)
                    {
                        bHasTypedParameter = true;
                        break;
                    }
                }
                context.Data.HasTypedParameter = bHasTypedParameter;
                if (!context.Data.HasClipperCallingConvention && !isEntryPoint && !hasConvention && _options.HasOption(CompilerOption.UntypedAllowed, (XSharpParserRuleContext)context, PragmaOptions))
                    context.Data.HasClipperCallingConvention = !bHasTypedParameter;
                if (!bHasTypedParameter && context.Data.HasClipperCallingConvention)
                {
                    foreach (XP.ParameterContext par in parameters)
                    {
                        var name = par.Id.GetText();
                        CheckForFileWideVar(name, par, true);
                        CurrentMember.Data.AddField(name, XSharpSpecialNames.ClipperParamPrefix, par);
                    }
                }
            }
        }

        internal GenericNameSyntax MakeGenericName(string name, TypeSyntax type)
        {
            return _syntaxFactory.GenericName(SyntaxFactory.MakeIdentifier(name),
                           _syntaxFactory.TypeArgumentList(
                               SyntaxFactory.MakeToken(SyntaxKind.LessThanToken),
                               MakeSeparatedList(type),
                               SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken)
                               ));
        }

        private void implementNoClipCall(XP.IMemberContext context, ref ParameterListSyntax parameters, ref TypeSyntax dataType)
        {
            if (!context.Data.HasClipperCallingConvention)
                return;
            if (context.Data.HasMissingReturnType)
                dataType = UsualType;
            if (parameters.Parameters.Count > 0)
            {
                var defExpr = _syntaxFactory.EqualsValueClause(
                    SyntaxFactory.EqualsToken,
                    MakeDefault(UsualType));
                var @params = new List<ParameterSyntax>();
                for (int i = 0; i < parameters.Parameters.Count; i++)
                {
                    var parm = parameters.Parameters[i];
                    var par = _syntaxFactory.Parameter(
                          attributeLists: default, //attrlist,
                          modifiers: default,
                          type: UsualType,
                          identifier: parm.Identifier, @default: defExpr);
                    @params.Add(par);
                }
                parameters = MakeParameterList(@params);
            }
        }
        protected override void ImplementClipperAndPSZ(XP.IMemberWithBodyContext context,
            ref SyntaxList<AttributeListSyntax> attributes, ref ParameterListSyntax parameters, ref BlockSyntax body,
            ref TypeSyntax dataType)
        {
            var prc = (XSharpParserRuleContext)context;
            if (context.Data.HasTypedParameter && context.Data.HasClipperCallingConvention)
            {
                parameters = parameters.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_TypedParametersWithClipperCallingConvention));
                return;
            }
            var count = 0;
            count += context.Data.HasFormalParameters ? 1 : 0;
            count += context.Data.HasParametersStmt ? 1 : 0;
            count += context.Data.HasLParametersStmt ? 1 : 0;
            if (count > 1)
            {
                body = body.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ParametersWithDeclaredParameters));
                return;
            }
            List<string> parameternames = new List<String>();
            List<TypeSyntax> parameterTypes = new List<TypeSyntax>();
            if (_options.NoClipCall && body != null && !(context is XP.PropertyAccessorContext))
            {
                // Bring body back to a simple "throw null" Assign xnode so we will have line numbers and a [Source] button in the docs.
                var stmts = new List<StatementSyntax>();
                var stmt = _syntaxFactory.ThrowStatement(attributeLists: default,
                    SyntaxFactory.MakeToken(SyntaxKind.ThrowKeyword),
                    GenerateLiteralNull(),
                    SyntaxFactory.SemicolonToken);
                stmt.XNode = context.LinkTarget();
                stmts.Add(stmt);
                body = MakeBlock(stmts);
                context.Data.UsesPSZ = false;
            }
            if (context.Data.HasClipperCallingConvention)
            {
                // Create the ClipperCallingConventionAttribute for the method/function
                // using the names from the paramNames list
                // [ClipperCallingConvention(new string[] { "a", "b" })]
                // make sure that existing attributes are not removed!
                var names = new List<ExpressionSyntax>();
                if (parameters.Parameters.Count > 0)
                {
                    for (int i = 0; i < parameters.Parameters.Count; i++)
                    {
                        var parm = parameters.Parameters[i];
                        names.Add(GenerateLiteral(parm.Identifier.Text));
                    }
                }
                var attrs = _pool.Allocate<AttributeListSyntax>();
                attrs.AddRange(attributes); // Copy existing attributes
                attrs.Add(MakeClipperCallingConventionAttribute(names));
                attributes = attrs.ToList();
                _pool.Free(attrs);
            }

            if (context.Data.HasClipperCallingConvention || context.Data.UsesPSZ ||
                context.Data.HasThisForm ||
                context.Data.HasThisInCodeBlock ||
                _options.HasOption(CompilerOption.MemVars, (XSharpParserRuleContext)context, PragmaOptions))
            {
                var stmts = _pool.Allocate<StatementSyntax>();
                var finallystmts = _pool.Allocate<StatementSyntax>();
                if (context.Data.HasClipperCallingConvention && _options.NoClipCall)
                {
                    implementNoClipCall(context, ref parameters, ref dataType);
                    context.Data.HasClipperCallingConvention = false;
                }
                // If the code contains a THISFORM or THIS in a codeblock
                ImplementSpecialLocals(context, stmts);
                if (context.Data.HasClipperCallingConvention && !_options.NoClipCall)
                {
                    // Assuming the parameters are called oPar1 and oPar2 then the following code is generated
                    // LOCAL oPar1 := iif(Xs$Args:Length > 0,  Xs$Args[0], NIL) as USUAL
                    // LOCAL oPar2 := iif(Xs$Args:Length > 1,  Xs$Args[1], NIL) as USUAL
                    if (context.Data.HasParametersStmt || context.Data.HasLParametersStmt)
                    {
                        foreach (var field in context.Data.Fields.Values)
                        {
                            if (field.IsParameter && !parameternames.Contains(field.Name))
                            {
                                parameternames.Add(field.Name);
                                if (field.Context is XP.FoxlparameterContext flpc)
                                {
                                    var xt = FoxlparameterParts(flpc).XT;
                                    parameterTypes.Add(getDataType(xt != null ? FoxtypedeclParts(xt).Type : null));
                                }
                                else
                                {
                                    parameterTypes.Add(UsualType);
                                }
                            }
                        }
                    }
                    else
                    {
                        for (int i = 0; i < parameters.Parameters.Count; i++)
                        {
                            var parm = parameters.Parameters[i];
                            string name = parm.Identifier.Text;
                            parameternames.Add(name);
                            parameterTypes.Add(UsualType);
                        }
                    }
                    // Make sure Xs$Args is never NULL
                    // We use an IF statetement and not a conditional assignment
                    // because that saves an extra assignment.
                    var clipperArgs = GenerateSimpleName(XSharpSpecialNames.ClipperArgs);
                    if (context.Data.ParameterUsed)
                    {
                        var condition = _syntaxFactory.BinaryExpression(SyntaxKind.EqualsExpression, clipperArgs,
                                SyntaxFactory.MakeToken(SyntaxKind.EqualsEqualsToken), GenerateLiteralNull());

                        var args = MakeSeparatedList<ExpressionSyntax>();
                        var initializer = CreateArrayInitializer();

                        var expr = _syntaxFactory.ArrayCreationExpression(SyntaxFactory.MakeToken(SyntaxKind.NewKeyword), ArrayOfUsual, initializer);
                        var assignmentExpression = MakeSimpleAssignment(clipperArgs, expr);

                        var ifStatement = GenerateIfStatement(condition, GenerateExpressionStatement(assignmentExpression, (XSharpParserRuleContext)context, true));
                        stmts.Add(ifStatement);
                    }
                    // create PCount variable
                    var argLen = MakeSimpleMemberAccess(clipperArgs, GenerateSimpleName("Length"));
                    var decl = GenerateLocalDecl(XSharpSpecialNames.ClipperPCount, IntType, argLen);
                    decl.XGenerated = true;
                    stmts.Add(decl);
                    // Now Change argument to X$Args PARAMS USUAL[]
                    var newparameters = GetClipperParameters();
                    // do not generate locals for parameters declared with the PARAMETERS statement
                    if ((context.Data.HasFormalParameters || context.Data.HasLParametersStmt) && context.Data.ParameterUsed)
                    {
                        for (int i = 0; i < parameternames.Count; i++)
                        {
                            context.Data.UsesPCount = true;
                            var type = parameterTypes[i];
                            var name = parameternames[i];
                            decl = GenerateLocalDecl(name, type, GenerateGetClipperParam(GenerateLiteral(i + 1), prc));
                            decl.XGenerated = true;
                            var variable = decl.Declaration.Variables[0];
                            variable.XGenerated = true;
                            stmts.Add(decl);
                        }
                    }
                    // Copy error messages from the declared parameters (for example when default values are defined)
                    if (context.Data.HasFormalParameters && parameters.Parameters.Count > 0)
                    {
                        for (int i = 0; i < parameters.Parameters.Count; i++)
                        {
                            var parm = parameters.Parameters[i];
                            var diag = parm.GetDiagnostics();
                            if (diag.Length > 0)
                                newparameters = newparameters.WithAdditionalDiagnostics(diag);
                        }
                    }
                    parameters = newparameters;
                }
                if (body != null)
                {
                    FinallyClauseSyntax finallyClause = null;

                    if (context.Data.UsesPSZ)
                    {
                        // VAR Xs$PszList := List<IntPtr>{}
                        // and in the finally
                        // String2PszRelease(Xs$PszList)
                        var listOfIntPtr = _syntaxFactory.QualifiedName(GenerateQualifiedName(SystemQualifiedNames.CollectionsGeneric),
                            SyntaxFactory.DotToken,
                            MakeGenericName("List", IntPtrType));
                        var expr = CreateObject(listOfIntPtr, EmptyArgumentList());
                        stmts.Add(GenerateLocalDecl(XSharpSpecialNames.VoPszList, _impliedType, expr));
                        finallystmts.Add(GenerateExpressionStatement(
                                    GenerateMethodCall(
                                        XSharpQualifiedFunctionNames.PszRelease,
                                        MakeArgumentList(MakeArgument(GenerateSimpleName(XSharpSpecialNames.VoPszList))), true), null));
                    }
                    if (parameternames.Count > 0 && CurrentMember.Data.ParameterAssign)
                    {
                        var updatestmt = GenerateGetClipperByRefAssignParam(parameternames, context.Data, (XSharpParserRuleContext)context);
                        finallystmts.Add(updatestmt);

                    }
                    if (_options.HasOption(CompilerOption.MemVars, (XSharpParserRuleContext)context, PragmaOptions) && body.Statements.Count > 0)
                    {
                        // VAR Xs$PrivatesLevel := XSharp.RT.Functions.__MemVarInit()
                        // in the finally
                        // XSharp.RT.Functions.__MemVarRelease(Xs$PrivatesLevel)
                        var expr = GenerateMethodCall(XSharpQualifiedFunctionNames.MemVarInit, EmptyArgumentList(), true);
                        var decl = GenerateLocalDecl(XSharpSpecialNames.PrivatesLevel, _impliedType, expr);
                        stmts.Add(decl);
                        var arg = MakeArgument(GenerateSimpleName(XSharpSpecialNames.PrivatesLevel));
                        expr = GenerateMethodCall(XSharpQualifiedFunctionNames.MemVarRelease, MakeArgumentList(arg), true);
                        finallystmts.Add(GenerateExpressionStatement(expr, (XSharpParserRuleContext)context, true));
                        context.Data.HasMemVarLevel = true;
                    }
                    if (finallystmts.Count > 0)
                    {
                        finallyClause = _syntaxFactory.FinallyClause(
                            SyntaxFactory.MakeToken(SyntaxKind.FinallyKeyword),
                            MakeBlock(finallystmts));
                    }
                    // TRY
                    //    original body
                    // FINALLY                                             < == Always
                    //    CompilerServices.String2PszRelease(Xs$PszList)   < == only for HasPsz(), otherwise empty
                    //    Assign Byref params back to Xs$Args
                    //    and XSharp.RT.Functions.__MemVarRelease(Xs$PrivatesLevel)
                    // END TRY

                    var tryStmt = finallyClause == null ? (StatementSyntax)body :
                        _syntaxFactory.TryStatement(
                            attributeLists: default,
                        SyntaxFactory.MakeToken(SyntaxKind.TryKeyword),
                        body,
                        null,
                        finallyClause);
                    stmts.Add(tryStmt);
                    body = MakeBlock(stmts);
                }
                _pool.Free(stmts);
                _pool.Free(finallystmts);
            }
            // Add missing return type when needed. OBJECT or USUAL depending on the dialect.
            if (context.Data.HasMissingReturnType && !context.Data.MustBeVoid)
            {
                dataType = DefaultType();
            }
        }

        private ExpressionSyntax GenerateSubtractOne(ExpressionSyntax expr)
        {
            var lit = GenerateLiteral(1);
            expr = _syntaxFactory.BinaryExpression(SyntaxKind.SubtractExpression, expr, SyntaxFactory.MakeToken(SyntaxKind.MinusToken), lit);
            return expr;
        }
        private ExpressionSyntax GenerateAddOne(ExpressionSyntax expr)
        {
            var lit = GenerateLiteral(1);
            expr = _syntaxFactory.BinaryExpression(SyntaxKind.AddExpression, expr, SyntaxFactory.MakeToken(SyntaxKind.PlusToken), lit);
            return expr;
        }

        private ExpressionSyntax _GenerateString2Psz(XSharpParserRuleContext context, ExpressionSyntax expr)
        {
            if (CurrentEntity?.isScript() == true)
            {
                NameSyntax pszlist = GenerateSimpleName(XSharpSpecialNames.ScriptVoPszList);
                var argList = MakeArgumentList(MakeArgument(expr), MakeArgument(pszlist));
                expr = GenerateMethodCall(
                    XSharpQualifiedFunctionNames.String2Psz,
                    argList, true);
                var args = MakeArgumentList(MakeArgument(expr));
                expr = CreateObject(this.PszType, args);
                return expr;
            }
            if (CurrentMember != null)
            {
                CurrentMember.Data.UsesPSZ = true;
                NameSyntax pszlist = GenerateSimpleName(XSharpSpecialNames.VoPszList);
                var argList = MakeArgumentList(MakeArgument(expr), MakeArgument(pszlist));
                expr = GenerateMethodCall(
                    XSharpQualifiedFunctionNames.String2Psz,
                    argList, true);
                var args = MakeArgumentList(MakeArgument(expr));
                expr = CreateObject(this.PszType, args);
                expr.XIsString2Psz = true;
                return expr;
            }
            expr = CreateObject(ObjectType, EmptyArgumentList());
            expr.XIsString2Psz = true;
            expr = expr.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.WRN_String2PszMustBeAssignedToLocal));
            return expr;
        }

        private bool GenerateString2Psz(XP.MethodCallContext context, XP.ArgumentListContext argListContext, string name)
        {
            // this will only happen when the VO or Vulcan dialect is selected, so we can use the psz type here
            // and the reference to the String2Psz() in the Vulcan Runtime.
            ArgumentListSyntax argList;
            ExpressionSyntax expr;
            if (argListContext != null)
            {
                argList = argListContext.Get<ArgumentListSyntax>();
            }
            else
            {
                argList = EmptyArgumentList();
            }
            if (CurrentEntity != null)
            {
                // Add reference to compiler generated List<IntPtr> to the argList
                if (argList.Arguments.Count != 1)
                {
                    expr = GenerateNIL().WithAdditionalDiagnostics(
                        new SyntaxDiagnosticInfo(ErrorCode.ERR_BadArgCount, name, argList.Arguments.Count));
                    context.Put(expr);
                }
                else
                {
                    var result = _GenerateString2Psz(context, argList.Arguments[0].Expression);
                    context.Put(result);
                }
                return true;
            }
            else
            {
                return false;
            }
        }

        protected ExpressionSyntax GenerateGetClipperParam(ExpressionSyntax expr, XSharpParserRuleContext context)
        {
            // Note that the expr must result into a 1 based offset or (with /az) a 0 based offset
            // XS$PCount > ..
            BinaryExpressionSyntax cond;
            expr.XGenerated = true;
            if (CurrentMember != null)
                CurrentMember.Data.UsesPCount = true;
            // no changes to expr for length comparison, even with /az
            cond = _syntaxFactory.BinaryExpression(
                                SyntaxKind.GreaterThanOrEqualExpression,
                                GenerateSimpleName(CurrentEntity?.isScript() != true ? XSharpSpecialNames.ClipperPCount : XSharpSpecialNames.ScriptClipperPCount),
                                SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken),
                                expr);
            // XS$Args[..]
            if (_options.HasOption(CompilerOption.ArrayZero, context, PragmaOptions))
            {
                // adjust array offset when compiling with /az
                expr = GenerateSubtractOne(expr);
                expr.XGenerated = true;
            }
            var indices = _pool.AllocateSeparated<ArgumentSyntax>();
            indices.Add(MakeArgument(expr));
            var left = _syntaxFactory.ElementAccessExpression(
                GenerateSimpleName(CurrentEntity?.isScript() != true ? XSharpSpecialNames.ClipperArgs : XSharpSpecialNames.ScriptClipperArgs),
                _syntaxFactory.BracketedArgumentList(
                    SyntaxFactory.OpenBracketToken,
                    indices,
                    SyntaxFactory.CloseBracketToken));

            var result = MakeConditional(cond, left, GenerateNIL());
            result.XGenerated = true;
            _pool.Free(indices);
            return result;
        }
        private StatementSyntax GenerateGetClipperByRefAssignParam(List<string> paramNames, MemberData data, XSharpParserRuleContext context)
        {
            // Note that the expr must result into a 1 based offset or (with /az) a 0 based offset
            // XS$PCount > ..
            var localnames = new List<string>();
            localnames.AddRange(paramNames);
            localnames.Reverse();
            var index = localnames.Count;
            StatementSyntax last = null;
            var indices = _pool.AllocateSeparated<ArgumentSyntax>();
            foreach (var paramName in localnames)
            {
                var info = data.GetField(paramName);
                if (info == null || info.IsWritten)
                {
                    ExpressionSyntax expr = GenerateLiteral(index);
                    BinaryExpressionSyntax cond;
                    // no changes to expr for length comparison, even with /az
                    cond = _syntaxFactory.BinaryExpression(
                                        SyntaxKind.GreaterThanOrEqualExpression,
                                        GenerateSimpleName(XSharpSpecialNames.ClipperPCount),
                                        SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken),
                                        expr);
                    // XS$Args[..]
                    if (_options.HasOption(CompilerOption.ArrayZero, context, PragmaOptions))
                    {
                        // adjust array offset when compiling with /az
                        expr = GenerateSubtractOne(expr);
                    }
                    indices.Clear();
                    indices.Add(MakeArgument(expr));
                    var left = _syntaxFactory.ElementAccessExpression(
                        GenerateSimpleName(XSharpSpecialNames.ClipperArgs),
                        _syntaxFactory.BracketedArgumentList(
                            SyntaxFactory.OpenBracketToken,
                            indices,
                            SyntaxFactory.CloseBracketToken));
                    ExpressionSyntax right;

                    if (data.HasParametersStmt)
                    {
                        right = GenerateSimpleName(XSharpSpecialNames.MemVarPrefix + "->" + paramName);
                    }
                    else
                    {
                        right = GenerateSimpleName(paramName);
                    }
                    var assign = GenerateExpressionStatement(MakeSimpleAssignment(left, right), context);
                    if (last != null)
                    {
                        var list = new List<StatementSyntax>() { assign, last };
                        var block = MakeBlock(list);
                        block.XGenerated = true;
                        last = GenerateIfStatement(cond, block, null);
                        last.XGenerated = true;
                    }
                    else
                    {
                        last = GenerateIfStatement(cond, assign, null);
                        last.XGenerated = true;
                    }
                }
                index -= 1;
            }
            _pool.Free(indices);
            return last;
        }

        private bool GenerateClipCallFunc(XP.MethodCallContext context, XP.ArgumentListContext argListContext, string name)
        {
            ArgumentListSyntax argList;
            ExpressionSyntax expr;
            if (argListContext != null)
            {
                argList = argListContext.Get<ArgumentListSyntax>();
            }
            else
            {
                argList = EmptyArgumentList();
            }
            if (name == XSharpIntrinsicNames.ClipperArgs)
            {
                context.Put(GenerateSimpleName(CurrentEntity?.isScript() != true ? XSharpSpecialNames.ClipperArgs : XSharpSpecialNames.ScriptClipperArgs));
                return true;
            }
            if (name == XSharpIntrinsicNames.ArgCount)
            {
                // Number of declared arguments in the function/methods
                if (CurrentMember != null)
                {
                    var currEnt = this.CurrentMember;
                    int argCount = 0;
                    if (currEnt != null && currEnt.Params != null)
                    {
                        argCount = currEnt.Params._Params.Count;
                    }
                    expr = GenerateLiteral(argCount);
                }
                else
                {
                    expr = GenerateLiteral(0);
                }
                if (argList.Arguments.Count != 0)
                {
                    expr = expr.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_BadArgCount, name, argList.Arguments.Count));
                }
                context.Put(expr);
                return true;

            }
            if (name == XSharpIntrinsicNames.PCount)
            {
                if (_options.NoClipCall)
                {
                    var currEnt = this.CurrentMember;
                    int argCount = 0;
                    if (currEnt != null && currEnt.Params != null)
                    {
                        argCount = currEnt.Params._Params.Count;
                    }
                    expr = GenerateLiteral(argCount);
                    context.Put(expr);
                }
                else
                {
                    if (CurrentMember != null)
                    {
                        CurrentMember.Data.UsesPCount = true;
                    }
                    expr = GenerateSimpleName(CurrentEntity?.isScript() != true ? XSharpSpecialNames.ClipperPCount : XSharpSpecialNames.ScriptClipperPCount);
                    if (argList.Arguments.Count != 0)
                    {
                        expr = expr.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_BadArgCount, name, argList.Arguments.Count));
                    }
                    expr.XGenerated = true;
                    context.Put(expr);
                }
                return true;
            }
            else
            {
                if (argList.Arguments.Count != 1)
                {
                    expr = GenerateNIL().WithAdditionalDiagnostics(
                        new SyntaxDiagnosticInfo(ErrorCode.ERR_BadArgCount, name, argList.Arguments.Count));
                    context.Put(expr);
                    return true;
                }
                if (_options.NoClipCall)
                {
                    expr = GenerateNIL();
                    context.Put(expr);
                }
                else
                {
                    context.Put(GenerateGetClipperParam(argList.Arguments[0].Expression, context));
                }
                return true;
            }
        }

        public override void EnterMethod([NotNull] XP.MethodContext context)
        {
            base.EnterMethod(context);
            if (context.XsOrigin != null)
            {
                var (parameters, convention, returnType) = ClipperInputs(context.XsOrigin);
                Check4ClipperCC(context, parameters, convention, returnType);
            }
            else
            {
                Check4ClipperCC(context, context.ParamList?._Params, context.CC?.Convention, context.ReturnType);
            }
            switch (context.RealType)
            {
                case XP.ACCESS:
                case XP.ASSIGN:
                    context.Data.HasClipperCallingConvention = false;
                    context.Data.HasTypedParameter = true;          // this will set all missing types to USUAL
                    break;
                case XP.METHOD:
                    if (_options.VoInitAxitMethods && !context.isInInterface())
                    {
                        var idName = context.XsOrigin != null ? MethodName(context.XsOrigin) : context.Id.GetText();
                        if (XSharpString.Equals(idName, XSharpIntrinsicNames.InitMethod)
                            || XSharpString.Equals(idName, XSharpIntrinsicNames.AxitMethod))
                        {
                            context.Data.MustBeVoid = true;
                            context.Data.IsInitAxit = true;
                        }
                    }
                    break;
                default:
                    break;
            }
        }
        public override void EnterFuncproc([NotNull] XP.FuncprocContext context)
        {
            base.EnterFuncproc(context);
            if (context.XsOrigin != null)
            {
                var (parameters, convention, returnType) = ClipperInputs(context.XsOrigin);
                Check4ClipperCC(context, parameters, convention, returnType);
                return;
            }
            Check4ClipperCC(context, context.ParamList?._Params, context.CC?.Convention, context.ReturnType);
        }

        public override void EnterConstructor([NotNull] XP.ConstructorContext context)
        {
            base.EnterConstructor(context);
            if (context.XsOrigin != null)
            {
                var (parameters, convention, _) = ClipperInputs(context.XsOrigin);
                Check4ClipperCC(context, parameters, convention, null);
                return;
            }
            Check4ClipperCC(context, context.ParamList?._Params, context.CC?.Convention, null);
        }

        public override void EnterVodll([NotNull] XP.VodllContext context)
        {
            base.EnterVodll(context);
            var parts = context.XsOrigin != null ? VodllParts(context.XsOrigin) : DllParts.Of(context);
            Check4ClipperCC(context, parts.Parameters, parts.Convention, parts.Type);
        }
        public override void EnterDelegate_([NotNull] XP.Delegate_Context context)
        {
            base.EnterDelegate_(context);
            if (context.XsOrigin != null)
            {
                var (parameters, convention, returnType) = ClipperInputs(context.XsOrigin);
                Check4ClipperCC(context, parameters, convention, returnType);
                return;
            }
            Check4ClipperCC(context, context.ParamList?._Params, context.CallingConvention?.Convention, context.ReturnType);
        }

        #endregion

        #region Literals

        protected ExpressionSyntax GenerateVOArrayInitializer([NotNull] XP.ArraysubContext arraysub)
        {
            var args = new List<ArgumentSyntax>();
            foreach (var index in arraysub._ArrayIndex)
            {
                args.Add(MakeArgument(index.Get<ExpressionSyntax>()));
            }
            var initializer = GenerateMethodCall(
                XSharpQualifiedFunctionNames.ArrayNew,
                MakeArgumentList(args.ToArray()), true);
            initializer.XNode = arraysub.LinkTarget();
            return initializer;
        }


        public override void ExitLiteralArray([NotNull] XP.LiteralArrayContext context)
        {
            ExpressionSyntax expr;
            var (typeContext, elements) = context.XsOrigin != null ? LiteralArrayParts(context.XsOrigin) : (context.Type, context._Elements);
            // detect typed arrays.
            // <LONG> {...} indicates an array of type LONG -> Handled by base class
            if (typeContext != null)
            {
                base.ExitLiteralArray(context);
                return;
            }
            // when no type is specified and the dialect VO or Vulcan the type is USUAL
            TypeSyntax type = UsualType;
            SeparatedSyntaxList<ExpressionSyntax> exprs;
            if ((elements?.Count ?? 0) > 0)
            {
                // Literal array with optional elements.
                // ExitArrayElement has left the CsNode empty for missing Expressions
                var l = _pool.AllocateSeparated<ExpressionSyntax>();
                foreach (var item in elements)
                {
                    if (l.Count > 0)
                        l.AddSeparator(SyntaxFactory.CommaToken);
                    var itemExpr = item.XsOrigin != null ? ArrayElementExpr(item.XsOrigin) : item.Expr;
                    if (itemExpr != null)
                        l.Add(itemExpr.Get<ExpressionSyntax>());
                    else
                        l.Add(GenerateNIL());

                }
                exprs = l.ToList();
                _pool.Free(l);
            }
            else
            {
                exprs = default(SeparatedSyntaxList<ExpressionSyntax>);
            }
            var initializer = CreateArrayInitializer(exprs);
            expr = _syntaxFactory.ArrayCreationExpression(SyntaxFactory.MakeToken(SyntaxKind.NewKeyword),
                _syntaxFactory.ArrayType(type,
                MakeList(_syntaxFactory.ArrayRankSpecifier(
                    SyntaxFactory.OpenBracketToken,
                    MakeSeparatedList<ExpressionSyntax>(
                        _syntaxFactory.OmittedArraySizeExpression(SyntaxFactory.MakeToken(SyntaxKind.OmittedArraySizeExpressionToken))),
                    SyntaxFactory.CloseBracketToken))),
                initializer);
            context.Put(CreateObject(ArrayType, MakeArgumentList(MakeArgument(expr))));

        }
        protected override void PutLiteralValue(XP.LiteralValueContext context, IToken token)
        {
            string[] args;

            // Map some literals to static member access or static method calls
            // Or add a cast to help overload resolution
            ArgumentSyntax arg0, arg1, arg2;
            ExpressionSyntax expr = null;
            switch (token.Type)
            {
                case XP.NIL:
                    expr = GenerateNIL();
                    break;
                case XP.NULL_PTR:
                    expr = MakeCastTo(PtrType, GenerateLiteralNull());
                    break;
                case XP.NULL_PSZ:
                    expr = MakeDefault(PszType);
                    break;
                case XP.NULL_ARRAY:
                    expr = MakeDefault(ArrayType);
                    break;
                case XP.NULL_FOX:
                    expr = GenerateQualifiedName(SystemQualifiedNames.DBNullValue);
                    break;
                case XP.NULL_CODEBLOCK:
                    expr = MakeDefault(CodeblockType);
                    break;
                case XP.NULL_DATE:
                    expr = GenerateMethodCall(XSharpQualifiedFunctionNames.NullDate, EmptyArgumentList(), true);
                    break;
                case XP.NULL_SYMBOL:
                    expr = MakeDefault(SymbolType);
                    break;
                case XP.BINARY_CONST:
                    base.PutLiteralValue(context, token);
                    expr = context.Get<ExpressionSyntax>();
                    expr = CreateObject(BinaryType, MakeArgumentList(MakeArgument(expr)));

                    break;
                case XP.DATE_CONST:
                    var elements = DecodeDateConst(token.Text);
                    if (elements != null)
                    {
                        arg0 = MakeArgument(GenerateLiteral(elements[0]));
                        arg1 = MakeArgument(GenerateLiteral(elements[1]));
                        arg2 = MakeArgument(GenerateLiteral(elements[2]));
                        expr = CreateObject(DateType, MakeArgumentList(arg0, arg1, arg2));
                    }
                    break;
                // handled in base class
                // case XP.DATETIME_CONST:
                case XP.SYMBOL_CONST:
                    // call helper method that will create a symbol for the symboltable
                    expr = GenerateLiteralSymbol(token.Text);
                    break;
                case XP.REAL_CONST:
                    var text = token.Text;
                    if (text[0] == '$')
                    {
                        var dec = GenerateLiteral(token, context);
                        if (!(CurrentEntity is XP.VodefineContext))
                        {
                            arg0 = MakeArgument(dec);
                            expr = CreateObject(CurrencyType, MakeArgumentList(arg0));
                        }
                        else
                        {
                            expr = dec;
                        }
                    }
                    else if (_options.HasOption(CompilerOption.FloatConstants, context, PragmaOptions) && !(CurrentEntity is XP.VodefineContext))
                    {
                        // check to see if the token contains an 'S', 'D' or 'M'. In that case leave as is, since the user has specified
                        // single, double or decimal or currency
                        if (text.IndexOfAny("sdmSDM".ToCharArray()) == -1)
                        {
                            args = text.Split('.');
                            if (args.Length == 2)
                            {
                                int dec = args[1].Length;
                                arg0 = MakeArgument(GenerateLiteral(token, context));
                                arg1 = MakeArgument(GenerateLiteral("0", 0));
                                arg2 = MakeArgument(GenerateLiteral(dec.ToString(), dec));
                                expr = CreateObject(FloatType, MakeArgumentList(arg0, arg1, arg2));
                            }
                        }
                    }
                    break;
            }
            if (expr != null)
            {
                context.Put(expr);
                return;
            }
            base.PutLiteralValue(context, token);
        }
        protected override void PutParserLiteralValue(XP.ParserLiteralValueContext context, string sourceText, bool hasHours)
        {
            if (!hasHours)
            {
                var elements = DecodeDateConst(sourceText);
                if (elements != null)
                {
                    var arg0 = MakeArgument(GenerateLiteral(elements[0]));
                    var arg1 = MakeArgument(GenerateLiteral(elements[1]));
                    var arg2 = MakeArgument(GenerateLiteral(elements[2]));
                    var expr = CreateObject(DateType, MakeArgumentList(arg0, arg1, arg2));
                    context.Put(expr);
                    return;
                }
            }
            base.PutParserLiteralValue(context, sourceText, hasHours);
        }

        #endregion
        #region Codeblocks
        public override void ExitCodeblock([NotNull] XP.CodeblockContext context)
        {
            base.ExitCodeblock(context);
            if (IsCodeblock(context))
            {
                var expr = context.Get<ExpressionSyntax>();
                expr = MakeCastTo(CodeblockType, expr);
                context.Put(expr);
            }
        }

        public override void ExitCodeblockCode([NotNull] XP.CodeblockCodeContext context)
        {
            // Convert everything to a stmt block when it is a real codeblock and "just" an expression
            // so it is easier to fix Void expressions as last expression in the list
            base.ExitCodeblockCode(context);
            if (context.CsNode is not BlockSyntax)
            {
                // No need to do anything. We now support codeblocks with an expression body
                /*
                var cbc = context.Parent as XP.CodeblockContext;
                if (cbc?.lambda == null)
                {
                    if (cbc?.LambdaParamList == null || cbc?.LambdaParamList.ImplicitParams != null)
                    {
                        block = MakeBlock(GenerateReturn((ExpressionSyntax)context.CsNode));
                        context.Put(block);
                    }
                }
                */
            }
            var (expr, stmtBlk, exprList) = context.XsOrigin != null
                ? CodeblockCodeParts(context.XsOrigin)
                : (context.Expr, context.StmtBlk, context.ExprList);
            if (expr == null && exprList == null && stmtBlk == null)
            {
                // empty codeblock ?
                var cbcontext = context.Parent as XP.CodeblockContext;
                if (cbcontext != null && IsCodeblock(cbcontext))
                {
                    //block = MakeBlock(GenerateReturn(GenerateNIL()));
                    //context.Put(block);
                    // We now support codeblocks with an expression body
                    context.Put(GenerateNIL());
                }
            }
        }
        #endregion

        #region Workarea and Macro
        public override void ExitFielddecl([NotNull] XP.FielddeclContext context)
        {
            var stmt = GenerateEmptyStatement();
            context.SetSequencePoint();
            context.Put(stmt);
            return;
        }
        public override void EnterFielddecl([NotNull] XP.FielddeclContext context)
        {
            // register field names with current entity
            // so we can check for the field name in the ExitNameExpr method
            string alias = "";
            var (fields, aliasName) = FielddeclParts(context);
            if (aliasName != null)
                alias = aliasName.GetText();
            else
                alias = context.Start.Text;
            if (CurrentEntity != null)
            {
                foreach (var field in fields)
                {
                    var name = field.GetText();
                    addFieldOrMemvar(name, alias, field, context.Start);
                }
            }
        }

        public CSharpSyntaxNode GenerateAliasedExpression(
            [NotNull] XSharpParserRuleContext context,
            ExpressionSyntax wa, ExpressionSyntax expr)
        {
            // Adjust the expression that is evaluated in the other workarea
            /*
              | ( Id=identifier | LPAREN Alias=expression RPAREN)
                       ALIAS ( (LPAREN Expr=expression RPAREN)
                      | Expr=expression )
            */
            // there are 4 variations:
            // workarea = Id or Alias
            // expression between parens or not
            //
            // assignments in the RHS are handled in the ExitAssignmentExpression
            var lambda = expr is AssignmentExpressionSyntax;
            if (!lambda)
            {
                var push = GenerateMethodCall(XSharpQualifiedFunctionNames.PushWorkarea, MakeArgumentList(MakeArgument(wa)), true);
                var pop = GenerateMethodCall(XSharpQualifiedFunctionNames.PopWorkarea, EmptyArgumentList(), true);
                var pushStmt = GenerateExpressionStatement(push, context, true);
                var popStmt = GenerateExpressionStatement(pop, context, true);
                // we mark the popStmt as generated so there is no extra stop in the debugger.
                // we do not mark the pushStmt as generated, so a select to an invalid workarea will show the right line number
                if (context.Parent.Parent.Parent is XP.ExpressionStmtContext)
                {
                    // context.Parent is always a primaryexpression
                    // if context.Parent.Parent is a Expressionstatement then we do not have
                    // save the return value of the expression
                    pushStmt.XNode = wa.XNode;
                    popStmt.XNode = expr.XNode;
                    var list = new List<StatementSyntax>() { pushStmt, GenerateExpressionStatement(expr, context), popStmt };
                    return MakeBlock(list);
                }
            }
            // Convert to generic method call that takes care of switching workareas
            // alias can be a literal, or variable
            // __AreaEval ( alias, { => Expr })
            expr = _syntaxFactory.ParenthesizedLambdaExpression(
                    attributeLists: default, // TODO nvk
                    modifiers: default,
                    returnType: null, // TODO nvk
                    parameterList: EmptyParameterList(),
                    arrowToken: SyntaxFactory.MakeToken(SyntaxKind.EqualsGreaterThanToken),
                    block: null,
                    expressionBody: expr);
            var args = MakeArgumentList(MakeArgument(wa), MakeArgument(expr));
            var mcall = GenerateMethodCall(XSharpQualifiedFunctionNames.AreaEval, args);
            context.Put(mcall);
            return mcall;
        }

        public override void ExitAliasedMemvar([NotNull] XP.AliasedMemvarContext context)
        {
            // | MEMVAR ALIAS VarName=identifier   #aliasedMemvar        // MEMVAR->Name
            string field = context.VarName.GetText();
            var name = GenerateSimpleName(XSharpSpecialNames.MemVarPrefix + "->" + field);
            context.Put(name);
            return;
        }

        public override void ExitAliasedExpression([NotNull] XP.AliasedExpressionContext context)
        {
            context.Put(AliasExpressionPart(context).Get<CSharpSyntaxNode>());
            context.XSharpRuntime = _options.XSharpRuntime;
        }

        public override void ExitAliasedField([NotNull] XP.AliasedFieldContext context)
        {
            /*
            | FIELD ALIAS (Alias=identifier ALIAS)? Field=identifier    #aliasedField		      // _FIELD->CUSTOMER->NAME is equal to CUSTOMER->NAME
            | Alias=identifier ALIAS Field=identifier                   #aliasedField		      // CUSTOMER->NAME,
            | LPAREN Area=identifier RPAREN ALIAS Field=identifier      #aliasedField		      // (nCust)->NAME
            */
            var (aliasId, area, field) = AliasedFieldParts(context);
            var fldName = field.GetText();
            if (area != null)
            {
                // 3rd syntax, Area is an identifier, (area)->Name
                var id = GenerateIdentifier(area);
                area.Put(id);
                context.Put(GenerateFieldGetWa(context, id, GenerateLiteral(fldName)));
            }
            else
            {
                //_FIELD->NAME, CUSTOMER-NAME, _FIELD->CUSTOMER->NAME
                if (aliasId == null)
                {
                    var info = new MemVarFieldInfo(fldName, "", context, filewidepublic: false);
                    context.Put(MakeMemVarField(info));
                }
                else
                {
                    var alias = aliasId.GetText();
                    var info = new MemVarFieldInfo(fldName, alias, context, filewidepublic: false);
                    context.Put(MakeMemVarField(info));
                }
            }
            return;
        }
        public override void ExitAliasedFieldLate([NotNull] XP.AliasedFieldLateContext context)
        {
            /*
                    | Alias=identifier              ALIAS AMP Field=expression  #aliasedFieldLate	    // CUSTOMER->&fldName
                    | FIELD ALIAS (Alias=identifier ALIAS)? AMP Field=expression #aliasedFieldLate	  // _FIELD->CUSTOMER->&fldName or _FIELD->&fldName
                    | LPAREN Area=identifier RPAREN ALIAS AMP Field=expression  #aliasedFieldLate	    // (nCust)->&fldName

            */
            var (_, area, field) = AliasedFieldLateParts(context);
            var fieldName = field.Get<ExpressionSyntax>();
            if (area != null)
            {
                // 3rd syntax, Area is an identifier, (area)->Name
                var id = GenerateIdentifier(area);
                area.Put(id);
                context.Put(GenerateFieldGetWa(context, id, fieldName));
            }
            else
            {
                context.Put(GenerateFieldGet(context, LateFieldAlias(context), fieldName));
            }
        }

        public override void ExitAliasedExpr([NotNull] XP.AliasedExprContext context)
        {
            /*
            | ( Id=identifier | LPAREN Alias=expression RPAREN)
                ALIAS ( (LPAREN Expr=expression RPAREN) | Expr=expression )
           */
            if (_options.HasOption(CompilerOption.MemVars, context, PragmaOptions) && CurrentMember != null)
            {
                CurrentMember.Data.HasMemVars = true;
            }
            ExpressionSyntax alias;
            var (id, aliasExpr, expression) = AliasedExprParts(context);
            // check if Expr is simple name

            if (expression.IsIdentifier())
            {
                string varName = expression.GetText();
                // assume it is a field
                var info = new MemVarFieldInfo(varName, "", context, filewidepublic: false);
                if (id != null || aliasExpr.IsIdentifier())
                {
                    string area;
                    if (id != null)
                        area = id.GetText();
                    else
                        area = aliasExpr.GetText();
                    info = new MemVarFieldInfo(varName, area, context, filewidepublic: false);
                    context.Put(MakeMemVarField(info));
                }
                else
                {
                    var fldGet = MakeMemVarField(info);
                    alias = aliasExpr.Get<ExpressionSyntax>();
                    var aexpr = GenerateAliasedExpression(
                                context,
                                alias,     // workarea
                                fldGet // expression
                                );

                    context.Put(aexpr);
                }
                return;
            }

            else
            {
                if (id != null)
                {
                    alias = GenerateLiteral(id.GetText());
                }
                else if (aliasExpr.IsIdentifier())
                {
                    alias = GenerateSimpleName(aliasExpr.GetText());
                }
                else
                {
                    alias = aliasExpr.Get<ExpressionSyntax>();
                }
                var expr = GenerateAliasedExpression(
                            context,
                            alias,     // workarea
                            expression.Get<ExpressionSyntax>() // expression
                        );
                context.Put(expr);
            }
        }
        public override void ExitMacro([NotNull] XP.MacroContext context)
        {
            // & LPAREN expression RPAREN
            if (_options.HasOption(CompilerOption.MemVars, context, PragmaOptions) && CurrentMember != null)
            {
                CurrentMember.Data.HasMemVars = true;
            }
            ExpressionSyntax expr;
            expr = MacroPart(context).Get<ExpressionSyntax>();
            var args = MakeArgumentList(MakeArgument(expr));
            context.SetSequencePoint();
            string methodName = XSharpQualifiedFunctionNames.Evaluate;
            expr = GenerateMethodCall(methodName, args, true);
            context.Put(expr);
            return;
        }
        public override void ExitMacroName([NotNull] XP.MacroNameContext context)
        {
            // &identifierName
            var nameContext = MacroNamePart(context);
            if (_options.HasOption(CompilerOption.MemVars, context, PragmaOptions) && CurrentMember != null)
            {
                CurrentMember.Data.HasMemVars = true;
            }
            context.SetSequencePoint();
            if (_options.HasOption(CompilerOption.MemVars, context, PragmaOptions) && nameContext.GetText().IndexOf('.') > 0)
            {
                var id = getMacroNameExpression(nameContext);
                var expr = GenerateMemVarGet(context, id);
                context.Put(expr);
            }
            else
            {
                var name = nameContext.Get<IdentifierNameSyntax>();
                var args = MakeArgumentList(MakeArgument(name));
                string methodName = XSharpQualifiedFunctionNames.Evaluate;
                var expr = GenerateMethodCall(methodName, args, true);
                context.Put(expr);
            }
            return;
        }
        public override void ExitAccessMemberLate([NotNull] XP.AccessMemberLateContext context)
        {
            if (context.XsOrigin != null)
            {
                var (leftContext, op, name, rightContext) = AccessMemberLateParts(context.XsOrigin);
                PutAccessMemberLate(context, leftContext, op, name, rightContext);
            }
            else
            {
                PutAccessMemberLate(context, context.Left, context.Op, context.Name, context.Right);
            }
        }

        private void PutAccessMemberLate(XP.AccessMemberLateContext context, XP.ExpressionContext leftContext, IToken op, XP.IdentifierNameContext name,
            XP.ExpressionContext rightContext)
        {
            // expression:&(expression)
            // or expression:&name
            // needs to translate to either IVarGet() or IVarPut() when the parent is a assignment expression
            if (_options.HasOption(CompilerOption.MemVars, context, PragmaOptions) && CurrentMember != null)
            {
                CurrentMember.Data.HasMemVars = true;
            }
            ExpressionSyntax left;
            if (op.Type == XP.COLONCOLON)
            {
                left = GenerateSelf();
            }
            else if (leftContext != null)
            {
                left = leftContext.Get<ExpressionSyntax>();
            }
            else
            {
                // in with block?
                var parent = FindWithBlock(context);
                if (parent is XP.WithBlockContext wb)
                {
                    left = GenerateSimpleName(wb.VarName);
                }
                else if (_options.Dialect == XSharpDialect.FoxPro && _options.HasOption(CompilerOption.LateBinding, context, PragmaOptions))
                {
                    // replace the lhs with a call to a special runtime function
                    left = GenerateMethodCall(ReservedNames.FoxGetWithExpression, true);
                }
                else
                {
                    left = GenerateLiteral(0);
                    if (_options.Dialect == XSharpDialect.FoxPro)
                    {
                        left = left.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_FoxMissingWithStatement));
                    }
                    else
                    {
                        left = left.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_MissingWithStatement));
                    }
                }
            }
            ExpressionSyntax right;
            // we either have a simple name or an expression between parens
            if (name != null)
            {
                right = getMacroNameExpression(name);
            }
            else
            {
                right = rightContext.Get<ExpressionSyntax>();
            }
            var args = MakeArgumentList(MakeArgument(left), MakeArgument(right));
            string methodName = XSharpQualifiedFunctionNames.IVarGet;
            var ivarget = GenerateMethodCall(methodName, args, true);
            context.Put(ivarget);

        }
        #endregion

        #region Conversions and Typecasts
        public override void ExitVoConversionExpression([NotNull] XP.VoConversionExpressionContext context)
        {

            // Special case for PSZ(..)
            // PSZ("String") becomes String2Psz("String")
            // USUAL(<expr>) gets simplified to <expr>
            var (_, xtype, operand) = context.XsOrigin != null ? VoConversionParts(context.XsOrigin) : (context.Type, context.XType, context.Expr);
            if (xtype != null)
            {
                switch (xtype.Token.Type)
                {
                    case XP.PSZ:
                        ExpressionSyntax expr;
                        if (GenerateLiteralPsz(operand, out expr))
                        {
                            context.Put(expr);
                            return;
                        }
                        break;
                    case XP.USUAL:
                        // no typecast needed
                        context.Put(operand.Get<ExpressionSyntax>());
                        return;
                }
            }
            base.ExitVoConversionExpression(context);
        }

        public override void ExitTypeCast([NotNull] XP.TypeCastContext context)
        {
            // Special case for (PSZ) Expression, is stored in the PSZ Table when expression is a literal
            // (USUAL) <expr> gets simplified to <expr>
            var (dt, operand) = context.XsOrigin != null ? TypeCastParts(context.XsOrigin) : (context.Type, context.Expr);
            if (dt is XP.SimpleDatatypeContext sdt)
            {
                if (sdt.TypeName.XType != null)
                {
                    switch (sdt.TypeName.XType.Token.Type)
                    {
                        case XP.PSZ:
                            ExpressionSyntax expr;
                            if (GenerateLiteralPsz(operand, out expr))
                            {
                                context.Put(expr);
                                return;
                            }
                            break;
                        //case XP.USUAL:
                        //    // no typecast needed
                        //    context.Put(context.Expr.Get<ExpressionSyntax>());
                        //    return;
                        default:
                            break;
                    }
                }
            }
            base.ExitTypeCast(context);
            return;
        }

        public override void ExitVoCastExpression([NotNull] XP.VoCastExpressionContext context)
        {
            // PSZ(_CAST, literal) is stored in the PSZ Table
            // USUAL(_CAST, <expr>) gets simplified to <expr>
            var (type, xtype, operand) = context.XsOrigin != null ? VoConversionParts(context.XsOrigin) : (context.Type, context.XType, context.Expr);
            if (xtype != null)
            {
                switch (xtype.Token.Type)
                {
                    case XP.PSZ:
                        ExpressionSyntax expr;
                        if (GenerateLiteralPsz(operand, out expr))
                        {
                            context.Put(expr);
                            return;
                        }
                        break;
                    case XP.USUAL:
                        // no typecast needed for CASTCLASS because that is handled later
                        if (context.Start.Type == XP.CASTCLASS)
                        {
                            context.Put(operand.Get<ExpressionSyntax>());
                            return;
                        }
                        break;
                }
            }
            if (type != null)
            {
                switch (type.Token.Type)
                {
                    case XP.PTR:
                        if (context.IsPtrCastZero()) // treat PTR(_CAST,0) as IntPtr.Zero
                        {
                            context.Put(MakeSimpleMemberAccess(IntPtrType, GenerateSimpleName("Zero")));
                            return;
                        }
                        break;
                }
            }
            base.ExitVoCastExpression(context);
        }

        #endregion
    }
}

