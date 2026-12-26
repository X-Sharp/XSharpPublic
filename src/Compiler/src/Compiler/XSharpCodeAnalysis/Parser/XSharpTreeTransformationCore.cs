//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

// Uncomment this define to dump the AST to the debug console.
//#define DUMP_TREE
#nullable disable

using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using Antlr4.Runtime;
using Antlr4.Runtime.Misc;
using Antlr4.Runtime.Tree;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.PooledObjects;
using Roslyn.Utilities;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;
using Microsoft.CodeAnalysis.Syntax.InternalSyntax;

namespace Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax
{
    using Microsoft.CodeAnalysis.Syntax.InternalSyntax;

    internal partial class XSharpTreeTransformationCore : XSharpBaseListener
    {
        #region Nested classes

        internal class SyntaxEntities
        {
            internal SyntaxListPool _pool;
            public SyntaxListBuilder<ExternAliasDirectiveSyntax> Externs;
            public SyntaxListBuilder<UsingDirectiveSyntax> Usings;
            public SyntaxListBuilder<AttributeListSyntax> Attributes;
            public SyntaxListBuilder<MemberDeclarationSyntax> Members;
            public IXParseTree FileScopedNamespace;
            public SyntaxListBuilder<MemberDeclarationSyntax> GlobalClassMembers;
            public SyntaxListBuilder<MemberDeclarationSyntax> StaticGlobalClassMembers;
            public MemVarFieldInfoList FileWidePublics { get; private set; }
            public object LastMember;
            public bool LastIsStatic;
            public bool HasSlen = false;
            public List<Tuple<int, string>> InitProcedures;
            public List<FieldDeclarationSyntax> Globals;
            public List<PragmaWarningDirectiveTriviaSyntax> PragmaWarnings;
            public List<NullableDirectiveTriviaSyntax> PragmaNullables;
            public List<PragmaOption> PragmaOptions;

            public bool HasPCall;
            public bool HasPartialType;


            internal void AddFileWidePublic(MemVarFieldInfo var)
            {
                if (FileWidePublics == null)
                    FileWidePublics = new MemVarFieldInfoList();
                FileWidePublics.Add(var);
            }

            internal SyntaxEntities(SyntaxListPool pool)
            {
                Externs = pool.Allocate<ExternAliasDirectiveSyntax>();
                Usings = pool.Allocate<UsingDirectiveSyntax>();
                Attributes = pool.Allocate<AttributeListSyntax>();
                Members = pool.Allocate<MemberDeclarationSyntax>();
                GlobalClassMembers = pool.Allocate<MemberDeclarationSyntax>();
                StaticGlobalClassMembers = pool.Allocate<MemberDeclarationSyntax>();
                InitProcedures = new List<Tuple<int, String>>();
                Globals = new List<FieldDeclarationSyntax>();
                FileScopedNamespace = null;
                _pool = pool;
                HasPCall = false;
                HasPartialType = false;
                LastIsStatic = false;
                LastMember = null;
                PragmaWarnings = null;
                PragmaOptions = null;
                PragmaNullables = null;
            }

            internal void Free()
            {
                _pool.Free(Members);
                _pool.Free(Attributes);
                _pool.Free(Usings);
                _pool.Free(Externs);
                _pool.Free(GlobalClassMembers);
                _pool.Free(StaticGlobalClassMembers);
            }
        }

        internal class SyntaxClassEntities
        {
            internal class VoPropertyInfo
            {
                internal SyntaxToken idName;
                internal XP.IMethodContext AccessMethodCtx = null;
                internal XP.IMethodContext AssignMethodCtx = null;
                internal XP.IMethodContext DupAccess = null;
                internal XP.IMethodContext DupAssign = null;
                internal bool IsStatic = false;
            }

            internal SyntaxListPool _pool;
            public SyntaxListBuilder<MemberDeclarationSyntax> Members;
            public Dictionary<string, VoPropertyInfo> VoProperties;

            internal SyntaxClassEntities(SyntaxListPool pool)
            {
                Members = pool.Allocate<MemberDeclarationSyntax>();
                _pool = pool;
            }

            internal void Free()
            {
                _pool.Free(Members);
            }

            internal void AddVoPropertyAccessor(XP.IMethodContext accessor, int Type, SyntaxToken idName, bool isStatic)
            {
                if (VoProperties == null)
                    VoProperties = new Dictionary<string, VoPropertyInfo>(XSharpString.Comparer);
                string name = idName.Text;
                VoPropertyInfo propertyInfo;
                if (!VoProperties.TryGetValue(name, out propertyInfo))
                {
                    propertyInfo = new VoPropertyInfo
                    {
                        idName = idName,
                        IsStatic = isStatic
                    };
                    VoProperties.Add(name, propertyInfo);
                }
                switch (Type)
                {
                    case XP.ACCESS:
                        if (propertyInfo.AccessMethodCtx != null)
                            propertyInfo.DupAccess = accessor;
                        else
                            propertyInfo.AccessMethodCtx = accessor;
                        break;
                    case XP.ASSIGN:
                        if (propertyInfo.AssignMethodCtx != null)
                            propertyInfo.DupAssign = accessor;
                        else
                            propertyInfo.AssignMethodCtx = accessor;
                        break;
                    default:
                        break;
                }
            }
        }
        #endregion
        // XBase Type Names
        #region Properties
        protected TypeSyntax UsualType => GenerateQualifiedName(XSharpQualifiedTypeNames.Usual);
        protected TypeSyntax FloatType => GenerateQualifiedName(XSharpQualifiedTypeNames.Float);
        protected TypeSyntax CurrencyType => GenerateQualifiedName(XSharpQualifiedTypeNames.Currency);
        protected TypeSyntax BinaryType => GenerateQualifiedName(XSharpQualifiedTypeNames.Binary);
        protected TypeSyntax DateType => GenerateQualifiedName(XSharpQualifiedTypeNames.Date);
        protected TypeSyntax SymbolType => GenerateQualifiedName(XSharpQualifiedTypeNames.Symbol);
        protected TypeSyntax PszType => GenerateQualifiedName(XSharpQualifiedTypeNames.Psz);
        protected TypeSyntax CodeblockType => GenerateQualifiedName(XSharpQualifiedTypeNames.Codeblock);
        protected TypeSyntax ArrayType => GenerateQualifiedName(XSharpQualifiedTypeNames.Array);

        protected ArrayRankSpecifierSyntax MakeEmptyRank()
        {
            var emptySizes = _pool.AllocateSeparated<ExpressionSyntax>();
            emptySizes.Add(_syntaxFactory.OmittedArraySizeExpression(SyntaxFactory.MakeToken(SyntaxKind.OmittedArraySizeExpressionToken)));
            var emptyRank = _syntaxFactory.ArrayRankSpecifier(
                            SyntaxFactory.OpenBracketToken,
                            emptySizes,
                            SyntaxFactory.CloseBracketToken);
            _pool.Free(emptySizes);
            return emptyRank;
        }

        protected ArrayTypeSyntax ArrayOfUsual
        {
            get
            {
                return _syntaxFactory.ArrayType(UsualType, MakeEmptyRank());
            }
        }
        protected ArrayTypeSyntax ArrayOfString
        {
            get
            {
                return _syntaxFactory.ArrayType(StringType, MakeEmptyRank());
            }
        }

        #endregion
        #region Properties
        protected TypeSyntax IntPtrType => GenerateQualifiedName(SystemQualifiedNames.IntPtr);
        protected TypeSyntax PtrType => _syntaxFactory.PointerType(VoidType, SyntaxFactory.MakeToken(SyntaxKind.AsteriskToken));
        protected TypeSyntax _impliedType =>
            GenerateSimpleName(XSharpSpecialNames.ImpliedTypeName);
        protected TypeSyntax IntType =>
            _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.IntKeyword));
        protected TypeSyntax UintType =>
            _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.UIntKeyword));
        protected TypeSyntax DecimalType =>
            _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.DecimalKeyword));
        protected TypeSyntax UlongType =>
            _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.ULongKeyword));
        protected TypeSyntax LongType =>
            _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.LongKeyword));
        protected TypeSyntax StringType =>
            _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.StringKeyword));
        protected TypeSyntax VoidType =>
            _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.VoidKeyword));
        protected TypeSyntax ObjectType =>
            _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.ObjectKeyword));
        protected ArrayTypeSyntax ByteArrayType
        {
            get
            {
                return _syntaxFactory.ArrayType(_syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.ByteKeyword)), MakeEmptyRank());
            }
        }

        #endregion

        #region Fields
        protected static object gate = new();

        protected string GlobalClassName = XSharpSpecialNames.FunctionsClass;

        internal SyntaxListPool _pool;
        protected readonly ContextAwareSyntax _syntaxFactory; // Has context, the fields of which are resettable.
        protected readonly ITokenFactory _tokenFactory;
        protected readonly CSharpParseOptions _options;

        protected string _fileName;
        protected bool _isScript;
        protected string _entryPoint;
        internal List<PragmaOption> PragmaOptions;
        protected List<PragmaWarningDirectiveTriviaSyntax> PragmaWarnings;
        protected List<NullableDirectiveTriviaSyntax> PragmaNullable;

        internal SyntaxEntities GlobalEntities;
        internal SyntaxClassEntities GlobalClassEntities;
        internal Stack<SyntaxClassEntities> ClassEntities = new();
        internal Stack<XP.IEntityContext> Entities = new();

        protected List<ParseErrorData> _parseErrors = ParseErrorData.NewBag();

        #endregion

        #region Properties

        public List<ParseErrorData> ParseErrors
        {
            get { return _parseErrors; }
        }

        protected XP.IEntityContext CurrentEntity
        {
            get
            {
                if (Entities.Count > 0)
                    return Entities.Peek();
                return null;
            }
        }
        protected XP.IMemberContext CurrentMember => CurrentEntity as XP.IMemberContext;
        protected XP.ITypeContext CurrentType => CurrentEntity as XP.ITypeContext;
        protected bool IsScript => _isScript;
        #endregion

        #region Global ClassNames
        public static string GlobalFunctionClassName(XSharpTargetDLL targetDLL)
        {
            string className;
            switch (targetDLL)
            {
                case XSharpTargetDLL.Core:
                    className = XSharpSpecialNames.XSharpCoreFunctionsClass;
                    break;
                case XSharpTargetDLL.Data:
                    className = XSharpSpecialNames.XSharpDataFunctionsClass;
                    break;
                case XSharpTargetDLL.RDD:
                    className = XSharpSpecialNames.XSharpRDDFunctionsClass;
                    break;
                case XSharpTargetDLL.RT:
                    className = XSharpSpecialNames.XSharpRTFunctionsClass;
                    break;
                case XSharpTargetDLL.RTDebugger:
                    className = XSharpSpecialNames.XSharpRTDebuggerFunctionsClass;
                    break;
                case XSharpTargetDLL.VO:
                    className = XSharpSpecialNames.XSharpVOFunctionsClass;
                    break;
                case XSharpTargetDLL.XPP:
                    className = XSharpSpecialNames.XSharpXPPFunctionsClass;
                    break;
                case XSharpTargetDLL.VFP:
                    className = XSharpSpecialNames.XSharpVFPFunctionsClass;
                    break;
                case XSharpTargetDLL.Harbour:
                    className = XSharpSpecialNames.XSharpHarbourFunctionsClass;
                    break;
                default:
                    className = XSharpSpecialNames.FunctionsClass;
                    break;
            }
            return className;

        }

        public virtual string GetGlobalClassName(XSharpTargetDLL targetDLL)
        {
            return GlobalFunctionClassName(targetDLL);
        }
        #endregion

        #region Construction and destruction
        public XSharpTreeTransformationCore(XSharpParser parser, CSharpParseOptions options, SyntaxListPool pool,
            ContextAwareSyntax syntaxFactory, string fileName)
        {
            _pool = pool;
            _syntaxFactory = syntaxFactory;
            _tokenFactory = parser?.TokenFactory;
            _options = options;
            _isScript = options.Kind == SourceCodeKind.Script;
            GlobalClassName = GetGlobalClassName(_options.TargetDLL);
            GlobalEntities = CreateEntities();
            _fileName = fileName;
            _entryPoint = !_isScript ? "Start" : null;
            PragmaOptions = new();
            PragmaWarnings = new();
            PragmaNullable = new();

        }

        public static SyntaxTree DefaultXSharpSyntaxTree(CSharpParseOptions options)
        {
            // trees is NOT used here, but it IS used in the VOTreeTransForm
            var t = new XSharpTreeTransformationCore(null, options, new SyntaxListPool(), new ContextAwareSyntax(new SyntaxFactoryContext()), "");

            string globalClassName = t.GetGlobalClassName(options.TargetDLL);

            t.GlobalEntities.Members.Add(t.GenerateGlobalClass(globalClassName, false, true));
            var cu = t._syntaxFactory.CompilationUnit(
                    t.GlobalEntities.Externs,
                    t.GlobalEntities.Usings,
                    t.GlobalEntities.Attributes,
                    t.GlobalEntities.Members, SyntaxFactory.Token(SyntaxKind.EndOfFileToken));
            cu.XGenerated = true;
            var red = (Syntax.CompilationUnitSyntax)cu.CreateRed();
            CSharpSyntaxTree tree = (CSharpSyntaxTree)CSharpSyntaxTree.Create(red, options, XSharpSpecialNames.CompilerGeneratedCode, System.Text.Encoding.UTF8);
            tree.Generated = true;
            return tree;
        }
        internal T NotInDialect<T>(T node, string feature, string additional = "") where T : CSharpSyntaxNode
        {
            return node.WithAdditionalDiagnostics(
                new SyntaxDiagnosticInfo(ErrorCode.ERR_FeatureNotAvailableInDialect, feature, _options.Dialect.ToString() + " " + additional));
        }

        internal void Free()
        {
            GlobalEntities.Free();
        }

        internal SyntaxEntities CreateEntities()
        {
            return new SyntaxEntities(_pool);
        }

        internal SyntaxClassEntities CreateClassEntities()
        {
            return new SyntaxClassEntities(_pool);
        }
        #endregion

        #region Entitynames

        protected CSharpSyntaxNode CheckForConflictBetweenTypeNameAndNamespaceName(XP.IEntityContext context, string typeKind, CSharpSyntaxNode node)
        {
            if (context.Parent.Parent is XP.Namespace_Context)
                return node;
            string name = context.Name;
            if (String.Compare(this.GlobalClassName, 0, name + ".", 0, name.Length + 1, XSharpString.Comparison) == 0)
            {
                node = node.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_TypeNameMatchesGlobalNamespace, typeKind, name, GlobalClassName));
            }
            return node;
        }
        protected string GetNestedName(IRuleNode ctx)
        {
            string name = "";
            int iNest = 0;
            while (ctx != null)
            {
                if (ctx is XP.IEntityContext ent)
                {
                    name = ent.Name + "." + name;
                    iNest++;
                }
                else if (ctx is XP.Namespace_Context nc)
                {
                    name = nc.Name.GetText() + "." + name;
                    iNest++;
                }
                ctx = ctx.Parent;
            }
            if (iNest == 1 && !string.IsNullOrEmpty(_options.DefaultNamespace))
            {
                name = _options.DefaultNamespace + "." + name;
            }
            return name;

        }
        protected virtual BlockSyntax AddMissingReturnStatement(BlockSyntax body, IXLowerNode block, TypeSyntax returnType, bool warning = true)
        {
            return body;
        }
        protected string GetEntityName(Boolean Full, Boolean funcNameOnly = false)
        {
            string name;
            string suffix = "";
            XP.IEntityContext context = Entities.Peek();
            if (context == null)
                return "";
            XP.DatatypeContext RetType = null;
            XP.ParameterListContext Params = null;
            XP.PropertyParameterListContext PParams = null;
            name = GetNestedName(context.Parent);
            if (context is XP.FuncprocContext fc)
            {
                string modName = _options.CommandLineArguments?.CompilationOptions.ModuleName;
                if (modName == null)
                {
                    modName = _options.CommandLineArguments?.SourceFiles.FirstOrDefault().Path;
                    modName = PathUtilities.GetFileName(modName, false);
                }

                if (name.Length == 0)
                    name = GlobalClassName + "." + fc.Id.GetText();
                else
                    name += fc.Id.GetText();
                if (name.Contains('.'))
                {
                    name = modName + ":" + name.Substring(name.IndexOf('.') + 1);
                }

                RetType = fc.ReturnType;
                Params = fc.ParamList;
            }

            else if (context is XP.ConstructorContext cc)
            {
                if (name.Length > 0) // Remove the dot
                    name = name.Substring(0, name.Length - 1);
                suffix = ".CTOR";
                Params = cc.ParamList;
            }
            else if (context is XP.DestructorContext dc)
            {
                name += "Finalize()";
            }
            else if (context is XP.MethodContext mc)
            {
                if (mc.ClassId != null)
                    name += mc.ClassId.GetText() + "." + mc.Id.GetText();
                else
                {
                    name += mc.Id.GetText();
                }
                RetType = mc.ReturnType;
                Params = mc.ParamList;
                switch (mc.T.Token.Type)
                {
                    case XP.ACCESS:
                        suffix = ":Access";
                        break;
                    case XP.ASSIGN:
                        suffix = ":Assign";
                        break;
                }
            }
            else if (context is XP.PropertyContext pc)
            {
                if (pc.Id != null)
                    name += pc.Id.GetText();
                if (pc.SELF() != null)
                    name += pc.SELF()?.GetText();
                PParams = pc.ParamList;
                RetType = pc.Type;
                suffix = ":Property";

            }
            else if (context is XP.Event_Context ec)
            {
                name += ec.Id.GetText();
                RetType = ec.Type;
                suffix = ":Event";
            }
            else if (context is XP.VodllContext vdc)
            {
                name += vdc.Id.GetText();
                RetType = vdc.Type;
                Params = vdc.ParamList;
                suffix = ":VoDll";
            }
            else if (context is XP.Delegate_Context del)
            {
                name += del.Id.GetText();
                RetType = del.Type;
                Params = del.ParamList;
                suffix = ":Delegate";
            }
            else if (context is XP.Class_Context cls)
            {
                name += cls.Id.GetText();
                suffix = ":Class";
            }
            else if (context is XP.FoxclassContext fcls)
            {
                name += fcls.Id.GetText();
                suffix = ":Class";
            }
            else if (context is XP.FoxmethodContext fmc)
            {
                name += fmc.Id.GetText();
            }
            else if (context is XP.Structure_Context sc)
            {
                name += sc.Id.GetText();
                suffix = ":Structure";
            }
            else if (context is XP.EventAccessorContext evtc)
            {
                name += evtc.Key.Text;
            }
            else if (context is XP.PropertyAccessorContext pac)
            {
                name += pac.Key.Text;
            }
            if (Full)
            {
                if (RetType != null)
                {
                    name = RetType.GetText() + " " + name;
                }
                else
                {
                    name = "VOID " + name;
                }
                string strParams = "";
                if (Params != null)
                {
                    foreach (XP.ParameterContext _par in Params._Params)
                    {
                        if (strParams?.Length > 0)
                            strParams += ", ";
                        if (_par.Modifiers != null)
                        {
                            string mod = "";
                            foreach (var m in ParameterModifierTokens(_par.Modifiers, withExtensionSelf: false))
                            {
                                if (m.Type != XP.AS)
                                    mod += m.Text + " ";
                            }
                            strParams += mod;
                        }
                        if (_par.Type != null)
                            strParams += _par.Type.GetText();
                        else
                            strParams += "USUAL";
                    }
                }
                if (PParams != null)
                {
                    foreach (XP.ParameterContext _par in PParams._Params)
                    {
                        if (strParams?.Length > 0)
                            strParams += ", ";
                        if (_par.Type != null)
                            strParams += _par.Type.GetText();
                        else
                            strParams += "USUAL";
                    }
                }
                if (XSharpString.Compare(suffix, ".ctor") == 0)
                {
                    name += "{ " + strParams + " }";
                }
                else
                {
                    name += "( " + strParams + " )";
                    if (!string.IsNullOrEmpty(suffix))
                        name += suffix;
                }
            }
            else
            {
                if (funcNameOnly)
                {
                    int nPos = name.LastIndexOf('.');
                    name = name.Substring(nPos + 1);
                }
                else
                {
                    name = name.ToUpperInvariant() + suffix;
                }
            }
            return name;

        }
        #endregion

        #region Lists
        internal SyntaxList<SyntaxToken> TokenList(params SyntaxKind[] kinds)
        {
            var rb = _pool.Allocate();
            foreach (var k in kinds)
                if (k != SyntaxKind.None)
                {
                    rb.Add(SyntaxFactory.MakeToken(k));
                }
            var r = rb.ToList();
            _pool.Free(rb);
            return r;
        }

        protected SyntaxList<SyntaxToken> TokenListWithDefaultVisibility(Boolean inInterface = false, params SyntaxKind[] kinds)
        {
            var rb = _pool.Allocate();
            foreach (var k in kinds)
            {
                rb.Add(SyntaxFactory.MakeToken(k));
            }
            if (!inInterface)
                rb.FixDefaultVisibility();
            var r = rb.ToList<SyntaxToken>();
            _pool.Free(rb);
            return r;
        }

        protected SyntaxList<SyntaxToken> DefaultMethodModifiers(XSharpParserRuleContext context, bool allowOverride)
        {
            var rb = _pool.Allocate();
            bool inInterface = context.isInInterface();
            rb.FixDefaultVisibility();
            if (!inInterface)
            {
                bool inStructure = context.isInStructure();
                bool enforceOverride = _options.HasOption(CompilerOption.EnforceOverride, context, PragmaOptions);
                // structures do not get virtual or override modifiers
                if (!inStructure && !allowOverride)
                {
                    if (_options.HasOption(CompilerOption.VirtualInstanceMethods, context, PragmaOptions))
                    {
                        rb.FixVirtual(enforceOverride);
                    }
                    else
                    {
                        rb.FixOverride(enforceOverride);
                    }
                }
            }
            var r = rb.ToList<SyntaxToken>();
            _pool.Free(rb);
            return r;
        }

        protected AccessorListSyntax MakeAccessorList(IEnumerable<AccessorDeclarationSyntax> accessors)
        {
            return _syntaxFactory.AccessorList(
                    SyntaxFactory.OpenBraceToken,
                    MakeList(accessors),
                    SyntaxFactory.CloseBraceToken);
        }
        protected AccessorListSyntax MakeAccessorList(params AccessorDeclarationSyntax[] accessors)
        {
            return MakeAccessorList(accessors.ToList());
        }

        protected SyntaxList<T> MakeList<T>(IEnumerable<IXParseTree> t)
            where T : InternalSyntax.CSharpSyntaxNode
        {
            if (t == null)
                return default;
            var l = _pool.Allocate<T>();
            foreach (var item in t)
            {
                if (item != null)
                {
                    if (item.CsNode is SyntaxList<T>)
                        l.AddRange(item.GetList<T>());
                    else
                        l.Add(item.Get<T>());
                }
            }
            var list = l.ToList();
            _pool.Free(l);
            return list;
        }

        protected SyntaxList<T> MakeList<T>(IEnumerable<T> t, params T[] items)
            where T : InternalSyntax.CSharpSyntaxNode
        {
            var l = _pool.Allocate<T>();
            if (t != null)
            {
                foreach (var item in t)
                {
                    if (item != null)
                        l.Add(item);
                }
            }
            foreach (var item in items)
            {
                if (item != null)
                    l.Add(item);
            }
            var list = l.ToList();
            _pool.Free(l);
            return list;
        }

        protected SyntaxList<T> MakeList<T>(params T[] items) where T : InternalSyntax.CSharpSyntaxNode
        {
            var l = _pool.Allocate<T>();
            foreach (var item in items)
            {
                if (item != null)
                    l.Add(item);
            }
            var list = l.ToList();
            _pool.Free(l);
            return list;
        }

        protected SeparatedSyntaxList<T> MakeSeparatedList<T>(System.Collections.IEnumerable t) where T : InternalSyntax.CSharpSyntaxNode
        {
            if (t == null)
                return default;
            var l = _pool.AllocateSeparated<T>();
            foreach (var item in t)
            {
                if (item != null)
                {
                    if (l.Count > 0)
                        l.AddSeparator(SyntaxFactory.CommaToken);
                    l.Add(((IXParseTree)item).Get<T>());
                }
            }
            var list = l.ToList();
            _pool.Free(l);
            return list;
        }

        protected SeparatedSyntaxList<T> MakeSeparatedList<T>(params T[] items) where T : InternalSyntax.CSharpSyntaxNode
        {
            var l = _pool.AllocateSeparated<T>();
            foreach (var item in items)
            {
                if (item != null)
                {
                    if (l.Count > 0)
                        l.AddSeparator(SyntaxFactory.CommaToken);
                    l.Add(item);
                }
            }
            var list = l.ToList();
            _pool.Free(l);
            return list;
        }
        #endregion

        #region Helpers

        protected static SyntaxToken GetRShiftToken(IToken firstGT, IToken secondGT)
        {
            if (secondGT == null)
                return SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken);
            int iFirst = firstGT.Column;
            int iSecond = secondGT.Column;
            SyntaxToken result;
            if (iSecond != iFirst + 1) // extra whitespace detected
                result = SyntaxFactory.MissingToken(SyntaxKind.GreaterThanGreaterThanToken).WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_UnexpectedToken, "> >"));
            else
                result = SyntaxFactory.MakeToken(SyntaxKind.GreaterThanGreaterThanToken);

            return result;
        }

        internal string UniqueNameSuffix(XSharpParserRuleContext context)
        {
            var prefix = _fileName == null ? "XX" : System.IO.Path.GetFileNameWithoutExtension(_fileName).Replace(".", "#");
            var token = context != null ? context.Start : new XSharpToken(XP.WS) { Line = 42, Column = 42, StartIndex = 42 * 42 };
            return "$" + prefix + "_" + token.StartIndex.ToString() + "_" + token.Line.ToString() + "_" + token.Column.ToString();
        }

        internal T FixPosition<T>(T r, IToken t) where T : XSharpParserRuleContext
        {
            r.Start = r.Stop = t;
            return r;
        }

        protected virtual TypeSyntax DefaultType()
        {
            return ObjectType;
        }

        protected TypeSyntax MissingType()
        {
            return ObjectType
                .WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_TypeExpected));
        }

        protected virtual TypeSyntax GetExpressionType(XP.ExpressionContext expr, ref bool isConst)
        {

            TypeSyntax type = null;
            var token = expr.GetLiteralToken();
            isConst = false;
            if (token != null)
            {
                // Try to imply the type from the expression
                switch (token.Type)
                {
                    case XP.INT_CONST:
                    case XP.HEX_CONST:
                    case XP.REAL_CONST:
                        // call SyntaxLiteralValue because it inspects the size of the number
                        SyntaxToken val = token.SyntaxLiteralValue(_options);
                        if (val.Value is int)
                            type = IntType;
                        else if (val.Value is uint)
                            type = UintType;
                        else if (val.Value is double)
                            type = _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.DoubleKeyword));
                        else if (val.Value is float)
                            type = _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.FloatKeyword));
                        else if (val.Value is decimal)
                            type = DecimalType;
                        else if (val.Value is ulong)
                            type = UlongType;
                        else if (val.Value is long)
                            type = LongType;
                        else
                            type = ObjectType;
                        break;

                    case XP.INVALID_NUMBER:
                        type = ObjectType;
                        break;
                    case XP.CHAR_CONST:
                        type = _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.CharKeyword));
                        break;
                    case XP.NULL_PTR:
                        type = PtrType;
                        break;
                    default:
                        if (XSharpLexer.IsString(token.Type))
                        {
                            type = StringType;
                        }
                        break;

                }
            }
            else if (expr is XP.PrimaryExpressionContext)
            {
                var prim = expr as XP.PrimaryExpressionContext;
                if (prim.Expr is XP.VoCastExpressionContext vcec)
                {
                    var e = vcec;
                    if (e.Type != null)
                    {
                        type = e.Type.Get<TypeSyntax>();
                        if (e.Type.Token.Type == XP.PTR
                            && e.Expr is XP.PrimaryExpressionContext pe
                            && pe.Expr is XP.LiteralExpressionContext le
                            && le.Literal.Token.IsZeroLiteral()) // treat PTR(_CAST,0) as NULL_PTR
                        {
                            type = PtrType;
                        }
                    }
                    else if (e.XType != null)
                    {
                        type = e.XType.Get<TypeSyntax>();
                    }
                    isConst = e.Expr.GetLiteralToken() != null;
                }
                else if (prim.Expr is XP.VoCastPtrExpressionContext vcpec)
                {
                    var e = vcpec;
                    var e2 = vcpec.Get<CastExpressionSyntax>();
                    type = e2.Type;
                    isConst = vcpec.Expr.GetLiteralToken() != null;
                }
                else if (prim.Expr is XP.VoConversionExpressionContext vcoec)
                {
                    var e = vcoec;
                    if (e.Type != null)
                    {
                        type = e.Type.Get<TypeSyntax>();
                    }
                    else if (e.XType != null)
                    {
                        type = e.XType.Get<TypeSyntax>();
                    }
                    isConst = e.Expr.GetLiteralToken() != null;
                }
                else if (prim.Expr is XP.DefaultExpressionContext dec)
                {
                    type = dec.Type.Get<TypeSyntax>();
                }
                else if (prim.Expr is XP.CtorCallContext ccc)
                {
                    type = ccc.Type.Get<TypeSyntax>();
                }
                else if (prim.Expr is XP.CodeblockExpressionContext)
                {
                    type = CodeblockType;
                }
                else if (prim.Expr is XP.LiteralArrayExpressionContext)
                {
                    type = ArrayType;
                }
                else if (prim.Expr is XP.UsualTypeNameExpressionContext)
                {
                    type = IntType;
                    isConst = true;
                }
                else if (prim.Expr is XP.TypeExpressionContext tec)
                {
                    type = tec.Type.Get<TypeSyntax>();
                }
                else if (prim.Expr is XP.ParenExpressionContext pec)
                {
                    type = GetExpressionType(pec.LastExpression, ref isConst);
                    isConst = pec.LastExpression.GetLiteralToken() != null;
                }
                else if (prim.Expr is XP.IifExpressionContext iec)
                {
                    var i = iec.Expr;
                    type = GetExpressionType(i.TrueExpr, ref isConst);
                }
            }
            else if (expr is XP.TypeCastContext tcc)
            {
                type = tcc.Type.Get<TypeSyntax>();
                isConst = tcc.Expr.GetLiteralToken() != null;

            }
            else if (expr is XP.TypeCheckExpressionContext tcec)
            {
                if (tcec.Op.Type == XP.ASTYPE)
                {
                    type = tcec.Type.Get<TypeSyntax>();
                    isConst = tcec.Expr.GetLiteralToken() != null;
                }
            }
            else if (expr is XP.BinaryExpressionContext bec)
            {
                bool leftIsConst = false;
                bool rightIsConst = false;
                type = GetExpressionType(bec.Left, ref leftIsConst);
                var type2 = GetExpressionType(bec.Right, ref rightIsConst);
                isConst = leftIsConst && rightIsConst;
                if (type != type2 && type.ToFullString() != type2.ToFullString())
                {
                    if (type == ObjectType)
                    {
                        type = type2;
                    }
                }
            }
            else if (expr is XP.AssignmentExpressionContext aec)
            {
                bool leftIsConst = false;
                bool rightIsConst = false;
                type = GetExpressionType(aec.Left, ref leftIsConst);
                var type2 = GetExpressionType(aec.Right, ref rightIsConst);
                isConst = leftIsConst && rightIsConst;
                if (type != type2 && type.ToFullString() != type2.ToFullString())
                {
                    if (type == ObjectType)
                    {
                        type = type2;
                    }
                }
            }
            else if (expr is XP.PrefixExpressionContext pec)
            {
                if (pec.Op.Type == XP.ADDROF)
                    type = _syntaxFactory.PointerType(VoidType, SyntaxFactory.AmpersandToken);
                else
                    type = GetExpressionType(pec.Expr, ref isConst);
            }
            if (type == null)
            {
                type = ObjectType;
            }
            if (type is PredefinedTypeSyntax pdt)
            {
                switch (pdt.Keyword.Kind)
                {
                    case SyntaxKind.IntKeyword:
                    case SyntaxKind.UIntKeyword:
                    case SyntaxKind.BoolKeyword:
                    case SyntaxKind.FloatKeyword:
                    case SyntaxKind.DecimalKeyword:
                    case SyntaxKind.DoubleKeyword:
                    case SyntaxKind.StringKeyword:
                    case SyntaxKind.CharKeyword:
                    case SyntaxKind.ByteKeyword:
                    case SyntaxKind.ShortKeyword:
                    case SyntaxKind.UShortKeyword:
                        isConst = true;
                        break;
                    default:
                        isConst = false;
                        break;

                }
            }
            else if (type is PointerTypeSyntax)
            {
                isConst = true;
            }
            else
            {
                isConst = false;
            }
            return type;
        }

        #endregion

        #region Code Generation Helpers

        protected ArrayRankSpecifierSyntax MakeArrayRankSpecifier(int ranks)
        {
            var sizes = _pool.AllocateSeparated<ExpressionSyntax>();
            for (int i = 0; i < ranks; i++)
            {
                if (i > 0)
                    sizes.AddSeparator(SyntaxFactory.CommaToken);
                sizes.Add(_syntaxFactory.OmittedArraySizeExpression(SyntaxFactory.MakeToken(SyntaxKind.OmittedArraySizeExpressionToken)));
            }
            var r = _syntaxFactory.ArrayRankSpecifier(SyntaxFactory.OpenBracketToken,
                sizes,
                SyntaxFactory.CloseBracketToken);
            _pool.Free(sizes);
            return r;
        }

        protected ExpressionSyntax MakeCastTo(TypeSyntax type, ExpressionSyntax expr, bool markAsGenerated = false)
        {
            var res = _syntaxFactory.CastExpression(SyntaxFactory.OpenParenToken,
                type, SyntaxFactory.CloseParenToken, expr);
            if (markAsGenerated)
                res.XGenerated = true;
            return res;
        }

        protected ExpressionSyntax MakeChecked(ExpressionSyntax expr, bool @checked)
        {
            if (@checked)
            {
                return _syntaxFactory.CheckedExpression(SyntaxKind.CheckedExpression,
                    SyntaxFactory.MakeToken(SyntaxKind.CheckedKeyword),
                    SyntaxFactory.OpenParenToken,
                    expr,
                    SyntaxFactory.CloseParenToken);
            }
            else
            {
                return _syntaxFactory.CheckedExpression(SyntaxKind.UncheckedExpression,
                    SyntaxFactory.MakeToken(SyntaxKind.UncheckedKeyword),
                    SyntaxFactory.OpenParenToken,
                    expr,
                    SyntaxFactory.CloseParenToken);
            }
        }
        protected LockStatementSyntax MakeLock(ExpressionSyntax expr, StatementSyntax statement, IToken token = null)
        {
            var kwd = token == null ? SyntaxFactory.MakeToken(SyntaxKind.LockKeyword) : token.SyntaxKeyword();
            return _syntaxFactory.LockStatement(attributeLists: default, kwd,
                                               SyntaxFactory.OpenParenToken,
                                                expr,
                                                SyntaxFactory.CloseParenToken,
                                                statement);

        }
        /// <summary>
        /// An old style assignment statement 'x = &lt;expr&gt;' is parsed as a comparison. Because '=' has the
        /// precedence of the relational operators, 'x = a AND b' is parsed as '(x = a) AND b',
        /// 'x = a &gt; b' as '(x = a) &gt; b', 'x = a $ b' as '(x = a) $ b' and 'x = y = z' as '(x = y) = z'.
        /// Find the '=' at the bottom of the left spine of the expression and rebuild the rest of the spine
        /// around its right operand: returns the value to assign (a AND b, a &gt; b, y = z) and the
        /// target in lhs (x), or null when the expression is not an old style assignment.
        /// </summary>
        protected ExpressionSyntax RebuildOldStyleAssignment(ExpressionSyntax expr, out ExpressionSyntax lhs)
        {
            lhs = null;
            if (expr is BinaryExpressionSyntax bin)
            {
                if (bin.Left is BinaryExpressionSyntax || bin.Left is InvocationExpressionSyntax)
                {
                    var newLeft = RebuildOldStyleAssignment(bin.Left, out lhs);
                    if (newLeft != null)
                    {
                        var result = _syntaxFactory.BinaryExpression(bin.Kind, newLeft, bin.OperatorToken, bin.Right);
                        // keep the XNode: the binder needs the original operator (for example '=' versus '==')
                        result.XNode = bin.XNode;
                        return result;
                    }
                }
                if (bin.OperatorToken.Kind == SyntaxKind.EqualsEqualsToken &&
                    bin.XNode.ContextOf() is XP.BinaryExpressionContext xNode && xNode.Op.Type == XP.EQ)
                {
                    lhs = bin.Left;
                    return bin.Right;
                }
            }
            else if (expr is InvocationExpressionSyntax invoke &&
                invoke.XNode.ContextOf() is XP.BinaryExpressionContext xInvoke && xInvoke.Op.Type == XP.SUBSTR &&
                invoke.ArgumentList.Arguments.Count == 2)
            {
                // 'a $ b' is generated as __InStr(a, b) in the dialects with a runtime
                var args = invoke.ArgumentList.Arguments;
                var newLeft = RebuildOldStyleAssignment(args[0].Expression, out lhs);
                if (newLeft != null)
                {
                    var result = _syntaxFactory.InvocationExpression(invoke.Expression,
                        MakeArgumentList(MakeArgument(newLeft), args[1]));
                    result.XNode = invoke.XNode;
                    return result;
                }
            }
            lhs = null;
            return null;
        }

        protected AssignmentExpressionSyntax MakeSimpleAssignment(ExpressionSyntax lhs, ExpressionSyntax rhs)
        {
            return _syntaxFactory.AssignmentExpression(SyntaxKind.SimpleAssignmentExpression,
                     lhs, SyntaxFactory.EqualsToken, rhs);
        }
        protected MemberAccessExpressionSyntax MakeSimpleMemberAccess(ExpressionSyntax lhs, SimpleNameSyntax rhs)
        {
            return _syntaxFactory.MemberAccessExpression(SyntaxKind.SimpleMemberAccessExpression, lhs,
                                                        SyntaxFactory.MakeGeneratedToken(SyntaxKind.DotToken), rhs);
        }
        protected TypeOfExpressionSyntax MakeTypeOf(TypeSyntax type)
        {
            return _syntaxFactory.TypeOfExpression(
                    SyntaxFactory.MakeToken(SyntaxKind.TypeOfKeyword),
                    SyntaxFactory.OpenParenToken,
                    type,
                    SyntaxFactory.CloseParenToken);
        }
        protected StatementSyntax GenerateEmptyStatement()
        {
            var stmt = _syntaxFactory.EmptyStatement(attributeLists: default, SyntaxFactory.SemicolonToken);
            stmt.XGenerated = true;
            return stmt;
        }
        protected ElseClauseSyntax GenerateElseClause(StatementSyntax stmt)
        {
            return _syntaxFactory.ElseClause(
                SyntaxFactory.MakeToken(SyntaxKind.ElseKeyword), stmt);
        }
        protected IfStatementSyntax GenerateIfStatement(ExpressionSyntax condition, StatementSyntax statement, ElseClauseSyntax @else = null)
        {
            return _syntaxFactory.IfStatement(
                        attributeLists: default,
                        SyntaxFactory.MakeToken(SyntaxKind.IfKeyword),
                        SyntaxFactory.OpenParenToken,
                        condition,
                        SyntaxFactory.CloseParenToken,
                        statement, @else);
        }

        protected virtual ExpressionSyntax GenerateMissingExpression()
        {
            return GenerateMissingExpression(true);
        }

        protected virtual ExpressionSyntax GenerateMissingExpression(bool withError)
        {
            var result = GenerateLiteralNull();
            if (withError)
            {
                result = result.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_MissingArgument));
            }
            return result;
        }

        protected LiteralExpressionSyntax GenerateLiteral(IToken token, XSharpParserRuleContext context = null)
        {
            if (token != null)
                return SyntaxFactory.LiteralExpression(token.ExpressionKindLiteral(), token.SyntaxLiteralValue(_options, context, PragmaOptions));
            return null;
        }
        protected LiteralExpressionSyntax GenerateLiteral(bool value)
        {
            if (value)
                return _syntaxFactory.LiteralExpression(SyntaxKind.TrueLiteralExpression, SyntaxFactory.MakeToken(SyntaxKind.TrueKeyword));
            else
                return _syntaxFactory.LiteralExpression(SyntaxKind.FalseLiteralExpression, SyntaxFactory.MakeToken(SyntaxKind.FalseKeyword));
        }
        protected LiteralExpressionSyntax GenerateLiteral(string text)
        {
            if (text.StartsWith("@@"))
                text = text.Substring(2);
            return _syntaxFactory.LiteralExpression(SyntaxKind.StringLiteralExpression,
                                                SyntaxFactory.Literal(null, text, text, null));
        }
        protected LiteralExpressionSyntax GenerateLiteral(int value)
        {
            return _syntaxFactory.LiteralExpression(SyntaxKind.NumericLiteralExpression,
                                                SyntaxFactory.Literal(null, value.ToString(), value, null));
        }
        protected LiteralExpressionSyntax GenerateLiteral(long value)
        {
            return _syntaxFactory.LiteralExpression(SyntaxKind.NumericLiteralExpression,
                                                SyntaxFactory.Literal(null, value.ToString(), value, null));
        }
        protected LiteralExpressionSyntax GenerateLiteral(double value)
        {
            return _syntaxFactory.LiteralExpression(SyntaxKind.NumericLiteralExpression,
                                                SyntaxFactory.Literal(null, value.ToString(), value, null));
        }
        protected LiteralExpressionSyntax GenerateLiteral(string source, int value)
        {
            return _syntaxFactory.LiteralExpression(SyntaxKind.NumericLiteralExpression,
                                                SyntaxFactory.Literal(null, source, value, null));
        }
        protected LiteralExpressionSyntax GenerateLiteralNull()
        {
            return _syntaxFactory.LiteralExpression(SyntaxKind.NullLiteralExpression, SyntaxFactory.MakeToken(SyntaxKind.NullKeyword));
        }
        protected VariableDeclaratorSyntax GenerateVariable(string name, ExpressionSyntax initexpr = null)
        {
            return GenerateVariable(SyntaxFactory.Identifier(name), initexpr);
        }
        protected VariableDeclaratorSyntax GenerateVariable(SyntaxToken nameToken, ExpressionSyntax initexpr = null)
        {
            if (initexpr != null)
            {
                return _syntaxFactory.VariableDeclarator(
                    nameToken, null,
                    _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, initexpr)
                    );
            }
            else
            {
                return _syntaxFactory.VariableDeclarator(
                    nameToken, null, null
                    );

            }
        }
        protected IdentifierNameSyntax GenerateIdentifier(XSharpParserRuleContext context)
        {
            return _syntaxFactory.IdentifierName(context.Get<SyntaxToken>());
        }
        protected VariableDeclaratorSyntax GenerateBuffer(SyntaxToken nameToken, BracketedArgumentListSyntax dims)
        {
            return _syntaxFactory.VariableDeclarator(nameToken, dims, null);
        }

        protected LocalDeclarationStatementSyntax GenerateLocalDecl(string name, TypeSyntax type, ExpressionSyntax initexpr = null)
        {
            var decl = _syntaxFactory.VariableDeclaration(type,
                        MakeSeparatedList<VariableDeclaratorSyntax>(GenerateVariable(name, initexpr)));
            decl.XGenerated = true;
            var result = _syntaxFactory.LocalDeclarationStatement(
                        attributeLists: default,
                        awaitKeyword: null,
                        usingKeyword: null,
                        modifiers: TokenList(),
                        declaration: decl,
                        semicolonToken: SyntaxFactory.SemicolonToken);
            result.XGenerated = true;
            return result;
        }

        protected ReturnStatementSyntax GenerateReturn(ExpressionSyntax result = null, bool markAsGenerated = false, IToken returnToken = null)
        {
            var kwd = returnToken == null ? SyntaxFactory.MakeToken(SyntaxKind.ReturnKeyword) : returnToken.SyntaxKeyword();
            var stmt = _syntaxFactory.ReturnStatement(attributeLists: default, kwd, result, SyntaxFactory.SemicolonToken);
            stmt.XGenerated = markAsGenerated;
            return stmt;
        }
        protected IdentifierNameSyntax GenerateSimpleName(string name)
        {
            return _syntaxFactory.IdentifierName(SyntaxFactory.MakeIdentifier(name));
        }
        protected ExpressionSyntax GenerateSelf()
        {
            return _syntaxFactory.ThisExpression(SyntaxFactory.MakeToken(SyntaxKind.ThisKeyword));
        }
        protected ExpressionSyntax GenerateSuper()
        {
            return _syntaxFactory.BaseExpression(SyntaxFactory.MakeToken(SyntaxKind.BaseKeyword));
        }

        protected NameEqualsSyntax GenerateNameEquals(string name)
        {
            return _syntaxFactory.NameEquals(
                  GenerateSimpleName(name), SyntaxFactory.EqualsToken);
        }

        protected internal NameSyntax GenerateQualifiedName(string name)
        {
            string[] ids = name.Split('.');
            string idName = ids[0];
            string alias = null;
            int cc = idName.IndexOf("::", StringComparison.Ordinal);
            if (cc >= 0)
            {
                alias = idName.Substring(0, cc);
                idName = idName.Substring(cc + 2);
            }
            NameSyntax r = GenerateSimpleName(idName);
            if (alias != null)
            {
                if (XSharpString.Compare(alias, "global") == 0)
                    r = _syntaxFactory.AliasQualifiedName(
                        _syntaxFactory.IdentifierName(SyntaxFactory.MakeToken(SyntaxKind.GlobalKeyword, alias)),
                        SyntaxFactory.ColonColonToken,
                        (SimpleNameSyntax)r);
                else
                    r = _syntaxFactory.AliasQualifiedName(
                        GenerateSimpleName(alias),
                        SyntaxFactory.ColonColonToken,
                        (SimpleNameSyntax)r);
            }
            for (int i = 1; i < ids.Length; i++)
            {
                r = _syntaxFactory.QualifiedName(
                    r,
                    SyntaxFactory.DotToken,
                    GenerateSimpleName(ids[i]));
            }
            return r;
        }

        internal static Syntax.NameSyntax ExtGenerateQualifiedName(string name)
        {
            string[] ids = name.Split('.');
            string idName = ids[0];
            string alias = null;
            int cc = idName.IndexOf("::", StringComparison.Ordinal);
            if (cc >= 0)
            {
                alias = idName.Substring(0, cc);
                idName = idName.Substring(cc + 2);
            }
            Syntax.NameSyntax r = CSharp.SyntaxFactory.IdentifierName(idName);
            if (alias != null)
            {
                if (XSharpString.Compare(alias, "global") == 0)
                    r = CSharp.SyntaxFactory.AliasQualifiedName(
                        CSharp.SyntaxFactory.IdentifierName(CSharp.SyntaxFactory.Token(SyntaxKind.GlobalKeyword)),
                        CSharp.SyntaxFactory.Token(SyntaxKind.ColonColonToken),
                        (Syntax.SimpleNameSyntax)r);
                else
                    r = CSharp.SyntaxFactory.AliasQualifiedName(
                        CSharp.SyntaxFactory.IdentifierName(alias),
                        CSharp.SyntaxFactory.Token(SyntaxKind.ColonColonToken),
                        (Syntax.SimpleNameSyntax)r);
            }
            for (int i = 1; i < ids.Length; i++)
            {
                r = CSharp.SyntaxFactory.QualifiedName(
                    r,
                    CSharp.SyntaxFactory.Token(SyntaxKind.DotToken),
                    CSharp.SyntaxFactory.IdentifierName(ids[i]));
            }
            return r;
        }

        protected NameSyntax GenerateGlobalQualifiedNameFromList(string name, params string[] dotNames)
        {
            NameSyntax r = GenerateSimpleName(name);
            r = _syntaxFactory.AliasQualifiedName(
                _syntaxFactory.IdentifierName(SyntaxFactory.MakeToken(SyntaxKind.GlobalKeyword, "global")),
                SyntaxFactory.ColonColonToken,
                (SimpleNameSyntax)r);
            foreach (var dotName in dotNames)
            {
                r = _syntaxFactory.QualifiedName(
                    r,
                    SyntaxFactory.DotToken,
                    GenerateSimpleName(dotName));
            }
            return r;
        }

        protected void GenerateAttributeList(SyntaxListBuilder<AttributeListSyntax> attributeLists, params string[] attributeNames)
        {
            SeparatedSyntaxListBuilder<AttributeSyntax> attributes = _pool.AllocateSeparated<AttributeSyntax>();
            foreach (var attributeName in attributeNames)
            {
                if (attributes.Count > 0)
                {
                    attributes.AddSeparator(SyntaxFactory.CommaToken);
                }
                attributes.Add(_syntaxFactory.Attribute(
                    name: GenerateQualifiedName(attributeName),
                    argumentList: null));
            }
            attributeLists.Add(MakeAttributeList(null, attributes));
            _pool.Free(attributes);
        }


        protected InitializerExpressionSyntax CreateArrayInitializer(SeparatedSyntaxList<ExpressionSyntax> expressions)
        {
            var initializer = _syntaxFactory.InitializerExpression(SyntaxKind.ArrayInitializerExpression,
                SyntaxFactory.OpenBraceToken,
                expressions,
                SyntaxFactory.CloseBraceToken);
            return initializer;

        }

        protected InitializerExpressionSyntax CreateArrayInitializer(params ExpressionSyntax[] expressions)
        {
            return CreateArrayInitializer(MakeSeparatedList(expressions));
        }

        protected ExpressionSyntax CreateObject(TypeSyntax type, ArgumentListSyntax args, InitializerExpressionSyntax init = null)
        {
            ExpressionSyntax expr;
            expr = _syntaxFactory.ObjectCreationExpression(
                SyntaxFactory.MakeToken(SyntaxKind.NewKeyword),
                type, args, init);
            return expr;
        }

        protected ExpressionSyntax GenerateMethodCall(string MethodName, bool markAsGenerated = false)
        {
            return GenerateMethodCall(MethodName, EmptyArgumentList(), markAsGenerated);
        }

        protected ExpressionSyntax GenerateMethodCall(string MethodName, ArgumentListSyntax args, bool markAsGenerated = false)
        {
            ExpressionSyntax expr = _syntaxFactory.InvocationExpression(GenerateQualifiedName(MethodName), args);
            expr.XGenerated = markAsGenerated;
            return expr;
        }

        protected ExpressionSyntax GenerateThisMethodCall(string MethodName, ArgumentListSyntax args, bool markAsGenerated = false)
        {
            var thisExpr = _syntaxFactory.ThisExpression(SyntaxFactory.MakeToken(SyntaxKind.ThisKeyword));
            var memAcc = _syntaxFactory.MemberAccessExpression(
                    SyntaxKind.SimpleMemberAccessExpression,
                    thisExpr,
                    SyntaxFactory.DotToken,
                    GenerateSimpleName(MethodName));
            memAcc.XGenerated = markAsGenerated;
            ExpressionSyntax expr = _syntaxFactory.InvocationExpression(memAcc, args);
            expr.XGenerated = markAsGenerated;
            return expr;
        }

        protected virtual void ImplementClipperAndPSZ(XP.IMemberWithBodyContext context,
            ref SyntaxList<AttributeListSyntax> attributes, ref ParameterListSyntax parameters, ref BlockSyntax body,
            ref TypeSyntax dataType)
        {
            return;
        }

        /// <summary>An expression statement whose XNode is the link target of <paramref name="context"/> (a context or a side object).</summary>
        protected ExpressionStatementSyntax GenerateExpressionStatement(ExpressionSyntax expr, IXParseTree context, bool markAsGenerated = false)
        {
            expr.XGenerated = markAsGenerated;
#if LINEERRORHANDLING
            bool voErrorHandling = _options.HasOption(CompilerOption.CompatibleBeginSequence, context.ContextOf(), PragmaOptions);
            if (voErrorHandling && ! markAsGenerated)
            {
                if (expr is AssignmentExpressionSyntax asexp )
                {
                    var rhs = asexp.Right;
                    if (rhs is LiteralExpressionSyntax)
                    {
                        ;
                    }
                    else
                    {
                        var lambda = _syntaxFactory.ParenthesizedLambdaExpression(TokenList(), EmptyParameterList(), SyntaxFactory.MakeToken(SyntaxKind.EqualsGreaterThanToken), null, rhs);
                        var delcall = GenerateMethodCall(ReservedNames.ExecExpression, MakeArgumentList(MakeArgument(lambda)));
                        expr = _syntaxFactory.AssignmentExpression(asexp.Kind, asexp.Left, asexp.OperatorToken, delcall);
                    }
                }
                else
                {
                    var lambda = _syntaxFactory.ParenthesizedLambdaExpression(TokenList(), EmptyParameterList(), SyntaxFactory.MakeToken(SyntaxKind.EqualsGreaterThanToken), null, expr);
                    expr = GenerateMethodCall(ReservedNames.ExecStatement, MakeArgumentList(MakeArgument(lambda)));
                }
            }
#endif
            var stmt = _syntaxFactory.ExpressionStatement(attributeLists: default, expr, SyntaxFactory.SemicolonToken);
            stmt.XGenerated = markAsGenerated;
            stmt.XNode = context.LinkTarget();
            return stmt;
        }

        protected ArgumentSyntax MakeArgument(ExpressionSyntax expr, bool byref = false)
        {
            SyntaxToken byrefToken = null;
            if (byref)
                byrefToken = SyntaxFactory.MakeToken(SyntaxKind.RefKeyword);
            return _syntaxFactory.Argument(null, byrefToken, expr);
        }
        protected BlockSyntax MakeBlock(IList<StatementSyntax> statements)
        {
            var stmts = _pool.Allocate<StatementSyntax>();
            foreach (var stmt in statements)
                stmts.Add(stmt);
            var result = MakeBlock(stmts);
            _pool.Free(stmts);
            return result;
        }
        protected BlockSyntax MakeBlock()
        {
            var block = _syntaxFactory.Block(
                        attributeLists: default,
                        openBraceToken: SyntaxFactory.OpenBraceToken,
                        statements: default,
                        closeBraceToken: SyntaxFactory.CloseBraceToken);
            block.XGenerated = true;
            return block;
        }
        protected BlockSyntax MakeBlock(SyntaxList<StatementSyntax> statements)
        {
            var block = _syntaxFactory.Block(
                        attributeLists: default,
                        openBraceToken: SyntaxFactory.OpenBraceToken,
                        statements,
                        closeBraceToken: SyntaxFactory.CloseBraceToken);
            block.XGenerated = true;
            return block;
        }

        protected ExpressionSyntax MakeDefault(TypeSyntax type)
        {
            if (type is PredefinedTypeSyntax pdts && pdts.Keyword.Kind == SyntaxKind.StringKeyword)
            {
                return GenerateLiteral("");
            }
            else
            {
                return _syntaxFactory.DefaultExpression(
                    SyntaxFactory.MakeToken(SyntaxKind.DefaultKeyword),
                    SyntaxFactory.OpenParenToken,
                    type,
                    SyntaxFactory.CloseParenToken);
            }
        }

        protected MemberDeclarationSyntax AddNameSpaceToMember(IXParseTree ns, MemberDeclarationSyntax m)
        {
            if (ns != null)
            {
                m = _syntaxFactory.NamespaceDeclaration(
                    attributeLists: default,
                    modifiers: default,
                    SyntaxFactory.MakeToken(SyntaxKind.NamespaceKeyword),
                    name: ns.Get<NameSyntax>(),
                    openBraceToken: SyntaxFactory.OpenBraceToken,
                    externs: default,
                    usings: default,
                    members: MakeList(m),
                    closeBraceToken: SyntaxFactory.CloseBraceToken,
                    semicolonToken: SyntaxFactory.SemicolonToken);

            }
            return m;

        }
        protected internal void AddUsingWhenMissing(TypeSyntax usingName, bool bStatic, bool bGlobal, bool bUnsafe, NameEqualsSyntax alias)
        {
            AddUsingWhenMissing(GlobalEntities.Usings, usingName, bStatic, bGlobal, bUnsafe, alias);
        }
        protected internal void AddUsingWhenMissing(SyntaxListBuilder<UsingDirectiveSyntax> usings, TypeSyntax usingName, bool bStatic, bool bGlobal, bool bUnsafe, NameEqualsSyntax alias)
        {
            bool found = false;
            for (int i = 0; i < usings.Count; i++)
            {
                UsingDirectiveSyntax u = usings[i];
                if (alias != null)
                {
                    // match alias AND name
                    if (u.Alias != null && XSharpString.Compare(u.Alias.Name.ToString(), alias.Name.ToString()) == 0
                        && XSharpString.Compare(u.NamespaceOrType?.ToString(), usingName.ToString()) == 0)
                    {
                        found = true;
                        break;
                    }
                }
                else if (XSharpString.Compare(u.NamespaceOrType?.ToString(), usingName.ToString()) == 0)
                {
                    found = true;
                    break;
                }
            }

            if (!found)
            {
                SyntaxToken tokenStatic = null;
                if (bStatic)
                    tokenStatic = SyntaxFactory.MakeToken(SyntaxKind.StaticKeyword);

                var u = _syntaxFactory.UsingDirective(
                    bGlobal ? SyntaxFactory.MakeToken(SyntaxKind.GlobalKeyword) : null,
                    SyntaxFactory.MakeToken(SyntaxKind.UsingKeyword),
                    tokenStatic,
                    bUnsafe ? SyntaxFactory.MakeToken(SyntaxKind.UnsafeKeyword) : null,
                    alias,
                    usingName,
                    SyntaxFactory.SemicolonToken);

                if (bGlobal) // Global usings must come before local ones!
                {
                    for (int i = 0; i < usings.Count; i++)
                    {
                        if (usings[i].GlobalKeyword == null)
                        {
                            var t = usings[i];
                            usings[i] = u;
                            u = t;
                        }
                    }
                }

                usings.Add(u);
            }
        }
        protected internal void AddUsingWhenMissing(SyntaxListBuilder<UsingDirectiveSyntax> usings, UsingDirectiveSyntax u)
        {
            AddUsingWhenMissing(usings, u.NamespaceOrType, u.StaticKeyword != null, u.GlobalKeyword != null, u.UnsafeKeyword != null, u.Alias);
        }

        protected void AddUsingWhenMissing(UsingDirectiveSyntax u)
        {
            AddUsingWhenMissing(GlobalEntities.Usings, u);
        }
        protected void AddUsingWhenMissing(string name, bool bStatic, NameEqualsSyntax alias)
        {
            NameSyntax usingName = GenerateQualifiedName(name);
            AddUsingWhenMissing(usingName, bStatic, false, false, alias);
        }

        protected NamespaceDeclarationSyntax GenerateNamespace(string name, SyntaxList<MemberDeclarationSyntax> members)
        {
            var r = _syntaxFactory.NamespaceDeclaration(
                attributeLists: default,
                modifiers: default,
                SyntaxFactory.MakeToken(SyntaxKind.NamespaceKeyword),
                name: GenerateQualifiedName(name),
                openBraceToken: SyntaxFactory.OpenBraceToken,
                externs: default,
                usings: default,
                members: members,
                closeBraceToken: SyntaxFactory.CloseBraceToken,
                semicolonToken: SyntaxFactory.SemicolonToken);
            return r;
        }

        private static void splitClassNameAndNamespace(ref string className, out string nameSpace)
        {
            nameSpace = "";
            if (className.Contains('.'))
            {
                nameSpace = className.Substring(0, className.LastIndexOf('.'));
                className = className.Substring(className.LastIndexOf('.') + 1);
            }
        }

        protected MemberDeclarationSyntax GenerateGlobalClass(string className, bool bInternalClass, bool withAttribs, SyntaxList<MemberDeclarationSyntax> members)
        {
            string nameSpace;
            splitClassNameAndNamespace(ref className, out nameSpace);
            SyntaxListBuilder modifiers = _pool.Allocate();
            if (bInternalClass)
                modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.InternalKeyword));
            else
                modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.PublicKeyword));
            modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.StaticKeyword));
            modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.PartialKeyword));
            MemberDeclarationSyntax r =
                _syntaxFactory.ClassDeclaration(
                attributeLists: withAttribs ? MakeCompilerGeneratedAttribute() : default,
                modifiers: modifiers.ToList<SyntaxToken>(),
                keyword: SyntaxFactory.MakeToken(SyntaxKind.ClassKeyword),
                identifier: SyntaxFactory.Identifier(className),
                typeParameterList: null,
                parameterList: null, // TODO nvk: parameterList
                baseList: null, // BaseListSyntax baseList = _syntaxFactory.BaseList(colon, list)
                constraintClauses: default,
                openBraceToken: SyntaxFactory.OpenBraceToken,
                members: members,
                closeBraceToken: SyntaxFactory.CloseBraceToken,
                semicolonToken: SyntaxFactory.SemicolonToken);
            _pool.Free(modifiers);
            r.XGenerated = true;
            if (nameSpace.Length > 0)
            {
                r = GenerateNamespace(nameSpace, MakeList(r));
                r.XGenerated = true;
            }
            return r;
        }

        protected MemberDeclarationSyntax GenerateGlobalClass(string className, bool internalClass, bool withAttribs, params MemberDeclarationSyntax[] members)
        {
            SyntaxListBuilder<MemberDeclarationSyntax> globalClassMembers = _pool.Allocate<MemberDeclarationSyntax>();
            string nameSpace;
            splitClassNameAndNamespace(ref className, out nameSpace);
            if (members.Length > 0)
            {
                foreach (var m in members)
                    globalClassMembers.Add(m);
            }
            else
            {
                // When no members defined then we create an empty static constructor
                var statements = _pool.Allocate<StatementSyntax>();
                statements.Add(GenerateEmptyStatement());
                var block = MakeBlock(statements);
                _pool.Free(statements);
                globalClassMembers.Add(
                        _syntaxFactory.ConstructorDeclaration(
                        attributeLists: MakeCompilerGeneratedAttribute(),
                        modifiers: TokenList(SyntaxKind.StaticKeyword),
                        identifier: SyntaxFactory.Identifier(className),
                        parameterList: EmptyParameterList(),
                        initializer: null,
                        body: block,
                        expressionBody: null,
                        semicolonToken: null)
                    );
            }
            SyntaxListBuilder modifiers = _pool.Allocate();
            if (internalClass)
                modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.InternalKeyword));
            else
                modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.PublicKeyword));
            modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.StaticKeyword));
            modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.PartialKeyword));
            MemberDeclarationSyntax classdecl =
                _syntaxFactory.ClassDeclaration(
                attributeLists: withAttribs ? MakeCompilerGeneratedAttribute() : default,
                modifiers: modifiers.ToList<SyntaxToken>(),
                keyword: SyntaxFactory.MakeToken(SyntaxKind.ClassKeyword),
                identifier: SyntaxFactory.Identifier(className),
                typeParameterList: null,
                parameterList: null, // TODO nvk: parameterList
                baseList: null, // BaseListSyntax baseList = _syntaxFactory.BaseList(colon, list)
                constraintClauses: default,
                openBraceToken: SyntaxFactory.OpenBraceToken,
                members: globalClassMembers,
                closeBraceToken: SyntaxFactory.CloseBraceToken,
                semicolonToken: SyntaxFactory.SemicolonToken);
            _pool.Free(modifiers);
            _pool.Free(globalClassMembers);
            classdecl.XGenerated = true;
            if (className != XSharpSpecialNames.ModuleName)
                classdecl.XDefaultTree = true;
            classdecl.XNode = new XSharpParserRuleContext();
            if (nameSpace.Length > 0)
            {
                classdecl = GenerateNamespace(nameSpace, MakeList(classdecl));
                classdecl.XGenerated = true;
            }
            return classdecl;
        }

        static bool IsTypeEqual(TypeSyntax t1, TypeSyntax t2)
        {
            var id1 = t1.ToFullString().Replace(" ", "");
            var id2 = t2.ToFullString().Replace(" ", "");
            if (id1.IndexOf('.') > 0)
                id1 = id1.Substring(id1.LastIndexOf('.') + 1);
            if (id2.IndexOf('.') > 0)
                id2 = id2.Substring(id2.LastIndexOf('.') + 1);

            return XSharpString.Compare(id1, id2) == 0;
        }

        internal MemberDeclarationSyntax GeneratePartialProperyMethod(XP.IMethodContext context, bool Access, bool Static)
        {
            string suffix;
            TypeSyntax returntype;
            if (Access)
            {
                suffix = XSharpSpecialNames.AccessSuffix;
                returntype = getReturnType(context);
            }
            else
            {
                suffix = XSharpSpecialNames.AssignSuffix;
                returntype = VoidType;
            }
            var nobody = context.ExpressionBody != null;
            var name = SyntaxFactory.Identifier(context.Id.GetText() + suffix);
            var parameters = getParameters(context.ParamList);
            SyntaxList<SyntaxToken> mods;
            if (Static)
                mods = TokenList(SyntaxKind.PrivateKeyword, SyntaxKind.StaticKeyword);
            else
                mods = TokenList(SyntaxKind.PrivateKeyword);

            var member = context.CsNode as MethodDeclarationSyntax;
            var body = member.Body;
            var expressionBody = GetExpressionBody(context.ExpressionBody);

            MemberDeclarationSyntax m = _syntaxFactory.MethodDeclaration(
                 attributeLists: null,
                 modifiers: mods,
                 returnType: returntype,
                 explicitInterfaceSpecifier: null,
                 identifier: name,
                 typeParameterList: getTypeParameters(context.TypeParameters),
                 parameterList: parameters,
                 constraintClauses: getTypeConstraints(context._ConstraintsClauses),
                 body: body,
                 expressionBody: expressionBody,
                 semicolonToken: SyntaxFactory.SemicolonToken
                 );
            var rule = context as XSharpParserRuleContext;
            rule.Put(m);
            return m;
        }

        internal MemberDeclarationSyntax GenerateVoProperty(SyntaxClassEntities.VoPropertyInfo vop, XSharpParserRuleContext context)
        {
            var getMods = _pool.Allocate();
            var setMods = _pool.Allocate();
            bool mergePartialDeclarations = (context == null);
            var outerMods = _pool.Allocate();
            int getVisLvl;
            int setVisLvl;
            var AccMet = vop.DupAccess ?? vop.AccessMethodCtx;
            var AssMet = vop.DupAssign ?? vop.AssignMethodCtx;

            if ((AccMet == null || AssMet == null) && !mergePartialDeclarations)
            {
                // When one of the two is missing and we are in a partial class
                // then we generate a normal method. Later from the LanguageParser
                // we will generate a property and in its body we will call the generated method
                if (context is XP.ITypeContext ent && ent.TypeData.Partial)
                {
                    MemberDeclarationSyntax result;
                    ent.TypeData.PartialProps = true;
                    if (ent is XP.IPartialPropertyContext)
                    {
                        var cls = ent as XP.IPartialPropertyContext;
                        if (cls.PartialProperties == null)
                            cls.PartialProperties = new List<XP.IMethodContext>();

                        var met = AccMet ?? AssMet;
                        cls.PartialProperties.Add(met);
                        var rule = met as XSharpParserRuleContext;
                        if (rule.Parent is XP.ClsmethodContext cmc)
                        {
                            if (rule.CsNode == null)
                                rule.PutUnlinked(cmc.CsNode);
                            cmc.PutUnlinked(null);
                        }
                        else if (rule.Parent is XP.FoxclsmethodContext fmc)
                        {
                            if (rule.CsNode == null)
                                rule.PutUnlinked(fmc.CsNode);
                            fmc.PutUnlinked(null);
                        }
                    }
                    if (AccMet != null)
                    {
                        bool bStatic = false;
                        if (AccMet.Mods?._Tokens != null)
                        {
                            bStatic = AccMet.Mods._Tokens.Any(t => t.Type == XSharpLexer.STATIC);
                        }
                        result = GeneratePartialProperyMethod(AccMet, true, bStatic);
                    }
                    else
                    {
                        bool bStatic = false;
                        if (AssMet.Mods?._Tokens != null)
                        {
                            bStatic = AssMet.Mods._Tokens.Any(t => t.Type == XSharpLexer.STATIC);
                        }
                        result = GeneratePartialProperyMethod(AssMet, false, bStatic);
                    }
                    GlobalEntities.HasPartialType = true;
                    return result;
                }
            }

            #region modifiers and visibility
            if (AccMet != null)
            {
                if (AccMet.Mods != null)
                {
                    getMods.AddRange(AccMet.Mods.GetList<SyntaxToken>());
                }
                else if (!AccMet.IsInInterface)
                {
                    bool enforceOverride = _options.HasOption(CompilerOption.EnforceOverride, context, PragmaOptions);
                    getMods.FixDefaultVisibility();
                    if (_options.HasOption(CompilerOption.VirtualInstanceMethods, context, PragmaOptions) && !AccMet.IsInStructure)
                    {
                        getMods.FixVirtual(enforceOverride);
                    }
                    else
                    {
                        getMods.FixOverride(enforceOverride);
                    }
                }
                getVisLvl = getMods.GetVisibilityLevel();
            }
            else
                getVisLvl = 15;
            if (AssMet != null)
            {
                if (AssMet.Mods != null)
                {
                    setMods.AddRange(AssMet.Mods.GetList<SyntaxToken>());
                }
                else if (!((XSharpParserRuleContext)AssMet).isInInterface())
                {
                    setMods.FixDefaultVisibility();
                    var assign = (XSharpParserRuleContext)AssMet;
                    bool enforceOverride = _options.HasOption(CompilerOption.EnforceOverride, context, PragmaOptions);
                    if (_options.HasOption(CompilerOption.VirtualInstanceMethods, assign, PragmaOptions) && !assign.isInStructure())
                    {
                        setMods.FixVirtual(enforceOverride);
                    }
                    else
                    {
                        setMods.FixOverride(enforceOverride);
                    }
                }
                setVisLvl = setMods.GetVisibilityLevel();
            }
            else
            {
                setVisLvl = 15;
            }
            if (getVisLvl <= setVisLvl)
            {
                outerMods.AddRange(getMods.ToList());
                getMods.Clear();
            }
            else
            {
                outerMods.AddRange(setMods.ToList());
                setMods.Clear();
            }
            var rawMods = getVisLvl <= setVisLvl ? setMods : getMods;
            var innerMods = _pool.Allocate();
            for (int i = 0; i < rawMods.Count; i++)
            {
                var t = rawMods[i];
                if (!outerMods.Any(t.RawKind))
                {
                    if (!SyntaxFacts.IsAccessibilityModifier((SyntaxKind)t.RawKind))
                    {
                        t = ((CSharpSyntaxNode)t).WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_BadMemberFlag, t));
                    }
                    innerMods.Add(t);
                }
            }
            _pool.Free(rawMods);
            if (getVisLvl <= setVisLvl)
            {
                setMods = innerMods;
            }
            else
            {
                getMods = innerMods;
            }
            #endregion
            #region Property Type
            TypeSyntax voPropType;
            var typeMatch = true;
            if (AssMet != null && AssMet.ParamList != null && AssMet.ParamList._Params?.Count > 0)
            {
                voPropType = getDataType(AssMet.ParamList._Params[0].Type);
                if (AccMet != null)
                {
                    var accType = getReturnType(AccMet);
                    typeMatch = IsTypeEqual(voPropType, accType);
                }
            }
            else if (AccMet != null)
            {
                voPropType = getReturnType(AccMet);
            }
            else
            {
                voPropType = _getMissingType();
            }
            voPropType.XCanBeVoStruct = true;
            #endregion
            #region Parameters
            BracketedParameterListSyntax voPropParams;
            ArgumentSyntax[] voPropArgs;
            int accParamCount = 0;
            int assParamCount = 0;
            if (AssMet != null && AssMet?.ParamList != null)
            {
                assParamCount = AssMet.ParamList._Params.Count;
            }
            if (AccMet != null && AccMet.ParamList != null)
            {
                accParamCount = AccMet.ParamList._Params.Count;
            }
            if (assParamCount > 1)
            {
                var @params = ArrayBuilder<XP.ParameterContext>.GetInstance();
                foreach (var p in AssMet.ParamList._Params.Skip(1))
                {
                    @params.Add(p);
                }
                voPropParams = _syntaxFactory.BracketedParameterList(
                    SyntaxFactory.OpenBracketToken,
                    MakeSeparatedList<ParameterSyntax>(@params),
                    SyntaxFactory.CloseBracketToken);
                voPropArgs = @params.Select(pCtx => _syntaxFactory.Argument(null, null, GenerateSimpleName(pCtx.Id.Start.Text))).ToArray();
            }
            else if (accParamCount > 0)
            {
                voPropParams = _syntaxFactory.BracketedParameterList(
                    SyntaxFactory.OpenBracketToken,
                    MakeSeparatedList<ParameterSyntax>(AccMet.ParamList._Params),
                    SyntaxFactory.CloseBracketToken);
                voPropArgs = AccMet.ParamList._Params.Select(pCtx => _syntaxFactory.Argument(null, null, GenerateSimpleName(pCtx.Id.Start.Text))).ToArray();
            }
            else
            {
                voPropParams = null;
                voPropArgs = Array.Empty<ArgumentSyntax>();
            }
            #endregion
            var accessors = new List<AccessorDeclarationSyntax>();
            IXParseTree xnode = null;
            bool paramMatch = true;
            #region ACCESS = Get Accessor
            if (AccMet != null)
            {
                // Create the GET accessor.
                bool isInInterfaceOrAbstract = AccMet.IsInInterface ||
                    outerMods.Any((int)SyntaxKind.AbstractKeyword) ||
                    outerMods.Any((int)SyntaxKind.ExternKeyword);
                var m = AccMet.Get<MethodDeclarationSyntax>();
                var args = MakeArgumentList(voPropArgs);
                var nobody = isInInterfaceOrAbstract || AccMet.ExpressionBody != null;
                BlockSyntax block = nobody ? null : m.Body;
                var expressionBody = GetExpressionBody(AccMet.ExpressionBody);
                if (AssMet != null)
                {
                    // When both Access and Assign exist, then check the parameter names and types
                    if (accParamCount != assParamCount - 1)
                    {
                        paramMatch = false;
                    }
                    else if (assParamCount > 1)
                    {
                        // Match the parameter names
                        // The correct order of the parameters in an assign is:
                        // value, [index1 [, index2 [, index3]]]
                        // and the matching Access parameters must be (of course)
                        // [index1 [, index2 [, index3]]]
                        for (int iParam = 0; iParam < assParamCount - 1 && paramMatch; iParam++)
                        {
                            var name1 = AccMet.ParamList._Params[iParam].Id.GetText();
                            var name2 = AssMet.ParamList._Params[iParam + 1].Id.GetText();
                            var type1 = getDataType(AccMet.ParamList._Params[iParam].Type);
                            var type2 = getDataType(AssMet.ParamList._Params[iParam + 1].Type);
                            if (XSharpString.Compare(name1, name2) != 0
                                || !IsTypeEqual(type1, type2))
                            {
                                paramMatch = false;
                            }
                        }
                    }
                }
                if (mergePartialDeclarations)
                {
                    // change the body to call the generated access
                    ExpressionSyntax methodCall;
                    var name = AccMet.Id.GetText() + XSharpSpecialNames.AccessSuffix;
                    if (accParamCount == 0)
                    {
                        if (vop.IsStatic)
                        {
                            methodCall = GenerateMethodCall(name, EmptyArgumentList(), true);
                        }
                        else
                        {
                            methodCall = GenerateThisMethodCall(name, EmptyArgumentList(), true);
                        }
                    }
                    else
                    {
                        var a = new List<ArgumentSyntax>();
                        foreach (var p in AccMet.ParamList._Params)
                        {
                            a.Add(MakeArgument(GenerateSimpleName(p.Id.GetText())));
                        }
                        if (vop.IsStatic)
                        {
                            methodCall = GenerateMethodCall(name, MakeArgumentList(a.ToArray()), true);
                        }
                        else
                        {
                            methodCall = GenerateThisMethodCall(name, MakeArgumentList(a.ToArray()), true);
                        }
                    }
                    block = MakeBlock(GenerateReturn(methodCall, true));
                    block.XGenerated = true;
                }

                var accessor = _syntaxFactory.AccessorDeclaration(SyntaxKind.GetAccessorDeclaration,
                        default,
                        getMods.ToList<SyntaxToken>(),
                        SyntaxFactory.MakeToken(SyntaxKind.GetKeyword),
                        nobody ? null : block,
                        expressionBody,
                        isInInterfaceOrAbstract ? null : m.SemicolonToken);
                accessor.XGenerated = mergePartialDeclarations;
                if (vop.DupAccess != null)
                {
                    accessor = accessor.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_DuplicateAccessor));
                }
                if (!paramMatch)
                {
                    var diag = new SyntaxDiagnosticInfo(ErrorCode.ERR_AccessAssignParametersMutchMatch);
                    accessor = accessor.WithAdditionalDiagnostics(diag);
                }
                if (!typeMatch)
                {
                    var diag = new SyntaxDiagnosticInfo(ErrorCode.ERR_AccessAssignTypesMutchMatch);
                    accessor = accessor.WithAdditionalDiagnostics(diag);
                }
                if (AccMet.CsNode is CSharpSyntaxNode node && node.ContainsDiagnostics)
                {
                    var diag = node.GetDiagnostics();
                    accessor = accessor.WithAdditionalDiagnostics(diag);
                }
                accessors.Add(accessor);
                AccMet.Put(accessor);
                if (AccMet.Parent is XP.ClsmethodContext cmc)
                {
                    cmc.PutUnlinked(null);
                }
                else if (AccMet.Parent is XP.FoxmethodContext fmc)
                {
                    fmc.PutUnlinked(null);
                }
                xnode = AccMet;
            }
            #endregion
            #region ASSIGN = Set Accessor
            bool missingParam = false;
            if (AssMet != null)
            {
                bool isInInterfaceOrAbstract = AssMet.IsInInterface ||
                    outerMods.Any((int)SyntaxKind.AbstractKeyword) ||
                    outerMods.Any((int)SyntaxKind.ExternKeyword);
                var m = AssMet.Get<MethodDeclarationSyntax>();
                var nobody = isInInterfaceOrAbstract || AssMet.ExpressionBody != null;
                var expressionBody = GetExpressionBody(AssMet.ExpressionBody);
                BlockSyntax block = nobody ? null : m.Body;
                if (!isInInterfaceOrAbstract)
                {
                    if (mergePartialDeclarations)
                    {

                        var a = new List<ArgumentSyntax>() { MakeArgument(GenerateSimpleName("value")) };
                        if (assParamCount > 1)
                        {
                            for (int i = 1; i < assParamCount; i++)
                            {
                                var paramName = AssMet.ParamList._Params[i].Id.GetText();
                                a.Add(MakeArgument(GenerateSimpleName(paramName)));
                            }
                        }
                        var name = AssMet.Id.GetText() + XSharpSpecialNames.AssignSuffix;
                        var mcall = GenerateThisMethodCall(name, MakeArgumentList(a.ToArray()), true);
                        var stmt = GenerateExpressionStatement(mcall, context);
                        block = MakeBlock(stmt);
                        block.XGenerated = true;
                    }
                    else
                    {
                        var paramName = "value";
                        if (assParamCount > 0)
                        {
                            paramName = AssMet.ParamList._Params[0].Id.GetText();

                        }
                        else
                        {
                            missingParam = true;
                        }
                        // when the name of the original parameter is value, then there is no need to change things
                        if (XSharpString.Compare(paramName, "value") == 0)
                        {
                            block = m.Body;
                        }
                        else
                        {
                            // else create a local with the original parameter name and an assignment from the new value parameter
                            var stmts = new List<StatementSyntax>();
                            var locdecl = GenerateLocalDecl(paramName, _impliedType, GenerateSimpleName("value"));
                            stmts.Add(locdecl);
                            foreach (var stmt in m.Body.Statements)
                            {
                                stmts.Add(stmt);
                            }
                            block = MakeBlock(stmts);
                        }
                    }
                }
                var accessor = _syntaxFactory.AccessorDeclaration(SyntaxKind.SetAccessorDeclaration,
                        default,
                        setMods.ToList<SyntaxToken>(),
                        SyntaxFactory.MakeToken(SyntaxKind.SetKeyword),
                        nobody ? null : block,
                        expressionBody,
                        isInInterfaceOrAbstract ? null : m.SemicolonToken);
                accessor.XGenerated = mergePartialDeclarations;
                if (vop.DupAssign != null)
                {
                    accessor = accessor.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_DuplicateAccessor));
                }
                if (missingParam)
                {
                    accessor = accessor.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_AssignMethodsMustHaveAParameter));
                }
                if (!paramMatch)
                {
                    var diag = new SyntaxDiagnosticInfo(ErrorCode.ERR_AccessAssignParametersMutchMatch);
                    accessor = accessor.WithAdditionalDiagnostics(diag);
                }
                if (!typeMatch)
                {
                    var diag = new SyntaxDiagnosticInfo(ErrorCode.ERR_AccessAssignTypesMutchMatch);
                    accessor = accessor.WithAdditionalDiagnostics(diag);
                }
                if (AssMet.CsNode is CSharpSyntaxNode node && node.ContainsDiagnostics)
                {
                    var diag = node.GetDiagnostics();
                    accessor = accessor.WithAdditionalDiagnostics(diag);
                }
                accessors.Add(accessor);
                AssMet.Put(accessor);
                if (AssMet.Parent is XP.ClsmethodContext cmc)
                {
                    cmc.PutUnlinked(null);
                }
                else if (AssMet.Parent is XP.FoxmethodContext fmc)
                {
                    fmc.PutUnlinked(null);
                }
                if (xnode == null)
                    xnode = AssMet;
            }
            #endregion
            BasePropertyDeclarationSyntax prop;
            var accessorList = MakeAccessorList(accessors);
            // A Property in Roslyn is either an Indexer (when there are parameters)
            // or a property
            if (voPropParams != null)
            {
                prop = _syntaxFactory.IndexerDeclaration(
                    attributeLists: default,
                    modifiers: outerMods.ToList<SyntaxToken>(),
                    type: voPropType,
                    explicitInterfaceSpecifier: null,
                    thisKeyword: SyntaxFactory.MakeToken(SyntaxKind.ThisKeyword, vop.idName.Text),
                    parameterList: voPropParams,
                    accessorList: accessorList,
                    expressionBody: null,
                    semicolonToken: SyntaxFactory.SemicolonToken);
            }
            else
            {
                prop = _syntaxFactory.PropertyDeclaration(
                    attributeLists: default,
                    modifiers: outerMods.ToList<SyntaxToken>(),
                    type: voPropType,
                    explicitInterfaceSpecifier: null,
                    identifier: vop.idName,
                    accessorList: accessorList,
                    expressionBody: null,
                    initializer: null,
                    semicolonToken: SyntaxFactory.SemicolonToken);
            }

            _pool.Free(getMods);
            _pool.Free(setMods);
            _pool.Free(outerMods);
            prop.XNode = xnode.LinkTarget();
            return prop;
        }

        #endregion

        #region Generic Visitor methods
        public override void VisitErrorNode([NotNull] IErrorNode node)
        {
        }

        public override void VisitTerminal(ITerminalNode node)
        {
        }

        public override void EnterEveryRule([NotNull] ParserRuleContext context)
        {
#if DEBUG && DUMP_TREE
            var s = context.GetType().ToString();
            s = s.Substring(s.LastIndexOfAny(".+".ToCharArray())+1);
            s = s.Replace("Context","");
            System.Diagnostics.Trace.WriteLine(string.Format("{0}=> ({1},{2}) {3} [{4}] <{5}>",new string(' ',context.Depth()),context.Start.Line,context.Start.Column,s,context.Start.Text,XP.DefaultVocabulary.GetSymbolicName(context.Start.Type)));
#endif

            if (context is XP.IEntityContext ent)
                Entities.Push(ent);

        }
        public override void ExitEveryRule([NotNull] ParserRuleContext context)
        {
            if (context is XP.IEntityContext && CurrentEntity == context)
                Entities.Pop();
        }
        #endregion

        #region Main Entrypoints

        public override void EnterScript([NotNull] XP.ScriptContext context)
        {
            GlobalClassEntities = CreateClassEntities();
            ClassEntities.Push(GlobalClassEntities);

            if (context._References?.Count > 0 || context._Includes?.Count > 0)
            {
                var dirs = _pool.Allocate();
                foreach (var @ref in context._References)
                {
                    var arg = @ref.SyntaxLiteralValue(_options);
                    dirs.Add(_syntaxFactory.ReferenceDirectiveTrivia(SyntaxFactory.MissingToken(SyntaxKind.HashToken),
                        SyntaxFactory.MissingToken(SyntaxKind.ReferenceKeyword),
                        arg,
                        SyntaxFactory.MissingToken(SyntaxKind.EndOfDirectiveToken), true));
                }
                foreach (var inc in context._Includes)
                {
                    var arg = inc.SyntaxLiteralValue(_options);
                    dirs.Add(_syntaxFactory.LoadDirectiveTrivia(SyntaxFactory.MissingToken(SyntaxKind.HashToken),
                        SyntaxFactory.MissingToken(SyntaxKind.LoadKeyword),
                        arg,
                        SyntaxFactory.MissingToken(SyntaxKind.EndOfDirectiveToken), true));
                }
                // HACK: Insert a dummy extern alias to ensure it is the first token in the compilation unit (it will be ignored during imports handling)
                GlobalEntities.Externs.Add(_syntaxFactory.ExternAliasDirective(
                    SyntaxFactory.MissingToken(dirs.ToListNode(), SyntaxKind.ExternKeyword, null),
                    SyntaxFactory.MissingToken(SyntaxKind.AliasKeyword),
                    SyntaxFactory.Identifier(XSharpSpecialNames.ScriptDummy),
                    SyntaxFactory.MissingToken(SyntaxKind.SemicolonToken)
                    ));
                _pool.Free(dirs);
            }
        }

        public override void ExitScript([NotNull] XP.ScriptContext context)
        {
            var generated = ClassEntities.Pop();
            GlobalEntities.Members.AddRange(generated.Members);
            generated.Free();

            // Add: using static Functions
            AddUsingWhenMissing(this.GlobalClassName, true, null);

            // Add: using System
            AddUsingWhenMissing("System", false, null);
        }

        public override void ExitScriptEntity([NotNull] XP.ScriptEntityContext context)
        {
            if (context.Entity != null)
            {
                var s = context.Entity.CsNode;

                if (s is NamespaceDeclarationSyntax)
                {
                    ParseErrors.Add(new ParseErrorData(context.Entity, ErrorCode.ERR_NamespaceNotAllowedInScript));
                    GlobalEntities.Members.Add(s as MemberDeclarationSyntax);
                }
                else if (s is MemberDeclarationSyntax)
                    GlobalEntities.Members.Add(s as MemberDeclarationSyntax);
                else if (s is UsingDirectiveSyntax)
                {
                    var u = s as UsingDirectiveSyntax;
                    AddUsingWhenMissing(u);
                }
                else if (s is AttributeListSyntax)
                {
                    ParseErrors.Add(new ParseErrorData(context.Entity, ErrorCode.ERR_AttributesNotAllowed));
                    GlobalEntities.Attributes.Add(s as AttributeListSyntax);
                }
                else if (s is ExternAliasDirectiveSyntax)
                {
                    GlobalEntities.Externs.Add(s as ExternAliasDirectiveSyntax);
                }
            }
            else if (context.Stmt != null)
            {
                var s = context.Stmt.CsNode;
                if (s is SyntaxList<StatementSyntax>)
                {
                    foreach (var stmt in context.Stmt.GetList<StatementSyntax>())
                    {
                        if ((stmt is LocalDeclarationStatementSyntax local) && !stmt.ContainsDiagnostics)
                        {
                            var decl = _syntaxFactory.FieldDeclaration(
                                attributeLists: default,
                                local.Modifiers,
                                local.Declaration,
                                local.SemicolonToken);
                            if (stmt.XNode.ContextOf() is XSharpParserRuleContext xnode)
                            {
                                xnode.Put(decl);
                            }
                            GlobalClassEntities.Members.Add(decl);
                        }
                        else
                        {

                            var globstmt = _syntaxFactory.GlobalStatement(stmt);
                            if (stmt.XNode.ContextOf() is XSharpParserRuleContext xnode)
                            {
                                xnode.Put(globstmt);
                            }
                            GlobalClassEntities.Members.Add(globstmt);
                        }
                    }
                }
                else if (context.Stmt is XP.ExpressionStmtContext)
                {
                    if (s is BlockSyntax b)
                    {
                        foreach (var stmt in b.Statements)
                        {
                            var globstmt = _syntaxFactory.GlobalStatement(
                                _syntaxFactory.ExpressionStatement(
                                    attributeLists: default,
                                    ((ExpressionStatementSyntax)stmt).Expression,
                                    SyntaxFactory.MissingToken(SyntaxKind.SemicolonToken)));
                            if (stmt != null && stmt.XNode.ContextOf() is XSharpParserRuleContext xnode)
                            {
                                xnode.Put(globstmt);
                            }
                            GlobalClassEntities.Members.Add(globstmt);
                        }
                    }
                    else
                    {
                        var node = s as CSharpSyntaxNode;
                        var globstmt = _syntaxFactory.GlobalStatement(
                            _syntaxFactory.ExpressionStatement(
                                attributeLists: default,
                                ((ExpressionStatementSyntax)s).Expression,
                                SyntaxFactory.MissingToken(SyntaxKind.SemicolonToken))
                            );
                        if (node != null && node.XNode.ContextOf() is XSharpParserRuleContext xnode)
                        {
                            xnode.Put(globstmt);
                        }
                        GlobalClassEntities.Members.Add(globstmt);
                    }
                }
                else
                {
                    GlobalClassEntities.Members.Add(_syntaxFactory.GlobalStatement(context.Stmt.Get<StatementSyntax>()));
                }
            }
            /*else if (context.Decl != null)
            {
                GlobalEntities.Members.Add(context.Decl.Get<MemberDeclarationSyntax>());
            }*/
        }

        public override void EnterMacroScript([NotNull] XP.MacroScriptContext context)
        {
            GlobalClassEntities = CreateClassEntities();
            ClassEntities.Push(GlobalClassEntities);
        }

        public override void ExitMacroScript([NotNull] XP.MacroScriptContext context)
        {
            ExpressionSyntax e = null;
            var (cbExpr, code) = MacroScriptParts(context);
            if (cbExpr != null)
            {
                e = cbExpr.Get<ExpressionSyntax>();
                e.XNode = null;
            }
            else if (code != null)
            {
                var node = code.CsNode;
                var body = node as BlockSyntax;
                var expr = node as ExpressionSyntax;
                if (body != null || expr != null)
                {
                    e = _syntaxFactory.ParenthesizedLambdaExpression(
                        attributeLists: default, // TODO nvk
                        modifiers: default,
                        returnType: null, // TODO nvk
                        parameterList: EmptyParameterList(),
                        arrowToken: SyntaxFactory.MakeToken(SyntaxKind.EqualsGreaterThanToken),
                        block: body,
                        expressionBody: expr);
                }
            }
            if (e == null)
            {
                e = _syntaxFactory.ParenthesizedLambdaExpression(
                    attributeLists: default, // TODO nvk
                    modifiers: default,
                    returnType: null, // TODO nvk
                    parameterList: EmptyParameterList(),
                    arrowToken: SyntaxFactory.MakeToken(SyntaxKind.EqualsGreaterThanToken),
                    block: null,
                    expressionBody: MakeDefault(ObjectType));
            }
            /*if (_options.HasRuntime)
            {
                var decl = GenerateLocalDecl("$result", _syntaxFactory.IdentifierName(SyntaxFactory.MakeIdentifier("CODEBLOCK")), e);
                GlobalClassEntities.Members.Add(_syntaxFactory.GlobalStatement(decl));
                e = _syntaxFactory.IdentifierName(SyntaxFactory.MakeIdentifier("$res"));
            }*/
            GlobalClassEntities.Members.Add(_syntaxFactory.GlobalStatement(
                _syntaxFactory.ExpressionStatement(
                 attributeLists: default,
                 e,
                 SyntaxFactory.MissingToken(SyntaxKind.SemicolonToken))
                ));

            var generated = ClassEntities.Pop();
            GlobalEntities.Members.AddRange(generated.Members);
            generated.Free();

            // Add: using static Functions
            AddUsingWhenMissing(this.GlobalClassName, true, null);

            // Add: using System
            AddUsingWhenMissing("System", false, null);
        }

        protected void _enterSource(XP.ISourceContext context)
        {
            //System.Diagnostics.Debug.WriteLine("Enter Source " + _fileName);
            GlobalClassEntities = CreateClassEntities();
            ClassEntities.Push(GlobalClassEntities);
        }
        public override void EnterSource([NotNull] XP.SourceContext context)
        {
            _enterSource(context);
        }

        protected void ProcessEntity(SyntaxListBuilder<MemberDeclarationSyntax> globalTypes, XSharpParserRuleContext context)
        {
            var s = context.CsNode;
            if (s == null)
                return;
            if (s is NamespaceDeclarationSyntax)
            {
                GlobalEntities.Members.Add(s as MemberDeclarationSyntax);
            }
            else if (s is MemberDeclarationSyntax)
            {
                globalTypes.Add(s as MemberDeclarationSyntax);
            }
            else if (s is UsingDirectiveSyntax)
            {
                var u = s as UsingDirectiveSyntax;
                AddUsingWhenMissing(u);
            }
            else if (s is AttributeListSyntax)
            {
                GlobalEntities.Attributes.Add(s as AttributeListSyntax);
            }
            else if (s is ExternAliasDirectiveSyntax)
            {
                GlobalEntities.Externs.Add(s as ExternAliasDirectiveSyntax);
            }
        }
        protected BlockSyntax processEntityBody(XP.IMemberWithBodyContext entity)
        {
            if (entity.Statements == null)
                return null;
            entity.Statements.SetSequencePoint();
            var body = entity.Statements.Get<BlockSyntax>();
            if (entity is XP.IBodyWithLocalFunctions iblf)
            {
                if (iblf.LocalFunctions?.Count > 0)
                {
                    var stmts = _pool.Allocate<StatementSyntax>();
                    stmts.AddRange(body.Statements);
                    foreach (LocalFunctionStatementSyntax local in iblf.LocalFunctions)
                    {
                        stmts.Add(local);
                    }
                    var newbody = body.Update(body.AttributeLists, body.OpenBraceToken, stmts, body.CloseBraceToken);
                    _pool.Free(stmts);

                    if (body.XNode != null)
                    {
                        body.XNode.Put(newbody);
                    }
                    body = newbody;
                }
            }
            return body;
        }

        protected ParameterListSyntax getParameters(IXParseTree context)
        {
            return context?.Get<ParameterListSyntax>() ?? EmptyParameterList();
        }
        protected static SyntaxList<AttributeListSyntax> getAttributes(IXParseTree attributes)
        {
            return attributes?.GetList<AttributeListSyntax>() ?? default;
        }

        protected static TypeParameterListSyntax getTypeParameters(IXParseTree context)
        {
            if (context != null)
                return context.Get<TypeParameterListSyntax>();
            return null;
        }
        protected SyntaxList<TypeParameterConstraintClauseSyntax> getTypeConstraints(IEnumerable<IXParseTree> context)
        {
            return MakeList<TypeParameterConstraintClauseSyntax>(context);
        }
        protected TypeSyntax getDataType(IXParseTree context)
        {
            if (context != null)
                return context.Get<TypeSyntax>();
            return _getMissingType();
        }
        protected TypeSyntax getReturnType(XP.IMemberContext context)
        {
            if (context.ReturnType == null &&
                context.Data.HasClipperCallingConvention)
                return DefaultType();
            return getDataType(context.ReturnType);
        }
        internal void SetPragmas(IList<PragmaBase> pragmas)
        {
            var warningDirectives = new List<PragmaWarningDirectiveTriviaSyntax>();
            var nullableDirectives = new List<NullableDirectiveTriviaSyntax>();
            List<PragmaOption> options = new List<PragmaOption>();
            List<PragmaWarning> warnings = new List<PragmaWarning>();
            List<PragmaNullable> nullables = new List<PragmaNullable>();
            foreach (var pragma in pragmas)
            {
                switch (pragma)
                {
                    case PragmaWarning pw:
                        warnings.Add(pw);
                        break;
                    case PragmaOption po:
                        options.Add(po);
                        break;
                    case PragmaNullable pn:
                        nullables.Add(pn);
                        break;
                }
            }
            foreach (var warning in warnings)
            {
                SyntaxToken kind1;
                SyntaxToken kind2;
                kind1 = SyntaxFactory.MakeToken(SyntaxKind.WarningKeyword, warning.Warning.Text);
                if (warning.State == Pragmastate.Off)
                {
                    kind2 = SyntaxFactory.MakeToken(SyntaxKind.DisableKeyword, warning.Switch.Text);
                }
                else
                {
                    kind2 = SyntaxFactory.MakeToken(SyntaxKind.RestoreKeyword, warning.Switch.Text);
                }

                var list = new List<ExpressionSyntax>();
                foreach (var token in warning.Numbers)
                {
                    if (token.Type == XSharpParser.INT_CONST)
                    {
                        var num = token.SyntaxLiteralValue(_options);
                        list.Add(GenerateLiteral((int)num.Value));
                    }
                    else
                    {
                        var id = _syntaxFactory.IdentifierName(SyntaxFactory.MakeIdentifier(token.Text.ToUpperInvariant()));
                        list.Add(id);
                    }
                }

                var pragma = SyntaxFactory.PragmaWarningDirectiveTrivia(
                    SyntaxFactory.MakeToken(SyntaxKind.HashToken),
                    SyntaxFactory.MakeToken(SyntaxKind.PragmaKeyword),
                    kind1, kind2, MakeSeparatedList(list.ToArray()),
                    SyntaxFactory.MakeToken(SyntaxKind.EndOfDirectiveToken),
                    true);

                var context = new XSharpParserRuleContext
                {
                    Start = warning.Token
                };
                pragma.XNode = context.LinkTarget();
                context.CsNode = pragma;
                warningDirectives.Add(pragma);
            }

            foreach (var nullable in nullables)
            {
                SyntaxToken settingToken;
                SyntaxToken targetToken = null;
                switch (nullable.State)
                {
                    case Pragmastate.Off:
                        settingToken = SyntaxFactory.MakeToken(SyntaxKind.DisableKeyword, nullable.SwitchToken.Text);
                        break;
                    case Pragmastate.On:
                        settingToken = SyntaxFactory.MakeToken(SyntaxKind.EnableKeyword, nullable.SwitchToken.Text);
                        break;
                    default:
                        settingToken = SyntaxFactory.MakeToken(SyntaxKind.RestoreKeyword, nullable.SwitchToken.Text);
                        break;
                }
                if (nullable.TargetKind != SyntaxKind.None && nullable.OptionToken != null)
                {
                    targetToken = SyntaxFactory.MakeToken(nullable.TargetKind, nullable.OptionToken.Text);
                }

                var pragma = SyntaxFactory.NullableDirectiveTrivia(
                    SyntaxFactory.MakeToken(SyntaxKind.HashToken),
                    SyntaxFactory.MakeToken(SyntaxKind.NullableKeyword, nullable.Token.Text),
                    settingToken,
                    targetToken,
                    SyntaxFactory.MakeToken(SyntaxKind.EndOfDirectiveToken),
                    true);
                var context = new XSharpParserRuleContext
                {
                    Start = nullable.Token
                };
                pragma.XNode = context.LinkTarget();
                context.CsNode = pragma;
                nullableDirectives.Add(pragma);
            }

            this.PragmaOptions = options;
            this.PragmaWarnings = warningDirectives;
            this.PragmaNullable = nullableDirectives;
        }
        protected void finishCompilationUnit(SyntaxListBuilder<MemberDeclarationSyntax> globalTypes)
        {
            FinalizeGlobalEntities();

            var generated = ClassEntities.Pop();
            if (generated.Members.Count > 0)
            {
                GlobalEntities.Members.Add(GenerateGlobalClass(GlobalClassName, false, false, generated.Members));
            }
            generated.Free();

            if (!string.IsNullOrEmpty(_options.DefaultNamespace))
            {
                GlobalEntities.Members.Add(
                    _syntaxFactory.NamespaceDeclaration(
                        attributeLists: default,
                        modifiers: default,
                        namespaceKeyword: SyntaxFactory.MakeToken(SyntaxKind.NamespaceKeyword),
                        name: GenerateQualifiedName(_options.DefaultNamespace),
                        openBraceToken: SyntaxFactory.OpenBraceToken,
                        externs: default,
                        usings: default,
                        members: globalTypes,
                        closeBraceToken: SyntaxFactory.CloseBraceToken,
                        semicolonToken: SyntaxFactory.SemicolonToken)
                    );

                AddUsingWhenMissing(_options.DefaultNamespace, false, null);
            }
            else
            {
                GlobalEntities.Members.AddRange(globalTypes);
            }
            // Add: using static Functions
            AddUsingWhenMissing(this.GlobalClassName, true, null);

            // Add: using System
            AddUsingWhenMissing("System", false, null);
        }

        protected void _exitSource(XP.ISourceContext context)
        {
            _exitSource(context, context.Entities);
        }
        protected void _exitSource(XP.ISourceContext context, IList<XP.EntityContext> Entities)
        {
            // globaltypes are the types that are not embedded in a namespace
            // they will be embedded in the default namespace when the
            // compiler option to do so is selected
            // GlobalEntities.Members will be added to the output without extra
            // namespace
            var globalTypes = _pool.Allocate<MemberDeclarationSyntax>();
            foreach (var entityCtx in Entities)
            {
                ProcessEntity(globalTypes, entityCtx);
            }
            finishCompilationUnit(globalTypes);
            _pool.Free(globalTypes);
            context.PragmaOptions = null;
            if (PragmaOptions.Count > 0)
            {
                context.PragmaOptions = PragmaOptions;
                GlobalEntities.PragmaOptions = PragmaOptions;
            }
            if (PragmaWarnings.Count > 0)
            {
                GlobalEntities.PragmaWarnings = PragmaWarnings;
            }
            if (PragmaNullable.Count > 0)
            {
                GlobalEntities.PragmaNullables = PragmaNullable;
            }

            //System.Diagnostics.Debug.WriteLine("Exit Source " + _fileName);
        }
        public override void ExitSource([NotNull] XP.SourceContext context)
        {
            _exitSource(context);
        }
        protected static string RemoveUnwantedCharacters(string input)
        {
            StringBuilder result = new StringBuilder(input.Length);
            foreach (char ch in input)
            {
                if (Char.IsLetterOrDigit(ch))
                    result.Append(ch);
                else
                    result.Append('_');
            }
            return result.ToString();

        }

        protected string GetStaticGlobalClassname()
        {
            string filename = PathUtilities.GetFileName(_fileName);
            filename = PathUtilities.RemoveExtension(filename);
            filename = RemoveUnwantedCharacters(filename);
            filename = "$" + filename + "_" + _fileName.GetHashCode().ToString("X8") + "$";
            return filename;
        }

        public void FinalizeGlobalEntities()
        {
            if (GlobalEntities.GlobalClassMembers.Count > 0)
            {
                AddUsingWhenMissing(GlobalClassName, true, null);
                GlobalEntities.Members.Add(GenerateGlobalClass(GlobalClassName, false, false, GlobalEntities.GlobalClassMembers));
                GlobalEntities.GlobalClassMembers.Clear();

            }
            if (GlobalEntities.StaticGlobalClassMembers.Count > 0)
            {
                string className = GlobalClassName + GetStaticGlobalClassname();
                AddUsingWhenMissing(className, true, null);
                GlobalEntities.Members.Add(GenerateGlobalClass(className, true, true, GlobalEntities.StaticGlobalClassMembers));
                GlobalEntities.StaticGlobalClassMembers.Clear();
            }
        }

        public override void ExitUsing_([NotNull] XP.Using_Context context)
        {
            if (context.XsOrigin != null)
            {
                LowerUsing(context.XsNode);
                return;
            }
            PutUsing(context, context.Global, context.Static, context.Unsafe, context.Alias, context.Name);
        }

        private void PutUsing(IXParseTree context, IToken global, IToken isStatic, IToken unsafeToken, IXParseTree alias, IXParseTree name)
        {
            context.Put(_syntaxFactory.UsingDirective(
                globalKeyword: global?.SyntaxKeyword(),
                usingKeyword: SyntaxFactory.MakeToken(SyntaxKind.UsingKeyword),
                staticKeyword: isStatic?.SyntaxKeyword(),
                unsafeKeyword: unsafeToken?.SyntaxKeyword(),
                alias: alias == null ? null : _syntaxFactory.NameEquals(alias.Get<IdentifierNameSyntax>(), SyntaxFactory.EqualsToken),
                namespaceOrType: name.Get<NameSyntax>(),
                semicolonToken: SyntaxFactory.SemicolonToken));
        }

        /// <summary>
        /// The C# namespace of a namespace (its context or side object) from its entities; its full name (with the enclosing
        /// namespaces) goes into the usings.
        /// </summary>
        protected void _exitNamespace(IXLowerNode context, string name, IEnumerable<IXParseTree> entities, bool isFileScoped, string fullName)
        {
            var externs = _pool.Allocate<ExternAliasDirectiveSyntax>();
            var usings = _pool.Allocate<UsingDirectiveSyntax>();
            var members = _pool.Allocate<MemberDeclarationSyntax>();
            foreach (var entityCtx in entities)
            {
                var s = entityCtx.CsNode;
                if (s is MemberDeclarationSyntax)
                    members.Add(s as MemberDeclarationSyntax);
                else if (s is UsingDirectiveSyntax)
                    usings.Add(s as UsingDirectiveSyntax);
                else if (s is AttributeListSyntax)
                    //Attributes.Add(s as AttributeListSyntax);
                    ParseErrors.Add(new ParseErrorData(entityCtx, ErrorCode.ERR_AttributesNotAllowed));
                else if (s is ExternAliasDirectiveSyntax)
                    externs.Add(s as ExternAliasDirectiveSyntax);
            }

            var ns = _syntaxFactory.NamespaceDeclaration(attributeLists: default, modifiers: default, SyntaxFactory.MakeToken(SyntaxKind.NamespaceKeyword),
                name: GenerateQualifiedName(name),
                openBraceToken: SyntaxFactory.OpenBraceToken,
                externs: externs,
                usings: usings,
                members: members,
                closeBraceToken: SyntaxFactory.CloseBraceToken,
                semicolonToken: SyntaxFactory.SemicolonToken);
            if (isFileScoped)
            {
                if (GlobalEntities.FileScopedNamespace == null)
                {
                    GlobalEntities.FileScopedNamespace = context;
                }
                else
                {
                    ParseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_MultipleFileScopedNamespace));
                }
            }
            _pool.Free(externs);
            _pool.Free(usings);
            _pool.Free(members);
            context.Put(ns);
            // Now add our namespace to the usings list so functions etc can find members
            AddUsingWhenMissing(fullName, false, null);

        }

        /// <summary>The name of a namespace context with the names of the namespaces around it (ANTLR path).</summary>
        internal static string NamespaceFullName(XP.Namespace_Context context, string name)
        {
            string ourname = name;
            var parent = context.Parent;
            while (parent is XP.EntityContext)
            {
                if (parent.Parent is XP.Namespace_Context parentns)
                {
                    ourname = parentns.Name.GetText() + "." + ourname;
                    parent = parentns.Parent;
                }
                else
                    break;
            }
            return ourname;
        }
        public override void ExitNamespace_([NotNull] XP.Namespace_Context context)
        {
            if (context.XsOrigin != null)
            {
                LowerNamespace(context.XsNode);
                return;
            }
            var entities = new List<XSharpParserRuleContext>();
            entities.AddRange(context._Entities);
            var name = context.Name.GetText();
            _exitNamespace(context, name, entities, context.IsFileScopedNamespace, NamespaceFullName(context, name));
        }

        protected void addGlobalEntity(MemberDeclarationSyntax m, bool isStatic)
        {
            // make sure we do not add entities twice
            if (isStatic)
            {
                // When last entity did not go to the functions class or wasn't a static member
                if (GlobalEntities.LastMember is XP.IGlobalEntityContext && !GlobalEntities.LastIsStatic)
                {
                    FinalizeGlobalEntities();
                }
                GlobalEntities.StaticGlobalClassMembers.Add(m);
            }
            else
            {
                // When last entity did not go to the functions class or was a static member
                if (GlobalEntities.LastMember is XP.IGlobalEntityContext && GlobalEntities.LastIsStatic)
                {
                    FinalizeGlobalEntities();
                }
                GlobalEntities.GlobalClassMembers.Add(m);
            }
            GlobalEntities.LastMember = m;
            GlobalEntities.LastIsStatic = isStatic;

        }

        protected void ProcessGlobalEntityContext(XP.IGlobalEntityContext entity)
        {
            var bStaticVisibility = false;
            var modifiers = entity.FuncProcModifiers;
            if (entity is XP.FuncprocContext proc)
            {
                if (proc.InitExit != null)  // Init & Exit procedures are never static
                {
                    modifiers = null;
                }
            }
            else if (entity is XP.VoglobalContext glob)
            {
                if (glob.Static != null)
                {
                    bStaticVisibility = true;
                }
            }
            if (modifiers != null)
                bStaticVisibility = modifiers.IsStaticVisible;
            if (entity is XP.VoglobalContext voglob)
            {
                foreach (var glob in voglob._Vars)
                {
                    var m = glob.Get<MemberDeclarationSyntax>();
                    addGlobalEntity(m, bStaticVisibility);
                }
            }
            else
            {
                var m = entity.Get<MemberDeclarationSyntax>();
                addGlobalEntity(m, bStaticVisibility);
            }
        }
        protected void ProcessNonGlobalEntity(XSharpParserRuleContext context, IXParseTree entity)
        {
            // When last entity has to go to the functions class
            if (GlobalEntities.LastMember is XP.IGlobalEntityContext)
            {
                FinalizeGlobalEntities();
            }
            context.Put(entity.Get<CSharpSyntaxNode>());
            GlobalEntities.LastMember = entity;
        }

        protected void _exitEntity(XSharpParserRuleContext context)
        {
            var entity = context.children[0] as IXParseTree;
            if (!(entity is XP.PragmaContext))
            {
                if (_isScript)
                {
                    context.Put(entity.Get<CSharpSyntaxNode>());
                }
                else if (entity is XP.IGlobalEntityContext) // procedure, function, DLL function, GLobal, Define
                {
                    ProcessGlobalEntityContext(entity as XP.IGlobalEntityContext);
                }
                else
                {
                    // When last entity has to go to the functions class
                    ProcessNonGlobalEntity(context, entity);
                }
            }
        }
        public override void ExitEntity([NotNull] XP.EntityContext context)
        {
            _exitEntity(context);
        }
        #endregion

        protected static void CheckVirtualOverride(XP.IMemberContext context, IList<IToken> tokens)
        {
            if (tokens != null)
            {
                context.Data.HasExplicitOverride = tokens.Any(t => t.Type == XSharpLexer.OVERRIDE);
                context.Data.HasExplicitVirtual = tokens.Any(t => t.Type == XSharpLexer.VIRTUAL);
            }
        }

        #region User Defined Types
        public override void EnterInterface_([NotNull] XP.Interface_Context context)
        {
            ClassEntities.Push(CreateClassEntities());
        }

        public override void ExitInterface_([NotNull] XP.Interface_Context context)
        {
            if (context.XsOrigin != null)
            {
                LowerInterface(context.XsNode);
                return;
            }
            PutInterface(context, TypeParts.Of(context));
        }

        /// <summary>The C# interface of an INTERFACE from its parts (<see cref="TypeParts"/>).</summary>
        private void PutInterface(XP.Interface_Context context, TypeParts parts)
        {
            context.SetSequencePoint(parts.Keyword, parts.HeaderEnd);
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility();
            context.TypeData.Partial = mods.Any((int)SyntaxKind.PartialKeyword);
            if (context.TypeData.Partial)
            {
                GlobalEntities.HasPartialType = true;
            }
            var members = GetMembers(context, parts.Members);
            var baseTypes = GetBaseTypes(null, parts.Interfaces);

            MemberDeclarationSyntax m = _syntaxFactory.InterfaceDeclaration(
                attributeLists: getAttributes(parts.Attributes),
                modifiers: mods,
                keyword: SyntaxFactory.MakeToken(SyntaxKind.InterfaceKeyword),
                identifier: parts.Id.Get<SyntaxToken>(),
                typeParameterList: getTypeParameters(parts.TypeParameters),
                parameterList: null, // TODO nvk
                baseList: _syntaxFactory.BaseList(SyntaxFactory.ColonToken, baseTypes),
                constraintClauses: getTypeConstraints(parts.Constraints),
                openBraceToken: SyntaxFactory.OpenBraceToken,
                members: members,
                closeBraceToken: SyntaxFactory.CloseBraceToken,
                semicolonToken: null);
            _pool.Free(members);
            _pool.Free(baseTypes);
            if (parts.Namespace != null)
            {
                m = AddNameSpaceToMember(parts.Namespace, m);
            }
            else
            {
                m = (MemberDeclarationSyntax)CheckForConflictBetweenTypeNameAndNamespaceName(context, "INTERFACE", m);
            }
            context.Put(m);
        }

        public override void EnterClass_([NotNull] XP.Class_Context context)
        {
            ClassEntities.Push(CreateClassEntities());
        }

        public override void ExitClass_([NotNull] XP.Class_Context context)
        {
            if (context.XsOrigin != null)
            {
                LowerClass(context.XsNode);
                return;
            }
            PutClass(context, TypeParts.Of(context));
        }

        /// <summary>The C# class or record of a CLASS or RECORD from its parts (<see cref="TypeParts"/>).</summary>
        private void PutClass(XP.Class_Context context, TypeParts parts)
        {
            context.SetSequencePoint(parts.Keyword, parts.HeaderEnd);
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility();
            bool isRecord = parts.IsRecord;
            context.TypeData.Partial = mods.Any((int)SyntaxKind.PartialKeyword);
            if (context.TypeData.Partial)
            {
                GlobalEntities.HasPartialType = true;
            }

            var members = GetMembers(context, parts.Members);
            var baseTypes = GetBaseTypes(parts.BaseType?.Get<TypeSyntax>(), parts.Interfaces);
            ParameterListSyntax primeParam = null;
            if (parts.ParamList != null) primeParam = getParameters(parts.ParamList);

            MemberDeclarationSyntax m;
            if (isRecord)
            {
                m = _syntaxFactory.RecordDeclaration(
                       SyntaxKind.RecordDeclaration,
                        attributeLists: getAttributes(parts.Attributes),
                        modifiers: mods,
                        keyword: SyntaxFactory.MakeToken(SyntaxKind.RecordKeyword),
                        classOrStructKeyword: SyntaxFactory.MakeToken(SyntaxKind.ClassKeyword),
                        identifier: parts.Id.Get<SyntaxToken>(),
                        typeParameterList: getTypeParameters(parts.TypeParameters),
                        parameterList: primeParam,
                        baseList: _syntaxFactory.BaseList(SyntaxFactory.ColonToken, baseTypes),
                        constraintClauses: getTypeConstraints(parts.Constraints),
                        openBraceToken: SyntaxFactory.OpenBraceToken,
                        members: members,
                        closeBraceToken: SyntaxFactory.CloseBraceToken,
                        semicolonToken: null);
            }
            else
            {
                m = _syntaxFactory.ClassDeclaration(
                   attributeLists: getAttributes(parts.Attributes),
                   modifiers: mods,
                   keyword: SyntaxFactory.MakeToken(SyntaxKind.ClassKeyword),
                   identifier: parts.Id.Get<SyntaxToken>(),
                   typeParameterList: getTypeParameters(parts.TypeParameters),
                   parameterList: primeParam,
                   baseList: _syntaxFactory.BaseList(SyntaxFactory.ColonToken, baseTypes),
                   constraintClauses: getTypeConstraints(parts.Constraints),
                   openBraceToken: SyntaxFactory.OpenBraceToken,
                   members: members,
                   closeBraceToken: SyntaxFactory.CloseBraceToken,
                   semicolonToken: null);
            }
            _pool.Free(members);
            _pool.Free(baseTypes);
            if (parts.Namespace != null)
            {
                m = AddNameSpaceToMember(parts.Namespace, m);

            }
            else
            {
                m = (MemberDeclarationSyntax)CheckForConflictBetweenTypeNameAndNamespaceName(context, "CLASS", m);
            }
            context.Put(m);
        }

        public override void EnterStructure_([NotNull] XP.Structure_Context context)
        {
            ClassEntities.Push(CreateClassEntities());
        }

        private SyntaxListBuilder<MemberDeclarationSyntax> GetMembers(XSharpParserRuleContext context, IEnumerable<IXParseTree> Members)
        {
            var members = _pool.Allocate<MemberDeclarationSyntax>();

            SyntaxClassEntities generated = ClassEntities.Pop();

            if (generated.Members.Count > 0)
            {
                members.AddRange(generated.Members);
            }
            if (generated.VoProperties != null)
            {
                foreach (var vop in generated.VoProperties.Values)
                {
                    var prop = GenerateVoProperty(vop, context);
                    if (prop != null)
                        members.Add(prop);
                }
            }
            // Do this after VOProps generation because GenerateVOProperty sets the members
            // for Access & Assign to NULL
            foreach (var mCtx in Members)
            {
                if (mCtx.CsNode != null)
                    members.Add(mCtx.Get<MemberDeclarationSyntax>());
            }
            generated.Free();
            return members;
        }

        private SeparatedSyntaxListBuilder<BaseTypeSyntax> GetBaseTypes(TypeSyntax baseType, IEnumerable<IXParseTree> implements)
        {
            var baseTypes = _pool.AllocateSeparated<BaseTypeSyntax>();
            if (baseType != null)
            {
                baseTypes.Add(_syntaxFactory.SimpleBaseType(baseType));
            }

            foreach (var iCtx in implements)
            {
                if (baseTypes.Count > 0)
                    baseTypes.AddSeparator(SyntaxFactory.CommaToken);
                baseTypes.Add(_syntaxFactory.SimpleBaseType(iCtx.Get<TypeSyntax>()));
            }
            return baseTypes;

        }
        public override void ExitStructure_([NotNull] XP.Structure_Context context)
        {
            if (context.XsOrigin != null)
            {
                LowerStructure(context.XsNode);
                return;
            }
            PutStructure(context, TypeParts.Of(context));
        }

        /// <summary>The C# struct or record struct of a STRUCTURE from its parts (<see cref="TypeParts"/>).</summary>
        private void PutStructure(XP.Structure_Context context, TypeParts parts)
        {
            context.SetSequencePoint(parts.Keyword, parts.HeaderEnd);
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility();
            bool isRecord = parts.IsRecord;
            context.TypeData.Partial = mods.Any((int)SyntaxKind.PartialKeyword);

            if (context.TypeData.Partial)
            {
                GlobalEntities.HasPartialType = true;
            }
            var members = GetMembers(context, parts.Members);
            var baseTypes = GetBaseTypes(null, parts.Interfaces);
            ParameterListSyntax primeParam = null;
            if (parts.ParamList != null) primeParam = getParameters(parts.ParamList);

            MemberDeclarationSyntax m;
            if (isRecord)
            {
                m = _syntaxFactory.RecordDeclaration(
                       SyntaxKind.RecordStructDeclaration,
                        attributeLists: getAttributes(parts.Attributes),
                        modifiers: mods,
                        keyword: SyntaxFactory.MakeToken(SyntaxKind.RecordKeyword),
                        classOrStructKeyword: SyntaxFactory.MakeToken(SyntaxKind.StructKeyword),
                        identifier: parts.Id.Get<SyntaxToken>(),
                        typeParameterList: getTypeParameters(parts.TypeParameters),
                        parameterList: primeParam,
                        baseList: _syntaxFactory.BaseList(SyntaxFactory.ColonToken, baseTypes),
                        constraintClauses: getTypeConstraints(parts.Constraints),
                        openBraceToken: SyntaxFactory.OpenBraceToken,
                        members: members,
                        closeBraceToken: SyntaxFactory.CloseBraceToken,
                        semicolonToken: null);
            }
            else
            {
                m = _syntaxFactory.StructDeclaration(
                    attributeLists: getAttributes(parts.Attributes),
                    modifiers: mods,
                    keyword: SyntaxFactory.MakeToken(SyntaxKind.StructKeyword),
                    identifier: parts.Id.Get<SyntaxToken>(),
                    typeParameterList: getTypeParameters(parts.TypeParameters),
                    parameterList: primeParam,
                    baseList: _syntaxFactory.BaseList(SyntaxFactory.ColonToken, baseTypes),
                    constraintClauses: getTypeConstraints(parts.Constraints),
                    openBraceToken: SyntaxFactory.OpenBraceToken,
                    members: members,
                    closeBraceToken: SyntaxFactory.CloseBraceToken,
                    semicolonToken: null);
            }
            _pool.Free(members);
            _pool.Free(baseTypes);
            if (parts.Namespace != null)
            {
                m = AddNameSpaceToMember(parts.Namespace, m);
            }
            else
            {
                m = (MemberDeclarationSyntax)CheckForConflictBetweenTypeNameAndNamespaceName(context, "STRUCTURE", m);
            }
            context.Put(m);
        }

        public override void ExitDelegate_([NotNull] XP.Delegate_Context context)
        {
            if (context.XsOrigin != null)
            {
                LowerDelegate(context.XsNode);
                return;
            }
            PutDelegate(context, TypeParts.Of(context));
        }

        /// <summary>The C# delegate of a DELEGATE from its parts (<see cref="TypeParts"/>).</summary>
        private void PutDelegate(XP.Delegate_Context context, TypeParts parts)
        {
            var attributes = getAttributes(parts.Attributes);
            var parameters = getParameters(parts.ParamList);
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility();
            BlockSyntax body = null;
            TypeSyntax returnType = getDataType(parts.ReturnType);

            context.SetSequencePoint(parts.Keyword, parts.HeaderEnd);
            ImplementClipperAndPSZ(context, ref attributes, ref parameters, ref body, ref returnType);
            MemberDeclarationSyntax m = _syntaxFactory.DelegateDeclaration(
                attributeLists: attributes,
                modifiers: mods,
                delegateKeyword: SyntaxFactory.MakeToken(SyntaxKind.DelegateKeyword),
                returnType: returnType,
                identifier: parts.Id.Get<SyntaxToken>(),
                typeParameterList: getTypeParameters(parts.TypeParameters),
                parameterList: parameters,
                constraintClauses: getTypeConstraints(parts.Constraints),
                semicolonToken: SyntaxFactory.SemicolonToken);
            if (parts.Namespace != null)
            {
                m = AddNameSpaceToMember(parts.Namespace, m);
            }
            else
            {
                m = (MemberDeclarationSyntax)CheckForConflictBetweenTypeNameAndNamespaceName(context, "DELEGATE", m);
            }
            context.Put(m);
        }
        #endregion

        #region Enums
        public override void ExitEnum_([NotNull] XP.Enum_Context context)
        {
            if (context.XsOrigin != null)
            {
                LowerEnum(context.XsNode);
                return;
            }
            PutEnum(context, TypeParts.Of(context));
        }

        /// <summary>The C# enum of an ENUM from its parts (<see cref="TypeParts"/>).</summary>
        private void PutEnum(IXLowerNode context, TypeParts parts)
        {
            context.SetSequencePoint(parts.Keyword, parts.HeaderEnd);
            BaseListSyntax baseList = null;
            var baseTypes = _pool.AllocateSeparated<BaseTypeSyntax>();
            if (parts.BaseType != null)
            {
                baseTypes.Add(_syntaxFactory.SimpleBaseType(parts.BaseType.Get<TypeSyntax>()));
                baseList = _syntaxFactory.BaseList(
                    SyntaxFactory.ColonToken, baseTypes);

            }
            MemberDeclarationSyntax m = _syntaxFactory.EnumDeclaration(
                attributeLists: getAttributes(parts.Attributes),
                modifiers: parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility(),
                enumKeyword: SyntaxFactory.MakeToken(SyntaxKind.EnumKeyword),
                identifier: parts.Id.Get<SyntaxToken>(),
                baseList: baseList,
                openBraceToken: SyntaxFactory.OpenBraceToken,
                members: MakeSeparatedList<EnumMemberDeclarationSyntax>(parts.EnumMembers),
                closeBraceToken: SyntaxFactory.CloseBraceToken,
                semicolonToken: SyntaxFactory.SemicolonToken);
            if (parts.Namespace != null)
            {
                m = AddNameSpaceToMember(parts.Namespace, m);
            }
            context.Put(m);
            _pool.Free(baseTypes);
        }

        public override void ExitEnummember([NotNull] XP.EnummemberContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerEnummember(context.XsNode);
                return;
            }
            PutEnummember(context, context.Attributes, context.Id, context.Expr);
        }

        private void PutEnummember(IXParseTree context, IXParseTree attributes, IXParseTree id, IXParseTree expr)
        {
            context.Put(_syntaxFactory.EnumMemberDeclaration(
                attributeLists: getAttributes(attributes),
                modifiers: default,
                identifier: id.Get<SyntaxToken>(),
                equalsValue: expr == null ? null : _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken,
                    expr.Get<ExpressionSyntax>())));
        }

        /// <summary>
        /// The parts of a class, structure, interface, delegate or enum that its transformation reads: from the context's fields
        /// (<see cref="Of(XP.Class_Context)"/>) or from the declaration node of the new tree (XsOrigin). The children are the
        /// contexts (ANTLR) or their side objects (new tree), whose results the C# declaration is built from.
        /// </summary>
        protected sealed class TypeParts
        {
            /// <summary>The declaration's first keyword (RECORD, CLASS, STRUCTURE, INTERFACE, DELEGATE or ENUM): the sequence point's start.</summary>
            internal IToken Keyword;
            /// <summary>The last token of the declaration's first line: the sequence point's end.</summary>
            internal IToken HeaderEnd;
            internal bool IsRecord;
            internal IXParseTree Attributes;
            internal IXParseTree Modifiers;
            internal IXParseTree Namespace;
            internal IXParseTree Id;
            internal IXParseTree TypeParameters;
            internal IXParseTree ParamList;
            /// <summary>The base type of a class (INHERIT) or the underlying type of an enum.</summary>
            internal IXParseTree BaseType;
            /// <summary>The interfaces of a class or structure, the parents of an interface.</summary>
            internal IEnumerable<IXParseTree> Interfaces = Array.Empty<IXParseTree>();
            internal IEnumerable<IXParseTree> Constraints = Array.Empty<IXParseTree>();
            internal IEnumerable<IXParseTree> Members = Array.Empty<IXParseTree>();
            internal IEnumerable<IXParseTree> EnumMembers = Array.Empty<IXParseTree>();
            /// <summary>The return type of a delegate.</summary>
            internal IXParseTree ReturnType;

            internal static TypeParts Of(XP.Class_Context context) => new TypeParts
            {
                Keyword = context.R ?? context.C,
                HeaderEnd = context.e.Stop,
                IsRecord = context.R != null,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                Namespace = context.Namespace,
                Id = context.Id,
                TypeParameters = context.TypeParameters,
                ParamList = context.ParamList,
                BaseType = context.BaseType,
                Interfaces = context._Implements,
                Constraints = context._ConstraintsClauses,
                Members = context._Members,
            };

            internal static TypeParts Of(XP.Structure_Context context) => new TypeParts
            {
                Keyword = context.S,
                HeaderEnd = context.e.Stop,
                IsRecord = context.R != null,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                Namespace = context.Namespace,
                Id = context.Id,
                TypeParameters = context.TypeParameters,
                ParamList = context.ParamList,
                Interfaces = context._Implements,
                Constraints = context._ConstraintsClauses,
                Members = context._Members,
            };

            internal static TypeParts Of(XP.Interface_Context context) => new TypeParts
            {
                Keyword = context.I,
                HeaderEnd = context.e.Stop,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                Namespace = context.Namespace,
                Id = context.Id,
                TypeParameters = context.TypeParameters,
                Interfaces = context._Parents,
                Constraints = context._ConstraintsClauses,
                Members = context._Members,
            };

            internal static TypeParts Of(XP.Delegate_Context context) => new TypeParts
            {
                Keyword = context.D,
                HeaderEnd = context.e,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                Namespace = context.Namespace,
                Id = context.Id,
                TypeParameters = context.TypeParameters,
                ParamList = context.ParamList,
                ReturnType = context.ReturnType,
                Constraints = context._ConstraintsClauses,
            };

            internal static TypeParts Of(XP.Enum_Context context) => new TypeParts
            {
                Keyword = context.E,
                HeaderEnd = context.e.Stop,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                Namespace = context.Namespace,
                Id = context.Id,
                BaseType = context.Type,
                EnumMembers = context._Members,
            };
        }

        #endregion

        #region Events

        public override void EnterEvent_([NotNull] XP.Event_Context context)
        {
            CheckVirtualOverride(context, context.XsOrigin != null ? EventModifierTokens(context.XsOrigin) : context.Modifiers?._Tokens);
            base.EnterEvent_(context);
        }

        /// <summary>
        /// The parts of an EVENT that its transformation reads: from the context's fields (<see cref="Of(XP.Event_Context)"/>) or
        /// from the declaration node of the new tree (XsOrigin).
        /// </summary>
        protected sealed class EventParts
        {
            internal IToken Keyword;
            /// <summary>The end of the first line of a multi line event (with ADD and REMOVE blocks), else null.</summary>
            internal IXLowerNode Multi;
            /// <summary>The end of a single line event, else null.</summary>
            internal IToken End;
            internal IXParseTree Attributes;
            internal IXParseTree Modifiers;
            internal IXParseTree ExplicitIface;
            internal IXParseTree Id;
            internal IEnumerable<IXParseTree> LineAccessors = Array.Empty<IXParseTree>();
            internal IEnumerable<IXParseTree> Accessors = Array.Empty<IXParseTree>();

            internal static EventParts Of(XP.Event_Context context) => new EventParts
            {
                Keyword = context.E,
                Multi = context.Multi,
                End = context.end,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                ExplicitIface = context.ExplicitIface,
                Id = context.Id,
                LineAccessors = context._LineAccessors,
                Accessors = context._Accessors,
            };
        }

        /// <summary>
        /// The parts of an accessor (ADD, REMOVE, GET, SET, INIT) that its transformation reads: from the context's fields or from
        /// the accessor node of the new tree (XsOrigin).
        /// </summary>
        protected sealed class AccessorParts
        {
            internal IToken Key;
            internal IXParseTree Attributes;
            internal IXParseTree Modifiers;
            /// <summary>The expressions of a single line accessor with a list (SET, ADD, REMOVE).</summary>
            internal IXLowerNode ExprList;
            /// <summary>The expression of a single line GET accessor.</summary>
            internal IXLowerNode Expr;
            internal IXParseTree ExpressionBody;
            internal IXLowerNode StmtBlk;
            /// <summary>The last end of statement of a multi line accessor.</summary>
            internal IXLowerNode End;

            internal static AccessorParts Of(XP.EventLineAccessorContext context) => new AccessorParts
            {
                Key = context.Key,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                ExprList = context.ExprList,
            };

            internal static AccessorParts Of(XP.PropertyAutoAccessorContext context) => new AccessorParts
            {
                Key = context.Key,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
            };

            internal static AccessorParts Of(XP.PropertyLineAccessorContext context) => new AccessorParts
            {
                Key = context.Key,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                ExprList = context.ExprList,
                Expr = context.Expr,
            };

            internal static AccessorParts Of(XP.PropertyAccessorContext context) => new AccessorParts
            {
                Key = context.Key,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                ExpressionBody = context.ExpressionBody,
                StmtBlk = context.StmtBlk,
                End = context.end,
            };

            internal static AccessorParts Of(XP.EventAccessorContext context) => new AccessorParts
            {
                Key = context.Key,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                ExpressionBody = context.ExpressionBody,
                StmtBlk = context.StmtBlk,
                End = context.end,
            };
        }

        public override void ExitEvent_([NotNull] XP.Event_Context context)
        {
            if (context.XsOrigin != null)
            {
                LowerEvent(context.XsNode);
                return;
            }
            PutEvent(context, EventParts.Of(context));
        }

        /// <summary>The C# event of an EVENT from its parts (<see cref="EventParts"/>).</summary>
        private void PutEvent(XP.Event_Context context, EventParts parts)
        {

            if (parts.Multi != null)
                context.SetSequencePoint(parts.Keyword, parts.Multi.Start);
            else
                context.SetSequencePoint(parts.Keyword, parts.End);

            var attrLists = getAttributes(parts.Attributes);
            var type_ = getReturnType(context);
            var singleLine = parts.LineAccessors != null && parts.LineAccessors.Any();
            var multiLine = parts.Multi != null && parts.Accessors.Any();
            ExplicitInterfaceSpecifierSyntax explIf = null;
            if (parts.ExplicitIface != null)
            {
                explIf = _syntaxFactory.ExplicitInterfaceSpecifier(
                        name: parts.ExplicitIface.Get<NameSyntax>(),
                        dotToken: SyntaxFactory.DotToken);
            }
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? DefaultMethodModifiers(context, false);
            //if (parts.ExplicitIface != null)
            {
                var m = _pool.Allocate();
                foreach (var mod in mods)
                {
                    if (singleLine || multiLine)
                    {
                        if (mod.Kind != SyntaxKind.VirtualKeyword && mod.Kind != SyntaxKind.OverrideKeyword)
                            m.Add(mod);
                    }
                    else
                    {
                        if (mod.Kind != SyntaxKind.VirtualKeyword && mod.Kind != SyntaxKind.OverrideKeyword && mod.Kind != SyntaxKind.PublicKeyword)
                            m.Add(mod);
                    }
                }
                mods = m.ToList<SyntaxToken>();
                _pool.Free(m);
            }

            if (singleLine)         // Single Line Syntax
            {
                var accList = MakeList<AccessorDeclarationSyntax>(parts.LineAccessors);
                MemberDeclarationSyntax decl = _syntaxFactory.EventDeclaration(
                    attributeLists: attrLists,
                    modifiers: mods,
                    eventKeyword: SyntaxFactory.MakeToken(SyntaxKind.EventKeyword),
                    type: type_,
                    explicitInterfaceSpecifier: explIf,
                    identifier: parts.Id.Get<SyntaxToken>(),
                    accessorList: MakeAccessorList(accList.Nodes),
                    semicolonToken: null);
                context.Put(decl);
            }
            else if (multiLine)        // Multi line Syntax
            {
                var accList = MakeList<AccessorDeclarationSyntax>(parts.Accessors);
                MemberDeclarationSyntax decl = _syntaxFactory.EventDeclaration(
                    attributeLists: attrLists,
                    modifiers: mods,
                    eventKeyword: SyntaxFactory.MakeToken(SyntaxKind.EventKeyword),
                    type: type_,
                    explicitInterfaceSpecifier: explIf,
                    identifier: parts.Id.Get<SyntaxToken>(),
                    accessorList: MakeAccessorList(accList.Nodes),
                    semicolonToken: null);
                context.Put(decl);
            }
            else // Old Syntax, auto generate accessors
            {
                if (parts.ExplicitIface != null)
                {
                    string evtFldName = XSharpSpecialNames.EventFieldNamePrefix + parts.Id.Get<SyntaxToken>();
                    ClassEntities.Peek().Members.Add(
                        _syntaxFactory.FieldDeclaration(
                            attributeLists: default,
                            TokenList(SyntaxKind.StaticKeyword, SyntaxKind.InternalKeyword),
                            _syntaxFactory.VariableDeclaration(getReturnType(context),
                                MakeSeparatedList(GenerateVariable(evtFldName))),
                            SyntaxFactory.SemicolonToken)
                        );
                    var add_ = _syntaxFactory.AccessorDeclaration(SyntaxKind.AddAccessorDeclaration,
                            attributeLists: default,
                            modifiers: default,
                            keyword: SyntaxFactory.MakeToken(SyntaxKind.AddKeyword),
                            body: MakeBlock(
                                MakeLock(GenerateSimpleName(evtFldName),
                                    GenerateExpressionStatement(
                                        _syntaxFactory.AssignmentExpression(SyntaxKind.AddAssignmentExpression,
                                            GenerateSimpleName(evtFldName),
                                            SyntaxFactory.MakeToken(SyntaxKind.PlusEqualsToken),
                                            GenerateSimpleName("value")), context))
                                ),
                            expressionBody: null,
                            semicolonToken: null);
                    var remove_ = _syntaxFactory.AccessorDeclaration(SyntaxKind.RemoveAccessorDeclaration,
                                    attributeLists: default,
                                    modifiers: default,
                                    keyword: SyntaxFactory.MakeToken(SyntaxKind.RemoveKeyword),
                                    body: MakeBlock(MakeLock(GenerateSimpleName(evtFldName),
                                            GenerateExpressionStatement(
                                                _syntaxFactory.AssignmentExpression(SyntaxKind.SubtractAssignmentExpression,
                                                    GenerateSimpleName(evtFldName),
                                                    SyntaxFactory.MakeToken(SyntaxKind.MinusEqualsToken),
                                                    GenerateSimpleName("value")), context))
                                        ),
                                    expressionBody: null,
                                    semicolonToken: null);
                    var accList = MakeAccessorList(add_, remove_);
                    MemberDeclarationSyntax decl = _syntaxFactory.EventDeclaration(
                        attributeLists: attrLists,
                        modifiers: mods,
                        eventKeyword: SyntaxFactory.MakeToken(SyntaxKind.EventKeyword),
                        type: type_,
                        explicitInterfaceSpecifier: explIf,
                        identifier: parts.Id.Get<SyntaxToken>(),
                        accessorList: accList,
                        semicolonToken: null);
                    context.Put(decl);
                }
                else
                {
                    context.Put(_syntaxFactory.EventFieldDeclaration(
                        attributeLists: getAttributes(parts.Attributes),
                        modifiers: parts.Modifiers?.GetList<SyntaxToken>() ?? DefaultMethodModifiers(context, false),
                        eventKeyword: parts.Keyword.SyntaxKeyword(),
                        declaration: _syntaxFactory.VariableDeclaration(
                            getReturnType(context),
                            MakeSeparatedList<VariableDeclaratorSyntax>(
                                GenerateVariable(parts.Id.Get<SyntaxToken>()))),
                        semicolonToken: SyntaxFactory.SemicolonToken));
                }
            }
        }

        public override void ExitEventLineAccessor([NotNull] XP.EventLineAccessorContext context)
        {
            PutEventLineAccessor(context, context.XsOrigin != null ? LineAccessorParts(context.XsOrigin) : AccessorParts.Of(context));
        }

        private void PutEventLineAccessor(XP.EventLineAccessorContext context, AccessorParts parts)
        {
            if (parts.ExprList != null)
            {
                parts.ExprList.SetSequencePoint();
                context.Put(_syntaxFactory.AccessorDeclaration(parts.Key.AccessorKind(),
                attributeLists: getAttributes(parts.Attributes),
                modifiers: parts.Modifiers?.GetList<SyntaxToken>() ?? default,
                keyword: parts.Key.SyntaxKeyword(),
                body: MakeBlock(parts.ExprList?.GetList<StatementSyntax>() ?? default),
                expressionBody: null,
                semicolonToken: SyntaxFactory.SemicolonToken));
            }
        }
        public override void EnterEventAccessor([NotNull] XP.EventAccessorContext context)
        {
            context.Data.MustBeVoid = true;
        }
        public override void ExitEventAccessor([NotNull] XP.EventAccessorContext context)
        {
            PutEventAccessor(context, context.XsOrigin != null ? BlockAccessorParts(context.XsOrigin) : AccessorParts.Of(context));
        }

        private void PutEventAccessor(XP.EventAccessorContext context, AccessorParts parts)
        {
            var nobody = parts.ExpressionBody != null;
            var body = nobody ? null : processEntityBody(context);
            var expressionBody = GetExpressionBody(parts.ExpressionBody);
            context.Put(_syntaxFactory.AccessorDeclaration(parts.Key.AccessorKind(),
                attributeLists: getAttributes(parts.Attributes),
                modifiers: parts.Modifiers?.GetList<SyntaxToken>() ?? default,
                keyword: parts.Key.SyntaxKeyword(),
                body: body,
                expressionBody: expressionBody,
                semicolonToken: SyntaxFactory.SemicolonToken));
        }
        #endregion

        #region Class Vars

        public override void ExitArraysub([NotNull] XP.ArraysubContext context)
        {
            context.Put(_syntaxFactory.ArrayRankSpecifier(
                SyntaxFactory.OpenBracketToken,
                MakeSeparatedList<ExpressionSyntax>(context.XsOrigin != null ? ArraySubParts(context.XsOrigin) : context._ArrayIndex),
                SyntaxFactory.CloseBracketToken));
        }

        public override void EnterClassvars([NotNull] XP.ClassvarsContext context)
        {
            IList<IToken> modifiers;
            IList<XP.ClassvarContext> vars;
            if (context.XsOrigin != null)
            {
                modifiers = ModifierTokens(context.XsOrigin);
                // the type propagated from the next declarator is written to the classvar contexts (see VisitClassvar)
                vars = Classvars(context.XsOrigin).Select(v => (XP.ClassvarContext)v.Context).ToList();
            }
            else
            {
                modifiers = context.Modifiers?._Tokens;
                vars = context._Vars;
            }
            XP.DatatypeContext t = null;
            var isConst = modifiers != null && modifiers.Any(t => t.Type == XSharpLexer.CONST);
            for (var i = vars.Count - 1; i >= 0; i--)
            {
                var locCtx = vars[i];
                if (locCtx.DataType != null)
                    t = locCtx.DataType;
                else if (t != null)
                    locCtx.DataType = t;
                if (isConst && locCtx.Initializer == null)
                {
                    _parseErrors.Add(new ParseErrorData(locCtx, ErrorCode.ERR_ConstValueRequired));
                }
            }
        }
        protected SyntaxList<AttributeListSyntax> MakeIsInstanceAttribute(SyntaxList<AttributeListSyntax> atts)
        {
            var attr = _pool.Allocate<AttributeListSyntax>();
            attr.AddRange(atts);
            GenerateAttributeList(attr, XSharpQualifiedTypeNames.IsInstance);
            atts = attr.ToList();
            _pool.Free(attr);
            return atts;
        }

        public override void ExitClassvars([NotNull] XP.ClassvarsContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerClassvars(context.XsNode);
                return;
            }
            // Modifiers is mandatory for ClassVars. We want at least EXPORT or PUBLIC
            PutClassvars(context, context.Attributes, context.Modifiers, context.Modifiers._Tokens, context.Modifiers._FIXED != null, context._Vars);
        }

        /// <summary>The fields of a class variable declaration, added to the current class.</summary>
        private void PutClassvars(IXParseTree context, IXParseTree attributes, IXParseTree modifiers,
            IList<IToken> modifierTokens, bool isFixed, IEnumerable<IXParseTree> vars)
        {
            var mods = modifiers.GetList<SyntaxToken>();

            foreach (var v in vars)
            {
                // a classvar is lowered from its context (VisitClassvar), with the type EnterClassvars wrote to it
                var varCtx = (XP.ClassvarContext)v.ContextOf();
                var atts = getAttributes(attributes);
                VisitClassvar(varCtx, isFixed);
                if (_options.HasRuntime)
                {
                    bool isInstance = modifierTokens.Any(t => t.Type == XSharpLexer.INSTANCE);
                    if (isInstance)
                    {
                        atts = MakeIsInstanceAttribute(atts);
                    }
                }
                var vardecl = varCtx.Get<VariableDeclarationSyntax>();
                var fielddecl = _syntaxFactory.FieldDeclaration(
                    attributeLists: atts,
                    modifiers: mods,
                    declaration: vardecl,
                    semicolonToken: SyntaxFactory.SemicolonToken);
                fielddecl.XNode = context.LinkTarget();
                var currentClass = ClassEntities.Peek();
                currentClass.Members.Add(fielddecl);
            }
        }

        public override void ExitClassvar([NotNull] XP.ClassvarContext context)
        {
            // nvk: Not handled here due to datatype, which is processed later
        }
        protected virtual void VisitClassvar([NotNull] XP.ClassvarContext context, bool isFixed)
        {
            bool isDim = context.Dim != null && context.ArraySub != null;
            // make sure we do not initialize Interface and Structure members
            // context.Parent = VOGlobal or classvars
            // classvars is used in classmember, classmember is used in interface, class and structure
            // only globals and classes can have a default. Structures can't and interfaces also can't
            var candefault = context.Parent is XP.VoglobalContext || context.isInClass();
            var initExpr = context.Initializer?.Get<ExpressionSyntax>();

            // Check for dwDim := 512 IS DWORD which will be parsed as
            // dwDim := (512 IS DWORD)
            if (context.DataType == null)
            {
                if (context.Initializer is XP.TypeCheckExpressionContext tcec)
                {
                    // expression was incorrectly parsed. Fix it here
                    context.Initializer = tcec.Expr;
                    context.As = tcec.Op;
                    context.DataType = tcec.Type;
                }
            }
            var dataType = context.DataType;
            var varType = getDataType(dataType);
            varType.XCanBeVoStruct = true;
            if (context?.As?.Type == XP.IS)
            {
                varType.XVoIsDecl = true;
            }
            VariableDeclaratorSyntax variable = null;
            if (isDim)
            {
                if (isFixed)
                {
                    if (initExpr != null)
                    {
                        initExpr = initExpr.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_SyntaxError, "AS"));
                        context.Initializer.Put(initExpr);
                        context.Op.Put(initExpr);

                        variable = GenerateVariable(context.Id.Get<SyntaxToken>(), initExpr);
                    }
                    else
                    {
                        variable = GenerateBuffer(context.Id.Get<SyntaxToken>(),
                            MakeBracketedArgumentList(context.ArraySub._ArrayIndex.Select(e => _syntaxFactory.Argument(null, null, e.Get<ExpressionSyntax>())).ToArray())
                            );
                    }
                }
                else
                {
                    if (initExpr == null)
                    {
                        var arrayType = _syntaxFactory.ArrayType(varType, context.ArraySub.Get<ArrayRankSpecifierSyntax>());
                        initExpr = GenerateDimArrayInitExpression(ref arrayType, context.ArraySub);
                    }
                }
            }
            else
            {
                if (context.Initializer != null)
                {
                    context.Initializer.SetSequencePoint();
                }
                else if (dataType != null && !isDim && candefault)
                {
                    initExpr = GenerateInitializer(dataType, false);
                }
            }
            if (variable == null) // normal variables and variables with ArraySub that have a generated initExpr above
            {
                variable = GenerateVariable(context.Id.Get<SyntaxToken>(), initExpr);
            }
            if (isDim && !isFixed)
            {
                varType = _syntaxFactory.ArrayType(varType, MakeArrayRankSpecifier(context.ArraySub._ArrayIndex.Count));
            }
            var vardecl = _syntaxFactory.VariableDeclaration(
                            type: varType,
                            variables: MakeSeparatedList(variable));
            context.Put(vardecl);
        }

        #endregion

        #region Properties
        public override void EnterProperty([NotNull] XP.PropertyContext context)
        {
            context.Data.IsProperty = true;
            CheckVirtualOverride(context, context.XsOrigin != null ? PropertyModifierTokens(context.XsOrigin) : context.Modifiers?._Tokens);
        }

        /// <summary>The parts of a property, read from the context (ANTLR) or from the declaration node.</summary>
        protected sealed class PropertyParts
        {
            internal IToken Keyword;
            /// <summary>The end of the first line of a multi line property.</summary>
            internal IXLowerNode Multi;
            /// <summary>The end of statement of a single line or AUTO property.</summary>
            internal IToken End;
            internal IXParseTree Attributes;
            internal IXParseTree Modifiers;
            internal IXParseTree ExplicitIface;
            internal IToken Self;
            internal IXLowerNode Id;
            internal IXParseTree ParamList;
            internal int ParamCount;
            internal IXLowerNode Type;
            internal IToken Auto;
            internal IReadOnlyList<IXParseTree> AutoAccessors;
            internal IXParseTree Initializer;
            internal IReadOnlyList<IXLowerNode> LineAccessors;
            internal IReadOnlyList<IXParseTree> Accessors;
            /// <summary>A single SET line accessor without expressions: a GET accessor is generated.</summary>
            internal bool SetOnly;

            internal static PropertyParts Of(XP.PropertyContext context) => new PropertyParts
            {
                Keyword = context.P,
                Multi = context.Multi,
                End = context.end,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                ExplicitIface = context.ExplicitIface,
                Self = context.Self,
                Id = context.Id,
                ParamList = context.ParamList,
                ParamCount = context.ParamList?._Params.Count ?? 0,
                Type = context.Type,
                Auto = context.Auto,
                AutoAccessors = context._AutoAccessors?.ToList<IXParseTree>(),
                Initializer = context.Initializer,
                LineAccessors = context._LineAccessors?.ToList<IXLowerNode>(),
                Accessors = context._Accessors?.ToList<IXParseTree>(),
                SetOnly = context._LineAccessors?.Count == 1 && context._LineAccessors[0].Key.Type == XSharpLexer.SET
                    && context._LineAccessors[0].ExprList == null,
            };
        }

        public override void ExitProperty([NotNull] XP.PropertyContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerProperty(context.XsNode);
                return;
            }
            PutProperty(context, PropertyParts.Of(context));
        }

        private void PutProperty(XP.PropertyContext context, PropertyParts parts)
        {
            if (parts.Multi != null)
                context.SetSequencePoint(parts.Keyword, parts.Multi.Start);
            else
                context.SetSequencePoint(parts.Keyword, parts.End);
            var isInInterface = context.isInInterface();
            var isInStruct = context.isInStructure();
            var isAuto = parts.Auto != null;
            var isMulti = parts.Multi != null;
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? DefaultMethodModifiers(context, false);
            if (parts.ExplicitIface != null)
            {
                var m = _pool.Allocate();
                foreach (var mod in mods)
                {
                    if (mod.Kind != SyntaxKind.VirtualKeyword && mod.Kind != SyntaxKind.OverrideKeyword && mod.Kind != SyntaxKind.PublicKeyword)
                        m.Add(mod);
                }
                mods = m.ToList<SyntaxToken>();
                _pool.Free(m);
            }
            var isExtern = mods.Any((int)SyntaxKind.ExternKeyword);
            var type = getReturnType(context);
            type.XCanBeVoStruct = true;
            var atts = getAttributes(parts.Attributes);
            var id = parts.Id.Get<SyntaxToken>();
            // check for a property with a just a set accessor and no get accessor
            // when its body is empty then we cannot generate a property so we have to add
            // the get accessor as well (it is added to the accessor list below; _LineAccessors stays as parsed)
            XP.PropertyLineAccessorContext generatedGet = null;
            if (!isInInterface && parts.SetOnly)
            {
                // If there is a property with just a SET Accessor then create a Get Accessor
                var accessor = parts.LineAccessors[0];
                var newAccessor = new XP.PropertyLineAccessorContext(context, 0);
                // the generated GET is a context in the tree of contexts, copied from the SET's context
                newAccessor.CopyFrom(accessor.ContextOf());
                newAccessor.Key = new XSharpToken(XSharpLexer.GET, "GET");
                var decl = _syntaxFactory.AccessorDeclaration(SyntaxKind.GetAccessorDeclaration,
                    attributeLists: default,
                    modifiers: default,
                    keyword: SyntaxFactory.Identifier("get"),
                    body: null,
                    expressionBody: null,
                    semicolonToken: SyntaxFactory.SemicolonToken);
                decl = decl.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.WRN_GeneratingGetAccessor));
                newAccessor.Put(decl);
                generatedGet = newAccessor;
            }
            SyntaxList<AccessorDeclarationSyntax> list;
            if (isAuto)
            {
                if (parts.AutoAccessors.Count > 0)
                {
                    list = MakeList<AccessorDeclarationSyntax>(parts.AutoAccessors);
                }
                else
                {
                    list = MakeList(
                                _syntaxFactory.AccessorDeclaration(
                                    kind: SyntaxKind.GetAccessorDeclaration,
                                    attributeLists: default,
                                    modifiers: default,
                                    keyword: SyntaxFactory.MakeToken(SyntaxKind.GetKeyword),
                                    body: null,
                                    expressionBody: null,
                                    semicolonToken: SyntaxFactory.SemicolonToken
                                    ),
                                _syntaxFactory.AccessorDeclaration(
                                    kind: SyntaxKind.SetAccessorDeclaration,
                                    attributeLists: default,
                                    modifiers: default,
                                    keyword: SyntaxFactory.MakeToken(SyntaxKind.SetKeyword),
                                    body: null,
                                    expressionBody: null,
                                    semicolonToken: SyntaxFactory.SemicolonToken));
                }
            }
            else if (parts.LineAccessors != null && parts.LineAccessors.Count > 0)
            {
                IEnumerable<IXParseTree> lineAccessors = parts.LineAccessors;
                if (generatedGet != null)
                {
                    lineAccessors = lineAccessors.Append(generatedGet);
                }
                list = MakeList<AccessorDeclarationSyntax>(lineAccessors);
            }
            else
            {
                list = MakeList<AccessorDeclarationSyntax>(parts.Accessors);
            }
            var accessorList = MakeAccessorList(list.Nodes);
            var explicitIf = parts.ExplicitIface == null ? null : _syntaxFactory.ExplicitInterfaceSpecifier(
                        name: parts.ExplicitIface.Get<NameSyntax>(),
                        dotToken: SyntaxFactory.DotToken);

            // check the accessor list. if none of the Gets/Sets have a body then generate a warning
            var emulateAuto = false;
            if (!isAuto && !isMulti && !isInInterface && !mods.Any((int)SyntaxKind.AbstractKeyword))
            {
                // single line property
                var hasBody = false;
                foreach (var accessor in accessorList.Accessors)
                {
                    if (accessor.Body != null && accessor.Body.Statements.Count > 0)
                    {
                        hasBody = true;
                        break;
                    }
                    else if (accessor.ExpressionBody != null)
                    {
                        hasBody = true;
                        break;
                    }
                }

                if (!hasBody && !isExtern)
                {
                    emulateAuto = true;
                    accessorList = accessorList.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.WRN_GetSetMustHaveBody));
                }
            }
            if (parts.ParamList == null || parts.ParamCount == 0)
            {
                var initValue = parts.Initializer.Get<ExpressionSyntax>();
                if (initValue == null && (isAuto || emulateAuto) && !isInStruct)
                {
                    initValue = GenerateInitializer(parts.Type, false);
                }
                var initializer = initValue == null ? null :
                    _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, initValue);

                MemberDeclarationSyntax propertyDecl = _syntaxFactory.PropertyDeclaration(
                     attributeLists: atts,
                     modifiers: mods,
                     type: type,
                     explicitInterfaceSpecifier: explicitIf,
                     identifier: id,
                     accessorList: accessorList,
                     expressionBody: null,
                     initializer: initializer,
                     semicolonToken: SyntaxFactory.SemicolonToken);
                context.Put(propertyDecl);
            }
            else
            {
                // Make sure that a property with the name "Item" is treated as a SELF property
                // There is a lot of code in Roslyn that checks for this
                string thisName = "";
                if (parts.Self == null)
                {
                    thisName = parts.Id?.Start.Text;
                    if (XSharpString.Equals(thisName, "Item"))
                        thisName = "";
                    if (string.Equals(thisName, "SELF", StringComparison.OrdinalIgnoreCase))
                        thisName = "";
                }
                var indexer = _syntaxFactory.IndexerDeclaration(
                    attributeLists: atts,
                    modifiers: mods,
                    type: type,
                    explicitInterfaceSpecifier: explicitIf,
                    thisKeyword: SyntaxFactory.MakeToken(SyntaxKind.ThisKeyword, thisName),
                    parameterList: parts.ParamList?.Get<BracketedParameterListSyntax>(),
                    accessorList: accessorList,
                    expressionBody: null, // Can we do an indexer with an expression body and no accessors ?
                    semicolonToken: SyntaxFactory.SemicolonToken);
                context.Put(indexer);
            }
        }

        /// <summary>
        ///  Generate an initializer. Will generate an initialization with NULL_STRING with /vo2 is enabled and
        ///  will generate an initializer with default when /InitLocals is enabled
        /// </summary>
        /// <param name="datatype"></param>
        /// <returns></returns>
        protected virtual ExpressionSyntax GenerateInitializer(IXLowerNode datatype, bool isLocal)
        {
            if (HasOptionAt(CompilerOption.NullStrings, datatype) && datatype != null)
            {
                var isString = datatype.CsNode is PredefinedTypeSyntax pts
                    && pts.Keyword.Kind == SyntaxKind.StringKeyword;
                if (!isString)
                {
                    var typeText = datatype.GetText();
                    isString = typeText.Equals("string", StringComparison.OrdinalIgnoreCase) ||
                        typeText.Equals("system.string", StringComparison.OrdinalIgnoreCase);
                }
                if (isString)
                {
                    var value = GenerateLiteral("");
                    value.XGenerated = true;
                    return value;
                }
            }
            if (isLocal && HasOptionAt(CompilerOption.InitLocals, datatype))
            {
                ExpressionSyntax value;
                if (datatype == null)
                {
                    value = GenerateLiteralNull();
                }
                else
                {
                    var dt = datatype.Get<TypeSyntax>();
                    if (dt.IsUsualType())
                    {
                        value = GenerateNIL();
                    }
                    else
                    {
                        value = MakeDefault(dt);
                    }
                }
                value.XGenerated = true;
                value.XNode = datatype.LinkTarget();
                return value;
            }
            return null;
        }
        protected ExpressionSyntax GenerateNIL()
        {
            if (_options.NoClipCall)
                return MakeDefault(UsualType);
            return GenerateQualifiedName(XSharpQualifiedFunctionNames.UsualNIL);

        }


        public override void ExitPropertyParameterList([NotNull] XP.PropertyParameterListContext context)
        {
            PutPropertyParameterList(context, context.XsOrigin != null ? PropertyParameters(context.XsOrigin) : context._Params);
        }

        private void PutPropertyParameterList(IXParseTree context, IEnumerable<IXParseTree> parameters)
        {
            var @params = _pool.AllocateSeparated<ParameterSyntax>();
            if (parameters.Any())
            {
                foreach (var paramCtx in parameters)
                {
                    if (@params.Count > 0)
                        @params.AddSeparator(SyntaxFactory.CommaToken);
                    @params.Add(paramCtx.Get<ParameterSyntax>());
                }
                context.Put(_syntaxFactory.BracketedParameterList(
                    SyntaxFactory.OpenBracketToken,
                    @params,
                    SyntaxFactory.CloseBracketToken));
                _pool.Free(@params);
            }
        }

        public override void ExitPropertyAutoAccessor([NotNull] XP.PropertyAutoAccessorContext context)
        {
            PutPropertyAutoAccessor(context, context.XsOrigin != null ? LineAccessorParts(context.XsOrigin) : AccessorParts.Of(context));
        }

        private void PutPropertyAutoAccessor(XP.PropertyAutoAccessorContext context, AccessorParts parts)
        {
            context.Put(_syntaxFactory.AccessorDeclaration(parts.Key.AccessorKind(),
                attributeLists: getAttributes(parts.Attributes),
                modifiers: parts.Modifiers?.GetList<SyntaxToken>() ?? default,
                keyword: parts.Key.SyntaxKeyword(),
                body: null,
                expressionBody: null,
                semicolonToken: SyntaxFactory.SemicolonToken));
        }

        public override void ExitPropertyLineAccessor([NotNull] XP.PropertyLineAccessorContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerPropertyLineAccessor(context.XsNode);
                return;
            }
            var property = context.Parent as XP.PropertyContext;
            var isExtern = property.Modifiers?.EXTERN().Length > 0;
            var isAbstract = property.Modifiers?.ABSTRACT().Length > 0;
            // an empty SET gets a body when the other line accessor is a GET with an expression
            var setNeedsBody = !isExtern && !isAbstract && !property.isInInterface() && property._LineAccessors.Count > 1 &&
                (property._LineAccessors[0].Expr != null || property._LineAccessors[1].Expr != null);
            PutPropertyLineAccessor(context, AccessorParts.Of(context), setNeedsBody);
        }

        private void PutPropertyLineAccessor(IXParseTree context, AccessorParts parts, bool setNeedsBody)
        {
            bool forceBody = false;
            int type = parts.Key.Type;
            if (type == XP.SET)
            {
                if (parts.ExprList == null)
                {
                    if (setNeedsBody)
                    {
                        forceBody = true;
                    }
                }
                else
                {
                    parts.ExprList.SetSequencePoint();
                }
            }

            if ((type == XP.GET || type == XP.UDCSEP) && parts.Expr != null)
            {
                parts.Expr.SetSequencePoint();
            }
            var attList = getAttributes(parts.Attributes);
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? default;
            var key = parts.Key.SyntaxKeyword();
            var kind = parts.Key.AccessorKind();
            ArrowExpressionClauseSyntax expressionBody = null;
            BlockSyntax body = null;
            if (type == XP.GET || type == XP.UDCSEP)
            {
                expressionBody = GetExpressionBody(parts.Expr);
            }
            else // SET
            {
                if (parts.ExprList != null)
                {
                    body = MakeBlock(parts.ExprList.GetList<StatementSyntax>());
                }
                else if (forceBody)
                {
                    body = MakeBlock();
                }
            }
            var decl = _syntaxFactory.AccessorDeclaration(
                kind,
                attributeLists: attList,
                modifiers: mods,
                keyword: key,
                body: body,
                expressionBody: expressionBody,
                semicolonToken: SyntaxFactory.SemicolonToken);
            context.Put(decl);
        }

        #endregion

        #region Class, Interface and Structure Members
        public virtual ConstructorDeclarationSyntax GenerateDefaultCtor(SyntaxToken id, XSharpParserRuleContext classctx,
            SyntaxListBuilder<UsingDirectiveSyntax> usingsList, List<XSharpLanguageParser.PartialPropertyElement> elements)
        {
            return null;
        }
        protected MemberDeclarationSyntax GenerateClassWrapper(SyntaxToken identifier, MemberDeclarationSyntax member)
        {
            // This method generates a class wrapper for standalone Methods with a Class Clause
            MemberDeclarationSyntax cls = _syntaxFactory.ClassDeclaration(
                attributeLists: default,
                modifiers: TokenList(SyntaxKind.PartialKeyword, SyntaxKind.PublicKeyword),
                keyword: SyntaxFactory.MakeToken(SyntaxKind.ClassKeyword),
                identifier: identifier,
                typeParameterList: null,
                parameterList: null, // TODO nvk
                baseList: null,
                constraintClauses: default,
                openBraceToken: SyntaxFactory.OpenBraceToken,
                members: MakeList(member),
                closeBraceToken: SyntaxFactory.CloseBraceToken,
                semicolonToken: null);
            return cls;
        }

        public override void EnterConstructor([NotNull] XP.ConstructorContext context)
        {
            context.Data.MustBeVoid = true;
        }

        protected ConstructorInitializerSyntax createInitializer(IXLowerNode chain, IXParseTree argList)
        {
            if (chain == null)
                return null;

            else
            {
                var result = _syntaxFactory.ConstructorInitializer(chain.Start.CtorInitializerKind(),
                                            SyntaxFactory.ColonToken,
                                            chain.Start.SyntaxKeyword(),
                                            GetArguments(argList));
                chain.Put(result);
                return result;
            }
        }

        protected static SyntaxToken getParentId(XSharpParserRuleContext context)
        {
            // assumes we are in a member rule of a class, structure or type
            if (context != null)
            {
                switch (context.Parent.Parent)
                {
                    case XP.Class_Context cls:
                        return cls.Id.Get<SyntaxToken>();
                    case XP.Structure_Context str:
                        return str.Id.Get<SyntaxToken>();
                    case XP.Interface_Context @interface:
                        return @interface.Id.Get<SyntaxToken>();
                    case XP.FoxclassContext fox:
                        return fox.Id.Get<SyntaxToken>();
                    case XP.XppclassContext xpp:
                        return xpp.Id.Get<SyntaxToken>();
                }
            }
            return null;

        }

        public override void ExitConstructor([NotNull] XP.ConstructorContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerConstructor(context.XsNode);
                return;
            }
            PutConstructor(context, MemberParts.Of(context));
        }

        /// <summary>The C# constructor of a CONSTRUCTOR from its parts (<see cref="MemberParts"/>).</summary>
        private void PutConstructor(XP.ConstructorContext context, MemberParts parts)
        {
            context.SetSequencePointToEos(parts.End);
            var attributes = getAttributes(parts.Attributes);
            var parameters = getParameters(parts.ParamList);
            var nobody = parts.ExpressionBody != null;
            var body = nobody ? null : processEntityBody(context);
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility();
            TypeSyntax returnType = null;
            ImplementClipperAndPSZ(context, ref attributes, ref parameters, ref body, ref returnType);
            // no return statement needed  in CONSTRUCTOR
            // body = AddMissingReturnStatement(body, context.StmtBlk, null);
            bool missingParent = false;
            bool genClass = false;
            var parentId = getParentId(context);
            if (parentId == null && parts.ClassId != null)
            {
                parentId = parts.ClassId.Get<SyntaxToken>();
                genClass = true;
            }
            if (parentId == null)
            {
                parentId = SyntaxFactory.MakeIdentifier("unknown");
                missingParent = true;
            }
            var expressionBody = GetExpressionBody(parts.ExpressionBody);
            var ctor = _syntaxFactory.ConstructorDeclaration(
                attributeLists: attributes,
                modifiers: mods,
                identifier: parentId,
                parameterList: parameters,
                initializer: createInitializer(parts.Chain, parts.ChainArgList),
                body: body,
                expressionBody: expressionBody,
                semicolonToken: (parts.StatementCount > 0) ? null : SyntaxFactory.SemicolonToken);
            if (parts.Chain != null)
            {
                parts.Chain.SetSequencePoint();
            }

            if (missingParent)
            {
                ctor = ctor.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ParserError, "Missing CLASS clause"));
            }
            if (!ctor.ContainsDiagnostics && genClass)
            {
                var cls = GenerateClassWrapper(parts.ClassId.Get<SyntaxToken>(), ctor);
                context.Put(cls);
            }
            else
            {
                context.Put(ctor);
            }
        }

        public override void EnterDestructor([NotNull] XP.DestructorContext context)
        {
            context.Data.MustBeVoid = true;
        }
        public override void ExitDestructor([NotNull] XP.DestructorContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerDestructor(context.XsNode);
                return;
            }
            PutDestructor(context, MemberParts.Of(context));
        }

        /// <summary>The C# destructor of a DESTRUCTOR from its parts (<see cref="MemberParts"/>).</summary>
        private void PutDestructor(XP.DestructorContext context, MemberParts parts)
        {
            context.SetSequencePointToEos(parts.End);
            // no return statement needed in DESTRUCTOR
            // body = AddMissingReturnStatement(body, context.StmtBlk, null);
            bool missingParent = false;
            bool genClass = false;
            var nobody = parts.ExpressionBody != null;
            var parentId = getParentId(context);
            if (parentId == null && parts.ClassId != null)
            {
                parentId = parts.ClassId.Get<SyntaxToken>();
                genClass = true;
            }
            if (parentId == null)
            {
                parentId = SyntaxFactory.MakeIdentifier("unknown");
                missingParent = true;
            }
            var body = nobody ? null : processEntityBody(context);
            var expressionBody = GetExpressionBody(parts.ExpressionBody);
            var dtor = _syntaxFactory.DestructorDeclaration(
                attributeLists: getAttributes(parts.Attributes),
                modifiers: parts.Modifiers?.GetList<SyntaxToken>() ?? default,
                tildeToken: SyntaxFactory.MakeToken(SyntaxKind.TildeToken),
                identifier: parentId,
                parameterList: EmptyParameterList(),
                body: body,
                expressionBody: expressionBody,
                semicolonToken: (parts.StmtBlk != null) ? null : SyntaxFactory.SemicolonToken);
            if (missingParent)
            {
                dtor = dtor.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ParserError, "Missing CLASS clause"));
            }
            if (!dtor.ContainsDiagnostics && genClass)
            {
                var cls = GenerateClassWrapper(parts.ClassId.Get<SyntaxToken>(), dtor);
                context.Put(cls);
            }
            else
            {
                context.Put(dtor);
            }
        }

        public override void EnterPropertyAccessor([NotNull] XP.PropertyAccessorContext context)
        {
            var key = context.XsOrigin != null ? AccessorKey(context.XsOrigin) : context.Key;
            context.Data.MustBeVoid = key.Type == XP.SET;
        }

        public override void ExitPropertyAccessor([NotNull] XP.PropertyAccessorContext context)
        {
            PutPropertyAccessor(context, context.XsOrigin != null ? PropertyAccessorParts(context.XsOrigin) : AccessorParts.Of(context));
        }

        private void PutPropertyAccessor(XP.PropertyAccessorContext context, AccessorParts parts)
        {
            context.SetSequencePointToEos(parts.End);
            var attributes = getAttributes(parts.Attributes);
            ParameterListSyntax parameters = null;
            var nobody = parts.ExpressionBody != null;
            var body = nobody ? null : processEntityBody(context);
            var expressionBody = GetExpressionBody(parts.ExpressionBody);
            var parent = context.Parent as XP.PropertyContext;
            var returnType = getReturnType(parent);
            ImplementClipperAndPSZ(context, ref attributes, ref parameters, ref body, ref returnType);
            if (body != null && parts.Key.Type == XSharpLexer.GET)
            {
                body = AddMissingReturnStatement(body, parts.StmtBlk, returnType);
            }

            context.Put(_syntaxFactory.AccessorDeclaration(parts.Key.AccessorKind(),
                attributeLists: attributes,
                modifiers: parts.Modifiers?.GetList<SyntaxToken>() ?? default,
                keyword: parts.Key.SyntaxKeyword(),
                body: body,
                expressionBody: expressionBody,
                semicolonToken: SyntaxFactory.SemicolonToken));
        }
        public override void EnterMethod([NotNull] XP.MethodContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerEnterMethod(context.XsNode);
                return;
            }
            SetMethodData(context, context.T.Token.Type, context.Modifiers?._Tokens);
        }

        /// <summary>METHOD, ACCESS or ASSIGN (the method's real type) and the method's explicit OVERRIDE and VIRTUAL.</summary>
        private static void SetMethodData(XP.MethodContext context, int realType, IList<IToken> modifiers)
        {
            context.RealType = realType;
            context.Data.MustBeVoid = context.RealType == XP.ASSIGN;
            context.Data.IsProperty = context.RealType != XP.METHOD;
            CheckVirtualOverride(context, modifiers);
        }

        protected static bool hasAttribute(SyntaxList<AttributeListSyntax> attributes, string attributeName)
        {
            foreach (AttributeListSyntax al in attributes)
            {
                for (int iAttr = 0; iAttr < al.Attributes.Count; iAttr++)
                {
                    var attr = al.Attributes[iAttr];
                    if (AttributeNameMatches(attr.Name.ToFullString().Trim(), attributeName))
                    {
                        return true;
                    }
                }
            }
            return false;
        }
        /// <summary>
        /// Does the name of an attribute as written match <paramref name="attributeName"/>: without its namespace, the name itself
        /// or the name with the suffix "Attribute"?
        /// </summary>
        private static bool AttributeNameMatches(string written, string attributeName)
        {
            var pos = written.LastIndexOf('.');
            if (pos > 0)
                written = written.Substring(pos + 1).Trim();
            return XSharpString.Equals(written, attributeName) ||
                XSharpString.Equals(written, attributeName + "Attribute");
        }

        /// <summary>
        /// Marks the first attribute with the name as removed and gives the blocks up to it and the lists their results again;
        /// from the contexts (ANTLR path) or the side objects (<see cref="AttributeBlocks"/>).
        /// </summary>
        protected void removeAttribute(IXParseTree attributes, string attributeName)
        {
            // the attribute is marked as removed (ExitAttributeBlock leaves it out); the attribute contexts stay
            bool found = false;
            foreach (var attrBlock in AttributeBlocks(attributes))
            {
                foreach (var attr in BlockAttributes(attrBlock))
                {
                    if (IsRemovedAttribute(attr))
                    {
                        continue;
                    }
                    if (AttributeNameMatches(AttributeNameText(attr), attributeName))
                    {
                        MarkAttributeRemoved(attr);
                        found = true;
                        break;
                    }
                }
                RelowerAttributeBlock(attrBlock);
                if (found)
                    break;
            }
            RelowerAttributes(attributes);
        }

        /// <summary>
        /// The attribute lists of <c>attributes</c> from the results of its blocks. Also called again after an attribute was
        /// removed (<see cref="removeAttribute"/>).
        /// </summary>
        private void PutAttributes(XP.AttributesContext context)
        {
            var attributeLists = _pool.Allocate<AttributeListSyntax>();
            foreach (var attrBlkCtx in context._AttrBlk)
            {
                attributeLists.Add(attrBlkCtx.Get<AttributeListSyntax>());
            }
            context.PutList(attributeLists.ToList());
            _pool.Free(attributeLists);
        }

        /// <summary>
        /// The attribute list of an <c>attributeBlock</c> from the results of its attributes, without the removed ones. Also
        /// called again after an attribute was removed (<see cref="removeAttribute"/>); for a VO string block, whose attributes
        /// are not children of the block, the list is then empty.
        /// </summary>
        private void PutAttributeBlock(XP.AttributeBlockContext context)
        {
            var attributes = _pool.AllocateSeparated<AttributeSyntax>();
            foreach (var attrCtx in context._Attributes)
            {
                if (attrCtx.Removed)
                {
                    continue;
                }
                if (attributes.Count > 0)
                {
                    attributes.AddSeparator(SyntaxFactory.CommaToken);
                }
                attributes.Add(attrCtx.Get<AttributeSyntax>());
            }
            context.Put(MakeAttributeList(
                context.Target?.Get<AttributeTargetSpecifierSyntax>(),
                attributes));
            _pool.Free(attributes);
        }

        private static XP.IEntityContext GetMethodParent(XP.MethodContext context)
        {
            var parent = context.Parent;
            if (parent is XP.FoxmethodContext fmc)
            {
                var clsMember = fmc.Parent as XP.FoxclassmemberContext;
                var cls = clsMember.Parent as XP.FoxclassContext;
                return cls;
            }
            if (parent is XP.EntityContext)
            {
                return null;
            }
            if (parent is XP.ClassmemberContext cmc)
            {
                if (cmc.Parent is XP.IEntityContext ent)
                {
                    return ent;
                }
            }
            return null;
        }

        public override void ExitMethod([NotNull] XP.MethodContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerMethod(context.XsNode);
                return;
            }
            PutMethod(context, MemberParts.Of(context));
        }

        /// <summary>The C# method of a METHOD, ACCESS or ASSIGN from its parts (<see cref="MemberParts"/>).</summary>
        private void PutMethod(XP.MethodContext context, MemberParts parts)
        {
            context.SetSequencePoint(parts.Keyword, parts.End.Stop);
            var idName = parts.Id.Get<SyntaxToken>();
            var isInInterface = context.isInInterface();
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? DefaultMethodModifiers(context, parts.TypeParameters != null);
            var isExtern = mods.Any((int)SyntaxKind.ExternKeyword);
            var isAbstract = mods.Any((int)SyntaxKind.AbstractKeyword);
            var isStatic = mods.Any((int)SyntaxKind.StaticKeyword);
            var hasNoBody = isExtern || isAbstract | parts.ExpressionBody != null;
            if (isInInterface)
            {
                hasNoBody = parts.StmtBlk == null || parts.StatementCount == 0;
            }
            var expressionBody = GetExpressionBody(parts.ExpressionBody);
            if (_options.Dialect == XSharpDialect.FoxPro)
            {
                var mName = idName.Text;
                if (mName.EndsWith("_ACCESS", StringComparison.OrdinalIgnoreCase))
                {
                    mName = mName.Substring(0, mName.Length - "_ACCESS".Length);
                }
                else if (mName.EndsWith("_ASSIGN", StringComparison.OrdinalIgnoreCase))
                {
                    mName = mName.Substring(0, mName.Length - "_ASSIGN".Length);
                }
                idName = SyntaxFactory.MakeIdentifier(mName);
            }
            var attributes = getAttributes(parts.Attributes);
            bool hasExtensionAttribute = false;
            if (context.Data.IsProperty)
            {
                var vomods = _pool.Allocate();
                vomods.Add(SyntaxFactory.MakeToken(SyntaxKind.PrivateKeyword));
                if (mods.Any((int)SyntaxKind.StaticKeyword))
                    vomods.Add(SyntaxFactory.MakeToken(SyntaxKind.StaticKeyword));
                if (mods.Any((int)SyntaxKind.UnsafeKeyword))
                    vomods.Add(SyntaxFactory.MakeToken(SyntaxKind.UnsafeKeyword));
                mods = vomods.ToList<SyntaxToken>();
                _pool.Free(vomods);
            }
            else
            {
                // Check for Extension Attribute. When found then set the self token for the first parameter
                // and generate the parameters again

                if (parts.FirstParam != null)
                {
                    bool hasSelf = parts.FirstParamSelf != null;
                    if (attributes.Count > 0 && !hasSelf)
                    {
                        if (hasAttribute(attributes, "Extension"))
                        {
                            hasExtensionAttribute = true;
                            // the first parameter already got SELF in EnterParameter (not when it has no type)
                            hasSelf = parts.FirstParamExtensionSelf != null;
                            removeAttribute(parts.Attributes, "Extension");
                            attributes = getAttributes(parts.Attributes);
                        }
                    }

                    if (hasSelf && !mods.Any((int)SyntaxKind.StaticKeyword))
                    {
                        var mTemp = _pool.Allocate();
                        mTemp.AddRange(mods);
                        mTemp.Add(SyntaxFactory.MakeToken(SyntaxKind.StaticKeyword));
                        mods = mTemp.ToList<SyntaxToken>();
                        _pool.Free(mTemp);
                    }
                }
            }
            if (parts.ExplicitIface != null)
            {
                var mTemp = _pool.Allocate();
                foreach (var mod in mods)
                {
                    if (mod.Kind != SyntaxKind.VirtualKeyword &&
                        mod.Kind != SyntaxKind.OverrideKeyword &&
                        mod.Kind != SyntaxKind.PublicKeyword)
                        mTemp.Add(mod);
                }
                mods = mTemp.ToList<SyntaxToken>();
                _pool.Free(mTemp);
            }
            if (!isExtern)
            {
                isExtern = hasDllImport(attributes);
                hasNoBody = hasNoBody || isExtern;
            }
            if (isExtern && !mods.Any((int)SyntaxKind.ExternKeyword))
            {
                // Add Extern Keyword to modifiers
                var m1 = _pool.Allocate();
                m1.AddRange(mods);
                if (!m1.Any((int)SyntaxKind.ExternKeyword))
                    m1.Add(SyntaxFactory.MakeToken(SyntaxKind.ExternKeyword));
                mods = m1.ToList<SyntaxToken>();
                _pool.Free(m1);
            }
            var parameters = getParameters(parts.ParamList);
            if (isExtern)
            {
                parameters = UpdateVODLLParameters(parameters);
            }

            var body = hasNoBody ? null : processEntityBody(context);
            var returnType = parts.ReturnType?.Get<TypeSyntax>();
            if (returnType == null)
            {
                if (context.RealType == XP.ASSIGN)
                {
                    returnType = VoidType;
                }
                else if (context.Data.HasClipperCallingConvention)
                {
                    returnType = DefaultType();
                }
                else  // method and access
                {
                    returnType = _getMissingType();
                    returnType.XNode = context.LinkTarget();
                }
            }
            else
            {
                returnType.XCanBeVoStruct = true;
            }
            var oldBody = body;
            ImplementClipperAndPSZ(context, ref attributes, ref parameters, ref body, ref returnType);
            if (body != oldBody)
            {
                parts.StmtBlk.Put(body);
            }
            if (context.RealType == XP.ASSIGN)
            {
                // Assign does not need a return.
                // So do not add missing returns
                returnType = VoidType;
            }
            else if (parts.StmtBlk != null && !hasNoBody)
            {
                body = AddMissingReturnStatement(body, parts.StmtBlk, returnType);
            }
            MemberDeclarationSyntax m = _syntaxFactory.MethodDeclaration(
                attributeLists: attributes,
                modifiers: mods,
                returnType: returnType,
                explicitInterfaceSpecifier: parts.ExplicitIface == null ? null : _syntaxFactory.ExplicitInterfaceSpecifier(
                    name: parts.ExplicitIface.Get<NameSyntax>(),
                    dotToken: SyntaxFactory.DotToken),
                identifier: idName,
                typeParameterList: getTypeParameters(parts.TypeParameters),
                parameterList: parameters,
                constraintClauses: getTypeConstraints(parts.Constraints),
                body: body,
                expressionBody: expressionBody,
                semicolonToken: (!hasNoBody && parts.StmtBlk != null) ? null : SyntaxFactory.SemicolonToken);
            if (hasExtensionAttribute)
            {
                m = m.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ExplicitExtension));
            }
            // method should have static modifier when it has a SELF parameter
            if (parts.FirstParam != null)
            {
                if (parts.FirstParamSelfModifier)
                {
                    if (parts.ModifierTokens is null || !parts.ModifierTokens.Any(t => t.Type == XSharpParser.STATIC))
                    {
                        m = m.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_BadExtensionMeth));
                    }
                }
            }
            bool separateMethod = false;
            if (parts.ClassId != null)
            {
                bool GenClass = true;
                if (context.isInClass())
                {
                    var parent = GetMethodParent(context);
                    string parentName;
                    if (parent != null)
                    {
                        parentName = parent.Name;
                        string className;
                        className = parts.ClassName;
                        if (XSharpString.Compare(parentName, className) != 0)
                        {
                            m = m.WithAdditionalDiagnostics(
                            new SyntaxDiagnosticInfo(
                                    ErrorCode.ERR_NestedMethodMustHaveSameNameAsParentClass, className, parentName));
                        }
                        else
                            GenClass = false;
                    }
                }

                if (GenClass)
                {
                    MemberDeclarationSyntax mem = null;
                    var ce = new SyntaxClassEntities(_pool);
                    if (context.Data.IsProperty && context.Parent is XP.EntityContext)
                    {
                        var parent = (ParserRuleContext)context.Parent;
                        // replace context in parent with new Class_Context
                        // and add this context as child
                        // This is needed because our code in the XSharpLanguageParser that merges properties expects Class_Context nodes
                        var cls = new XP.Class_Context(parent, 0);
                        // the generated class context goes into the tree of contexts (S3): its Id is the CLASS clause's context
                        cls.Id = (XP.IdentifierContext)parts.ClassId.ContextOf();
                        cls.Start = context.Start;
                        cls.Stop = context.Stop;
                        parent.children.Remove(context);
                        parent.AddChild(cls);
                        cls.AddChild(context);
                        cls.TypeData.Partial = true;
                        context.Parent = cls;
                        ce.AddVoPropertyAccessor(context, context.RealType, idName, isStatic);
                        context.Put(m); // this is needed by GenerateVOProperty
                        var vop = ce.VoProperties.Values.First();
                        var prop = GenerateVoProperty(vop, cls);
                        mem = prop;
                        GlobalEntities.HasPartialType = true;
                        m = GenerateClassWrapper(parts.ClassId.Get<SyntaxToken>(), mem);
                        cls.Put(m);
                    }
                    else
                    {
                        mem = m;
                        m = GenerateClassWrapper(parts.ClassId.Get<SyntaxToken>(), mem);
                        context.Put(m);
                    }
                    ce.Free();
                    return;
                }
                else
                {
                    context.Put(m);
                }
            }
            else
            {
                context.Put(m);
            }
            if (context.Data.IsProperty && !separateMethod)
            {
                if (context.Data.HasClipperCallingConvention && parts.CC != null)
                {
                    m = m.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(
                                    ErrorCode.ERR_NoClipperCallingConventionForAccessAssign));
                }
                context.Put(m);
                ClassEntities.Peek().AddVoPropertyAccessor(context, context.RealType, idName, isStatic);
            }
        }

        public override void ExitMethodtype([NotNull] XP.MethodtypeContext context)
        {
            // nvk: Handled by the method rule
        }

        public override void ExitOperator_([NotNull] XP.Operator_Context context)
        {
            if (context.XsOrigin != null)
            {
                LowerOperator(context.XsNode);
                return;
            }
            PutOperator(context, OperatorParts.Of(context));
        }

        /// <summary>
        /// The parts of an OPERATOR that its transformation reads: from the context's fields (<see cref="Of(XP.Operator_Context)"/>)
        /// or from the declaration node of the new tree (XsOrigin).
        /// </summary>
        protected sealed class OperatorParts
        {
            internal IXLowerNode End;
            internal IXParseTree Attributes;
            internal IXParseTree Modifiers;
            internal IXParseTree Conversion;
            internal IXParseTree Operation;
            /// <summary>The operator token of an overloaded operator (not a conversion).</summary>
            internal IToken OperationToken;
            /// <summary>The second '>' of a right shift operator.</summary>
            internal IToken Gt;
            internal IXParseTree ParamList;
            /// <summary>The number of parameters (0 without a parameter list).</summary>
            internal int ParamCount;
            internal IXParseTree ExpressionBody;
            internal IXParseTree StmtBlk;

            internal static OperatorParts Of(XP.Operator_Context context) => new OperatorParts
            {
                End = context.end,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                Conversion = context.Conversion,
                Operation = context.Operation,
                OperationToken = context.Operation?.Token,
                Gt = context.Gt,
                ParamList = context.ParamList,
                ParamCount = context.ParamList?._Params.Count ?? 0,
                ExpressionBody = context.ExpressionBody,
                StmtBlk = context.StmtBlk,
            };
        }

        /// <summary>The C# operator of an OPERATOR from its parts (<see cref="OperatorParts"/>).</summary>
        private void PutOperator(XP.Operator_Context context, OperatorParts parts)
        {
            context.SetSequencePointToEos(parts.End);
            var nobody = parts.ExpressionBody != null;
            var body = nobody ? null : processEntityBody(context);
            var expressionBody = GetExpressionBody(parts.ExpressionBody);
            if (parts.Conversion != null)
                context.Put(_syntaxFactory.ConversionOperatorDeclaration(
                    attributeLists: getAttributes(parts.Attributes),
                    modifiers: parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility(false, SyntaxKind.StaticKeyword),
                    implicitOrExplicitKeyword: parts.Conversion.Get<SyntaxToken>(),
                    explicitInterfaceSpecifier: null, // TODO nvk
                    operatorKeyword: SyntaxFactory.MakeToken(SyntaxKind.OperatorKeyword),
                    checkedKeyword: null, // TODO nvk
                    type: getReturnType(context),
                    parameterList: getParameters(parts.ParamList),
                    body: body,
                    expressionBody: expressionBody,
                    semicolonToken: (parts.StmtBlk != null) ? null : SyntaxFactory.SemicolonToken));
            else
            {
                SyntaxToken opToken;
                if (parts.OperationToken.Type == XP.GT && parts.Gt != null) // right shift
                {
                    opToken = GetRShiftToken(parts.OperationToken, parts.Gt);
                }
                else
                {
                    opToken = parts.Operation.Get<SyntaxToken>();
                }
                // differentiate between unary and primary operators
                // overloadedops only handles binary operators
                // So for unary operator remap the token here.

                if (parts.ParamCount == 1)
                {
                    opToken = parts.OperationToken.SyntaxPrefixOp();
                }
                context.Put(_syntaxFactory.OperatorDeclaration(
                    attributeLists: getAttributes(parts.Attributes),
                    modifiers: parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility(false, SyntaxKind.StaticKeyword),
                    returnType: getReturnType(context),
                    explicitInterfaceSpecifier: null, // TODO nvk
                    operatorKeyword: SyntaxFactory.MakeToken(SyntaxKind.OperatorKeyword),
                    operatorToken: opToken,
                    checkedKeyword: null, // TODO nvk
                    parameterList: getParameters(parts.ParamList),
                    body: body,
                    expressionBody: expressionBody,
                    semicolonToken: (parts.StmtBlk != null) ? null : SyntaxFactory.SemicolonToken));
            }
        }

        public override void ExitOverloadedOps([NotNull] XP.OverloadedOpsContext context)
        {
            switch (context.Token.Type)
            {
                case XP.OR:
                    // Please note that C# does not have an operator ||
                    context.Put(SyntaxFactory.MakeToken(SyntaxKind.BarToken));
                    break;
                case XP.AND:
                    // Please note that C# does not have an operator &&
                    context.Put(SyntaxFactory.AmpersandToken);
                    break;
                default:
                    context.Put(context.Token.SyntaxOp());
                    break;
            }
        }

        public override void ExitConversionOps([NotNull] XP.ConversionOpsContext context)
        {
            context.Put(context.Token.SyntaxKeyword());
        }

        #endregion

        #region Generics
        public override void ExitGenericArgumentList([NotNull] XP.GenericArgumentListContext context)
        {
            var (arguments, commas) = context.XsOrigin != null ? GenericArguments(context.XsOrigin) : (context._GenericArgs, context._Commas.Count);
            var types = _pool.AllocateSeparated<TypeSyntax>();
            if (arguments.Count == 0)
            {
                var type = _syntaxFactory.OmittedTypeArgument(SyntaxFactory.Token(SyntaxKind.OmittedTypeArgumentToken));
                types.Add(type);
                for (int i = 0; i < commas; i++)
                {
                    types.AddSeparator(SyntaxFactory.CommaToken);
                    types.Add(type);
                }
            }
            else
            {
                foreach (var type in arguments)
                {
                    if (types.Count > 0)
                    {
                        types.AddSeparator(SyntaxFactory.CommaToken);
                    }
                    types.Add(type.Get<TypeSyntax>());
                }
            }
            context.Put(_syntaxFactory.TypeArgumentList(
                SyntaxFactory.MakeToken(SyntaxKind.LessThanToken),
                types.ToList(),
                SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken)
                ));
            _pool.Free(types);
        }

        public override void ExitTypeparameters([NotNull] XP.TypeparametersContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerTypeparameters(context.XsNode);
                return;
            }
            var parameters = _pool.AllocateSeparated<TypeParameterSyntax>();
            foreach (var tpCtx in context._TypeParams)
            {
                if (parameters.Count > 0)
                    parameters.AddSeparator(SyntaxFactory.CommaToken);
                parameters.Add(tpCtx.Get<TypeParameterSyntax>());
            }
            context.Put(_syntaxFactory.TypeParameterList(SyntaxFactory.MakeToken(SyntaxKind.LessThanToken),
                parameters,
                SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken)));
            _pool.Free(parameters);
        }

        public override void ExitTypeparameter([NotNull] XP.TypeparameterContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerTypeparameter(context.XsNode);
                return;
            }
            context.Put(_syntaxFactory.TypeParameter(
                attributeLists: getAttributes(context.Attributes),
                varianceKeyword: context.VarianceKeyword?.SyntaxKeyword(),
                identifier: context.Id.Get<SyntaxToken>()));
        }

        public override void ExitTypeparameterconstraintsclause([NotNull] XP.TypeparameterconstraintsclauseContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerConstraintsClause(context.XsNode);
                return;
            }
            var constraints = _pool.AllocateSeparated<TypeParameterConstraintSyntax>();
            foreach (var cCtx in context._Constraints)
            {
                if (constraints.Count > 0)
                    constraints.AddSeparator(SyntaxFactory.CommaToken);
                constraints.Add(cCtx.Get<TypeParameterConstraintSyntax>());
            }
            context.Put(_syntaxFactory.TypeParameterConstraintClause(
                SyntaxFactory.MakeToken(SyntaxKind.WhereKeyword),
                context.Name.Get<IdentifierNameSyntax>(),
                SyntaxFactory.ColonToken,
                constraints));
            _pool.Free(constraints);
        }

        public override void ExitTypeConstraint([NotNull] XP.TypeConstraintContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerTypeConstraint(context.XsNode);
                return;
            }
            context.Put(_syntaxFactory.TypeConstraint(context.Type?.Get<TypeSyntax>() ?? MissingType()));
        }

        public override void ExitClassOrStructConstraint([NotNull] XP.ClassOrStructConstraintContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerClassOrStructConstraint(context.XsNode);
                return;
            }
            context.Put(_syntaxFactory.ClassOrStructConstraint(
                context.Key.ConstraintKind(),
                context.Key.SyntaxKeyword(),
                questionToken: null));
        }

        public override void ExitConstructorConstraint([NotNull] XP.ConstructorConstraintContext context)
        {
            context.Put(_syntaxFactory.ConstructorConstraint(
                SyntaxFactory.MakeToken(SyntaxKind.NewKeyword),
                SyntaxFactory.OpenParenToken,
                SyntaxFactory.CloseParenToken));
        }

        #endregion

        #region ClassMember alternatives
        public override void ExitClsctor([NotNull] XP.ClsctorContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerMemberWrapper(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.Member.end);
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }
        public override void ExitClsdtor([NotNull] XP.ClsdtorContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerMemberWrapper(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.Member.end);
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }
        public override void ExitClsmethod([NotNull] XP.ClsmethodContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerMemberWrapper(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.Member.end);
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }

        public override void ExitClsoperator([NotNull] XP.ClsoperatorContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerMemberWrapper(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.Member.end);
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }

        public override void ExitClsproperty([NotNull] XP.ClspropertyContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerClsproperty(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.Member.end);
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }

        public override void ExitClsvars([NotNull] XP.ClsvarsContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerClsvars(context.XsNode);
                return;
            }
            if (context.Member.CsNode != null)
                context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }

        public override void ExitNestedClass([NotNull] XP.NestedClassContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerNestedType(context.XsNode);
                return;
            }
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }

        public override void ExitNestedDelegate([NotNull] XP.NestedDelegateContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerNestedType(context.XsNode);
                return;
            }
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }

        public override void ExitNestedEnum([NotNull] XP.NestedEnumContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerNestedType(context.XsNode);
                return;
            }
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }

        public override void ExitNestedEvent([NotNull] XP.NestedEventContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerNestedType(context.XsNode);
                return;
            }
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }

        public override void ExitNestedInterface([NotNull] XP.NestedInterfaceContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerNestedType(context.XsNode);
                return;
            }
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }

        public override void ExitNestedStructure([NotNull] XP.NestedStructureContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerNestedType(context.XsNode);
                return;
            }
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }

        #endregion

        #region Attributes

        protected AttributeListSyntax MakeAttributeList(AttributeTargetSpecifierSyntax target, SeparatedSyntaxList<AttributeSyntax> attributes)
        {
            return _syntaxFactory.AttributeList(
                        openBracketToken: SyntaxFactory.OpenBracketToken,
                        target: target,
                        attributes: attributes,
                        closeBracketToken: SyntaxFactory.CloseBracketToken
                        );
        }
        protected AttributeArgumentListSyntax MakeAttributeArgumentList(SeparatedSyntaxList<AttributeArgumentSyntax> args)
        {
            return _syntaxFactory.AttributeArgumentList(
                        SyntaxFactory.OpenParenToken,
                        args,
                        SyntaxFactory.CloseParenToken
                        );
        }

        internal ExpressionSyntax MakeConditional(ExpressionSyntax condition, ExpressionSyntax left, ExpressionSyntax right)
        {
            return _syntaxFactory.ConditionalExpression(
                                       condition,
                                       SyntaxFactory.MakeToken(SyntaxKind.QuestionToken),
                                       left,
                                       SyntaxFactory.ColonToken,
                                       right);
        }

        internal SyntaxList<AttributeListSyntax> MakeCompilerGeneratedAttribute()
        {
            SyntaxListBuilder<AttributeListSyntax> attributeLists = _pool.Allocate<AttributeListSyntax>();
            GenerateAttributeList(attributeLists, SystemQualifiedNames.CompilerGenerated);
            var compilerGenerated = attributeLists.ToList();
            _pool.Free(attributeLists);
            return compilerGenerated;
        }

        public override void ExitAttributes([NotNull] XP.AttributesContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerAttributes(context.XsNode);
                return;
            }
            PutAttributes(context);
        }

        public override void ExitAttributeBlock([NotNull] XP.AttributeBlockContext context)
        {
            if (context.XsOrigin != null)
            {
                // not for a VO string block, which has no origin
                LowerAttributeBlock(context.XsNode);
                return;
            }
            if (context.String != null && context.CsNode == null)
            {
                // take the string and parse it as an attribute block
                string source = context.String.Text;
                var lexer = XSharpLexer.Create(source, _fileName, _options);
                lexer.Options = _options;
                var tokens = lexer.GetTokenStream();
                var attparser = new XSharpParser(tokens) { Options = _options };
                try
                {
                    attparser.ErrorHandler = new XSharpErrorStrategy();
                    var attblock = attparser.attributeBlock();
                    var walker = new ParseTreeWalker();
                    walker.Walk(this, attblock);
                    var list = attblock.CsNode as AttributeListSyntax;
                    context.Put(list);
                    if (list?.Attributes.Count == 0)
                    {
                        ParseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_BadAttributeArgument, source));
                    }
                    return;
                }
                catch
                {
                    ParseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_BadAttributeArgument, source));
                }
            }
            PutAttributeBlock(context);
        }

        public override void ExitAttributeTarget([NotNull] XP.AttributeTargetContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerAttributeTarget(context.XsNode);
                return;
            }
            PutAttributeTarget(context, context.Token);
        }

        private void PutAttributeTarget(IXParseTree context, IToken token)
        {
            string target = token.Text.ToLowerInvariant();
            switch (target)
            {
                // numeric values in the switch are the values of the AttributeTargets enum
                // Token=(ID | CLASS | CONSTRUCTOR | DELEGATE | ENUM | EVENT | FIELD | INTERFACE | METHOD | PROPERTY  | STRUCT )
                case "parameter":
                    target = "param";
                    goto case "param";
                case "assembly":    // 1
                case "module":      // 2
                case "class":       //4
                case "struct":      // 8
                case "enum":        // 16
                case "constructor": // 32
                case "method":      // 64
                case "property":    // 128
                case "field":       // 256
                case "event":       // 512
                case "interface":   // 1024
                case "param":       // 2048
                case "delegate":    // 4096
                case "return":      // 8192
                case "genericparameter":    // 16384
                    var id = SyntaxFactory.MakeIdentifier(target);
                    context.Put(_syntaxFactory.AttributeTargetSpecifier(id, SyntaxFactory.ColonToken));
                    break;
                default:
                    ParseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_UnexpectedToken, token.Text));
                    break;
            }
        }

        public override void ExitAttribute([NotNull] XP.AttributeContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerAttribute(context.XsNode);
                return;
            }
            var arguments = _pool.AllocateSeparated<AttributeArgumentSyntax>();
            if (context._Params != null)
            {
                foreach (var paramCtx in context._Params)
                {
                    if (arguments.Count != 0)
                    {
                        arguments.AddSeparator(SyntaxFactory.CommaToken);
                    }
                    arguments.Add(paramCtx.Get<AttributeArgumentSyntax>());
                }
            }
            context.Put(_syntaxFactory.Attribute(
                name: context.Name.Get<NameSyntax>(),
                argumentList: MakeAttributeArgumentList(arguments)));
            _pool.Free(arguments);
        }

        public override void ExitPropertyAttributeParam([NotNull] XP.PropertyAttributeParamContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerAttributeParam(context.XsNode);
                return;
            }
            context.Put(_syntaxFactory.AttributeArgument(
                _syntaxFactory.NameEquals(context.Name.Get<IdentifierNameSyntax>(),
                    SyntaxFactory.EqualsToken),
                null, // TODO: (grammar) name: attr arg syntax?
                context.Expr.Get<ExpressionSyntax>()));
        }

        public override void ExitExprAttributeParam([NotNull] XP.ExprAttributeParamContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerAttributeParam(context.XsNode);
                return;
            }
            context.Put(_syntaxFactory.AttributeArgument(null, null, context.Expr.Get<ExpressionSyntax>()));
        }

        public override void ExitGlobalAttributes([NotNull] XP.GlobalAttributesContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerGlobalAttributes(context.XsNode);
                return;
            }
            var attributes = _pool.AllocateSeparated<AttributeSyntax>();
            // process wild cards in the AssemblyVersionAttribute, AssemblyFileVersionAttribute and AssemblyInformationalVersionAttribute
            // [assembly: AssemblyVersionAttribute("1.0.*")]
            // [assembly: AssemblyFileVersionAttribute("1.0.*")]
            // [assembly: AssemblyInformationalVersionAttribute("1.0.*")]
            foreach (var attrCtx in context._Attributes)
            {
                if (attributes.Count > 0)
                {
                    attributes.AddSeparator(SyntaxFactory.CommaToken);
                }
                // we have this code here because roslyn does not allow '*' in file version and informational version
                // vulcan did. We are compatible here with Vulcan.
                // we leave the handling of '*' inside AssemblyVersion to the roslyn code
                // if the version does not have a '*' character then we use the string that was passed by the user.
                // this also allows for non numeric versions for InformationalVersion
                if (context.Target.Token.Text.Equals("assembly", StringComparison.CurrentCultureIgnoreCase))
                {
                    ExpandVersionWildcard(attrCtx, attrCtx.Name.GetText(), attrCtx._Params.Count, attrCtx._Params.Count > 0 ? attrCtx._Params[0].Start : null);
                }
                attributes.Add(attrCtx.Get<AttributeSyntax>());
            }
            context.Put(MakeAttributeList(
                context.Target.Get<AttributeTargetSpecifierSyntax>(),
                attributes));
            _pool.Free(attributes);
        }

        /// <summary>
        /// An assembly attribute AssemblyFileVersion or AssemblyInformationalVersion whose only argument is a string with '*':
        /// the version with the wildcard expanded replaces the argument (<paramref name="firstParamToken"/> is the first token of
        /// the first argument, <paramref name="name"/> the attribute name as written).
        /// </summary>
        private void ExpandVersionWildcard(IXParseTree attrCtx, string name, int paramCount, IToken firstParamToken)
        {
            string[] names = {  "AssemblyFileVersionAttribute","AssemblyFileVersion",
                                "AssemblyInformationalVersionAttribute","AssemblyInformationalVersion"};

            string sSRef = "System.Reflection.";
            foreach (var n in names)
            {
                if (XSharpString.Equals(name, n) ||
                    XSharpString.Equals(name, sSRef + n))
                {
                    // check to see if the attribute has a wild card
                    if (paramCount == 1 && firstParamToken.Type == XP.STRING_CONST && firstParamToken.Text.IndexOf('*') > 0)
                    {
                        string version = firstParamToken.Text;
                        if (version.StartsWith("\"") && version.EndsWith("\""))
                            version = version.Substring(1, version.Length - 2);
                        System.Version vers;
                        if (VersionHelper.TryParseAssemblyVersion(version, allowWildcard: true, version: out vers))
                        {
                            var arguments = _pool.AllocateSeparated<AttributeArgumentSyntax>();
                            var newarg = _syntaxFactory.AttributeArgument(null, null, GenerateLiteral(vers.ToString()));
                            arguments.Add(newarg);

                            attrCtx.Put(_syntaxFactory.Attribute(attrCtx.Get<AttributeSyntax>().Name,
                                MakeAttributeArgumentList(arguments)));
                            _pool.Free(arguments);
                        }
                        if (_options.CommandLineArguments.CompilationOptions.Deterministic)
                        {
                            var node = attrCtx.CsNode as AttributeSyntax;
                            node = node.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_InvalidVersionFormatDeterministic));
                            attrCtx.Put(node);
                        }
                    }
                    break;
                }
            }
        }

        public override void ExitGlobalAttributeTarget([NotNull] XP.GlobalAttributeTargetContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerGlobalAttributeTarget(context.XsNode);
                return;
            }
            PutGlobalAttributeTarget(context, context.Token);
        }

        private void PutGlobalAttributeTarget(IXParseTree context, IToken token)
        {
            var text = token.Text.ToLowerInvariant();
            if (text != "assembly" && text != "module")
            {
                ParseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_UnexpectedToken, token.Text));
            }
            else
            {
                context.Put(_syntaxFactory.AttributeTargetSpecifier(
                    SyntaxFactory.Identifier(text),
                    SyntaxFactory.ColonToken));
            }
        }

        #endregion

        #region Local Functions
        public override void EnterLocalfuncproc([NotNull] XP.LocalfuncprocContext context)
        {
            var keyword = context.XsOrigin != null ? LocalfuncprocKeyword(context.XsOrigin) : context.T.Token;
            if (keyword.Type == XP.PROCEDURE)
            {
                context.Data.MustBeVoid = true;
            }
        }

        public override void ExitLocalfuncproc([NotNull] XP.LocalfuncprocContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerLocalfuncproc(context.XsNode);
                return;
            }
            PutLocalfuncproc(context, MemberParts.Of(context));
        }

        /// <summary>The local function statement of a local function or procedure from its parts (<see cref="MemberParts"/>).</summary>
        private void PutLocalfuncproc(XP.LocalfuncprocContext context, MemberParts parts)
        {
            context.SetSequencePoint(parts.Keyword, parts.End.Stop);
            var isprocedure = parts.Keyword.Type == XP.PROCEDURE;
            SyntaxListBuilder modifiers = _pool.Allocate();
            modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.PrivateKeyword));
            if (parts.Modifiers != null)
            {
                var list = parts.Modifiers.GetList<SyntaxToken>();
                modifiers.AddRange(list);
            }
            var mods = modifiers.ToList();
            var parameters = getParameters(parts.ParamList);
            var nobody = parts.ExpressionBody != null;
            var body = nobody ? null : processEntityBody(context);
            var expressionBody = GetExpressionBody(parts.ExpressionBody);
            var returntype = isprocedure ? VoidType : parts.ReturnType.Get<TypeSyntax>();
            returntype.XCanBeVoStruct = true;
            var id = parts.Id.Get<SyntaxToken>();
            SyntaxList<AttributeListSyntax> attributes = default;
            ImplementClipperAndPSZ(context, ref attributes, ref parameters, ref body, ref returntype);
            if (!isprocedure)
            {
                body = AddMissingReturnStatement(body, parts.StmtBlk, returntype);
            }
            var localfuncdecl = _syntaxFactory.LocalFunctionStatement(
                attributeLists: default,
                modifiers: mods,
                returnType: returntype,
                identifier: id,
                typeParameterList: getTypeParameters(parts.TypeParameters),
                parameterList: parameters,
                constraintClauses: getTypeConstraints(parts.Constraints),
                body: body,
                expressionBody: expressionBody,
                semicolonToken: SyntaxFactory.SemicolonToken);
            context.Put(localfuncdecl);
        }

        // This is actually a statement rule but it logically belongs to the local functions
        public override void ExitLocalFunctionStmt([NotNull] XP.LocalFunctionStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerLocalFunctionStmt(context.XsNode);
                return;
            }
            context.Put(context.Decl.Get<StatementSyntax>());
        }

        #endregion
        #region Parameters
        private static ParameterListSyntax _emptyParameterList = null;
        protected ParameterListSyntax EmptyParameterList()
        {
            if (_emptyParameterList == null)
            {
                lock (gate)
                {
                    if (_emptyParameterList == null)
                    {

                        _emptyParameterList = _syntaxFactory.ParameterList(
                            openParenToken: SyntaxFactory.OpenParenToken,
                            parameters: default,
                            closeParenToken: SyntaxFactory.CloseParenToken);
                    }
                }
            }
            return _emptyParameterList;
        }

        protected ParameterSyntax MakeParameter(string name, TypeSyntax type, bool byref = false, ExpressionSyntax defaultExpression = null)
        {
            SyntaxList<SyntaxToken> modifiers = default;
            if (byref)
                modifiers = TokenList(SyntaxKind.RefKeyword);
            EqualsValueClauseSyntax eqv = null;
            if (defaultExpression != null)
            {
                eqv = _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, defaultExpression);
            }
            var parsyntax = _syntaxFactory.Parameter(
                 default, modifiers, type, SyntaxFactory.MakeIdentifier(name), eqv);
            return parsyntax;
        }

        protected ParameterListSyntax MakeParameterList(IList<ParameterSyntax> parameters)
        {
            if (parameters == null || parameters.Count == 0)
                return EmptyParameterList();
            var result = _syntaxFactory.ParameterList(
                SyntaxFactory.OpenParenToken,
                MakeSeparatedList(parameters.ToArray()),
                SyntaxFactory.CloseParenToken);
            return result;
        }

        public override void EnterParameterList([NotNull] XP.ParameterListContext context)
        {
            int count = context.XsOrigin != null ? ParameterCount(context.XsOrigin) : context._Params?.Count ?? 0;
            if (count > 0 && CurrentMember != null)
            {
                CurrentMember.Data.HasFormalParameters = true;
            }
        }
        public override void ExitParameterList([NotNull] XP.ParameterListContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerParameterList(context.XsNode);
                return;
            }
            var @params = _pool.AllocateSeparated<ParameterSyntax>();
            foreach (var paramCtx in context._Params)
            {
                var paramNode = paramCtx.Get<ParameterSyntax>();
                bool isClipper = CurrentMember?.Data.HasClipperCallingConvention ?? false;
                bool isProperty = CurrentMember?.Data.IsProperty ?? false;
                if (paramCtx.Type == null && paramCtx.Ellipsis == null &&
                    !isClipper && !isProperty)
                {
                    var parType = "USUAL";
                    var dt = _getNextParameterDataType(paramCtx);
                    if (dt != null)
                    {
                        parType = dt.GetText();
                        var type = dt.Get<TypeSyntax>();
                        paramNode = paramNode.Update(paramNode.AttributeLists, paramNode.Modifiers, type, paramNode.Identifier, paramNode.Default);
                    }
                    var callconv = "strict";
                    if (CurrentMember is XP.IMemberWithCC mcc && mcc.CC != null)
                    {
                        callconv = mcc.CC.GetText();
                    }
                    _parseErrors.Add(new ParseErrorData(paramCtx, ErrorCode.WRN_ParameterMustBeTyped, paramCtx.Id.GetText(), callconv, parType));
                }

                if (@params.Count > 0)
                    @params.AddSeparator(SyntaxFactory.CommaToken);

                @params.Add(paramNode);
            }
            context.Put(_syntaxFactory.ParameterList(
                SyntaxFactory.OpenParenToken,
                @params,
                SyntaxFactory.CloseParenToken));
            _pool.Free(@params);
        }

        protected XP.DatatypeContext _getNextParameterDataType([NotNull] XP.ParameterContext context)
        {
            var list = (XP.ParameterListContext)context.Parent;
            bool found = false;
            foreach (var param in list._Params)
            {
                if (found && param.Type != null)
                {
                    return param.Type;
                }
                if (param == context)
                {
                    found = true;
                }
            }
            return null;
        }
        /// <summary>The type of a parameter (its context or side object) from its data type, null without one.</summary>
        protected virtual TypeSyntax _getParameterType(IXParseTree datatype, IXLowerNode parameter)
        {
            TypeSyntax type = datatype?.Get<TypeSyntax>();
            if (type == null)
            {
                type = _getMissingType();
            }
            return type;
        }

        public override void EnterParameter([NotNull] XP.ParameterContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerEnterParameter(context.XsNode);
                return;
            }
            if (context.Self == null && context.Modifiers != null &&
                context.Parent is XP.ParameterListContext list && list._Params.Count > 0 && list._Params[0] == context)
            {
                SetExtensionSelf(context);
            }
        }

        /// <summary>
        /// The first parameter, typed and without SELF, of a method with [Extension] gets SELF. The attributes of the method are
        /// already transformed here; ExitMethod removes the attribute.
        /// </summary>
        private void SetExtensionSelf(XP.ParameterContext context)
        {
            if (context.Parent is XP.ParameterListContext list &&
                list.Parent?.Parent is XP.MethodContext method && method.ParamList == list && !method.Data.IsProperty &&
                method.Attributes != null && hasAttribute(getAttributes(method.Attributes), "Extension"))
            {
                context.ExtensionSelf = new XSharpToken(XSharpLexer.SELF, "SELF");
            }
        }

        public override void ExitParameter([NotNull] XP.ParameterContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerParameter(context.XsNode);
                return;
            }
            bool hasParamArrayAttribute = false;
            var attributeList = getAttributes(context.Attributes);

            if (hasAttribute(attributeList, "ParamArray"))
            {
                hasParamArrayAttribute = true;
                removeAttribute(context.Attributes, "ParamArray");
                attributeList = getAttributes(context.Attributes);
                // any AS, IS, REF or OUT becomes PARAMS, CONST stays (see ParameterModifierTokens)
                context.Modifiers.IsParams = true;
                PutParameterModifiers(context.Modifiers, ParameterModifierTokens(context.Modifiers));
            }

            if (context.Ellipsis != null)
            {
                context.Put(_syntaxFactory.Parameter(
                    attributeLists: default,
                    modifiers: default,
                    type: null,
                    identifier: context.Ellipsis.SyntaxLiteralValue(_options), null));
                return;
            }
            TypeSyntax type = _getParameterType(context.Type, context);
            type.XCanBeVoStruct = true;
            if (context.Modifiers != null && context.Modifiers._Tokens != null)
            {
                foreach (var token in ParameterModifierTokens(context.Modifiers))
                {
                    if (token.Type == XP.IS)
                    {
                        type.XVoIsDecl = true;
                        break;
                    }
                }
            }

            var par = _syntaxFactory.Parameter(
                attributeLists: attributeList,
                modifiers: context.Modifiers?.GetList<SyntaxToken>() ?? default,
                type: type,
                identifier: context.Id.Get<SyntaxToken>(),
                @default: context.Default == null ? null : _syntaxFactory.EqualsValueClause(
                    SyntaxFactory.EqualsToken,
                    context.Default.Get<ExpressionSyntax>()));

            if (hasParamArrayAttribute)
            {
                par = par.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ExplicitParamArrayOrCollection));
            }
            context.Put(par);
        }

        #endregion

        #region Modifiers

        protected void HandleDefaultTypeModifiers(XSharpParserRuleContext context, IList<IToken> tokens, bool fixDefault = false)
        {
            SyntaxListBuilder modifiers = _pool.Allocate();
            AddUniqueModifiers(modifiers, tokens, fixDefault, false);
            context.PutList(modifiers.ToList<SyntaxToken>());
            _pool.Free(modifiers);
        }

        private static void AddUniqueModifiers(SyntaxListBuilder modifiers, IList<IToken> tokens, bool fixDefault, bool isInInterface)
        {
            foreach (var m in tokens)
            {
                var kw = m.SyntaxKeyword();
                if (isInInterface)
                {
                    if (kw.Kind != SyntaxKind.PublicKeyword)
                        modifiers.AddCheckUnique(kw);
                }
                else
                    modifiers.AddCheckUnique(kw);
                if (kw.Kind == SyntaxKind.FileKeyword)
                    fixDefault = false;
            }
            if (fixDefault)
            {
                modifiers.FixDefaultVisibility();
            }
        }
        public override void ExitAccessorModifiers([NotNull] XP.AccessorModifiersContext context)
        {
            SyntaxListBuilder modifiers = _pool.Allocate();
            bool isInInterface = context.isInInterface();
            AddUniqueModifiers(modifiers, context.XsOrigin != null ? ModifierTokens(context.XsOrigin) : context._Tokens, false, isInInterface);
            context.PutList(modifiers.ToList<SyntaxToken>());
            _pool.Free(modifiers);
        }
        public override void ExitClassModifiers([NotNull] XP.ClassModifiersContext context)
        {
            HandleDefaultTypeModifiers(context, context.XsOrigin != null ? ModifierTokens(context.XsOrigin) : context._Tokens, true);
        }
        public override void ExitClassvarModifiers([NotNull] XP.ClassvarModifiersContext context)
        {
            SyntaxListBuilder modifiers = _pool.Allocate();
            bool isInstance = false;
            foreach (var m in context.XsOrigin != null ? ModifierTokens(context.XsOrigin) : context._Tokens)
            {
                modifiers.AddCheckUnique(m.SyntaxKeyword());
                if (m.Type == XP.FIXED && context._FIXED == null)
                    context._FIXED = m;
                if (m.Type == XP.INSTANCE)
                    isInstance = true;
            }
            modifiers.FixDefaultVisibility(isInstance);
            context.PutList(modifiers.ToList<SyntaxToken>());
            _pool.Free(modifiers);
        }

        public override void ExitConstructorModifiers([NotNull] XP.ConstructorModifiersContext context)
        {
            SyntaxListBuilder modifiers = _pool.Allocate();
            AddUniqueModifiers(modifiers, context.XsOrigin != null ? ModifierTokens(context.XsOrigin) : context._Tokens, false, false);
            if (!modifiers.Any((int)SyntaxKind.StaticKeyword))
                modifiers.FixDefaultVisibility();
            context.PutList(modifiers.ToList<SyntaxToken>());
            _pool.Free(modifiers);
        }

        public override void ExitDestructorModifiers([NotNull] XP.DestructorModifiersContext context)
        {
            HandleDefaultTypeModifiers(context, context.XsOrigin != null ? ModifierTokens(context.XsOrigin) : context._Tokens, true);
        }
        public override void ExitFuncprocModifiers([NotNull] XP.FuncprocModifiersContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerFuncprocModifiers(context.XsNode);
                return;
            }
            PutFuncprocModifiers(context, context._Tokens);
        }

        /// <summary>The C# modifiers of a function, procedure, DEFINE, GLOBAL or DLL declaration from its modifier tokens.</summary>
        private void PutFuncprocModifiers(XP.FuncprocModifiersContext context, IList<IToken> tokens)
        {
            SyntaxListBuilder modifiers = _pool.Allocate();
            AddUniqueModifiers(modifiers, tokens, false, false);
            if (context.ExternToken != null)
            {
                AddUniqueModifiers(modifiers, new[] { context.ExternToken }, false, false);
            }
            // STATIC FUNCTION is implemented as INTERNAL and will be moved to a special class
            if (modifiers.Any((int)SyntaxKind.StaticKeyword))
            {
                // in this context static has to do with visibility
                modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.InternalKeyword));
                context.IsStaticVisible = true;
            }
            else
            {
                // in this context static means that .Net static = class method as opposed to instance method
                context.IsStaticVisible = false;
                modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.StaticKeyword));
                modifiers.FixDefaultVisibility();
            }
            context.PutList(modifiers.ToList<SyntaxToken>());
            _pool.Free(modifiers);
        }

        public override void ExitLocalfuncprocModifiers([NotNull] XP.LocalfuncprocModifiersContext context)
        {
            if (context.XsOrigin != null)
            {
                PutLocalfuncprocModifiers(context, ModifierTokens(context.XsOrigin));
                return;
            }
            PutLocalfuncprocModifiers(context, context._Tokens);
        }

        private void PutLocalfuncprocModifiers(XP.LocalfuncprocModifiersContext context, IList<IToken> tokens)
        {
            SyntaxListBuilder modifiers = _pool.Allocate();
            AddUniqueModifiers(modifiers, tokens, false, false);
            context.PutList(modifiers.ToList<SyntaxToken>());
            _pool.Free(modifiers);
        }
        public override void ExitMemberModifiers([NotNull] XP.MemberModifiersContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerMemberModifiers(context.XsNode);
                return;
            }
            bool genericParent = false;
            // Membermodifiers are used for Methods and Properties
            if (context.Parent is XP.MethodContext mc)
            {
                genericParent = mc.TypeParameters != null || mc._ConstraintsClauses.Count > 0;
            }
            PutMemberModifiers(context, context._Tokens, genericParent, context.isInInterface(), context.isInStructure());
        }

        /// <summary>The modifiers of a method or property; a generic method is not made virtual or override.</summary>
        private void PutMemberModifiers(IXLowerNode context, IList<IToken> tokens, bool genericParent, bool isInInterface, bool isInStructure)
        {
            SyntaxListBuilder modifiers = _pool.Allocate();
            AddUniqueModifiers(modifiers, tokens, false, isInInterface);
            if (!isInInterface)
            {
                bool enforceOverride = HasOptionAt(CompilerOption.EnforceOverride, context);

                modifiers.FixDefaultVisibility();
                if (!genericParent)
                {
                    if (HasOptionAt(CompilerOption.VirtualInstanceMethods, context) && !isInStructure)
                    {
                        modifiers.FixVirtual(enforceOverride);
                    }
                    else
                    {
                        modifiers.FixOverride(enforceOverride);
                    }
                }
            }
            context.PutList(modifiers.ToList<SyntaxToken>());
            _pool.Free(modifiers);
        }

        public override void ExitOperatorModifiers([NotNull] XP.OperatorModifiersContext context)
        {
            SyntaxListBuilder modifiers = _pool.Allocate();
            AddUniqueModifiers(modifiers, context.XsOrigin != null ? ModifierTokens(context.XsOrigin) : context._Tokens, false, false);
            if (!modifiers.Any((int)SyntaxKind.StaticKeyword))
                modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.StaticKeyword));
            modifiers.FixDefaultVisibility();
            context.PutList(modifiers.ToList<SyntaxToken>());
            _pool.Free(modifiers);
        }

        private static readonly XSharpToken s_paramsToken = new XSharpToken(XP.PARAMS, "PARAMS");
        private static readonly XSharpToken s_internalToken = new XSharpToken(XSharpLexer.INTERNAL, "INTERNAL");

        /// <summary>
        /// The modifier tokens of a parameter: the source tokens, then SELF (from the source or added for [Extension]). With
        /// [ParamArray] every token except CONST reads as PARAMS. The source tokens are not changed.
        /// Without <paramref name="withExtensionSelf"/> only a SELF from the source is included (for __SIG__, which is
        /// expanded inside the method body, before the [Extension] attribute was handled).
        /// </summary>
        protected static List<IToken> ParameterModifierTokens(XP.ParameterDeclModsContext context, bool withExtensionSelf = true)
        {
            var par = context.Parent as XP.ParameterContext;
            return ParameterModifierTokens(context._Tokens, withExtensionSelf ? par?.SelfToken : par?.Self, context.IsParams);
        }

        /// <summary>The modifier tokens of a parameter from its source tokens and its SELF (see above).</summary>
        private static List<IToken> ParameterModifierTokens(IEnumerable<IToken> source, IToken self, bool isParams)
        {
            var tokens = new List<IToken>(source);
            if (self != null)
            {
                tokens.Add(self);
            }
            if (isParams)
            {
                for (int i = 0; i < tokens.Count; i++)
                {
                    if (tokens[i].Type != XP.CONST)
                    {
                        tokens[i] = s_paramsToken;
                    }
                }
            }
            return tokens;
        }

        public override void ExitParameterDeclMods([NotNull] XP.ParameterDeclModsContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerParameterDeclMods(context.XsNode);
                return;
            }
            PutParameterModifiers(context, ParameterModifierTokens(context));
        }

        /// <summary>
        /// The C# modifiers of a parameter from its modifier tokens. Also called again when [ParamArray] turns them into PARAMS.
        /// </summary>
        private void PutParameterModifiers(IXParseTree context, List<IToken> tokens)
        {
            SyntaxListBuilder modifiers = _pool.Allocate();
            foreach (var m in tokens)
            {
                if (m.Type != XP.AS && m.Type != XP.IS)
                    modifiers.AddCheckUnique(m.SyntaxKeyword());
            }
            //modifiers.FixDefaultVisibility();
            context.PutList(modifiers.ToList<SyntaxToken>());
            _pool.Free(modifiers);
        }

        public override void ExitVotypeModifiers([NotNull] XP.VotypeModifiersContext context)
        {
            // STATIC VOSTRUCT/UNION is INTERNAL; the source tokens stay
            IList<IToken> tokens = context.XsOrigin != null ? ModifierTokens(context.XsOrigin) : context._Tokens;
            if (tokens != null)
            {
                tokens = tokens.Select(t => t.Type == XSharpLexer.STATIC ? s_internalToken : t).ToList();
            }

            HandleDefaultTypeModifiers(context, tokens, true);
        }

        SyntaxList<SyntaxToken> GetFuncProcModifiers(IXParseTree context, bool isExtern, bool isInInterface)
        {
            if (isExtern)
                return context?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility(isInInterface, SyntaxKind.StaticKeyword, SyntaxKind.ExternKeyword);
            else
                return context?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility(isInInterface, SyntaxKind.StaticKeyword);

        }

        #endregion
        #region Functions and Procedures

        /// <summary>
        /// The parts of a function, procedure or local function that its transformation reads: from the context's fields
        /// (<see cref="Of(XP.FuncprocContext)"/>) or from the declaration node of the new tree (XsOrigin). Both give the same
        /// child contexts, whose results the C# declaration is built from.
        /// </summary>
        protected sealed class MemberParts
        {
            /// <summary>The declaration's keyword: FUNCTION, PROCEDURE, METHOD, ACCESS, ASSIGN, CONSTRUCTOR or DESTRUCTOR.</summary>
            internal IToken Keyword;
            internal IToken InitExit;
            internal IXParseTree Attributes;
            internal IXParseTree Modifiers;
            internal IXParseTree Id;
            internal string Name;
            internal IXParseTree TypeParameters;
            internal IXParseTree ParamList;
            /// <summary>The number of parameters (0 without a parameter list).</summary>
            internal int ParamCount;
            internal IXParseTree ReturnType;
            internal string ReturnTypeText;
            internal IEnumerable<IXParseTree> Constraints;
            internal IXParseTree CC;
            internal IXParseTree ExpressionBody;
            internal IXLowerNode End;
            internal IXLowerNode StmtBlk;
            /// <summary>The number of statements of the statement block (without a constructor's chain call).</summary>
            internal int StatementCount;
            /// <summary>The source modifier tokens of a method, null without modifiers.</summary>
            internal IList<IToken> ModifierTokens;
            internal IXParseTree ExplicitIface;
            internal IXParseTree ClassId;
            internal string ClassName;
            /// <summary>The chain call (SUPER(...) / SELF(...)) of a constructor and its argument list.</summary>
            internal IXLowerNode Chain;
            internal IXParseTree ChainArgList;
            /// <summary>The first parameter of a method, null without parameters.</summary>
            internal IXParseTree FirstParam;
            /// <summary>The SELF written before the first parameter's name.</summary>
            internal IToken FirstParamSelf;
            /// <summary>The SELF the first parameter got for [Extension] (in EnterParameter), null without one.</summary>
            internal IToken FirstParamExtensionSelf;
            /// <summary>The first parameter's modifiers include SELF, written or given by [Extension].</summary>
            internal bool FirstParamSelfModifier;

            internal static MemberParts Of(XP.FuncprocContext context)
            {
                var parts = new MemberParts
                {
                    Keyword = context.T?.Token,
                    InitExit = context.InitExit,
                    Attributes = context.Attributes,
                    Modifiers = context.Modifiers,
                    End = context.end,
                    StmtBlk = context.StmtBlk,
                    StatementCount = context.StmtBlk?._Stmts?.Count ?? 0,
                };
                return parts.WithSignature(context.Sig);
            }

            internal static MemberParts Of(XP.LocalfuncprocContext context)
            {
                var parts = new MemberParts
                {
                    Keyword = context.T?.Token,
                    Modifiers = context.Modifiers,
                    End = context.end,
                    StmtBlk = context.StmtBlk,
                    StatementCount = context.StmtBlk?._Stmts?.Count ?? 0,
                };
                return parts.WithSignature(context.Sig);
            }

            internal static MemberParts Of(XP.MethodContext context)
            {
                var parts = new MemberParts
                {
                    Keyword = context.T.Token,
                    Attributes = context.Attributes,
                    Modifiers = context.Modifiers,
                    ModifierTokens = context.Modifiers?._Tokens,
                    ExplicitIface = context.ExplicitIface,
                    ClassId = context.ClassId,
                    ClassName = context.ClassId?.GetText(),
                    End = context.end,
                    StmtBlk = context.StmtBlk,
                    StatementCount = context.StmtBlk?._Stmts?.Count ?? 0,
                };
                if (context.ParamList?._Params.Count > 0)
                {
                    var par = context.ParamList._Params[0];
                    parts.FirstParam = par;
                    parts.FirstParamSelf = par.Self;
                    parts.FirstParamExtensionSelf = par.ExtensionSelf;
                    parts.FirstParamSelfModifier = par.Modifiers != null && ParameterModifierTokens(par.Modifiers).Any(t => t.Type == XSharpParser.SELF);
                }
                return parts.WithSignature(context.Sig);
            }

            internal static MemberParts Of(XP.FoxmethodContext context)
            {
                var parts = new MemberParts
                {
                    Keyword = context.T.Token,
                    Attributes = context.Attributes,
                    Modifiers = context.Modifiers,
                    ModifierTokens = context.Modifiers?._Tokens,
                    End = context.end,
                    StmtBlk = context.StmtBlk,
                    StatementCount = context.StmtBlk?._Stmts?.Count ?? 0,
                };
                return parts.WithSignature(context.Sig);
            }

            internal static MemberParts Of(XP.XppmethodContext context)
            {
                var parts = new MemberParts
                {
                    Keyword = context.M,
                    Attributes = context.Attributes,
                    Modifiers = context.Modifiers,
                    ModifierTokens = context.Modifiers?._Tokens,
                    End = context.end,
                    StmtBlk = context.StmtBlk,
                    StatementCount = context.StmtBlk?._Stmts?.Count ?? 0,
                    ClassId = context.ClassId,
                };
                return parts.WithSignature(context.Sig);
            }

            internal static MemberParts Of(XP.XppinlineMethodContext context)
            {
                var parts = new MemberParts
                {
                    Keyword = context.I,
                    Attributes = context.Attributes,
                    Modifiers = context.Modifiers,
                    ModifierTokens = context.Modifiers?._Tokens,
                    End = context.end,
                    StmtBlk = context.StmtBlk,
                    StatementCount = context.StmtBlk?._Stmts?.Count ?? 0,
                };
                return parts.WithSignature(context.Sig);
            }

            internal static MemberParts Of(XP.ConstructorContext context) => new MemberParts
            {
                Keyword = context.c1,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                ParamList = context.ParamList,
                CC = context.CallingConvention,
                ClassId = context.ClassId,
                ExpressionBody = context.ExpressionBody,
                End = context.end,
                Chain = context.Chain,
                ChainArgList = context.Chain?.ArgList,
                StmtBlk = context.StmtBlk,
                StatementCount = context.StmtBlk?._Stmts?.Count ?? 0,
            };

            internal static MemberParts Of(XP.DestructorContext context) => new MemberParts
            {
                Keyword = context.d1,
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                ClassId = context.ClassId,
                ExpressionBody = context.ExpressionBody,
                End = context.end,
                StmtBlk = context.StmtBlk,
                StatementCount = context.StmtBlk?._Stmts?.Count ?? 0,
            };

            private MemberParts WithSignature(XP.SignatureContext sig)
            {
                Id = sig.Id;
                Name = sig.Id.GetText();
                TypeParameters = sig.TypeParameters;
                ParamList = sig.ParamList;
                ParamCount = sig.ParamList?._Params.Count ?? 0;
                ReturnType = sig.Type;
                ReturnTypeText = sig.Type?.GetText();
                Constraints = sig._ConstraintsClauses;
                CC = sig.CallingConvention;
                ExpressionBody = sig.ExpressionBody;
                return this;
            }
        }
        public override void EnterFuncproc([NotNull] XP.FuncprocContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerEnterFuncproc(context.XsNode);
                return;
            }
            SetFuncprocData(context, context.T.Token, context.Id.GetText(), context.ReturnType);
        }

        /// <summary>What the body of a function or procedure must return, and whether it is the entry point.</summary>
        private void SetFuncprocData(XP.FuncprocContext context, IToken keyword, string name, IXParseTree returnType)
        {
            if (keyword.Type == XP.PROCEDURE)
            {
                context.Data.MustBeVoid = _options.Dialect != XSharpDialect.FoxPro;
            }
            context.Data.IsEntryPoint = XSharpString.Equals(name, _entryPoint)
                    && _options.CommandLineArguments.CompilationOptions.OutputKind.IsApplication();
            if (context.Data.IsEntryPoint && returnType == null)
            {
                context.Data.MustBeVoid = true;
            }
        }

        private void handleInitExit([NotNull] XP.FuncprocContext context, IToken initExit, string name)
        {
            if (initExit != null)
            {
                int level = 0;
                switch (initExit.Type)
                {
                    case XP.INIT:
                    case XP.INIT1:
                        level = 1;
                        break;
                    case XP.INIT2:
                        level = 2;
                        break;
                    case XP.INIT3:
                        level = 3;
                        break;
                    case XP.EXIT:
                        level = -1;
                        break;
                }
                GlobalEntities.InitProcedures.Add(new Tuple<int, string>(level, name));
                context.Data.IsInitProcedure = true;
                context.Data.HasClipperCallingConvention = false;
            }
        }

        protected virtual ArrowExpressionClauseSyntax GetExpressionBody(IXParseTree context)
        {
            ArrowExpressionClauseSyntax expressionBody = null;
            if (context != null)
            {
                expressionBody = _syntaxFactory.ArrowExpressionClause(
                    SyntaxFactory.MakeToken(SyntaxKind.EqualsGreaterThanToken),
                    context.Get<ExpressionSyntax>());
            }
            return expressionBody;
        }

        public override void ExitFuncproc([NotNull] XP.FuncprocContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerFuncproc(context.XsNode);
                return;
            }
            PutFuncproc(context, MemberParts.Of(context));
        }

        /// <summary>The method declaration of a function or procedure from its parts (<see cref="MemberParts"/>).</summary>
        private void PutFuncproc(XP.FuncprocContext context, MemberParts parts)
        {
            if (parts.Keyword != null && parts.End != null)
            {
                context.SetSequencePoint(parts.Keyword, parts.End.Stop);
            }
            // FUNCTION and PROCEDURE for FoxPro are implemented in the foxmethod Rule, so FUNCTION is never inside an interface

            var isprocedure = parts.Keyword.Type == XP.PROCEDURE;
            if (isprocedure)
            {
                handleInitExit(context, parts.InitExit, parts.Name);
            }

            var isInInterface = false;
            var attributes = getAttributes(parts.Attributes);
            bool isextern = hasDllImport(attributes);
            var modifiers = GetFuncProcModifiers(parts.Modifiers, isextern, isInInterface);
            if (!isextern)
            {
                isextern = modifiers.Any((int)SyntaxKind.ExternKeyword);
            }
            var hasnobody = (isInInterface || isextern || parts.ExpressionBody != null);
            var parameters = getParameters(parts.ParamList);
            if (isextern)
            {
                parameters = UpdateVODLLParameters(parameters);
            }
            var body = hasnobody ? null : processEntityBody(context);
            var expressionBody = GetExpressionBody(parts.ExpressionBody);
            var returntype = getReturnType(context);
            if (isprocedure)
            {
                if (_options.Dialect != XSharpDialect.FoxPro)
                {
                    if (parts.ReturnType != null && parts.ReturnTypeText.ToLowerInvariant() != "void")
                    {
                        returntype = NotInDialect(returntype, "Procedure with non VOID return type");
                    }
                    else if (context.Data.HasClipperCallingConvention && !context.Data.MustBeVoid)
                    {
                        returntype = DefaultType();
                    }
                    else
                    {
                        returntype = VoidType;
                    }
                }
                else if (context.Data.IsEntryPoint)
                {
                    returntype = VoidType;
                }
            }

            returntype.XCanBeVoStruct = true;
            var id = parts.Id.Get<SyntaxToken>();

            if (!hasnobody)
            {
                ImplementClipperAndPSZ(context, ref attributes, ref parameters, ref body, ref returntype);
                // Functions and FoxPro procedures must have a return value
                bool addreturn = !isprocedure;
                if (_options.Dialect == XSharpDialect.FoxPro && isprocedure)
                {
                    addreturn = !context.Data.IsEntryPoint;
                }
                if (addreturn)
                {
                    body = AddMissingReturnStatement(body, parts.StmtBlk, returntype);
                }
                // Special Handling of EntryPoint
                if (context.Data.IsEntryPoint)
                {
                    body = GenerateEntryPoint(modifiers, context, body, attributes, parameters);
                }
            }
            context.Put(_syntaxFactory.MethodDeclaration(
                attributeLists: attributes,
                modifiers: modifiers,
                returnType: returntype,
                explicitInterfaceSpecifier: null,
                identifier: id,
                typeParameterList: getTypeParameters(parts.TypeParameters),
                parameterList: parameters,
                constraintClauses: getTypeConstraints(parts.Constraints),
                body: body,
                expressionBody: expressionBody,
                semicolonToken: (body != null) ? null : SyntaxFactory.SemicolonToken));

        }

        public override void ExitCallingconvention([NotNull] XP.CallingconventionContext context)
        {
            // TODO nvk (calling convention is silently ignored for now)
        }

        #endregion

        #region VO Compatible Global types and fields

        /// <summary>The parts of a DEFINE, from the context (ANTLR path) or from the node.</summary>
        protected sealed class DefineParts
        {
            internal IToken D;
            internal IToken End;
            internal IXParseTree Modifiers;
            internal IXParseTree Id;
            internal IXParseTree Expr;
            internal IXParseTree DataType;

            internal static DefineParts Of(XP.VodefineContext context) => new DefineParts
            {
                D = context.D,
                End = context.end,
                Modifiers = context.Modifiers,
                Id = context.Id,
                Expr = context.Expr,
                DataType = context.DataType,
            };
        }

        public override void ExitVodefine([NotNull] XP.VodefineContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerVodefine(context.XsNode);
                return;
            }
            PutVodefine(context, DefineParts.Of(context));
        }

        /// <summary>The C# field of a DEFINE from its parts (<see cref="DefineParts"/>), added to the globals.</summary>
        private void PutVodefine(IXLowerNode context, DefineParts parts)
        {
            context.SetSequencePoint(parts.D, parts.End);
            var variables = _pool.AllocateSeparated<VariableDeclaratorSyntax>();
            var expr = parts.Expr.Get<ExpressionSyntax>();
            variables.Add(GenerateVariable(parts.Id.Get<SyntaxToken>(), MakeChecked(expr, false)));
            var isConst = false;
            // always process the expression to determine if it is a const: the type inference reads the expression contexts
            var exprCtx = (XP.ExpressionContext)parts.Expr.ContextOf();
            var type = GetExpressionType(exprCtx, ref isConst);
            if (parts.DataType != null)
            {
                type = parts.DataType?.Get<TypeSyntax>();
                isConst = false;
            }
            if (type.IsVoidPtr())
            {
                isConst = false;
                if (exprCtx.IsVoCast())
                {
                    var pec = exprCtx as XP.PrimaryExpressionContext;
                    var cast = pec.Expr as XP.VoCastExpressionContext;
                    if (cast.IsPtrCastZero())
					{
                        isConst = true;
					}
                }
            }
            var list = _pool.Allocate();
            SyntaxList<SyntaxToken> modifiers = null;
            if (parts.Modifiers != null)
            {
                // We are not including the "STATIC" modifier here. If there is any diagnostics attached
                // to this modifier, we will attach that to the Const Keyword that we are adding
                // This may happen if we have STATIC STATIC DEFINE Foo := 123 AS LONG
                DiagnosticInfo[] diags = null;
                foreach (var m in parts.Modifiers.GetList<SyntaxToken>())
                {
                    if (m.Kind != SyntaxKind.StaticKeyword)
                        list.Add(m);
                    else if (m.ContainsDiagnostics)
                        diags = m.GetDiagnostics();
                }
                if (isConst)
                {
                    var token = SyntaxFactory.MakeToken(SyntaxKind.ConstKeyword);
                    if (diags != null)
                        token = token.WithAdditionalDiagnostics(diags);
                    list.Add(token);
                }
                else
                {
                    var token = SyntaxFactory.MakeToken(SyntaxKind.ReadOnlyKeyword);
                    if (diags != null)
                        token = token.WithAdditionalDiagnostics(diags);
                    list.Add(token);
                    token = SyntaxFactory.MakeToken(SyntaxKind.StaticKeyword);
                    list.Add(token);
                }
                modifiers = list.ToList<SyntaxToken>();
                _pool.Free(list);
            }
            else
            {
                // Will be a public const
                if (isConst)
                {
                    modifiers = TokenList(SyntaxKind.PublicKeyword, SyntaxKind.ConstKeyword);
                }
                else
                {
                    // public readonly static.
                    // if we are lucky we may change this to a const inside SourceMemberSymbol.cs later if the
                    // initializer expression gets folded to a const
                    // such as in
                    // DEFINE Foo := 0
                    // DEFINE Bar := Foo +1
                    modifiers = TokenList(SyntaxKind.PublicKeyword, SyntaxKind.ReadOnlyKeyword, SyntaxKind.StaticKeyword);
                }
            }
            var field = _syntaxFactory.FieldDeclaration(
                default,
                modifiers,
                _syntaxFactory.VariableDeclaration(type, variables),
                SyntaxFactory.SemicolonToken);
            context.Put(field);
            _pool.Free(variables);
            GlobalEntities.Globals.Add(field);
        }

        public override void EnterVoglobal([NotNull] XP.VoglobalContext context)
        {
            // a classvar is lowered from its context: the type of the next declarator is written to it
            var vars = context.XsOrigin != null ? GlobalVars(context.XsOrigin).Select(v => (XP.ClassvarContext)v.Context).ToList() : context._Vars;
            XP.DatatypeContext t = null;
            for (var i = vars.Count - 1; i >= 0; i--)
            {
                var locCtx = vars[i];
                if (locCtx.DataType != null)
                    t = locCtx.DataType;
                else if (t != null)
                    locCtx.DataType = t;
            }
        }

        /// <summary>The parts of a GLOBAL or STATIC GLOBAL, from the context (ANTLR path) or from the node.</summary>
        protected sealed class GlobalParts
        {
            internal IToken End;
            /// <summary>The STATIC of a global declared without GLOBAL.</summary>
            internal IToken Static;
            internal IXParseTree Modifiers;
            internal IXParseTree Attributes;
            internal IEnumerable<IXParseTree> Vars;

            internal static GlobalParts Of(XP.VoglobalContext context) => new GlobalParts
            {
                End = context.end,
                Static = context.Static,
                Modifiers = context.Modifiers,
                Attributes = context.Attributes,
                Vars = context._Vars,
            };
        }

        public override void ExitVoglobal([NotNull] XP.VoglobalContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerVoglobal(context.XsNode);
                return;
            }
            PutVoglobal(context, GlobalParts.Of(context));
        }

        /// <summary>The C# fields of a GLOBAL from its parts (<see cref="GlobalParts"/>), added to the globals.</summary>
        private void PutVoglobal(IXLowerNode context, GlobalParts parts)
        {
            context.SetSequencePoint(parts.End);
            SyntaxList<SyntaxToken> mods;
            if (parts.Static == null)
            {
                mods = parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility(false, SyntaxKind.StaticKeyword);
            }
            else
            {
                mods = TokenListWithDefaultVisibility(false, SyntaxKind.StaticKeyword, SyntaxKind.InternalKeyword);
            }
            bool isFixed = false;
            var atts = getAttributes(parts.Attributes);
            foreach (var v in parts.Vars)
            {
                // a classvar is lowered from its context (VisitClassvar), with the type EnterVoglobal wrote to it
                var varCtx = (XP.ClassvarContext)v.ContextOf();
                VisitClassvar(varCtx, isFixed);
                var vardecl = varCtx.Get<VariableDeclarationSyntax>();
                var global = _syntaxFactory.FieldDeclaration(
                    attributeLists: atts,
                    modifiers: mods,
                    declaration: vardecl,
                    semicolonToken: SyntaxFactory.SemicolonToken);
                varCtx.Put(global);
                context.Put(global);
                GlobalEntities.Globals.Add(global);
            }
        }

        public override void EnterVodll([NotNull] XP.VodllContext context)
        {
            // No need to set the MustBeVoid flag. _DLL PROCEDURE  has no statement list
            //context.Data.MustBeVoid = context.T.Type == XP.PROCEDURE;
            var modifiers = context.XsOrigin != null ? VodllParts(context.XsOrigin).Modifiers : context.Modifiers;
            if (modifiers != null && _tokenFactory != null)
            {
                // read after the source modifiers in ExitFuncprocModifiers; the source tokens stay
                modifiers.ExternToken = _tokenFactory.Create(XP.EXTERN, "");
            }
        }

        /// <summary>The parts of a _DLL FUNCTION or _DLL PROCEDURE, from the context (ANTLR path) or from the node.</summary>
        internal sealed class DllParts
        {
            internal XP.AttributesContext Attributes;
            internal XP.FuncprocModifiersContext Modifiers;
            /// <summary>FUNCTION or PROCEDURE.</summary>
            internal IToken Keyword;
            internal XP.IdentifierContext Id;
            internal XP.ParameterListContext ParamList;
            /// <summary>The parameters, null without a parameter list.</summary>
            internal IList<XP.ParameterContext> Parameters;
            internal XP.DatatypeContext Type;
            internal XP.DllcallconvContext CallingConvention;
            internal IToken Convention;
            internal IToken Dll;
            internal IToken Extension;
            internal IToken Ordinal;
            internal IToken Entrypoint;
            internal IToken Address;
            internal IToken Number;
            internal IToken CharSet;

            internal static DllParts Of(XP.VodllContext context) => new DllParts
            {
                Attributes = context.Attributes,
                Modifiers = context.Modifiers,
                Keyword = context.T.Token,
                Id = context.Id,
                ParamList = context.ParamList,
                Parameters = context.ParamList?._Params,
                Type = context.Type,
                CallingConvention = context.CallingConvention,
                Convention = context.CallingConvention?.Cc,
                Dll = context.Dll?.Start,
                Extension = context.Extension?.Start,
                Ordinal = context.Ordinal,
                Entrypoint = context.Entrypoint?.Start,
                Address = context.Address,
                Number = context.Number,
                CharSet = context.CharSet,
            };
        }

        internal virtual ParameterListSyntax UpdateVODLLParameters(ParameterListSyntax parameters)
        {
            // real work implemented in the subclass to check for PSZ parameters
            return parameters;
        }

        protected AttributeSyntax _unmanagedCodeAttribute()
        {
            var attrargs = _pool.AllocateSeparated<AttributeArgumentSyntax>();
            var attrib = _syntaxFactory.Attribute(
                                name: GenerateQualifiedName("System.Security.SuppressUnmanagedCodeSecurityAttribute"),
                                argumentList: MakeAttributeArgumentList(attrargs));
            _pool.Free(attrargs);
            return attrib;

        }
        private AttributeSyntax _dllImportAttribute(DllParts parts, ExpressionSyntax dllExpr, ExpressionSyntax entrypointExpr)
        {
            AttributeArgumentSyntax charset;
            SyntaxToken id;
            bool hasPsz = false;
            foreach (var param in parts.Parameters)
            {
                if (param.Type != null && param.Type.Start.Type == XP.PSZ)
                {
                    hasPsz = true;
                    break;
                }
            }
            string cs = null;
            if (parts.CharSet != null)
            {
                // convert to 1 Upper char and lower chars
                cs = parts.CharSet.Text;
                cs = cs.Substring(0, 1).ToUpperInvariant() + cs.Substring(1).ToLowerInvariant();
            }
            else
            {
                cs = hasPsz ? "Ansi" : "Auto";
            }
            switch (cs.ToLower())
            {
                case "auto":
                    id = SyntaxFactory.Identifier("Auto");
                    break;
                case "ansi":
                    id = SyntaxFactory.Identifier("Ansi");
                    break;
                case "unicode":
                    id = SyntaxFactory.Identifier("Unicode");
                    break;
                default:
                    id = SyntaxFactory.Identifier("Auto");
                    break;
            }

            charset = _syntaxFactory.AttributeArgument(GenerateNameEquals("CharSet"), null,
                             MakeSimpleMemberAccess(GenerateQualifiedName(SystemQualifiedNames.CharSet),
                                  _syntaxFactory.IdentifierName(id)));
            var attribs = new List<AttributeArgumentSyntax>() { _syntaxFactory.AttributeArgument(null, null, dllExpr), charset };
            if (entrypointExpr != null)
            {
                attribs.Add(_syntaxFactory.AttributeArgument(GenerateNameEquals("EntryPoint"), null, entrypointExpr));
                attribs.Add(_syntaxFactory.AttributeArgument(GenerateNameEquals("ExactSpelling"), null, GenerateLiteral(true)));
            }
            else
            {
                attribs.Add(_syntaxFactory.AttributeArgument(GenerateNameEquals("ExactSpelling"), null, GenerateLiteral(false)));
            }
            attribs.Add(_syntaxFactory.AttributeArgument(GenerateNameEquals("SetLastError"), null, GenerateLiteral(true)));
            if (parts.CallingConvention != null)
                attribs.Add(parts.CallingConvention.Get<AttributeArgumentSyntax>());
            return _syntaxFactory.Attribute(
                name: GenerateQualifiedName(SystemQualifiedNames.DllImport),
                argumentList: MakeAttributeArgumentList(MakeSeparatedList(attribs.ToArray())));

        }
        public override void ExitVodll([NotNull] XP.VodllContext context)
        {
            PutVodll(context, context.XsOrigin != null ? VodllParts(context.XsOrigin) : DllParts.Of(context));
        }

        /// <summary>The C# extern method of a _DLL declaration from its parts (<see cref="DllParts"/>).</summary>
        private void PutVodll(XP.VodllContext context, DllParts parts)
        {
            // todo: declare and process attributes
            string dllName = parts.Dll.Text;
            if (parts.Extension != null)
            {
                dllName += "." + parts.Extension.Text;
            }
            ExpressionSyntax dllExpr = GenerateLiteral(dllName);
            ExpressionSyntax entrypointExpr;
            string entrypoint;
            entrypoint = parts.Entrypoint.Text;
            if (parts.Entrypoint.Type == XP.STRING_CONST)
            {
                entrypoint = entrypoint.Substring(1, entrypoint.Length - 2);
            }
            // the whole string from entrypointExpr - @int is the entrypoint
            if (parts.Address != null && parts.Number != null)
            {
                entrypoint = entrypoint + parts.Address.Text + parts.Number.Text;
            }
            entrypointExpr = GenerateLiteral(entrypoint);

            var returnType = parts.Type?.Get<TypeSyntax>() ?? (parts.Keyword.Type == XP.FUNCTION ? _getMissingType() : VoidType);
            returnType.XCanBeVoStruct = true;

            var parameters = getParameters(parts.ParamList);
            parameters = UpdateVODLLParameters(parameters);
            var modifiers = parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility(false, SyntaxKind.StaticKeyword, SyntaxKind.ExternKeyword);
            var attributes = MakeSeparatedList(_unmanagedCodeAttribute(),
                                                _dllImportAttribute(parts, dllExpr, entrypointExpr)
                                              );

            var attList = MakeList(MakeAttributeList(target: null, attributes: attributes));

            context.Put(_syntaxFactory.MethodDeclaration(
                attributeLists: attList,
                modifiers: modifiers,
                returnType: returnType,
                explicitInterfaceSpecifier: null,
                identifier: parts.Id.Get<SyntaxToken>(),
                typeParameterList: null,
                parameterList: parameters,
                constraintClauses: default,
                body: null,
                expressionBody: null,
                semicolonToken: SyntaxFactory.SemicolonToken));
        }

        public override void ExitDllcallconv([NotNull] XP.DllcallconvContext context)
        {
            string conv = null;
            switch (context.Cc.Type)
            {
                case XP.CLIPPER:
                case XP.STRICT:
                case XP.ASPEN:
                    conv = SystemQualifiedNames.Cdecl;
                    break;
                case XP.PASCAL:
                case XP.WINCALL:
                case XP.CALLBACK:
                    conv = null; // set no attribute at all.
                    break;
                case XP.THISCALL:
                    conv = SystemQualifiedNames.ThisCall; ;
                    break;
                case XP.FASTCALL:
                    conv = SystemQualifiedNames.Cdecl;
                    break;
            }
            if (!string.IsNullOrEmpty(conv))
            {
                context.Put(_syntaxFactory.AttributeArgument(
                    GenerateNameEquals("CallingConvention"),
                    null,
                    GenerateQualifiedName(conv)));
            }
        }

        protected static bool IsStringType(TypeSyntax type)
        {
            if (type is PredefinedTypeSyntax)
            {
                var pretype = type as PredefinedTypeSyntax;
                switch (pretype.keyword.Kind)
                {
                    case SyntaxKind.StringKeyword:
                        return true;
                    default:
                        return false;
                }
            }
            else
            {
                if (type is QualifiedNameSyntax)
                {
                    var qns = type as QualifiedNameSyntax;
                    // System.Void
                    var sName = qns.ToFullString().Replace(" ", "");
                    if (sName.Equals("System.String", XSharpString.Comparison))
                    {
                        return true;
                    }
                    // global::System.Void
                    if (sName.Equals("global::System.String", XSharpString.Comparison))
                    {
                        return true;
                    }
                }
            }
            return false;
        }
        protected bool isVoidType(TypeSyntax type)
        {
            if (type is PredefinedTypeSyntax)
            {
                var pretype = type as PredefinedTypeSyntax;
                switch (pretype.keyword.Kind)
                {
                    case SyntaxKind.VoidKeyword:
                        return true;
                    default:
                        return false;
                }
            }
            else
            {
                if (type is QualifiedNameSyntax)
                {
                    var qns = type as QualifiedNameSyntax;
                    // System.Void
                    var sName = qns.ToFullString().Replace(" ", "");
                    var v1 = GenerateQualifiedName(SystemQualifiedNames.Void1).ToFullString().Replace(" ", "");
                    var v2 = GenerateQualifiedName(SystemQualifiedNames.Void2).ToFullString().Replace(" ", "");
                    if (sName.Equals(v1, XSharpString.Comparison))
                    {
                        return true;
                    }
                    // global::System.Void
                    if (sName.Equals(v2, XSharpString.Comparison))
                    {
                        return true;
                    }
                }
            }
            return false;
        }
        protected virtual BlockSyntax GenerateEntryPoint(SyntaxList<SyntaxToken> modifiers, [NotNull] XP.IMemberContext context, BlockSyntax body,
                    SyntaxList<AttributeListSyntax> attributeList, ParameterListSyntax parList)
        {
            // In the core dialect GenerateEntryPoint does nothing special
            // In other dialects the body of the start function will be changed
            // and an additional function may be generated
            return body;
        }

        protected static bool hasDllImport(SyntaxList<AttributeListSyntax> attributes)
        {
            if (attributes != null && attributes.Count > 0)
            {
                foreach (AttributeListSyntax al in attributes)
                {
                    var ats = al.Attributes;
                    for (int i = 0; i < ats.Count; i++)
                    {
                        var at = ats[i] as AttributeSyntax;
                        if (at.ToString().Contains("dllimport", StringComparison.OrdinalIgnoreCase))
                        {
                            return true;
                        }
                    }
                }
            }
            return false;
        }

        #endregion
        #region Statements

        #region Declaration Statements

        public override void ExitDeclarationStmt([NotNull] XP.DeclarationStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerDeclarationStmt(context.XsNode);
                return;
            }
            context.PutList(context.Decl.GetList<StatementSyntax>());
        }

        public override void EnterCommonLocalDecl([NotNull] XP.CommonLocalDeclContext context)
        {
            XP.DatatypeContext t = null;
            for (var i = context._LocalVars.Count - 1; i >= 0; i--)
            {
                var locCtx = context._LocalVars[i];
                if (locCtx.DataType != null)
                    t = locCtx.DataType;
                else if (t != null)
                    locCtx.DataType = t;
            }
        }

        public override void ExitCommonLocalDecl([NotNull] XP.CommonLocalDeclContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerCommonLocalDecl(context.XsNode);
                return;
            }
            context.SetSequencePoint();
            foreach (var lvCtx in context._LocalVars)
            {
                lvCtx.SetSequencePoint();
                VisitLocalvar(lvCtx);
            }
            // do not make a block, otherwise locals will be scoped to that block!
            context.PutList(MakeList<StatementSyntax>(context._LocalVars));
        }

        public override void ExitVarLocalDecl([NotNull] XP.VarLocalDeclContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerVarLocalDecl(context.XsNode);
                return;
            }
            context.SetSequencePoint();
            // do not make a block, otherwise locals will be scoped to that block!
            context.PutList(MakeList<StatementSyntax>(context._ImpliedVars));
        }

        public override void ExitVarLocalDesignation([NotNull] XP.VarLocalDesignationContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerVarLocalDesignation(context.XsNode);
                return;
            }
            context.SetSequencePoint();
            var memberinit = _syntaxFactory.AssignmentExpression(
                SyntaxKind.SimpleAssignmentExpression,
                context.Designation.Get<ExpressionSyntax>(),
                SyntaxFactory.EqualsToken,
                context.Expression.Get<ExpressionSyntax>());
            var decl = GenerateExpressionStatement(memberinit, context);
            context.PutList(MakeList<StatementSyntax>(decl));
        }

        public override void ExitTypeLocalDesignation([NotNull] XP.TypeLocalDesignationContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerTypeLocalDesignation(context.XsNode);
                return;
            }
            context.SetSequencePoint();
            var memberinit = _syntaxFactory.AssignmentExpression(
                SyntaxKind.SimpleAssignmentExpression,
                context.DesignationType.Get<ExpressionSyntax>(),
                SyntaxFactory.EqualsToken,
                context.Expression.Get<ExpressionSyntax>());
            var decl = GenerateExpressionStatement(memberinit, context);
            context.PutList(MakeList<StatementSyntax>(decl));
        }

        public override void ExitLocalvar([NotNull] XP.LocalvarContext context)
        {
            // nvk: Do nothing here. It will be handled by the visitor after Datatype(s) are processed.
            context.SetSequencePoint();
        }

        protected virtual TypeSyntax _getMissingType()
        {
            return MissingType();
        }

        protected ExpressionSyntax GenerateDimArrayInitExpression(ref ArrayTypeSyntax arrayType, XP.ArraysubContext sub)
        {
            var dims = _syntaxFactory.ArrayCreationExpression(SyntaxFactory.MakeToken(SyntaxKind.NewKeyword), arrayType, null);
            bool isstring = false;
            if (_options.HasOption(CompilerOption.NullStrings, sub, PragmaOptions) && arrayType.ElementType is PredefinedTypeSyntax pdt)
            {
                isstring = pdt.Keyword.Kind == SyntaxKind.StringKeyword;

            }
            if (!isstring)
            {
                return dims;
            }
            var rank = MakeArrayRankSpecifier(sub._ArrayIndex.Count);
            var returnType = _syntaxFactory.ArrayType(arrayType.ElementType, rank);
            bool singleDim = sub._ArrayIndex.Count == 1;

            // either single dimension with non integer initializer or multi dim
            var funcname = "$" + ReservedNames.StringArrayInit + UniqueNameSuffix(sub);
            var stmts = _pool.Allocate<StatementSyntax>();
            var varname = GenerateSimpleName(XSharpSpecialNames.ArrayName);
            StatementSyntax stmt;
            stmt = GenerateLocalDecl(XSharpSpecialNames.ArrayName, returnType, dims);
            stmt.XNode = (sub.Parent as XSharpParserRuleContext).LinkTarget();
            stmt.XGenerated = true;
            stmts.Add(stmt);
            if (singleDim)
            {
                var zerobasedArray = _options.HasOption(CompilerOption.ArrayZero, sub, PragmaOptions);
                // create for loop
                stmt = GenerateLocalDecl(XSharpSpecialNames.LocalPrefix, IntType);
                stmt.XNode = (sub.Parent as XSharpParserRuleContext).LinkTarget();
                stmt.XGenerated = true;
                stmts.Add(stmt);
                var name = GenerateSimpleName(XSharpSpecialNames.LocalPrefix);
                var end = sub._ArrayIndex[0].Get<ExpressionSyntax>();
                BinaryExpressionSyntax cond;
                if (zerobasedArray)
                {
                    // Xs$Local < dim
                    cond = _syntaxFactory.BinaryExpression(
                                        SyntaxKind.LessThanExpression,
                                        name,
                                        SyntaxFactory.MakeToken(SyntaxKind.LessThanToken),
                                        end);
                }
                else
                {
                    // Xs$Local <= dim
                    cond = _syntaxFactory.BinaryExpression(
                                        SyntaxKind.LessThanOrEqualExpression,
                                        name,
                                        SyntaxFactory.MakeToken(SyntaxKind.LessThanEqualsToken),
                                        end);
                }
                // Xs$Local := 1 (or 0)
                var init = MakeSimpleAssignment(name, GenerateLiteral(zerobasedArray ? 0 : 1));
                init.XGenerated = true;

                // Xs$Local++
                cond.XGenerated = true;
                var incr = _syntaxFactory.PostfixUnaryExpression(SyntaxKind.PostIncrementExpression,
                    name, SyntaxFactory.MakeToken(SyntaxKind.PlusPlusToken));
                incr.XGenerated = true;
                // [Xs$Local]
                var elementrank = _syntaxFactory.BracketedArgumentList(
                    SyntaxFactory.OpenBracketToken,
                    MakeSeparatedList(MakeArgument(name)),
                    SyntaxFactory.CloseBracketToken);
                // Xs$Array[Xs$Local]
                var lhs = _syntaxFactory.ElementAccessExpression(varname, elementrank);
                // Xs$Array[Xs$Local] := ""
                var forbody = GenerateExpressionStatement(MakeSimpleAssignment(lhs, GenerateLiteral("")), sub);
                stmt = _syntaxFactory.ForStatement(
                    default,
                    SyntaxFactory.MakeToken(SyntaxKind.ForKeyword),
                    SyntaxFactory.OpenParenToken,
                    null,
                    MakeSeparatedList<ExpressionSyntax>(init),
                    SyntaxFactory.SemicolonToken,
                    cond,
                    SyntaxFactory.SemicolonToken,
                    MakeSeparatedList<ExpressionSyntax>(incr),
                    SyntaxFactory.CloseParenToken,
                    forbody);
                stmt.XGenerated = true;
                stmts.Add(stmt);
            }
            else
            {
                // multi dim is not supported yet in X# runtime.
                // Vulcan has StringArrayInit, but that does not return a string, so we have to generate a special function for this
                // this function creates the array, initializes it and returns it.
                // StringArrayInit has no return type because it can handle arrays of different dimensions
                //
                var args = MakeArgumentList(MakeArgument(varname));
                stmt = GenerateExpressionStatement(GenerateMethodCall(
                    XSharpQualifiedFunctionNames.StringArrayInit, args, true), sub);
                stmt.XNode = (sub.Parent as XSharpParserRuleContext).LinkTarget();
                stmts.Add(stmt);

            }
            stmt = GenerateReturn(varname, true);
            stmt.XNode = (sub.Parent as XSharpParserRuleContext).LinkTarget();
            stmts.Add(stmt);
            var body = MakeBlock(stmts);
            _pool.Free(stmts);
            var attributes = MakeCompilerGeneratedAttribute();
            var modifiers = MakeList(SyntaxFactory.MakeToken(SyntaxKind.StaticKeyword),
                                                    SyntaxFactory.MakeToken(SyntaxKind.InternalKeyword));
            var funcdecl = _syntaxFactory.MethodDeclaration(
                    attributeLists: attributes,
                    modifiers: modifiers,
                    returnType: returnType,
                    explicitInterfaceSpecifier: null,
                    identifier: SyntaxFactory.MakeIdentifier(funcname),
                    typeParameterList: null,
                    parameterList: EmptyParameterList(),
                    constraintClauses: default,
                    body: body,
                    expressionBody: null,
                    semicolonToken: SyntaxFactory.SemicolonToken);
            funcdecl.XNode = (sub.Parent as XSharpParserRuleContext).LinkTarget();
            GlobalClassEntities.Members.Add(funcdecl);
            var expr = GenerateMethodCall(funcname);
            arrayType = returnType;                     // remove the sizes
            return expr;
        }

        protected virtual void VisitLocalvar([NotNull] XP.LocalvarContext context)
        {
            bool isConst = context.Const != null;
            bool isStatic = (context.Parent as XP.CommonLocalDeclContext).Static != null;
            bool isDim = context.Dim != null && context.ArraySub != null;
            string staticName = null;
            string initName = null;
            string lockName = null;
            TypeSyntax varType;
            if (context.DataType is null && context.Expression is XP.TypeCheckExpressionContext tcec
                && tcec.Op.Type == XSharpLexer.IS)
            {
                // expression was incorrectly parsed. Fix it here
                // local x := 512 IS DWORD
                context.Expression = tcec.Expr;
                context.As = tcec.Op;
                context.DataType = tcec.Type;
            }
            var initExpr = context.Expression?.Get<ExpressionSyntax>();

            varType = getDataType(context.DataType);
            bool simpleInit = false;
            varType.XCanBeVoStruct = true;
            if (context.As?.Type == XP.IS)
            {
                varType.XVoIsDecl = true;
            }
            if (isDim)
            {
                if (CurrentMember != null)
                {
                    CurrentMember.Data.HasDimVar = true;
                }
                varType.XVoIsDim = true;
            }
            if (initExpr == null && isDim)
            {
                var arrayType = _syntaxFactory.ArrayType(varType, context.ArraySub.Get<ArrayRankSpecifierSyntax>());            // with dimensions      string[10,10]
                varType = _syntaxFactory.ArrayType(varType, MakeArrayRankSpecifier(context.ArraySub._ArrayIndex.Count));        // without dimensions   string[,]
                initExpr = GenerateDimArrayInitExpression(ref arrayType, context.ArraySub);
            }
            if (_options.HasOption(CompilerOption.InitLocals, context, PragmaOptions) && initExpr == null)
            {
                initExpr = GenerateInitializer(context.DataType, true);
            }
            if (isStatic)
            {
                var currentclass = ClassEntities.Peek();
                var sName = _options.MacroScript ? "Xs$Macro" : CurrentEntity.ShortName;
                staticName = XSharpSpecialNames.StaticLocalFieldNamePrefix + sName + "$" + context.Id.Get<SyntaxToken>().Text + UniqueNameSuffix(context);
                initName = staticName + XSharpSpecialNames.StaticLocalInitFieldNameSuffix;
                lockName = staticName + XSharpSpecialNames.StaticLocalLockFieldNameSuffix;
                if (initExpr == null)
                {
                    initExpr = GenerateInitializer(context.DataType, true);
                }
                simpleInit = (initExpr is LiteralExpressionSyntax);
                var field = _syntaxFactory.FieldDeclaration(
                        default,
                        TokenList(SyntaxKind.StaticKeyword, SyntaxKind.InternalKeyword),
                        _syntaxFactory.VariableDeclaration(varType,
                            MakeSeparatedList(GenerateVariable(SyntaxFactory.Identifier(staticName), simpleInit ? initExpr : null))),
                        SyntaxFactory.SemicolonToken);
                field.XNode = context.LinkTarget();
                currentclass.Members.Add(field);
                if (initExpr != null && !simpleInit)
                {
                    field = _syntaxFactory.FieldDeclaration(
                            default,
                            TokenList(SyntaxKind.StaticKeyword, SyntaxKind.InternalKeyword),
                            _syntaxFactory.VariableDeclaration(_syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.BoolKeyword)),
                                MakeSeparatedList(
                                        GenerateVariable(SyntaxFactory.Identifier(initName),
                                        GenerateLiteral(true)))),
                            SyntaxFactory.SemicolonToken);
                    field.XNode = context.LinkTarget();
                    currentclass.Members.Add(field);
                    field = _syntaxFactory.FieldDeclaration(
                            default,
                            TokenList(SyntaxKind.StaticKeyword, SyntaxKind.InternalKeyword),
                            _syntaxFactory.VariableDeclaration(ObjectType,
                                MakeSeparatedList(GenerateVariable(SyntaxFactory.Identifier(lockName),
                                        CreateObject(ObjectType, EmptyArgumentList())))),
                            SyntaxFactory.SemicolonToken);
                    field.XNode = context.LinkTarget();
                    currentclass.Members.Add(field);
                }
            }
            var variables = _pool.AllocateSeparated<VariableDeclaratorSyntax>();
            VariableDeclaratorSyntax vardecl;
            if (isStatic)
            {
                var refexpr = _syntaxFactory.RefExpression(SyntaxFactory.MakeToken(SyntaxKind.RefKeyword), GenerateSimpleName(staticName));
                var eqvalue = _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, refexpr);
                vardecl = _syntaxFactory.VariableDeclarator(context.Id.Get<SyntaxToken>(), null, eqvalue);
            }
            else
            {
                var eqvalue = (initExpr == null) ? null : _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, initExpr);
                if (eqvalue != null)
                {
                    eqvalue.XNode = initExpr.XNode;
                    eqvalue.XGenerated = initExpr.XGenerated;
                }
                vardecl = _syntaxFactory.VariableDeclarator(context.Id.Get<SyntaxToken>(), null, eqvalue);
            }
            vardecl.XVoIsDim = isDim;
            vardecl.XVoIsDecl = varType.XVoIsDecl;
            vardecl.XNode = context.LinkTarget();
            var name = context.Id.GetText();
            var memvar = CurrentMember?.Data.GetField(name);
            if (memvar != null && !memvar.IsLocal)
            {
                vardecl = vardecl.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_MemvarFieldWithSameName, name));
            }
            variables.Add(vardecl);
            var modifiers = _pool.Allocate();
            if (isConst)
                modifiers.Add(SyntaxFactory.MakeToken(SyntaxKind.ConstKeyword));

            if (!isStatic)
            {
                var ldecl = _syntaxFactory.LocalDeclarationStatement(
                    attributeLists: default,
                    awaitKeyword: null,
                    usingKeyword: null,
                    modifiers.ToList<SyntaxToken>(),
                    _syntaxFactory.VariableDeclaration(varType, variables),
                    SyntaxFactory.SemicolonToken);
                ldecl.XVoIsDim = isDim;
                ldecl.XVoIsDecl = varType.XVoIsDecl;
                context.Put(ldecl);
            }
            else
            {
                var decl = _pool.Allocate<StatementSyntax>();
                var refType = _syntaxFactory.RefType(SyntaxFactory.MakeToken(SyntaxKind.RefKeyword), null, varType);
                var ldecl = _syntaxFactory.LocalDeclarationStatement(
                        attributeLists: default,
                        awaitKeyword: null,
                        usingKeyword: null,
                        modifiers.ToList<SyntaxToken>(), _syntaxFactory.VariableDeclaration(refType, variables),
                        SyntaxFactory.SemicolonToken);
                decl.Add(ldecl);
                if (initExpr != null && !simpleInit)
                {
                    var block = MakeBlock(MakeList<StatementSyntax>(
                                        GenerateExpressionStatement(MakeSimpleAssignment(GenerateSimpleName(staticName), initExpr), context),
                                        GenerateExpressionStatement(MakeSimpleAssignment(GenerateSimpleName(initName), GenerateLiteral(false)), context)
                                        ));
                    decl.Add(GenerateIfStatement(
                        GenerateSimpleName(initName),
                        MakeLock(GenerateSimpleName(lockName),
                            GenerateIfStatement(GenerateSimpleName(initName), block))));
                }
                if (decl.Count > 1)
                    context.PutList<StatementSyntax>(decl);
                else
                    context.Put(decl[0]);
                _pool.Free(decl);
            }
            _pool.Free(variables);
            _pool.Free(modifiers);
        }

        public override void ExitImpliedvar([NotNull] XP.ImpliedvarContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerImpliedvar(context.XsNode);
                return;
            }
            bool isConst = context.Const != null;
            var parent = (XP.VarLocalDeclContext)context.Parent;
            bool isStatic = parent.Static != null;
            bool isUsing = parent.Using != null;
            context.SetSequencePoint();
            var variables = _pool.AllocateSeparated<VariableDeclaratorSyntax>();
            var name = context.Id.GetText();
            var field = CurrentMember?.Data.GetField(name);
            if (field != null && !field.IsLocal)
            {
                ParseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_MemvarFieldWithSameName, name));
            }
            var variable = _syntaxFactory.VariableDeclarator(context.Id.Get<SyntaxToken>(), null,
                (context.Expression == null) ? null :
                _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, context.Expression.Get<ExpressionSyntax>()));
            context.Put(variable);
            variables.Add(variable);
            if (isConst)
                ParseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_ImplicitlyTypedVariableCannotBeConst));
            if (isStatic)
                ParseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_ImplicitlyTypedVariableCannotBeStatic));
            context.Put(_syntaxFactory.LocalDeclarationStatement(
                        attributeLists: default,
                        awaitKeyword: null,
                        usingKeyword: isUsing ? parent.Using.SyntaxKeyword() : null,
                        modifiers: default,
                _syntaxFactory.VariableDeclaration(_impliedType, variables),
                SyntaxFactory.SemicolonToken));
            _pool.Free(variables);
        }

        public override void ExitVariableDeclaration([NotNull] XP.VariableDeclarationContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerVariableDeclaration(context.XsNode);
                return;
            }
            context.Put(_syntaxFactory.VariableDeclaration(
                context.Type?.Get<TypeSyntax>() ?? (context.Var != null ? _impliedType : MissingType()),
                MakeSeparatedList<VariableDeclaratorSyntax>(context._Decl)
                ));
        }

        public override void ExitVariableDeclarator([NotNull] XP.VariableDeclaratorContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerVariableDeclarator(context.XsNode);
                return;
            }
            var decl = _syntaxFactory.VariableDeclarator(
                context.Id.Get<SyntaxToken>(),
                null,
                _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, context.Expr.Get<ExpressionSyntax>()));
            context.Put(decl);
        }

        public override void ExitFieldStmt([NotNull] XP.FieldStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerFieldStmt(context.XsNode);
                return;
            }
            context.Put(context.Decl.Get<StatementSyntax>());
        }

        #endregion

        #region Loop Statements
        public override void ExitWhileStmt([NotNull] XP.WhileStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerWhile(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.Expr);
            var whileKwd = context.w.SyntaxKeyword();

            StatementSyntax whileStmt = _syntaxFactory.WhileStatement(
                attributeLists: default,
                whileKeyword: whileKwd,
                SyntaxFactory.OpenParenToken,
                context.Expr.Get<ExpressionSyntax>(),
                SyntaxFactory.CloseParenToken,
                context.StmtBlk.Get<BlockSyntax>());
            context.Put(whileStmt);
        }

        public override void ExitRepeatStmt([NotNull] XP.RepeatStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerRepeat(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.end);
            context.Expr.SetSequencePoint();
            var doKwd = context.r.SyntaxKeyword();
            var doStmt = _syntaxFactory.DoStatement(
                attributeLists: default,
                doKwd,
                context.StmtBlk.Get<BlockSyntax>(),
                SyntaxFactory.MakeToken(SyntaxKind.WhileKeyword),
                SyntaxFactory.OpenParenToken,
                _syntaxFactory.PrefixUnaryExpression(SyntaxKind.LogicalNotExpression, SyntaxFactory.MakeToken(SyntaxKind.ExclamationToken),
                    context.Expr.Get<ExpressionSyntax>()),
                SyntaxFactory.CloseParenToken,
                SyntaxFactory.SemicolonToken);
            context.Put(doStmt);
        }

        public override void ExitForStmt([NotNull] XP.ForStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerFor(context.XsNode);
                return;
            }
            ExpressionSyntax assignExpr, whileExpr, incrExpr, iterExpr, initExpr;
            context.SetSequencePoint(context.end);
            if (context.AssignExpr != null)
            {
                var assign = context.AssignExpr as XP.AssignmentExpressionContext;
                var bin = context.AssignExpr as XP.BinaryExpressionContext;
                if (assign == null && bin == null)
                {
                    context.Put(GenerateEmptyStatement());
                    ParseErrors.Add(new ParseErrorData(context.Dir, ErrorCode.ERR_SyntaxError, ":="));
                    return;
                }
                if (assign != null)
                {
                    context.AssignExpr.SetSequencePoint();
                    iterExpr = assign.Left.Get<ExpressionSyntax>();
                    initExpr = assign.Right.Get<ExpressionSyntax>();
                    assignExpr = assign.Get<ExpressionSyntax>();
                    iterExpr.XNode = assign.Left;
                    initExpr.XNode = assign.Right;
                }
                else // must be a binary expression then
                {
                    if (bin.Op.Type != XP.EQ)
                    {
                        context.Put(GenerateEmptyStatement());
                        ParseErrors.Add(new ParseErrorData(context.Dir, ErrorCode.ERR_SyntaxError, ":="));
                        return;
                    }
                    context.AssignExpr.SetSequencePoint();
                    iterExpr = bin.Left.Get<ExpressionSyntax>();
                    initExpr = bin.Right.Get<ExpressionSyntax>();
                    assignExpr = MakeSimpleAssignment(iterExpr, initExpr);
                    assignExpr.XGenerated = true;
                    iterExpr.XNode = bin.Left;
                    initExpr.XNode = bin.Right;
                }
            }
            else
            {
                iterExpr = _syntaxFactory.IdentifierName(context.ForIter.Get<SyntaxToken>());
                iterExpr.XNode = context.ForIter;
                initExpr = context.Expr.Get<ExpressionSyntax>();
                assignExpr = MakeSimpleAssignment(iterExpr, initExpr);
                assignExpr.XNode = context.Expr;
                assignExpr.XGenerated = true;
                initExpr.XNode = context.Expr;
                context.Expr.SetSequencePoint();
                context.ForIter.SetSequencePoint();
            }
            if (context.Step == null)
            {
                context.Step = FixPosition(new XP.PrimaryExpressionContext(FixPosition(new XP.ExpressionContext(), context.Stop)), context.Stop);
                context.Step.Put(GenerateLiteral("1", 1));
            }
            else
            {
                context.Step.SetSequencePoint();
            }
            switch (context.Dir.Type)
            {
                case XP.DOWNTO:
                    whileExpr = _syntaxFactory.BinaryExpression(SyntaxKind.GreaterThanOrEqualExpression,
                        iterExpr,
                        SyntaxFactory.MakeToken(SyntaxKind.GreaterThanEqualsToken),
                        context.FinalExpr.Get<ExpressionSyntax>());
                    incrExpr = _syntaxFactory.AssignmentExpression(SyntaxKind.SubtractAssignmentExpression,
                        iterExpr,
                        SyntaxFactory.MakeToken(SyntaxKind.MinusEqualsToken),
                        context.Step.Get<ExpressionSyntax>());
                    incrExpr.XGenerated = true;
                    whileExpr.XNode = context.FinalExpr;
                    incrExpr.XNode = context.Step;
                    context.FinalExpr.SetSequencePoint();
                    context.Step.SetSequencePoint();
                    break;
                case XP.UPTO:
                    whileExpr = _syntaxFactory.BinaryExpression(SyntaxKind.LessThanOrEqualExpression,
                            iterExpr,
                            SyntaxFactory.MakeToken(SyntaxKind.LessThanEqualsToken),
                            context.FinalExpr.Get<ExpressionSyntax>());

                    incrExpr = _syntaxFactory.AssignmentExpression(SyntaxKind.AddAssignmentExpression,
                                iterExpr,
                                SyntaxFactory.MakeToken(SyntaxKind.PlusEqualsToken),
                                context.Step.Get<ExpressionSyntax>());
                    whileExpr.XNode = context.FinalExpr;
                    incrExpr.XNode = context.Step;
                    incrExpr.XGenerated = true;
                    context.FinalExpr.SetSequencePoint();
                    context.Step.SetSequencePoint();
                    break;
                case XP.TO:
                default:
                    //
                    var compExpr = _syntaxFactory.BinaryExpression(SyntaxKind.GreaterThanExpression,
                        context.Step.Get<ExpressionSyntax>(),
                        SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken),
                        GenerateLiteral(0));
                    var ltExpr = _syntaxFactory.BinaryExpression(SyntaxKind.LessThanOrEqualExpression,
                            iterExpr,
                            SyntaxFactory.MakeToken(SyntaxKind.LessThanEqualsToken),
                            context.FinalExpr.Get<ExpressionSyntax>());
                    var gtExpr = _syntaxFactory.BinaryExpression(SyntaxKind.GreaterThanOrEqualExpression,
                            iterExpr,
                            SyntaxFactory.MakeToken(SyntaxKind.GreaterThanEqualsToken),
                            context.FinalExpr.Get<ExpressionSyntax>());
                    whileExpr = MakeConditional(compExpr, ltExpr, gtExpr);
                    whileExpr.XGenerated = true;
                    incrExpr = _syntaxFactory.AssignmentExpression(SyntaxKind.AddAssignmentExpression,
                                iterExpr,
                                SyntaxFactory.MakeToken(SyntaxKind.PlusEqualsToken),
                                context.Step.Get<ExpressionSyntax>());
                    incrExpr.XGenerated = true;
                    whileExpr.XNode = context.FinalExpr;
                    incrExpr.XNode = context.Step;
                    incrExpr.XGenerated = true;
                    context.FinalExpr.SetSequencePoint();
                    context.Step.SetSequencePoint();
                    break;
            }
            VariableDeclarationSyntax decl = null;
            var init = _pool.AllocateSeparated<ExpressionSyntax>();
            if (context.ForDecl != null)
            {
                decl = _syntaxFactory.VariableDeclaration(
                    context.Type?.Get<TypeSyntax>() ?? _impliedType,
                    MakeSeparatedList(GenerateVariable(
                        context.ForIter.Get<SyntaxToken>(), initExpr)));
                decl.XNode = context.ForIter;
                context.ForIter.SetSequencePoint();
            }
            else
            {
                init.Add(assignExpr);
            }
            var incr = _pool.AllocateSeparated<ExpressionSyntax>();
            incr.Add(incrExpr);
            var forKwd = context.f.SyntaxKeyword();
            StatementSyntax forStmt = _syntaxFactory.ForStatement(
                attributeLists: default,
                forKwd,
                SyntaxFactory.OpenParenToken,
                decl,
                init,
                SyntaxFactory.SemicolonToken,
                whileExpr,
                SyntaxFactory.SemicolonToken,
                incr,
                SyntaxFactory.CloseParenToken,
                context.StmtBlk.Get<BlockSyntax>());
            _pool.Free(init);
            _pool.Free(incr);
            context.Put(forStmt);
        }

        public override void ExitForeachStmt([NotNull] XP.ForeachStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerForeach(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.end);
            context.Id.SetSequencePoint();
            context.Container.SetSequencePoint();
            if (context.f is XSharpToken t && t.Type == XSharpLexer.FOR)
            {
                t.Type = XSharpLexer.FOREACH;
            }
            var foreachKwd = context.f.SyntaxKeyword();
            var dt = _impliedType;
            bool declareslocal = true;
            if (context.Type != null)
            {
                dt = context.Type?.Get<TypeSyntax>();
            }
            else if (context.V == null)
            {
                declareslocal = false;
                dt = DefaultType();
            }
            var block = context.StmtBlk.Get<BlockSyntax>();
            var id = context.Id.Get<SyntaxToken>();
            if (!declareslocal)
            {
                // if there is not a new local for the block then we generate a temp local for the iterator
                // and assign that iterator to the local that was declared outside of the loop
                var lhs = GenerateSimpleName(id.GetValueText());
                var name = XSharpSpecialNames.LocalPrefix + context.Start.StartIndex.ToString();
                id = SyntaxFactory.MakeIdentifier(name);
                var rhs = GenerateSimpleName(name);
                var stmt = GenerateExpressionStatement(MakeSimpleAssignment(lhs, rhs), context, true);
                var list = new List<StatementSyntax>() { stmt };
                list.Add(block);
                block = MakeBlock(list);
            }
            StatementSyntax forStmt = _syntaxFactory.ForEachStatement(
                attributeLists: default,
                awaitKeyword: context.a?.SyntaxKeyword(),
                foreachKwd,
                SyntaxFactory.OpenParenToken,
                dt,
                id,
                SyntaxFactory.MakeToken(SyntaxKind.InKeyword),
                context.Container.Get<ExpressionSyntax>(),
                SyntaxFactory.CloseParenToken,
                block);
            context.Put(forStmt);

        }

        public override void EnterWithBlock([NotNull] XP.WithBlockContext context)
        {
            context.VarName = XSharpSpecialNames.WithVarName + UniqueNameSuffix(context);
        }

        public override void ExitWithBlock([NotNull] XP.WithBlockContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerWith(context.XsNode);
                return;
            }
            var stmts = new List<StatementSyntax>();
            var expr = context.Expr.Get<ExpressionSyntax>();
            if (context.DataType != null)
            {
                expr = MakeCastTo(context.DataType.Get<TypeSyntax>(), expr);
            }
            var declstmt = GenerateLocalDecl(context.VarName, _impliedType, expr);
            if (_options.Dialect == XSharpDialect.FoxPro)
            {
                // For FoxPro we add a Push of the local to stack in the runtime
                // and at the end of the block we pop that variable back off
                // by doing that the variable is also available in code called from within the block
                // we could only do that when external code is called. That is an optimization that we can do later.
                // to make sure that that happens we also add a try finally
                // begin scope
                // local oWithObj := <Expression>
                //    try
                //       push oWithObj
                //       [original block]
                //    finally
                //       pop
                //    end try
                // end scope
                var args = MakeArgumentList(MakeArgument(GenerateSimpleName(context.VarName)));
                var mcall = GenerateMethodCall(ReservedNames.FoxPushWithBlock, args, true);
                stmts.Add(GenerateExpressionStatement(mcall, context, true));
                BlockSyntax block = context.StmtBlk.Get<BlockSyntax>();
                stmts.AddRange(block.Statements.Nodes);
                var tryblock = MakeBlock(stmts);
                stmts.Clear();
                mcall = GenerateMethodCall(ReservedNames.FoxPopWithBlock, true);
                stmts.Add(GenerateExpressionStatement(mcall, context, true));
                var finallyblock = MakeBlock(stmts);
                var finkwd = SyntaxFactory.MakeToken(SyntaxKind.FinallyKeyword);
                var trykwd = SyntaxFactory.MakeToken(SyntaxKind.TryKeyword);
                var finallyClause = _syntaxFactory.FinallyClause(finkwd, finallyblock);
                var trystmt = _syntaxFactory.TryStatement(default, trykwd, tryblock, default, finallyClause);
                stmts.Clear();
                stmts.Add(declstmt);
                stmts.Add(trystmt);
            }
            else
            {
                stmts.Add(declstmt);
                BlockSyntax block = context.StmtBlk.Get<BlockSyntax>();
                stmts.AddRange(block.Statements.Nodes);
            }
            context.Put(MakeBlock(stmts));
        }

        #endregion

        #region Conditional Statements
        public override void ExitIfStmt([NotNull] XP.IfStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerIf(context.XsNode);
                return;
            }
            if (context.el != null && context.ElseStmtBlk != null)
            {
                context.ElseStmtBlk.Start = context.el;
            }
            ExitConditionalStatement(context, CondParts(context._IfBlocks), context.ElseStmtBlk);
        }
        public override void ExitCondBlock([NotNull] XP.CondBlockContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerCondBlock(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.st, context.end.Start);
            context.Start = context.st;
        }

        public override void ExitCaseStmt([NotNull] XP.CaseStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerCase(context.XsNode);
                return;
            }
            if (context.oth != null && context.OtherwiseStmtBlk != null)
            {
                context.OtherwiseStmtBlk.Start = context.oth;
            }
            ExitConditionalStatement(context, CondParts(context._CaseBlocks), context.OtherwiseStmtBlk);
        }

        /// <summary>
        /// The parts of an IF or CASE block that <see cref="ExitConditionalStatement"/> lowers: the contexts (ANTLR) or their side
        /// objects (new tree).
        /// </summary>
        private sealed class CondPart
        {
            internal CondPart(IXParseTree block, IXLowerNode cond, IXParseTree stmtBlk, IToken start, IToken endStop)
            {
                Block = block;
                Cond = cond;
                StmtBlk = stmtBlk;
                Start = start;
                EndStop = endStop;
            }
            /// <summary>The block (its context or side object), which gets the lowered statement.</summary>
            internal IXParseTree Block { get; }
            internal IXLowerNode Cond { get; }
            internal IXParseTree StmtBlk { get; }
            /// <summary>The IF, ELSEIF or CASE keyword.</summary>
            internal IToken Start { get; }
            /// <summary>The end of statement after the condition.</summary>
            internal IToken EndStop { get; }
        }

        private static List<CondPart> CondParts(IList<XP.CondBlockContext> blocks)
        {
            var parts = new List<CondPart>(blocks.Count);
            foreach (var block in blocks)
            {
                parts.Add(new CondPart(block, block.Cond, block.StmtBlk, block.Start, block.end.Stop));
            }
            return parts;
        }

        private StatementSyntax wrapIfCondition(StatementSyntax stmt, ExpressionSyntax condition)
        {
            if (condition is IsPatternExpressionSyntax)
            {
                var stmts = new List<StatementSyntax>();
                stmts.Add(stmt);
                stmt = MakeBlock(stmts);
            }
            return stmt;
        }

        private void CreateSimpleIfStatement(IXParseTree context, CondPart ifcond, IXParseTree elseBlock)
        {
            var cond = ifcond.Cond.Get<ExpressionSyntax>();
            var ifblock = ifcond.StmtBlk.Get<StatementSyntax>();
            ifcond.Block.Put(ifblock);
            ElseClauseSyntax elseClause = null;
            if (elseBlock != null)
            {
                elseClause = GenerateElseClause(elseBlock.Get<StatementSyntax>());
                elseBlock.Put(elseClause);
            }
            var stmt = GenerateIfStatement(cond, ifblock, elseClause);
            context.Put(stmt);
        }

        /// <summary>
        /// IF and DO CASE: the statement (its context or side object), its blocks and the ELSE or OTHERWISE block (null when absent).
        /// </summary>
        private void ExitConditionalStatement(IXLowerNode context, IList<CondPart> conditions,
            IXParseTree elseBlock)
        {
            // Convert CASE blocks and ELSEIF blocks to avoid nesting too deep which may cause a stack error
            // if (condition1)
            // {
            //    statements1
            //    goto Label
            // }
            // if (condition2)
            // {
            //    statements2
            //    goto Label
            // }
            // if (lastcondition)
            // {
            //    laststatements
            // }
            // else
            // {
            //    otherwisestatements
            // }
            // Label:
            // when there are no case (elseif) blocks then the whole thing becomes
            // {
            //    otherwisestatements
            // }
            // or
            // if (condition)
            // {
            //    laststatements
            // }
            // else
            // {
            //    otherwisestatements
            // }
            //

            if (conditions.Count == 1)
            {
                CreateSimpleIfStatement(context, conditions.First(), elseBlock);
                return;
            }
            StatementSyntax stmt;
            string label = "$Label" + context.Start.StartIndex.ToString();
            var last = conditions.LastOrDefault();
            var gotoStmt = _syntaxFactory.GotoStatement(
                SyntaxKind.GotoStatement,
                default,
                SyntaxFactory.MakeToken(SyntaxKind.GotoKeyword),
                null,
                GenerateSimpleName(label),
                SyntaxFactory.SemicolonToken);
            gotoStmt.XGenerated = true;
            bool needLabel = false;
            var condStmts = _pool.Allocate<StatementSyntax>();
            foreach (var block in conditions)
            {
                if (block == last)
                    break;
                needLabel = true;
                var cond = block.Cond.Get<ExpressionSyntax>();
                block.Cond.SetSequencePoint(block.Start, block.EndStop);
                var stmts = new List<StatementSyntax>
                {
                    block.StmtBlk.Get<StatementSyntax>(),
                    gotoStmt
                };
                stmt = GenerateIfStatement(cond, MakeBlock(stmts), null);
                stmt = wrapIfCondition(stmt, cond);
                block.Block.Put(stmt);
                condStmts.Add(stmt);
            }
            // last block and else block
            if (elseBlock != null)
            {
                if (last != null)
                {

                    var elseClause = GenerateElseClause(elseBlock.Get<StatementSyntax>());
                    var cond = last.Cond.Get<ExpressionSyntax>();
                    last.Cond.SetSequencePoint(last.Start, last.EndStop);
                    var stmts = new List<StatementSyntax>
                    {
                        last.StmtBlk.Get<StatementSyntax>()
                    };
                    stmt = GenerateIfStatement(cond, MakeBlock(stmts), elseClause);
                    stmt = wrapIfCondition(stmt, cond);
                    last.Block.Put(stmt);
                    condStmts.Add(stmt);
                }
                else
                {
                    // only an otherwise
                    condStmts.Add(elseBlock.Get<StatementSyntax>());
                }
            }
            else if (last != null)
            {
                var cond = last.Cond.Get<ExpressionSyntax>();
                var stmts = new List<StatementSyntax>
                {
                    last.StmtBlk.Get<StatementSyntax>()
                };
                stmt = GenerateIfStatement(cond,
                        MakeBlock(stmts), null);
                stmt = wrapIfCondition(stmt, cond);
                last.Block.Put(stmt);
                condStmts.Add(stmt);
            }
            if (needLabel || last == null)
            {
                var empty = GenerateEmptyStatement();
                if (last != null)
                {
                    var labelStatement = _syntaxFactory.LabeledStatement(
                        null,
                        SyntaxFactory.MakeIdentifier(label),
                        SyntaxFactory.ColonToken,
                        empty
                        );
                    labelStatement.XGenerated = true;
                    condStmts.Add(labelStatement);
                }
                else
                {
                    condStmts.Add(empty);
                }
            }
            context.PutList(condStmts.ToList());
            _pool.Free(condStmts);
        }
        public override void ExitSwitchStmt([NotNull] XP.SwitchStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerSwitch(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.end);
            var sections = _pool.Allocate<SwitchSectionSyntax>();
            var emptyLabels = _pool.Allocate<SwitchLabelSyntax>();
            foreach (var switchBlkCtx in context._SwitchBlock)
            {
                // check for block with empty statement list
                // And concatenate it with the next switch block
                // but not the last block
                var sectionSyntax = switchBlkCtx.Get<SwitchSectionSyntax>();
                if (sectionSyntax.Statements.Count == 0 && switchBlkCtx != context._SwitchBlock.Last())
                {
                    emptyLabels.Add(sectionSyntax.Labels[0]);
                }
                else
                {
                    if (emptyLabels.Count != 0)
                    {
                        // create new labels for sectionSyntax that include the preceding labels
                        emptyLabels.Add(sectionSyntax.Labels[0]);
                        sectionSyntax = _syntaxFactory.SwitchSection(emptyLabels, sectionSyntax.Statements);
                    }
                    if (ContainsExitStatement(switchBlkCtx.StmtBlk._Stmts))
                    {
                        sectionSyntax = sectionSyntax.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ExitInsideSwitchStatementNotAllowed));
                    }
                    sections.Add(sectionSyntax);
                    emptyLabels.Clear();
                }
            }

            StatementSyntax switchStmt = _syntaxFactory.SwitchStatement(
                attributeLists: default,
                context.S.SyntaxKeyword(),
                SyntaxFactory.OpenParenToken,
                context.Expr.Get<ExpressionSyntax>(),
                SyntaxFactory.CloseParenToken,
                SyntaxFactory.OpenBraceToken,
                sections,
                SyntaxFactory.CloseBraceToken);

            context.Put(switchStmt);
            _pool.Free(sections);
            _pool.Free(emptyLabels);
        }

        public override void ExitSwitchBlock([NotNull] XP.SwitchBlockContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerSwitchBlock(context.XsNode);
                return;
            }
            var labels = _pool.Allocate<SwitchLabelSyntax>();
            var kw = context.Key.SyntaxKeyword();
            var colon = SyntaxFactory.ColonToken;
            context.SetSequencePoint(context.end);
            SwitchLabelSyntax label;
            if (kw.Kind == SyntaxKind.CaseKeyword)
            {
                if (context.Const != null)
                {
                    var expr = context.Const?.Get<ExpressionSyntax>();
                    if (context.whenexpr != null)
                    {
                        var whenClause = _syntaxFactory.WhenClause(context.W.SyntaxKeyword(), context.whenexpr.Get<ExpressionSyntax>());
                        var pattern = _syntaxFactory.ConstantPattern(expr);
                        label = _syntaxFactory.CasePatternSwitchLabel(kw, pattern, whenClause, colon);
                    }
                    else
                    {
                        label = _syntaxFactory.CaseSwitchLabel(kw, expr, colon);
                    }
                }
                else
                {
                    VariableDesignationSyntax designation = GetDesignation(context.Id);
                    var type = context.DataType.Get<TypeSyntax>();
                    var node = _syntaxFactory.DeclarationPattern(type, designation);
                    WhenClauseSyntax whenexpr = null;
                    if (context.whenexpr != null)
                    {
                        whenexpr = _syntaxFactory.WhenClause(context.W.SyntaxKeyword(), context.whenexpr.Get<ExpressionSyntax>());
                    }
                    label = _syntaxFactory.CasePatternSwitchLabel(kw, node, whenexpr, colon);
                }
            }
            else
            {
                label = _syntaxFactory.DefaultSwitchLabel(kw, SyntaxFactory.ColonToken);
            }
            labels.Add(label);
            var stmts = _pool.Allocate<StatementSyntax>();
            if (context.StmtBlk._Stmts.Count > 0)
            {
                stmts.Add(context.StmtBlk.Get<BlockSyntax>());
                if (NeedsBreak(context.StmtBlk._Stmts))
                {
                    var brk = _syntaxFactory.BreakStatement(attributeLists: default, SyntaxFactory.MakeToken(SyntaxKind.BreakKeyword),
                        SyntaxFactory.SemicolonToken);
                    brk.XGenerated = true;
                    brk.XNode = context.StmtBlk._Stmts.Last();
                    stmts.Add(brk);
                }
            }
            context.Put(_syntaxFactory.SwitchSection(labels, stmts));
            _pool.Free(labels);
            _pool.Free(stmts);
        }

        #endregion

        #region Error Handling Statements

        public override void ExitTryStmt([NotNull] XP.TryStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerTry(context.XsNode);
                return;
            }
            // Add default Catch block for try stmt without catch blocks
            context.SetSequencePoint(context.end);
            if (context._CatchBlock?.Count == 0 && context.FinBlock == null)
            {
                var cb = FixPosition(new XP.CatchBlockContext(context, 0), context.Stop);
                cb.StmtBlk = FixPosition(new XP.StatementBlockContext(cb, 0), context.Stop);
                this.ExitStatementBlock(cb.StmtBlk);
                this.ExitCatchBlock(cb);
                context._CatchBlock.Add(cb);
            }
            var catches = _pool.Allocate<CatchClauseSyntax>();
            foreach (var catchCtx in context._CatchBlock)
            {
                catches.Add(catchCtx.Get<CatchClauseSyntax>());
            }
            var trykwd = context.T.SyntaxKeyword();
            var finkwd = context.F?.SyntaxKeyword();
            if (context.F != null && context.FinBlock != null)
            {
                context.FinBlock.Start = context.F;
            }
            StatementSyntax tryStmt = _syntaxFactory.TryStatement(
                attributeLists: default,
                trykwd,
                context.StmtBlk.Get<BlockSyntax>(),
                catches,
                context.FinBlock == null ? null : _syntaxFactory.FinallyClause(finkwd,
                    context.FinBlock.Get<BlockSyntax>()));
            _pool.Free(catches);
            context.Put(tryStmt);
        }

        public override void ExitCatchBlock([NotNull] XP.CatchBlockContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerCatch(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.end);
            CatchDeclarationSyntax decl = null;
            if (context.Type != null || context.Id != null)
            {
                SyntaxToken id = null;
                TypeSyntax type;
                if (context.Id != null)
                {
                    id = context.Id.Get<SyntaxToken>();
                }
                if (context.Type != null)
                {
                    type = context.Type.Get<TypeSyntax>();
                }
                else
                {
                    type = GenerateQualifiedName(SystemQualifiedNames.Exception);
                }
                decl = _syntaxFactory.CatchDeclaration(
                    SyntaxFactory.OpenParenToken,
                    type,
                    id,
                    SyntaxFactory.CloseParenToken);
            }
            CatchFilterClauseSyntax filter = null;
            if (context.whenexpr != null)
            {
                filter = _syntaxFactory.CatchFilterClause(
                    context.W.SyntaxKeyword(),
                    SyntaxFactory.OpenParenToken,
                    context.whenexpr.Get<ExpressionSyntax>(),
                    SyntaxFactory.CloseParenToken);
            }

            context.Put(_syntaxFactory.CatchClause(SyntaxFactory.MakeToken(SyntaxKind.CatchKeyword),
                decl,
                filter,
                context.StmtBlk.Get<BlockSyntax>()));
        }

        #endregion

        #region Other Statements
        public override void ExitStatementBlock([NotNull] XP.StatementBlockContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerStatementBlock(context.XsNode);
                return;
            }
            List<StatementSyntax> statements = new List<StatementSyntax>();
            if (context._Stmts.Count > 0)
            {
                context.SetSequencePoint(context._Stmts[0].Stop);
            }
            foreach (var stmtCtx in context._Stmts)
            {
                // Sometimes we generate more than 1 C# statement for a xBase statement
                if (stmtCtx.CsNode is SyntaxList<StatementSyntax> list)
                {
                    for (int i = 0; i < list.Count; i++)
                    {
                        var stmt = list[i];
                        statements.Add(stmt);
                    }
                }
                else
                {
                    statements.Add(stmtCtx.Get<StatementSyntax>());
                }
            }
            if (CurrentMember != null && CurrentMember.Data.HasDimVar)
            {
                // Check for LOCAL DIM arrays and change them to Fixed statements
                statements = CheckForLocalDimArrays(statements);
            }
            context.Put(MakeBlock(statements));
        }

        private List<StatementSyntax> CheckForLocalDimArrays(List<StatementSyntax> statements)
        {
            if (!CurrentMember?.Data.HasAddressOf == true)
                return statements;

            foreach (var stmt in statements.ToList())
            {
                if (stmt is LocalDeclarationStatementSyntax)
                {
                    var localdecl = stmt as LocalDeclarationStatementSyntax;
                    if (localdecl.XVoIsDim)
                    {
                        // we only have one variable per localdecl
                        var vars = localdecl.Declaration.Variables;
                        var vardecl = vars[0];

                        // create new declaration where the local is a ptr
                        // copy rest of statements to array
                        // remove rest of statements from the current array

                        int iPos = statements.IndexOf(stmt);
                        var substmts = new StatementSyntax[statements.Count - iPos - 1];
                        statements.CopyTo(iPos + 1, substmts, 0, substmts.Length);
                        statements.RemoveRange(iPos + 1, substmts.Length);
                        var newStmts = CheckForLocalDimArrays(substmts.ToList());
                        var newBlock = MakeBlock(newStmts);

                        // create new declaration for a pointer variable of the type
                        // that the original declaration points to
                        // The new name will be the originalname + "$Dim"
                        var newId = SyntaxFactory.MakeIdentifier(vardecl.Identifier.Text + XSharpSpecialNames.DimSuffix);
                        var atype = localdecl.Declaration.Type as ArrayTypeSyntax;
                        var element = atype.ElementType;
                        var ptype = _syntaxFactory.PointerType(atype.ElementType, SyntaxFactory.MakeToken(SyntaxKind.AsteriskToken));
                        var addressof = _syntaxFactory.PrefixUnaryExpression(SyntaxKind.AddressOfExpression,
                                        SyntaxFactory.AmpersandToken,
                                        GenerateSimpleName(vardecl.Identifier.Text));

                        var initexpr = _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken,
                                        addressof);
                        var newvardecl = _syntaxFactory.VariableDeclarator(newId, null, initexpr);
                        var newvardecl2 = _syntaxFactory.VariableDeclaration(ptype, MakeSeparatedList(newvardecl));

                        var newStmt = _syntaxFactory.FixedStatement(
                                    attributeLists: default,
                                    SyntaxFactory.MakeToken(SyntaxKind.FixedKeyword),
                                    SyntaxFactory.OpenParenToken,
                                    newvardecl2,
                                    SyntaxFactory.CloseParenToken,
                                newBlock);
                        statements.Add(newStmt);
                        return statements;
                    }
                }
            }
            return statements;
        }

        private bool ContainsExitStatement(IList<XP.StatementContext> stmts)
        {
            // Checks for EXIT statements that are not inside a LoopStmt
            // Because these are not allowed inside a Switch
            foreach (var stmt in stmts)
            {
                switch (stmt)
                {
                    case XP.JumpStmtContext jmpstmt:
                        if (jmpstmt.Key.Type == XP.EXIT)
                            return true;
                        return false;

                    case XP.ILoopStmtContext:
                        // FOR , DO WHILE etc may have EXIT
                        continue;

                    case XP.IBlockStmtContext blockstmt:
                        // This includes TRY and SEQUENCE !
                        if (ContainsExitStatement(blockstmt.Statements._Stmts))
                            return true;
                        return false;

                    case XP.IfStmtContext ifstmt:
                        foreach (var block in ifstmt._IfBlocks)
                        {
                            if (ContainsExitStatement(block.StmtBlk._Stmts))
                                return true;
                        }
                        return false;

                    case XP.CaseStmtContext docasestmt:
                        foreach (var block in docasestmt._CaseBlocks)
                        {
                            if (ContainsExitStatement(block.StmtBlk._Stmts))
                                return true;
                        }
                        return false;
                }
            }
            return false;
        }

        private bool NeedsBreak(IList<XP.StatementContext> stmts, bool inSideLoop = false)
        {
            // This code checks only the last statement. When there is a return or throw
            // on another line then the system will report 'Unreachable code' anyway.
            if (stmts.Count == 0)
                return true;
            var stmt = stmts.Last();
            bool hasdefault;
            switch (stmt)
            {
                case XP.ReturnStmtContext:
                    return false;

                case XP.JumpStmtContext jmpstmt:
                    switch (jmpstmt.Key.Type)
                    {
                        case XP.THROW:
                        case XP.BREAK:
                            return false;
                        case XP.EXIT when !inSideLoop:
                        case XP.LOOP when !inSideLoop:
                            return false;
                    }
                    return true;

                case XP.IfStmtContext ifstmt:
                    foreach (var block in ifstmt._IfBlocks)
                    {
                        if (NeedsBreak(block.StmtBlk._Stmts))
                            return true;
                    }
                    // No Else, so there is at least one block that does not end with a RETURN etc.
                    if (ifstmt.ElseStmtBlk == null)
                    {
                        return true;
                    }
                    return NeedsBreak(ifstmt.ElseStmtBlk._Stmts);

                case XP.CaseStmtContext docasestmt:
                    foreach (var block in docasestmt._CaseBlocks)
                    {
                        if (NeedsBreak(block.StmtBlk._Stmts))
                            return true;
                    }
                    // There is no otherwise
                    if (docasestmt.OtherwiseStmtBlk != null)
                    {
                        return NeedsBreak(docasestmt.OtherwiseStmtBlk._Stmts);
                    }
                    return true;

                case XP.IBlockStmtContext blockstmt:// this also includes ILoopStmtContxt
                    return NeedsBreak(blockstmt.Statements._Stmts);

                case XP.SwitchStmtContext swstmt:
                    hasdefault = false;
                    foreach (var swBlock in swstmt._SwitchBlock)
                    {
                        if (swBlock.StmtBlk._Stmts.Count > 0 && NeedsBreak(swBlock.StmtBlk._Stmts))
                            return true;
                        if (swBlock.Key.Type == XP.OTHERWISE)
                            hasdefault = true;
                    }
                    // There is no otherwise
                    return !hasdefault;

            }
            return true;
        }

        public override void ExitJumpStmt([NotNull] XP.JumpStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerJump(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.end);
            switch (context.Key.Type)
            {
                case XP.EXIT:
                    context.Put(_syntaxFactory.BreakStatement(attributeLists: default, context.Key.SyntaxKeyword(),
                        SyntaxFactory.SemicolonToken));
                    break;
                case XP.LOOP:
                    context.Put(_syntaxFactory.ContinueStatement(attributeLists: default, context.Key.SyntaxKeyword(),
                        SyntaxFactory.SemicolonToken));
                    break;
                case XP.BREAK:
                    // Error already handled in ParseErrorAnalysis
                    break;
                case XP.THROW:
                    context.Put(_syntaxFactory.ThrowStatement(attributeLists: default, context.Key.SyntaxKeyword(),
                        context.Expr.Get<ExpressionSyntax>(),
                        SyntaxFactory.SemicolonToken));
                    break;

            }
        }

        /// <summary>
        /// Is <paramref name="option"/> on at the first token of <paramref name="node"/>, a context or its side object (as the
        /// <c>HasOption</c> of the parse options with a context)?
        /// </summary>
        protected bool HasOptionAt(CompilerOption option, IXLowerNode node)
            => _options.HasOption2(option, (XSharpToken)node?.Start, PragmaOptions);

        /// <summary>The statement of an expression statement's expressions (their contexts or side objects).</summary>
        protected virtual StatementSyntax HandleExpressionStmt(IEnumerable<IXLowerNode> expressions)
        {
            var statements = _pool.Allocate<StatementSyntax>();
            StatementSyntax result;
            foreach (var exprCtx in expressions)
            {
                // check because there may already be statements in here, such as the IF statement generated for AltD()
                var node = exprCtx.CsNode;
                if (node is StatementSyntax stmt)
                {
                    statements.Add(stmt);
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
                        var isBinary = expr is BinaryExpressionSyntax;
                        var RHS = RebuildOldStyleAssignment(expr, out var LHS);
                        var oldStyleAssign = RHS != null;
                        if (oldStyleAssign)
                        {
                            // other LHS to do a fieldput or memvar put are handled in XSharpTreeTransformationRT
                            expr = MakeSimpleAssignment(LHS, RHS);
                        }
                        if ((isBinary || oldStyleAssign) && !HasOptionAt(CompilerOption.AllowOldStyleAssignments, exprCtx))
                        {
                            expr = expr.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_AssignmentOperatorExpected));
                        }
                    }
                    stmt = GenerateExpressionStatement(expr, exprCtx);
                    stmt.XNode = exprCtx.LinkTarget();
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

        public override void ExitExpressionStmt([NotNull] XP.ExpressionStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerExpressionStmt(context.XsNode);
                return;
            }
            context.SetSequencePoint(context._Exprs[0].Start, context._Exprs[0].Stop);
            var stmt = HandleExpressionStmt(context._Exprs);
            context.Put(stmt);
        }

        public override void ExitReturnStmt([NotNull] XP.ReturnStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerReturn(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.end);
            var expr = context.Expr?.Get<ExpressionSyntax>();
            var ent = CurrentMember;
            if (context.Void != null && ent != null && !ent.Data.MustBeVoid)
            {
                expr = GenerateLiteral(0);
            }
            // / vo9 is handled in the Subclass
            context.Put(GenerateReturn(expr, false, context.R));
        }

        public override void ExitYieldStmt([NotNull] XP.YieldStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerYield(context.XsNode);
                return;
            }
            SyntaxKind kind;
            ExpressionSyntax arg;
            SyntaxToken token;
            context.SetSequencePoint(context.end);
            if (CurrentMember != null)
                CurrentMember.Data.HasYield = true;
            if (context.Break != null)  // yield exit or yield break
            {
                kind = SyntaxKind.YieldBreakStatement;
                arg = null;
                token = context.Break.SyntaxKeyword();
            }
            else                   // yield return
            {
                kind = SyntaxKind.YieldReturnStatement;
                arg = context.Expr?.Get<ExpressionSyntax>();
                token = context.R.SyntaxKeyword();
            }
            context.Put(_syntaxFactory.YieldStatement(kind, attributeLists: default,
                                    context.Y.SyntaxKeyword(), token, arg,
                SyntaxFactory.SemicolonToken));
        }

        public override void ExitQoutStmt([NotNull] XP.QoutStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerQout(context.XsNode);
                return;
            }
            ArgumentSyntax arg;
            ExpressionSyntax expr;
            // If Runtime included
            // Simply generate call to Functions.QOut or QQOut
            // This is done in VOTreeTransForm
            context.SetSequencePoint(context.end);
            if (!(context._Exprs?.Count > 0))
            {
                if (context.Q.Type == XP.QMARK)
                {
                    expr = GenerateMethodCall(SystemQualifiedNames.WriteLine);
                    context.Put(GenerateExpressionStatement(expr, context));
                }
                else
                {
                    context.Put(GenerateEmptyStatement());
                }
            }
            else
            {
                // build list of arguments and a matching string.Format mask
                // when single question mark, then start with newline
                string mask = context.Q.Type == XP.QMARK ? "\r\n" : String.Empty;
                var args = new List<ArgumentSyntax>();
                foreach (var eCtx in context._Exprs)
                {
                    if (args.Count > 0)
                    {
                        mask += " ";
                    }
                    mask += "{" + args.Count.ToString() + "}";
                    expr = eCtx.Get<ExpressionSyntax>();
                    arg = MakeArgument(expr);
                    args.Add(arg);
                }
                args.Insert(0, MakeArgument(GenerateLiteral(mask)));
                // convert args to Array because the overload that receives a collection expects another kind of object
                var arglist = _syntaxFactory.ArgumentList(
                                SyntaxFactory.OpenParenToken,
                                MakeSeparatedList<ArgumentSyntax>(args.ToArray()),
                                SyntaxFactory.CloseParenToken);

                expr = GenerateMethodCall(SystemQualifiedNames.Write, arglist);
                context.Put(GenerateExpressionStatement(expr, context));
            }
        }
        public override void ExitBlockStmt([NotNull] XP.BlockStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerBlock(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.end);
            StatementSyntax node = null;
            IToken token = context.Key;
            if (context.Key1 != null)
            {
                token = context.Key1.Token;
            }
            if (token != null)
            {
                switch (token.Type)
                {
                    case XP.SCOPE:
                        node = context.StmtBlk.Get<BlockSyntax>();
                        break;
                    case XP.LOCK:
                        node = MakeLock(context.Expr.Get<ExpressionSyntax>(),
                            context.StmtBlk.Get<BlockSyntax>(), token);
                        break;
                    case XP.UNSAFE:
                        node = _syntaxFactory.UnsafeStatement(attributeLists: default, token.SyntaxKeyword(),
                            context.StmtBlk.Get<BlockSyntax>());
                        break;
                    case XP.CHECKED:
                    case XP.UNCHECKED:
                        var kind = token.Type == XP.CHECKED ? SyntaxKind.CheckedStatement : SyntaxKind.UncheckedStatement;
                        node = _syntaxFactory.CheckedStatement(kind, attributeLists: default,
                            token.SyntaxKeyword(),
                            context.StmtBlk.Get<BlockSyntax>());
                        break;
                    case XP.FIXED:
                        node = _syntaxFactory.FixedStatement(attributeLists: default, token.SyntaxKeyword(),
                               SyntaxFactory.OpenParenToken,
                               context.VarDecl?.Get<VariableDeclarationSyntax>(),
                               SyntaxFactory.CloseParenToken,
                            context.StmtBlk.Get<BlockSyntax>());
                        break;
                    case XP.USING:
                        node = _syntaxFactory.UsingStatement(attributeLists: default,
                               awaitKeyword: context.a?.SyntaxKeyword(),
                               token.SyntaxKeyword(),
                               SyntaxFactory.OpenParenToken,
                               context.VarDecl?.Get<VariableDeclarationSyntax>(),
                               context.Expr?.Get<ExpressionSyntax>(),
                               SyntaxFactory.CloseParenToken,
                               context.StmtBlk.Get<BlockSyntax>());
                        break;
                    default:
                        // what else;
                        break;
                }
            }
            if (node != null)
            {
                context.Put(node);
            }
        }

        public override void ExitNopStmt([NotNull] XP.NopStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerNop(context.XsNode);
                return;
            }
            context.SetSequencePoint(context.end);
            context.Put(GenerateEmptyStatement());
        }

        #endregion
        #endregion
        #region Expressions
        #region Conditional Expressions
        public override void ExitCondAccessExpr([NotNull] XP.CondAccessExprContext context)
        {
#if false // nvk: check not needed because it is a separate rule now!
            switch (context.Right.Start.Type) {
                case XP.DOT:
                case XP.COLON:
                case XP.LBRKT:
                    break;
                default:
                    ParseErrors.Add(new ParseErrorData(context.Right.Start,ErrorCode.ERR_SyntaxError,"."));
                    break;
            }
#endif
            var (left, right) = context.XsOrigin != null
                ? CondAccessParts<XP.ExpressionContext>(context.XsOrigin)
                : (context.Left, context.Right);
            context.Put(_syntaxFactory.ConditionalAccessExpression(
                left.Get<ExpressionSyntax>(),
                SyntaxFactory.MakeToken(SyntaxKind.QuestionToken),
                right.Get<ExpressionSyntax>()
            ));
        }

        public override void ExitIif([NotNull] XP.IifContext context)
        {
            var (condContext, trueContext, falseContext) = context.XsOrigin != null
                ? IifParts(context.XsOrigin)
                : (context.Cond, context.TrueExpr, context.FalseExpr);
            ExpressionSyntax left;
            ExpressionSyntax right;
            if (trueContext == null)
            {
                // Harbour does not warn when NIL is missing
                left = GenerateMissingExpression(_options.Dialect != XSharpDialect.Harbour);
            }
            else
            {
                left = trueContext.Get<ExpressionSyntax>();
            }
            if (falseContext == null)
            {
                // Harbour does not warn when NIL is missing
                right = GenerateMissingExpression(_options.Dialect != XSharpDialect.Harbour);
            }
            else
            {
                right = falseContext.Get<ExpressionSyntax>();
            }
            context.Put(MakeConditional(condContext.Get<ExpressionSyntax>(), left, right));
        }

        #endregion

        #region Bound Expressions
        public override void ExitBoundAccessMember([NotNull] XP.BoundAccessMemberContext context)
        {
            var (exprContext, name) = context.XsOrigin != null
                ? BoundAccessMemberParts(context.XsOrigin)
                : (context.Expr, context.Name);
            context.Put(MakeSimpleMemberAccess(
                exprContext.Get<ExpressionSyntax>(),
                name.Get<SimpleNameSyntax>()));
        }

        public override void ExitBoundArrayAccess([NotNull] XP.BoundArrayAccessContext context)
        {
            var (exprContext, argListContext) = context.XsOrigin != null
                ? BoundArrayAccessParts(context.XsOrigin)
                : (context.Expr, context.ArgList);
            var args = argListContext?.Get<BracketedArgumentListSyntax>() ?? EmptyBracketedArgumentList();
            context.Put(_syntaxFactory.ElementAccessExpression(
                exprContext.Get<ExpressionSyntax>(), args));
        }

        public override void ExitBoundMethodCall([NotNull] XP.BoundMethodCallContext context)
        {
            var (exprContext, argListContext) = context.XsOrigin != null
                ? BoundMethodCallParts(context.XsOrigin)
                : (context.Expr, context.ArgList);
            var args = GetArguments(argListContext);
            context.HasRefArguments = HasRefArguments(args, context);
            context.Put(_syntaxFactory.InvocationExpression(
                exprContext.Get<ExpressionSyntax>(), args));
        }

        public override void ExitBoundCondAccessExpr([NotNull] XP.BoundCondAccessExprContext context)
        {
            var (left, right) = context.XsOrigin != null
                ? CondAccessParts<XP.BoundExpressionContext>(context.XsOrigin)
                : (context.Left, context.Right);
            context.Put(_syntaxFactory.ConditionalAccessExpression(
                left.Get<ExpressionSyntax>(),
                SyntaxFactory.MakeToken(SyntaxKind.QuestionToken),
                right.Get<ExpressionSyntax>()
            ));
        }

        public override void ExitBindMemberAccess([NotNull] XP.BindMemberAccessContext context)
        {
            var name = context.XsOrigin != null ? BindMemberName(context.XsOrigin) : context.Name;
            context.Put(_syntaxFactory.MemberBindingExpression(
                SyntaxFactory.DotToken,
                name.Get<SimpleNameSyntax>()));
        }

        public override void ExitBindArrayAccess([NotNull] XP.BindArrayAccessContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerBindArrayAccess(context.XsNode);
                return;
            }
            context.Put(_syntaxFactory.ElementBindingExpression(
                context.ArgList?.Get<BracketedArgumentListSyntax>() ?? EmptyBracketedArgumentList()
            ));
        }

        protected virtual XP.WithBlockContext FindWithBlock(XSharpParserRuleContext context)
        {
            bool hasFoundStatementBlock = false;
            var parent = context.Parent;
            while (parent is not null && parent is not XP.IEntityContext)
            {
                if (hasFoundStatementBlock)
                {
                    if (parent is XP.WithBlockContext wbc)
                    {
                        return wbc;
                    }
                }
                else if (parent is XP.StatementBlockContext)
                {
                    hasFoundStatementBlock = true;
                }
                parent = parent.Parent;
            }
            return null;
        }

        protected XP.CodeblockContext GetCodeBlock(XSharpParserRuleContext context)
        {
            var parent = context.Parent;
            while (parent != null && parent is not XP.IEntityContext)
            {
                if (parent is XP.CodeblockContext codeblock)
                {
                    return IsCodeblock(codeblock) ? codeblock : null;
                }
                parent = parent.Parent;
            }
            return null;
        }
        public override void EnterAccessMember([NotNull] XP.AccessMemberContext context)
        {
            base.EnterAccessMember(context);
            var cb = GetCodeBlock(context);
            var (expr, op, _) = context.XsOrigin != null ? AccessMemberParts(context.XsOrigin) : (context.Expr, context.Op, context.Name);
            if (CurrentMember != null && cb != null && HasThisReference(op, expr))
            {
                // there is a self or this prefix in the codeblock
                // we need to create a special variable for this
                CurrentMember.Data.HasThisInCodeBlock = true;
            }
        }
        public override void ExitAccessMember([NotNull] XP.AccessMemberContext context)
        {
            if (context.XsOrigin != null)
            {
                var (expr, op, name) = AccessMemberParts(context.XsOrigin);
                PutAccessMember(context, expr, op, name);
            }
            else
            {
                PutAccessMember(context, context.Expr, context.Op, context.Name);
            }
        }

        protected virtual void PutAccessMember(XP.AccessMemberContext context, XP.ExpressionContext exprContext, IToken op, XP.SimpleNameContext name)
        {
            if (op.Type == XP.COLONCOLON && exprContext == null)
            {
                context.Put(MakeSimpleMemberAccess(
                    GenerateSelf(),
                    name.Get<SimpleNameSyntax>()));
            }
            else if (exprContext == null)
            {
                // find surrounding WITH expression.
                var parent = FindWithBlock(context);
                if (parent is XP.WithBlockContext wb)
                {
                    var varName = GenerateSimpleName(wb.VarName);
                    context.Put(MakeSimpleMemberAccess(varName, name.Get<SimpleNameSyntax>()));
                }
                else if (_options.Dialect == XSharpDialect.FoxPro && _options.HasOption(CompilerOption.LateBinding, context, PragmaOptions))
                {
                    // replace the lhs with a call to a special runtime function
                    ExpressionSyntax expr = GenerateMethodCall(ReservedNames.FoxGetWithExpression, true);
                    expr = MakeSimpleMemberAccess(expr, name.Get<SimpleNameSyntax>());
                    expr = expr.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.WRN_MissingWithStatement));
                    context.Put(expr);
                }
                else
                {
                    var expr = GenerateLiteral(0);
                    if (_options.Dialect == XSharpDialect.FoxPro)
                    {
                        expr = expr.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_FoxMissingWithStatement));
                    }
                    else
                    {
                        expr = expr.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_MissingWithStatement));
                    }
                    context.Put(expr);
                }
            }
            else
            {
                // When AllowDotForInstanceMembers
                if (op.Type == XP.DOTCOLON || op.Type == XP.COLON ||
                    _options.HasOption(CompilerOption.AllowDotForInstanceMembers, context, PragmaOptions))
                {
                    var left = exprContext.Get<ExpressionSyntax>();
                    var cb = GetCodeBlock(context);
                    if (CurrentMember != null && cb != null && HasThisReference(op, exprContext) && CurrentMember.Data.HasThisInCodeBlock)
                    {
                        left = GenerateSimpleName(XSharpSpecialNames.This);
                    }
                    context.Put(MakeSimpleMemberAccess(left, name.Get<SimpleNameSyntax>()));
                }
                else if (exprContext.Get<ExpressionSyntax>() is NameSyntax)
                {
                    context.Put(_syntaxFactory.QualifiedName(
                        exprContext.Get<NameSyntax>(),
                        SyntaxFactory.DotToken,
                        name.Get<SimpleNameSyntax>()));
                }
                else
                {
                    context.Put(MakeSimpleMemberAccess(exprContext.Get<ExpressionSyntax>(), name.Get<SimpleNameSyntax>()));
                }
            }
            return;
        }
        protected virtual void ImplementSpecialLocals(XP.IMemberWithBodyContext context, SyntaxListBuilder<StatementSyntax> stmts)
        {
            if (context.Data.HasThisInCodeBlock)
            {
                // Add local Xs$This and assign SELF
                var thisdecl = GenerateLocalDecl(XSharpSpecialNames.This, ObjectType, GenerateSelf());
                thisdecl.XGenerated = true;
                stmts.Add(thisdecl);
            }
        }
        public override void ExitAccessMemberWith([NotNull] XP.AccessMemberWithContext context)
        {
            var expr = context.Right.Get<ExpressionSyntax>();
            var e = _syntaxFactory.ParenthesizedLambdaExpression(
                attributeLists: default, //TODO nvk
                modifiers: default,
                returnType: null, // TODO nvk
                parameterList: MakeParameterList(new List<ParameterSyntax>() { MakeParameter("__this", null) }),
                arrowToken: SyntaxFactory.MakeToken(SyntaxKind.EqualsGreaterThanToken),
                block: null,
                expressionBody: expr);
            context.Put(_syntaxFactory.InvocationExpression(e, MakeArgumentList(MakeArgument(context.Left.Get<ExpressionSyntax>()))));
        }
        #endregion

        #region Common Expressions
        public override void ExitExpressionList([NotNull] XP.ExpressionListContext context)
        {
            var stmts = _pool.Allocate<StatementSyntax>();
            foreach (var eCtx in context._Exprs)
            {
                stmts.Add(GenerateExpressionStatement(eCtx.Get<ExpressionSyntax>(), context));
            }
            context.PutList(stmts.ToList());
            _pool.Free(stmts);
        }

        public override void ExitPostfixExpression([NotNull] XP.PostfixExpressionContext context)
        {
            if (context.XsOrigin != null)
            {
                var (expr, op) = PostfixParts(context.XsOrigin);
                PutPostfixExpression(context, expr, op);
            }
            else
            {
                PutPostfixExpression(context, context.Expr, context.Op);
            }
        }

        protected virtual void PutPostfixExpression(XP.PostfixExpressionContext context, XP.ExpressionContext expr, IToken op)
        {
            context.Put(_syntaxFactory.PostfixUnaryExpression(
                op.ExpressionKindPostfixOp(),
                expr.Get<ExpressionSyntax>(),
                op.SyntaxOp()));
        }

        public override void ExitPrefixExpression([NotNull] XP.PrefixExpressionContext context)
        {
            if (context.XsOrigin != null)
            {
                var (op, expr) = PrefixParts(context.XsOrigin);
                PutPrefixExpression(context, op, expr);
            }
            else
            {
                PutPrefixExpression(context, context.Op, context.Expr);
            }
        }

        protected virtual void PutPrefixExpression(XP.PrefixExpressionContext context, IToken op, XP.ExpressionContext expr)
        {
            // Note
            // in VO ~is XOR for binary expressions and bitwise negation (ones complement) for unary expressions
            // in C# ^is XOR and ~is Bitwise negation (ones complement)
            // SyntaxPrefixOp() takes care of the Unary operators
            if (CurrentMember != null && op.Type == XP.ADDROF)
            {
                CurrentMember.Data.HasAddressOf = true;
            }

            context.Put(_syntaxFactory.PrefixUnaryExpression(
                op.ExpressionKindPrefixOp(),
                op.SyntaxPrefixOp(),
                expr.Get<ExpressionSyntax>()));
        }

        public override void ExitBinaryExpression([NotNull] XP.BinaryExpressionContext context)
        {
            if (context.XsOrigin != null)
            {
                var (left, op, gt, right) = BinaryParts(context.XsOrigin);
                PutBinaryExpression(context, left, op, gt, right);
            }
            else
            {
                PutBinaryExpression(context, context.Left, context.Op, context.Gt, context.Right);
            }
        }

        /// <summary>
        /// A binary expression from its operands and operator; <paramref name="gt"/> is the second '>' of a right shift written as
        /// two tokens, else null.
        /// </summary>
        protected virtual void PutBinaryExpression(XP.BinaryExpressionContext context, XP.ExpressionContext leftContext, IToken op, IToken gt,
            XP.ExpressionContext rightContext)
        {
            // when /vo12 is used then for the types .DIV add conversion for the LHS and RHS to Double
            var left = leftContext.Get<ExpressionSyntax>();
            var right = rightContext.Get<ExpressionSyntax>();
            switch (op.Type)
            {
                case XP.EXP:
                    var expr = GenerateMethodCall(SystemQualifiedNames.Pow,
                        _syntaxFactory.ArgumentList(SyntaxFactory.OpenParenToken,
                            MakeSeparatedList(MakeArgument(left),
                                MakeArgument(right)),
                            SyntaxFactory.CloseParenToken));
                    //expr.XNoTypeWarning = true;
                    context.Put(expr);

                    break;
                case XP.SUBSTR:
                    // Convert LHS $ RHS to RHS:IndexOf(LHS) >= 0
                    // but since they both can be NULL add a condition:
                    // LHS == NULL ? FALSE: RHS:IndexOf(LHS)

                    var condition = _syntaxFactory.BinaryExpression(SyntaxKind.EqualsExpression, left,
                        SyntaxFactory.MakeToken(SyntaxKind.EqualsEqualsToken), GenerateLiteralNull());
                    var indexof = _syntaxFactory.ConditionalAccessExpression(
                                    right,
                                    SyntaxFactory.MakeToken(SyntaxKind.QuestionToken),
                                    _syntaxFactory.InvocationExpression(_syntaxFactory.MemberBindingExpression(SyntaxFactory.DotToken, GenerateSimpleName("IndexOf")),
                                     MakeArgumentList(MakeArgument(left))));
                    var rhsExp = _syntaxFactory.BinaryExpression(SyntaxKind.GreaterThanExpression, indexof,
                                SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken),
                                GenerateLiteral("-1", -1));

                    var exp = MakeConditional(condition, GenerateLiteral(false), rhsExp);

                    context.Put(exp);
                    break;
                case XP.GT:
                    if (gt == null)     // Normal Greater than
                        goto default;

                    SyntaxToken token = GetRShiftToken(op, gt);
                    right = MakeCastTo(IntType, right, true);
                    context.Put(_syntaxFactory.BinaryExpression(
                        SyntaxKind.RightShiftExpression,
                        left,
                        token,
                        right));

                    break;
                case XP.RSHIFT:
                case XP.LSHIFT:
                    right = MakeCastTo(IntType, right, true);
                    goto default;
                case XP.DOTDOT:
                    context.Put(_syntaxFactory.RangeExpression(
                        leftContext?.Get<ExpressionSyntax>(),
                        op.SyntaxOp(),
                        rightContext?.Get<ExpressionSyntax>()));
                    break;
                default:
                    // Note
                    // in VO ~is XOR for binary expressions and bitwise negation for unary expressions
                    // in C# ^is XOR and ~is Bitwise negation
                    // SyntaxOp() takes care of the Binary Operators
                    context.Put(_syntaxFactory.BinaryExpression(
                        op.ExpressionKindBinaryOp(),
                        left,
                        op.SyntaxOp(),
                        right));
                    break;
            }
        }

        public override void ExitAssignmentExpression([NotNull] XP.AssignmentExpressionContext context)
        {
            if (context.XsOrigin != null)
            {
                var (left, op, right) = AssignmentParts(context.XsOrigin);
                PutAssignmentExpression(context, left, op, right);
            }
            else
            {
                PutAssignmentExpression(context, context.Left, context.Op, context.Right);
            }
        }

        protected virtual void PutAssignmentExpression(XP.AssignmentExpressionContext context, XP.ExpressionContext left, IToken op,
            XP.ExpressionContext right)
        {
            var lhs = left.Get<ExpressionSyntax>();
            var rhs = right.Get<ExpressionSyntax>();
            switch (op.Type)
            {
                case XSharpParser.ASSIGN_EXP:
                    var args = MakeArgumentList(MakeArgument(lhs), MakeArgument(rhs));
                    rhs = GenerateMethodCall(SystemQualifiedNames.Pow, args);
                    context.Put(MakeSimpleAssignment(lhs, rhs));
                    break;
                case XSharpParser.ASSIGN_LSHIFT:
                case XSharpParser.ASSIGN_RSHIFT:
                    rhs = MakeCastTo(IntType, rhs, true);
                    goto default;
                default:
                    context.Put(_syntaxFactory.AssignmentExpression(
                        op.ExpressionKindBinaryOp(),
                        lhs,
                        op.SyntaxOp(),
                        rhs));
                    break;
            }
        }

        public override void ExitPrimaryExpression([NotNull] XP.PrimaryExpressionContext context)
        {
            context.Put(context.Expr.Get<CSharpSyntaxNode>());
        }

        public override void ExitCheckedExpression([NotNull] XP.CheckedExpressionContext context)
        {
            var (keyword, operand) = context.XsOrigin != null ? CheckedParts(context.XsOrigin) : (context.ch, context.Expr);
            var expr = MakeChecked(operand.Get<ExpressionSyntax>(), keyword.Type == XP.CHECKED);
            context.Put(expr);
        }

        private bool GenerateAltD(XP.MethodCallContext context, XP.ArgumentListContext argListContext)
        {
            // Pseudo function AltD()
            ArgumentListSyntax argList = GetArguments(argListContext);
            var stmt = GenerateExpressionStatement(GenerateMethodCall(SystemQualifiedNames.DebuggerBreak, argList), context);
            var cond = MakeSimpleMemberAccess(
                        GenerateQualifiedName(SystemQualifiedNames.Debugger),
                        GenerateSimpleName("IsAttached"));
            context.Put(GenerateIfStatement(cond, stmt));
            return true;
        }

        private bool GenerateGetInst(XP.MethodCallContext context, XP.ArgumentListContext argListContext)
        {
            // Pseudo function _GetInst()
            ArgumentListSyntax argList = GetArguments(argListContext);
            ExpressionSyntax expr;
            if (argList.Arguments.Count != 0)
            {
                context.Put(GenerateLiteral(0).WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_BadArgCount, "_getInst", argList.Arguments.Count)));
                return true;
            }

            TypeSyntax globaltype = GenerateQualifiedName(GlobalClassName);
            expr = MakeTypeOf(globaltype);

            expr = MakeSimpleMemberAccess(expr, GenerateSimpleName("Module"));
            argList = MakeArgumentList(MakeArgument(expr));
            expr = GenerateMethodCall(SystemQualifiedNames.GetHInstance, argList);
            context.Put(expr);
            return true;
        }

        private bool GenerateChr(XP.MethodCallContext context, XP.ExpressionContext exprContext, XP.ArgumentListContext argListContext)
        {
            // Pseudo function _Chr and Chr()
            ArgumentListSyntax argList = GetArguments(argListContext);
            ExpressionSyntax expr;
            int count = 0;
            if (argListContext != null)
            {
                count = argList.Arguments.Count;
            }
            if (count != 1)
            {
                expr = exprContext.Get<ExpressionSyntax>();
                string name = string.Empty;
                if (expr is IdentifierNameSyntax ins)
                {
                    name = ins.Identifier.Text;
                }
                else if (expr is GenericNameSyntax gns)
                {
                    name = gns.Identifier.Text;
                }

                context.Put(GenerateLiteral(0).WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_BadArgCount, name, count)));
                return true;
            }
            var arg = argList.Arguments[0];
            var exp = arg.Expression;
            var lit = exp.XNode.ContextOf().GetLiteralToken();
            bool resolvelater = false;
            if (lit != null && (lit.Type == XP.INT_CONST || lit.Type == XP.HEX_CONST || lit.Type == XP.BIN_CONST))
            {
                // get number and create a string literal value
                var value = lit.SyntaxLiteralValue(_options);
                Int64 number = Convert.ToInt64(value.Value);
                char ch = ' ';
                bool overflow = false;
                if (number < UInt16.MaxValue)
                    ch = (char)number;
                else
                    overflow = true;
                var literal = GenerateLiteral(ch.ToString());
                if (overflow)
                {
                    literal = literal.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_IntOverflow));
                }
                if (number >= 0 && number <= 127)	// Also allow Chr(0)
                {
                    context.Put(literal);
                    return true;
                }
                else if (CurrentEntity is XP.VodefineContext)
                {
                    if (!overflow)
                    {
                        literal = literal.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.WRN_ChrInDefine));
                    }
                    context.Put(literal);
                    return true;
                }
            }
            else
            {
                resolvelater = true;
            }
            ExpressionSyntax mcall;
            if (_options.HasRuntime)
            {
                mcall = GenerateMethodCall(XSharpQualifiedFunctionNames.Chr, argList);
            }
            else
            {
                mcall = GenerateMethodCall(exprContext.GetText(), argList);
            }
            mcall.XIsChr = resolvelater;
            context.Put(mcall);
            return true;
        }

        public override void ExitStackAllocExpression([NotNull] XP.StackAllocExpressionContext context)
        {
            var expr = context.XsOrigin != null ? StackAllocOperand(context.XsOrigin) : context.Expr;
            if (expr is XP.PrimaryExpressionContext prim)
            {
                switch (prim.Expr)
                {
                    case XP.LiteralArrayExpressionContext lit:
                        {
                            var litArray = lit.LiteralArray;
                            if (litArray.Type != null)
                            {
                                var acs = litArray.Get<ArrayCreationExpressionSyntax>();
                                var saexpr = _syntaxFactory.StackAllocArrayCreationExpression(
                                    SyntaxFactory.MakeToken(SyntaxKind.StackAllocKeyword), acs.Type, acs.Initializer);
                                context.Put(saexpr);
                                return;
                            }
                            else
                            {
                                var iacs = litArray.Get<ImplicitArrayCreationExpressionSyntax>();
                                var saexpr = _syntaxFactory.ImplicitStackAllocArrayCreationExpression(
                                SyntaxFactory.MakeToken(SyntaxKind.StackAllocKeyword), iacs.OpenBracketToken, iacs.CloseBracketToken, iacs.Initializer);
                                context.Put(saexpr);
                                return;
                            }
                        }
                    case XP.CtorCallContext ctor when ctor.Type is XP.ArrayDatatypeContext adtc:
                        {
                            var ace = ctor.Get<ArrayCreationExpressionSyntax>();
                            var saexpr = _syntaxFactory.StackAllocArrayCreationExpression(
                                SyntaxFactory.MakeToken(SyntaxKind.StackAllocKeyword), ace.Type, ace.Initializer);
                            context.Put(saexpr);
                            return;
                        }
                }
            }
            var res = GenerateLiteral(0).WithAdditionalDiagnostics(
                new SyntaxDiagnosticInfo(ErrorCode.ERR_InvalidStackAlloc));
            context.Put(res);
            return;
        }

        public override void ExitMethodCall([NotNull] XP.MethodCallContext context)
        {
            if (context.XsOrigin != null)
            {
                var (exprContext, argListContext) = MethodCallParts(context.XsOrigin);
                PutMethodCall(context, exprContext, argListContext);
            }
            else
            {
                PutMethodCall(context, context.Expr, context.ArgList);
            }
        }

        protected virtual void PutMethodCall(XP.MethodCallContext context, XP.ExpressionContext exprContext, XP.ArgumentListContext argListContext)
        {
            var expr = exprContext.Get<ExpressionSyntax>();
            string name = String.Empty;
            if (expr is IdentifierNameSyntax ins)
            {
                name = ins.Identifier.Text.ToUpperInvariant();
            }
            else if (expr is GenericNameSyntax gns)
            {
                name = gns.Identifier.Text.ToUpperInvariant();
            }
            switch (name)
            {
                case XSharpIntrinsicNames.AltD:
                    if (GenerateAltD(context, argListContext))
                        return;
                    break;
                case XSharpIntrinsicNames.GetInst:
                    if (GenerateGetInst(context, argListContext))
                        return;
                    break;
                case XSharpIntrinsicNames.Chr:
                case XSharpIntrinsicNames._Chr:
                    if (GenerateChr(context, exprContext, argListContext))
                        return;
                    break;
            }
            ArgumentListSyntax argList = GetArguments(argListContext);
            context.HasRefArguments = HasRefArguments(argList, context);
            context.Put(_syntaxFactory.InvocationExpression(expr, argList));

        }
        protected bool HasRefArguments(ArgumentListSyntax list, XSharpParserRuleContext context)
        {
            // Check for parameters by reference
            for (int i = 0; i < list.Arguments.Count; i++)
            {
                var arg = list.Arguments[i];
                if ((arg.Expression is PrefixUnaryExpressionSyntax pes
                    && pes.Kind == SyntaxKind.AddressOfExpression
                    && _options.HasOption(CompilerOption.ImplicitCastsAndConversions, context, PragmaOptions))
                    || arg.RefKindKeyword != null)
                {
                    return true;
                }
            }
            return false;
        }

        public override void ExitDoStmt([NotNull] XP.DoStmtContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerDo(context.XsNode);
                return;
            }
            var name = context.Id.Id.GetText();
            var isAmp = context.Amp != null;
            ArgumentListSyntax argList = GetArguments(context.ArgList);
            // DO .. WITH ...,... passes arguments by reference
            if (argList.Arguments.Count > 0 || isAmp)
            {
                var newargs = new List<ArgumentSyntax>();
                for (int iArg = 0; iArg < argList.Arguments.Count; iArg++)
                {
                    var arg = argList.Arguments[iArg];
                    var exp = arg.Expression;
                    if (exp is IdentifierNameSyntax)
                    {
                        arg = MakeArgument(exp, true);
                        context.HasRefArguments = true;
                    }
                    newargs.Add(arg);
                }
                if (isAmp)
                {
                    var funcName = MakeArgument(context.Id.Get<ExpressionSyntax>());
                    newargs.Insert(0, funcName);
                    name = ReservedNames.CallClipFunc;
                }
                argList = MakeArgumentList(newargs.ToArray());
                if (context.ArgList != null)
                {
                    context.ArgList.Put(argList);
                }
            }

            var expr = GenerateMethodCall(name, argList);
            context.Put(GenerateExpressionStatement(expr, context));
        }
        public override void ExitCtorCall([NotNull] XP.CtorCallContext context)
        {
            var (typeContext, argListContext, initContext) = context.XsOrigin != null ? CtorCallParts(context.XsOrigin) : (context.Type, context.ArgList, context.Init);
            if (!(typeContext is XP.ArrayDatatypeContext))
            {
                var type = typeContext.Get<TypeSyntax>();
                ArgumentListSyntax argList = GetArguments(argListContext);
                InitializerExpressionSyntax init = null;
                context.HasRefArguments = HasRefArguments(argList, context);
                if (initContext != null)
                {
                    init = initContext.Get<InitializerExpressionSyntax>();
                }
                if (type.ToString() == "_")
                {
                    context.Put(_syntaxFactory.ImplicitObjectCreationExpression(SyntaxFactory.MakeToken(SyntaxKind.NewKeyword), argList, init));
                }
                else
                {
                    context.Put(CreateObject(type, argList, init));
                }
            }
            else
            {
                var type = (typeContext as XP.ArrayDatatypeContext).TypeName.Get<TypeSyntax>();
                var arrayType = typeContext.Get<ArrayTypeSyntax>();
                var rankSpecifiers = new ArrayRankSpecifierSyntax[arrayType.RankSpecifiers.Count];
                for (int i = 0; i < rankSpecifiers.Length; i++)
                {
                    rankSpecifiers[i] = arrayType.RankSpecifiers[i];
                }
                int ranks = rankSpecifiers[0].Sizes.Count;
                if (ranks == 1 && rankSpecifiers[0].Sizes[0] is OmittedArraySizeExpressionSyntax)
                {
                    if (argListContext.IsMissing)
                    {
                        ParseErrors.Add(new ParseErrorData(typeContext, ErrorCode.ERR_MissingArraySize));
                    }
                }
                // an argument list from the new tree has an origin when it has arguments; an empty one keeps its empty argument
                var sizeContexts = argListContext?.XsOrigin != null ? ArgumentContexts<XP.NamedArgumentContext>(argListContext.XsOrigin) : argListContext?._Args;
                if (ranks != sizeContexts?.Count)
                    ParseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_BadCtorArgCount, typeContext.GetText(), sizeContexts?.Count ?? 0));
                var sizes = _pool.AllocateSeparated<ExpressionSyntax>();
                if (sizeContexts != null)
                {
                    foreach (var size in sizeContexts)
                    {
                        var (name, refOut, expr) = size.XsOrigin != null ? ArraySizeParts(size.XsOrigin) : (size.Name, size.RefOut, size.Expr);
                        if (name != null)
                            ParseErrors.Add(new ParseErrorData(size, ErrorCode.ERR_UnexpectedNamedArgument, name.GetText()));
                        if (refOut != null)
                            ParseErrors.Add(new ParseErrorData(size, ErrorCode.ERR_BadMemberFlag, refOut.Text));
                        if (sizes.Count > 0)
                            sizes.AddSeparator(SyntaxFactory.CommaToken);
                        sizes.Add(expr.Get<ExpressionSyntax>());
                    }
                }
                rankSpecifiers[0] = _syntaxFactory.ArrayRankSpecifier(
                            SyntaxFactory.OpenBracketToken,
                            sizes,
                            SyntaxFactory.CloseBracketToken);
                _pool.Free(sizes);
                context.Put(_syntaxFactory.ArrayCreationExpression(SyntaxFactory.MakeToken(SyntaxKind.NewKeyword),
                    _syntaxFactory.ArrayType(type, MakeList(rankSpecifiers)),
                    context.Init?.Get<InitializerExpressionSyntax>() ?? null));
            }
        }

        public override void ExitDelegateCtorCall([NotNull] XP.DelegateCtorCallContext context)
        {
            var (typeContext, objContext, funcContext) = context.XsOrigin != null ? DelegateCtorCallParts(context.XsOrigin) : (context.Type, context.Obj, context.Func);
            if (((objContext as XP.PrimaryExpressionContext)?.Expr as XP.LiteralExpressionContext)?.Literal.Token.Type == XP.NULL)
            {
                context.Put(MakeCastTo(typeContext.Get<TypeSyntax>(), funcContext.Get<NameSyntax>()));
            }
            else
            {
                var fobj = objContext.Get<ExpressionSyntax>();
                SimpleNameSyntax fname;
                if (funcContext.CsNode is SimpleNameSyntax)
                {
                    fname = funcContext.Get<SimpleNameSyntax>();
                }
                else
                {
                    var fCtx = funcContext as XP.QualifiedNameContext;
                    if (fCtx != null)
                    {
                        fobj = MakeCastTo(fCtx.Left.Get<NameSyntax>(), fobj);
                        fname = fCtx.Right.Get<SimpleNameSyntax>();
                    }
                    else
                    {
                        fname = _syntaxFactory.IdentifierName(SyntaxFactory.MakeIdentifier("<missing>"));
                        ParseErrors.Add(new ParseErrorData(fCtx, ErrorCode.ERR_IdentifierExpected));
                    }
                }
                context.Put(MakeCastTo(
                    typeContext.Get<TypeSyntax>(),
                    MakeSimpleMemberAccess(fobj, fname)
                    ));
            }
        }

        public override void ExitArrayAccess([NotNull] XP.ArrayAccessContext context)
        {
            if (context.XsOrigin != null)
            {
                var (exprContext, argListContext) = ArrayAccessParts(context.XsOrigin);
                PutArrayAccess(context, exprContext, argListContext);
            }
            else
            {
                PutArrayAccess(context, context.Expr, context.ArgList);
            }
        }

        protected virtual void PutArrayAccess(XP.ArrayAccessContext context, XP.ExpressionContext exprContext, XP.BracketedArgumentListContext argListContext)
        {
            var expr = exprContext.Get<ExpressionSyntax>();
            BracketedArgumentListSyntax argList;
            if (argListContext != null)
            {
                argList = argListContext.Get<BracketedArgumentListSyntax>();
            }
            else
            {
                var openBracket = SyntaxFactory.OpenBracketToken;
                var closeBracket = SyntaxFactory.CloseBracketToken;
                var args = default(SeparatedSyntaxList<ArgumentSyntax>);
                argList = _syntaxFactory.BracketedArgumentList(openBracket, args, closeBracket);
            }
            context.Put(_syntaxFactory.ElementAccessExpression(expr, argList));
        }

        public override void ExitNameExpression([NotNull] XP.NameExpressionContext context)
        {
            var name = context.XsOrigin != null ? SimpleNamePart(context.XsOrigin) : context.Name;
            ExpressionSyntax expr = name.Get<NameSyntax>();
            context.Put(expr);
        }

        public override void ExitIifExpression([NotNull] XP.IifExpressionContext context)
        {
            var iif = context.XsOrigin != null ? IifOf(context.XsOrigin) : context.Expr;
            context.Put(iif.Get<ExpressionSyntax>());
        }

        private bool HandleTupleAssignmentExpression([NotNull] XP.ParenExpressionContext context, IList<XP.ExpressionContext> exprs)
        {
            if (context.Parent.Parent is XP.AssignmentExpressionContext aec && aec.Left is XP.PrimaryExpressionContext pec && pec.Expr == context)
            {
                // if this is something like (a,b) := SomeTuple
                // then convert this to a tuple expression
                // requirements
                // paren expr = Left hand side of assignment
                // each expression inside the parens is a NameExpression

                var args = _pool.AllocateSeparated<ArgumentSyntax>();
                bool IsDesignation = true;
                foreach (var expr in exprs)
                {
                    if (args.Count > 0)
                        args.AddSeparator(SyntaxFactory.CommaToken);
                    if (expr is XP.PrimaryExpressionContext pec2 && pec2.Expr is XP.NameExpressionContext nec)
                    {
                        args.Add(MakeArgument(nec.Get<ExpressionSyntax>()));
                    }
                    else
                    {
                        IsDesignation = false;
                        break;
                    }
                }
                var list = args.ToList();
                _pool.Free(args);
                if (IsDesignation)
                {
                    context.Put(_syntaxFactory.TupleExpression(SyntaxFactory.OpenParenToken, list, SyntaxFactory.CloseParenToken));
                    return true;
                }
            }
            return false;
        }

        public override void ExitParenExpression([NotNull] XP.ParenExpressionContext context)
        {
            PutParenExpression(context, context.XsOrigin != null ? ParenExpressions(context.XsOrigin) : context._Exprs);
        }

        /// <summary>A parenthesized expression from the expressions inside the parentheses.</summary>
        private void PutParenExpression(XP.ParenExpressionContext context, IList<XP.ExpressionContext> exprs)
        {
            var last = exprs.Count == 0 ? null : exprs[exprs.Count - 1];
            if (exprs.Count == 1)
            {
                context.Put(_syntaxFactory.ParenthesizedExpression(
                    SyntaxFactory.OpenParenToken,
                    last.Get<ExpressionSyntax>(),
                    SyntaxFactory.CloseParenToken));
            }
            else
            {
                if (HandleTupleAssignmentExpression(context, exprs))
                    return;
                if (_options.ModernSyntax)
                {
                    // we do not allow parenthesized expression list with the modern syntax
                    var node = last.Get<ExpressionSyntax>();
                    node = node.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ParenthesizedExpressionList));
                    context.Put(node);
                    return;
                }
                // move the expressions into a local function
                // and call this local function here
                var statements = new List<StatementSyntax>();
                bool usesDiscard = false;
                ExpressionSyntax expr;
                // create statements too so we can set breakpoint info
                var decl = GenerateLocalDecl("_", ObjectType);
                statements.Add(decl);
                var name = GenerateSimpleName("_");
                statements.Add(GenerateExpressionStatement(MakeSimpleAssignment(name, GenerateLiteralNull()), context));
                foreach (var e in exprs)
                {
                    StatementSyntax stmt = null;
                    expr = e.Get<ExpressionSyntax>();
                    var stmtctx = new XP.StatementContext(context, 0);
                    stmtctx.Start = e.Start;
                    stmtctx.Stop = e.Stop;

                    if (e == last)
                    {
                        var ctx = new XP.ReturnStmtContext(stmtctx) { Expr = e };
                        stmt = GenerateReturn(expr);
                        ctx.Put(stmt);
                        stmtctx = ctx;
                    }
                    else
                    {
                        var ctx = new XP.ExpressionStmtContext(stmtctx);
                        ctx._Exprs.Add(e);
                        switch (expr)
                        {
                            case BinaryExpressionSyntax _:
                            case InvocationExpressionSyntax _:
                            case PostfixUnaryExpressionSyntax _:
                            case PrefixUnaryExpressionSyntax _:
                            case AssignmentExpressionSyntax _:
                                break;
                            case LiteralExpressionSyntax _:
                                expr = null;
                                break;
                            default:
                                usesDiscard = true;
                                expr = MakeSimpleAssignment(name, expr);
                                break;
                        }
                        if (expr != null)
                        {
                            stmt = GenerateExpressionStatement(expr, context);

                            ctx.Put(stmt);
                            stmtctx = ctx;
                        }
                    }
                    if (stmt != null)
                    {
                        stmtctx.SetSequencePoint(e.Start);
                        statements.Add(stmt);
                    }
                }
                if (!usesDiscard)
                {
                    statements.RemoveAt(1);
                    statements.RemoveAt(0);
                }
                var mods = TokenList(SyntaxKind.PrivateKeyword);
                IList<object> localFunctions;
                if (CurrentEntity is XP.IBodyWithLocalFunctions ieb)
                {
                    if (ieb.LocalFunctions == null)
                    {
                        ieb.LocalFunctions = new List<object>();
                    }
                    localFunctions = ieb.LocalFunctions;
                }
                else
                {
                    localFunctions = new List<object>();
                }
                string sname;
                if (_options.MacroScript || _options.Kind == SourceCodeKind.Script)
                    sname = "Xs$macro";
                else
                    sname = CurrentEntity.ShortName;

                var fname = sname + XSharpSpecialNames.ParenExprSuffix + (localFunctions.Count + 1).ToString();
                var id = SyntaxFactory.MakeIdentifier(fname);
                var parnames = new List<string>();
                var paramlist = new List<ParameterSyntax>();
                // When the paren expression is part of a codeblock then we must pass the codeblock parameters.
                // an example from user code (yes I told them that this is UGLY code, all these late bound member accesses)
                /*
                    aEval(aoS, {|x|if(x:Status = SS_ASSIGNED .or. x:Status = SS_ACTIVE .and. !empty(x:ConsolRef),;
                      (nSaving := if(x:NewPrice <> 0, x:OrigPrice - x:NewPrice, 0),;
                      nTotalSaving += nSaving,;
                      aadd(aAATable,{x:ConsolRef, x:SiteGroup, x:Booker, x:ShipToCountry,;
                      x:LatLongSource, DistanceString(x:DistanceA), DistanceString(x:DistanceB),;
                      x:BookerRef, x:InfodisRef, str(x:Weight,5,0), str(x:Ldm,5,2), x:ShipToZip, x:ShipTo,;
                      x:CarrierRequested, DateTime2Str(x:PickupRequested), DateTime2Str(x:DeliveryRequested),;
                      x:Carrier, x:TransportMode, DateTime2Str(x:PickupPlanned), DateTime2Str(x:DeliveryPlanned),;
                      if(x:CarrierRequested <> x:Carrier, 'C',''),;
                      if(x:PickupPlanned < x:PickupRequested, '-', if(x:PickupPlanned > x:PickupRequested, '+', '')),;
                      if(x:DeliveryPlanned < x:DeliveryRequested, '-', if(x:DeliveryPlanned > x:DeliveryRequested, '+', '')),;
                      x:ReasonEarlier, MonthDeviation(x:DeliveryRequested, x:DeliveryPlanned),;
                      AmountString(x:OrigPrice), AmountString(x:NewPrice), AmountString(nSaving)})), nil)})
                 */
                // testcase R759 is simpler and looks like this.
                // LOCAL aValues := { } AS ARRAY
                // LOCAL aRes    := { } AS ARRAY
                // AADD(aValues, NIL)
                // AADD(aValues, 100)
                // AEval(aValues, {|x,y,z| AAdd(aRes, iif (IsNil(x), (y := 10, z := 32, x := y + z), x))})
                // xAssert(ALen(aRes) == 2)
                // xAssert(aRes[1] == 42)
                // xAssert(aRes[2] == 100)
                // note that the y parameter in the codeblock gets initialized by AEVal() with the row number of the line in aValues that
                // is evaluated, so 1 and 2 in this example.
                if (context.IsInLambdaOrCodeBlock())
                {
                    var cbc = context.GetParentCodeBlock();
                    foreach (var (parId, parType) in CodeblockParameters(cbc))
                    {
                        var par = parId.GetText();
                        parnames.Add(par);
                        paramlist.Add(MakeParameter(par, parType != null ? parType.Get<TypeSyntax>() : DefaultType(), true));
                    }
                }
                var func = _syntaxFactory.LocalFunctionStatement(
                                    attributeLists: default,
                                    mods,
                                    DefaultType(),
                                    id,
                                    typeParameterList: null,
                                    parameterList: MakeParameterList(paramlist),
                                    constraintClauses: default,
                                    MakeBlock(statements),
                                    expressionBody: null,
                                    SyntaxFactory.SemicolonToken);
                localFunctions.Add(func);

                if (parnames.Count > 0)
                {
                    var margs = new List<ArgumentSyntax>();
                    foreach (var parname in parnames)
                    {
                        // make sure we pass the parameters by reference

                        margs.Add(MakeArgument(GenerateSimpleName(parname), true));
                    }
                    var arglist = MakeArgumentList(margs.ToArray());
                    expr = GenerateMethodCall(fname, arglist, false);
                }
                else
                {
                    expr = GenerateMethodCall(fname, false);
                }
                context.Put(_syntaxFactory.ParenthesizedExpression(
                    SyntaxFactory.OpenParenToken,
                    expr,
                    SyntaxFactory.CloseParenToken));

            }
        }

        public override void ExitIntrinsicExpression([NotNull] XP.IntrinsicExpressionContext context)
        {
            var (op, exprs, firstComma) = IntrinsicParts(context);
            var kind = op.ExpressionKindBinaryOp();
            var syntax = op.SyntaxOp();
            if (kind == SyntaxKind.BitwiseNotExpression)
            {
                if (exprs.Count > 1)
                {
                    ParseErrors.Add(new ParseErrorData(firstComma, ErrorCode.ERR_CloseParenExpected));
                }
                context.Put(_syntaxFactory.PrefixUnaryExpression(
                    kind,
                    syntax,
                    exprs[0].Get<ExpressionSyntax>()));
            }
            else
            {
                var e = exprs[0].Get<ExpressionSyntax>();
                if (exprs.Count > 1)
                {
                    for (int i = 1; i < exprs.Count; i++)
                    {
                        e = _syntaxFactory.BinaryExpression(kind,
                                                            e,
                                                            syntax,
                                                            exprs[i].Get<ExpressionSyntax>());
                    }
                    context.Put(e);
                }
                else
                {
                    context.Put(e);
                    ParseErrors.Add(new ParseErrorData(op, ErrorCode.ERR_MissingArgument));
                }
            }
        }

        public override void ExitTypeCheckExpression([NotNull] XP.TypeCheckExpressionContext context)
        {
            var (op, not, isNull, type, id, operand) = context.XsOrigin != null ? TypeCheckParts(context.XsOrigin) :
                (context.Op, context.Not, context.Null, context.Type, context.Id, context.Expr);
            if (op.Type == XP.IS)
            {
                if (isNull != null)
                {
                    PatternSyntax pattern = _syntaxFactory.ConstantPattern(GenerateLiteralNull());
                    if (not != null)
                        pattern = _syntaxFactory.UnaryPattern(not.SyntaxKeyword(), pattern);
                    context.Put(_syntaxFactory.IsPatternExpression(
                        operand.Get<ExpressionSyntax>(),
                        SyntaxFactory.MakeToken(SyntaxKind.IsKeyword),
                        pattern));
                }
                else if (id != null)
                {
                    var designation = GetDesignation(id);
                    PatternSyntax pattern = _syntaxFactory.DeclarationPattern(type.Get<TypeSyntax>(), designation);
                    if (not != null)
                        pattern = _syntaxFactory.UnaryPattern(not.SyntaxKeyword(), pattern);
                    context.Put(_syntaxFactory.IsPatternExpression(
                        operand.Get<ExpressionSyntax>(),
                        SyntaxFactory.MakeToken(SyntaxKind.IsKeyword),
                        pattern));
                }
                else
                {
                    PatternSyntax pattern = _syntaxFactory.TypePattern(type.Get<TypeSyntax>());
                    if (not != null)
                        pattern = _syntaxFactory.UnaryPattern(not.SyntaxKeyword(), pattern);
                    context.Put(_syntaxFactory.IsPatternExpression(
                        operand.Get<ExpressionSyntax>(),
                        SyntaxFactory.MakeToken(SyntaxKind.IsKeyword),
                        pattern));
                }
            }
            else if (op.Type == XP.ASTYPE)
            {
                context.Put(_syntaxFactory.BinaryExpression(
                    SyntaxKind.AsExpression,
                    operand.Get<ExpressionSyntax>(),
                    SyntaxFactory.MakeToken(SyntaxKind.AsKeyword),
                    type.Get<ExpressionSyntax>()));
            }
        }

        public override void ExitTypeCast([NotNull] XP.TypeCastContext context)
        {
            var (type, operand) = context.XsOrigin != null ? TypeCastParts(context.XsOrigin) : (context.Type, context.Expr);
            var expr = operand.Get<ExpressionSyntax>();
            expr = MakeCastTo(type.Get<TypeSyntax>(), expr);
            // If the expression is part of a CHECKED or UNCHECKED
            // Syntax then there is no need to explicitly add the Checked
            // for example C578:
            // DEFINE d2 := unchecked ((WORD) -1)
            if (_options.HasRuntime && _options.TargetDLL == XSharpTargetDLL.Other && !(context.Parent is XP.CheckedExpressionContext))
            {
                expr = MakeChecked(expr, _options.HasOption(CompilerOption.Overflow, context, PragmaOptions));
            }
            context.Put(expr);
        }

        public override void ExitVoConversionExpression([NotNull] XP.VoConversionExpressionContext context)
        {
            var (type, xtype, operand) = context.XsOrigin != null ? VoConversionParts(context.XsOrigin) : (context.Type, context.XType, context.Expr);
            var expr = MakeChecked(operand.Get<ExpressionSyntax>(), false);
            if (type != null)
            {
                expr = MakeChecked(MakeCastTo(type.Get<TypeSyntax>(), expr), false);
            }
            else if (xtype != null)
            {
                expr = MakeChecked(MakeCastTo(xtype.Get<TypeSyntax>(), expr), false);
            }
            context.Put(expr);
        }

        public override void ExitVoCastExpression([NotNull] XP.VoCastExpressionContext context)
        {
            var (nativeType, xtype, operand) = context.XsOrigin != null ? VoConversionParts(context.XsOrigin) : (context.Type, context.XType, context.Expr);
            TypeSyntax type;
            int mask = 0;
            if (nativeType != null)
            {
                type = nativeType.Get<TypeSyntax>();
                switch (nativeType.Token.Type)
                {
                    case XP.BYTE:
                        mask = 0xff;
                        break;
                    case XP.CHAR:
                    case XP.WORD:
                    case XP.SHORTINT:
                        mask = 0xffff;
                        break;
                }
            }
            else
            {
                type = xtype.Get<TypeSyntax>();
            }
            var expr = operand.Get<ExpressionSyntax>();
            // check for cast from a logical literal to a numeric
            bool numeric = false;
            bool signed = false;
            // in that case replace FALSE with 0 and TRUE with 1
            if (type is PredefinedTypeSyntax)
            {
                var pdt = type as PredefinedTypeSyntax;
                switch (pdt.Keyword.Kind)
                {
                    // 4 x unsigned
                    case SyntaxKind.ByteKeyword:
                    case SyntaxKind.CharKeyword:
                    case SyntaxKind.UShortKeyword:
                    case SyntaxKind.UIntKeyword:
                    case SyntaxKind.ULongKeyword:
                        signed = false;
                        numeric = true;
                        break;
                    // 4 x signed
                    case SyntaxKind.SByteKeyword:
                    case SyntaxKind.ShortKeyword:
                    case SyntaxKind.IntKeyword:
                    case SyntaxKind.LongKeyword:
                    // floating point
                    case SyntaxKind.FloatKeyword:
                    case SyntaxKind.DoubleKeyword:
                    case SyntaxKind.DecimalKeyword:
                        signed = true;
                        numeric = true;
                        break;
                }
            }
            if (numeric)
            {
                if (expr.Kind == SyntaxKind.TrueLiteralExpression || expr.Kind == SyntaxKind.FalseLiteralExpression)
                {
                    LiteralExpressionSyntax lit = expr as LiteralExpressionSyntax;
                    if (lit.Kind == SyntaxKind.TrueLiteralExpression)
                    {
                        expr = GenerateLiteral(1);
                    }
                    else
                    {
                        expr = GenerateLiteral(0);
                    }
                }
                else if (mask != 0)
                {
                    var destType = signed ? IntType : UintType;
                    expr = MakeCastTo(destType, expr);
                    expr = MakeChecked(expr, false);
                }
            }
            if (mask != 0)
            {
                expr = MakeChecked(_syntaxFactory.BinaryExpression(
                        SyntaxKind.BitwiseAndExpression,
                        expr,
                        SyntaxFactory.AmpersandToken,
                        GenerateLiteral(mask)), false);
            }
            context.Put(MakeChecked(MakeCastTo(type, expr), false));
            return;
        }

        public override void ExitVoCastPtrExpression([NotNull] XP.VoCastPtrExpressionContext context)
        {
            var (type, operand) = context.XsOrigin != null ? VoCastPtrParts(context.XsOrigin) : (context.Type, context.Expr);
            if (operand is XP.MethodCallContext)
            {
                var expr = GenerateLiteral(0).WithAdditionalDiagnostics(
                    new SyntaxDiagnosticInfo(ErrorCode.ERR_PtrCastNotAllowed));
                context.Put(expr);
            }
            else
            {
                context.Put(MakeCastTo(
                    _syntaxFactory.PointerType(type.Get<TypeSyntax>(), SyntaxFactory.MakeToken(SyntaxKind.AsteriskToken)),
                    _syntaxFactory.PrefixUnaryExpression(SyntaxKind.AddressOfExpression,
                        SyntaxFactory.AmpersandToken,
                        operand.Get<ExpressionSyntax>())));
            }
        }

        public override void ExitSizeOfExpression([NotNull] XP.SizeOfExpressionContext context)
        {
            var type = context.XsOrigin != null ? TypeArgumentParts(context.XsOrigin).Type : context.Type;
            var expr = _syntaxFactory.SizeOfExpression(
                SyntaxFactory.MakeToken(SyntaxKind.SizeOfKeyword),
                SyntaxFactory.OpenParenToken,
                type.Get<TypeSyntax>(),
                SyntaxFactory.CloseParenToken);
            expr.XGenerated = true;
            expr.XNoTypeWarning = true;
            context.Put(expr);
        }

        public override void ExitTypeOfExpression([NotNull] XP.TypeOfExpressionContext context)
        {
            var type = context.XsOrigin != null ? TypeArgumentParts(context.XsOrigin).Type : context.Type;
            context.Put(MakeTypeOf(type.Get<TypeSyntax>()));
        }

        public override void ExitDefaultExpression([NotNull] XP.DefaultExpressionContext context)
        {
            var (key, typeContext) = context.XsOrigin != null ? TypeArgumentParts(context.XsOrigin) : (context.Key, context.Type);
            var type = typeContext?.Get<TypeSyntax>();
            if (type == null)
            {
                var defaultLiteralExpr = _syntaxFactory.LiteralExpression(SyntaxKind.DefaultLiteralExpression, key.SyntaxKeyword());
                context.Put(defaultLiteralExpr);
            }
            else if (type.IsUsualType())
            {
                context.Put(GenerateNIL());
            }
            else
            {
                context.Put(MakeDefault(type));
            }
        }
        public override void ExitAwaitExpression([NotNull] XP.AwaitExpressionContext context)
        {
            var expr = context.XsOrigin != null ? AwaitOperand(context.XsOrigin) : context.Expr;
            context.Put(_syntaxFactory.AwaitExpression(SyntaxFactory.MakeToken(SyntaxKind.AwaitKeyword), expr.Get<ExpressionSyntax>()));
        }

        public override void ExitSelfExpression([NotNull] XP.SelfExpressionContext context)
        {
            context.Put(GenerateSelf());
        }

        public override void ExitSuperExpression([NotNull] XP.SuperExpressionContext context)
        {
            context.Put(GenerateSuper());
        }

        public override void ExitArgListExpression([NotNull] XP.ArgListExpressionContext context)
        {
            context.Put(_syntaxFactory.LiteralExpression(SyntaxKind.ArgListExpression, SyntaxFactory.MakeToken(SyntaxKind.ArgListKeyword)));
        }

        #endregion

        #region Arguments
        // _emptyArgs and _emptyBracketedArgs are shared by all compilations of the process: never Put() them on a context or
        // change them otherwise (see ExitArgumentList).
        private static ArgumentListSyntax _emptyArgs = null;
        protected ArgumentListSyntax EmptyArgumentList()
        {
            if (_emptyArgs == null)
            {
                lock (gate)
                {
                    if (_emptyArgs == null)
                    {
                        _emptyArgs = _syntaxFactory.ArgumentList(
                                openParenToken: SyntaxFactory.OpenParenToken,
                                arguments: default,
                                closeParenToken: SyntaxFactory.CloseParenToken);
                    }
                }
            }
            return _emptyArgs;
        }
        private ArgumentListSyntax GetArguments(IXParseTree context)
        {
            return context?.Get<ArgumentListSyntax>() ?? EmptyArgumentList();
        }

        private static BracketedArgumentListSyntax _emptyBracketedArgs = null;
        protected BracketedArgumentListSyntax EmptyBracketedArgumentList()
        {
            if (_emptyBracketedArgs == null)
            {
                lock (gate)
                {

                    if (_emptyBracketedArgs == null)
                    {
                        _emptyBracketedArgs = _syntaxFactory.BracketedArgumentList(
                        openBracketToken: SyntaxFactory.OpenBracketToken,
                        arguments: default,
                        closeBracketToken: SyntaxFactory.CloseBracketToken);
                    }
                }
            }
            return _emptyBracketedArgs;
        }

        protected ArgumentListSyntax MakeArgumentList(params ArgumentSyntax[] items)
        {
            return _syntaxFactory.ArgumentList(
                    SyntaxFactory.OpenParenToken,
                    MakeSeparatedList(items),
                    SyntaxFactory.CloseParenToken);
        }

        protected BracketedArgumentListSyntax MakeBracketedArgumentList(params ArgumentSyntax[] items)
        {
            return _syntaxFactory.BracketedArgumentList(
                    openBracketToken: SyntaxFactory.OpenBracketToken,
                    MakeSeparatedList(items),
                    closeBracketToken: SyntaxFactory.CloseBracketToken);
        }

        public override void ExitBracketedArgumentList([NotNull] XP.BracketedArgumentListContext context)
        {
            var argContexts = context.XsOrigin != null ? ArgumentContexts<XP.UnnamedArgumentContext>(context.XsOrigin) : context._Args;
            var args = _pool.AllocateSeparated<ArgumentSyntax>();
            foreach (var argCtx in argContexts)
            {
                if (args.Count != 0)
                    args.AddSeparator(SyntaxFactory.CommaToken);
                args.Add(argCtx.Get<ArgumentSyntax>());
            }
            context.Put(_syntaxFactory.BracketedArgumentList(
                openBracketToken: SyntaxFactory.OpenBracketToken,
                arguments: args,
                closeBracketToken: SyntaxFactory.CloseBracketToken));
            _pool.Free(args);
        }

        public override void ExitUnnamedArgument([NotNull] XP.UnnamedArgumentContext context)
        {
            var expr = context.XsOrigin != null ? UnnamedArgumentExpr(context.XsOrigin) : context.Expr;
            if (expr == null)
            {
                context.Put(MakeArgument(GenerateMissingExpression(_options.Dialect == XSharpDialect.Core)));
            }
            else
            {
                context.Put(MakeArgument(expr.Get<ExpressionSyntax>()));
            }
        }

        public override void ExitArgumentList([NotNull] XP.ArgumentListContext context)
        {
            // argumentList        :  Args+=namedArgument (COMMA Args+=namedArgument)*
            //                     ;
            // namedArgument may match an empty argument. A list from the new tree has an origin when it has arguments: the list
            // of the arguments (one argument is its own node); an empty list has none.
            var argContexts = context.XsOrigin != null ? ArgumentContexts<XP.NamedArgumentContext>(context.XsOrigin) : context._Args;
            if (argContexts.Count == 0 || (argContexts.Count == 1 && argContexts[0].IsMissing))
            {
                // A node of its own for every call: Put() stores this context as the node's XNode, and the source location
                // of the list ('(' is where Roslyn takes [CallerLineNumber] from) is mapped through that XNode. The shared
                // EmptyArgumentList(), and any list from the syntax factory, whose node cache returns one node for the same
                // singleton tokens, gave every call without arguments the line of the last such call transformed.
                // Created directly to bypass the cache; the singleton tokens keep the positions of the other lists.
                context.Put(new ArgumentListSyntax(SyntaxKind.ArgumentList, SyntaxFactory.OpenParenToken, null, SyntaxFactory.CloseParenToken));
                return;
            }
            var args = _pool.AllocateSeparated<ArgumentSyntax>();
            var openParen = SyntaxFactory.OpenParenToken;
            var closeParen = SyntaxFactory.CloseParenToken;
            foreach (var argCtx in argContexts)
            {
                if (args.Count != 0)
                    args.AddSeparator(SyntaxFactory.CommaToken);
                args.Add(argCtx.Get<ArgumentSyntax>());
            }
            context.Put(_syntaxFactory.ArgumentList(openParen, args, closeParen));
            _pool.Free(args);
        }

        public override void ExitNamedArgument([NotNull] XP.NamedArgumentContext context)
        {
            /*
                               // NOTE: Expression is optional so we can skip arguments for VO/Vulcan compatibility
            namedArgument       :  {AllowNamedArgs}? Name=identifierName Op=ASSIGN_OP  ( RefOut=(REF | OUT) )? Expr=expression
                                |   RefOut=OUT Var=VAR Id=varidentifier
                                |   RefOut=OUT Id=varidentifier AS Type=datatype
                                |   RefOut=OUT Null=NULL
                                |  ( RefOut=(REF | OUT) )? Expr=expression?
                                ;

           */
            if (context.XsOrigin != null)
            {
                // the new tree has no named arguments (name := expr): the bridge leaves them to ANTLR
                var (refOut, nullToken, id, type, expr) = NamedArgumentParts(context.XsOrigin);
                PutNamedArgument(context, null, refOut, nullToken, id, type, expr);
            }
            else
            {
                PutNamedArgument(context, context.Name, context.RefOut, context.Null, context.Id, context.Type, context.Expr);
            }
        }

        private void PutNamedArgument(XP.NamedArgumentContext context, XP.IdentifierNameContext name, IToken refOut, IToken nullToken,
            XP.VaridentifierContext id, XP.DatatypeContext typeContext, XP.ExpressionContext exprContext)
        {
            var refKeyword = refOut?.SyntaxKeyword();
            if (nullToken != null || id != null)
            {
                TypeSyntax type = typeContext != null ? typeContext.Get<TypeSyntax>() : _impliedType;
                VariableDesignationSyntax desig = GetDesignation(id);
                var decl = _syntaxFactory.DeclarationExpression(type, desig);
                var arg = _syntaxFactory.Argument(null, refKeyword, decl);
                context.Put(arg);
                return;
            }
            if (exprContext == null)
            {
                context.Put(MakeArgument(GenerateMissingExpression(_options.Dialect == XSharpDialect.Core)));
                return;
            }
            var expr = exprContext.Get<ExpressionSyntax>();
            if (expr is PrefixUnaryExpressionSyntax pues && pues.OperatorToken.Kind == SyntaxKind.AmpersandToken)
            {
                bool alwaysByRef = _options.Dialect.AddressOfIsAlwaysByRef();
                if (alwaysByRef)
                {
                    var xnode = pues.XNode.ContextOf() as XP.PrefixExpressionContext;
                    if (xnode.Op.Type == XP.ADDROF)
                    {
                        expr = pues.Operand;
                        refKeyword = SyntaxFactory.MakeToken(SyntaxKind.RefKeyword, xnode.Op.Text);
                    }
                }
            }
            context.Put(_syntaxFactory.Argument(
                name == null ? null :
                _syntaxFactory.NameColon(name.Get<IdentifierNameSyntax>(), SyntaxFactory.ColonToken),
                refKeyword, expr));
        }

        #endregion

        #region Names and Identifiers

        public override void ExitQualifiedNameDot([NotNull] XP.QualifiedNameDotContext context)
        {
            var (left, right) = context.XsOrigin != null ? QualifiedNameDotParts(context.XsOrigin) : (context.Left, context.Right);
            context.Put(_syntaxFactory.QualifiedName(left.Get<NameSyntax>(),
                SyntaxFactory.DotToken,
                right.Get<SimpleNameSyntax>()));
        }

        public override void ExitSimpleOrAliasedNameDot([NotNull] XP.SimpleOrAliasedNameDotContext context)
        {
            var name = context.XsOrigin != null ? AliasedNamePart(context.XsOrigin) : context.Name;
            context.Put(name.Get<NameSyntax>());
        }

        public override void ExitQualifiedName([NotNull] XP.QualifiedNameContext context)
        {
            var (left, right) = context.XsOrigin != null ? QualifiedNameParts(context.XsOrigin) : (context.Left, context.Right);
            context.Put(_syntaxFactory.QualifiedName(left.Get<NameSyntax>(),
                SyntaxFactory.DotToken,
                right.Get<SimpleNameSyntax>()));
        }

        public override void ExitAliasQualifiedName([NotNull] XP.AliasQualifiedNameContext context)
        {
            var (alias, right) = context.XsOrigin != null ? AliasQualifiedNameParts(context.XsOrigin) : (context.Alias, context.Right);
            context.Put(_syntaxFactory.AliasQualifiedName(alias.Get<IdentifierNameSyntax>(),
                SyntaxFactory.MakeToken(SyntaxKind.ColonColonToken),
                right.Get<SimpleNameSyntax>()));
        }

        public override void ExitSimpleOrAliasedName([NotNull] XP.SimpleOrAliasedNameContext context)
        {
            var name = context.XsOrigin != null ? AliasedNamePart(context.XsOrigin) : context.Name;
            context.Put(name.Get<NameSyntax>());
        }

        public override void ExitGlobalQualifiedName([NotNull] XP.GlobalQualifiedNameContext context)
        {
            var (global, right) = context.XsOrigin != null ? GlobalQualifiedNameParts(context.XsOrigin) : (context.Global, context.Right);
            context.Put(_syntaxFactory.AliasQualifiedName(_syntaxFactory.IdentifierName(global.SyntaxKeyword()),
                SyntaxFactory.MakeToken(SyntaxKind.ColonColonToken),
                right.Get<SimpleNameSyntax>()));
        }

        public override void ExitIdentifierOrGenericName([NotNull] XP.IdentifierOrGenericNameContext context)
        {
            var name = context.XsOrigin != null ? SimpleNamePart(context.XsOrigin) : context.Name;
            context.Put(name.Get<SimpleNameSyntax>());
        }
        public override void ExitIdentifierName([NotNull] XP.IdentifierNameContext context)
        {
            var id = context.XsOrigin != null ? IdentifierPart(context.XsOrigin) : context.Id;
            context.Put(_syntaxFactory.IdentifierName(id.Get<SyntaxToken>()));
        }

        public override void ExitVaridentifierName([NotNull] XP.VaridentifierNameContext context)
        {
            var id = context.XsOrigin != null ? IdentifierNamePart(context.XsOrigin) : context.Id;
            context.Put(id.Get<IdentifierNameSyntax>());
        }
        public override void ExitIdentifierString([NotNull] XP.IdentifierStringContext context)
        {
            context.Put(GenerateLiteral(context.Start.Text));
        }

        public override void ExitVaridentifier([NotNull] XP.VaridentifierContext context)
        {
            var id = context.XsOrigin != null ? IdentifierPart(context.XsOrigin) : context.Id;
            context.Put(id.Get<SyntaxToken>());
        }

        public override void ExitIdentifier([NotNull] XP.IdentifierContext context)
        {
            // Value in a property accessor will be converted to "value" but only when not part of a access member
            if (CurrentEntity is XP.PropertyLineAccessorContext || CurrentEntity is XP.PropertyAccessorContext)
            {
                int key = 0;
                if (CurrentEntity is XP.PropertyLineAccessorContext plac)
                {
                    key = plac.Key.Type;
                }
                else if (CurrentEntity is XP.PropertyAccessorContext pac)
                {
                    key = pac.Key.Type;
                }
                // Only inside SET accessor we make sure that "value" is lowercase
                if (key == XSharpParser.SET)
                {
                    // something like SELF:Value should not be lowercased
                    bool mustChange = true;
                    if (context.Parent is XP.SimpleNameContext snc && snc.Parent is XP.AccessMemberContext)
                        mustChange = false;
                    if (mustChange)
                    {
                        if (String.Compare(context.Start.Text, "value", true) == 0)
                        {
                            var token = context.Start as XSharpToken;
                            token.Text = token.Text.ToLowerInvariant();
                        }
                    }
                }
            }
            context.Put(context.Start.SyntaxIdentifier());
        }

        public override void ExitKeywordsoft([NotNull] XP.KeywordsoftContext context)
        {
            // caught by the keyword/identifier rule
        }
        public override void ExitSimpleName([NotNull] XP.SimpleNameContext context)
        {
            var (id, genericArgs) = context.XsOrigin != null ? SimpleNameParts(context.XsOrigin) : (context.Id, context.GenericArgList);
            if (genericArgs == null)
                context.Put(_syntaxFactory.IdentifierName(id.Get<SyntaxToken>()));
            else
                context.Put(_syntaxFactory.GenericName(id.Get<SyntaxToken>(), genericArgs.Get<TypeArgumentListSyntax>()));
        }
        #endregion

        #region Data Types
        public override void ExitPtrDatatype([NotNull] XP.PtrDatatypeContext context)
        {
            var typeName = context.XsOrigin != null ? ElementTypeName(context.XsOrigin) : context.TypeName;
            context.Put(
                _syntaxFactory.PointerType(typeName.Get<TypeSyntax>(),
                SyntaxFactory.MakeToken(SyntaxKind.AsteriskToken)));
        }

        public override void ExitArrayDatatype([NotNull] XP.ArrayDatatypeContext context)
        {
            var (typeName, rankContexts) = context.XsOrigin != null ? ArrayDatatypeParts(context.XsOrigin) : (context.TypeName, context._Ranks);
            var ranks = _pool.Allocate<ArrayRankSpecifierSyntax>();
            foreach (var rankCtx in rankContexts)
            {
                ranks.Add(rankCtx.Get<ArrayRankSpecifierSyntax>());
            }
            context.Put(_syntaxFactory.ArrayType(typeName.Get<TypeSyntax>(), ranks));
            _pool.Free(ranks);
        }

        public override void ExitArrayRank([NotNull] XP.ArrayRankContext context)
        {
            var (rankString, commas) = context.XsOrigin != null ? ArrayRankParts(context.XsOrigin) : (context.String, context._Commas.Count);
            var sizes = _pool.AllocateSeparated<ExpressionSyntax>();
            bool hasError = false;
            char errorchar = '\0';
            var omittedArraySizeExpressionInstance = _syntaxFactory.OmittedArraySizeExpression(SyntaxFactory.MakeToken(SyntaxKind.OmittedArraySizeExpressionToken));
            if (rankString != null)
            {
                string text = rankString.Text;
                for (int i = 1; i < text.Length - 1; i++)
                {
                    char c = text[i];
                    if (c == ',')
                    {
                        sizes.Add(omittedArraySizeExpressionInstance);
                        sizes.AddSeparator(SyntaxFactory.CommaToken);
                    }
                    else if (!char.IsWhiteSpace(c))
                    {
                        errorchar = text[i];
                        hasError = true;
                        break;
                    }
                }
            }
            else
            {
                for (int i = 0; i < commas; i++)
                {
                    sizes.Add(omittedArraySizeExpressionInstance);
                    sizes.AddSeparator(SyntaxFactory.CommaToken);
                }
            }
            sizes.Add(omittedArraySizeExpressionInstance);
            var ars = _syntaxFactory.ArrayRankSpecifier(
                SyntaxFactory.OpenBracketToken,
                sizes,
                SyntaxFactory.CloseBracketToken);
            if (hasError)
            {
                ars = ars.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_UnexpectedCharacter, errorchar));
            }
            context.Put(ars);
            _pool.Free(sizes);
        }

        public override void ExitSimpleDatatype([NotNull] XP.SimpleDatatypeContext context)
        {
            var typeName = context.XsOrigin != null ? OwnTypeName(context.XsOrigin) : context.TypeName;
            context.Put(typeName.Get<TypeSyntax>());
        }

        public override void ExitNullableDatatype([NotNull] XP.NullableDatatypeContext context)
        {
            var typeName = context.XsOrigin != null ? ElementTypeName(context.XsOrigin) : context.TypeName;
            context.Put(_syntaxFactory.NullableType(typeName.Get<TypeSyntax>(), SyntaxFactory.MakeToken(SyntaxKind.QuestionToken)));
        }

        public override void ExitTupleDatatype([NotNull] XP.TupleDatatypeContext context)
        {
            var tupleType = context.XsOrigin != null ? TupleTypePart(context.XsOrigin) : context.TupleType;
            context.Put(tupleType.Get<TupleTypeSyntax>());
        }

        public override void ExitTypeName([NotNull] XP.TypeNameContext context)
        {
            if (context.XsOrigin != null)
                context.Put(TypeNamePart(context.XsOrigin).Get<TypeSyntax>());
            else if (context.NativeType != null)
                context.Put(context.NativeType.Get<TypeSyntax>());
            else if (context.XType != null)
                context.Put(context.XType.Get<TypeSyntax>());
            else if (context.Name != null)
                context.Put(context.Name.Get<NameSyntax>());
        }

        #endregion

        #region Literal Expressions
        public override void ExitLiteralExpression([NotNull] XP.LiteralExpressionContext context)
        {
            var literal = context.XsOrigin != null ? ValueContext<XP.LiteralValueContext>(context.XsOrigin) : context.Literal;
            context.Put(literal.Get<ExpressionSyntax>());
        }
        public override void ExitParserLiteralExpression([NotNull] XP.ParserLiteralExpressionContext context)
        {
            var literal = context.XsOrigin != null ? ValueContext<XP.ParserLiteralValueContext>(context.XsOrigin) : context.Literal;
            context.Put(literal.Get<ExpressionSyntax>());
        }

        public override void ExitLiteralArrayExpression([NotNull] XP.LiteralArrayExpressionContext context)
        {
            var literalArray = context.XsOrigin != null ? InnerContext<XP.LiteralArrayContext>(context.XsOrigin) : context.LiteralArray;
            context.Put(literalArray.Get<ExpressionSyntax>());
        }

        /// <summary>
        /// Count the double quotes in the first characters of an interpolated string that were doubled in the source.
        /// The lexer keeps only one of the two. A quote after a backslash in an extended string is not doubled.
        /// </summary>
        private static int CountDoubledQuotes(string text, int length, bool extended)
        {
            int count = 0;
            bool afterBackSlash = false;
            for (int i = 0; i < length; i++)
            {
                if (text[i] == '"' && !afterBackSlash)
                {
                    count++;
                }
                afterBackSlash = extended && !afterBackSlash && text[i] == '\\';
            }
            return count;
        }

        protected ExpressionSyntax CreateInterPolatedStringExpression(IToken token, XSharpParserRuleContext context)
        {
            string text = token.Text;
            bool extended = false;
            // cut off i" and ", could also be ei" and ie"
            if (text[1] == '"')
            {
                text = text.Substring(2, text.Length - 3);
            }
            else
            {
                // must have been ei".." or ie".."
                text = text.Substring(3, text.Length - 4);
                extended = true;
            }
            ExpressionSyntax result = GenerateLiteral(text);
            var pos1 = text.IndexOf('{');
            var pos2 = text.IndexOf('}');
            if (pos1 == -1 && pos2 == -1)
            {
                // no curly braces, so nothing to do
                if (extended)
                {
                    text = "e\"" + text + "\"";
                    result = GenerateLiteral(TokenExtensions.EscapedStringValue(text));
                }
                return result;
            }
            if (pos1 == -1 || pos2 == -1 || pos1 > pos2)
            {
                if (pos1 == -1)
                {
                    result = result.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_UnexpectedCharacter, "}"));
                }
                else
                {
                    result = result.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_UnclosedExpressionHole));
                }
                return result;
            }

            var expressions = new List<string>();
            var expressionStarts = new List<int>();
            var sbMask = new StringBuilder();
            var sbExpr = new StringBuilder();
            StringBuilder sbCurrent = sbMask;
            bool afterBackSlash = false;
            bool inString = false;
            int nestLevel = 0;
            bool skipNext = false;
            SyntaxDiagnosticInfo info = null;
            // use for next loop because we also want to read the next character
            for (int i = 0; i < text.Length; i++)
            {
                if (skipNext)
                {
                    skipNext = false;
                    continue;
                }
                var c = text[i];
                var nextChar = i < text.Length - 1 ? text[i + 1] : '\0';
                if (inString && c != '\\' && !afterBackSlash)
                {
                    sbCurrent.Append(c);
                    continue;
                }
                else
                {
                    switch (c)
                    {
                        case '{':
                            if (nextChar != '{')
                            {
                                nestLevel++;
                                if (nestLevel == 1)
                                {
                                    sbCurrent = sbExpr;
                                    expressionStarts.Add(i + 1);
                                    sbMask.Append("{" + expressions.Count.ToString() + "}");
                                    continue;
                                }
                            }
                            else
                            {
                                sbMask.Append("{{");
                                skipNext = true;
                                continue;
                            }
                            break;
                        case '}':
                            if (nextChar != '}')
                            {
                                nestLevel--;
                                if (nestLevel == 0)
                                {
                                    sbCurrent = sbMask;
                                    expressions.Add(sbExpr.ToString());
                                    sbExpr.Clear();
                                    continue;
                                }
                                else
                                {
                                    info = new SyntaxDiagnosticInfo(ErrorCode.ERR_UnescapedCurly, '}');
                                }
                            }
                            else
                            {
                                sbMask.Append("}}");
                                skipNext = true;
                                continue;
                            }
                            break;
                        case '\\':
                            if (extended)
                            {
                                afterBackSlash = !afterBackSlash;
                                if (afterBackSlash)
                                {
                                    continue;
                                }
                            }
                            break;
                        case '"':
                            if (!extended)
                            {
                                // in that case there were originally two characters but the lexer has
                                // deleted one of them. So we add the string to the result and do not switch inString
                                sbCurrent.Append(c);
                                continue;
                            }
                            if (afterBackSlash)
                            {
                                afterBackSlash = false;
                            }
                            else
                            {
                                // normal processing add "
                                inString = !inString;
                            }
                            break;
                        case 'N':
                        case 'n':
                        case 'R':
                        case 'r':
                        case 'T':
                        case 't':
                            if (afterBackSlash)
                            {
                                if (c == 'n' || c == 'N')
                                {
                                    c = '\n';
                                }
                                else if (c == 'r' || c == 'R')
                                {
                                    c = '\r';
                                }
                                else if (c == 't' || c == 'T')
                                {
                                    c = '\t';
                                }
                                afterBackSlash = false;
                            }
                            break;
                    }
                }
                sbCurrent.Append(c);
            }
            if (info != null)
            {
                result = result.WithAdditionalDiagnostics(info);
                return result;
            }

            if (nestLevel != 0)
            {
                result = result.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_UnclosedExpressionHole));
                return result;
            }
            // now we have a list of expressions and a mask
            // parse each individual expression
            var exprSyntax = new List<ExpressionSyntax>();
            int iparam = 0;
            string sMask = sbMask.ToString();
            ExpressionSyntax res;
            bool allowDot = _options.HasOption(CompilerOption.AllowDotForInstanceMembers, context, PragmaOptions);
            // The location of an expression inside the string is only known when the text of the token matches the source.
            // That is not the case for a string with a line continuation, for example. Then we use the start of the string.
            int prefixLength = extended ? 3 : 2;
            bool matchesSource = token.StopIndex - token.StartIndex ==
                prefixLength + text.Length + CountDoubledQuotes(text, text.Length, extended);
            for (int index = 0; index < expressions.Count; index++)
            {
                var e = expressions[index];
                if (e.Length == 0)
                {
                    var subexpr = GenerateLiteral("").WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ExpressionExpected));
                    subexpr.XNode = context.LinkTarget();
                    exprSyntax.Add(subexpr);
                    continue;
                }
                string format = null;
                string expr = e;
                bool singleColon = false;
                // Format character?
                int pos = expr.IndexOf("::", StringComparison.Ordinal);
                if (pos < 0 && allowDot)
                {
                    pos = expr.IndexOf(':');
                    singleColon = pos > 0;
                }
                if (pos > 0)
                {

                    var lhs = expr.Substring(0, pos).ToUpper();
                    if (singleColon)
                    {
                        format = expr.Substring(pos);
                    }
                    else
                    {
                        format = expr.Substring(pos + 1);
                    }
                    expr = expr.Substring(0, pos);
                }
                var parseErrors = ParseErrorData.NewBag();
                var xToken = (XSharpToken)token;
                var newToken = new XSharpToken(token);
                newToken.Text = expr;
                if (matchesSource)
                {
                    int start = expressionStarts[index];
                    int offset = prefixLength + start + CountDoubledQuotes(text, start, extended);
                    newToken.StartIndex += offset;
                    newToken.Column += offset;
                }
                res = ParseSubExpression(expr, out var extra, newToken, parseErrors);
                if (parseErrors.Count > 0)
                {
                    _parseErrors.AddRange(parseErrors);
                }
                if (res == null)
                {
                    res = GenerateLiteral("");
                    res.XNode = context.LinkTarget();
                    if (parseErrors.Count == 0)
                    {
                        res = res.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ExpressionExpected));
                    }
                }
                if (!string.IsNullOrEmpty(format))
                {
                    format = format.Trim();
                    if (format.Length > 1 && (format[0] == ',' || format[0] == ':'))
                    {
                        sMask = sMask.Replace("{" + iparam.ToString() + "}", "{" + iparam.ToString() + format + "}");
                    }
                    else
                    {
                        res = res.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_UnexpectedCharacter, format));
                    }
                }
                exprSyntax.Add(res);
                iparam++;
            }

            // now we have a list of expression syntax node and a mask, so we can call String.Format
            var args = new List<ArgumentSyntax>();
            if (exprSyntax.Count > 0)
            {
                args.Add(MakeArgument(GenerateLiteral(sMask)));
                foreach (var expr in exprSyntax)
                {
                    args.Add(MakeArgument(expr));
                }
                result = GenerateMethodCall("String.Format", MakeArgumentList(args.ToArray()), true);
            }
            // when no arguments, return the literal expression
            else if (extended)
            {
                text = "e\"" + text + "\"";
                result = GenerateLiteral(TokenExtensions.EscapedStringValue(text));
            }
            return result;
        }

        protected static int[] DecodeDateTimeConst(string dateliteral)
        {
            string[] args;
            dateliteral = dateliteral.Trim();
            if (dateliteral.StartsWith("{^") && dateliteral.EndsWith("}"))
            {
                // Foxpro date time format: {^yyyy-mm-dd[,][hh[:mm[:ss]][a|p]]}
                // the date may also use / or ., the time may follow a space, a comma, a T or a colon
                dateliteral = dateliteral.Substring(2, dateliteral.Length - 3).Trim();
                bool am = false, pm = false;
                var lower = dateliteral.ToLowerInvariant();
                if (lower.EndsWith("am") || lower.EndsWith("pm"))
                {
                    pm = lower.EndsWith("pm");
                    am = !pm;
                    dateliteral = dateliteral.Substring(0, dateliteral.Length - 2);
                }
                args = dateliteral.Split("-/.,: \tTt".ToCharArray(), StringSplitOptions.RemoveEmptyEntries);
                if (args.Length >= 4 && args.Length <= 6)
                {
                    var numbers = new int[6];
                    for (int i = 0; i < args.Length; i++)
                    {
                        if (!int.TryParse(args[i], out numbers[i]))
                            return null;
                    }
                    if (pm && numbers[3] < 12)
                        numbers[3] += 12;
                    else if (am && numbers[3] == 12)
                        numbers[3] = 0;
                    return numbers;
                }
            }
            return null;
        }

        protected static int[] DecodeDateConst(string dateliteral)
        {
            string[] args;
            dateliteral = dateliteral.Trim();
            if (dateliteral.StartsWith("{^") && dateliteral.EndsWith("}"))
            {
                // Foxpro date format: {^yyyy-mm-dd}, {^yyyy/mm/dd} or {^yyyy.mm.dd}
                dateliteral = dateliteral.Substring(2, dateliteral.Length - 3);
                args = dateliteral.Trim().Split(['-', '/', '.']);
                if (args.Length == 3)
                {
                    if (int.TryParse(args[0], out var year) &&
                        int.TryParse(args[1], out var month) &&
                        int.TryParse(args[2], out var day))
                    {
                        return new int[] { year, month, day };
                    }
                }
            }
            args = dateliteral.Split('.');
            if (args.Length == 3)
            {

                if (int.TryParse(args[0], out int year) &&
                    int.TryParse(args[1], out int month) &&
                    int.TryParse(args[2], out int day))
                {
                    return new int[] { year, month, day };
                }
            }
            return null;
        }

        public override void ExitLiteralValue([NotNull] XP.LiteralValueContext context)
        {
            PutLiteralValue(context, context.XsOrigin != null ? LiteralToken(context.XsOrigin) : context.Token);
        }

        /// <summary>The C# expression of a <c>literalValue</c> with the literal token <paramref name="token"/>.</summary>
        protected virtual void PutLiteralValue(XP.LiteralValueContext context, IToken token)
        {
            int[] elements;
            switch (token.Type)
            {
                case XP.BINARY_CONST:
                    var source = token.Text.Substring(2);
                    var error = false;
                    if (source.Length % 2 != 0)
                    {
                        error = true;
                        source += "0";
                    }
                    var values = new List<ExpressionSyntax>();
                    for (var i = 0; i < source.Length; i += 2)
                    {
                        var substr = source.Substring(i, 2);
                        var value = (int)TokenExtensions.HexValue(substr);
                        values.Add(GenerateLiteral(value));
                    }
                    var bin = _syntaxFactory.ArrayCreationExpression(
                        SyntaxFactory.MakeToken(SyntaxKind.NewKeyword),
                            ByteArrayType,
                            CreateArrayInitializer(values.ToArray()));
                    if (error)
                    {
                        var msg = "length of literal must be an even number of characters";
                        bin = bin.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_InvalidLiteral, "Binary", token.Text, msg));
                    }
                    context.Put(bin);
                    return;

                case XP.INTERPOLATED_STRING_CONST:
                    context.Put(CreateInterPolatedStringExpression(token, context));
                    return;
                case XP.DATE_CONST:
                    elements = DecodeDateConst(token.Text);
                    DateTime dt = default;
                    if (elements != null && elements.Length == 3)
                    {
                        try
                        {
                            dt = new DateTime(elements[0], elements[1], elements[2], 0, 0, 0);
                        }
                        catch (Exception e)
                        {
                            var result = GenerateLiteral(0);
                            result = result.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_InvalidLiteral, "DATE", token.Text, e.Message));
                            context.Put(result);
                            return;
                        }
                        var arg0 = MakeArgument(GenerateLiteral(dt.Year));
                        var arg1 = MakeArgument(GenerateLiteral(dt.Month));
                        var arg2 = MakeArgument(GenerateLiteral(dt.Day));
                        var dateTimeType = GenerateQualifiedName(SystemQualifiedNames.DateTime);
                        var expr = CreateObject(dateTimeType, MakeArgumentList(arg0, arg1, arg2));
                        context.Put(expr);
                        return;
                    }
                    break;
                case XP.DATETIME_CONST:
                    elements = DecodeDateTimeConst(token.Text);
                    if (elements != null && elements.Length >= 6)
                    {
                        try
                        {
                            var _ = new DateTime(elements[0], elements[1], elements[2], elements[3], elements[4], elements[5]);
                        }
                        catch (Exception e)
                        {
                            var result = GenerateLiteral(0);
                            result = result.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_InvalidLiteral, "DateTime", token.Text, e.Message));
                            context.Put(result);
                            return;
                        }
                        var arg0 = MakeArgument(GenerateLiteral(elements[0]));
                        var arg1 = MakeArgument(GenerateLiteral(elements[1]));
                        var arg2 = MakeArgument(GenerateLiteral(elements[2]));
                        var arg3 = MakeArgument(GenerateLiteral(elements[3]));
                        var arg4 = MakeArgument(GenerateLiteral(elements[4]));
                        var arg5 = MakeArgument(GenerateLiteral(elements[5]));
                        var dateTimeType = GenerateQualifiedName(SystemQualifiedNames.DateTime);
                        var expr = CreateObject(dateTimeType, MakeArgumentList(arg0, arg1, arg2, arg3, arg4, arg5));
                        context.Put(expr);
                        return;
                    }
                    break;
                default:
                    break;
            }
            string replacement = null;
            if (token.Type == XP.STRING_CONST && token.Text.StartsWith("\"__"))
            {
                switch (token.Text.ToLowerInvariant())
                {
                    case "\"__entity__\"":
                        replacement = GetEntityName(false);
                        break;
                    case "\"__function__\"":
                        replacement = GetEntityName(false, true);
                        break;
                    case "\"__sig__\"":
                        replacement = GetEntityName(true);
                        break;
                    case "\"__functions__\"":
                        replacement = GlobalClassName;
                        break;
                    default:
                        break;
                }
            }
            if (!string.IsNullOrEmpty(replacement))
            {
                context.Put(_syntaxFactory.LiteralExpression(token.ExpressionKindLiteral(),
                    SyntaxToken.WithValue(SyntaxKind.StringLiteralToken, replacement, replacement)));
            }
            else
            {
                context.Put(GenerateLiteral(token, context));
                if (token.Type == XP.INCOMPLETE_STRING_CONST)
                {
                    var litExpr = context.Get<LiteralExpressionSyntax>();
                    var diag = new SyntaxDiagnosticInfo(ErrorCode.ERR_UnterminatedStringLit);
                    context.Put(litExpr.WithAdditionalDiagnostics(diag));
                }
            }
            // __VO1__ ... __VO17__, __XPP1__, __FOX1__, __FOX2__, __FOX3__  are translated by the preprocessor to TRUE const
            // determine real value now
            var text = token.Text;
            if (token.Type == XP.TRUE_CONST && text.Length > 4 && text.StartsWith("__") && text.EndsWith("__"))
            {
                var option = text.ToLowerInvariant().Substring(2);
                option = option.Substring(0, option.Length - 2);
                var compopt = CompilerOptionDecoder.Decode(option);
                if (compopt != CompilerOption.None)
                {
                    context.Put(GenerateLiteral(_options.HasOption(compopt, context, PragmaOptions)));
                }
            }
        }
        public override void ExitParserLiteralValue([NotNull] XP.ParserLiteralValueContext context)
        {
            if (context.XsOrigin != null)
            {
                var tokens = ParserLiteralTokens(context.XsOrigin);
                PutParserLiteralValue(context, XSharpParserRuleContext.TokensText(tokens), ParserLiteralHasHours(tokens));
            }
            else
            {
                PutParserLiteralValue(context, context.SourceText, context.Hours != null);
            }
        }

        /// <summary>
        /// The C# expression of a <c>parserLiteralValue</c> with the source text <paramref name="sourceText"/>; <paramref name="hasHours"/>
        /// tells whether the literal has a time.
        /// </summary>
        protected virtual void PutParserLiteralValue(XP.ParserLiteralValueContext context, string sourceText, bool hasHours)
        {
            var elements = DecodeDateTimeConst(sourceText);
            bool ok = false;
            if (elements != null)
            {
                if (elements.Length >= 6)
                {
                    try
                    {
                        var _ = new DateTime(elements[0], elements[1], elements[2], elements[3], elements[4], elements[5]);
                    }
                    catch (Exception e)
                    {
                        var result = GenerateLiteral(0);
                        result = result.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_InvalidLiteral, "DateTime", sourceText, e.Message));
                        context.Put(result);
                        return;
                    }
                    var arg0 = MakeArgument(GenerateLiteral(elements[0]));
                    var arg1 = MakeArgument(GenerateLiteral(elements[1]));
                    var arg2 = MakeArgument(GenerateLiteral(elements[2]));
                    var arg3 = MakeArgument(GenerateLiteral(elements[3]));
                    var arg4 = MakeArgument(GenerateLiteral(elements[4]));
                    var arg5 = MakeArgument(GenerateLiteral(elements[5]));
                    var dateTimeType = GenerateQualifiedName(SystemQualifiedNames.DateTime);
                    var expr = CreateObject(dateTimeType, MakeArgumentList(arg0, arg1, arg2, arg3, arg4, arg5));
                    context.Put(expr);
                    ok = true;
                }
                else if (elements.Length == 3)
                {
                    try
                    {
                        var dt = new DateTime(elements[0], elements[1], elements[2]);
                    }
                    catch (Exception e)
                    {
                        var result = GenerateLiteral(0);
                        result = result.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_InvalidLiteral, "DateTime", sourceText, e.Message));
                        context.Put(result);
                        return;
                    }
                    var arg0 = MakeArgument(GenerateLiteral(elements[0]));
                    var arg1 = MakeArgument(GenerateLiteral(elements[1]));
                    var arg2 = MakeArgument(GenerateLiteral(elements[2]));
                    var dateTimeType = GenerateQualifiedName(SystemQualifiedNames.DateTime);
                    var expr = CreateObject(dateTimeType, MakeArgumentList(arg0, arg1, arg2));
                    context.Put(expr);
                    ok = true;
                }
            }
            if (!ok)
            {
                var result = GenerateLiteral(0);
                result = result.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_InvalidLiteral, "DATETIME", sourceText, ""));
                context.Put(result);

            }
            return;
        }

        public override void ExitLiteralArray([NotNull] XP.LiteralArrayContext context)
        {
            TypeSyntax type = null;
            var (typeContext, elements) = context.XsOrigin != null ? LiteralArrayParts(context.XsOrigin) : (context.Type, context._Elements);
            // detect typed arrays.
            // <LONG> {...} indicates an array of type LONG
            // when no type is specified and the dialect VO or Vulcan the type is USUAL
            if (typeContext != null)
            {
                type = typeContext.Get<TypeSyntax>();
            }
            SeparatedSyntaxList<ExpressionSyntax> exprs;
            if ((elements?.Count ?? 0) > 0)
            {
                //
                var l = _pool.AllocateSeparated<ExpressionSyntax>();
                foreach (var item in elements)
                {
                    if (l.Count > 0)
                        l.AddSeparator(SyntaxFactory.CommaToken);
                    var itemExpr = item.XsOrigin != null ? ArrayElementExpr(item.XsOrigin) : item.Expr;
                    if (itemExpr != null)
                        l.Add(itemExpr.Get<ExpressionSyntax>());
                    else
                        l.Add(NotInDialect(GenerateLiteral(false), "omitting (typed) array elements"));
                }
                exprs = l.ToList();
                _pool.Free(l);
            }
            else
            {
                exprs = default;
            }
            ExpressionSyntax expr;
            var initializer = CreateArrayInitializer(exprs);
            if (type != null)
            {
                expr = _syntaxFactory.ArrayCreationExpression(SyntaxFactory.MakeToken(SyntaxKind.NewKeyword),
                    _syntaxFactory.ArrayType(type,
                    MakeList(_syntaxFactory.ArrayRankSpecifier(
                        SyntaxFactory.OpenBracketToken,
                        MakeSeparatedList<ExpressionSyntax>(
                            _syntaxFactory.OmittedArraySizeExpression(SyntaxFactory.MakeToken(SyntaxKind.OmittedArraySizeExpressionToken))),
                        SyntaxFactory.CloseBracketToken))),
                    initializer);
            }
            else
            {
                expr = _syntaxFactory.ImplicitArrayCreationExpression(SyntaxFactory.MakeToken(SyntaxKind.NewKeyword),
                    SyntaxFactory.OpenBracketToken,
                    default,
                    SyntaxFactory.CloseBracketToken,
                    initializer);
                //if (!isNestedArray(context))
                //{
                //    expr = expr.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_UntypedArrayNotAvailableInDialect, _options.Dialect.ToString()));
                //}
            }
            context.Put(expr);
        }

        public override void ExitArrayElement([NotNull] XP.ArrayElementContext context)
        {
            var expr = context.XsOrigin != null ? ArrayElementExpr(context.XsOrigin) : context.Expr;
            if (expr != null)
                context.Put(expr.Get<ExpressionSyntax>());
            return;
        }

        #endregion
        #region Anonymous Types
        public override void ExitAnonTypeExpression([NotNull] XP.AnonTypeExpressionContext context)
        {
            var anonType = context.XsOrigin != null ? InnerContext<XP.AnonTypeContext>(context.XsOrigin) : context.AnonType;
            context.Put(anonType.Get<AnonymousObjectCreationExpressionSyntax>());
        }

        public override void ExitAnonType([NotNull] XP.AnonTypeContext context)
        {
            context.Put(_syntaxFactory.AnonymousObjectCreationExpression(
                SyntaxFactory.MakeToken(SyntaxKind.NewKeyword),
                SyntaxFactory.OpenBraceToken,
                MakeSeparatedList<AnonymousObjectMemberDeclaratorSyntax>(context.XsOrigin != null ? AnonymousMembers<XP.AnonMemberContext>(context.XsOrigin) : context._Members),
                SyntaxFactory.CloseBraceToken));
        }

        private static bool isAnonymousTypeExpression(ExpressionSyntax expr)
        {
            // COpyied from the Roslyn Language Parser
            while (true)
            {
                switch (expr.Kind)
                {
                    case SyntaxKind.QualifiedName:
                        expr = ((QualifiedNameSyntax)expr).Right;
                        continue;
                    case SyntaxKind.ConditionalAccessExpression:
                        expr = ((ConditionalAccessExpressionSyntax)expr).WhenNotNull;
                        if (expr.Kind == SyntaxKind.MemberBindingExpression)
                        {
                            return true;
                        }

                        continue;
                    case SyntaxKind.IdentifierName:
                    case SyntaxKind.SimpleMemberAccessExpression:
                        return true;
                    default:
                        return false;
                }
            }
        }
        public override void ExitAnonMember([NotNull] XP.AnonMemberContext context)
        {
            NameEqualsSyntax nameEquals = null;
            var (name, exprContext) = context.XsOrigin != null ? AnonymousMemberParts(context.XsOrigin) : (context.Name, context.Expr);
            var expr = exprContext.Get<ExpressionSyntax>();
            if (name != null)
            {
                nameEquals = _syntaxFactory.NameEquals(name.Get<IdentifierNameSyntax>(), SyntaxFactory.EqualsToken);
            }
            var amd = _syntaxFactory.AnonymousObjectMemberDeclarator(nameEquals, expr);
            {
                if (nameEquals == null && !isAnonymousTypeExpression(expr))
                {
                    amd = amd.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_InvalidAnonymousTypeMemberDeclarator));
                }
            }
            context.Put(amd);
        }
        #endregion

        #region Tuples
        public override void ExitTupleExpression([NotNull] XP.TupleExpressionContext context)
        {
            var tupleExpr = context.XsOrigin != null ? InnerContext<XP.TupleExprContext>(context.XsOrigin) : context.TupleExpr;
            context.Put(tupleExpr.Get<TupleExpressionSyntax>());
        }

        public override void ExitTupleType([NotNull] XP.TupleTypeContext context)
        {
            var openParen = SyntaxFactory.OpenParenToken;
            var closeParen = SyntaxFactory.CloseParenToken;
            var elements = MakeSeparatedList<TupleElementSyntax>(context.XsOrigin != null ? TupleTypeElements(context.XsOrigin) : context._Elements);
            context.Put(_syntaxFactory.TupleType(openParen, elements, closeParen));
        }

        public override void ExitTupleTypeElement([NotNull] XP.TupleTypeElementContext context)
        {
            var (datatype, name) = context.XsOrigin != null ? TupleTypeElementParts(context.XsOrigin) : (context.datatype(), context.identifierName());
            var type = datatype.Get<TypeSyntax>();
            var ident = name?.Get<IdentifierNameSyntax>().Identifier;
            context.Put(_syntaxFactory.TupleElement(type, ident));
        }

        public override void ExitTupleExpr([NotNull] XP.TupleExprContext context)
        {
            var openParen = SyntaxFactory.OpenParenToken;
            var closeParen = SyntaxFactory.CloseParenToken;
            var args = MakeSeparatedList<ArgumentSyntax>(context.XsOrigin != null ? AnonymousMembers<XP.TupleExprArgumentContext>(context.XsOrigin) : context._Args);
            context.Put(_syntaxFactory.TupleExpression(openParen, args, closeParen));
        }

        public override void ExitTupleExprArgument([NotNull] XP.TupleExprArgumentContext context)
        {
            NameColonSyntax nameOpt = null;
            var (name, exprContext) = context.XsOrigin != null ? AnonymousMemberParts(context.XsOrigin) : (context.Name, context.Expr);
            if (name != null)
                nameOpt = _syntaxFactory.NameColon(name.Get<IdentifierNameSyntax>(), SyntaxFactory.ColonToken);
            var expr = exprContext.Get<ExpressionSyntax>();
            context.Put(_syntaxFactory.Argument(nameOpt, null, expr));
        }
        #endregion

        #region Codeblocks
        public override void ExitCodeblockExpression([NotNull] XP.CodeblockExpressionContext context)
        {
            if (context.XsOrigin != null)
                context.Put(InnerContext<XSharpParserRuleContext>(context.XsOrigin).Get<ExpressionSyntax>());
            else if (context.CbExpr != null)
                context.Put(context.CbExpr.Get<ExpressionSyntax>());
            else if (context.AnoExpr != null)
                context.Put(context.AnoExpr.Get<ExpressionSyntax>());
        }

        public override void ExitLambdaParameterList([NotNull] XP.LambdaParameterListContext context)
        {
            ParameterListSyntax paramList;
            if (context.XsOrigin != null)
                paramList = LambdaParameterListInner(context.XsOrigin).Get<ParameterListSyntax>();
            else if (context.ImplicitParams != null)
                paramList = context.ImplicitParams.Get<ParameterListSyntax>();
            else
                paramList = context.ExplicitParams.Get<ParameterListSyntax>();
            context.Put(paramList);
        }

        public override void ExitCodeblockCode([NotNull] XP.CodeblockCodeContext context)
        {
            CSharpSyntaxNode block;
            var (exprContext, stmtBlk, exprList) = context.XsOrigin != null
                ? CodeblockCodeParts(context.XsOrigin)
                : (context.Expr, context.StmtBlk, context.ExprList);
            // Convert everything to a stmt like block
            // so it is easier to fix Void expressions as last expression in the list
            if (exprContext != null)
            {
                context.SetSequencePoint(exprContext.Start, exprContext.Stop);
                block = exprContext.Get<ExpressionSyntax>();
            }
            else
            {
                block = stmtBlk?.Get<BlockSyntax>()
                         ?? exprList?.Get<BlockSyntax>()
                         ?? MakeBlock(GenerateEmptyStatement());

            }
            // set debugger sequence point to first statement or first expression
            IXLowerNode first = null;
            if (stmtBlk != null)
            {
                first = stmtBlk.XsOrigin != null ? (IXLowerNode)BlockStatements(stmtBlk.XsOrigin).FirstOrDefault() : stmtBlk._Stmts.FirstOrDefault();
            }
            else if (exprList != null)
            {
                first = (exprList.XsOrigin != null ? CodeblockExprListParts(exprList.XsOrigin).Exprs : exprList._Exprs).FirstOrDefault();
            }
            if (first != null)
            {
                context.SetSequencePoint(first.Start, first.Stop);
            }
            //context.Put(block);
            context.PutUnlinked(block);
        }

        public override void ExitCodeblock([NotNull] XP.CodeblockContext context)
        {
            var (or, p1, p2, lambda, paramListContext, code) = context.XsOrigin != null
                ? CodeblockParts(context.XsOrigin)
                : (context.Or, context.P1, context.P2, context.lambda, context.LambdaParamList, context.Code);
            ParameterListSyntax paramList = paramListContext?.Get<ParameterListSyntax>() ?? EmptyParameterList();
            bool updateparams = false;
            bool isTyped = paramListContext?.XsOrigin != null
                ? LambdaParameterListInner(paramListContext.XsOrigin) is XP.ExplicitAnonymousFunctionParamListContext
                : paramListContext?.ExplicitParams != null;
            if (lambda == null && isTyped)
            {
                //paramList = paramList.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_CodeBlockWithTypeParameters));
                updateparams = true;
            }
            if (lambda != null)
            {
                context.SetSequencePoint(context.Start, lambda);
                bool bWarn;
                if (or == null && p1 == null && p2 == null)
                {
                    // correct lambda
                    bWarn = false;
                }
                else if (or != null)        // no parameters with 2 pipes  || =>
                {
                    bWarn = true;
                }
                else if (p1 != null && p2 != null) // params, or pipes separated with space | a | => or | | =>
                {
                    bWarn = true;
                }
                else // one of the pipes is missing
                {
                    bWarn = false;
                    if (p1 == null)
                    {
                        paramList = paramList.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_SyntaxError, "Opening Pipe ('|') character"));
                    }
                    if (p2 == null)
                    {
                        paramList = paramList.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_SyntaxError, "Closing Pipe ('|') character"));
                    }
                }
                if (bWarn)
                {
                    paramList = paramList.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.WRN_LamdaExpressionWithPipes));
                }
            }
            else
            {
                context.SetSequencePoint(context.Start, code.Start);
            }
            var body = code.Get<CSharpSyntaxNode>();

            if (updateparams)
            {
                // we will have to remove the parameter types and rename the parameters
                // and add typed variables in the body
                var newstmts = new List<StatementSyntax>();
                var newparams = new List<ParameterSyntax>();
                for (int i = 0; i < paramList.Parameters.Count; i++)
                {
                    var param = paramList.Parameters[i];
                    var id = param.Identifier.Text;
                    var newid = XSharpSpecialNames.ClipperParamPrefix + "_" + id;
                    var newparam = _syntaxFactory.Parameter(
                        attributeLists: param.AttributeLists,
                        modifiers: param.Modifiers,
                        type: null, // codeblock parameters have no type !
                        identifier: SyntaxFactory.MakeIdentifier(newid),
                        param.@default);
                    newparams.Add(newparam);
                    var variables = _pool.AllocateSeparated<VariableDeclaratorSyntax>();
                    var expr = _syntaxFactory.IdentifierName(newparam.Identifier);
                    expr.XGenerated = true;
                    var variable = _syntaxFactory.VariableDeclarator(param.Identifier, null,
                        _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, expr));
                    variable.XGenerated = true;
                    variables.Add(variable);
                    var decl = _syntaxFactory.LocalDeclarationStatement(
                        attributeLists: default,
                        awaitKeyword: null,
                        usingKeyword: null,
                        modifiers: default,
                        _syntaxFactory.VariableDeclaration(param.Type, variables),
                        SyntaxFactory.SemicolonToken);
                    decl.XGenerated = true;
                    newstmts.Add(decl);
                    _pool.Free(variables);
                }
                var @params = new List<ParameterSyntax>();
                foreach (var param in newparams)
                {
                    @params.Add(param);
                }
                paramList = MakeParameterList(@params);

                if (body is BlockSyntax block)
                {
                    foreach (var stmt in block.Statements)
                    {
                        newstmts.Add(stmt);
                    }
                }
                else if (body is ExpressionSyntax expr)
                {
                    newstmts.Add(GenerateReturn(expr, true));
                }
                body = MakeBlock(newstmts);
            }
            var node = _syntaxFactory.ParenthesizedLambdaExpression(
                attributeLists: default, // TODO nvk
                modifiers: default,
                returnType: null, // TODO nvk
                parameterList: paramList,
                arrowToken: SyntaxFactory.MakeToken(SyntaxKind.EqualsGreaterThanToken),
                block: body as BlockSyntax,
                expressionBody: body as ExpressionSyntax
                );
            context.Put(node);
        }

        public override void ExitCodeblockParamList([NotNull] XP.CodeblockParamListContext context)
        {
            var @params = new List<ParameterSyntax>();
            foreach (var idCtx in context.XsOrigin != null ? CodeblockParamIds(context.XsOrigin) : context._Ids)
            {
                @params.Add(_syntaxFactory.Parameter(
                    attributeLists: default,
                    modifiers: default,
                    type: null, // codeblock parameters have no type !
                    identifier: idCtx.Get<SyntaxToken>(),
                    @default: null));
            }

            context.Put(MakeParameterList(@params));
        }

        public override void ExitCodeblockExprList([NotNull] XP.CodeblockExprListContext context)
        {
            var (exprs, returnExpr) = context.XsOrigin != null ? CodeblockExprListParts(context.XsOrigin) : (context._Exprs, context.ReturnExpr);
            context.Put(MakeBlock(MakeList<StatementSyntax>(
                from ctx in exprs
                select _syntaxFactory.ExpressionStatement(attributeLists: default,
                    ctx.Get<ExpressionSyntax>(), SyntaxFactory.SemicolonToken),
                GenerateReturn(returnExpr.Get<ExpressionSyntax>())
                )));
        }
        public override void ExitExplicitAnonymousFunctionParameter([NotNull] XP.ExplicitAnonymousFunctionParameterContext context)
        {
            var (id, mod, typeContext) = context.XsOrigin != null ? ExplicitParamParts(context.XsOrigin) : (context.Id, context.Mod, context.Type);
            var type = typeContext.Get<TypeSyntax>();
            var par = _syntaxFactory.Parameter(
                attributeLists: default,
                modifiers: mod.GetList<SyntaxToken>(),
                type: type,
                identifier: id.Get<SyntaxToken>(),
                @default: null
                );
            context.Put(par);
        }

        public override void ExitExplicitAnonymousFunctionParamList([NotNull] XP.ExplicitAnonymousFunctionParamListContext context)
        {
            var @params = new List<ParameterSyntax>();
            foreach (var param in context.XsOrigin != null ? ExplicitParams(context.XsOrigin) : context._Params)
            {
                @params.Add(param.Get<ParameterSyntax>());
            }
            context.Put(MakeParameterList(@params));
        }

        public override void ExitAnonymousMethodExpression([NotNull] XP.AnonymousMethodExpressionContext context)
        {
            var (asyncToken, delegateToken, paramList, code) = context.XsOrigin != null
                ? AnonymousMethodParts(context.XsOrigin)
                : (context.Async, context.Delegate, context.ParamList, context.Code);
            if (code.CsNode is not BlockSyntax block)
            {
                block = MakeBlock(GenerateExpressionStatement(code.Get<ExpressionSyntax>(), context));
            }
            SyntaxList<SyntaxToken> modifiers = default;
            if (asyncToken != null)
            {
                modifiers = MakeList(asyncToken.SyntaxKeyword());
            }
            var ame = _syntaxFactory.AnonymousMethodExpression(
                modifiers: modifiers,
                delegateToken.SyntaxKeyword(),
                paramList.Get<ParameterListSyntax>(),
                block,
                expressionBody: null);
            context.Put(ame);

        }

        #endregion

        #region LINQ
        public override void ExitQueryExpression([NotNull] XP.QueryExpressionContext context)
        {
            var query = context.XsOrigin != null ? LinqQuery(context.XsOrigin) : context.Query;
            context.Put(query.Get<QueryExpressionSyntax>());
        }

        public override void ExitLinqQuery([NotNull] XP.LinqQueryContext context)
        {
            var (from, body) = context.XsOrigin != null ? LinqQueryParts(context.XsOrigin) : (context.From, context.Body);
            context.Put(_syntaxFactory.QueryExpression(
                from.Get<FromClauseSyntax>(),
                body.Get<QueryBodySyntax>()
                ));
        }

        public override void ExitFromClause([NotNull] XP.FromClauseContext context)
        {
            var (id, type, expr) = context.XsOrigin != null ? FromClauseParts(context.XsOrigin) : (context.Id, context.Type, context.Expr);
            context.Put(_syntaxFactory.FromClause(SyntaxFactory.MakeToken(SyntaxKind.FromKeyword),
                type?.Get<TypeSyntax>(),
                id.Get<SyntaxToken>(),
                SyntaxFactory.MakeToken(SyntaxKind.InKeyword),
                expr.Get<ExpressionSyntax>()
                ));
        }

        public override void ExitQueryBody([NotNull] XP.QueryBodyContext context)
        {
            var (clauses, selectOrGroup, continuation) = context.XsOrigin != null ? QueryBodyParts(context.XsOrigin) : (context._Bodyclauses, context.SorG, context.Continuation);
            context.Put(_syntaxFactory.QueryBody(
                MakeList<QueryClauseSyntax>(clauses),
                selectOrGroup.Get<SelectOrGroupClauseSyntax>(),
                continuation?.Get<QueryContinuationSyntax>()
                ));
        }

        public override void ExitFromBodyClause([NotNull] XP.FromBodyClauseContext context)
        {
            var from = context.XsOrigin != null ? BodyFromClause(context.XsOrigin) : context.From;
            context.Put(from.Get<FromClauseSyntax>());
        }

        public override void ExitLetClause([NotNull] XP.LetClauseContext context)
        {
            var (id, expr) = context.XsOrigin != null ? LetClauseParts(context.XsOrigin) : (context.Id, context.Expr);
            context.Put(_syntaxFactory.LetClause(
                SyntaxFactory.MakeToken(SyntaxKind.LetKeyword),
                id.Get<SyntaxToken>(),
                SyntaxFactory.EqualsToken,
                expr.Get<ExpressionSyntax>()
                ));
        }

        public override void ExitWhereClause([NotNull] XP.WhereClauseContext context)
        {
            var (where, expr) = context.XsOrigin != null ? WhereClauseParts(context.XsOrigin) : (context.W, context.Expr);
            context.Put(_syntaxFactory.WhereClause(
                where.SyntaxKeyword(),
                expr.Get<ExpressionSyntax>()
                ));
        }

        public override void ExitJoinClause([NotNull] XP.JoinClauseContext context)
        {
            var (join, inKeyword, on, equals) = context.XsOrigin != null ? JoinClauseKeywords(context.XsOrigin) : (context.J, context.I, context.O, context.E);
            var (id, type, expr, onExpr, eqExpr, into) = context.XsOrigin != null
                ? JoinClauseParts(context.XsOrigin)
                : (context.Id, context.Type, context.Expr, context.OnExpr, context.EqExpr, context.Into);
            context.Put(_syntaxFactory.JoinClause(
                join.SyntaxKeyword(),
                type?.Get<TypeSyntax>(),
                id.Get<SyntaxToken>(),
                inKeyword.SyntaxKeyword(),
                expr.Get<ExpressionSyntax>(),
                on.SyntaxKeyword(),
                onExpr.Get<ExpressionSyntax>(),
                equals.SyntaxKeyword(),
                eqExpr.Get<ExpressionSyntax>(),
                into?.Get<JoinIntoClauseSyntax>()
                ));
        }

        public override void ExitJoinIntoClause([NotNull] XP.JoinIntoClauseContext context)
        {
            var (into, id) = context.XsOrigin != null ? JoinIntoParts(context.XsOrigin) : (context.I, context.Id);
            context.Put(_syntaxFactory.JoinIntoClause(
                into.SyntaxKeyword(),
                id.Get<SyntaxToken>()));
        }

        public override void ExitOrderbyClause([NotNull] XP.OrderbyClauseContext context)
        {
            var (orderBy, orders) = context.XsOrigin != null ? OrderByParts(context.XsOrigin) : (context.O, context._Orders);
            context.Put(_syntaxFactory.OrderByClause(
                orderBy.SyntaxKeyword(),
                MakeSeparatedList<OrderingSyntax>(orders)
                ));
        }

        public override void ExitOrdering([NotNull] XP.OrderingContext context)
        {
            var (expr, directionToken) = context.XsOrigin != null ? OrderingParts(context.XsOrigin) : (context.Expr, context.Direction);
            SyntaxToken direction = directionToken != null ? directionToken.SyntaxKeyword() : SyntaxFactory.MakeToken(SyntaxKind.AscendingKeyword);
            SyntaxKind kind;
            if (directionToken != null && directionToken.Type == XP.DESCENDING)
            {
                kind = SyntaxKind.DescendingOrdering;
            }
            else
            {
                kind = SyntaxKind.AscendingOrdering;
            }
            context.Put(_syntaxFactory.Ordering(kind, expr.Get<ExpressionSyntax>(), direction));

        }

        public override void ExitSelectClause([NotNull] XP.SelectClauseContext context)
        {
            var (select, expr) = context.XsOrigin != null ? SelectClauseParts(context.XsOrigin) : (context.S, context.Expr);
            context.Put(_syntaxFactory.SelectClause(
                select.SyntaxKeyword(),
                expr.Get<ExpressionSyntax>()
                ));
        }

        public override void ExitGroupClause([NotNull] XP.GroupClauseContext context)
        {
            var (group, expr, by, byExpr) = context.XsOrigin != null ? GroupClauseParts(context.XsOrigin) : (context.G, context.Expr, context.B, context.ByExpr);
            context.Put(_syntaxFactory.GroupClause(
                group.SyntaxKeyword(),
                expr.Get<ExpressionSyntax>(),
                by.SyntaxKeyword(),
                byExpr.Get<ExpressionSyntax>()
                ));
        }

        public override void ExitQueryContinuation([NotNull] XP.QueryContinuationContext context)
        {
            var (into, id, body) = context.XsOrigin != null ? QueryContinuationParts(context.XsOrigin) : (context.I, context.Id, context.Body);
            context.Put(_syntaxFactory.QueryContinuation(
                into.SyntaxKeyword(),
                id.Get<SyntaxToken>(),
                body.Get<QueryBodySyntax>()
                ));
        }

        #endregion
        #region Type Names
        public override void ExitNativeType([NotNull] XP.NativeTypeContext context)
        {
            var token = context.XsOrigin != null ? context.XsOrigin.FirstToken : context.Token;
            switch (token.Type)
            {
                case XP.PTR:
                    context.Put(_syntaxFactory.PointerType(VoidType, SyntaxFactory.MakeToken(SyntaxKind.AsteriskToken)));
                    break;
                case XP.DYNAMIC:
                    context.Put(_syntaxFactory.IdentifierName(token.SyntaxIdentifier()));
                    break;
                case XP.DATETIME:
                    context.Put(_syntaxFactory.IdentifierName(token.SyntaxIdentifier()));
                    break;
                case XP.NINT:
                    context.Put(_syntaxFactory.IdentifierName(token.SyntaxIdentifier()));
                    break;
                case XP.NUINT:
                    context.Put(_syntaxFactory.IdentifierName(token.SyntaxIdentifier()));
                    break;
                default:
                    context.Put(_syntaxFactory.PredefinedType(token.SyntaxNativeType()));
                    break;
            }
        }

        public override void ExitUsualTypeNameExpression([NotNull] XP.UsualTypeNameExpressionContext context)
        {
            var name = context.XsOrigin != null ? ValueContext<XP.UsualTypeNameContext>(context.XsOrigin) : context.Name;
            context.Put(name.Get<LiteralExpressionSyntax>());
        }

        public override void ExitTypeExpression([NotNull] XP.TypeExpressionContext context)
        {
            var type = context.XsOrigin != null ? OwnTypeName(context.XsOrigin) : context.Type;
            context.Put(type.Get<TypeSyntax>());
        }

        public override void ExitUsualTypeName([NotNull] XP.UsualTypeNameContext context)
        {
            /*
             * Please note that these numbers must match the BT_  types in basetype.h from VO:
             * Vulcan has added 2 numbers for 64 bit types INT64 (22) and UINT64 (23)
             * We have added 4 numbers for CHAR (24), DYNAMIC (25), DATETIME(26) and DECIMAL (27)
             * The Vulcan Runtime has an internal UsualType Enum that has matching values.
             *   #define BT_VOID         0       // == NIL
             *   #define BT_LONG         1       // signed long
             *   #define BT_DATE         2       //
             *   #define BT_FLOAT        3       // internal real format
             *   #define BT_FIXED        4       // internal fixed format
             *   #define BT_ARRAY        5       // array (ptr)
             *   #define BT_OP           6       // object pointer
             *   #define BT_STR          7       // string
             *   #define BT_LOGIC        8
             *   #define BT_CODE         9       // code block
             *   #define BT_SYMBOL       10      // atom nr in symbol atom table
             *
             *   #define BT_BYTE         11      // byte
             *   #define BT_INT          12      // signed int
             *   #define BT_WORD         13      // word
             *   #define BT_DWORD        14      // dword
             *   #define BT_REAL4        15      // C float
             *   #define BT_REAL8        16      // C double
             *   #define BT_PSZ          17      // PSZ
             *   #define BT_PTR          18      // raw ptr
             *   #define BT_POLY         19      // polymorphic
             * */
            int type;
            string text;
            if (context.XsOrigin != null)
            {
                var token = UsualTypeNameToken(context.XsOrigin);
                type = token.Type;
                text = token.Text;
            }
            else
            {
                if (context.XType != null)
                    type = context.XType.Token.Type;
                else
                    type = context.NativeType.Token.Type;
                text = context.GetText();
            }
            switch (type)
            {
                case XSharpLexer.ARRAY:
                    context.Put(GenerateLiteral(5));
                    break;
                case XSharpLexer.BINARY:                  // New in XSharp
                    context.Put(GenerateLiteral(29));
                    break;
                case XSharpLexer.BYTE:
                    context.Put(GenerateLiteral(11));
                    break;
                case XSharpLexer.CHAR:
                    context.Put(GenerateLiteral(24));         // New in XSharp
                    break;
                case XSharpLexer.CODEBLOCK:
                    context.Put(GenerateLiteral(9));
                    break;
                case XSharpLexer.CURRENCY:                  // New in XSharp
                    context.Put(GenerateLiteral(28));
                    break;
                case XSharpLexer.DATE:
                    context.Put(GenerateLiteral(2));
                    break;
                case XSharpLexer.DATETIME:                  // New in XSharp
                    context.Put(GenerateLiteral(26));
                    break;
                case XSharpLexer.DECIMAL:                   // New in XSharp
                    context.Put(GenerateLiteral(27));
                    break;
                case XSharpLexer.DYNAMIC:                   // New in XSharp
                    context.Put(GenerateLiteral(25));
                    break;
                case XSharpLexer.DWORD:
                    context.Put(GenerateLiteral(14));
                    break;
                case XSharpLexer.FLOAT:
                    context.Put(GenerateLiteral(3));
                    break;
                case XSharpLexer.INT:
                case XSharpLexer.LONGINT:
                    context.Put(GenerateLiteral(1));
                    break;
                case XSharpLexer.INT64:
                    context.Put(GenerateLiteral(22));     // New in Vulcan
                    break;
                case XSharpLexer.LOGIC:
                    context.Put(GenerateLiteral(8));
                    break;
                case XSharpLexer.OBJECT:
                    context.Put(GenerateLiteral(6));
                    break;
                case XSharpLexer.PSZ:
                    context.Put(GenerateLiteral(17));
                    break;
                case XSharpLexer.PTR:
                    context.Put(GenerateLiteral(18));
                    break;
                case XSharpLexer.REAL4:
                    context.Put(GenerateLiteral(15));
                    break;
                case XSharpLexer.REAL8:
                    context.Put(GenerateLiteral(16));
                    break;
                case XSharpLexer.SHORTINT:
                    context.Put(GenerateLiteral(12));
                    break;
                case XSharpLexer.STRING:
                    context.Put(GenerateLiteral(7));
                    break;
                case XSharpLexer.SYMBOL:
                    context.Put(GenerateLiteral(10));
                    break;
                case XSharpLexer.UINT64:
                    context.Put(GenerateLiteral(23));         // New in Vulcan
                    break;
                case XSharpLexer.USUAL:
                    context.Put(GenerateLiteral(19));
                    break;
                case XSharpLexer.VOID:
                    context.Put(GenerateLiteral(0));
                    break;
                case XSharpLexer.WORD:
                    context.Put(GenerateLiteral(13));
                    break;
                default:
                    context.Put(GenerateLiteral(0).WithAdditionalDiagnostics(
                        new SyntaxDiagnosticInfo(ErrorCode.ERR_UnknownLiteralTypeName, text)));
                    break;
            }
        }
        #endregion

        #region  object and collection initializers
        static bool inArrayCtorCall([NotNull] XSharpParserRuleContext context)
        {
            var p = context.Parent;
            while (p != null & !(p is XP.CtorCallContext))
                p = p.Parent;
            return (p is XP.CtorCallContext cc) ? cc.Type is XP.ArrayDatatypeContext : false;
        }
        public override void ExitObjectinitializer([NotNull] XP.ObjectinitializerContext context)
        {
            var members = context.XsOrigin != null ? ObjectInitializerMembers(context.XsOrigin) : context._Members;
            var objinit = _syntaxFactory.InitializerExpression(
                SyntaxKind.ObjectInitializerExpression,
                SyntaxFactory.OpenBraceToken,
                MakeSeparatedList<ExpressionSyntax>(members),
                SyntaxFactory.CloseBraceToken);
            context.Put(objinit);
        }
        public override void ExitCollectioninitializer([NotNull] XP.CollectioninitializerContext context)
        {
            ExpressionSyntax expr;
            var elements = MakeSeparatedList<ExpressionSyntax>(context.XsOrigin != null ? CollectionInitializerMembers(context.XsOrigin) : context._Members);
            if (inArrayCtorCall(context))
            {
                expr = CreateArrayInitializer(elements);
            }
            else
            {
                expr = _syntaxFactory.InitializerExpression(
                    SyntaxKind.CollectionInitializerExpression,
                    SyntaxFactory.OpenBraceToken,
                    elements,
                    SyntaxFactory.CloseBraceToken);
            }
            context.Put(expr);
        }
        public override void ExitMemberinitializer([NotNull] XP.MemberinitializerContext context)
        {
            var (name, value) = context.XsOrigin != null ? MemberinitializerParts(context.XsOrigin) : (context.Name, context.Expr);
            var memberinit = _syntaxFactory.AssignmentExpression(
                SyntaxKind.SimpleAssignmentExpression,
                name.Get<ExpressionSyntax>(),
                SyntaxFactory.EqualsToken,
                value.Get<ExpressionSyntax>());
            context.Put(memberinit);
        }
        public override void ExitObjectOrCollectioninitializer([NotNull] XP.ObjectOrCollectioninitializerContext context)
        {
            if (context.XsOrigin != null)
                context.Put(InitializerInner(context.XsOrigin).Get<ExpressionSyntax>());
            else if (context.ObjInit != null)
                context.Put(context.ObjInit.Get<ExpressionSyntax>());
            else
                context.Put(context.CollInit.Get<ExpressionSyntax>());
        }
        public override void ExitInitializervalue([NotNull] XP.InitializervalueContext context)
        {
            if (context.XsOrigin != null)
                context.Put(InitializerContent(context.XsOrigin).Get<ExpressionSyntax>());
            else if (context.Expr != null)
                context.Put(context.Expr.Get<ExpressionSyntax>());
            else
                context.Put(context.Init.Get<ExpressionSyntax>());
        }
        public override void ExitComplexInitExpr([NotNull] XP.ComplexInitExprContext context)
        {
            var members = MakeSeparatedList<ExpressionSyntax>(context.XsOrigin != null ? CollectionInitializerMembers(context.XsOrigin) : context._Members);
            ExpressionSyntax expr;
            if (inArrayCtorCall(context))
            {
                expr = CreateArrayInitializer(members);
            }
            else
            {
                expr = _syntaxFactory.InitializerExpression(
                     SyntaxKind.ComplexElementInitializerExpression,
                    SyntaxFactory.OpenBraceToken,
                    members,
                    SyntaxFactory.CloseBraceToken);
            }
            context.Put(expr);
        }
        public override void ExitInitializerMember([NotNull] XP.InitializerMemberContext context)
        {
            if (context.XsOrigin != null)
                context.Put(InitializerContent(context.XsOrigin).Get<ExpressionSyntax>());
            else if (context.Expr != null)
                context.Put(context.Expr.Get<ExpressionSyntax>());
            else
                context.Put(context.Init.Get<ExpressionSyntax>());
        }
        #endregion


        VariableDesignationSyntax GetDesignation(IXParseTree id)
        {
            if (id == null || id.GetText() == "_")
            {
                return _syntaxFactory.DiscardDesignation(SyntaxFactory.MakeToken(SyntaxKind.UnderscoreToken, "_"));
            }
            else
            {
                return _syntaxFactory.SingleVariableDesignation(id.Get<SyntaxToken>());
            }
        }
        public override void ExitDesignationTypeExpr([NotNull] XP.DesignationTypeExprContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerDesignationTypeExpr(context.XsNode);
                return;
            }
            var args = _pool.AllocateSeparated<ArgumentSyntax>();
            foreach (var loc in context._Locals)
            {
                if (args.Count > 0)
                    args.AddSeparator(SyntaxFactory.CommaToken);
                var expr = loc.Get<DeclarationExpressionSyntax>();
                args.Add(MakeArgument(expr));
            }
            context.Put(_syntaxFactory.TupleExpression(SyntaxFactory.OpenParenToken, args, SyntaxFactory.CloseParenToken));
            _pool.Free(args);
        }
        public override void ExitLocalDesignation([NotNull] XP.LocalDesignationContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerLocalDesignation(context.XsNode);
                return;
            }
            VariableDesignationSyntax designation = GetDesignation(context.Id);
            var expression = _syntaxFactory.DeclarationExpression(context.Type.Get<TypeSyntax>(), designation);
            context.Put(expression);
        }

        public override void ExitDesignationExpr([NotNull] XP.DesignationExprContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerDesignationExpr(context.XsNode);
                return;
            }
            var variables = _pool.AllocateSeparated<VariableDesignationSyntax>();
            foreach (var id in context._Ids)
            {
                if (variables.Count > 0)
                    variables.AddSeparator(SyntaxFactory.CommaToken);
                variables.Add(GetDesignation(id));
            }
            var varDesign = _syntaxFactory.ParenthesizedVariableDesignation(SyntaxFactory.OpenParenToken, variables, SyntaxFactory.CloseParenToken);
            _pool.Free(variables);
            context.Put(_syntaxFactory.DeclarationExpression(_impliedType, varDesign));
        }
        #endregion

        #region ExpressionParser

        protected ExpressionSyntax ParseSubExpression(string expression, out string extraText, IToken starttoken, List<ParseErrorData> parseErrors)
        {
            // do not include the standard defs here. These have already been processed at the file level
            var options = _options.WithNoStdDef(true);
            // add spaces to the offset of the first token in the result matches the offset of the "anchor"
            var lexer = XSharpLexer.Create(expression, _fileName, options);
            lexer.OffSet = starttoken.StartIndex;
            extraText = null;
            BufferedTokenStream tokenStream;
            try
            {
                tokenStream = lexer.GetTokenStream();
                tokenStream.Fill();
                if (lexer.HasPreprocessorTokens)
                {
                    var pp = new XSharpPreprocessor(lexer, tokenStream, options, _fileName, Encoding.Unicode, Text.SourceHashAlgorithm.Sha256, parseErrors);
                    var ppTokens = pp.PreProcess();
                    tokenStream = new CommonTokenStream(new XSharpListTokenSource(lexer, ppTokens));
                    tokenStream.Fill();
                }
                else
                {
                    tokenStream = new CommonTokenStream(new XSharpListTokenSource(lexer, tokenStream.GetTokens()));
                    tokenStream.Fill();
                }
            }
            catch (Exception e)
            {
                parseErrors.Add(new ParseErrorData(_fileName, ErrorCode.ERR_Internal, e.Message, e.StackTrace));
                tokenStream = new BufferedTokenStream(new XSharpListTokenSource(lexer, new List<IToken>()));
                tokenStream.Fill();
            }
            // adjust line numbers in generated tokens
            // this is needed because otherwise pragma options checks that use the line number will not work correctly
            // the columns are adjusted to report errors at the location of the expression in the source
            foreach (XSharpToken token in tokenStream.GetTokens())
            {
                if (token.Line == 1)
                {
                    token.Column += starttoken.Column;
                }
                token.Line += starttoken.Line - 1;
            }
            var parser = new XSharpParser(tokenStream);
            parser.SetLLMode(_fileName, parseErrors);
            parser.Options = _options;
            XSharpParserRuleContext tree;
            try
            {
                tree = parser.expression();

                // check to see if the whole expression was matched. If not then there may be a syntax error
                int t = tokenStream.La(1);
                string textafter = "";
                while (t != XSharpLexer.EOS && t != XSharpLexer.Eof)
                {
                    var token = tokenStream.Lt(1);
                    tokenStream.Consume();
                    textafter += token.Text;
                    t = tokenStream.La(1);
                }
                if (textafter.Length > 0)
                    extraText = textafter;
            }
            catch (Exception e)
            {
                parseErrors.Add(new ParseErrorData(_fileName, ErrorCode.ERR_Internal, e.Message, e.StackTrace));
                tree = new XSharpParserRuleContext();
            }
            var errchecker = new XSharpParseErrorAnalysis(parser, parseErrors, _options, PragmaOptions);
            var walker = new ParseTreeWalker();
            walker.Walk(errchecker, tree);
            if (parseErrors.Count == 0)
            {
                try
                {
                    var transform = CreateWalker(parser);
                    transform.PragmaOptions.AddRange(PragmaOptions);
                    // add our current entity so there is a context for memvars and fields
                    transform.Entities.Push(this.CurrentEntity);
                    walker.Walk(transform, tree);
                    walker.Walk(new XSharpClearSequences(), tree);
                    this.MergeParseResults(transform);

                }
                catch (Exception e)
                {
                    parseErrors.Add(new ParseErrorData(_fileName, ErrorCode.ERR_Internal, e.Message, e.StackTrace));
                }
            }
            return tree.Get<ExpressionSyntax>();
        }
        protected virtual XSharpTreeTransformationCore CreateWalker(XSharpParser parser)
        {
            return new XSharpTreeTransformationCore(parser, _options, _pool, _syntaxFactory, _fileName);
        }

        protected virtual void MergeParseResults(XSharpTreeTransformationCore subparser)
        {
            if (subparser.ParseErrors.Count > 0)
            {
                this.ParseErrors.AddRange(subparser.ParseErrors);
            }
        }
        #endregion

    }
}

