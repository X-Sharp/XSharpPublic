//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable

using InternalSyntax = Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using System.Linq;
using System.Collections.Generic;
using System;
using Antlr4.Runtime.Tree;
using Antlr4.Runtime;
using Antlr4.Runtime.Misc;
using Antlr4.Runtime.Atn;
using System.Diagnostics;
using static LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;



#if !VSPARSER
using CoreInternalSyntax = Microsoft.CodeAnalysis.Syntax.InternalSyntax;
using XsNode = XSharp.Syntax.Bridge.XsNode;

#endif
namespace LanguageService.CodeAnalysis.XSharp.SyntaxParser
{
    using Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax;
    internal class XSharpErrorListener : IAntlrErrorListener<IToken>
    {
        readonly String _fileName;
        readonly IList<ParseErrorData> _parseErrors;
        internal XSharpErrorListener(String FileName, IList<ParseErrorData> parseErrors) : base()
        {
            _fileName = FileName;
            _parseErrors = parseErrors;
        }

        public void SyntaxError(IRecognizer recognizer, IToken offendingSymbol, int line, int charPositionInLine, string msg, RecognitionException e)
        {
            if (e?.OffendingToken != null)
            {
                //Debug.WriteLine(_fileName+"(" + e.OffendingToken.Line + "," + e.OffendingToken.Column + "): error: " + msg);
                _parseErrors.Add(new ParseErrorData(e.OffendingToken, ErrorCode.ERR_ParserError, msg));
            }
            else if (offendingSymbol != null)
            {
                //Debug.WriteLine(_fileName + "(" + offendingSymbol.Line + "," + offendingSymbol.Column + "): error: " + msg);
                _parseErrors.Add(new ParseErrorData(offendingSymbol, ErrorCode.ERR_ParserError, msg));
            }
            else
            {
                //Debug.WriteLine(_fileName + "(" + line + 1 + "," + charPositionInLine + 1 + "): error: " + msg);
                _parseErrors.Add(new ParseErrorData(_fileName, ErrorCode.ERR_ParserError, msg));
            }
        }
    }

#if !VSPARSER
    /// <summary>Per member flags and memvar/field declarations the transformation records and the binder and lowering read.</summary>
    public class MemberData
    {
        MemberFlags flags;
        #region Getters/Setters
        void setFlags(MemberFlags newFlag, bool set)
        {
            if (set)
                flags |= newFlag;
            else
                flags &= ~newFlag;
            return;
        }
        public bool HasClipperCallingConvention
        {
            get { return flags.HasFlag(MemberFlags.ClipperCallingConvention); }
            set { setFlags(MemberFlags.ClipperCallingConvention, value); }
        }
        public bool HasDeclaredParameters => HasParametersStmt || HasLParametersStmt || HasFormalParameters;
        public bool HasParametersStmt
        {
            get { return flags.HasFlag(MemberFlags.HasParametersStmt); }
            set { setFlags(MemberFlags.HasParametersStmt, value); }
        }
        public bool HasLParametersStmt
        {
            get { return flags.HasFlag(MemberFlags.HasLParametersStmt); }
            set { setFlags(MemberFlags.HasLParametersStmt, value); }
        }
        public bool HasFormalParameters
        {
            get { return flags.HasFlag(MemberFlags.HasFormalParameters); }
            set { setFlags(MemberFlags.HasFormalParameters, value); }
        }
        public bool HasMissingReturnType
        {
            get { return flags.HasFlag(MemberFlags.MissingReturnType); }
            set { setFlags(MemberFlags.MissingReturnType, value); }
        }
        public bool HasTypedParameter
        {
            get { return flags.HasFlag(MemberFlags.HasTypedParameter); }
            set { setFlags(MemberFlags.HasTypedParameter, value); }
        }
        public bool UsesPSZ
        {
            get { return flags.HasFlag(MemberFlags.UsesPSZ); }
            set { setFlags(MemberFlags.UsesPSZ, value); }
        }
        public bool MustBeUnsafe
        {
            get { return flags.HasFlag(MemberFlags.MustBeUnsafe); }
            set { setFlags(MemberFlags.MustBeUnsafe, value); }
        }

        public bool MustBeVoid            // Assign, SET, Event Accessor
        {
            get { return flags.HasFlag(MemberFlags.MustBeVoid); }
            set { setFlags(MemberFlags.MustBeVoid, value); }
        }
        public bool IsInitAxit            // init or axit with /vo1
        {
            get { return flags.HasFlag(MemberFlags.IsInitAxit); }
            set { setFlags(MemberFlags.IsInitAxit, value); }
        }

        public bool HasDimVar
        {
            get { return flags.HasFlag(MemberFlags.HasDimVar); }
            set { setFlags(MemberFlags.HasDimVar, value); }
        }
        public bool HasSync
        {
            get { return flags.HasFlag(MemberFlags.HasSync); }
            set { setFlags(MemberFlags.HasSync, value); }
        }
        public bool HasAddressOf
        {
            get { return flags.HasFlag(MemberFlags.HasAddressOf); }
            set { setFlags(MemberFlags.HasAddressOf, value); }
        }
        public bool HasMemVars
        {
            get { return flags.HasFlag(MemberFlags.HasMemVars); }
            set { setFlags(MemberFlags.HasMemVars, value); }
        }
        public bool HasUndeclared
        {
            get { return flags.HasFlag(MemberFlags.HasUndeclared); }
            set { setFlags(MemberFlags.HasUndeclared, value); }
        }
        public bool HasMemVarLevel
        {
            get { return flags.HasFlag(MemberFlags.HasMemVarLevel); }
            set { setFlags(MemberFlags.HasMemVarLevel, value); }
        }
        public bool UsesPCount
        {
            get { return flags.HasFlag(MemberFlags.UsesPCount); }
            set { setFlags(MemberFlags.UsesPCount, value); }
        }
        public bool HasYield
        {
            get { return flags.HasFlag(MemberFlags.HasYield); }
            set { setFlags(MemberFlags.HasYield, value); }
        }
        public bool IsInitProcedure
        {
            get { return flags.HasFlag(MemberFlags.IsInitProcedure); }
            set { setFlags(MemberFlags.IsInitProcedure, value); }
        }
        public bool IsEntryPoint
        {
            get { return flags.HasFlag(MemberFlags.IsEntryPoint); }
            set { setFlags(MemberFlags.IsEntryPoint, value); }
        }
        public bool IsProperty
        {
            get { return flags.HasFlag(MemberFlags.IsProperty); }
            set { setFlags(MemberFlags.IsProperty, value); }
        }
        public bool ParameterAssign
        {
            get { return flags.HasFlag(MemberFlags.ParameterAssign); }
            set { setFlags(MemberFlags.ParameterAssign, value); }
        }
        public bool ParameterAccess
        {
            get { return flags.HasFlag(MemberFlags.ParameterAccess); }
            set { setFlags(MemberFlags.ParameterAccess, value); }
        }

        public bool ParameterUsed => ParameterAssign || ParameterAccess;
        public bool HasExplicitOverride
        {
            get { return flags.HasFlag(MemberFlags.HasExplicitOverride); }
            set { setFlags(MemberFlags.HasExplicitOverride, value); }
        }
        public bool HasExplicitVirtual
        {
            get { return flags.HasFlag(MemberFlags.HasExplicitVirtual); }
            set { setFlags(MemberFlags.HasExplicitVirtual, value); }
        }

        public bool HasThisForm
        {
            get { return flags.HasFlag(MemberFlags.HasThisForm); }
            set { setFlags(MemberFlags.HasThisForm, value); }
        }
        public bool HasThisInCodeBlock
        {
            get { return flags.HasFlag(MemberFlags.HasThisInCodeBlock); }
            set { setFlags(MemberFlags.HasThisInCodeBlock, value); }
        }
        public bool UsesArgs
        {
            get { return flags.HasFlag(MemberFlags.UsesArgs); }
            set { setFlags(MemberFlags.UsesArgs, value); }
        }

        #endregion
        internal MemVarFieldInfoList Fields = null;
        string ClearName(string name)
        {
            if (name.StartsWith("@@"))
                name = name.Substring(2);
            return name;
        }
        internal MemVarFieldInfo AddField(string name, string Alias, XSharpParserRuleContext context)
        {
            name = ClearName(name);
            if (Fields == null)
            {
                Fields = new MemVarFieldInfoList();
            }
            MemVarFieldInfo info;
            if (Fields.ContainsKey(name))
            {
                info = Fields[name];
            }
            else
            {
                info = new MemVarFieldInfo(name, Alias, context);
                Fields.Add(info);
            }
            return info;
        }
        internal MemVarFieldInfo GetField(string name)
        {
            name = ClearName(name);
            if (Fields != null && Fields.TryGetValue(name, out var field))
            {
                return field;
            }
            return null;
        }

    }

    [Flags]
    enum MemberFlags : int
    {
        None = 0,
        ClipperCallingConvention = 1 << 0,
        MissingReturnType = 1 << 1,
        UsesPSZ = 1 << 2,
        MustBeUnsafe = 1 << 3,
        HasTypedParameter = 1 << 4,
        HasLParametersStmt = 1 << 5,
        HasParametersStmt = 1 << 6,
        MustBeVoid = 1 << 7,
        IsInitAxit = 1 << 8,
        HasDimVar = 1 << 9,
        HasSync = 1 << 10,
        HasAddressOf = 1 << 11,
        IsInitProcedure = 1 << 12,
        HasMemVars = 1 << 13,
        HasYield = 1 << 14,
        HasFormalParameters = 1 << 15,
        IsEntryPoint = 1 << 16,
        HasUndeclared = 1 << 17,
        HasMemVarLevel = 1 << 18,
        UsesPCount = 1 << 19,
        ParameterAssign = 1 << 20,
        HasExplicitVirtual = 1 << 21,
        HasExplicitOverride = 1 << 22,
        IsProperty = 1 << 23,
        HasThisForm = 1 << 24,
        HasThisInCodeBlock = 1 << 25,
        UsesArgs = 1 << 26,
        ParameterAccess = 1 << 27

    }
#endif

    public partial class XSharpParser
    {
        public List<PragmaOption> PragmaOptions;
        public CSharpParseOptions Options { get; set; }
        public bool AllowNamedArgs => Options.AllowNamedArguments;
        public bool IsXPP => Options.Dialect == XSharpDialect.XPP;
        public bool IsFox => Options.Dialect == XSharpDialect.FoxPro;
        public bool IsVO => Options.Dialect switch { XSharpDialect.VO => true, XSharpDialect.Vulcan => true, _ => false };
        public bool AllowTypeAsNumber
        {
            get
            {
                switch (Options.Dialect)
                {
                    case XSharpDialect.Core:
                    case XSharpDialect.VO:
                    case XSharpDialect.Vulcan:
                    case XSharpDialect.XBaseNet:
                        return true;
                    case XSharpDialect.XPP:
                    case XSharpDialect.Harbour:
                    case XSharpDialect.FoxPro:
                    default:
                        return false;
                }
            }
        }
        public bool ModernSyntax => Options.ModernSyntax;
        public bool HasMemVars
        {
            get
            {
                return Options.HasOption(CompilerOption.MemVars, (XSharpParserRuleContext) this.Context, PragmaOptions);
            }
        }
        bool ExpectToken(int type)
        {
            int icurrent = 1;
            var la = InputStream.La(icurrent);
            while (la != type && la != EOS && la != Eof)
            {
                icurrent += 1;
                la = InputStream.La(icurrent);
            }
            return la == type;
        }

        bool IsTypeCastAllowed()
        {
            // after we added support for the WITH statement the following code was incorrectly recognized as typecast
            // ? (n):ToString()
            // we don't worry here about the correct order of () and []. The parser rule takes care of that.
            if (InputStream.La(1) != LPAREN)
                return false;
            // Quick check for (DWORD) or similar with type keyword
            if (InputStream.La(3) == RPAREN && XSharpLexer.IsType(InputStream.La(2)))
            {
                return true;
            }
            int nestedlevel = 1;
            int la = 2;
            while (true)
            {
                var c = InputStream.La(la);
                switch (c)
                {
                    case LPAREN:
                        nestedlevel += 1;
                        break;
                    case RPAREN:
                        nestedlevel -= 1;
                        break;
                    case EOS:
                    case Eof:
                        // EOS so no valid typecast
                        return false;
                    default:
                        break;

                }
                if (nestedlevel == 0)
                    break;
                la += 1;
            }
            if (InputStream.La(la) == RPAREN)
            {
                var c = InputStream.La(la + 1);
                return CanFollowCast(c);
            }
            return true;
        }

        /// <summary>
        /// Set Parser to SLL mode. This is faster, but aborts on the first error
        /// </summary>
        internal void SetSllMode()
        {
            this.Reset();
            this.RemoveErrorListeners();
            this.Interpreter.PredictionMode = PredictionMode.Sll;
            // some options to have FAST parsing
            this.Interpreter.tail_call_preserves_sll = false;
            this.Interpreter.treat_sllk1_conflict_as_ambiguity = true;
            this.ErrorHandler = new BailErrorStrategy();

        }
        /// <summary>
        /// Set Parser to LL mode. This also retrieves the parse errors from the parser
        /// </summary>
        /// <param name="fileName"></param>
        /// <param name="parseErrors"></param>
        internal void SetLLMode(string fileName, List<ParseErrorData> parseErrors)
        {
            this.Reset();
            var errorListener = new XSharpErrorListener(fileName, parseErrors);
            this.RemoveErrorListeners();
            this.AddErrorListener(errorListener);
            this.ErrorHandler = new XSharpErrorStrategy();
            // we need to set force_global_context to get proper error messages. This makes parsing slower
            // but gives better messages
            this.Interpreter.treat_sllk1_conflict_as_ambiguity = false;
            this.Interpreter.force_global_context = true;
            this.Interpreter.enable_global_context_dfa = true;
            this.Interpreter.PredictionMode = PredictionMode.Ll;
        }


        private static bool CanFollowCast(int c)
        {
            // This code is derived from the Roslyn code for CanFollowCast() In LanguageParser.Cs
            switch (c)
            {
                // the case order is the same as that method
                case ASTYPE:                          // SyntaxKind.AsKeyword:
                case IS:                              // SyntaxKind.IsKeyword:
                case EOS:                             // SyntaxKind.SemicolonToken:
                case RPAREN:                          // SyntaxKind.CloseParenToken:
                case RBRKT:                           // SyntaxKind.CloseBracketToken:
                //case LCURLY:                          // SyntaxKind.OpenBraceToken:    Disabled because this should be allowed (TYPE) { => dosomething() }
                case RCURLY:                          // SyntaxKind.CloseBraceToken:
                case COMMA:                           // SyntaxKind.CommaToken:
                case ASSIGN:                          // SyntaxKind.EqualsToken:
                case ASSIGN_ADD:                      // SyntaxKind.PlusEqualsToken:
                case ASSIGN_SUB:                      // SyntaxKind.MinusEqualsToken:
                case ASSIGN_MUL:                      // SyntaxKind.AsteriskEqualsToken:
                case ASSIGN_DIV:                      // SyntaxKind.SlashEqualsToken:
                case ASSIGN_MOD:                      // SyntaxKind.PercentEqualsToken:
                case ASSIGN_BITAND:                   // SyntaxKind.AmpersandEqualsToken:
                case ASSIGN_XOR:                      // SyntaxKind.CaretEqualsToken:
                case ASSIGN_BITOR:                    // SyntaxKind.BarEqualsToken:
                case ASSIGN_LSHIFT:                   // SyntaxKind.LessThanLessThanEqualsToken:
                case ASSIGN_RSHIFT:                   // SyntaxKind.GreaterThanGreaterThanEqualsToken:
                                                      // SyntaxKind.GreaterThanGreaterThanGreaterThanEqualsToken // we do not have this
                case QMARK:                           // SyntaxKind.QuestionToken:
                case COLON:                           // SyntaxKind.ColonToken:
                case OR:                              // SyntaxKind.BarBarToken:
                case AND:                             // SyntaxKind.AmpersandAmpersandToken:
                // xBase logical operators: (o.Prop) AND (x) is a logical AND, not a cast of a function AND(x)
                case LOGIC_AND:                       // .AND.
                case LOGIC_OR:                        // .OR.
                case LOGIC_XOR:                       // .XOR.
                case FOX_AND:                         // AND (FoxPro)
                case FOX_OR:                          // OR (FoxPro)
                case FOX_XOR:                         // XOR (FoxPro)
                case PIPE:                            // SyntaxKind.BarToken
                case TILDE:                           // SyntaxKind.CaretToken:
                case AMP:                             // SyntaxKind.AmpersandToken:
                case EQ:                              // Unique in VO
                case EEQ:                             // SyntaxKind.EqualsEqualsToken:
                case NEQ:                             // SyntaxKind.ExclamationEqualsToken:
                case LT:                              // SyntaxKind.LessThanToken:
                case LTE:                             // SyntaxKind.LessThanEqualsToken:
                case GT:                              // SyntaxKind.GreaterThanToken:
                case GTE:                             // SyntaxKind.GreaterThanEqualsToken:
                case LSHIFT:                          // SyntaxKind.LessThanLessThanToken:
                case RSHIFT:                          // SyntaxKind.GreaterThanGreaterThanToken:
                                                      // SyntaxKind.GreaterThanGreaterThanGreaterThanToken // we do not have this
                case PLUS:                            // SyntaxKind.PlusToken:
                case MINUS:                           // SyntaxKind.MinusToken:
                case MULT:                            // SyntaxKind.AsteriskToken:
                case DIV:                             // SyntaxKind.SlashToken:
                case MOD:                             // SyntaxKind.PercentToken:
                case DEC:                             // SyntaxKind.PlusPlusToken:
                case INC:                             // SyntaxKind.MinusMinusToken:
                case LBRKT:                           // SyntaxKind.OpenBracketToken:
                case DOT:                             // SyntaxKind.DotToken:
                // case ALIAS                         // SyntaxKind.MinusGreaterThanToken     Disabled we allow (ABC)->FieldName
                case DEFAULT:                         // SyntaxKind.QuestionQuestionToken:
                case Eof:                             // SyntaxKind.EndOfFileToken:
                case SWITCH:                          // SyntaxKind.SwitchKeyword:
                case UDCSEP:                          // SyntaxKind.EqualsGreaterThanToken: for lambda expressions
                case DOTDOT:                          // SyntaxKind.DotDotToken:
                    return false;
            }
            return true;
        }

        bool validExpressionStmt()
        {
            var la = InputStream.La(2);
            if (la != LPAREN)
                return true;
            la = InputStream.La(1);
            return la != CONSTRUCTOR && la != DESTRUCTOR;
        }
        public partial class ParenExpressionContext
        {
            public ExpressionContext LastExpression => _Exprs.Count == 0 ? null : _Exprs[_Exprs.Count - 1];
        }
        public partial class PragmaContext
        {
            public PragmaBase Pragma;
        }

        #region Interfaces
        public interface IPartialPropertyContext : ITypeContext
        {
#if !VSPARSER
            List<IMethodContext> PartialProperties { get; set; }
#endif
        }

        public interface IGlobalEntityContext : IMemberContext
        {
            FuncprocModifiersContext FuncProcModifiers { get; }
        }
        public interface ILoopStmtContext : IBlockStmtContext
        {
        }
        public interface IBlockStmtContext
        {
            StatementBlockContext Statements { get; }
        }

        public interface IFinallyBlockStmtContext : IBlockStmtContext
        {
            StatementBlockContext FinallyBlockStatements { get; }
        }

        public interface ITypeParametersContext
        {
            public TypeparametersContext TypeParameters { get; }
            public IList<TypeparameterconstraintsclauseContext> _ConstraintsClauses { get; }
        }
        public interface IMemberWithBodyContext : IMemberContext, IBlockStmtContext
        {
        }

        public interface IBodyWithLocalFunctions
        {
            IList<object> LocalFunctions { get; set; }
        }

        public interface ISourceContext
        {
            IList<PragmaOption> PragmaOptions { get; set; }
            IList<EntityContext> Entities { get; }
        }

        public interface ITypeContext : IEntityContext
        {
#if !VSPARSER
            TypeData TypeData { get; }
#endif
        }
        public interface IMemberContext : IEntityContext
        {
#if !VSPARSER
            MemberData Data { get; }
#endif
            DatatypeContext ReturnType { get; }
            ParameterListContext Params { get; }
        }

        public interface ICallContext
        {
            public bool HasRefArguments { get; set; }
            public ArgumentListContext Arguments { get; }
        }
        public interface IMemberWithCC
        {
            public CallingconventionContext CC { get; }
        }
        public interface IEntityContext : IRuleNode, IXParseTree
        {
            string Name { get; }
            string ShortName { get; }
        }

        public interface IMultiElementContext
        {
            int Count { get; }
        }
        public interface IXPPMemberContext : IMemberWithBodyContext, IBodyWithLocalFunctions, ITypeParametersContext
        {
            bool IsStatic { get; }
#if !VSPARSER
            InternalSyntax.XppDeclaredMethodInfo Info { get; }
#endif
            AttributesContext Atts { get; }
            XppmemberModifiersContext Mods { get; }
            void SetStatements(StatementBlockContext stmts);
            ExpressionContext ExpressionBody { get; }
        }
        #endregion
#if !VSPARSER
        #region Flags
        [Flags]
        enum TypeFlags : int
        {
            None = 0,
            HasInstanceCtor = 1 << 1,
            Partial = 1 << 2,
            HasStatic = 1 << 3,        // XPP Class property
            PartialProps = 1 << 4,
            HasInit = 1 << 5,
        }
        #endregion

        public class TypeData
        {
            void setFlags(TypeFlags newFlag, bool set)
            {
                if (set)
                    flags |= newFlag;
                else
                    flags &= ~newFlag;
                return;
            }
            TypeFlags flags;
            public bool HasInstanceCtor
            {
                get { return flags.HasFlag(TypeFlags.HasInstanceCtor); }
                set { setFlags(TypeFlags.HasInstanceCtor, value); }
            }
            public bool Partial
            {
                get { return flags.HasFlag(TypeFlags.Partial); }
                set { setFlags(TypeFlags.Partial, value); }
            }
            public bool PartialProps
            {
                get { return flags.HasFlag(TypeFlags.PartialProps); }
                set { setFlags(TypeFlags.PartialProps, value); }
            }
            public bool HasStatic
            {
                get { return flags.HasFlag(TypeFlags.HasStatic); }
                set { setFlags(TypeFlags.HasStatic, value); }
            }
        }
#endif
        public partial class ScriptContext : IEntityContext
        {
            public string Name => null;
            public string ShortName => null;
        }

        public partial class MethodCallContext : ICallContext
        {
            public bool HasRefArguments { get; set; }
            public ArgumentListContext Arguments => ArgList;

        }
        // In FoxPro oCollection.Remove[1] is a method call
        public partial class ArrayAccessContext : ICallContext
        {
            public bool HasRefArguments { get; set; }
            public ArgumentListContext Arguments => null;
        }
        partial class BracketedArgumentListContext
        {
            public bool IsMissing
            {
                get
                {
                    return _Args == null || _Args.Count == 0 || (_Args.Count == 1 && _Args[0].IsMissing);
                }
            }
        }
        partial class ArgumentListContext
        {
            public bool IsMissing
            {
                get
                {
                    return _Args == null || _Args.Count == 0 || (_Args.Count == 1 && _Args[0].IsMissing);
                }
            }
        }
        public partial class BoundMethodCallContext : ICallContext
        {
            public bool HasRefArguments { get; set; }
            public ArgumentListContext Arguments => ArgList;
        }
        public partial class CtorCallContext : ICallContext
        {
            public bool HasRefArguments { get; set; }
            public ArgumentListContext Arguments => ArgList;
        }

        public partial class DoStmtContext : ICallContext
        {
            public bool HasRefArguments { get; set; }
            public ArgumentListContext Arguments => ArgList;
        }
        public partial class SourceContext : ISourceContext
        {
            public IList<PragmaOption> PragmaOptions { get; set; }
            public IList<EntityContext> Entities => _Entities;
        }

        public partial class FoxsourceContext : ISourceContext
        {
            public IList<PragmaOption> PragmaOptions { get; set; }
            public IList<EntityContext> Entities => _Entities;
        }

        public partial class BlockStmtContext : IBlockStmtContext
        {
            public StatementBlockContext Statements { get { return StmtBlk; } }
        }
        public partial class WithBlockContext : IBlockStmtContext
        {
            public StatementBlockContext Statements { get { return StmtBlk; } }
        }
        public partial class CondBlockContext : IBlockStmtContext
        {
            public StatementBlockContext Statements { get { return StmtBlk; } }
        }
        public partial class SeqStmtContext : IFinallyBlockStmtContext
        {
            public StatementBlockContext Statements { get { return StmtBlk; } }
            public StatementBlockContext FinallyBlockStatements { get { return FinBlock; } }
        }
        public partial class TryStmtContext : IFinallyBlockStmtContext
        {
            public StatementBlockContext Statements { get { return StmtBlk; } }
            public StatementBlockContext FinallyBlockStatements { get { return FinBlock; } }
        }

        public partial class CatchBlockContext : IBlockStmtContext
        {
            public StatementBlockContext Statements { get { return StmtBlk; } }
        }
        public partial class RecoverBlockContext : IBlockStmtContext
        {
            public StatementBlockContext Statements { get { return StmtBlock; } }
        }

        public partial class SwitchBlockContext : IBlockStmtContext
        {
            public StatementBlockContext Statements { get { return StmtBlk; } }
        }

        public partial class RepeatStmtContext : ILoopStmtContext
        {
            public StatementBlockContext Statements { get { return StmtBlk; } }
        }
        public partial class WhileStmtContext : ILoopStmtContext
        {
            public StatementBlockContext Statements { get { return StmtBlk; } }
        }
        public partial class ForeachStmtContext : ILoopStmtContext
        {
            public StatementBlockContext Statements { get { return StmtBlk; } }
        }
        public partial class ForStmtContext : ILoopStmtContext
        {
            public StatementBlockContext Statements { get { return StmtBlk; } }
        }

        public partial class LocalfuncprocContext : IMemberWithBodyContext, IBodyWithLocalFunctions, ITypeParametersContext
        {
            public IdentifierContext Id => this.Sig.Id;
            public TypeparametersContext TypeParameters => this.Sig.TypeParameters;
            public IList<TypeparameterconstraintsclauseContext> _ConstraintsClauses => this.Sig._ConstraintsClauses;
            public ParameterListContext ParamList => this.Sig.ParamList;
            public DatatypeContext ReturnType => this.Sig.ReturnType;
#if !VSPARSER

            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public ParameterListContext Params => this.ParamList;
            public string Name => ParentName + ShortName;
            public string ShortName => this.Id.GetText();
            public LocalfuncprocModifiersContext LocalFuncProcModifiers => Modifiers;
            public StatementBlockContext Statements => StmtBlk;
            public IList<object> LocalFunctions { get; set; } = null;
        }

        public partial class FuncprocContext : IMemberWithBodyContext, IGlobalEntityContext, IBodyWithLocalFunctions, ITypeParametersContext, IMemberWithCC
        {

            public IdentifierContext Id => this.Sig.Id;
            public TypeparametersContext TypeParameters => this.Sig.TypeParameters;
            public IList<TypeparameterconstraintsclauseContext> _ConstraintsClauses => this.Sig._ConstraintsClauses;
            public ParameterListContext ParamList => this.Sig.ParamList;
            public CallingconventionContext CC => this.Sig.CallingConvention;
            public DatatypeContext ReturnType => this.Sig.ReturnType;

#if !VSPARSER
            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public ParameterListContext Params => this.ParamList;
            public string Name => ParentName + ShortName;
            public string ShortName => this.Id.GetText();
            public FuncprocModifiersContext FuncProcModifiers => Modifiers;
            public StatementBlockContext Statements => StmtBlk;
            public int RealType { get; set; } // fox FoxPro Function and Procedure will be come method, access or assign
            public IList<object> LocalFunctions { get; set; } = null;
        }

        public interface IMethodContext : IMemberWithBodyContext, ITypeParametersContext
        {
            IdentifierContext Id { get; }
            ParameterListContext ParamList { get; }
            MemberModifiersContext Mods { get; }
            ExpressionContext ExpressionBody { get; }

            bool IsInInterface { get; }
            bool IsInStructure { get; }
            int RealType { get; }
        }
        public partial class MethodContext : IMethodContext, IBodyWithLocalFunctions, ITypeParametersContext, IMemberWithCC
        {
            public IdentifierContext Id => this.Sig.Id;
            public TypeparametersContext TypeParameters => this.Sig.TypeParameters;
            public IList<TypeparameterconstraintsclauseContext> _ConstraintsClauses => this.Sig._ConstraintsClauses;
            public ParameterListContext ParamList => this.Sig.ParamList;
            public DatatypeContext ReturnType => this.Sig.ReturnType;
            public CallingconventionContext CC => this.Sig.CallingConvention;
            public ExpressionContext ExpressionBody => this.Sig.ExpressionBody;

            public bool IsInInterface => this.isInInterface();
            public bool IsInStructure => this.isInStructure();
#if !VSPARSER
            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public ParameterListContext Params => this.ParamList;
            public MemberModifiersContext Mods => this.Modifiers;
            public string ShortName => this.Id.GetText();
            public string Name
            {
                get
                {
                    string name = this.Id.GetText();
                    if (this.T.Token.Type == XSharpParser.ACCESS)
                        name += ":Access";
                    else if (this.T.Token.Type == XSharpParser.ASSIGN)
                        name += ":Assign";
                    else
                        name += "()";
                    return ParentName + name;
                }
            }
            public StatementBlockContext Statements => StmtBlk;
            public int RealType { get; set; } // fox FoxPro Function and Procedure will be come method, access or assign
            public IList<object> LocalFunctions { get; set; } = null;

        }

        public partial class FoxmethodContext : IMethodContext, IBodyWithLocalFunctions, ITypeParametersContext, IMemberWithCC
        {
            public IdentifierContext Id => this.Sig.Id;
            public TypeparametersContext TypeParameters => this.Sig.TypeParameters;
            public IList<TypeparameterconstraintsclauseContext> _ConstraintsClauses => this.Sig._ConstraintsClauses;
            public ParameterListContext ParamList => this.Sig.ParamList;
            public DatatypeContext ReturnType => this.Sig.ReturnType;
            public CallingconventionContext CC => this.Sig.CallingConvention;
            public MemberModifiersContext Mods => this.Modifiers;
            public string ShortName => this.Sig.Id.GetText();
            public ParameterListContext Params => this.Sig.ParamList;
            public ExpressionContext ExpressionBody => this.Sig.ExpressionBody;

            public bool IsInInterface => false;
            public bool IsInStructure => false;

#if !VSPARSER
            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public string Name
            {
                get
                {
                    string name = this.Id.GetText();
                    name += "()";
                    return ParentName + name;
                }
            }
            public StatementBlockContext Statements => StmtBlk;
            public int RealType { get; set; } // fox FoxPro Function and Procedure will be come method, access or assign
            public IList<object> LocalFunctions { get; set; } = null;
        }

        public partial class EventAccessorContext : IMemberWithBodyContext, IBodyWithLocalFunctions
        {
#if !VSPARSER
            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public ParameterListContext Params => ((Event_Context)parent).Params;
            public DatatypeContext ReturnType => ((Event_Context)parent).ReturnType;
            public string Name => ParentName + Key.Text;
            public string ShortName => ParentName + Key.Text;
            public StatementBlockContext Statements => StmtBlk;
            public bool HasReturnValue => false;
            public IList<object> LocalFunctions { get; set; } = null;
        }

        public partial class PropertyAccessorContext : IMemberWithBodyContext, IBodyWithLocalFunctions
        {
#if !VSPARSER
            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public ParameterListContext Params => ((PropertyContext)parent).Params;
            public DatatypeContext ReturnType => ((PropertyContext)parent).ReturnType;
            public string Name => ParentName + Key.Text;
            public string ShortName => ParentName + Key.Text;
            public StatementBlockContext Statements => StmtBlk;
            public IList<object> LocalFunctions { get; set; } = null;
        }
        public partial class PropertyLineAccessorContext : IMemberContext
        {
#if !VSPARSER
            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public CallingconventionContext CC => null;
            public ParameterListContext Params => ((PropertyContext)parent).Params;
            public DatatypeContext ReturnType => ((PropertyContext)parent).ReturnType;
            public string Name => ParentName + Key.Text;
            public string ShortName => ParentName + Key.Text;
        }
        public partial class ConstructorContext : IMemberWithBodyContext, IBodyWithLocalFunctions, IMemberWithCC
        {
#if !VSPARSER
            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public CallingconventionContext CC => CallingConvention;
            public ParameterListContext Params => this.ParamList;
            public DatatypeContext ReturnType => null;
            public string Name => ParentName + ShortName;
            public string ShortName => "ctor";
            public StatementBlockContext Statements => StmtBlk;
            public IList<object> LocalFunctions { get; set; } = null;
        }
        public partial class DestructorContext : IMemberWithBodyContext, IBodyWithLocalFunctions
        {
#if !VSPARSER
            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public ParameterListContext Params => null;
            public DatatypeContext ReturnType => null;
            public string Name => ParentName + ShortName;
            public string ShortName => "Finalize";
            public StatementBlockContext Statements => StmtBlk;
            public IList<object> LocalFunctions { get; set; } = null;
        }
        public partial class Event_Context : IMemberContext
        {
#if !VSPARSER
            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public ParameterListContext Params => null;
            public DatatypeContext ReturnType => this.Type;
            public string Name => ParentName + ShortName;
            public string ShortName => Id.GetText();
            public IList<object> LocalFunctions { get; set; } = null;
        }
        public partial class VodefineContext : IMemberContext, IGlobalEntityContext
        {
#if !VSPARSER
            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public ParameterListContext Params => null;
            public DatatypeContext ReturnType => this.DataType;
            public string Name => ParentName + ShortName;
            public string ShortName => Id.GetText();
            public FuncprocModifiersContext FuncProcModifiers => Modifiers;
        }
        public partial class PropertyContext : IMemberContext
        {
#if !VSPARSER
            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public CallingconventionContext CC => null;
            public ParameterListContext Params => null;
            public DatatypeContext ReturnType => this.Type;
            public string Name => ParentName + ShortName;
            public string ShortName
            {
                get
                {
                    return Id != null ? Id.GetText() : "Item";
                }
            }
        }
        public partial class Operator_Context : IMemberWithBodyContext, IBodyWithLocalFunctions
        {
#if !VSPARSER
            readonly MemberData _data = new();
            public MemberData Data => _data;
#endif
            public CallingconventionContext CC => null;
            public ParameterListContext Params => this.ParamList;
            public DatatypeContext ReturnType => this.Type;
            public string Name => ParentName + ShortName;
            public string ShortName
            {
                get
                {
                    string name;
                    if (Operation != null)
                        name = Operation.GetText() + Gt?.Text;
                    else
                        name = Conversion.GetText();
                    return name;
                }
            }
            public StatementBlockContext Statements => StmtBlk;
            public IList<object> LocalFunctions { get; set; } = null;
        }
        public partial class Delegate_Context : ITypeContext, IMemberWithBodyContext
        {
#if !VSPARSER
            readonly TypeData _tdata = new();
            readonly MemberData _mdata = new();
            public TypeData TypeData => _tdata;
            public MemberData Data => _mdata;
#endif
            public CallingconventionContext CC => null;
            public ParameterListContext Params => this.ParamList;
            public DatatypeContext ReturnType => this.Type;
            public string Name => ParentName + ShortName;
            public string ShortName => this.Id.GetText();
            public StatementBlockContext Statements => null;
        }
        public partial class Interface_Context : IPartialPropertyContext, ITypeContext
        {
#if !VSPARSER
            readonly TypeData _data = new();
            public TypeData TypeData => _data;
            List<IMethodContext> partialProperties = null;
            public List<IMethodContext> PartialProperties
            {
                get { return partialProperties; }
                set { partialProperties = value; }
            }
#endif
            public string Name => ParentName + ShortName;
            public string ShortName => this.Id.GetText();

        }
        public partial class Class_Context : IPartialPropertyContext, ITypeContext
        {
#if !VSPARSER
            readonly TypeData _data = new();
            public TypeData TypeData => _data;

            List<IMethodContext> partialProperties = null;
            public List<IMethodContext> PartialProperties
            {
                get { return partialProperties; }
                set { partialProperties = value; }
            }
#endif
            public string Name => ParentName + ShortName;
            public string ShortName => Id.GetText();
        }
        public partial class Structure_Context : IPartialPropertyContext, ITypeContext
        {
#if !VSPARSER
            readonly TypeData _data = new();
            public TypeData TypeData => _data;
            List<IMethodContext> partialProperties = null;
            public List<IMethodContext> PartialProperties
            {
                get { return partialProperties; }
                set { partialProperties = value; }
            }
#endif
            public string Name => ParentName + ShortName;
            public string ShortName => Id.GetText();
        }

        public partial class VodllContext : IMemberContext, IGlobalEntityContext
        {
#if !VSPARSER
            readonly MemberData data = new();
            public MemberData Data => data;
#endif
            public CallingconventionContext CC => null;
            public ParameterListContext Params => this.ParamList;
            public DatatypeContext ReturnType => this.Type;
            public string Name => this.Id.GetText();
            public string ShortName => this.Id.GetText();
            public FuncprocModifiersContext FuncProcModifiers => Modifiers;
        }

        public partial class VoglobalContext : IMemberContext, IGlobalEntityContext
        {
#if !VSPARSER
            readonly MemberData data = new();
            public MemberData Data => data;
#endif
            public ParameterListContext Params => null;
            public DatatypeContext ReturnType => this._Vars.First().DataType;
            public string Name => this._Vars.First().Id.GetText();
            public string ShortName => this._Vars.First().Id.GetText();
            public FuncprocModifiersContext FuncProcModifiers => Modifiers;
        }
        public partial class FoxdllContext : IMemberContext, IGlobalEntityContext
        {
#if !VSPARSER
            readonly MemberData data = new();
            public MemberData Data => data;
#endif
            public ParameterListContext Params => null;
            public DatatypeContext ReturnType => this.Type;
            public string Name => this.Id.GetText();
            public string ShortName => this.Id.GetText();
            public FuncprocModifiersContext FuncProcModifiers => Modifiers;
        }

        public partial class FuncprocModifiersContext
        {
            public bool IsStaticVisible { get; set; }
            /// <summary>The EXTERN modifier the transformation adds to a <c>_DLL</c> declaration (not a source token).</summary>
            public IToken ExternToken { get; set; }
        }

        public partial class ParameterContext
        {
            /// <summary>The SELF the transformation adds to the first parameter of a method with [Extension] (not a source token).</summary>
            public IToken ExtensionSelf { get; set; }
            /// <summary>SELF from the source or added for [Extension].</summary>
            public IToken SelfToken => Self ?? ExtensionSelf;
        }

        public partial class ParameterDeclModsContext
        {
            /// <summary>The parameter has [ParamArray]: every modifier except CONST becomes PARAMS.</summary>
            public bool IsParams { get; set; }
        }

        public partial class AttributeContext
        {
            /// <summary>The transformation removed this attribute ([ParamArray], [Extension]); it is left out of its block.</summary>
            public bool Removed { get; set; }
        }

        public partial class VounionContext : ITypeContext
        {
#if !VSPARSER
            readonly TypeData _data = new();
            public TypeData TypeData => _data;
#endif
            public string Name => this.Id.GetText();
            public string ShortName => this.Id.GetText();

        }
        public partial class VostructContext : ITypeContext
        {
#if !VSPARSER
            readonly TypeData _data = new();
            public TypeData TypeData => _data;
#endif
            public string Name => this.Id.GetText();
            public string ShortName => this.Id.GetText();

        }
        public partial class XppclassContext : ITypeContext
        {
#if !VSPARSER
            readonly TypeData _data = new();
            public TypeData TypeData => _data;
#endif
            public string Name => ParentName + ShortName;
            public string ShortName => Id.GetText();
        }
        public partial class XppclassvarsContext
        {
            public int Visibility { get; set; }
        }

        public partial class XppmethodContext : IXPPMemberContext, IMemberWithCC, ITypeParametersContext
        {
            public bool IsStatic => this.Modifiers != null && this.Modifiers._Tokens.Any(t => t.Type == XSharpLexer.CLASS || t.Type == XSharpLexer.CLASS);
#if !VSPARSER
            readonly MemberData data = new();
            public MemberData Data => data;
            public InternalSyntax.XppDeclaredMethodInfo Info { get; set; }
#endif
            public AttributesContext Atts => this.Attributes;
            public XppmemberModifiersContext Mods => this.Modifiers;
            public CallingconventionContext CC => this.Sig.CallingConvention;
            public ParameterListContext Params => this.Sig.ParamList;
            public DatatypeContext ReturnType => this.Sig.ReturnType;
            public TypeparametersContext TypeParameters => this.Sig.TypeParameters;
            public IList<TypeparameterconstraintsclauseContext> _ConstraintsClauses => this.Sig._ConstraintsClauses;
            public ParameterListContext ParamList => this.Sig.ParamList;
            public string ShortName => this.Sig.Id.GetText();
            public string Name
            {
                get
                {
                    string name = Sig.Id.GetText() + "()";
                    return ParentName + name;
                }
            }
            public StatementBlockContext Statements => StmtBlk;
            public void SetStatements(StatementBlockContext stmts) => this.StmtBlk = stmts;
            public IList<object> LocalFunctions { get; set; } = null;
            public ExpressionContext ExpressionBody => this.Sig.ExpressionBody;
        }
        public partial class XppinlineMethodContext : IXPPMemberContext, IBodyWithLocalFunctions, IMemberWithCC, ITypeParametersContext
        {
            public bool IsStatic => this.Modifiers != null && this.Modifiers._Tokens.Any(t => t.Type == XSharpLexer.CLASS || t.Type == XSharpLexer.CLASS);
#if !VSPARSER
            readonly MemberData data = new();
            public MemberData Data => data;
            public InternalSyntax.XppDeclaredMethodInfo Info { get; set; }
#endif
            public AttributesContext Atts => this.Attributes;
            public XppmemberModifiersContext Mods => this.Modifiers;

            public ParameterListContext Params => this.Sig.ParamList;
            public DatatypeContext ReturnType => this.Sig.ReturnType;
            public string ShortName => this.Sig.Id.GetText();
            public ExpressionContext ExpressionBody => this.Sig.ExpressionBody;
            public CallingconventionContext CC => this.Sig.CallingConvention;
            public TypeparametersContext TypeParameters => this.Sig.TypeParameters;
            public IList<TypeparameterconstraintsclauseContext> _ConstraintsClauses => this.Sig._ConstraintsClauses;
            public ParameterListContext ParamList => this.Sig.ParamList;
            public string Name
            {
                get
                {
                    string name = Sig.Id.GetText() + "()";
                    return ParentName + name;
                }
            }
            public StatementBlockContext Statements => StmtBlk;
            public void SetStatements(StatementBlockContext stmts) => this.StmtBlk = stmts;
            public IList<object> LocalFunctions { get; set; } = null;
        }

        public partial class WithBlockContext
        {
            public string VarName;
        }
        public partial class AliasedExpressionContext
        {
            public bool XSharpRuntime;
        }

        public partial class XppdeclarepropertyContext : IMemberContext
        {
            public bool IsStatic => this.Modifiers != null && this.Modifiers._Tokens.Any(t => t.Type == XSharpLexer.CLASS || t.Type == XSharpLexer.CLASS);
#if !VSPARSER
            readonly MemberData data = new();
            public MemberData Data => data;
#endif
            public AttributesContext Atts => Attributes;
            public ParameterListContext Params => null;
            public DatatypeContext ReturnType => this.Type;
            public string ShortName => this.Id.GetText();
            public string Name
            {
                get
                {
                    string name = this.Id.GetText();
                    return ParentName + name;
                }
            }
        }
        public partial class SignatureContext
        {
            public DatatypeContext ReturnType => this.Type;
        }
        public partial class FoxclassContext : IPartialPropertyContext, ITypeContext
        {
#if !VSPARSER
            /// <summary>Names of the properties that are not generated when a base class already has them</summary>
            internal HashSet<string> InheritableProperties { get; } = new HashSet<string>(System.StringComparer.OrdinalIgnoreCase);
            readonly TypeData _data = new();
            public TypeData TypeData => _data;
            List<IMethodContext> partialProperties = null;

            public List<IMethodContext> PartialProperties
            {
                get { return partialProperties; }
                set { partialProperties = value; }
            }
#endif
            public string Name => ParentName + ShortName;
            public string ShortName => Id.GetText();

        }
        public partial class NamedArgumentContext
        {
            internal bool IsMissing => this.ChildCount == 0;
        }
        public partial class Namespace_Context
        {
            internal bool IsFileScopedNamespace => this.BEGIN() == null;
        }
        public partial class UnnamedArgumentContext
        {
            internal bool IsMissing => Expr == null;
        }

        [Flags]
        internal enum FoxFlags : byte
        {
            None = 0,
            MemberAccess = 1,
            MPrefix = 2,
            ThisPrefix = 4,

        }

        public partial class CodeblockContext
        {
            internal HashSet<string> parameters;
            internal void AddParameter(string name)
            {
                if (parameters == null)
                    parameters = new HashSet<string>(XSharpString.Comparer);
                parameters.Add(name);
            }
            internal bool HasParameter(string name)
            {
                return parameters != null && parameters.Contains(name);
            }
            internal bool IsLambda => this.lambda != null;
            internal bool IsCodeBlock => this.lambda == null;
        }
        public partial class AccessMemberContext
        {
            internal FoxFlags foxFlags = FoxFlags.None;
            internal bool IsFox => foxFlags != FoxFlags.None;
            internal bool HasMPrefix => foxFlags.HasFlag(FoxFlags.MPrefix);
            internal string AreaName => Expr == null ? "" : Expr.GetText().ToUpperInvariant();
            internal string FieldName => Name.GetText().ToUpperInvariant();
            internal bool HasThisReference => Op.Type == XSharpLexer.DOT && Expr != null &&
                this.Expr.Start == this.Expr.Stop &&
                (this.Expr.Start.Type == XSharpParser.SELF);

            internal bool IsDotExpression => Op.Type == XSharpParser.DOT;
            internal bool IsColonExpression => Op.Type == XSharpParser.COLON;
            internal bool IsDotColonExpression => Op.Type == XSharpParser.DOTCOLON;
            internal bool IsStaticMethodCall => IsDotExpression &&
                        this.XParent is XSharpParser.MethodCallContext;

        }
        #region Ruleš with multiple vars or multiple expressions The Count determines how breakpoints are set

        public partial class FoxexpressionStmtContext : IMultiElementContext
        {
            public int Count => _Exprs.Count;
        }
        public partial class ExpressionStmtContext : IMultiElementContext
        {
            public int Count => _Exprs.Count;
        }

        public partial class CommonLocalDeclContext : IMultiElementContext
        {
            public int Count => _LocalVars.Count;
        }

        public partial class VarLocalDeclContext : IMultiElementContext
        {
            public int Count => _ImpliedVars.Count;
        }
        public partial class FoxlparametersContext : IMultiElementContext
        {
            public int Count => this._LParameters.Count;
        }
        public partial class MemvardeclContext : IMultiElementContext
        {
            public int Count => this._Vars.Count;
        }
        public partial class FoxmemvardeclContext : IMultiElementContext
        {
            public int Count => this._FoxVars.Count;
        }
        public partial class ClassvarsContext : IMultiElementContext
        {
            public int Count => this._Vars.Count;
        }
        public partial class VoglobalContext : IMultiElementContext
        {
            public int Count => this._Vars.Count;
        }
        public partial class FilewidevarContext : IMultiElementContext
        {
            public int Count => this._Vars.Count + this._XVars.Count + this._FoxVars.Count;
        }
        public partial class ExpressionListContext : IMultiElementContext
        {
            public int Count => this._Exprs.Count;
        }
        public partial class ParenExpressionContext : IMultiElementContext
        {
            public int Count => this._Exprs.Count;
        }
        public partial class VariableDeclarationContext : IMultiElementContext
        {
            public int Count => this._Decl.Count;
        }
        #endregion
    }

    [DebuggerDisplay("{DebuggerDisplay()}")]
    internal class ParseErrorData
    {
        internal readonly IXParseTree Node;
        internal readonly ErrorCode Code;
        internal readonly object[] Args;
        internal ParseErrorData(IErrorNode enode, ErrorCode code, params object[] args) :
            this(token: enode.Symbol, code: code, args: args)
        {
        }

        internal string DebuggerDisplay()
        {
            if (Node is XTerminalNodeImpl xterm)
                return Code.ToString() + " " + xterm.Symbol.Line.ToString() + " " + xterm.Symbol.Text;
            if (Node.SourceSymbol != null)
                return Code.ToString() + " " + Node.SourceSymbol.Line.ToString() + " " + Node.SourceSymbol.Text;
            return Code.ToString();
        }
        //internal ParseErrorData(ErrorCode code) :
        //    this(node: null, code: code, args: Array.Empty<object>())
        //{ }
        internal ParseErrorData(string fileName, ErrorCode code, params object[] args) :
            this(node: null, code: code, args: args)
        {
            var token = new XSharpToken(0);
            var node = new XTerminalNodeImpl(token)
            {
                SourceFileName = fileName
            };
            this.Node = node;
        }
        internal ParseErrorData(IXParseTree node, ErrorCode code) :
            this(node, code, Array.Empty<object>())
        { }
        internal ParseErrorData(IXParseTree node, ErrorCode code, params object[] args)
        {
            this.Node = node;
            this.Code = code;
            this.Args = args;
        }
        internal ParseErrorData(IToken token, ErrorCode code, params object[] args)
        {
            if (token == null)
                token = new XSharpToken(0, "");
            else if (!(token is XSharpToken))
            {
                token = new XSharpToken(token);
            }
            this.Node = new XTerminalNodeImpl(token);
            this.Code = code;
            this.Args = args;
        }
        internal ParseErrorData(ITerminalNode tnode, ErrorCode code, params object[] args)
        {
            this.Node = new XTerminalNodeImpl(tnode.Symbol);
            this.Code = code;
            this.Args = args;
        }

        /*protected static SyntaxDiagnosticInfo MakeError(CSharpSyntaxNode node, ErrorCode code, params object[] args)
        {
            return new SyntaxDiagnosticInfo(node.GetLeadingTriviaWidth(), node.Width, code, args);
        }*/
        internal static List<ParseErrorData> NewBag()
        {
            return new List<ParseErrorData>();
        }
    }

    public interface IXParseTree : IParseTree
    {
        object CsNode { get; set; }
        int Position { get; }
        int FullWidth { get; }
        string SourceFileName { get; }
        int Line { get; }
        int Column { get; }

        /// <summary>
        /// When the token is coming from an UDC then this is the UDC anchor
        /// </summary>
        XSharpToken SourceSymbol { get; }
#if !VSPARSER
        Microsoft.CodeAnalysis.Location GetLocation(SyntaxTree syntaxTree);
#endif
    }
    [Serializable]
    public class XTerminalNodeImpl : Antlr4.Runtime.Tree.TerminalNodeImpl,
        IFormattable,
        IXParseTree,
        IErrorNode
    {
        private string fileName = null;
        public XTerminalNodeImpl(IToken symbol) : base(symbol)
        { }
        public object CsNode { get; set; }
        public int Column => Symbol.Column;
        public int Line => Symbol.Line;
        public int Position => Symbol.StartIndex;
        public int FullWidth => Symbol.StopIndex - Symbol.StartIndex + 1;
        public string ToString(string format, IFormatProvider formatProvider)
        {
            return ToString();
        }
        public string SourceFileName
        {
            get
            {
                if (fileName != null)
                    return fileName;
                if (Symbol is XSharpToken ct)
                {
                    if (ct.TokenSource != null && !String.IsNullOrEmpty(ct.TokenSource.SourceName))
                        return ct.TokenSource.SourceName;
                    return ct.SourceName;
                }
                return "<unknown>";
            }
            set => fileName = value;
        }

        public XSharpToken SourceSymbol
        {
            get
            {
                return ((XSharpToken)Symbol).SourceSymbol;
            }
        }
        public override string ToString() { return this.GetText(); }
#if !VSPARSER
        public Microsoft.CodeAnalysis.Location GetLocation(SyntaxTree syntaxTree)
        {
            var token = this.Symbol;
            return new XSharpSourceLocation(token, syntaxTree);
        }
#endif
    }

#if !VSPARSER

    public class MemVarFieldInfoList : Dictionary<string, MemVarFieldInfo>
    {
        public MemVarFieldInfoList() : base(StringComparer.OrdinalIgnoreCase)
        {

        }

        public void Add(MemVarFieldInfo info)
        {
            this.TryAdd(info.Name, info);
            if (!info.IsMacroMemvar && info.Name != info.FullName)
            {
                this.TryAdd(info.FullName, info);
            }
        }

    }
    [DebuggerDisplay("{_fieldType} {FullName}")]
    public class MemVarFieldInfo
    {
        private enum MemvarType : byte
        {
            Memvar,
            Field,
            ClipperParameter,
            MacroMemvar,
            Local,
            Unknown
        }
        public bool IsMemvar => _fieldType == MemvarType.Memvar;
        public bool IsField => _fieldType == MemvarType.Field;
        public bool IsClipperParameter => _fieldType == MemvarType.ClipperParameter;
        public bool IsMacroMemvar => _fieldType == MemvarType.MacroMemvar;
        public bool IsLocal => _fieldType == MemvarType.Local;
        public bool IsUnknown => _fieldType == MemvarType.Unknown;
        [Flags]
        enum FieldFlags : byte
        {
            None = 0x00,
            IsFileWidePublic = 0x01,
            IsCreated = 0x02,
            IsParameter = 0x04,
            IsWritten = 0x08,
            IsPublic = 0x10
        }
        private readonly MemvarType _fieldType;
        public string Name { get; private set; }
        public string Alias { get; private set; }
        public string FullName
        {
            get
            {
                if (_fieldType == MemvarType.MacroMemvar)
                {
                    var name = Name.Substring(0, Name.IndexOf(':'));
                    return Alias + "->" + name;
                }
                if (Alias != null && _fieldType != MemvarType.Unknown)
                {
                    return Alias + "->" + Name;
                }
                else
                {
                    return Name;
                }
            }
        }

        private FieldFlags _flags = FieldFlags.None;
        private FieldFlags SetFlag(FieldFlags newFlag, bool set)
        {
            if (set)
                _flags |= newFlag;
            else
                _flags &= ~newFlag;
            return _flags;
        }
        public bool IsFileWidePublic
        {
            get { return _flags.HasFlag(FieldFlags.IsFileWidePublic); }
            set { SetFlag(FieldFlags.IsFileWidePublic, value); }
        }
        public bool IsParameter
        {
            get { return _flags.HasFlag(FieldFlags.IsParameter); }
            set { SetFlag(FieldFlags.IsParameter, value); }
        }
        public bool IsWritten
        {
            get { return _flags.HasFlag(FieldFlags.IsWritten); }
            set { SetFlag(FieldFlags.IsWritten, value); }
        }
        public bool IsCreated
        {
            get { return _flags.HasFlag(FieldFlags.IsCreated); }
            set { SetFlag(FieldFlags.IsCreated, value); }
        }
        public bool IsPublic
        {
            get { return _flags.HasFlag(FieldFlags.IsPublic); }
            set { SetFlag(FieldFlags.IsPublic, value); }
        }

        public XSharpParserRuleContext Context { get; private set; }
        internal MemVarFieldInfo(string name, string alias, XSharpParserRuleContext context, bool filewidepublic = false)
        {
            if (name.StartsWith("@@"))
                name = name.Substring(2);
            Name = name;
            Alias = alias;
            Context = context;
            if (!string.IsNullOrEmpty(alias))
            {
                if (alias.StartsWith("@@"))
                    alias = alias.Substring(2);
                switch (alias.ToUpperInvariant())
                {
                    case "&":
                        _fieldType = MemvarType.MacroMemvar;
                        Alias = XSharpSpecialNames.MemVarPrefix;
                        break;
                    case "M":
                    case "MEMV":
                    case "MEMVA":
                    case "MEMVAR":
                    case "_MEMVAR":
                        _fieldType = MemvarType.Memvar;
                        Alias = XSharpSpecialNames.MemVarPrefix;
                        break;
                    case "FIELD":
                    case "_FIELD":
                        Alias = XSharpSpecialNames.FieldPrefix;
                        _fieldType = MemvarType.Field;
                        break;
                    case "_UNKNOWN":
                        _fieldType = MemvarType.Unknown;
                        break;
                    default:
                        switch (alias)
                        {
                            case XSharpSpecialNames.ClipperParamPrefix:
                                _fieldType = MemvarType.ClipperParameter;
                                IsParameter = true;
                                break;
                            case XSharpSpecialNames.MemVarPrefix:
                                _fieldType = MemvarType.Memvar;
                                break;
                            case XSharpSpecialNames.LocalPrefix:
                                _fieldType = MemvarType.Local;
                                Alias = null;
                                break;
                            case XSharpSpecialNames.FieldPrefix:
                            default:
                                _fieldType = MemvarType.Field;
                                break;
                        }
                        break;
                }
            }
            else
            {
                Alias = XSharpSpecialNames.FieldPrefix;
                _fieldType = MemvarType.Field;
            }
            IsFileWidePublic = filewidepublic;
        }
    }
#endif
    internal static class RuleExtensions
    {

        internal static IMemberContext GetCurrentMember([NotNull] this XSharpParserRuleContext context)
        {
            var current = context.Parent;
            while (current != null)
            {
                if (current is IMemberContext member)
                    return member;
                current = current.Parent;
            }
            return null;
        }

        internal static bool IsNullPtr([NotNull] this XSharpParserRuleContext context)
        {
            return context.ChildCount == 1 && context.Start.Type == XSharpParser.NULL_PTR;
        }
        internal static XSharpParserRuleContext Context([NotNull] this XSharpParser.IEntityContext entity) => (XSharpParserRuleContext)entity;
        internal static bool isScript([NotNull] this XSharpParser.IEntityContext entity) => entity is XSharpParser.ScriptContext;
#if !VSPARSER

        internal static bool IsPtrCastZero([NotNull] this XSharpParserRuleContext context)
        {
            return context is VoCastExpressionContext voc
                            && voc.Expr is PrimaryExpressionContext pe
                            && pe.Expr is LiteralExpressionContext le
                            && le.Literal.Token.IsZeroLiteral();
        }

        internal static bool IsStatic(this InternalSyntax.ClassDeclarationSyntax classdecl)
        {
            return classdecl.Modifiers.Any((int)SyntaxKind.StaticKeyword);
        }
        internal static bool IsOfType(this InternalSyntax.TypeSyntax type, string typeName)
        {
            return type is InternalSyntax.QualifiedNameSyntax ns &&
                ns.Right is InternalSyntax.IdentifierNameSyntax ins &&
                ins.Identifier.Text == typeName;
        }
        internal static bool IsUsualType(this InternalSyntax.TypeSyntax type)
        {
            return type.IsOfType(OurTypeNames.UsualType);
        }
        internal static bool IsArrayType(this InternalSyntax.TypeSyntax type)
        {
            return type.IsOfType(OurTypeNames.ArrayType);
        }
        internal static bool IsPszType(this InternalSyntax.TypeSyntax type)
        {
            return type.IsOfType(OurTypeNames.PszType);
        }
        internal static bool IsSymbolType(this InternalSyntax.TypeSyntax type)
        {
            return type.IsOfType(OurTypeNames.SymbolType);
        }
        internal static bool IsVoidPtr(this InternalSyntax.TypeSyntax type)
        {
            return type is PointerTypeSyntax pts && pts.ElementType is PredefinedTypeSyntax pds
                            && pds.Keyword.Kind == SyntaxKind.VoidKeyword;
        }

        internal static bool IsStatic(this InternalSyntax.ConstructorDeclarationSyntax ctordecl)
        {
            return ctordecl.Modifiers.Any((int)SyntaxKind.StaticKeyword);
        }

        /// <summary>
        /// What a generated C# node links to as its XNode: the side object (<see cref="XsNode"/>) of a bridged context, the context
        /// of a carrier (<see cref="XsNode.IsLinkTarget"/>), any other parse tree (a context without a side object, a terminal) itself.
        /// </summary>
        internal static IXParseTree LinkTarget(this IXParseTree t)
            => t is XsNode { IsLinkTarget: false } carrier ? carrier.Context : (t as XSharpParserRuleContext)?.XsNode ?? t;

        /// <summary>
        /// The context behind an XNode: the context of a side object, a context itself, null for anything else. Type tests and
        /// comparisons of an XNode against a context type go through this.
        /// </summary>
        internal static XSharpParserRuleContext ContextOf(this IXParseTree t) => (t as XsNode)?.Context ?? t as XSharpParserRuleContext;

        internal static void Put<T>([NotNull] this IXParseTree t, T node)
            where T : InternalSyntax.CSharpSyntaxNode
        {
            if (node != null)
            {
                // the node links to the side object of a bridged context; the context and its side object both hold the node
                var target = t.LinkTarget();
                node.XNode = target;
                t.CsNode = node;
                target.CsNode = node;
                if (t is XsNode xsnode)
                {
                    xsnode.Context.CsNode = node;
                }
            }
        }

        internal static T Get<T>([NotNull] this IXParseTree t)
            where T : InternalSyntax.CSharpSyntaxNode
        {
            if (t == null || t.CsNode == null)
                return null;

            return (T)t.CsNode;
        }

        internal static void PutList<T>([NotNull] this IXParseTree t, CoreInternalSyntax.SyntaxList<T> node)
            where T : InternalSyntax.CSharpSyntaxNode
        {
            //node.XNode = t;
            // one box for all holders: the context and its side object hold the same object, as with Put
            object list = node;
            t.CsNode = list;
            var target = t.LinkTarget();
            if (target != t)
            {
                target.CsNode = list;
            }
            if (t is XsNode xsnode)
            {
                xsnode.Context.CsNode = list;
            }
        }

        /// <summary>
        /// Sets the result of a node without linking the result to it (its XNode stays, unlike <see cref="Put"/>): a node another
        /// rule made, a shared node, a list, or null for a result moved to another rule. Like <see cref="Put"/> and
        /// <see cref="PutList"/> it sets the context and its side object both, so neither keeps an old result.
        /// </summary>
        internal static void PutUnlinked([NotNull] this IXParseTree t, object node)
        {
            t.CsNode = node;
            var target = t.LinkTarget();
            if (target != t)
            {
                target.CsNode = node;
            }
            if (t is XsNode xsnode)
            {
                xsnode.Context.CsNode = node;
            }
        }

        internal static CoreInternalSyntax.SyntaxList<T> GetList<T>([NotNull] this IXParseTree t)
            where T : InternalSyntax.CSharpSyntaxNode
        {
            if (t.CsNode == null)
                return default(CoreInternalSyntax.SyntaxList<T>);

            return (CoreInternalSyntax.SyntaxList<T>)t.CsNode;
        }

        internal static TNode WithAdditionalDiagnostics<TNode>([NotNull] this TNode node, params DiagnosticInfo[] diagnostics)
            where TNode : InternalSyntax.CSharpSyntaxNode
        {
            DiagnosticInfo[] existingDiags = node.GetDiagnostics();
            int existingLength = existingDiags.Length;
            if (existingLength == 0)
            {
                return node.WithDiagnosticsGreen(diagnostics);
            }
            else
            {
                DiagnosticInfo[] result = new DiagnosticInfo[existingDiags.Length + diagnostics.Length];
                existingDiags.CopyTo(result, 0);
                diagnostics.CopyTo(result, existingLength);
                return node.WithDiagnosticsGreen(result);
            }
        }
#endif
        internal static bool IsRealCodeBlock([NotNull] this XSharpParserRuleContext context)
        {

            if (context is ArrayElementContext aelc)
                return aelc.Expr.IsRealCodeBlock();
            if (context is PrimaryExpressionContext pec)
                return pec.Expr.IsRealCodeBlock();
            if (context is CodeblockExpressionContext cec)
                return cec.CbExpr.IsRealCodeBlock();
            if (context is AliasedExpressionContext aexc)
            {
                if (aexc.XSharpRuntime)
                {
                    return false;
                }
            }
            if (context is CodeblockCodeContext cbcc)
                return cbcc.XParent.IsRealCodeBlock();
            if (context is CodeblockContext cbc)
            {
                if (cbc.IsLambda)
                    return false;
                // when no => operator and no explicit parameters
                // then this is a true codeblock
                return cbc.LambdaParamList == null || cbc.LambdaParamList.ImplicitParams != null;
            }
            return false;
        }
        internal static string CodeBlockSource([NotNull] this XSharpParserRuleContext context)
        {

            if (context is ArrayElementContext aelc)
                return aelc.Expr.CodeBlockSource();
            if (context is PrimaryExpressionContext pec)
                return pec.Expr.CodeBlockSource();
            if (context is CodeblockExpressionContext cec)
                return cec.CbExpr.CodeBlockSource();
            if (context is AliasedExpressionContext aexc)
            {
                if (aexc.XSharpRuntime)
                {
                    return null;
                }
            }
            if (context is CodeblockCodeContext)
                return context.XParent.CodeBlockSource();
            if (context is CodeblockContext cbc)
            {
                if (cbc.IsLambda)
                    return null;
                // when no => operator and no explicit parameters
                // then this is a true codeblock
                if (context is XSharpParserRuleContext rule)
                    return rule.SourceText;
            }
            return null;
        }
        internal static bool isInInterface([NotNull] this RuleContext context)
        {
            var parent = context.Parent;
            if (parent == null)
                return false;
            if (parent is ClassmemberContext)
                return parent.Parent is Interface_Context;
            else
                return parent.isInInterface();
        }

        internal static XSharpParser.CodeblockContext GetParentCodeBlock([NotNull] this RuleContext context)
        {
            var parent = context.Parent;
            if (parent == null)
                return null;
            if (parent is XSharpParser.CodeblockContext cbc)
            {
                if (cbc.IsLambda || cbc.Or != null || cbc.P1 != null)
                    return cbc;
            }
            return parent.GetParentCodeBlock();

        }
        internal static bool IsInLambdaOrCodeBlock([NotNull] this RuleContext context)
        {
            return context.GetParentCodeBlock() != null;
        }
        internal static bool isInClass([NotNull] this RuleContext context)
        {
            var parent = context.Parent;
            if (parent == null)
                return false;
            if (parent is ClassmemberContext)
            {
                if (parent.Parent is Class_Context)
                    return true;
                // can also be an interface or a structure
                return false;
            }
            else if (parent is FoxclassmemberContext)
            {
                return parent.Parent is FoxclassContext;
            }
            else if (parent is XppclassMemberContext)
            {
                return parent.Parent is XppclassContext;
            }
            return parent.isInClass();
        }
        internal static bool isInStructure([NotNull] this RuleContext context)
        {
            var parent = context.Parent;
            if (parent == null)
                return false;
            if (parent is ClassmemberContext)
                return parent.Parent is Structure_Context;
            else
                return parent.isInStructure();
        }
    }
}
