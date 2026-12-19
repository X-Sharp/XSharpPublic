//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Immutable;
using System.Collections.Generic;
using System.IO;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
#if !VSPARSER
using Microsoft.CodeAnalysis.CodeGen;
#endif

namespace Microsoft.CodeAnalysis.CSharp
{

    [Flags]
    public enum RuntimeAssemblies : int
    {
        None = 0,
        //VulcanRT = 0x01,
        //VulcanRTFuncs = 0x02,
        XSharpCore = 0x04,
        XSharpData = 0x08,
        XSharpRT = 0x10,
        XSharpVO = 0x20,
        XSharpXPP = 0x40,
        XSharpVFP = 0x80,
        SdkDefines = 0x100,
        VoSystem = 0x200,
        VoGui = 0x400,
        VoRdd = 0x800,
        VoSql = 0x1000,
        VoInet = 0x2000,
        VoConsole = 0x4000,
        VoReport = 0x8000,
        VoWin32 = 0x10000,
        XSharpHarbour = 0x20000
    }

    [Flags]
    public enum ParseLevel : byte
    {
        Lex = 1,
        Parse = 2,
        SyntaxCheck = 3,
        Complete = 4
    }

    public enum XSharpTargetDLL : Byte
    {
        Other = 0,
        Core,
        Data,
        RDD,
        RT,
        VO,
        XPP,
        VFP,
        Harbour,
        // The following are strictly not a target but
        // we use this in the OverloadResolution
        // All Dlls before VOWin32API will use "spoecial" function class names
        // XSharp SDK DLLs
        VOWin32Api,
        VOSystemClasses,
        VORDDClasses,
        VOSQLClasses,
        VOGuiClasses,
        VOInternetClasses,
        VOConsoleClasses,
        RTDebugger,
        VOReportClasses,
    }

    public sealed partial class CSharpParseOptions
    {

        // Options that can be set from the outside
        // Some options are also handled by the parser
        // Other options have flags, for the preprocessor macros, such as __VO1__
        const LanguageVersion defaultLanguageVersion = LanguageVersion.CSharp13;
        #region private fields (need to be access with HasOption)
        //private bool FoxInheritUnknown = false;
        private bool InitLocals = false;
        private bool VOAllowMissingReturns = false;
        private bool VOClipperIntegerDivisions = false;
        private bool VOClipperCallingConvention = false;
        private bool VOImplicitCastsAndConversions = false;
        private bool VOFloatConstants = false;
        private bool VONullStrings = false;
        private bool MemVars = false;
        private bool UndeclaredMemVars = false;
        private bool VOStringComparisons = false;
        private bool XPPInheritFromAbstract = false;
        private bool FoxArraySupport = false;
        private bool FoxCursorSupport = false;
        private bool LateBinding = false;

        #endregion
        public bool ArrayZero { get; private set; } = false;
        public bool AllowDotForInstanceMembers { get; private set; }
        public bool AllowUnsafe { get; private set; }
        public bool CaseSensitive { get; private set; }
        public int ClrVersion { get; private set; }
        public bool MacroScript { get; private set; }
        public bool ModernSyntax { get; private set; }
        public XSharpTargetDLL TargetDLL { get; private set; }
        public bool DebugEnabled { get; private set; }
        public XSharpDialect Dialect { get; private set; }
        public bool Net5orHigher { get; private set; }
        public bool NoStdDef { get; private set; }
        public bool NoThisForm { get; private set; }
        public bool DumpAST { get; private set; }
        public bool ShowDefs { get; private set; }
        public bool ShowIncludes { get; private set; }
        public bool NoClipCall { get; internal set; }
        public ParseLevel ParseLevel { get; set; } = ParseLevel.Complete;
        public bool AllowNamedArguments { get; private set; }
        public bool AllowOldStyleAssignments { get; private set; }
        public bool PreprocessorOutput { get; private set; }
        public bool SaveAsCSharp { get; private set; }
        public bool EnforceOverride { get; private set; }
        public bool EnforceSelf { get; private set; }
        public string StdDefs { get; private set; } = string.Empty;
        /// <summary>The resolved /parser: value (compiler bridge), see XSharp.Syntax.Bridge.CompilerBridge.ModeFor.</summary>
        public string ParserMode { get; private set; } = string.Empty;
        /// <summary>The file the parser logs its ANTLR fallbacks to (XSHARP_PARSER_LOG), empty for none.</summary>
        public string ParserLog { get; private set; } = string.Empty;
        /// <summary>The resolved /lexer: value (compiler engine for the tokens), see XSharp.Syntax.Bridge.CompilerLexer.ModeFor.</summary>
        public string LexerMode { get; private set; } = string.Empty;
        public bool Verbose { get; private set; }
        public bool VirtualInstanceMethods { get; private set; }
        public bool VOArithmeticConversions { get; private set; }
        public bool VOClipperConstructors { get; private set; }

        public bool VoInitAxitMethods { get; private set; }
        public bool VOCompatibleIIF { get; private set; }
        public bool VOPreprocessorBehaviour { get; private set; }
        public bool VOResolveTypedFunctionPointersToPtr { get; private set; }
        public bool VOSignedUnsignedConversion { get; private set; }
        public bool VOBeginSequence { get; private set; }
        public string DefaultNamespace { get; private set; } = "";
        public bool ImplicitNamespace { get; private set; }
        public bool HasRuntime { get { return this.Dialect.NeedsRuntime(); } }
        public bool SupportsMemvars { get { return this.Dialect.SupportsMemvars() && MemVars; } }
        public bool SupportsUndeclaredMemVars { get { return this.Dialect.SupportsMemvars() && UndeclaredMemVars; } }
        public bool SuppressInit1 { get; set; } = false;
#if !VSPARSER
        public ImmutableArray<string> IncludePaths { get; private set; } = ImmutableArray.Create<string>();
#else
        public IList<string> IncludePaths { get; private set; } = new List<string>();
#endif
        public bool XSharpRuntime => RuntimeAssemblies.HasFlag(RuntimeAssemblies.XSharpRT) |
            RuntimeAssemblies.HasFlag(RuntimeAssemblies.XSharpCore);
        public bool VOUntypedAllowed { get; private set; } = true;

        public RuntimeAssemblies RuntimeAssemblies { get; private set; } = RuntimeAssemblies.None;
        public bool Overflow { get; private set; }
        public CSharpCommandLineArguments? CommandLineArguments { get; private set; }
        public TextWriter? ConsoleOutput { get; private set; }
        public bool cs => CaseSensitive;
        //public bool fox1 => FoxInheritUnknown;
        public bool fox2 => FoxArraySupport;
        public bool fox3 => FoxCursorSupport;
        public bool lb => LateBinding;
        public bool vo1 => VoInitAxitMethods;
        public bool vo10 => VOCompatibleIIF;
        public bool vo11 => VOArithmeticConversions;
        public bool vo12 => VOClipperIntegerDivisions;
        public bool vo13 => VOStringComparisons;
        public bool vo14 => VOFloatConstants;
        public bool vo15 => VOUntypedAllowed;
        public bool vo16 => VOClipperConstructors;
        public bool vo17 => VOBeginSequence;
        public bool vo2 => VONullStrings;
        public bool vo3 => VirtualInstanceMethods;
        public bool vo4 => VOSignedUnsignedConversion;
        public bool vo5 => VOClipperCallingConvention;
        public bool vo6 => VOResolveTypedFunctionPointersToPtr;
        public bool vo7 => VOImplicitCastsAndConversions;
        public bool vo8 => VOPreprocessorBehaviour;
        public bool vo9 => VOAllowMissingReturns;
        public bool xpp1 => XPPInheritFromAbstract;
        public void SetXSharpSpecificOptions(XSharpSpecificCompilationOptions opt)
        {
            if (opt != null)
            {
                AllowDotForInstanceMembers = opt.AllowDotForInstanceMembers;
                AllowNamedArguments = opt.AllowNamedArguments;
                AllowOldStyleAssignments = opt.AllowOldStyleAssignments;
                AllowUnsafe = opt.AllowUnsafe;
                ArrayZero = opt.ArrayZero;
                CaseSensitive = opt.CaseSensitive;
                ClrVersion = opt.ClrVersion;
                ConsoleOutput = opt.ConsoleOutput;
                DefaultNamespace = opt.NameSpace;
                Dialect = opt.Dialect;
                DumpAST = opt.DumpAST;
                EnforceOverride = opt.EnforceOverride;
                EnforceSelf = opt.EnforceSelf;
                //FoxInheritUnknown = opt.Fox1;
                FoxArraySupport = opt.Fox2;
                FoxCursorSupport = opt.Fox3;
                ImplicitNamespace = opt.ImplicitNameSpace;
#if !VSPARSER
                IncludePaths = opt.IncludePaths?.Split(new[] { ';' }, StringSplitOptions.RemoveEmptyEntries).ToImmutableArray() ?? [];
#else
                var paths = opt.IncludePaths;
                if (paths == null)
                    paths = "";
                IncludePaths = paths.Split(new[] { ';' }, StringSplitOptions.RemoveEmptyEntries);
#endif
                InitLocals = opt.InitLocals;
                LateBinding = opt.LateBinding;
                MemVars = opt.MemVars;
                ModernSyntax = opt.ModernSyntax;
                Net5orHigher = opt.Net5orHigher;
                NoClipCall = opt.NoClipCall;
                NoStdDef = opt.NoStdDef;
                NoThisForm = opt.NoThisForm;
                Overflow = opt.Overflow;
                ParseLevel = opt.ParseLevel;
                ParseLevel = opt.ParseLevel;
                PreprocessorOutput = opt.PreProcessorOutput;
                RuntimeAssemblies = opt.RuntimeAssemblies;
                SaveAsCSharp = opt.SaveAsCSharp;
                ShowDefs = opt.ShowDefs;
                ShowIncludes = opt.ShowIncludes;
                StdDefs = opt.StdDefs;
                ParserMode = opt.ParserMode;
                ParserLog = opt.ParserLog;
                LexerMode = opt.LexerMode;
                SuppressInit1 = opt.SuppressInit1;
                TargetDLL = opt.TargetDLL;
                UndeclaredMemVars = opt.UndeclaredMemVars;
                Verbose = opt.Verbose;
                VoInitAxitMethods = opt.Vo1;
                VONullStrings = opt.Vo2;
                VirtualInstanceMethods = opt.Vo3;
                VOSignedUnsignedConversion = opt.Vo4;
                VOClipperCallingConvention = opt.Vo5;
                VOResolveTypedFunctionPointersToPtr = opt.Vo6;
                VOImplicitCastsAndConversions = opt.Vo7;
                VOPreprocessorBehaviour = opt.Vo8;
                VOAllowMissingReturns = opt.Vo9;
                VOCompatibleIIF = opt.Vo10;
                VOArithmeticConversions = opt.Vo11;
                VOClipperIntegerDivisions = opt.Vo12;
                VOStringComparisons = opt.Vo13;
                VOFloatConstants = opt.Vo14;
                VOUntypedAllowed = opt.Vo15;
                VOClipperConstructors = opt.Vo16;
                VOBeginSequence = opt.Vo17;
                XPPInheritFromAbstract = opt.Xpp1;
            }
            LanguageVersion = defaultLanguageVersion;
        }

        public void SetOptions(CSharpCommandLineArguments opt)
        {
            if (opt != null)
            {
                DebugEnabled = opt.EmitPdb;
                CommandLineArguments = opt;
            }
            LanguageVersion = defaultLanguageVersion;
        }
        internal CSharpParseOptions WithNoStdDef(bool nostddef)
        {
            if (this.NoStdDef == nostddef)
                return this;
            var result = new CSharpParseOptions(this);
            result.NoStdDef = nostddef;
            return result;

        }
        /// <summary>A copy of these options with <see cref="LexerMode"/> = <paramref name="lexerMode"/> (the same instance when it is unchanged).</summary>
        internal CSharpParseOptions WithLexerMode(string lexerMode)
        {
            if (this.LexerMode == lexerMode)
                return this;
            var result = new CSharpParseOptions(this);
            result.LexerMode = lexerMode;
            return result;
        }
        public void SetXSharpSpecificOptions(CSharpParseOptions opt)
        {
            AllowDotForInstanceMembers = opt.AllowDotForInstanceMembers;
            AllowNamedArguments = opt.AllowNamedArguments;
            AllowOldStyleAssignments = opt.AllowOldStyleAssignments;
            AllowUnsafe = opt.AllowUnsafe;
            ArrayZero = opt.ArrayZero;
            CaseSensitive = opt.CaseSensitive;
            ClrVersion = opt.ClrVersion;
#if !VSPARSER
            CommandLineArguments = opt.CommandLineArguments;
#endif
            ConsoleOutput = opt.ConsoleOutput;
            DebugEnabled = opt.DebugEnabled;
            DefaultNamespace = opt.DefaultNamespace;
            Dialect = opt.Dialect;
            DumpAST = opt.DumpAST;
            EnforceOverride = opt.EnforceOverride;
            EnforceSelf = opt.EnforceSelf;
            //FoxInheritUnknown = opt.FoxInheritUnknown;  // fox1
            FoxArraySupport = opt.FoxArraySupport;      // fox2
            FoxCursorSupport = opt.FoxCursorSupport;        // fox3
            ImplicitNamespace = opt.ImplicitNamespace;
            Net5orHigher = opt.Net5orHigher;
            IncludePaths = opt.IncludePaths;
            InitLocals = opt.InitLocals;
            LanguageVersion = defaultLanguageVersion;
            LateBinding = opt.LateBinding;
            MacroScript = opt.MacroScript;
            ModernSyntax = opt.ModernSyntax;
            MemVars = opt.MemVars;
            NoClipCall = opt.NoClipCall;
            NoStdDef = opt.NoStdDef;
            NoThisForm = opt.NoThisForm;
            Overflow = opt.Overflow;
            ParseLevel = opt.ParseLevel;
            PreprocessorOutput = opt.PreprocessorOutput;
            RuntimeAssemblies = opt.RuntimeAssemblies;
            SaveAsCSharp = opt.SaveAsCSharp;
            ShowDefs = opt.ShowDefs;
            ShowIncludes = opt.ShowIncludes;
            StdDefs = opt.StdDefs;
            ParserMode = opt.ParserMode;
            ParserLog = opt.ParserLog;
            LexerMode = opt.LexerMode;
            SuppressInit1 = opt.SuppressInit1;
            TargetDLL = opt.TargetDLL;
            UndeclaredMemVars = opt.UndeclaredMemVars;
            Verbose = opt.Verbose;
            VoInitAxitMethods = opt.VoInitAxitMethods; // vo1
            VONullStrings = opt.VONullStrings; // vo2
            VirtualInstanceMethods = opt.VirtualInstanceMethods; // vo3
            VOSignedUnsignedConversion = opt.VOSignedUnsignedConversion; // vo4
            VOClipperCallingConvention = opt.VOClipperCallingConvention;  // vo5
            VOResolveTypedFunctionPointersToPtr = opt.VOResolveTypedFunctionPointersToPtr; // vo6
            VOImplicitCastsAndConversions = opt.VOImplicitCastsAndConversions; // vo7
            VOPreprocessorBehaviour = opt.VOPreprocessorBehaviour; // vo8
            VOAllowMissingReturns = opt.VOAllowMissingReturns; // vo9
            VOCompatibleIIF = opt.VOCompatibleIIF; // vo10
            VOArithmeticConversions = opt.VOArithmeticConversions; // vo11
            VOClipperIntegerDivisions = opt.VOClipperIntegerDivisions; // vo12
            VOStringComparisons = opt.VOStringComparisons; // vo13
            VOFloatConstants = opt.VOFloatConstants; // vo14
            VOUntypedAllowed = opt.VOUntypedAllowed; // vo15
            VOClipperConstructors = opt.VOClipperConstructors; // vo16
            VOBeginSequence = opt.VOBeginSequence; // vo17
            XPPInheritFromAbstract = opt.XPPInheritFromAbstract; // xpp1
        }

        public CSharpParseOptions WithXSharpSpecificOptions(XSharpSpecificCompilationOptions opt)
        {
            var result = new CSharpParseOptions(this);
            result.SetXSharpSpecificOptions(opt);
            return result;
        }

        public CSharpParseOptions WithOutput(TextWriter consoleOutput)
        {
            if (consoleOutput == this.ConsoleOutput)
            {
                return this;
            }
            var result = new CSharpParseOptions(this);
            result.SetXSharpSpecificOptions(this);
            result.ConsoleOutput = consoleOutput;
            result.LanguageVersion = defaultLanguageVersion;
            return result;
        }
        public CSharpParseOptions WithMacroScript(bool macroScript)
        {
            if (macroScript == this.MacroScript)
            {
                return this;
            }
            var result = new CSharpParseOptions(this);
            result.SetXSharpSpecificOptions(this);
            result.MacroScript = macroScript;
            result.LanguageVersion = LanguageVersion.CSharp9;
            return result;
        }
#nullable disable
        public bool HasOption(string option, XSharpToken token, IList<PragmaOption> options)
        {
            return HasOption2(CompilerOptionDecoder.Decode(option), token, options);
        }

        public bool HasOption(CompilerOption option, XSharpParserRuleContext context, IList<PragmaOption> options) // xnode-facts: front end
        {
            if (context == null)
            {
                return HasOption2(option, null, options);
            }
            return HasOption2(option, (XSharpToken)context.Start, options);
        }
#nullable enable
        public bool HasOption2(CompilerOption option, XSharpToken token, IList<PragmaOption> options)
        {
            switch (option)
            {
                case CompilerOption.AllowDotForInstanceMembers: // allowdot
                    return CheckOption(option, AllowDotForInstanceMembers, token, options);

                case CompilerOption.AllowOldStyleAssignments: // allowoldstyleassignments
                    return CheckOption(option, AllowOldStyleAssignments, token, options);

                case CompilerOption.ArrayZero: // az
                    return CheckOption(option, ArrayZero, token, options);

                case CompilerOption.InitLocals: // initlocals
                    return CheckOption(option, InitLocals, token, options);

                case CompilerOption.MemVars: // memvar
                    return CheckOption(option, MemVars, token, options);

                case CompilerOption.Overflow: // ovf
                    return CheckOption(option, Overflow, token, options);

                case CompilerOption.NoThisForm: // ovf
                    return CheckOption(option, NoThisForm, token, options);

                case CompilerOption.UndeclaredMemVars: // undeclared
                    return CheckOption(option, UndeclaredMemVars, token, options);

                case CompilerOption.Vo1: // Init/Axit => Constructor / Destruction
                    return CheckOption(option, VoInitAxitMethods, token, options);

                case CompilerOption.NullStrings: // vo2
                    return CheckOption(option, VONullStrings, token, options);

                case CompilerOption.VirtualInstanceMethods: // /vo3
                    return CheckOption(option, VirtualInstanceMethods, token, options);

                case CompilerOption.Vo4: // vo4
                    return CheckOption(option, VOSignedUnsignedConversion, token, options);

                case CompilerOption.Vo5: // vo5
                    return CheckOption(option, VOClipperCallingConvention, token, options);

                case CompilerOption.Vo6: // ResolveTypedFunctionPointersToPtr:
                    return CheckOption(option, vo6, token, options);

                case CompilerOption.ImplicitCastsAndConversions: // vo7
                    return CheckOption(option, VOImplicitCastsAndConversions, token, options);

                case CompilerOption.Vo8: // Compatible Preprocessor
                    return CheckOption(option, VOPreprocessorBehaviour, token, options);

                case CompilerOption.Vo9: // vo9
                    return CheckOption(option, VOAllowMissingReturns, token, options);

                case CompilerOption.Vo10: // :  // vo10
                    return CheckOption(option, VOCompatibleIIF, token, options);

                case CompilerOption.Vo11: // ArithmeticConversions: // vo11
                    return CheckOption(option, VOArithmeticConversions, token, options);

                case CompilerOption.Vo12: // vo12
                    return CheckOption(option, VOClipperIntegerDivisions, token, options);

                case CompilerOption.Vo13: // StringComparisons: // vo13
                    return CheckOption(option, VOStringComparisons, token, options);

                case CompilerOption.Vo14: // vo14
                    return CheckOption(option, VOFloatConstants, token, options);

                case CompilerOption.Vo15: // vo15
                    return CheckOption(option, VOUntypedAllowed, token, options);

                case CompilerOption.Vo16: // vo16
                    return CheckOption(option, VOClipperConstructors, token, options);

                case CompilerOption.Vo17: // vo17
                    return CheckOption(option, VOBeginSequence, token, options);

                case CompilerOption.Fox2: // fox2
                    return CheckOption(option, FoxArraySupport, token, options);

                case CompilerOption.Fox3: // fox3
                    return CheckOption(option, FoxCursorSupport, token, options);

                case CompilerOption.LateBinding:  // lb
                    return CheckOption(option, LateBinding, token, options);

                case CompilerOption.EnforceOverride:  // EnforceOverride
                    return CheckOption(option, EnforceOverride, token, options);

                case CompilerOption.EnforceSelf:  // enforceself
                    return CheckOption(option, EnforceSelf, token, options);

                case CompilerOption.Xpp1: // Inherit from Custom
                    return CheckOption(option, XPPInheritFromAbstract, token, options);

                case CompilerOption.Fox1: // Inherit from Custom
                    //return CheckOption(option, FoxInheritUnknown, token, options);
                    return false;

                case CompilerOption.AllowNamedArgs: // AllowNamedArguments: used in Antlr rules
                    return CheckOption(option, AllowNamedArguments, token, options);

                case CompilerOption.ImplicitNamespace:
                    return CheckOption(option, ImplicitNamespace, token, options);

                case CompilerOption.ClrVersion:
                case CompilerOption.All:
                    break;
            }
            return false;
        }

        public bool CheckOption(CompilerOption option, bool defaultValue, XSharpToken token, IList<PragmaOption> options)
        {
            bool result = defaultValue;
            if (token != null && options != null && options.Count > 0)
            {
                int line = token.Line;
                if (token.SourceSymbol != null)
                    line = token.SourceSymbol.Line;
                foreach (var pragmaoption in options)
                {
                    if (pragmaoption.Line > line)
                        break;
                    if (pragmaoption.Option == option || pragmaoption.Option == CompilerOption.All)
                    {
                        switch (pragmaoption.State)
                        {
                            case Pragmastate.On:
                                result = true;
                                break;
                            case Pragmastate.Off:
                                result = false;
                                break;
                            case Pragmastate.Default:
                                result = defaultValue;
                                break;
                        }
                    }
                }
            }
            return result;
        }
    }
}
