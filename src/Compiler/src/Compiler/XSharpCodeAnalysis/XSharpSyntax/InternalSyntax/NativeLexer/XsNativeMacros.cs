//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.CSharp;
using XSharpPreprocessor = Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax.XSharpPreprocessor;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The macros of <c>XSharpPreprocessor.initStdDefines</c> (compiler build: FULLCOMPILER, not VSPARSER, not MACROCOMPILER) for
    /// the native conditionals pass: name → type and text of the token the preprocessor substitutes.
    /// </summary>
    internal static class XsNativeMacros
    {
        /// <summary>
        /// The preprocessor's <c>s_volatileMacros</c> (position or time) plus the macros the transformation phase fills in
        /// (<c>__ENTITY__</c>, <c>__FUNCTION__</c>, <c>__FUNCTIONS__</c>, <c>__SIG__</c>).
        /// </summary>
        private static readonly HashSet<string> s_volatile = new HashSet<string>(StringComparer.OrdinalIgnoreCase)
        {
            "__FILE__", "__MODULE__", "__SRCLOC__", "__LINE__", "__DATE__", "__DATETIME__", "__TIME__", "__UTCTIME__",
            "__ENTITY__", "__FUNCTION__", "__FUNCTIONS__", "__SIG__",
        };

        /// <summary>True for a macro whose value depends on the position, the time or the entity: an <c>#if</c> that names one stays on today's path.</summary>
        internal static bool IsVolatile(string name) => s_volatile.Contains(name);

        /// <summary>
        /// The macro table of a preprocessor for <paramref name="options"/> and <paramref name="preprocessorFileName"/>, keyed
        /// ignoring case. The volatile macros are in it with a placeholder where the value depends on the token (<c>__LINE__</c>
        /// is INT_CONST "1", <c>__SRCLOC__</c> the file name): only <c>#ifdef</c> reads them, and for <c>#ifdef</c> they are always
        /// defined. Built once per options key (<see cref="XsHeaderCache.OptionsKey"/>, at most 64 tables, then emptied) and shared:
        /// the placeholders (<c>__FILE__</c>, <c>__DATE__</c>, ...) are those of the first file; a macro's text is never read (macros
        /// are invisible in <c>#if</c>), only its existence and, with vo8, a FALSE or numeric value.
        /// </summary>
        internal static IReadOnlyDictionary<string, XsPpValue> For(CSharpParseOptions options, string preprocessorFileName)
        {
            // what the table reads from the options is in the header cache's options key; the file name and the time only go
            // into the placeholders of volatile macros (see above), so the table of the first file is the table of every file
            var key = XsHeaderCache.OptionsKey(options);
            if (s_tables.TryGetValue(key, out var table))
            {
                return table;
            }
            table = Build(options, preprocessorFileName);
            if (s_tables.Count >= MaxTables)
            {
                s_tables.Clear();
            }
            s_tables[key] = table;
            return table;
        }

        private const int MaxTables = 64;

        /// <summary>The tables of <see cref="For"/> per options key (<see cref="XsHeaderCache.OptionsKey"/>); never changed once stored.</summary>
        private static readonly ConcurrentDictionary<string, IReadOnlyDictionary<string, XsPpValue>> s_tables =
            new ConcurrentDictionary<string, IReadOnlyDictionary<string, XsPpValue>>(StringComparer.Ordinal);

        private static IReadOnlyDictionary<string, XsPpValue> Build(CSharpParseOptions options, string preprocessorFileName)
        {
            var macros = new Dictionary<string, XsPpValue>(StringComparer.OrdinalIgnoreCase);
            Add(macros, "__ARRAYBASE__", XSharpLexer.INT_CONST, options.ArrayZero ? "0" : "1");
            if (options.ClrVersion == 2)
            {
                Add(macros, "__CLR2__", XSharpLexer.TRUE_CONST);
            }
            if (options.ClrVersion == 4)
            {
                Add(macros, "__CLR4__", XSharpLexer.TRUE_CONST);
            }
            Add(macros, "__CLRVERSION__", XSharpLexer.STRING_CONST, options.ClrVersion.ToString() + ".0");
            Add(macros, "__DATE__", XSharpLexer.STRING_CONST, DateTime.Now.Date.ToString("yyyyMMdd"));
            Add(macros, "__DATETIME__", XSharpLexer.STRING_CONST, DateTime.Now.ToString());
            bool debug = false;
            if (options.PreprocessorSymbolNames.Any(name => name.Equals("DEBUG", StringComparison.OrdinalIgnoreCase)))
            {
                debug = true;
            }
            if (options.PreprocessorSymbolNames.Any(name => name.Equals("NDEBUG", StringComparison.OrdinalIgnoreCase)))
            {
                debug = false;
            }
            if (debug)
            {
                Add(macros, "__DEBUG__", XSharpLexer.TRUE_CONST);
            }
            Add(macros, "__DIALECT__", XSharpLexer.STRING_CONST, options.Dialect.ToString());
            switch (options.Dialect)
            {
                case XSharpDialect.Core:
                    Add(macros, "__DIALECT_CORE__", XSharpLexer.TRUE_CONST);
                    break;
                case XSharpDialect.VO:
                    Add(macros, "__DIALECT_VO__", XSharpLexer.TRUE_CONST);
                    Add(macros, "__VO__", XSharpLexer.TRUE_CONST);
                    break;
                case XSharpDialect.Vulcan:
                    Add(macros, "__DIALECT_VULCAN__", XSharpLexer.TRUE_CONST);
                    Add(macros, "__VULCAN__", XSharpLexer.TRUE_CONST);
                    break;
                case XSharpDialect.Harbour:
                    Add(macros, "__DIALECT_HARBOUR__", XSharpLexer.TRUE_CONST);
                    break;
                case XSharpDialect.XPP:
                    Add(macros, "__DIALECT_XBASEPP__", XSharpLexer.TRUE_CONST);
                    Add(macros, "__XPP__", XSharpLexer.TRUE_CONST);
                    break;
                case XSharpDialect.FoxPro:
                    Add(macros, "__DIALECT_FOXPRO__", XSharpLexer.TRUE_CONST);
                    break;
                default:
                    break;
            }
            Add(macros, "__ENTITY__", XSharpLexer.STRING_CONST);
            Add(macros, "__FILE__", XSharpLexer.STRING_CONST, preprocessorFileName);
            Add(macros, "__FUNCTION__", XSharpLexer.STRING_CONST);
            Add(macros, "__FUNCTIONS__", XSharpLexer.STRING_CONST);
            Add(macros, "__MODULE__", XSharpLexer.STRING_CONST, preprocessorFileName);
            Add(macros, "__SIG__", XSharpLexer.STRING_CONST);
            Add(macros, "__TIME__", XSharpLexer.STRING_CONST, DateTime.Now.ToString("HH:mm:ss"));
            Add(macros, "__UTCTIME__", XSharpLexer.STRING_CONST, DateTime.Now.ToUniversalTime().ToString("HH:mm:ss"));
            Add(macros, "__VERSION__", XSharpLexer.STRING_CONST, global::XSharp.Constants.FileVersion);
            Add(macros, "__XSHARP__", XSharpLexer.TRUE_CONST);
            Add(macros, "__XSHARP3__", XSharpLexer.TRUE_CONST);
            // the preprocessor computes these two from the token (its line)
            Add(macros, "__LINE__", XSharpLexer.INT_CONST, "1");
            Add(macros, "__SRCLOC__", XSharpLexer.STRING_CONST, preprocessorFileName);
            if (options.XSharpRuntime)
            {
                Add(macros, "__XSHARP_RT__", XSharpLexer.TRUE_CONST);
            }
            Add(macros, "__SYSDIR__", XSharpLexer.STRING_CONST, XSharpSpecificCompilationOptions.SystemDir);
            Add(macros, "__WINDIR__", XSharpLexer.STRING_CONST, XSharpSpecificCompilationOptions.WindowsDir);
            // the same expression as initStdDefines (XSharpPreprocessor): a WindowsDir shorter than 2 characters throws there too, so
            // the header run fails on both paths (antlr:headerfailed here); kept for parity
            Add(macros, "__WINDRIVE__", XSharpLexer.STRING_CONST, XSharpSpecificCompilationOptions.WindowsDir?.Substring(0, 2));
            foreach (var option in XSharpPreprocessor.OptionMacros)
            {
                var type = options.HasOption(option.Replace("_", ""), null, null) ? XSharpLexer.TRUE_CONST : XSharpLexer.FALSE_CONST;
                macros.Add(option, new XsPpValue(type, option));
            }
            return macros;
        }

        /// <summary>As the preprocessor's addMacro(macro, type): the name is the value.</summary>
        private static void Add(Dictionary<string, XsPpValue> macros, string name, int type) => Add(macros, name, type, name);

        /// <summary>As the preprocessor's addMacro(macro, type, value): a string value gets its quotes (a null value is "").</summary>
        private static void Add(Dictionary<string, XsPpValue> macros, string name, int type, string? value)
        {
            var text = type == XSharpLexer.STRING_CONST ? "\"" + value + "\"" : value ?? "";
            macros.Add(name, new XsPpValue(type, text));
        }
    }
}
