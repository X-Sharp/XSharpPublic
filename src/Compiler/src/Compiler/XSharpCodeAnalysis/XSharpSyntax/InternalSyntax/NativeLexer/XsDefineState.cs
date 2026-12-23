//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Text;
using Microsoft.CodeAnalysis.CSharp;
using XSharpPreprocessor = Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax.XSharpPreprocessor;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>A token of a define value, a macro value or an <c>#if</c> line: its lexer type and text.</summary>
    internal readonly struct XsPpValue
    {
        internal readonly int Type;
        internal readonly string Text;

        internal XsPpValue(int type, string text)
        {
            Type = type;
            Text = text;
        }
    }

    /// <summary>
    /// The define state of the native conditionals pass, as <c>XSharpPreprocessor</c> keeps it: the <c>#define</c>
    /// symbols with their value tokens, keyed with <see cref="XSharpPreprocessor.DefineComparer"/> (case insensitive with vo8,
    /// otherwise case sensitive), starting with the options' preprocessor symbols (empty values), and the macros of the options
    /// (<see cref="XsNativeMacros"/>), which never change.
    /// </summary>
    internal sealed class XsDefineState
    {
        private readonly Dictionary<string, IReadOnlyList<XsPpValue>> _symbols;

        private XsDefineState(Dictionary<string, IReadOnlyList<XsPpValue>> symbols, IReadOnlyDictionary<string, XsPpValue> macros, bool voPreprocessorBehaviour)
        {
            _symbols = symbols;
            Macros = macros;
            VoPreprocessorBehaviour = voPreprocessorBehaviour;
        }

        /// <summary>The macros (<see cref="XsNativeMacros.For"/>), keyed ignoring case.</summary>
        internal IReadOnlyDictionary<string, XsPpValue> Macros { get; }

        /// <summary>The vo8 option: <c>#ifdef</c> reads a single FALSE or numeric value.</summary>
        internal bool VoPreprocessorBehaviour { get; }

        /// <summary>The state at the start of a file before the standard header: the options' symbols and macros.</summary>
        internal static XsDefineState Initial(CSharpParseOptions options, string preprocessorFileName)
        {
            var symbols = new Dictionary<string, IReadOnlyList<XsPpValue>>(XSharpPreprocessor.DefineComparer(options));
            foreach (var symbol in options.PreprocessorSymbolNames)
            {
                symbols[symbol] = Array.Empty<XsPpValue>();
            }
            return new XsDefineState(symbols, XsNativeMacros.For(options, preprocessorFileName), options.VOPreprocessorBehaviour);
        }

        /// <summary>A copy whose symbols change independently (the values are shared, they are never changed).</summary>
        internal XsDefineState Clone()
            => new XsDefineState(new Dictionary<string, IReadOnlyList<XsPpValue>>(_symbols, _symbols.Comparer), Macros, VoPreprocessorBehaviour);

        /// <summary>The comparer of the symbol names (<c>XSharpPreprocessor.DefineComparer</c>).</summary>
        internal IEqualityComparer<string> Comparer => _symbols.Comparer;

        /// <summary>True when <paramref name="name"/> is a <c>#define</c> symbol (macros are not symbols).</summary>
        internal bool IsDefined(string name) => _symbols.ContainsKey(name);

        internal bool TryGetValue(string name, out IReadOnlyList<XsPpValue> value)
        {
            if (_symbols.TryGetValue(name, out var found))
            {
                value = found;
                return true;
            }
            value = Array.Empty<XsPpValue>();
            return false;
        }

        /// <summary>Sets the symbol's value; a redefinition keeps the first spelling of the name, as the preprocessor's dictionary does.</summary>
        internal void Define(string name, IReadOnlyList<XsPpValue> value) => _symbols[name] = value;

        internal void Undefine(string name) => _symbols.Remove(name);

        /// <summary>
        /// Replaces the symbols with those of <paramref name="other"/> (a state of the same options, e.g. a cached include result;
        /// the values are shared, <paramref name="other"/> is only read), as the preprocessor applies a cached include.
        /// </summary>
        internal void CopyFrom(XsDefineState other)
        {
            _symbols.Clear();
            foreach (var symbol in other._symbols)
            {
                _symbols[symbol.Key] = symbol.Value;
            }
        }

        /// <summary>
        /// The symbols and their values as one string (names in ordinal order): equal states have equal fingerprints. The macros are
        /// not in it, they follow from the options.
        /// </summary>
        internal string Fingerprint()
        {
            var names = new string[_symbols.Count];
            _symbols.Keys.CopyTo(names, 0);
            Array.Sort(names, StringComparer.Ordinal);
            var sb = new StringBuilder();
            foreach (var name in names)
            {
                sb.Append(name).Append('\u0001');
                foreach (var token in _symbols[name])
                {
                    sb.Append(token.Type).Append(':').Append(token.Text).Append('\u0002');
                }
                sb.Append('\u0003');
            }
            return sb.ToString();
        }
    }
}
