//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// The macro compiler compiles the preprocessor of the compiler (XSharpCodeAnalysis\Preprocessor, linked items) with
// MACROCOMPILER defined. The shared files name the compiler's token, lexer and option types; this file maps those names to
// the macro compiler's own types and supplies the few compiler helpers the shared files use.

global using XSharpLexer = XSharp.MacroCompiler.Syntax.TokenType;
global using XSharpToken = XSharp.MacroCompiler.Syntax.Token;
global using IToken = XSharp.MacroCompiler.Syntax.Token;
global using ITokenStream = XSharp.MacroCompiler.Syntax.TokenSource;
global using ITokenSource = XSharp.MacroCompiler.Syntax.TokenSource;
global using CSharpParseOptions = XSharp.MacroCompiler.MacroOptions;
global using XSharpDialect = global::XSharp.XSharpDialect;
global using XSharp.MacroCompiler;
global using XSharp.MacroCompiler.Syntax;

namespace Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax
{
    /// <summary>The checksum the compiler computes for the source text of an include file; the macro compiler computes none.</summary>
    internal enum SourceHashAlgorithm
    {
        None,
        Sha1,
    }

    /// <summary>The text of an include file; the compiler uses the Roslyn type of the same name.</summary>
    internal sealed class SourceText
    {
        readonly string _text;

        SourceText(string text)
        {
            _text = text;
        }

        internal static SourceText From(string text) => new SourceText(text);

        internal int Length => _text.Length;

        public override string ToString() => _text;
    }

    /// <summary>The compiler collects the #pragma directives of a file; the macro compiler does not support them.</summary>
    internal abstract class PragmaBase
    {
    }

    /// <summary>
    /// An error of the preprocessor or of the lexer of an include file. The compiler collects these; the macro compiler throws
    /// its errors where they occur (<see cref="XSharpPreprocessor.Error(Token, ErrorCode, object[])"/>), so it only passes the
    /// type through the shared signatures.
    /// </summary>
    internal sealed class ParseErrorData
    {
        internal ParseErrorData(XSharpToken token, ErrorCode code, params object[] args)
        {
            Token = token;
            Code = code;
            Args = args;
        }

        internal XSharpToken Token { get; }
        internal ErrorCode Code { get; }
        internal object[] Args { get; }
    }

    /// <summary>The comparer of the compiler for names that ignore case.</summary>
    internal static class XSharpString
    {
        internal static readonly System.StringComparer Comparer = System.StringComparer.OrdinalIgnoreCase;
    }

    /// <summary>The Roslyn comparer the shared include cache uses for file names.</summary>
    internal static class CaseInsensitiveComparison
    {
        internal static readonly System.StringComparer Comparer = System.StringComparer.OrdinalIgnoreCase;
    }

    /// <summary>The Roslyn path helpers the shared files use.</summary>
    internal static class PathUtilities
    {
        internal static string GetFileName(string path) => System.IO.Path.GetFileName(path);
    }

    /// <summary>The ANTLR channel constants the shared files use.</summary>
    internal static class TokenConstants
    {
        internal const Channel DefaultChannel = Channel.Default;
        internal const Channel HiddenChannel = Channel.Hidden;
    }

    /// <summary>The compiler's dialect helpers the shared files use.</summary>
    internal static class DialectExtensions
    {
        internal static bool NeedsRuntime(this XSharpDialect dialect) => dialect != XSharpDialect.Core;
    }
}
