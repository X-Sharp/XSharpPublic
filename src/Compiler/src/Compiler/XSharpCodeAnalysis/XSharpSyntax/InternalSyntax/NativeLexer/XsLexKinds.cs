//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>The lexer the new parser's token path runs on.</summary>
    internal enum XsLexerKind : byte
    {
        /// <summary>The ANTLR based <c>XSharpLexer</c> with <see cref="XsTokenAdapter"/>.</summary>
        Antlr = 0,
        /// <summary>The native lexer (<see cref="XsNativeLexer"/>) with <see cref="XsGreenBuilder"/>.</summary>
        Native = 1,
    }

    /// <summary>
    /// The path a whole-file lex took (<see cref="XsLex.File"/>): native, or today's path with the reason.
    /// With the native lexer on, the <c>Antlr*</c> values other than <see cref="AntlrOff"/> and <see cref="AntlrInternalFailure"/>
    /// are only reasons (<see cref="XsFileLex.Reason"/>) of <see cref="NativePreprocessor"/>; no file takes today's path for them.
    /// </summary>
    internal enum XsLexRoute : byte
    {
        /// <summary>The native lexer and the green builder, with the standard header's cached outputs.</summary>
        Native,
        /// <summary>The switch is off (<see cref="XsLexerKind.Antlr"/>).</summary>
        AntlrOff,
        /// <summary>The file has an <c>#if</c> family directive.</summary>
        AntlrConditional,
        AntlrUndef,
        AntlrInclude,
        /// <summary>The file has a <c>#command</c> / <c>#translate</c> family directive.</summary>
        AntlrUdc,
        /// <summary>The file has <c>#text</c> / <c>#endtext</c>.</summary>
        AntlrText,
        /// <summary>The file has a <c>#pragma</c> other than <c>warning(s)</c>.</summary>
        AntlrPragmaOptions,
        /// <summary>
        /// The file has <c>#error</c>, <c>#warning</c>, <c>#stdout</c>, <c>#line</c> or <c>#nullable</c>. No
        /// route gives it: the broken shapes it stood for are dropped on the native path.
        /// </summary>
        AntlrDirective,
        /// <summary>The standard header run collected <c>#pragma options</c>.</summary>
        AntlrHeaderPragma,
        /// <summary>The standard header run failed.</summary>
        AntlrHeaderFailed,
        /// <summary>The native path threw (counted; the exception is rethrown).</summary>
        AntlrInternalFailure,
        /// <summary>The native lexer with the native conditionals pass (<see cref="XsNativeConditionals"/>).</summary>
        NativeConditionals,
        /// <summary>An <c>#if</c> expression (or an <c>#ifdef</c> value) the native evaluator does not reproduce (<see cref="XsPpExpression"/>).</summary>
        AntlrIfExpression,
        /// <summary>An <c>#if</c> expression with a macro whose value depends on the position or the time (<see cref="XsNativeMacros.IsVolatile"/>).</summary>
        AntlrVolatileMacro,
        /// <summary>An include file whose text the native pass does not process.</summary>
        AntlrIncludeText,
        /// <summary>
        /// The native lexer's tokens as <c>XSharpToken</c>s (<see cref="XsAntlrTokens"/>) with today's preprocessor run over them:
        /// every file whose reason (<see cref="XsFileLex.Reason"/>, one of the <c>Antlr*</c> routes above) took today's
        /// path before.
        /// </summary>
        NativePreprocessor,
    }

    /// <summary>Names and kinds of <see cref="XsLexRoute"/>.</summary>
    internal static class XsLexRoutes
    {
        private static readonly string[] s_names =
        {
            "native",
            "antlr:off",
            "antlr:cond",
            "antlr:undef",
            "antlr:include",
            "antlr:udc",
            "antlr:text",
            "antlr:pragma",
            "antlr:directive",
            "antlr:headerpragma",
            "antlr:headerfailed",
            "antlr:failure",
            "native:cond",
            "antlr:ifexpr",
            "antlr:volatile",
            "antlr:includetext",
            "native:pp",
        };

        /// <summary>The number of routes.</summary>
        internal const int Count = (int)XsLexRoute.NativePreprocessor + 1;

        /// <summary>The route's name for logs and reports: <c>native</c>, <c>antlr:off</c>, <c>antlr:cond</c>, ...</summary>
        internal static string Name(XsLexRoute r) => s_names[(int)r];

        /// <summary>
        /// The name of a whole-file lex with its reason for logs and reports (the VS log's <c>lex=</c>, the bench's route tables):
        /// <see cref="Name"/> of <paramref name="route"/>, and for <see cref="XsLexRoute.NativePreprocessor"/> the reason in
        /// parentheses without its <c>antlr:</c> prefix, e.g. <c>native:pp(udc)</c>. No blank, so a log field stays one word.
        /// </summary>
        internal static string Display(XsLexRoute route, XsLexRoute reason)
        {
            if (route != XsLexRoute.NativePreprocessor)
            {
                return Name(route);
            }
            const string prefix = "antlr:";
            var name = Name(reason);
            return Name(route) + "(" + (name.StartsWith(prefix, System.StringComparison.Ordinal) ? name.Substring(prefix.Length) : name) + ")";
        }

        /// <summary>
        /// True for the routes on which the native lexer lexes the file (<see cref="XsLexRoute.Native"/>,
        /// <see cref="XsLexRoute.NativeConditionals"/>, <see cref="XsLexRoute.NativePreprocessor"/>).
        /// </summary>
        internal static bool IsNative(XsLexRoute r) => r == XsLexRoute.Native || r == XsLexRoute.NativeConditionals || r == XsLexRoute.NativePreprocessor;
    }
}
