//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// The process-wide count of whole-file lexes of the new parser, for the IDE's log: the files lexed natively
    /// and those lexed with the ANTLR lexer (the switch off) or whose native lex threw (<c>antlr:failure</c>). Every full parse and
    /// every lexer-only view counts once; an incremental reparse counts only when it falls back to a full parse (a slice lex that
    /// fails is no whole-file lex and counts in neither field).
    /// </summary>
    public static class IdeLexCounters
    {
        /// <summary>The files lexed natively (routes <c>native</c> and <c>native:cond</c>).</summary>
        public static int Native => InternalSyntax.XsLexCounters.Native;

        /// <summary>The files lexed with the ANTLR lexer (switch off) plus the native lexes that threw.</summary>
        public static int Antlr => InternalSyntax.XsLexCounters.Antlr;

        /// <summary>The <c>XSharpLexer</c> constructions of the new path: every one goes through <c>XsAntlrLexCounters</c>.</summary>
        public static int AntlrLex => InternalSyntax.XsAntlrLexCounters.Total;

        /// <summary>The log fields: <c>lexnative=&lt;n&gt; lexantlr=&lt;n&gt; antlrlex=&lt;n&gt;</c>.</summary>
        public static string Summary() => "lexnative=" + Native + " lexantlr=" + Antlr + " antlrlex=" + AntlrLex;
    }
}
