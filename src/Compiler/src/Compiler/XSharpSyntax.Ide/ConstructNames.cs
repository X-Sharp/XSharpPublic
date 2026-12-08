//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// Names of the constructs the new parser does not support (the unsupported-constructs.json): the construct a
    /// parse diagnostic belongs to, and the name of an opaque (UDC shaped) statement.
    /// </summary>
    internal static class ConstructNames
    {
        /// <summary>The construct a diagnostic belongs to: the entity kind of a skipped entity, otherwise the diagnostic kind and its statement.</summary>
        internal static string ConstructOf(XsSyntaxTree tree, Diagnostic diagnostic)
        {
            var position = diagnostic.Location.SourceSpan.Start;
            var token = tree.Root.FindToken(Math.Min(position, Math.Max(0, tree.Root.FullSpan.End - 1)));
            var node = token.Parent;
            SkippedEntitySyntax skipped = node?.AncestorsAndSelf().OfType<SkippedEntitySyntax>().FirstOrDefault();
            if (skipped != null)
            {
                return "entity: " + EntityConstructOf(skipped.Tokens);
            }
            var statement = node?.AncestorsAndSelf().FirstOrDefault(n => n is StatementSyntax || n is MemberDeclarationSyntax);
            var where = statement == null ? "file" : ((XsSyntaxKind)statement.RawKind).ToString();
            var message = diagnostic.GetMessage();
            string what;
            if (diagnostic.Code == 1003)
            {
                what = "missing " + Quoted(message);
            }
            else if (diagnostic.Code == 1073)
            {
                var text = Quoted(message).Trim('\'').TrimStart();
                var word = new string(text.TakeWhile(c => char.IsLetterOrDigit(c) || c == '_').Take(24).ToArray());
                if (word.Length == 0)
                {
                    word = text.Length > 0 ? text.Substring(0, text.StartsWith("=>", StringComparison.Ordinal) ? 2 : 1) : text;
                }
                what = text.StartsWith("[", StringComparison.Ordinal) ? "attributes" : "unexpected '" + word.ToUpperInvariant() + "'";
            }
            else
            {
                what = "XS" + diagnostic.Code;
            }
            return what + " in " + where;
        }

        private static string Quoted(string message)
        {
            int start = message.IndexOf('\'');
            int end = message.LastIndexOf('\'');
            return start >= 0 && end > start ? message.Substring(start, end - start + 1) : message;
        }

        private static readonly HashSet<XsSyntaxKind> s_modifiers = new HashSet<XsSyntaxKind>
        {
            XsSyntaxKind.NEW, XsSyntaxKind.PUBLIC, XsSyntaxKind.EXPORT, XsSyntaxKind.PROTECTED, XsSyntaxKind.INTERNAL,
            XsSyntaxKind.PRIVATE, XsSyntaxKind.HIDDEN, XsSyntaxKind.ABSTRACT, XsSyntaxKind.SEALED, XsSyntaxKind.STATIC,
            XsSyntaxKind.UNSAFE, XsSyntaxKind.PARTIAL, XsSyntaxKind.VIRTUAL, XsSyntaxKind.OVERRIDE, XsSyntaxKind.ASYNC,
            XsSyntaxKind.EXTERN, XsSyntaxKind.INSTANCE, XsSyntaxKind.CONST, XsSyntaxKind.INITONLY, XsSyntaxKind.VOLATILE,
            XsSyntaxKind.FIXED,
        };

        /// <summary>Name of an unparsed entity: its keyword after attributes and modifiers (BEGIN NAMESPACE, END x, DEFINE, ...).</summary>
        internal static string EntityConstructOf(SyntaxTokenList tokens)
        {
            var list = tokens.Where(t => t.Kind() != XsSyntaxKind.EOS).ToList();
            int i = 0;
            if (i < list.Count && list[i].Kind() == XsSyntaxKind.LBRKT)
            {
                int depth = 0;
                for (; i < list.Count; i++)
                {
                    var kind = list[i].Kind();
                    depth += kind == XsSyntaxKind.LBRKT ? 1 : kind == XsSyntaxKind.RBRKT ? -1 : 0;
                    if (depth == 0 && kind == XsSyntaxKind.RBRKT && (i + 1 >= list.Count || list[i + 1].Kind() != XsSyntaxKind.LBRKT))
                    {
                        i++;
                        break;
                    }
                }
                if (i >= list.Count)
                {
                    return "attributes";
                }
            }
            int modifiers = i;
            while (i < list.Count && s_modifiers.Contains(list[i].Kind()))
            {
                i++;
            }
            if (i >= list.Count)
            {
                return list.Count == 0 ? "empty" : "modifiers only";
            }
            var first = list[i].Kind();
            var second = i + 1 < list.Count ? list[i + 1].Kind() : XsSyntaxKind.None;
            switch (first)
            {
                case XsSyntaxKind.BEGIN:
                case XsSyntaxKind.END:
                    return first + " " + second;
                case XsSyntaxKind.PROPERTY:
                    return "PROPERTY (multi-line or indexed)";
                case XsSyntaxKind.DLL:
                    return "_DLL";
                case XsSyntaxKind.DEFINE when i + 1 < list.Count && string.Equals(list[i + 1].Text, "CLASS", StringComparison.OrdinalIgnoreCase):
                    // DEFINE parses; DEFINE CLASS outside FoxPro (the lexer makes CLASS an ID there) stays skipped, in FoxPro it
                    // is a FoxClassDeclarationSyntax
                    return "DEFINE CLASS";
                case XsSyntaxKind.ID:
                    return i > modifiers ? "modifiers + name (file-wide variable)" : "statement or expression at entity level";
                default:
                    return IsKeyword(first) ? first.ToString() : "unexpected token " + first;
            }
        }

        private static bool IsKeyword(XsSyntaxKind kind) => kind > XsSyntaxKind.FIRST_KEYWORD && kind < XsSyntaxKind.LAST_KEYWORD;

        /// <summary>
        /// An opaque statement that no command rule word accounts for: its first token carries the "unknown command"
        /// mark (XS9002). Only those are unsupported; the others are supported UDC lines.
        /// </summary>
        internal static bool IsUnknownCommand(UdcStatementSyntax statement)
            => statement.Tokens.Count > 0 && statement.Tokens[0].Node is InternalSyntax.XsGreenToken { IsUnexpected: true };

        /// <summary>The diagnostic is the "unknown command" mark of an opaque statement (<see cref="IsUnknownCommand"/>).</summary>
        internal static bool IsUnknownCommandDiagnostic(XsSyntaxTree tree, Diagnostic diagnostic)
        {
            if (diagnostic.Code != 9002)
            {
                return false;
            }
            var token = tree.Root.FindToken(diagnostic.Location.SourceSpan.Start);
            return token.Parent is UdcStatementSyntax statement && statement.Tokens.Count > 0 && statement.Tokens[0] == token && IsUnknownCommand(statement);
        }

        /// <summary>Name of an opaque statement: its keyword (PRIVATE, MEMVAR, ...) or "command" for a UDC shape.</summary>
        internal static string OpaqueConstructOf(UdcStatementSyntax statement)
        {
            var tokens = statement.Tokens;
            if (tokens.Count == 0)
            {
                return "empty";
            }
            var first = tokens[0].Kind();
            if (first == XsSyntaxKind.BEGIN && tokens.Count > 1)
            {
                return "BEGIN " + tokens[1].Kind();
            }
            if (first == XsSyntaxKind.ID)
            {
                return "command (name followed by name/keyword/literal)";
            }
            return first.ToString();
        }
    }
}
