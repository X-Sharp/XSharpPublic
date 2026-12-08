//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// How XsParser and the code model write names, types, modifiers and expressions (XsParser.prg ParseTypeName,
    /// ParseTypeSuffix, ParseQualifiedName, TokensAsString, ParseVisibilityAndModifiers; XSymbol.ModVis), applied to
    /// tokens of the new tree. Shared by the IDE model builders.
    /// </summary>
    internal static class XsParserConventions
    {
        /// <summary>The type XsParser reports for a member or parameter without a type (XSourceEntity.TypeName).</summary>
        internal const string UsualType = "USUAL";

        /// <summary>XLiterals.GlobalName, the name (and FullName) of the global type, the parent of functions and procedures.</summary>
        internal const string GlobalTypeName = "(Global Scope)";

        /// <summary>ParamType name; a parameter without AS/REF/OUT/IN/PARAMS is As (XsParser leaves 0 there, quirk Q1).</summary>
        internal static string ParamKindName(SyntaxToken keyword)
        {
            switch (keyword.Kind())
            {
                case XsSyntaxKind.REF:
                    return "Ref";
                case XsSyntaxKind.OUT:
                    return "Out";
                case XsSyntaxKind.PARAMS:
                    return "Params";
                case XsSyntaxKind.IN:
                    return "In";
                default:
                    return "As";
            }
        }

        internal static string CallingConventionName(SyntaxToken token)
        {
            switch (token.Kind())
            {
                case XsSyntaxKind.CLIPPER:
                    return "Clipper";
                case XsSyntaxKind.STRICT:
                    return "Strict";
                case XsSyntaxKind.PASCAL:
                    return "Pascal";
                case XsSyntaxKind.ASPEN:
                    return "Aspen";
                case XsSyntaxKind.WINCALL:
                    return "Wincall";
                case XsSyntaxKind.CALLBACK:
                    return "Callback";
                case XsSyntaxKind.FASTCALL:
                    return "Fastcall";
                case XsSyntaxKind.THISCALL:
                    return "Thiscall";
                default:
                    return null;
            }
        }

        // ---- modifiers ----

        // Modifiers flag names in declaration order of the code model's enum (first-declared name of each bit)
        private static readonly string[] s_modifierNames =
        {
            "Private", "ProtectedInternal", "Internal", "Protected", "Public", "Abstract", "New", "Partial", "Sealed", "Static",
            "Unsafe", "Virtual", "Override", "External", "Const", "InitOnly", "Instance", "Volatile", "Async", "Global",
            "Deferred", "Final", "Freeze", "Introduce", "Sync", "Class", "Local",
        };

        private const int Private = 1 << 0, ProtectedInternal = 1 << 1, Internal = 1 << 2, Protected = 1 << 3, Public = 1 << 4;
        private const int VisibilityMask = (1 << 5) - 1, External = 1 << 13, Local = 1 << 26;

        /// <summary>The Modifiers flags of XsParser.ParseVisibilityAndModifiers, Public when there is no visibility.</summary>
        internal static int Modifiers(IEnumerable<SyntaxToken> tokens)
        {
            int result = 0;
            foreach (var t in tokens)
            {
                switch (t.Kind())
                {
                    case XsSyntaxKind.EXPORT:
                    case XsSyntaxKind.PUBLIC:
                        result |= Public;
                        break;
                    case XsSyntaxKind.HIDDEN:
                    case XsSyntaxKind.PRIVATE:
                        result |= Private;
                        break;
                    case XsSyntaxKind.INTERNAL:
                        result |= Internal;
                        break;
                    case XsSyntaxKind.PROTECTED:
                        result |= Protected;
                        break;
                    case XsSyntaxKind.LOCAL:
                        result |= Private | Local;
                        break;
                    case XsSyntaxKind.ABSTRACT:
                        result |= 1 << 5;
                        break;
                    case XsSyntaxKind.ASYNC:
                        result |= 1 << 18;
                        break;
                    case XsSyntaxKind.CONST:
                        result |= (1 << 14) | (1 << 9);
                        break;
                    case XsSyntaxKind.EXTERN:
                        result |= External;
                        break;
                    case XsSyntaxKind.INITONLY:
                        result |= 1 << 15;
                        break;
                    case XsSyntaxKind.INSTANCE:
                        result |= (1 << 16) | Protected;
                        break;
                    case XsSyntaxKind.NEW:
                        result |= 1 << 6;
                        break;
                    case XsSyntaxKind.OVERRIDE:
                        result |= 1 << 12;
                        break;
                    case XsSyntaxKind.PARTIAL:
                        result |= 1 << 7;
                        break;
                    case XsSyntaxKind.SEALED:
                        result |= 1 << 8;
                        break;
                    case XsSyntaxKind.STATIC:
                        result |= 1 << 9;
                        break;
                    case XsSyntaxKind.UNSAFE:
                        result |= 1 << 10;
                        break;
                    case XsSyntaxKind.VIRTUAL:
                        result |= 1 << 11;
                        break;
                    case XsSyntaxKind.VOLATILE:
                        result |= 1 << 17;
                        break;
                }
            }
            if ((result & VisibilityMask) == 0)
            {
                result |= Public;
            }
            return result;
        }

        /// <summary>
        /// The Modifiers flags of XsParser.ParseVisibilityAndModifiers in the XPP dialect: <see cref="Modifiers"/> plus the XBase++
        /// modifiers DEFERRED, FINAL, FREEZE, INTRODUCE and SYNC (Modifiers.Deferred ... Sync), which only XBase++ nodes carry.
        /// </summary>
        internal static int XppModifiers(IEnumerable<SyntaxToken> tokens)
        {
            int result = Modifiers(tokens);
            foreach (var t in tokens)
            {
                switch (t.Kind())
                {
                    case XsSyntaxKind.DEFERRED:
                        result |= 1 << 20;
                        break;
                    case XsSyntaxKind.FINAL:
                        result |= 1 << 21;
                        break;
                    case XsSyntaxKind.FREEZE:
                        result |= 1 << 22;
                        break;
                    case XsSyntaxKind.INTRODUCE:
                        result |= 1 << 23;
                        break;
                    case XsSyntaxKind.SYNC:
                        result |= 1 << 24;
                        break;
                }
            }
            return result;
        }

        /// <summary>
        /// The Modifiers names of a local function or procedure (XsParser.ParseLocalFuncProc): those of its modifiers with Private
        /// and without Public (_attributes |= Modifiers.Private; _attributes &amp;= ~Modifiers.Export, which is Public).
        /// </summary>
        internal static List<string> LocalFunctionModifierNames(IEnumerable<SyntaxToken> modifiers)
            => ModifierNames((Modifiers(modifiers) | Private) & ~Public);

        internal static List<string> ModifierNames(int flags)
        {
            var names = new List<string>();
            for (int bit = 0; bit < s_modifierNames.Length; bit++)
            {
                if ((flags & (1 << bit)) != 0)
                {
                    names.Add(s_modifierNames[bit]);
                }
            }
            names.Sort(StringComparer.Ordinal);
            return names;
        }

        /// <summary>XSymbol.ModVis: the flag names as Enum.ToString lists them, as Modifiers.ToDisplayString shows them, upper case.</summary>
        internal static string ModVis(IdeEntity e)
        {
            int flags = 0;
            foreach (var name in e.Modifiers)
            {
                flags |= 1 << Array.IndexOf(s_modifierNames, name);
            }
            var display = flags & ~External;
            if (display == 0)
            {
                return "";
            }
            var names = new List<string>();
            for (int bit = 0; bit < s_modifierNames.Length; bit++)
            {
                if ((display & (1 << bit)) != 0)
                {
                    names.Add(s_modifierNames[bit]);
                }
            }
            var result = string.Join(", ", names).Replace(",", " ");
            if ((display & Local) != 0)
            {
                result = result.Replace("Private", "");
            }
            if ((display & ProtectedInternal) != 0)
            {
                result = "PROTECTED INTERNAL";
            }
            return result.ToUpperInvariant().Replace(",", "") + " ";
        }

        // ---- names, types and expressions ----

        internal static string Clean(SyntaxToken token) => Clean(token.Text);

        internal static string Clean(string text) => text.StartsWith("@@", StringComparison.Ordinal) ? text.Substring(2) : text;

        internal static string NullIfEmpty(string text) => string.IsNullOrEmpty(text) ? null : text;

        /// <summary>The token is in the source: not an absent optional token (raw kind 0) and not a missing token of the recovery.</summary>
        internal static bool Present(SyntaxToken token) => token.RawKind != 0 && !token.IsMissing;

        /// <summary>
        /// The type XsParser gives a local without an AS type (XsParser's missing type): OBJECT in Core (and without a dialect), USUAL in
        /// every other dialect.
        /// </summary>
        internal static string MissingLocalType(string dialect)
            => string.IsNullOrEmpty(dialect) || string.Equals(dialect, "Core", StringComparison.OrdinalIgnoreCase) ? "OBJECT" : UsualType;

        internal static bool IsKeyword(XsSyntaxKind kind) => kind > XsSyntaxKind.FIRST_KEYWORD && kind < XsSyntaxKind.LAST_KEYWORD;

        internal static bool IsNameLike(XsSyntaxKind kind) => kind == XsSyntaxKind.ID || IsKeyword(kind);

        internal static string TypeOrUsual(SourceText text, SyntaxNode type)
        {
            var result = type == null ? "" : TypeText(text, type);
            return result.Length == 0 ? UsualType : result;
        }

        /// <summary>
        /// The type text in XsParser's presentation (ParseTypeName/ParseTypeSuffix), built from the TypeSyntax node so that
        /// the whole type is written: ARRAY OF T is ARRAY&lt;T&gt;, T? is Nullable&lt;T&gt;, T PTR has one blank, a rank keeps its
        /// text with trivia, generic arguments are separated by commas without blanks (List&lt;STRING,INT&gt;). Unlike XsParser
        /// it does not stop at the first '&gt;' (Q22), keeps a rank after generic arguments (Q23), reads GLOBAL:: (Q24) and
        /// writes each generic argument as a type (Q33: List&lt;INT?&gt; is List&lt;Nullable&lt;INT&gt;&gt;, XsParser writes List&lt;INT?&gt;).
        /// </summary>
        internal static string TypeText(SourceText text, SyntaxNode type) => TypeNodeText(text, type).Trim();

        private static string TypeNodeText(SourceText text, SyntaxNode type)
        {
            // one level per nested type argument, element type or dot of a qualified name; the stack guard instead of an overflow
            System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack();
            switch (type)
            {
                case null:
                    return "";
                case PredefinedTypeSyntax p:
                    return TokenText(p.Keyword);
                case IdentifierNameSyntax n:
                    return TokenText(n.Identifier);
                case GenericNameSyntax g:
                    {
                        // every argument in the presentation of a type (List<INT?> is List<Nullable<INT>>), the separators without
                        // blanks; XsParser writes the raw token texts of the arguments instead (Q33)
                        var list = g.TypeArgumentList;
                        var sb = new StringBuilder(TokenText(g.Identifier)).Append(TokenText(list.LessThanToken));
                        foreach (var item in list.Arguments.GetWithSeparators())
                        {
                            sb.Append(item.IsToken ? TokenText(item.AsToken()) : TypeNodeText(text, item.AsNode()!).Trim());
                        }
                        return sb.Append(TokenText(list.GreaterThanToken)).ToString();
                    }
                case QualifiedNameSyntax q:
                    {
                        // down the left side in a loop, not a recursion (a dotted name of thousands of parts)
                        var qualified = new Stack<QualifiedNameSyntax>();
                        SyntaxNode left = q;
                        while (left is QualifiedNameSyntax l)
                        {
                            qualified.Push(l);
                            left = l.Left;
                        }
                        var sb = new StringBuilder(TypeNodeText(text, left));
                        while (qualified.Count > 0)
                        {
                            var part = qualified.Pop();
                            sb.Append(TokenText(part.DotToken)).Append(TypeNodeText(text, part.Right));
                        }
                        return sb.ToString();
                    }
                case AliasQualifiedNameSyntax a:
                    return TokenText(a.Alias) + TokenText(a.ColonColonToken) + TypeNodeText(text, a.Name);
                case ArrayOfTypeSyntax a:
                    return "ARRAY<" + TypeNodeText(text, a.ElementType) + ">";
                case ArrayTypeSyntax a:
                    return TypeNodeText(text, a.ElementType) + TokensText(text, a.RankSpecifiers.SelectMany(r => r.DescendantTokens()).Where(t => !t.IsMissing));
                case NullableTypeSyntax n:
                    return "Nullable<" + TypeNodeText(text, n.ElementType) + ">";
                case PointerTypeSyntax p:
                    return TypeNodeText(text, p.ElementType) + " " + TokenText(p.PtrKeyword);
                case TupleTypeSyntax t:
                    {
                        // Q69: XsParser has no tuple type (it takes the first token); the adapter writes the elements as the generic
                        // arguments, separators without blanks, a named element as "name AS type": (INT,STRING), TUPLE(a AS INT,b AS INT)
                        var sb = new StringBuilder(TokenText(t.TupleKeyword)).Append(TokenText(t.OpenParenToken));
                        foreach (var item in t.Elements.GetWithSeparators())
                        {
                            if (item.IsToken)
                            {
                                sb.Append(TokenText(item.AsToken()));
                                continue;
                            }
                            var element = (TupleTypeElementSyntax)item.AsNode()!;
                            if (Present(element.Identifier))
                            {
                                sb.Append(TokenText(element.Identifier)).Append(' ').Append(TokenText(element.AsKeyword)).Append(' ');
                            }
                            sb.Append(TypeNodeText(text, element.Type).Trim());
                        }
                        return sb.Append(TokenText(t.CloseParenToken)).ToString();
                    }
                default:
                    return string.Concat(type.DescendantTokens().Select(TokenText));
            }
        }

        private static string TokenText(SyntaxToken token) => token.IsMissing ? "" : Clean(token);

        /// <summary>
        /// A type parameter of a type or a member as XsParser.ParseTypeParameters writes it: the variance keyword and a blank,
        /// then the name ("IN TIn", "T"). With attribute lists, the source text from the first '[' to the name ("[Foo] T"): XsParser
        /// appends the name to the attribute text without the blank in between ("[Foo]T", Q35), which is not reproduced.
        /// </summary>
        internal static string TypeParameterText(SourceText text, TypeParameterSyntax parameter)
        {
            if (parameter.AttributeLists.Count > 0)
            {
                return TokensText(text, parameter.DescendantTokens());
            }
            var variance = parameter.VarianceKeyword;
            return (Present(variance) ? variance.Text + " " : "") + TokenText(parameter.Identifier);
        }

        /// <summary>
        /// A WHERE clause as XsParser.ParseTypeParameterConstraints writes it: the token texts separated by one blank,
        /// also around the commas ("WHERE T IS CLASS , NEW()"), a type constraint as <see cref="TypeText"/>, NEW() as "NEW()".
        /// Used for types and for members (methods, functions); XsParser keeps a trailing blank in the clauses of a member
        /// ("WHERE T IS CLASS ", Q40), which is not reproduced.
        /// </summary>
        internal static string ConstraintText(SourceText text, TypeParameterConstraintClauseSyntax clause)
        {
            var parts = new List<string> { TokenText(clause.WhereKeyword), TokenText(clause.Name.Identifier), TokenText(clause.IsKeyword) };
            var constraints = clause.Constraints;
            for (int i = 0; i < constraints.Count; i++)
            {
                if (i > 0)
                {
                    parts.Add(TokenText(constraints.GetSeparator(i - 1)));
                }
                switch (constraints[i])
                {
                    case ClassOrStructConstraintSyntax c:
                        parts.Add(TokenText(c.Keyword));
                        break;
                    case ConstructorConstraintSyntax:
                        parts.Add("NEW()");
                        break;
                    case TypeConstraintSyntax t:
                        parts.Add(TypeText(text, t.Type));
                        break;
                }
            }
            return string.Join(" ", parts.Where(p => p.Length > 0));
        }

        /// <summary>
        /// XsParser.TokensAsString(tokens, TRUE): every token with the hidden text in front of it (since the previous token),
        /// '@@' removed, the whole trimmed.
        /// </summary>
        internal static string TokensText(SourceText text, IEnumerable<SyntaxToken> tokens)
        {
            var sb = new StringBuilder();
            foreach (var t in tokens)
            {
                if (t.IsMissing)
                {
                    continue;
                }
                var previous = t.GetPreviousToken();
                int from = previous.RawKind == 0 ? t.FullSpan.Start : Math.Min(previous.Span.End, t.SpanStart);
                sb.Append(text.ToString(TextSpan.FromBounds(from, t.SpanStart))).Append(Clean(t));
            }
            return sb.ToString().Trim();
        }

        /// <summary>
        /// The tokens of an expression on its first line: all of them, or, when it holds a block lambda or a multi-line codeblock
        /// (XSharp.g4 codeblockCode: eos statementBlock), those before the lambda's EOS. XsParser reads declarations line
        /// by line (ParseExpressionAsTokens stops at the EOS), so the expression of VAR f := { =&gt; ... } is "{ =&gt;"; the statements
        /// of the block are lines of their own.
        /// </summary>
        internal static List<SyntaxToken> LineTokens(SyntaxNode expression)
            => expression.DescendantTokens().TakeWhile(t => t.Kind() != XsSyntaxKind.EOS).ToList();

        /// <summary>The text of <see cref="LineTokens"/> (TokensText), null for no expression or an empty text.</summary>
        internal static string LineText(SourceText text, SyntaxNode expression)
            => expression == null ? null : NullIfEmpty(TokensText(text, LineTokens(expression)));

        /// <summary>
        /// <paramref name="last"/>, or, when <paramref name="expression"/> holds a block lambda or multi-line codeblock, the last token
        /// on the expression's first line (the one before the lambda's EOS, see <see cref="LineTokens"/>).
        /// </summary>
        internal static SyntaxToken LastOnLine(SyntaxNode expression, SyntaxToken last)
        {
            var eos = expression == null ? default : expression.DescendantTokens().FirstOrDefault(t => t.Kind() == XsSyntaxKind.EOS);
            return eos.RawKind == 0 ? last : eos.GetPreviousToken();
        }

        // ---- tokens and keywords ----

        /// <summary>
        /// The span XsParser.GetSourceInfo(first, last) gives a parameter or a local: TextRange(first, last) with an inclusive
        /// end column (last token's column + text length - 1), TextInterval(first, last) with the last token's stop offset.
        /// </summary>
        internal static IdeSpan TokenRangeSpan(SourceText text, SyntaxToken first, SyntaxToken last)
        {
            var s = text.Lines.GetLinePosition(first.SpanStart);
            var e = text.Lines.GetLinePosition(last.SpanStart);
            return new IdeSpan
            {
                StartLine = s.Line,
                StartColumn = s.Character,
                EndLine = e.Line,
                EndColumn = Math.Max(e.Character + last.Span.Length - 1, 0),
                Start = first.SpanStart,
                Stop = last.Span.End - 1,
            };
        }

        /// <summary>A token as XsParser reports it (BlockTokens, blocks): lexer symbolic name, start offset, 0-based line.</summary>
        internal static IdeToken IdeTokenOf(SourceText text, SyntaxToken token) => IdeTokenOf(text, token.RawKind, token.SpanStart);

        internal static IdeToken IdeTokenOf(SourceText text, int type, int start) => new IdeToken
        {
            Type = XSharpLexer.DefaultVocabulary.GetSymbolicName(type),
            Start = start,
            Line = text.Lines.GetLinePosition(start).Line,
        };

        // XTokenType (XSharpCodeModelXs Formatting\XTokenType.prg) member names that do not follow the general rule
        private static readonly Dictionary<string, string> s_xTokenTypeNames = new Dictionary<string, string>(StringComparer.Ordinal)
        {
            ["STACKALLOC"] = "StackAlloc",
            ["ENDSCAN"] = "EndScan",
            ["ENDFOR"] = "EndFor",
            ["ENDFUNC"] = "EndFunc",
            ["ENDPROC"] = "EndProc",
            ["ENDTRY"] = "EndTry",
            ["ENDWITH"] = "EndWith",
            ["PP_PRAGMA"] = "PP_Pragma",
        };

        /// <summary>
        /// The XTokenType member name of a lexer token type (the enum mirrors XSharpLexer): the lexer name with only its first
        /// letter in upper case ("ELSEIF" → "Elseif"), "PP_" + lower case for preprocessor tokens ("PP_IFDEF" → "PP_ifdef"),
        /// with the exceptions of <see cref="s_xTokenTypeNames"/>.
        /// </summary>
        internal static string XTokenTypeName(int type)
        {
            var name = XSharpLexer.DefaultVocabulary.GetSymbolicName(type);
            if (string.IsNullOrEmpty(name))
            {
                return type.ToString(System.Globalization.CultureInfo.InvariantCulture);
            }
            if (s_xTokenTypeNames.TryGetValue(name, out var special))
            {
                return special;
            }
            if (name.StartsWith("PP_", StringComparison.Ordinal))
            {
                return "PP_" + name.Substring(3).ToLowerInvariant();
            }
            return name.Substring(0, 1) + name.Substring(1).ToLowerInvariant();
        }

        /// <summary>
        /// The block keyword name as the IDE dump writes an XKeyword: Kw1, or Kw1 + " " + Kw2. As in the XKeyword constructor
        /// a second keyword VAR is dropped. <paramref name="second"/> 0: a single keyword.
        /// </summary>
        internal static string KeywordName(int first, int second)
        {
            if (second == 0 || second == (int)XsSyntaxKind.VAR)
            {
                return XTokenTypeName(first);
            }
            return XTokenTypeName(first) + " " + XTokenTypeName(second);
        }

        /// <summary>
        /// XsParser.IsId for the Core and VO dialects: ID or one of the soft keywords of IsKeywordXs. (IsKeywordXpp and
        /// IsKeywordFox only apply to the XBase++ and FoxPro dialects, which <see cref="IdeOptions"/> does not support.)
        /// </summary>
        internal static bool IsXsParserId(int type)
        {
            switch ((XsSyntaxKind)type)
            {
                case XsSyntaxKind.ID:
                case XsSyntaxKind.AUTO:
                case XsSyntaxKind.CHAR:
                case XsSyntaxKind.CONST:
                case XsSyntaxKind.DEFAULT:
                case XsSyntaxKind.GET:
                case XsSyntaxKind.IMPLEMENTS:
                case XsSyntaxKind.NEW:
                case XsSyntaxKind.OUT:
                case XsSyntaxKind.REF:
                case XsSyntaxKind.SET:
                case XsSyntaxKind.VALUE:
                case XsSyntaxKind.VIRTUAL:
                case XsSyntaxKind.INTERNAL:
                case XsSyntaxKind.ADD:
                case XsSyntaxKind.ARGLIST:
                case XsSyntaxKind.ASCENDING:
                case XsSyntaxKind.ASTYPE:
                case XsSyntaxKind.ASYNC:
                case XsSyntaxKind.AWAIT:
                case XsSyntaxKind.BY:
                case XsSyntaxKind.CHECKED:
                case XsSyntaxKind.DESCENDING:
                case XsSyntaxKind.DYNAMIC:
                case XsSyntaxKind.EQUALS:
                case XsSyntaxKind.EXTERN:
                case XsSyntaxKind.FIXED:
                case XsSyntaxKind.FROM:
                case XsSyntaxKind.GROUP:
                case XsSyntaxKind.INTO:
                case XsSyntaxKind.JOIN:
                case XsSyntaxKind.LET:
                case XsSyntaxKind.NAMEOF:
                case XsSyntaxKind.OF:
                case XsSyntaxKind.ON:
                case XsSyntaxKind.ORDERBY:
                case XsSyntaxKind.OVERRIDE:
                case XsSyntaxKind.PARAMS:
                case XsSyntaxKind.REMOVE:
                case XsSyntaxKind.SELECT:
                case XsSyntaxKind.UNCHECKED:
                case XsSyntaxKind.VAR:
                case XsSyntaxKind.VOLATILE:
                case XsSyntaxKind.WHERE:
                case XsSyntaxKind.CURRENCY:
                case XsSyntaxKind.DECIMAL:
                case XsSyntaxKind.DATETIME:
                case XsSyntaxKind.DELEGATE:
                case XsSyntaxKind.ENUM:
                case XsSyntaxKind.GLOBAL:
                case XsSyntaxKind.INHERIT:
                case XsSyntaxKind.STRUCTURE:
                case XsSyntaxKind.ALIGN:
                case XsSyntaxKind.CALLBACK:
                case XsSyntaxKind.CLIPPER:
                case XsSyntaxKind.DIM:
                case XsSyntaxKind.DOWNTO:
                case XsSyntaxKind.DLLEXPORT:
                case XsSyntaxKind.FASTCALL:
                case XsSyntaxKind.IN:
                case XsSyntaxKind.INIT1:
                case XsSyntaxKind.INIT2:
                case XsSyntaxKind.INIT3:
                case XsSyntaxKind.INSTANCE:
                case XsSyntaxKind.PASCAL:
                case XsSyntaxKind.SEQUENCE:
                case XsSyntaxKind.STEP:
                case XsSyntaxKind.STRICT:
                case XsSyntaxKind.TO:
                case XsSyntaxKind.THISCALL:
                case XsSyntaxKind.UPTO:
                case XsSyntaxKind.USING:
                case XsSyntaxKind.TUPLE:
                case XsSyntaxKind.WINCALL:
                    return true;
                default:
                    return false;
            }
        }
    }
}
