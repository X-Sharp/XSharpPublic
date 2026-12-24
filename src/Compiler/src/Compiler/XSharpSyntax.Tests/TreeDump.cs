//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Linq;
using System.Text;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.InternalSyntax;
using Xunit;
using G = XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Tests
{
    /// <summary>Text dumps of red trees for golden asserts.</summary>
    internal static class TreeDump
    {
        /// <summary>
        /// One node per line, indented by depth: <c>Kind[start..end)</c> for nodes and
        /// <c>Kind[start..end) "text"</c> for tokens (spans without trivia).
        /// </summary>
        public static string Dump(SyntaxNode node)
        {
            var sb = new StringBuilder();
            Dump(node, 0, sb);
            return sb.ToString();
        }

        private static void Dump(SyntaxNodeOrToken item, int depth, StringBuilder sb)
        {
            sb.Append(' ', depth * 2);
            var span = item.Span;
            if (item.IsToken)
            {
                var token = item.AsToken();
                sb.Append($"{token.Kind()}[{span.Start}..{span.End}) \"{Escape(token.Text)}\"").Append('\n');
                return;
            }
            var node = item.AsNode()!;
            sb.Append($"{(XsSyntaxKind)node.RawKind}[{span.Start}..{span.End})").Append('\n');
            foreach (var child in node.ChildNodesAndTokens())
            {
                Dump(child, depth + 1, sb);
            }
        }

        private static string Escape(string text) => text.Replace("\r", "\\r").Replace("\n", "\\n");

        /// <summary>
        /// Complete green structure of a tree: one line per node, token and trivia, with kind, full width, token text,
        /// missing flag and trivia text. Two trees with equal <see cref="Full"/> dumps are structurally identical.
        /// </summary>
        public static string Full(SyntaxNode node)
        {
            var sb = new StringBuilder();
            Full(node.Green, 0, sb);
            return sb.ToString();
        }

        private static void Full(GreenNode? node, int depth, StringBuilder sb)
        {
            if (node == null)
            {
                return;
            }
            sb.Append(' ', depth * 2);
            if (node is XsGreenToken token)
            {
                sb.Append($"{token.Kind}{(token.IsMissing ? " missing" : "")} \"{Escape(token.Text)}\"").Append('\n');
                FullTrivia("L", token.LeadingTrivia, depth + 1, sb);
                FullTrivia("T", token.TrailingTrivia, depth + 1, sb);
                return;
            }
            sb.Append(node.IsList ? "List" : ((XsSyntaxKind)node.RawKind).ToString()).Append(' ').Append(node.FullWidth).Append('\n');
            for (int i = 0; i < node.SlotCount; i++)
            {
                Full(node.GetSlot(i), depth + 1, sb);
            }
        }

        private static void FullTrivia(string side, GreenNode? trivia, int depth, StringBuilder sb)
        {
            if (trivia == null)
            {
                return;
            }
            if (trivia.IsList)
            {
                for (int i = 0; i < trivia.SlotCount; i++)
                {
                    FullTrivia(side, trivia.GetSlot(i), depth, sb);
                }
                return;
            }
            sb.Append(' ', depth * 2).Append($"{side}:{(XsSyntaxKind)trivia.RawKind} \"{Escape(trivia.ToFullString())}\"").Append('\n');
        }

        /// <summary>
        /// Compact shape of an expression, for example <c>Binary(+)[Literal, Binary(*)[Literal, Literal]]</c>.
        /// </summary>
        public static string Shape(SyntaxNode? node)
        {
            switch (node)
            {
                case null:
                    return "null";
                case LiteralExpressionSyntax:
                    return "Literal";
                case ParserLiteralExpressionSyntax pl:
                    return $"ParserLiteral({pl.Tokens.Count})";
                case NameExpressionSyntax:
                    return "Name";
                case BinaryExpressionSyntax b:
                    return $"Binary({b.OperatorToken.Text})[{Shape(b.Left)}, {Shape(b.Right)}]";
                case UnaryExpressionSyntax u:
                    return $"Unary({u.OperatorToken.Text})[{Shape(u.Operand)}]";
                case PostfixUnaryExpressionSyntax p:
                    return $"Postfix({p.OperatorToken.Text})[{Shape(p.Operand)}]";
                case AssignmentExpressionSyntax a:
                    return $"Assignment[{Shape(a.Left)}, {Shape(a.Right)}]";
                case InvocationExpressionSyntax i:
                    return $"Invocation[{Shape(i.Expression)}, Args({i.Arguments.Count})]";
                case MemberAccessExpressionSyntax m:
                    return $"MemberAccess({m.OperatorToken.Text})[{Shape(m.Expression)}, {Shape(m.Name)}]";
                case ElementAccessExpressionSyntax e:
                    return $"ElementAccess[{Shape(e.Expression)}, Args({e.Arguments.Count})]";
                case ConditionalAccessExpressionSyntax c:
                    return $"CondAccess[{Shape(c.Expression)}, {Shape(c.WhenNotNull)}]";
                case MemberBindingExpressionSyntax b:
                    return $"Bind({b.OperatorToken.Text})[{Shape(b.Name)}]";
                case ElementBindingExpressionSyntax b:
                    return $"BindElement[Args({b.Arguments.Count})]";
                case ParenthesizedExpressionSyntax p:
                    return $"Paren[{string.Join(", ", p.Expressions.Select(Shape))}]";
                case TupleExpressionSyntax t:
                    return $"Tuple{t.OpenBraceToken.Text}" + string.Join(", ", t.Arguments.Select(Shape)) + (t.CloseBraceToken.IsMissing ? "?" : t.CloseBraceToken.Text);
                case DeclarationExpressionSyntax d:
                    return $"Declaration({string.Join(" ", d.Keywords.Select(k => k.Text.ToUpperInvariant()))})[{string.Join(", ", d.Variables.Select(Shape))}]";
                case TupleTypeSyntax t:
                    return (t.TupleKeyword.Kind() != XsSyntaxKind.None ? "TupleType" : "") + t.OpenParenToken.Text + string.Join(", ", t.Elements.Select(Shape))
                        + (t.CloseParenToken.IsMissing ? "?" : t.CloseParenToken.Text);
                case TupleTypeElementSyntax e:
                    return (e.Identifier.Kind() != XsSyntaxKind.None ? e.Identifier.Text + " AS " : "") + Shape(e.Type);
                case CodeblockExpressionSyntax c:
                    return $"Codeblock[Params({c.Parameters.Count}){(c.ArrowToken.Kind() == XsSyntaxKind.None ? "" : " =>")}{string.Concat(c.Expressions.Select(x => ", " + Shape(x)))}"
                        + (c.Block != null ? ", " + BlockShape(c.Block, c.CloseBraceToken) : "") + "]";
                case LambdaExpressionSyntax l:
                    return $"Lambda[Params({l.Parameters.Count}), "
                        + (l.Block != null ? BlockShape(l.Block, l.CloseBraceToken) : l.Expressions.Count == 0 ? "null" : string.Join(", ", l.Expressions.Select(Shape))) + "]";
                case AnonymousMethodExpressionSyntax a:
                    return $"AnonymousMethod[Params({a.Parameters.Count}), "
                        + (a.Block != null ? BlockShape(a.Block, a.CloseBraceToken) : a.Expressions.Count == 0 ? "null" : string.Join(", ", a.Expressions.Select(Shape))) + "]";
                case OmittedExpressionSyntax or OmittedTypeArgumentSyntax:
                    return "Omitted";
                case AwaitExpressionSyntax a:
                    return $"Await[{Shape(a.Expression)}]";
                case QueryExpressionSyntax q:
                    return $"Query[{Shape(q.FromClause)}, {Shape(q.Body)}]";
                case FromClauseSyntax f:
                    return $"From({TokenText(f.Identifier)}" + (f.Type != null ? " AS " + Shape(f.Type) : "") + $" IN {Shape(f.Expression)})";
                case QueryBodySyntax b:
                    return string.Join(", ", b.Clauses.Select(Shape).Append(Shape(b.SelectOrGroup)).Concat(b.Continuation != null ? new[] { Shape(b.Continuation) } : new string[0]));
                case LetClauseSyntax l:
                    return $"Let({TokenText(l.Identifier)} {TokenText(l.AssignToken)} {Shape(l.Expression)})";
                case WhereClauseSyntax w:
                    return $"Where({Shape(w.Condition)})";
                case JoinClauseSyntax j:
                    return $"Join({TokenText(j.Identifier)}" + (j.Type != null ? " AS " + Shape(j.Type) : "")
                        + $" IN {Shape(j.InExpression)} ON {Shape(j.LeftExpression)} EQUALS {Shape(j.RightExpression)}"
                        + (j.IntoKeyword.Kind() != XsSyntaxKind.None ? " INTO " + TokenText(j.IntoIdentifier) : "") + ")";
                case OrderByClauseSyntax o:
                    return $"OrderBy({string.Join(", ", o.Orderings.Select(Shape))})";
                case OrderingSyntax o:
                    return Shape(o.Expression) + (o.AscendingOrDescendingKeyword.Kind() != XsSyntaxKind.None ? " " + o.AscendingOrDescendingKeyword.Text.ToUpperInvariant() : "");
                case SelectClauseSyntax s:
                    return (s.SelectKeyword.IsMissing ? "Select?(" : "Select(") + Shape(s.Expression) + ")";
                case GroupClauseSyntax g:
                    return $"Group({Shape(g.GroupExpression)} BY {Shape(g.ByExpression)})";
                case QueryContinuationSyntax c:
                    return $"Into({TokenText(c.Identifier)}: {Shape(c.Body)})";
                case LiteralArrayExpressionSyntax a:
                    return (a.ElementType != null ? $"Array<{Shape(a.ElementType)}>" : "Array") + $"({a.Elements.Count})";
                case StackAllocExpressionSyntax s:
                    return $"StackAlloc[{Shape(s.Expression)}]";
                case FoxCastExpressionSyntax f:
                    return $"FoxCast[{Shape(f.Expression)} AS {(f.Target != null ? "(" + Shape(f.Target) + ")" : TokenText(f.TypeToken))}"
                        + (f.TypeWidth != null ? ", " + Shape(f.TypeWidth) : "") + (f.Decimals != null ? ", " + Shape(f.Decimals) : "")
                        + (f.NotKeyword.Kind() != XsSyntaxKind.None ? " NOT" : "") + (f.NullKeyword.Kind() != XsSyntaxKind.None ? " NULL" : "") + "]";
                case CastExpressionSyntax c:
                    return $"Cast[{Shape(c.Type)}, {Shape(c.Expression)}]";
                case ObjectCreationExpressionSyntax o:
                    return $"ObjectCreation[{Shape(o.Type)}, Args({o.Arguments.Count})" + (o.Initializer != null ? ", " + Shape(o.Initializer) : "") + "]";
                case ObjectInitializerExpressionSyntax o:
                    return "Object{" + string.Join(", ", o.Members.Select(Shape)) + "}" + (o.CloseBraceToken.IsMissing ? "?" : "");
                case CollectionInitializerExpressionSyntax c:
                    return "Collection{" + string.Join(", ", c.Elements.Select(Shape)) + "}" + (c.CloseBraceToken.IsMissing ? "?" : "");
                case MemberInitializerSyntax m:
                    return (m.Name.Identifier.IsMissing ? "?" : m.Name.Identifier.Text) + " " + (m.AssignToken.IsMissing ? "?" : m.AssignToken.Text) + " " + Shape(m.Value);
                case AnonymousObjectCreationExpressionSyntax a:
                    return "Anonymous{" + string.Join(", ", a.Members.Select(Shape)) + "}" + (a.CloseBraceToken.IsMissing ? "?" : "");
                case AnonymousMemberSyntax m:
                    return (m.Name != null ? (m.Name.Identifier.IsMissing ? "?" : m.Name.Identifier.Text) + " " + m.AssignToken.Text + " " : "") + Shape(m.Expression);
                case PredefinedTypeSyntax p:
                    return p.Keyword.Text;
                case IdentifierNameSyntax n:
                    return $"Id({n.Identifier.Text})";
                case GenericNameSyntax g:
                    return $"Generic({g.Identifier.Text})<{string.Join(", ", g.TypeArgumentList.Arguments.Select(Shape))}>";
                case QualifiedNameSyntax q:
                    return $"Qualified({Shape(q.Left)}.{Shape(q.Right)})";
                case AliasQualifiedNameSyntax a:
                    return $"AliasQualified({a.Alias.Text}::{Shape(a.Name)})";
                case ArrayOfTypeSyntax a:
                    return $"ArrayOf({Shape(a.ElementType)})";
                case ArrayTypeSyntax a:
                    // a VO bracketed-string rank ("[,]", OpenBracketToken BRACKETED_STRING_CONST) has its commas in the token text
                    return $"ArrayType({Shape(a.ElementType)}){string.Concat(a.RankSpecifiers.Select(r => "[" + new string(',', r.Commas.Count + r.OpenBracketToken.Text.Count(c => c == ',')) + "]"))}";
                case NullableTypeSyntax n:
                    return $"Nullable({Shape(n.ElementType)})";
                case PointerTypeSyntax p:
                    return $"Pointer({Shape(p.ElementType)})";
                case AttributeListSyntax l when l.OpenBracketToken.Kind() == XsSyntaxKind.BRACKETED_STRING_CONST:
                    return "String" + l.OpenBracketToken.Text;      // VO attributeBlock String=BRACKETED_STRING_CONST: one token
                case AttributeListSyntax l:
                    var target = l.Target == null ? "" : l.Target.Identifier.Text + ": ";
                    return "[" + target + string.Join(", ", l.Attributes.Select(Shape)) + "]";
                case AttributeSyntax a:
                    return a.Name.ToString() + (a.ArgumentList == null ? "" : "(" + a.ArgumentList.Arguments.Count + ")");
                case ExplicitInterfaceSpecifierSyntax e:
                    return $"{Shape(e.Name)}.";
                case ArrowExpressionClauseSyntax a:
                    return $"Arrow[{Shape(a.Expression)}]";
                case AccessorDeclarationSyntax a:
                    return $"{a.Keyword.Text}[{string.Join(", ", a.Expressions.Select(Shape))}]" + (a.ExpressionBody != null ? " " + Shape(a.ExpressionBody) : "")
                        + (a.Body != null ? $" Body({a.Body.Statements.Count})" : "") + (a.End != null ? " End" : "");
                case BracketedParameterListSyntax b:
                    return $"{b.OpenBracketToken.Text}Params({b.Parameters.Count}){b.CloseBracketToken.Text}";
                case DefineDeclarationSyntax d:
                    return $"{Keywords(d.Modifiers)}DEFINE {d.Identifier.Text} {d.AssignToken.Text} {Shape(d.Value)}" + (d.Type != null ? " AS " + Shape(d.Type) : "");
                case GlobalDeclarationSyntax g:
                    return Keywords(g.Modifiers) + (g.GlobalKeyword.Kind() != XsSyntaxKind.None ? "GLOBAL " : "")
                        + (g.ConstKeyword.Kind() != XsSyntaxKind.None ? "CONST " : "") + string.Join(", ", g.Declarators.Select(Shape));
                case VariableDeclaratorSyntax v:
                    return Keywords(v.Modifiers) + v.Identifier.Text + (v.OpenBracketToken.Kind() != XsSyntaxKind.None ? $"[{v.Dimensions.Count}]" : "")
                        + (v.Initializer != null ? " := " + Shape(v.Initializer) : "") + (v.Type != null ? " AS " + Shape(v.Type) : "");
                case DllDeclarationSyntax d:
                    return $"{Keywords(d.Modifiers)}_DLL {d.Keyword.Text.ToUpperInvariant()} {d.Identifier.Text}"
                        + (d.ParameterList != null ? $"({d.ParameterList.Parameters.Count})" : "")
                        + (d.ReturnType != null ? " AS " + Shape(d.ReturnType) : "")
                        + (d.CallingConvention.Kind() != XsSyntaxKind.None ? " " + d.CallingConvention.Text.ToUpperInvariant() : "")
                        + (d.ColonToken.IsMissing ? "?" : ":") + Shape(d.Target);
                case DllTargetSyntax t:
                    return string.Join(" ", new[]
                    {
                        Part("Dll", t.DllName), Part("Ext", t.Extension), Part("Ordinal", t.Ordinal), Part("Entry", t.EntryDot.IsMissing ? t.EntryDot : t.EntryPoint),
                        Part("Addr", t.AddressToken, withValue: false), Part("Number", t.Number), Part("Hint", t.HintNumber), Part("CharSet", t.CharSet),
                    }.Where(p => p.Length > 0));
                case FunctionDeclarationSyntax f when f.InitExitPrefix.Kind() != XsSyntaxKind.None || f.InitExitClause.Kind() != XsSyntaxKind.None
                        || f.ExportKeyword.Kind() != XsSyntaxKind.None || f.DllExportKeyword.Kind() != XsSyntaxKind.None:
                    // a plain function keeps the bare kind name (many tests compare it); INIT/EXIT and the VO dummy clauses add their tokens
                    return ((XsSyntaxKind)f.RawKind) + "[" + string.Join(" ", new[]
                    {
                        f.InitExitPrefix.Kind() != XsSyntaxKind.None ? "prefix=" + f.InitExitPrefix.Kind() : "",
                        f.InitExitClause.Kind() != XsSyntaxKind.None ? "clause=" + f.InitExitClause.Kind() : "",
                        DummyClauses(f.ExportKeyword, f.LocalKeyword, f.DllExportKeyword, f.DllExportName),
                    }.Where(p => p.Length > 0)) + "]";
                case MethodDeclarationSyntax m when m.ExportKeyword.Kind() != XsSyntaxKind.None || m.DllExportKeyword.Kind() != XsSyntaxKind.None:
                    // The VO dummy clauses behind the CLASS clause
                    return ((XsSyntaxKind)m.RawKind) + "[" + (m.ClassKeyword.Kind() != XsSyntaxKind.None ? "CLASS " + m.ClassName.Text + " " : "")
                        + DummyClauses(m.ExportKeyword, m.LocalKeyword, m.DllExportKeyword, m.DllExportName) + "]";
                case ExpressionStatementSyntax e when e.Expressions.Count > 1:
                    // A comma list (a single expression keeps the bare kind name)
                    return "ExpressionStatement[" + string.Join(", ", e.Expressions.Select(Shape)) + "]";
                case FileWideVariableDeclarationSyntax w:
                    return w.Keyword.Text.ToUpperInvariant() + " " + string.Join(", ", w.Variables.Select(Shape))
                        + (w.InKeyword.Kind() != XsSyntaxKind.None ? " IN " + (w.Alias.IsMissing ? "?" : w.Alias.Text) : "");
                case MemvarDeclaratorSyntax m:
                    return (m.AmpToken.Kind() != XsSyntaxKind.None ? "&" : "") + (m.Identifier.IsMissing ? "?" : m.Identifier.Text)
                        + (m.OpenBracketToken.Kind() != XsSyntaxKind.None ? $"[{m.Dimensions.Count}]" : "")
                        + (m.Initializer != null ? " " + m.AssignToken.Text + " " + Shape(m.Initializer) : "");
                case MemvarDeclarationStatementSyntax m:
                    return m.Keyword.Text.ToUpperInvariant() + " " + string.Join(", ", m.Variables.Select(Shape));
                case FieldStatementSyntax f:
                    return "FIELD " + string.Join(", ", f.Fields.Select(n => n.Identifier.IsMissing ? "?" : n.Identifier.Text))
                        + (f.InKeyword.Kind() != XsSyntaxKind.None ? " IN " + (f.Alias == null || f.Alias.Identifier.IsMissing ? "?" : f.Alias.Identifier.Text) : "");
                case VoStructDeclarationSyntax s:
                    return $"{Keywords(s.Modifiers)}{s.Keyword.Text.ToUpperInvariant()} " + (s.NamespacePrefix != null ? s.NamespacePrefix + "." : "") + s.Identifier.Text
                        + (s.AlignKeyword.Kind() != XsSyntaxKind.None ? " ALIGN " + (s.Alignment.IsMissing ? "?" : s.Alignment.Text) : "")
                        + " [" + string.Join("; ", s.Members.Select(Shape)) + "]" + (s.End != null ? " END" : "");
                case JumpStatementSyntax j:
                    return ((XsSyntaxKind)j.RawKind) + (j.Expression != null ? $"[{Shape(j.Expression)}]" : "");
                case ThrowStatementSyntax t:
                    return "ThrowStatement" + (t.Expression != null ? $"[{Shape(t.Expression)}]" : "");
                case NopStatementSyntax n:
                    return "NopStatement" + (n.OpenParenToken.Kind() != XsSyntaxKind.None ? "()" : "");
                case YieldStatementSyntax y:
                    return ((XsSyntaxKind)y.RawKind) + "["
                        + (y.RawKind == (int)XsSyntaxKind.YieldBreakStatement ? y.BreakKeyword.Text.ToUpperInvariant()
                            : y.VoidKeyword.Kind() != XsSyntaxKind.None ? "VOID" : y.Expression != null ? Shape(y.Expression) : "") + "]";
                case QoutStatementSyntax q:
                    return q.QuestionToken.Text + "[" + string.Join(", ", q.Expressions.Select(Shape)) + "]";
                case TryStatementSyntax t:
                    return $"Try({t.Block.Statements.Count})" + string.Concat(t.Catches.Select(c => " " + Shape(c)))
                        + (t.Finally != null ? " " + Shape(t.Finally) : "") + " " + EndShape(t.End);
                case CatchClauseSyntax c:
                    return "Catch" + (c.ToKeyword.Kind() != XsSyntaxKind.None ? " TO" : "")
                        + (c.Identifier.Kind() != XsSyntaxKind.None ? " " + (c.Identifier.IsMissing ? "?" : c.Identifier.Text) : "")
                        + (c.Type != null ? " AS " + Shape(c.Type) : "") + (c.Filter != null ? " WHEN " + Shape(c.Filter) : "")
                        + $"({c.Block.Statements.Count})";
                case FinallyClauseSyntax f:
                    return $"Finally({f.Block.Statements.Count})";
                case SequenceStatementSyntax s:
                    return $"Sequence({s.Block.Statements.Count})" + (s.Recover != null ? " " + Shape(s.Recover) : "")
                        + (s.Finally != null ? " " + Shape(s.Finally) : "") + " " + EndShape(s.End);
                case RecoverClauseSyntax r:
                    return "Recover" + (r.UsingKeyword.Kind() != XsSyntaxKind.None ? " USING " + (r.Identifier.IsMissing ? "?" : r.Identifier.Text) : "")
                        + $"({r.Block.Statements.Count})";
                case RepeatStatementSyntax r:
                    return $"Repeat({r.Block.Statements.Count}) " + (r.UntilKeyword.IsMissing ? "UNTIL? " : "UNTIL ") + Shape(r.Condition);
                case SwitchStatementSyntax s:
                    return (s.BeginKeyword.Kind() != XsSyntaxKind.None ? s.BeginKeyword.Text.ToUpperInvariant() + " " : "") + "SWITCH " + Shape(s.Expression)
                        + string.Concat(s.Sections.Select(c => " " + Shape(c))) + " " + EndShape(s.End);
                case SwitchSectionSyntax c:
                    return (c.Kind() == XsSyntaxKind.OtherwiseSwitchSection ? "Otherwise"
                            : c.Kind() == XsSyntaxKind.TypeCaseSwitchSection ? "Case " + (c.Identifier.IsMissing ? "?" : c.Identifier.Text) + " AS " + Shape(c.Type)
                            : "Case " + Shape(c.Value))
                        + (c.Filter != null ? " WHEN " + Shape(c.Filter) : "") + $"({c.Block.Statements.Count})";
                case BlockStatementSyntax b:
                    return ((XsSyntaxKind)b.RawKind) + (b.AwaitKeyword.Kind() != XsSyntaxKind.None ? " AWAIT" : "")
                        + (b.Expression != null ? "[" + Shape(b.Expression) + "]" : "") + (b.Declaration != null ? "[" + Shape(b.Declaration) + "]" : "")
                        + $"({b.Block.Statements.Count}) " + EndShape(b.End);
                case VariableDeclarationSyntax d:
                    return (d.LocalKeyword.Kind() != XsSyntaxKind.None ? (d.LocalKeyword.IsMissing ? "LOCAL? " : "LOCAL ") : "")
                        + (d.VarKeyword.Kind() != XsSyntaxKind.None ? d.VarKeyword.Text.ToUpperInvariant() + " " : "")
                        + string.Join(", ", d.Declarators.Select(Shape)) + (d.Type != null ? " AS " + Shape(d.Type) : "");
                case WithStatementSyntax w:
                    return "With[" + Shape(w.Expression) + "]" + (w.Type != null ? " AS " + Shape(w.Type) : "") + $"({w.Block.Statements.Count}) " + EndShape(w.End);
                case ImplicitMemberAccessExpressionSyntax m:
                    return $"ImplicitMember({m.OperatorToken.Text})[{Shape(m.Name)}]";
                case IsPatternExpressionSyntax p:
                    return $"Is[{Shape(p.Expression)}, " + (p.NotKeyword.Kind() != XsSyntaxKind.None ? "NOT " : "")
                        + (p.NullKeyword.Kind() != XsSyntaxKind.None ? "NULL" : Shape(p.Type))
                        + (p.VarKeyword.Kind() != XsSyntaxKind.None ? " VAR " + (p.Designation.IsMissing ? "?" : p.Designation.Text) : "") + "]";
                case AsTypeExpressionSyntax a:
                    return $"AsType[{Shape(a.Expression)}, {Shape(a.Type)}]";
                case ArgumentSyntax a:
                    {
                        var prefix = a.MKeyword.Kind() != XsSyntaxKind.None ? a.MKeyword.Text + a.MDotToken.Text : "";
                        var inner = a.VarKeyword.Kind() != XsSyntaxKind.None ? "Var " + prefix + (a.Identifier.IsMissing ? "?" : a.Identifier.Text)
                            : a.AsKeyword.Kind() != XsSyntaxKind.None ? prefix + a.Identifier.Text + " As " + Shape(a.Type)
                            : a.Expression is LiteralExpressionSyntax { Token.RawKind: (int)XsSyntaxKind.NULL } ? "Null"
                            : a.Expression != null ? Shape(a.Expression) : "Empty";
                        return a.RefKindKeyword.Kind() switch
                        {
                            XsSyntaxKind.OUT => $"Out({inner})",
                            XsSyntaxKind.REF => $"Ref({inner})",
                            _ => inner,
                        };
                    }
                case ForStatementSyntax f:
                    return "FOR " + (f.LocalKeyword.Kind() != XsSyntaxKind.None ? "LOCAL " : "")
                        + (f.VarKeyword.Kind() != XsSyntaxKind.None ? f.VarKeyword.Text.ToUpperInvariant() + " " : "")
                        + Shape(f.Variable) + " " + (f.AssignToken.IsMissing ? "?" : f.AssignToken.Text) + " " + Shape(f.InitialValue)
                        + (f.Type != null ? " AS " + Shape(f.Type) : "") + " " + (f.ToKeyword.IsMissing ? "?" : f.ToKeyword.Text.ToUpperInvariant()) + " " + Shape(f.FinalValue)
                        + (f.StepValue != null ? " STEP " + Shape(f.StepValue) : "") + $"({f.Statements.Statements.Count}) " + EndShape(f.End);
                case ForeachStatementSyntax f:
                    return (f.ForeachKeyword.Kind() != XsSyntaxKind.None ? "FOREACH " : "FOR EACH ") + (f.AwaitKeyword.Kind() != XsSyntaxKind.None ? "AWAIT " : "")
                        + (f.VarKeyword.Kind() != XsSyntaxKind.None ? f.VarKeyword.Text.ToUpperInvariant() + " " : "")
                        + (f.Identifier.IsMissing ? "?" : f.Identifier.Text) + (f.Type != null ? " AS " + Shape(f.Type) : "")
                        + (f.InKeyword.IsMissing ? " ? " : " IN ") + Shape(f.Container) + $"({f.Statements.Statements.Count}) " + EndShape(f.End);
                case LocalDeclarationStatementSyntax l:
                    return (l.UsingKeyword.Kind() != XsSyntaxKind.None ? "USING " : "") + Keywords(l.Keywords) + string.Join(", ", l.Declarators.Select(Shape));
                case LocalFunctionStatementSyntax f:
                    return Keywords(f.Modifiers) + "LOCAL " + f.Keyword.Text.ToUpperInvariant() + " " + (f.Identifier.IsMissing ? "?" : f.Identifier.Text)
                        + (f.TypeParameterList != null ? "<" + f.TypeParameterList.Parameters.Count + ">" : "")
                        + (f.ParameterList != null ? $"({f.ParameterList.Parameters.Count})" : "")
                        + (f.ReturnType != null ? " AS " + Shape(f.ReturnType) : "")
                        + (f.ConstraintClauses.Count > 0 ? $" WHERE({f.ConstraintClauses.Count})" : "")
                        + (f.CallingConvention.Kind() != XsSyntaxKind.None ? " " + f.CallingConvention.Text.ToUpperInvariant() : "")
                        + (f.ExpressionBody != null ? " " + Shape(f.ExpressionBody) : "")
                        + $" Body({f.Body.Statements.Count}) " + EndShape(f.End);
                case VoStructMemberDeclarationSyntax m:
                    return (m.MemberKeyword.IsMissing ? "?" : "MEMBER") + (m.DimKeyword.Kind() != XsSyntaxKind.None ? " DIM" : "")
                        + (m.Identifier.Kind() != XsSyntaxKind.None ? " " + (m.Identifier.IsMissing ? "?" : m.Identifier.Text) : "")
                        + (m.OpenBracketToken.Kind() != XsSyntaxKind.None ? $"[{(m.OpenBracketToken.IsMissing ? "?" : m.Dimensions.Count.ToString(System.Globalization.CultureInfo.InvariantCulture))}]" : "")
                        + (m.Type != null ? " " + m.AsKeyword.Text.ToUpperInvariant() + " " + Shape(m.Type) : "");
                default:
                    return ((XsSyntaxKind)node.RawKind).ToString();
            }
        }

        /// <summary>The text of a token, "?" when it is missing.</summary>
        private static string TokenText(SyntaxToken token) => token.IsMissing ? "?" : token.Text;

        /// <summary>"name=text" for a token that is present, "name=?" for a missing one, "" for none (a DllTarget part).</summary>
        private static string Part(string name, SyntaxToken token, bool withValue = true)
            => token.Kind() == XsSyntaxKind.None && !token.IsMissing ? "" : !withValue ? name : name + "=" + (token.IsMissing ? "?" : token.Text);

        /// <summary>The VO dummy clauses (XSharp.g4 103 vodummyclauses): "EXPORT LOCAL", "DLLEXPORT name" ("?" for a missing name), or both.</summary>
        private static string DummyClauses(SyntaxToken export, SyntaxToken local, SyntaxToken dllExport, SyntaxToken dllExportName)
            => string.Join(" ", new[]
            {
                export.Kind() != XsSyntaxKind.None ? "EXPORT " + (local.IsMissing ? "?" : "LOCAL") : "",
                dllExport.Kind() != XsSyntaxKind.None ? "DLLEXPORT " + (dllExportName.IsMissing ? "?" : dllExportName.Text) : "",
            }.Where(p => p.Length > 0));

        /// <summary>The end line of a block: its keyword(s) in upper case ("END TRY", "END", "ENDTRY"), "END?" when it is missing.</summary>
        private static string EndShape(EndClauseSyntax end)
            => end.EndKeyword.IsMissing ? "END?"
                : end.EndKeyword.Text.ToUpperInvariant() + (end.TrailingToken.Kind() != XsSyntaxKind.None ? " " + end.TrailingToken.Text.ToUpperInvariant() : "");

        /// <summary>The statement block of a block lambda or codeblock: "Block(KindA | KindB)", with "}?" when the closing brace is missing.</summary>
        private static string BlockShape(StatementBlockSyntax block, SyntaxToken closeBrace)
            => "Block(" + string.Join(" | ", block.Statements.Select(s => s.Kind().ToString())) + ")" + (closeBrace.IsMissing ? "}?" : "");

        /// <summary>The texts of <paramref name="tokens"/> (modifiers), upper case, each followed by a blank.</summary>
        private static string Keywords(SyntaxTokenList tokens) => string.Concat(tokens.Select(t => t.Text.ToUpperInvariant() + " "));
    }

    /// <summary>Runs the <see cref="XsLanguageParser"/> on a snippet and wraps the result in a red tree.</summary>
    internal static class TestParser
    {
        public static XSharpParseOptions VO => XSharpParseOptions.Default.WithXSharpSpecificOptions(
            new XSharpSpecificCompilationOptions { Dialect = XSharpDialect.VO });

        /// <summary>VO with the memvar option (/memvar): XSharpParseOptions.SupportsMemvars, the compiler's HasMemVars.</summary>
        public static XSharpParseOptions VOMemvars => XSharpParseOptions.Default.WithXSharpSpecificOptions(
            new XSharpSpecificCompilationOptions { Dialect = XSharpDialect.VO, MemVars = true });

        private static XsLanguageParser Create(string text, XSharpParseOptions? options, XsParseMode mode = XsParseMode.Ide)
        {
            options ??= XSharpParseOptions.Default;
            var tokens = XsTokenAdapter.Lex(SourceText.From(text), options);
            return new XsLanguageParser(tokens, options, mode);
        }

        /// <summary>Parses one expression. The whole text must be the expression (plus an optional line break).</summary>
        public static ExpressionSyntax ParseExpr(string text, XSharpParseOptions? options = null)
        {
            var parser = Create(text, options);
            var expression = parser.ParseExpression();
            Assert.True(parser.IsEndOfStatement, $"Expression parse stopped before the end of the statement at {parser.CurrentToken.Kind} '{parser.CurrentToken.Text}'");
            var statement = (ExpressionStatementSyntax)Wrap(text, parser,
                XsSyntaxFactory.ExpressionStatement(GreenBuilder.SeparatedList<G.ExpressionSyntax>(expression), parser.EatEos()));
            return statement.Expressions.Single();
        }

        /// <summary>Parses one statement; the text must contain exactly one statement.</summary>
        public static StatementSyntax ParseStmt(string text, XSharpParseOptions? options = null, XsParseMode mode = XsParseMode.Ide)
        {
            var parser = Create(text, options, mode);
            return Wrap(text, parser, parser.ParseStatement());
        }

        /// <summary>Parses a statement block that ends at end of file (no terminator).</summary>
        public static StatementBlockSyntax ParseBlock(string text, XSharpParseOptions? options = null)
        {
            var parser = Create(text, options);
            var block = parser.ParseStatementBlock(_ => false);
            var function = Wrap(text, parser, block);
            return function.Body;
        }

        private static StatementSyntax Wrap(string text, XsLanguageParser parser, G.StatementSyntax statement)
            => Wrap(text, parser, XsSyntaxFactory.StatementBlock(GreenBuilder.List(statement))).Body.Statements.Single();

        private static FunctionDeclarationSyntax Wrap(string text, XsLanguageParser parser, G.StatementBlockSyntax block)
        {
            var function = XsSyntaxFactory.FunctionDeclaration(
                XsSyntaxKind.FunctionDeclaration,
                default,
                default,
                null,
                XsGreenToken.Missing(XsSyntaxKind.FUNCTION),
                XsGreenToken.Missing(XsSyntaxKind.ID),
                null, null, null, null, default, null, null, null,
                null, null, null, null,
                XsGreenToken.Missing(XsSyntaxKind.EOS),
                block,
                null);
            Assert.True(parser.IsAtEnd, $"The parser stopped at {parser.CurrentToken.Kind} '{parser.CurrentToken.Text}' before the end of the text");
            var root = XsSyntaxFactory.CompilationUnit(GreenBuilder.List<G.MemberDeclarationSyntax>(function), parser.EatEndOfFile());
            var tree = XsSyntaxTree.Create(root, SourceText.From(text), XSharpParseOptions.Default);
            Assert.Equal(text, tree.Root.ToFullString());
            return (FunctionDeclarationSyntax)tree.Root.Members.Single();
        }
    }
}
