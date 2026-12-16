//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Antlr4.Runtime;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

namespace XSharp.Syntax.Bridge
{
    using XSharp.Syntax.InternalSyntax;
    using CoreSyntax = Microsoft.CodeAnalysis.Syntax.InternalSyntax;

    /// <summary>The bridge for names, identifiers and data types (XSharp.g4 datatype, typeName, name, simpleName, identifier, ...).</summary>
    internal sealed partial class ContextBridge
    {
        // XSharp.g4 keywordsoft, nativeType, xbaseType (token sets)
        private static readonly HashSet<int> s_keywordSoft = new HashSet<int>
        {
            XSharpLexer.AUTO, XSharpLexer.CHAR, XSharpLexer.CONST, XSharpLexer.DEFAULT, XSharpLexer.GET, XSharpLexer.IMPLEMENTS, XSharpLexer.NEW, XSharpLexer.OUT,
            XSharpLexer.REF, XSharpLexer.SET, XSharpLexer.VALUE, XSharpLexer.VIRTUAL, XSharpLexer.INTERNAL,
            XSharpLexer.ADD, XSharpLexer.ARGLIST, XSharpLexer.ASCENDING, XSharpLexer.ASTYPE, XSharpLexer.ASYNC, XSharpLexer.AWAIT, XSharpLexer.BY, XSharpLexer.CHECKED,
            XSharpLexer.DESCENDING, XSharpLexer.DYNAMIC, XSharpLexer.EQUALS, XSharpLexer.EXTERN, XSharpLexer.FIXED, XSharpLexer.FROM,
            XSharpLexer.GROUP, XSharpLexer.INIT, XSharpLexer.INTO, XSharpLexer.JOIN, XSharpLexer.LET, XSharpLexer.NAMEOF, XSharpLexer.OF, XSharpLexer.ON, XSharpLexer.ORDERBY,
            XSharpLexer.OVERRIDE, XSharpLexer.PARAMS, XSharpLexer.REMOVE,
            XSharpLexer.SELECT, XSharpLexer.STACKALLOC, XSharpLexer.UNCHECKED, XSharpLexer.VAR, XSharpLexer.VOLATILE, XSharpLexer.WHEN, XSharpLexer.WHERE, XSharpLexer.BINARY,
            XSharpLexer.CURRENCY, XSharpLexer.DECIMAL, XSharpLexer.DATETIME, XSharpLexer.NINT, XSharpLexer.NUINT,
            XSharpLexer.DELEGATE, XSharpLexer.ENUM, XSharpLexer.GLOBAL, XSharpLexer.INHERIT, XSharpLexer.STRUCTURE, XSharpLexer.RECORD,
            XSharpLexer.ALIGN, XSharpLexer.CALLBACK, XSharpLexer.CLIPPER, XSharpLexer.DIM, XSharpLexer.DOWNTO, XSharpLexer.DLLEXPORT,
            XSharpLexer.FASTCALL, XSharpLexer.IN, XSharpLexer.INIT1, XSharpLexer.INIT2, XSharpLexer.INIT3, XSharpLexer.INSTANCE, XSharpLexer.PASCAL, XSharpLexer.SEQUENCE,
            XSharpLexer.STEP, XSharpLexer.STRICT, XSharpLexer.TO, XSharpLexer.THISCALL, XSharpLexer.TUPLE, XSharpLexer.UPTO, XSharpLexer.USING, XSharpLexer.WINCALL, XSharpLexer.WITH,
            XSharpLexer.DEFINE, XSharpLexer.TRY, XSharpLexer.SWITCH, XSharpLexer.EVENT, XSharpLexer.EXPLICIT, XSharpLexer.FIELD, XSharpLexer.FOREACH, XSharpLexer.UNTIL,
            XSharpLexer.PARAMETERS, XSharpLexer.YIELD, XSharpLexer.MEMVAR, XSharpLexer.NOP,
            XSharpLexer.PARTIAL, XSharpLexer.SEALED, XSharpLexer.ABSTRACT, XSharpLexer.UNSAFE, XSharpLexer.SCOPE, XSharpLexer.NAMESPACE, XSharpLexer.LOCK, XSharpLexer.IMPLICIT,
            XSharpLexer.IMPLIED, XSharpLexer.INITONLY, XSharpLexer.PROPERTY, XSharpLexer.INTERFACE,
            XSharpLexer.VOSTRUCT, XSharpLexer.UNION, XSharpLexer.DECLARE, XSharpLexer.OPERATOR,
            XSharpLexer.SHARING, XSharpLexer.SHARED, XSharpLexer.ASSIGNMENT, XSharpLexer.EXPORTED, XSharpLexer.READONLY, XSharpLexer.NOSAVE,
            XSharpLexer.OLEPUBLIC, XSharpLexer.EXCLUDE, XSharpLexer.THISACCESS, XSharpLexer.HELPSTRING, XSharpLexer.NOINIT,
            XSharpLexer.FOX_AND, XSharpLexer.FOX_OR, XSharpLexer.FOX_NOT, XSharpLexer.FOX_XOR, XSharpLexer.THEN, XSharpLexer.FOX_M, XSharpLexer.EACH, XSharpLexer.THISFORM,
        };

        private static readonly HashSet<int> s_nativeType = new HashSet<int>
        {
            XSharpLexer.BYTE, XSharpLexer.CHAR, XSharpLexer.DATETIME, XSharpLexer.DECIMAL, XSharpLexer.DWORD, XSharpLexer.DYNAMIC, XSharpLexer.INT, XSharpLexer.INT64,
            XSharpLexer.LOGIC, XSharpLexer.LONGINT, XSharpLexer.OBJECT, XSharpLexer.NINT, XSharpLexer.NUINT, XSharpLexer.PTR, XSharpLexer.REAL4, XSharpLexer.REAL8,
            XSharpLexer.SHORTINT, XSharpLexer.STRING, XSharpLexer.UINT64, XSharpLexer.VOID, XSharpLexer.WORD,
        };

        private static readonly HashSet<int> s_xbaseType = new HashSet<int>
        {
            XSharpLexer.ARRAY, XSharpLexer.BINARY, XSharpLexer.CODEBLOCK, XSharpLexer.CURRENCY, XSharpLexer.DATE, XSharpLexer.FLOAT, XSharpLexer.PSZ, XSharpLexer.SYMBOL,
            XSharpLexer.USUAL,
        };

        /// <summary>XSharp.g4 AllowTypeAsNumber: Core, VO, Vulcan and XBaseNet do not take type keywords as identifiers.</summary>
        private bool AllowTypeAsNumber => _options.Dialect switch
        {
            XSharpDialect.Core or XSharpDialect.VO or XSharpDialect.Vulcan or XSharpDialect.XBaseNet => true,
            _ => false,
        };

        private static int TypeOf(XsGreenToken? t) => t?.RawKind ?? 0;

        /// <summary>The token may be an <c>identifier</c> (ID, keywordsoft, or a type keyword where the dialect allows it).</summary>
        private bool IsIdentifierToken(int type)
            => type == XSharpLexer.ID || s_keywordSoft.Contains(type) || (!AllowTypeAsNumber && (s_xbaseType.Contains(type) || s_nativeType.Contains(type)));

        // ---------------------------------------------------------------- identifiers

        /// <summary>XSharp.g4 <c>identifier: ID | keywordsoft | {!AllowTypeAsNumber}? xbaseType | {!AllowTypeAsNumber}? nativeType</c>.</summary>
        private XP.IdentifierContext Identifier(ParserRuleContext parent, XsGreenToken? token)
        {
            var ctx = Enter<XP.IdentifierContext>(parent);
            int type = TypeOf(token);
            if (type == XSharpLexer.ID)
            {
                Match(ctx, token);
            }
            else if (s_keywordSoft.Contains(type))
            {
                var kw = Enter<XP.KeywordsoftContext>(ctx);
                kw.Token = Match(kw, token);
                Exit(kw);
            }
            else if (!AllowTypeAsNumber && s_xbaseType.Contains(type))
            {
                XbaseType(ctx, token);
            }
            else if (!AllowTypeAsNumber && s_nativeType.Contains(type))
            {
                NativeType(ctx, token);
            }
            else
            {
                throw Gap("identifier", "token type " + type + " '" + token?.Text + "' as identifier");
            }
            return Exit(ctx);
        }

        private XP.NativeTypeContext NativeType(ParserRuleContext parent, XsGreenToken? token)
        {
            var ctx = Enter<XP.NativeTypeContext>(parent);
            ctx.Token = Match(ctx, token);
            return Exit(ctx);
        }

        private XP.XbaseTypeContext XbaseType(ParserRuleContext parent, XsGreenToken? token)
        {
            var ctx = Enter<XP.XbaseTypeContext>(parent);
            ctx.Token = Match(ctx, token);
            return Exit(ctx);
        }

        private XP.IdentifierNameContext IdentifierName(ParserRuleContext parent, XsGreenToken? token)
        {
            var ctx = Enter<XP.IdentifierNameContext>(parent);
            ctx.Id = Identifier(ctx, token);
            return Exit(ctx);
        }

        private XP.IdentifierNameContext IdentifierName(ParserRuleContext parent, IdentifierNameSyntax name) => IdentifierName(parent, name.Identifier);

        /// <summary>XSharp.g4 <c>varidentifier: (FOX_M DOT)? Id=identifier</c>.</summary>
        private XP.VaridentifierContext Varidentifier(ParserRuleContext parent, XsGreenToken? mKeyword, XsGreenToken? mDot, XsGreenToken? id)
        {
            var ctx = Enter<XP.VaridentifierContext>(parent);
            MatchOpt(ctx, mKeyword);
            MatchOpt(ctx, mDot);
            ctx.Id = Identifier(ctx, id);
            return Exit(ctx);
        }

        private XP.VaridentifierNameContext VaridentifierName(ParserRuleContext parent, XsGreenToken? mKeyword, XsGreenToken? mDot, XsGreenToken? id)
        {
            var ctx = Enter<XP.VaridentifierNameContext>(parent);
            MatchOpt(ctx, mKeyword);
            MatchOpt(ctx, mDot);
            ctx.Id = IdentifierName(ctx, id);
            return Exit(ctx);
        }

        // ---------------------------------------------------------------- names

        /// <summary>XSharp.g4 <c>simpleName: Id=identifier GenericArgList=genericArgumentList?</c> from an expression or type name.</summary>
        private XP.SimpleNameContext SimpleName(ParserRuleContext parent, GreenNode node)
        {
            var ctx = Enter<XP.SimpleNameContext>(parent);
            switch (node)
            {
                case IdentifierNameSyntax id:
                    ctx.Id = Identifier(ctx, id.Identifier);
                    break;
                case NameExpressionSyntax ne:
                    ctx.Id = Identifier(ctx, ne.Identifier);
                    break;
                case GenericNameSyntax g:
                    ctx.Id = Identifier(ctx, g.Identifier);
                    ctx.GenericArgList = GenericArgumentList(ctx, g.TypeArgumentList);
                    break;
                default:
                    throw Gap(node, "as simpleName");
            }
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>genericArgumentList: LT (GenericArgs+=datatype (COMMA GenericArgs+=datatype)* | (Commas+=COMMA)*) GT</c>.</summary>
        private XP.GenericArgumentListContext GenericArgumentList(ParserRuleContext parent, TypeArgumentListSyntax list)
        {
            var ctx = Enter<XP.GenericArgumentListContext>(parent);
            Match(ctx, list.LessThanToken);
            var args = list.Arguments;
            for (int i = 0; i < args.Count; i++)
            {
                if (i > 0)
                {
                    var comma = Match(ctx, args.GetSeparator(i - 1));
                    if (args[i] is OmittedTypeArgumentSyntax)
                    {
                        ctx._COMMA = comma;
                        ctx._Commas.Add(comma);
                    }
                }
                if (args[i] is OmittedTypeArgumentSyntax)
                {
                    continue;       // an unbound generic type: only the commas
                }
                var dt = Datatype(ctx, args[i]!);
                ctx._datatype = dt;
                ctx._GenericArgs.Add(dt);
            }
            if ((XsSyntaxKind)list.GreaterThanToken.RawKind == XsSyntaxKind.RSHIFT)
            {
                throw Gap("genericArgumentList", "'>>' closes two generic lists");
            }
            Match(ctx, list.GreaterThanToken);
            return Exit(ctx);
        }


        /// <summary>XSharp.g4 <c>name: Left=name Op=DOT Right=simpleName #qualifiedName | Name=aliasedName #simpleOrAliasedName</c>.</summary>
        private XP.NameContext Name(ParserRuleContext parent, NameSyntax name)
        {
            if (name is QualifiedNameSyntax q)
            {
                // left-recursive: build the left part, then wrap it
                var left = Name(parent, q.Left);
                var ctx = Wrap<XP.QualifiedNameContext>(left);
                ctx.Left = left;
                ctx.Op = Match(ctx, q.DotToken);
                if (q.Right is not (IdentifierNameSyntax or GenericNameSyntax))
                {
                    throw Gap(q.Right, "qualified name right part");
                }
                ctx.Right = SimpleName(ctx, q.Right);
                return Exit(ctx);
            }
            var simple = Enter<XP.SimpleOrAliasedNameContext>(parent);
            simple.Name = AliasedName(simple, name);
            return Exit(simple);
        }

        /// <summary>XSharp.g4 <c>aliasedName</c>: GLOBAL::x, alias::x, or a simple name.</summary>
        private XP.AliasedNameContext AliasedName(ParserRuleContext parent, NameSyntax name)
        {
            switch (name)
            {
                case IdentifierNameSyntax or GenericNameSyntax:
                    {
                        var ctx = Enter<XP.IdentifierOrGenericNameContext>(parent);
                        ctx.Name = SimpleName(ctx, name);
                        return Exit(ctx);
                    }
                case AliasQualifiedNameSyntax a when TypeOf(a.Alias) == XSharpLexer.GLOBAL:
                    {
                        var ctx = Enter<XP.GlobalQualifiedNameContext>(parent);
                        ctx.Global = Match(ctx, a.Alias);
                        ctx.Op = Match(ctx, a.ColonColonToken);
                        ctx.Right = SimpleName(ctx, a.Name);
                        return Exit(ctx);
                    }
                case AliasQualifiedNameSyntax a:
                    {
                        var ctx = Enter<XP.AliasQualifiedNameContext>(parent);
                        ctx.Alias = IdentifierName(ctx, a.Alias);
                        ctx.Op = Match(ctx, a.ColonColonToken);
                        ctx.Right = SimpleName(ctx, a.Name);
                        return Exit(ctx);
                    }
                default:
                    throw Gap(name, "as aliasedName");
            }
        }

        // ---------------------------------------------------------------- data types

        /// <summary>XSharp.g4 <c>typeName: NativeType=nativeType | XType=xbaseType | Name=name</c>.</summary>
        private XP.TypeNameContext TypeName(ParserRuleContext parent, TypeSyntax type)
        {
            var ctx = Enter<XP.TypeNameContext>(parent);
            switch (type)
            {
                case PredefinedTypeSyntax p when s_nativeType.Contains(TypeOf(p.Keyword)):
                    ctx.NativeType = NativeType(ctx, p.Keyword);
                    break;
                case PredefinedTypeSyntax p when s_xbaseType.Contains(TypeOf(p.Keyword)):
                    ctx.XType = XbaseType(ctx, p.Keyword);
                    break;
                case NameSyntax n:
                    ctx.Name = Name(ctx, n);
                    break;
                default:
                    throw Gap(type, "as typeName");
            }
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>datatype</c>: arrayOfType, ptrDatatype, arrayDatatype, simpleDatatype, nullableDatatype, tupleDatatype.</summary>
        private XP.DatatypeContext Datatype(ParserRuleContext parent, TypeSyntax type)
        {
            switch (type)
            {
                case ArrayOfTypeSyntax a:
                    {
                        var ctx = Enter<XP.ArrayOfTypeContext>(parent);
                        Match(ctx, a.ArrayKeyword);
                        Match(ctx, a.OfKeyword);
                        ctx.TypeName = TypeName(ctx, a.ElementType);
                        return Exit(ctx);
                    }
                case PointerTypeSyntax p:
                    {
                        var ctx = Enter<XP.PtrDatatypeContext>(parent);
                        ctx.TypeName = TypeName(ctx, p.ElementType);
                        Match(ctx, p.PtrKeyword);
                        return Exit(ctx);
                    }
                case ArrayTypeSyntax a:
                    {
                        var ctx = Enter<XP.ArrayDatatypeContext>(parent);
                        ctx.TypeName = TypeName(ctx, a.ElementType);
                        foreach (var rank in a.RankSpecifiers)
                        {
                            var r = Enter<XP.ArrayRankContext>(ctx);
                            if (TypeOf(rank.OpenBracketToken) == XSharpLexer.BRACKETED_STRING_CONST)
                            {
                                // arrayRank: String=BRACKETED_STRING_CONST (VO: '[]' behind a type is one token)
                                r.String = Match(r, rank.OpenBracketToken);
                                Exit(r);
                                ctx._arrayRank = r;
                                ctx._Ranks.Add(r);
                                continue;
                            }
                            Match(r, rank.OpenBracketToken);
                            foreach (var comma in rank.Commas)
                            {
                                var c = Match(r, comma);
                                r._COMMA = c;
                                r._Commas.Add(c);
                            }
                            if (!Present(rank.CloseBracketToken))
                            {
                                throw Gap(rank, "bracketed string rank");
                            }
                            Match(r, rank.CloseBracketToken);
                            Exit(r);
                            ctx._arrayRank = r;
                            ctx._Ranks.Add(r);
                        }
                        return Exit(ctx);
                    }
                case NullableTypeSyntax n:
                    {
                        var ctx = Enter<XP.NullableDatatypeContext>(parent);
                        ctx.TypeName = TypeName(ctx, n.ElementType);
                        Match(ctx, n.QuestionToken);
                        return Exit(ctx);
                    }
                case TupleTypeSyntax tt:
                    {
                        // #tupleDatatype; tupleType: T=TUPLE (LPAREN|LCURLY) Elements+=tupleTypeElement (COMMA ...)* (RPAREN|RCURLY)
                        //   | LPAREN Elements+=tupleTypeElement COMMA Elements+=tupleTypeElement (COMMA ...)* RPAREN; tupleTypeElement: (identifierName AS)? datatype
                        var ctx = Enter<XP.TupleDatatypeContext>(parent);
                        var tc = Enter<XP.TupleTypeContext>(ctx);
                        tc.T = MatchOpt(tc, tt.TupleKeyword);
                        Match(tc, tt.OpenParenToken);
                        var els = tt.Elements;
                        for (int i = 0; i < els.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(tc, els.GetSeparator(i - 1));
                            }
                            var el = Enter<XP.TupleTypeElementContext>(tc);
                            if (Present(els[i]!.Identifier))
                            {
                                IdentifierName(el, els[i]!.Identifier);
                                Match(el, els[i]!.AsKeyword);
                            }
                            Datatype(el, els[i]!.Type);
                            Exit(el);
                            tc._tupleTypeElement = el;
                            tc._Elements.Add(el);
                        }
                        Match(tc, tt.CloseParenToken);
                        ctx.TupleType = Exit(tc);
                        return Exit(ctx);
                    }
                case PredefinedTypeSyntax or NameSyntax:
                    {
                        var ctx = Enter<XP.SimpleDatatypeContext>(parent);
                        ctx.TypeName = TypeName(ctx, type);
                        return Exit(ctx);
                    }
                default:
                    throw Gap(type, "as datatype");
            }
        }
    }
}
