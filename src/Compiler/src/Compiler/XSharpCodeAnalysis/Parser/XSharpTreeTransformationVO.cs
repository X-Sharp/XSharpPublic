//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using System.Collections.Generic;
using System.Linq;
using Antlr4.Runtime.Misc;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;
using Microsoft.CodeAnalysis.PooledObjects;
using XS = XSharp.Syntax;
using XsOrigin = XSharp.Syntax.Bridge.XsOrigin;
using XsRole = XSharp.Syntax.Bridge.XsRole;
namespace Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax
{
    using Antlr4.Runtime;
    using Microsoft.CodeAnalysis.Syntax.InternalSyntax;
    class XSharpTreeTransformationVO : XSharpTreeTransformationRT
    {
        #region Properties
        protected TypeSyntax WinBoolType => GenerateQualifiedName(XSharpQualifiedTypeNames.WinBool);
        protected TypeSyntax WinDateType => GenerateQualifiedName(XSharpQualifiedTypeNames.WinDate);
        #endregion
        private bool voStructHasDim;
        protected override XSharpTreeTransformationCore CreateWalker(XSharpParser parser)
        {
            return new XSharpTreeTransformationVO(parser, _options, _pool, _syntaxFactory, _fileName);
        }

        public XSharpTreeTransformationVO(XSharpParser parser, CSharpParseOptions options, SyntaxListPool pool,
            ContextAwareSyntax syntaxFactory, string fileName) :
            base(parser, options, pool, syntaxFactory, fileName)
        {
        }
        public override void EnterVostruct([NotNull] XP.VostructContext context)
        {
            voStructHasDim = false;
        }

        /// <summary>The parts of a VOSTRUCT or UNION, from the context (ANTLR path) or from the node.</summary>
        private sealed class VoStructParts
        {
            /// <summary>VOSTRUCT or UNION.</summary>
            internal IToken Keyword;
            internal XP.EosContext End;
            internal XP.VotypeModifiersContext Modifiers;
            internal XP.NameDotContext Namespace;
            internal XP.IdentifierContext Id;
            internal IToken Alignment;
            internal IList<XP.VostructmemberContext> Members;

            internal static VoStructParts Of(XP.VostructContext context) => new VoStructParts
            {
                Keyword = context.V,
                End = context.e,
                Modifiers = context.Modifiers,
                Namespace = context.Namespace,
                Id = context.Id,
                Alignment = context.Alignment,
                Members = context._Members,
            };

            internal static VoStructParts Of(XP.VounionContext context) => new VoStructParts
            {
                Keyword = context.U,
                End = context.e,
                Modifiers = context.Modifiers,
                Namespace = context.Namespace,
                Id = context.Id,
                Members = context._Members,
            };

            internal static VoStructParts Of(XsOrigin o)
            {
                var v = o.Red<XS.VoStructDeclarationSyntax>();
                var members = new List<XP.VostructmemberContext>(v.Members.Count);
                foreach (var m in v.Members)
                {
                    members.Add(o.Context<XP.VostructmemberContext>(m));
                }
                return new VoStructParts
                {
                    Keyword = o.Token(v.Keyword),
                    End = o.Context<XP.EosContext>(v.Eos),
                    Modifiers = v.Modifiers.Count > 0 ? o.Own<XP.VotypeModifiersContext>(XsRole.Modifiers) : null,
                    Namespace = o.ContextOpt<XP.NameDotContext>(v.NamespacePrefix),
                    Id = o.Context<XP.IdentifierContext>(v.Identifier),
                    Alignment = o.Token(v.Alignment),
                    Members = members,
                };
            }
        }

        public override void ExitVostruct([NotNull] XP.VostructContext context)
        {
            PutVostruct(context, context.XsOrigin != null ? VoStructParts.Of(context.XsOrigin) : VoStructParts.Of(context));
        }

        /// <summary>The C# struct of a VOSTRUCT from its parts (<see cref="VoStructParts"/>).</summary>
        private void PutVostruct(XP.VostructContext context, VoStructParts parts)
        {
            context.SetSequencePoint(parts.Keyword, parts.End.Stop);
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility();
            if (voStructHasDim)
            {
                var modBuilder = _pool.Allocate();
                modBuilder.AddRange(mods);
                modBuilder.Add(SyntaxFactory.MakeToken(SyntaxKind.UnsafeKeyword));
                mods = modBuilder.ToList<SyntaxToken>();
                _pool.Free(modBuilder);
            }
            var attargs = ArrayBuilder<AttributeArgumentSyntax>.GetInstance();
            attargs.Add(_syntaxFactory.AttributeArgument(null, null, GenerateQualifiedName(SystemQualifiedNames.LayoutSequential)));
            if (parts.Alignment != null)
            {
                var lit = GenerateLiteral(parts.Alignment);
                attargs.Add(_syntaxFactory.AttributeArgument(GenerateNameEquals("Pack"), null, lit));
            }
            var atts = MakeSeparatedList(
                            _syntaxFactory.Attribute(
                                name: GenerateQualifiedName(SystemQualifiedNames.StructLayout),
                                argumentList: MakeAttributeArgumentList(MakeSeparatedList(attargs.ToArrayAndFree()))
                                )
                            );

            MemberDeclarationSyntax m = _syntaxFactory.StructDeclaration(
                attributeLists: MakeList(MakeAttributeList(null, atts)),
                modifiers: mods,
                keyword: SyntaxFactory.MakeToken(SyntaxKind.StructKeyword),
                identifier: parts.Id.Get<SyntaxToken>(),
                typeParameterList: null,
                parameterList: null, //TODO nvk
                baseList: null,
                constraintClauses: null,
                openBraceToken: SyntaxFactory.OpenBraceToken,
                members: (parts.Members?.Count > 0) ? MakeList<MemberDeclarationSyntax>(parts.Members) : default,
                closeBraceToken: SyntaxFactory.CloseBraceToken,
                semicolonToken: null);
            m.XVoStructUnion = true;
            if (parts.Namespace != null)
            {
                m = AddNameSpaceToMember(parts.Namespace, m);
            }
            else
            {
                m = (MemberDeclarationSyntax)CheckForConflictBetweenTypeNameAndNamespaceName(context, "VOSTRUCT", m);
            }
            context.Put(m);
        }
        private TypeSyntax voStructMemberDataType(XP.DatatypeContext dataType)
        {
            var varType = getDataType(dataType);
            if (dataType is XP.SimpleDatatypeContext sdt)
            {
                var token = sdt.Start;
                switch (token.Type)
                {
                    case XP.LOGIC:
                        return WinBoolType;
                    case XP.DATE:
                        return WinDateType;
                }
            }
            return varType;
        }

        /// <summary>The parts of a MEMBER of a VOSTRUCT or UNION, from the context (ANTLR path) or from the node.</summary>
        private sealed class VoMemberParts
        {
            internal IToken Dim;
            internal IToken As;
            internal XP.IdentifierContext Id;
            internal XP.ArraysubContext ArraySub;
            internal XP.DatatypeContext DataType;

            internal static VoMemberParts Of(XP.VostructmemberContext context) => new VoMemberParts
            {
                Dim = context.Dim,
                As = context.As,
                Id = context.Id,
                ArraySub = context.ArraySub,
                DataType = context.DataType,
            };

            internal static VoMemberParts Of(XsOrigin o)
            {
                var m = o.Red<XS.VoStructMemberDeclarationSyntax>();
                var asKeyword = o.Token(m.AsKeyword);
                return new VoMemberParts
                {
                    Dim = o.Token(m.DimKeyword),
                    As = asKeyword,
                    Id = o.Context<XP.IdentifierContext>(m.Identifier),
                    // the dimensions are registered by the bracket before them
                    ArraySub = o.Token(m.OpenBracketToken) != null ? o.Context<XP.ArraysubContext>(m.OpenBracketToken) : null,
                    DataType = asKeyword != null ? o.Context<XP.DatatypeContext>(m.Type) : null,
                };
            }
        }

        public override void ExitVostructmember([NotNull] XP.VostructmemberContext context)
        {
            PutVostructmember(context, context.XsOrigin != null ? VoMemberParts.Of(context.XsOrigin) : VoMemberParts.Of(context));
        }

        /// <summary>The C# field of a MEMBER from its parts (<see cref="VoMemberParts"/>).</summary>
        private void PutVostructmember(XP.VostructmemberContext context, VoMemberParts parts)
        {
            var isDim = parts.Dim != null;
            var isUnionMember = (context.Parent is XP.VounionContext);
            var varType = voStructMemberDataType(parts.DataType);

            varType.XCanBeVoStruct = varType is not PredefinedTypeSyntax;
            if (parts.As?.Type == XP.IS)
            {
                varType.XVoIsDecl = true;
            }
            if (isDim)
            {
                voStructHasDim = true;
            }

            SyntaxList<AttributeListSyntax> atts = default;
            if (isUnionMember)
            {
                var args = MakeSeparatedList(
                                        _syntaxFactory.AttributeArgument(null, null,
                                            GenerateLiteral("0", 0)));
                var arglist = MakeAttributeArgumentList(args);
                var att = MakeSeparatedList(
                            _syntaxFactory.Attribute(
                                name: GenerateQualifiedName(SystemQualifiedNames.FieldOffset),
                                argumentList: arglist));
                atts = MakeAttributeList(null, att);
            }
            context.Put(_syntaxFactory.FieldDeclaration(
                atts,
                TokenList(SyntaxKind.PublicKeyword, isDim ? SyntaxKind.FixedKeyword : SyntaxKind.None),
                _syntaxFactory.VariableDeclaration(varType,
                    MakeSeparatedList(
                        isDim ? GenerateBuffer(parts.Id.Get<SyntaxToken>(), MakeBracketedArgumentList(parts.ArraySub._ArrayIndex.Select(e => _syntaxFactory.Argument(null, null, e.Get<ExpressionSyntax>())).ToArray()))
                        : GenerateVariable(parts.Id.Get<SyntaxToken>()))),
                SyntaxFactory.SemicolonToken));
        }

        public override void EnterVounion([NotNull] XP.VounionContext context)
        {
            voStructHasDim = false;
        }

        public override void ExitVounion([NotNull] XP.VounionContext context)
        {
            PutVounion(context, context.XsOrigin != null ? VoStructParts.Of(context.XsOrigin) : VoStructParts.Of(context));
        }

        /// <summary>The C# struct with explicit layout of a UNION from its parts (<see cref="VoStructParts"/>).</summary>
        private void PutVounion(XP.VounionContext context, VoStructParts parts)
        {
            context.SetSequencePoint(parts.Keyword, parts.End.Stop);
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility();
            if (voStructHasDim)
            {
                var modBuilder = _pool.Allocate();
                modBuilder.AddRange(mods);
                modBuilder.Add(SyntaxFactory.MakeToken(SyntaxKind.UnsafeKeyword));
                mods = modBuilder.ToList<SyntaxToken>();
                _pool.Free(modBuilder);
            }

            MemberDeclarationSyntax m = _syntaxFactory.StructDeclaration(
                attributeLists: MakeList(
                    MakeAttributeList(
                        target: null,
                        attributes: MakeSeparatedList(
                            _syntaxFactory.Attribute(
                                name: GenerateQualifiedName(SystemQualifiedNames.StructLayout),
                                argumentList: MakeAttributeArgumentList(
                                    MakeSeparatedList(_syntaxFactory.AttributeArgument(null, null, GenerateQualifiedName(SystemQualifiedNames.LayoutExplicit)))
                                    )
                                )
                            ))
                    ),
                modifiers: mods,
                keyword: SyntaxFactory.MakeToken(SyntaxKind.StructKeyword),
                identifier: parts.Id.Get<SyntaxToken>(),
                typeParameterList: null,
                parameterList: null, //TODO nvk
                baseList: null,
                constraintClauses: null,
                openBraceToken: SyntaxFactory.OpenBraceToken,
                members: (parts.Members?.Count > 0) ? MakeList<MemberDeclarationSyntax>(parts.Members) : default,
                closeBraceToken: SyntaxFactory.CloseBraceToken,
                semicolonToken: null);
            m.XVoStructUnion = true;
            if (parts.Namespace != null)
            {
                m = AddNameSpaceToMember(parts.Namespace, m);
            }
            else
            {
                m = (MemberDeclarationSyntax)CheckForConflictBetweenTypeNameAndNamespaceName(context, "UNION", m);
            }
            context.Put(m);
        }
    }
}

