//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using Microsoft.CodeAnalysis.Syntax.InternalSyntax;

namespace XSharp.Syntax.InternalSyntax
{
    // Accessors of properties and events: XSharp.g4 rules propertyAutoAccessor (432), propertyLineAccessor (442),
    // accessorModifiers (449), propertyAccessor (472), eventLineAccessor (333) and eventAccessor (355); the event itself,
    // event_ (324).
    // Line accessors and auto accessors are on the header line of their property (or event); multi-line accessors start
    // on a line of their own: [attributes] [accessor modifiers] keyword, then EOS or '=>'.
    internal sealed partial class XsLanguageParser
    {
        /// <summary>The forms of accessors on the header line of a property or event.</summary>
        private enum LineAccessorForm
        {
            /// <summary>XSharp.g4 propertyAutoAccessor: GET, SET or INIT without expressions (behind AUTO).</summary>
            Auto,
            /// <summary>XSharp.g4 propertyLineAccessor: GET [expr], '=&gt;' expr, SET|INIT [expr {, expr}].</summary>
            Property,
            /// <summary>XSharp.g4 eventLineAccessor: ADD|REMOVE [expr {, expr}].</summary>
            Event,
        }

        /// <summary>
        /// Depth of the SET, INIT, ADD and REMOVE accessors being parsed (their expressions and bodies): VALUE, the implicit
        /// parameter there, is a name also behind a cast, (LONG) value (<see cref="TryParseCast"/>).
        /// </summary>
        private int _valueIsName;

        /// <summary>XSharp.g4 449 accessorModifiers: PRIVATE | HIDDEN | PROTECTED | PUBLIC | EXPORT | INTERNAL.</summary>
        private static bool IsAccessorModifier(XsSyntaxKind kind)
            => kind is XsSyntaxKind.PRIVATE or XsSyntaxKind.HIDDEN or XsSyntaxKind.PROTECTED or XsSyntaxKind.PUBLIC or XsSyntaxKind.EXPORT
                or XsSyntaxKind.INTERNAL;

        /// <summary>The keyword of a multi-line accessor: GET, SET, INIT (properties) or ADD, REMOVE (events).</summary>
        private static bool IsAccessorKeyword(XsSyntaxKind kind, bool events)
            => events ? kind is XsSyntaxKind.ADD or XsSyntaxKind.REMOVE : kind is XsSyntaxKind.GET or XsSyntaxKind.SET or XsSyntaxKind.INIT;

        /// <summary>
        /// The offset of the accessor keyword behind the attribute groups (closed on this line) and accessor modifiers that
        /// start at <paramref name="offset"/>; -1 when a group is not closed.
        /// </summary>
        private int AccessorKeywordOffset(int offset)
        {
            int i = BracketGroupsEnd(offset);
            if (i < 0)
            {
                return -1;
            }
            while (IsAccessorModifier(PeekKind(i)))
            {
                i++;
            }
            return i;
        }

        /// <summary>
        /// A line accessor of <paramref name="form"/> starts at the cursor: [attributes] [accessor modifiers] and its keyword
        /// (GET, SET, INIT; '=&gt;' for a property line accessor; ADD, REMOVE for events).
        /// </summary>
        private bool IsAtLineAccessor(LineAccessorForm form)
        {
            int i = AccessorKeywordOffset(0);
            if (i < 0)
            {
                return false;
            }
            var kind = PeekKind(i);
            switch (form)
            {
                case LineAccessorForm.Auto:
                    return kind is XsSyntaxKind.GET or XsSyntaxKind.SET or XsSyntaxKind.INIT;
                case LineAccessorForm.Property:
                    return kind is XsSyntaxKind.GET or XsSyntaxKind.SET or XsSyntaxKind.INIT or XsSyntaxKind.UDCSEP;
                default:
                    return kind is XsSyntaxKind.ADD or XsSyntaxKind.REMOVE;
            }
        }

        /// <summary>
        /// A multi-line accessor line starts at the cursor: [attributes] [accessor modifiers] GET|SET|INIT (or ADD|REMOVE with
        /// <paramref name="events"/>) followed by EOS, the end of the file or '=&gt;' (XSharp.g4 propertyAccessor, eventAccessor).
        /// Anything else behind the keyword is a statement (SET DELETED ON, set := 1).
        /// </summary>
        private bool IsAtAccessorLine(bool events)
        {
            int i = AccessorKeywordOffset(0);
            return i >= 0 && IsAccessorKeyword(PeekKind(i), events)
                && PeekKind(i + 1) is XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken or XsSyntaxKind.UDCSEP;
        }

        /// <summary>
        /// A multi-line accessor line of a property or of an event starts at the cursor: <c>IsAtAccessorLine(events: false) ||
        /// IsAtAccessorLine(events: true)</c> with one <see cref="AccessorKeywordOffset"/> scan instead of two (the two calls differ
        /// only in the keyword set).
        /// </summary>
        private bool IsAtAnyAccessorLine()
        {
            int i = AccessorKeywordOffset(0);
            if (i < 0)
            {
                return false;
            }
            var kind = PeekKind(i);
            return (IsAccessorKeyword(kind, events: false) || IsAccessorKeyword(kind, events: true))
                && PeekKind(i + 1) is XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken or XsSyntaxKind.UDCSEP;
        }

        /// <summary>
        /// The end of an accessor body (<see cref="ParseAccessorBody"/>): the accessor's END line (END, END GET|SET|INIT|ADD|REMOVE),
        /// the next accessor line (property or event accessor), END PROPERTY / END EVENT or any other member boundary
        /// (IsAtMemberBoundary inside a body). A VO-style property without END lines ends at the next member or at the END
        /// line of its type this way. A lone END inside the body closes the innermost open statement block first (IF, TRY,
        /// SWITCH, BEGIN SEQUENCE / LOCK / USING / ..., WITH: their terminators are checked before this one), so this only sees
        /// the END that is left over.
        /// </summary>
        private bool IsAtAccessorBodyEnd(bool inTypeMember)
        {
            if (CurrentKind == XsSyntaxKind.END && IsAccessorEndFollower(PeekKind(1)))
            {
                return true;
            }
            return IsAtAnyAccessorLine() || IsAtMemberBoundary(inBody: true, inTypeMember);
        }

        /// <summary>What may follow END on the END line of an accessor: EOS, the end of the file or an accessor keyword.</summary>
        private static bool IsAccessorEndFollower(XsSyntaxKind kind)
            => kind is XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken or XsSyntaxKind.GET or XsSyntaxKind.SET or XsSyntaxKind.INIT
                or XsSyntaxKind.ADD or XsSyntaxKind.REMOVE;

        /// <summary>
        /// XSharp.g4 propertyAccessor / eventAccessor (StmtBlk=statementBlock): the statements of a multi-line accessor, up to
        /// <see cref="IsAtAccessorBodyEnd"/>.
        /// </summary>
        private StatementBlockSyntax ParseAccessorBody()
        {
            bool inTypeMember = _inTypeMember;      // a property or event of a type: class-variable lines end the accessor
            return ParseMemberBody(BodyKind.Accessor, _ => IsAtAccessorBodyEnd(inTypeMember));     // a deep accessor body keeps the property
        }

        private static XsSyntaxKind AccessorKind(XsSyntaxKind keyword) => keyword switch
        {
            XsSyntaxKind.SET => XsSyntaxKind.SetAccessorDeclaration,
            XsSyntaxKind.INIT => XsSyntaxKind.InitAccessorDeclaration,
            XsSyntaxKind.ADD => XsSyntaxKind.AddAccessorDeclaration,
            XsSyntaxKind.REMOVE => XsSyntaxKind.RemoveAccessorDeclaration,
            _ => XsSyntaxKind.GetAccessorDeclaration,       // GET, and '=>' as a line accessor
        };

        /// <summary>SET, INIT, ADD and REMOVE have the implicit VALUE parameter.</summary>
        private static bool HasValueParameter(XsSyntaxKind accessorKind) => accessorKind != XsSyntaxKind.GetAccessorDeclaration;

        /// <summary>The accessor modifiers at the cursor (XSharp.g4 449 accessorModifiers).</summary>
        private SyntaxList<XsGreenToken> ParseAccessorModifiers()
        {
            var modifiers = _pool.Allocate<XsGreenToken>();
            while (IsAccessorModifier(CurrentKind))
            {
                modifiers.Add(EatToken());
            }
            return _pool.ToListAndFree(modifiers);
        }

        /// <summary>
        /// XSharp.g4 432 propertyAutoAccessor, 442 propertyLineAccessor, 333 eventLineAccessor: the accessors of
        /// <paramref name="form"/> on the header line, as long as one starts at the cursor (<see cref="IsAtLineAccessor"/>).
        /// </summary>
        private SyntaxList<AccessorDeclarationSyntax> ParseLineAccessors(LineAccessorForm form)
        {
            var accessors = _pool.Allocate<AccessorDeclarationSyntax>();
            while (IsAtLineAccessor(form))
            {
                accessors.Add(ParseLineAccessor(form));
            }
            return _pool.ToListAndFree(accessors);
        }

        /// <summary>
        /// One accessor on the header line: [attributes] [accessor modifiers] keyword, then (except for an auto accessor) GET
        /// with at most one expression, '=&gt;' with one, SET/INIT/ADD/REMOVE with an expression list. As in the g4 predicates,
        /// GET SET is GET without expression: an expression starts only where no further accessor does.
        /// </summary>
        private AccessorDeclarationSyntax ParseLineAccessor(LineAccessorForm form)
        {
            var attributeLists = ParseAttributeLists(AttributeOwner.Accessor);
            var modifiers = ParseAccessorModifiers();
            var keyword = EatToken();
            var kind = AccessorKind(keyword.Kind);
            var expressions = _pool.AllocateSeparated<ExpressionSyntax>();
            if (form != LineAccessorForm.Auto)
            {
                bool value = HasValueParameter(kind);
                if (value)
                {
                    _valueIsName++;
                }
                if (keyword.Kind == XsSyntaxKind.UDCSEP)
                {
                    expressions.Add(ParseExpression());     // '=>' needs its expression (a missing name otherwise)
                }
                else if (IsAtLineAccessorExpression(form))
                {
                    while (true)
                    {
                        expressions.Add(ParseExpression());
                        if (kind == XsSyntaxKind.GetAccessorDeclaration || CurrentKind != XsSyntaxKind.COMMA)
                        {
                            break;
                        }
                        expressions.AddSeparator(EatToken());
                    }
                }
                if (value)
                {
                    _valueIsName--;
                }
            }
            return XsSyntaxFactory.AccessorDeclaration(kind, attributeLists, modifiers, keyword, _pool.ToListAndFree(expressions), null, null, null, null);
        }

        /// <summary>An expression of a line accessor starts at the cursor: it can start an expression and no further accessor starts here.</summary>
        private bool IsAtLineAccessorExpression(LineAccessorForm form)
            => !IsEndOfStatement && (CanStartExpression(CurrentKind) || IsTypedLiteralArrayAt(0)) && !IsAtLineAccessor(form);

        /// <summary>
        /// XSharp.g4 472 propertyAccessor / 355 eventAccessor (the Accessors+= loop of property and event_): the multi-line
        /// accessors, each on a line of its own (<see cref="IsAtAccessorLine"/>); blank lines between them are trivia.
        /// </summary>
        private SyntaxList<AccessorDeclarationSyntax> ParseAccessorList(bool events)
        {
            var accessors = _pool.Allocate<AccessorDeclarationSyntax>();
            while (true)
            {
                SkipBlankLines();
                if (!IsAtAccessorLine(events))
                {
                    break;
                }
                accessors.Add(ParseAccessor());
            }
            return _pool.ToListAndFree(accessors);
        }

        /// <summary>
        /// XSharp.g4 472 propertyAccessor / 355 eventAccessor: [attributes] [accessor modifiers] keyword, then '=&gt;' expression
        /// eos, or eos statements [END [GET|SET|INIT|ADD|REMOVE] eos]. The body ends at its END line, the next accessor, END
        /// PROPERTY / END EVENT or the next member (<see cref="IsAtAccessorBodyEnd"/>). Ide mode: a missing END line is no error (VO
        /// style). Compiler mode: XSharp.g4 requires the END line (END Key2=GET? for GET,
        /// END Key2=(SET|INIT)? for SET and INIT, END ADD? / END REMOVE?), so a missing one is a missing END and a keyword behind END
        /// that does not belong to the accessor (GET ... END SET) is marked unexpected (probes g01, g05, g10, g12), one diagnostic each.
        /// </summary>
        private AccessorDeclarationSyntax ParseAccessor()
        {
            var attributeLists = ParseAttributeLists(AttributeOwner.Accessor);
            var modifiers = ParseAccessorModifiers();
            var keyword = EatToken();
            var kind = AccessorKind(keyword.Kind);
            bool value = HasValueParameter(kind);
            if (value)
            {
                _valueIsName++;
            }
            AccessorDeclarationSyntax accessor;
            if (CurrentKind == XsSyntaxKind.UDCSEP)
            {
                var expressionBody = ParseOptionalExpressionBody();
                accessor = XsSyntaxFactory.AccessorDeclaration(kind, attributeLists, modifiers, keyword, default, expressionBody, EatEos(), null, null);
            }
            else
            {
                var eos = EatEos();
                var body = ParseAccessorBody();
                accessor = XsSyntaxFactory.AccessorDeclaration(kind, attributeLists, modifiers, keyword, default, null, eos, body, ParseAccessorEnd(kind));
            }
            if (value)
            {
                _valueIsName--;
            }
            return accessor;
        }

        /// <summary>
        /// The END line of a multi-line accessor of kind <paramref name="accessorKind"/>: END followed by EOS or by an accessor keyword
        /// (END GET), or null. Compiler mode (<see cref="ParseAccessor"/>): a missing END line is a missing END, an END keyword of another
        /// accessor is marked unexpected (<see cref="ClosesAccessor"/>).
        /// </summary>
        private EndClauseSyntax? ParseAccessorEnd(XsSyntaxKind accessorKind)
        {
            if (CurrentKind != XsSyntaxKind.END || !IsAccessorEndFollower(PeekKind(1)))
            {
                return _mode == XsParseMode.Compiler ? MissingEndClause() : null;
            }
            var end = EatToken();
            var keyword = IsEndOfStatement ? null : EatToken();
            if (keyword != null && _mode == XsParseMode.Compiler && !ClosesAccessor(keyword.Kind, accessorKind))
            {
                keyword = keyword.AsUnexpected();
            }
            return XsSyntaxFactory.EndClause(end, keyword, EatEndLineEos(end));
        }

        /// <summary>
        /// XSharp.g4 propertyAccessor / eventAccessor: the keyword behind END that closes an accessor of kind <paramref name="accessorKind"/>:
        /// GET for GET, SET or INIT for SET and INIT (Key2=(SET | INIT)?), ADD for ADD, REMOVE for REMOVE.
        /// </summary>
        private static bool ClosesAccessor(XsSyntaxKind endKeyword, XsSyntaxKind accessorKind) => accessorKind switch
        {
            XsSyntaxKind.GetAccessorDeclaration => endKeyword == XsSyntaxKind.GET,
            XsSyntaxKind.SetAccessorDeclaration or XsSyntaxKind.InitAccessorDeclaration => endKeyword is XsSyntaxKind.SET or XsSyntaxKind.INIT,
            XsSyntaxKind.AddAccessorDeclaration => endKeyword == XsSyntaxKind.ADD,
            _ => endKeyword == XsSyntaxKind.REMOVE,
        };

        /// <summary>An END line that is not there (Compiler mode): a missing END and a missing EOS, one diagnostic.</summary>
        private static EndClauseSyntax MissingEndClause()
            => XsSyntaxFactory.EndClause(XsGreenToken.Missing(XsSyntaxKind.END), null, XsGreenToken.Missing(XsSyntaxKind.EOS));

        /// <summary>
        /// XSharp.g4 324 event_: [modifiers] EVENT [nameDot] name [AS type], then eos (a complete single-line event), or
        /// {eventLineAccessor}+ eos, or (multi-line: Multi=eos) {eventAccessor}+ [END [EVENT] eos]. The event is multi-line
        /// only when the line after the header is an accessor line (ADD or REMOVE on a line of its own, <see cref="IsAtAccessorLine"/>);
        /// only then is an END line taken. As for properties the END line is optional (VO style): the accessors end at the next
        /// member or at the END line of the type, without a diagnostic. Tokens of the header line that do not parse are skipped
        /// tokens on its Eos.
        /// </summary>
        private EventDeclarationSyntax ParseEvent(SyntaxList<AttributeListSyntax> attributeLists)
        {
            var modifiers = ParseModifiers();
            var keyword = EatToken();
            var explicitInterface = ParseOptionalExplicitInterface();
            var identifier = EatEntityName();
            var asKeyword = TryEatToken(XsSyntaxKind.AS);
            var type = asKeyword != null ? ParseType() : null;
            var lineAccessors = ParseLineAccessors(LineAccessorForm.Event);
            var eos = EatEos();
            SyntaxList<AccessorDeclarationSyntax> accessors = default;
            EndClauseSyntax? end = null;
            if (lineAccessors.Count == 0)
            {
                accessors = ParseAccessorList(events: true);
                // Deliberate: END EVENT only after accessors (a header-only event is g4's single-line event; ParseProperty takes END PROPERTY with 0 accessors).
                if (accessors.Count > 0)
                {
                    // Compiler mode: XSharp.g4 event_ requires the END [EVENT] line behind the accessors (probe g03)
                    end = ParseAccessorOwnerEnd(XsSyntaxKind.EVENT) ?? (_mode == XsParseMode.Compiler ? MissingEndClause() : null);
                }
            }
            return XsSyntaxFactory.EventDeclaration(attributeLists, modifiers, keyword, explicitInterface, identifier, asKeyword, type, lineAccessors, eos,
                accessors, end);
        }

        /// <summary>
        /// The END line of a multi-line property or event: END <paramref name="keyword"/> or a lone END (XSharp.g4 property: END
        /// PROPERTY? EOS; event_: END EVENT? EOS). Null when there is none: a VO-style property ends at the next member or at the
        /// END line of its type without a diagnostic.
        /// </summary>
        private EndClauseSyntax? ParseAccessorOwnerEnd(XsSyntaxKind keyword)
        {
            if (CurrentKind != XsSyntaxKind.END || (PeekKind(1) != keyword && PeekKind(1) is not (XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken)))
            {
                return null;
            }
            var end = EatToken();
            var trailing = IsEndOfStatement ? null : EatToken();
            return XsSyntaxFactory.EndClause(end, trailing, EatEndLineEos(end));
        }
    }
}
