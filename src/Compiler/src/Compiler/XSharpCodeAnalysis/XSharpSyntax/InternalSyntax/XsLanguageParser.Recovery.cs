//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Syntax.InternalSyntax;

namespace XSharp.Syntax.InternalSyntax
{
    // Entity level error recovery:
    // - an expected token that is absent is XsGreenToken.Missing(kind) (zero width);
    // - unexpected tokens become SkippedTokensTrivia on the next token (EatEos inside statements, attributes in front of
    //   an entity, see FoldIntoCurrentToken);
    // - resync happens at EOS inside statements and at entity boundaries at the start of a line (IsAtMemberBoundary):
    //   FUNCTION, PROCEDURE, CLASS, METHOD, CONSTRUCTOR, PROPERTY, ACCESS, ASSIGN and the other entity keywords (after
    //   optional attributes and modifiers), and END followed by an entity keyword (END CLASS, END METHOD, ...);
    // - lines that do not start an entity the parser parses become a SkippedEntity (whole lines, up to the next boundary).
    // The diagnostics for these marks are derived from the tree (XSharp.Syntax.XsParseDiagnostics).
    internal sealed partial class XsLanguageParser
    {
        private static readonly bool[] s_modifiers = CreateKindSet(
            // classModifiers, memberModifiers, funcprocModifiers, constructorModifiers and classvarModifiers of XSharp.g4
            XsSyntaxKind.NEW, XsSyntaxKind.PUBLIC, XsSyntaxKind.EXPORT, XsSyntaxKind.PROTECTED, XsSyntaxKind.INTERNAL,
            XsSyntaxKind.PRIVATE, XsSyntaxKind.HIDDEN, XsSyntaxKind.ABSTRACT, XsSyntaxKind.SEALED, XsSyntaxKind.STATIC,
            XsSyntaxKind.UNSAFE, XsSyntaxKind.PARTIAL, XsSyntaxKind.VIRTUAL, XsSyntaxKind.OVERRIDE, XsSyntaxKind.ASYNC,
            XsSyntaxKind.EXTERN, XsSyntaxKind.INSTANCE, XsSyntaxKind.CONST, XsSyntaxKind.INITONLY, XsSyntaxKind.VOLATILE,
            XsSyntaxKind.FIXED,
            // xppclassModifiers FINAL and FREEZE (FINAL CLASS): the lexer gives these kinds in the XPP dialect only (ID elsewhere)
            XsSyntaxKind.FINAL, XsSyntaxKind.FREEZE);

        /// <summary>Modifiers that only start class variables, never a statement (EXPORT, PROTECT, HIDDEN, INSTANCE).</summary>
        private static readonly bool[] s_fieldOnlyModifiers = CreateKindSet(
            XsSyntaxKind.EXPORT, XsSyntaxKind.PROTECTED, XsSyntaxKind.HIDDEN, XsSyntaxKind.INSTANCE);

        /// <summary>Keywords that end an entity after END (END CLASS, END METHOD, END NAMESPACE, ...).</summary>
        private static readonly bool[] s_entityEndKeywords = CreateKindSet(
            XsSyntaxKind.CLASS, XsSyntaxKind.FUNCTION, XsSyntaxKind.PROCEDURE, XsSyntaxKind.METHOD, XsSyntaxKind.ACCESS,
            XsSyntaxKind.ASSIGN, XsSyntaxKind.CONSTRUCTOR, XsSyntaxKind.DESTRUCTOR, XsSyntaxKind.PROPERTY, XsSyntaxKind.NAMESPACE,
            XsSyntaxKind.ENUM, XsSyntaxKind.STRUCTURE, XsSyntaxKind.INTERFACE, XsSyntaxKind.EVENT, XsSyntaxKind.OPERATOR,
            XsSyntaxKind.VOSTRUCT, XsSyntaxKind.UNION, XsSyntaxKind.RECORD);

        internal static bool IsModifier(XsSyntaxKind kind) => InSet(s_modifiers, kind);

        /// <summary>
        /// The token at <paramref name="offset"/> is a modifier, not the name of a class variable: a modifier keyword that is also a
        /// soft keyword is the name when ':=', AS, ',', '[' or the end of the statement follows (PUBLIC STATIC INITONLY abstract := 1
        /// AS INT). ANTLR's classvarModifiers loop stops there: nothing that a modifier starts continues so.
        /// </summary>
        private bool IsModifierAt(int offset)
        {
            var kind = PeekKind(offset);
            return IsModifier(kind)
                && !(IsIdentifierLike(kind) && (PeekKind(offset + 1) is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.AS or XsSyntaxKind.COMMA or XsSyntaxKind.LBRKT
                    || IsEndOfStatementKind(PeekKind(offset + 1))));
        }

        private static bool IsCallingConvention(XsSyntaxKind kind)
            => kind is XsSyntaxKind.CLIPPER or XsSyntaxKind.STRICT or XsSyntaxKind.PASCAL or XsSyntaxKind.ASPEN or XsSyntaxKind.WINCALL
                or XsSyntaxKind.CALLBACK or XsSyntaxKind.FASTCALL or XsSyntaxKind.THISCALL;

        private static bool IsNameLike(XsSyntaxKind kind) => IsIdentifierLike(kind) || IsKeyword(kind);

        /// <summary>A token that can be the name after an entity keyword: not a clause keyword (EXPORT class AS INT is a field, not CLASS AS).</summary>
        private static bool IsEntityName(XsSyntaxKind kind)
            => IsNameLike(kind) && kind is not (XsSyntaxKind.AS or XsSyntaxKind.IS or XsSyntaxKind.INHERIT or XsSyntaxKind.IMPLEMENTS);

        // ---------------------------------------------------------------------------------------------------------
        // Entity boundaries
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>
        /// True while <see cref="ParseMember"/> parses a member of a type (the type member loop, <see cref="ParseTypeMemberInLoop"/>,
        /// also when the incremental parser runs it over the slice of one member): the bodies parsed then are type member
        /// bodies for <see cref="IsAtMemberBoundary"/>. False for the members of the compilation unit and of a namespace.
        /// </summary>
        private bool _inTypeMember;

        /// <summary>
        /// True while <see cref="ParseMember"/> parses a member of a FoxPro class (<see cref="ParseFoxMember"/>, FoxPro dialect only): the
        /// FoxPro member boundary applies to its bodies and to a skipped member (<see cref="IsAtFoxMemberBoundary"/>). A nested type's
        /// member loop calls ParseMember without a FoxPro form and so clears it.
        /// </summary>
        private bool _inFoxClass;

        /// <summary>The number of local function bodies being parsed (<see cref="ParseLocalFunction"/>, nested ones count).</summary>
        private int _localFunctionDepth;

        /// <summary>
        /// True while the body of a LOCAL FUNCTION / LOCAL PROCEDURE is parsed (as <see cref="_inTypeMember"/> for type members): END
        /// FUNCTION, END PROCEDURE, ENDFUNC and ENDPROC then end the local function's body and are no member boundary of the
        /// enclosing entity (<see cref="IsAtMemberBoundary"/>).
        /// </summary>
        internal bool IsInLocalFunctionBody => _localFunctionDepth > 0;

        /// <summary>
        /// True when the line at the cursor starts a new member or closes an entity: END + entity keyword, ENDCLASS (also
        /// behind attribute groups on the same line: [A] END CLASS), attributes (<see cref="AttributesLength"/>), a global
        /// attribute line, [modifiers] entity keyword, or (XPP dialect) an XBase++ visibility section line (EXPORTED:, HIDDEN:, ...)
        /// or an XBase++ method line (<see cref="XppMemberFormAt"/> Method or Property: also SYNC METHOD, DEFERRED METHOD, which
        /// start with no entity keyword or modifier).
        /// With <paramref name="inBody"/> (the terminator of function and method
        /// bodies) a line that starts with modifiers and a name is only a boundary when it cannot be a statement there:
        /// <list type="bullet">
        /// <item>anywhere: it has EXPORT, PROTECT, HIDDEN or INSTANCE;</item>
        /// <item>in the body of a type member (<paramref name="inTypeMember"/>: method, constructor, accessor, operator,
        /// destructor parsed by the type member loop): every such line unless its modifiers are exactly STATIC (STATIC name, a
        /// static local) or, with the memvar option (<see cref="HasMemvarsAt"/>: SupportsMemvars in Ide mode, the compiler's
        /// HasMemVars with its #pragma options in Compiler mode), exactly PRIVATE or PUBLIC without a
        /// type clause (<see cref="HasTypeClauseOnLine"/>; PRIVATE x := 1, a memvar statement). So CONST c,
        /// INTERNAL x, PRIVATE STATIC x, PRIVATE INITONLY x AS T, INITONLY x AS INT and PRIVATE _temp := BYTE[]{1} AS BYTE[] end
        /// the body, as XsParser's memvar exemption needs the modifiers to be exactly Private or Public. Without the memvar option
        /// PRIVATE x := 1 and PUBLIC y end it too: ANTLR reads them as classvars, XsParser as Fields. FoxPro:
        /// foxmemvar takes an AS type, so with the memvar option PRIVATE x AS T is a statement as well, and PUBLIC [ARRAY]
        /// name(dims) is the array statement in every setting (<see cref="IsFoxArrayStatementAt"/>).</item>
        /// </list>
        /// In the body of a top-level FUNCTION/PROCEDURE or of a VO METHOD ... CLASS outside a type, PRIVATE oTest AS TestClass
        /// (R873) and PUBLIC MyPublic AS STRING (R864) are memvar statements (with skipped tokens behind the name): XsParser makes
        /// a modifiers-and-name line a field only when the entity has a type parent that is not the global type
        /// (XsParser.IsStartOfEntity, IsGlobalType).
        /// Inside the body of a local function (<see cref="IsInLocalFunctionBody"/>) END FUNCTION, END PROCEDURE, ENDFUNC and
        /// ENDPROC are no boundary: they end the local function.
        /// For a member of a FoxPro class (<see cref="_inFoxClass"/>) the FoxPro lines of <see cref="IsAtFoxMemberBoundary"/> are
        /// boundaries as well (ENDDEFINE, END DEFINE, ADD OBJECT, IMPLEMENTS; outside a body every FoxPro member line). In the FoxPro
        /// dialect the end line of a FoxPro class is a boundary everywhere: also in the body of a member of a type
        /// nested in a FoxPro class and of a file-level entity, so the nested-type scan, which takes it as the end of the FoxPro class
        /// and of every type in it (<see cref="ScanTypeEnds"/>), sees the line the parse stops at. This differs from XsParser in invalid
        /// code: XsParser's entity-stack pop loop (XsParser.prg:334-357, IsEndOfEntity :1244 gives END DEFINE the kind Class)
        /// closes the innermost Class-kind entity there, so a VO class without END CLASS nested in a FoxPro class is closed and the
        /// FoxPro class stays open; here the nested type ends and the FoxPro class is closed too.
        /// </summary>
        private bool IsAtMemberBoundary(bool inBody, bool inTypeMember)
        {
            if (_inFoxClass ? IsAtFoxMemberBoundary(inBody) : _options.Dialect == XSharpDialect.FoxPro && IsAtFoxClassEnd(out _))
            {
                return true;
            }
            var kind = CurrentKind;
            if (kind == XsSyntaxKind.END)
            {
                var next = PeekKind(1);
                return InSet(s_entityEndKeywords, next) && !(IsInLocalFunctionBody && next is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE);
            }
            if (kind is XsSyntaxKind.ENDFUNC or XsSyntaxKind.ENDPROC)
            {
                return !IsInLocalFunctionBody;
            }
            if (kind == XsSyntaxKind.ENDCLASS)
            {
                return true;
            }
            if (AttributesLength(0) > 0 || IsGlobalAttributeAt(0))
            {
                return true;
            }
            int groups = BracketGroupsEnd(0);
            if (groups > 0 && (PeekKind(groups) == XsSyntaxKind.ENDCLASS || (PeekKind(groups) == XsSyntaxKind.END && InSet(s_entityEndKeywords, PeekKind(groups + 1)))))
            {
                return true;        // [A] END CLASS: an END line with attributes in front of it (EndLineAttributesLength)
            }
            if (_options.Dialect == XSharpDialect.XPP && IsXppVisibility(kind) && PeekKind(1) == XsSyntaxKind.COLON)
            {
                return true;        // an XBase++ visibility section line (XSharp.g4 xppmethodvis): never a statement
            }
            if (_options.Dialect == XSharpDialect.XPP && XppMemberFormAt(groups > 0 ? groups : 0) is XppMemberForm.Method or XppMemberForm.Property)
            {
                return true;        // an XBase++ method line ([ACCESS|ASSIGN] [SYNC|DEFERRED|...] METHOD, xppmethod / xppdeclareMethod): never a statement
            }
            int head = 0;
            bool fieldOnly = false;
            while (IsModifierAt(head))
            {
                fieldOnly |= InSet(s_fieldOnlyModifiers, PeekKind(head));
                head++;
            }
            if (IsEntityKeywordAt(head))
            {
                return true;
            }
            if (inBody && _mode == XsParseMode.Compiler && EndsBodyInCompilerMode(inTypeMember))
            {
                return true;
            }
            if (head == 0 || !IsNameLike(PeekKind(head)) || PeekKind(head) == XsSyntaxKind.LOCAL)
            {
                return false;
            }
            if (!inBody || fieldOnly)
            {
                return true;
            }
            if (!inTypeMember)
            {
                return false;
            }
            // No statement starts with two modifiers (XSharp.g4 localdecl, memvardecl); only STATIC name (a static
            // local) and, with the memvar option, PRIVATE name / PUBLIC name without a type clause (a memvar statement) can be
            // statements here. Without memvars ANTLR has no memvardecl ({HasMemVars}?) and reads such a line as
            // classvars, XsParser as a Field: the line ends the body.
            if (head > 1)
            {
                return true;
            }
            if (IsFoxArrayStatementAt())
            {
                return false;       // FoxPro PUBLIC [ARRAY] name(dims): the array statement ({IsFox}? foxdimvardecl, no memvar condition)
            }
            return PeekKind(0) switch
            {
                XsSyntaxKind.STATIC => false,
                // FoxPro: foxmemvar takes an AS type, so with memvars a typed PRIVATE / PUBLIC line is a statement too
                XsSyntaxKind.PRIVATE or XsSyntaxKind.PUBLIC => !HasMemvarsAtBlockStart() || (HasTypeClauseOnLine(head) && _options.Dialect != XSharpDialect.FoxPro),
                _ => true,
            };
        }

        /// <summary>
        /// Compiler mode only (Ide mode keeps today's trees): the line at the cursor cannot be a statement for ANTLR, so the body ends
        /// in front of it and the line becomes an entity:
        /// <list type="bullet">
        /// <item>STATIC followed by a keyword other than LOCAL, VAR and IMPLIED (STATIC CONST x, STATIC value := 1, STATIC DIM a[2]):
        /// XSharp.g4 localdecl takes STATIC name only with the predicate {!XSharpLexer.IsKeyword(InputStream.La(2))}; ANTLR ends the body
        /// and reads a file-wide STATIC (voglobal) or, in a type, a class variable (probes c03, c10, s01..s07);</item>
        /// <item>outside a type member body, MEMVAR name and PUBLIC name without the memvar option at the start of the enclosing block
        /// (<see cref="HasMemvarsAtBlockStart"/>): no memvardecl ({HasMemVars}?), so ANTLR ends the FUNCTION, PROCEDURE or VO METHOD and
        /// reads a filewidevar (probes c01, c02, s08, s09, s11, s12); in FoxPro the PUBLIC line is the FoxPro file-wide PUBLIC
        /// then (filewidevar {IsFox}?), except PUBLIC [ARRAY] name(dims), the array statement. In a type member body
        /// ANTLR's classmember has no filewidevar: the line stays a statement with its memvar diagnostic, an error either way.</item>
        /// </list>
        /// </summary>
        private bool EndsBodyInCompilerMode(bool inTypeMember)
        {
            var first = PeekKind(0);
            if (first == XsSyntaxKind.STATIC)
            {
                var second = PeekKind(1);
                return IsKeyword(second) && second is not (XsSyntaxKind.LOCAL or XsSyntaxKind.VAR or XsSyntaxKind.IMPLIED);
            }
            if (inTypeMember || first is not (XsSyntaxKind.MEMVAR or XsSyntaxKind.PUBLIC))
            {
                return false;
            }
            return IsFileWideVariableAt(first == XsSyntaxKind.PUBLIC ? 1 : 0) && !HasMemvarsAtBlockStart();
        }

        /// <summary>
        /// The declarator list that starts with the name at <paramref name="nameOffset"/> (up to the EOS of the logical line) has
        /// a type clause: an AS token outside parentheses, brackets and braces anywhere (PRIVATE x := 1 AS INT,
        /// PRIVATE _temp := BYTE[]{1} AS BYTE[]), or an IS token directly behind a declared name or its [dims] (the VO form
        /// name IS struct). An AS inside a bracket pair (PRIVATE a := Foo(x AS INT)) and an IS inside an initializer
        /// (PRIVATE lOk := oObj IS Foo, a type check) do not count. A declared name is the first token or one behind a ',' at
        /// depth 0.
        /// </summary>
        private bool HasTypeClauseOnLine(int nameOffset)
        {
            int depth = 0;
            int afterName = -1;         // the offset where IS would sit behind the last declared name (and its dims)
            for (int i = nameOffset; ; i++)
            {
                var kind = PeekKind(i);
                if (depth == 0 && (i == nameOffset || PeekKind(i - 1) == XsSyntaxKind.COMMA) && IsNameLike(kind))
                {
                    afterName = i + 1;
                    if (PeekKind(afterName) == XsSyntaxKind.LBRKT)
                    {
                        int end = BracketGroupEnd(afterName);
                        afterName = end > afterName ? end : -1;
                    }
                }
                switch (kind)
                {
                    case XsSyntaxKind.EOS:
                    case XsSyntaxKind.EndOfFileToken:
                        return false;
                    case XsSyntaxKind.LPAREN:
                    case XsSyntaxKind.LBRKT:
                    case XsSyntaxKind.LCURLY:
                        depth++;
                        break;
                    case XsSyntaxKind.RPAREN:
                    case XsSyntaxKind.RBRKT:
                    case XsSyntaxKind.RCURLY:
                        if (depth > 0)
                        {
                            depth--;
                        }
                        break;
                    case XsSyntaxKind.AS:
                        if (depth == 0)
                        {
                            return true;
                        }
                        break;
                    case XsSyntaxKind.IS:
                        if (depth == 0 && i == afterName)
                        {
                            return true;
                        }
                        break;
                }
            }
        }

        /// <summary>
        /// The line at the cursor starts with DEFINE and a command-type rule of the rule set claims it (Ide mode with the UDC
        /// oracle; the prefilter first, so a file without a DEFINE rule never asks).
        /// </summary>
        private bool IsClaimedDefineLine()
            => _udc != null && CurrentKind == XsSyntaxKind.DEFINE && _udc.MayClaim(CurrentToken.Text) && AskUdc(_index).Claimed;

        /// <summary>
        /// The token at <paramref name="offset"/> is an entity keyword followed by what that entity needs next (a name, mostly).
        /// Only the name is looked at, so a METHOD, ACCESS or ASSIGN whose name is followed by '.' (explicit interface, XSharp.g4
        /// nameDot) or '&lt;' (type parameters or a generic interface name) is an entity too; CONSTRUCTOR may be followed directly
        /// by its '=&gt;' expression body.
        /// </summary>
        private bool IsEntityKeywordAt(int offset)
        {
            var next = PeekKind(offset + 1);
            switch (PeekKind(offset))
            {
                case XsSyntaxKind.FUNCTION:
                case XsSyntaxKind.PROCEDURE:
                case XsSyntaxKind.CLASS:
                case XsSyntaxKind.METHOD:
                case XsSyntaxKind.ACCESS:
                case XsSyntaxKind.ASSIGN:
                case XsSyntaxKind.PROPERTY:
                case XsSyntaxKind.GLOBAL:
                case XsSyntaxKind.ENUM:
                case XsSyntaxKind.STRUCTURE:
                case XsSyntaxKind.INTERFACE:
                case XsSyntaxKind.DELEGATE:
                case XsSyntaxKind.VOSTRUCT:
                case XsSyntaxKind.UNION:
                case XsSyntaxKind.EVENT:
                    return IsEntityName(next);
                case XsSyntaxKind.DEFINE:
                    // A DEFINE line at the cursor that a command-type rule claims (FoxPro's DEFINE POPUP / BAR / PAD / MENU) is
                    // rewritten by the preprocessor before the compiler's parser sees it: no entity, the body goes on (the statement
                    // parse reads it as a UDC statement)
                    return IsEntityName(next) && !(offset == 0 && IsClaimedDefineLine());
                case XsSyntaxKind.INIT:
                case XsSyntaxKind.EXIT:
                    // XPP style INIT|EXIT FUNCTION|PROCEDURE name (XSharp.g4 funcproc; XsParser takes PROCEDURE only); INIT and EXIT
                    // are ordinary words elsewhere (the EXIT statement, the INIT accessor), so nothing else counts
                    return next is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE && IsEntityName(PeekKind(offset + 2));
                case XsSyntaxKind.RECORD:
                    // RECORD name, RECORD CLASS name, RECORD STRUCTURE name (XSharp.g4 class_, structure_)
                    return next is XsSyntaxKind.CLASS or XsSyntaxKind.STRUCTURE ? IsEntityName(PeekKind(offset + 2)) : IsEntityName(next);
                case XsSyntaxKind.CONSTRUCTOR:
                case XsSyntaxKind.DESTRUCTOR:
                    return next is XsSyntaxKind.LPAREN or XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken or XsSyntaxKind.CLASS or XsSyntaxKind.AS
                        or XsSyntaxKind.UDCSEP || IsCallingConvention(next);
                case XsSyntaxKind.OPERATOR:
                    return next is not (XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.COLON or XsSyntaxKind.DOT or XsSyntaxKind.ALIAS
                        or XsSyntaxKind.LPAREN or XsSyntaxKind.LBRKT or XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken);
                case XsSyntaxKind.DECLARE:
                    // DECLARE METHOD / ACCESS / ASSIGN (vodeclare), and in FoxPro DECLARE [type] name IN dll (foxdll)
                    return next is XsSyntaxKind.METHOD or XsSyntaxKind.ACCESS or XsSyntaxKind.ASSIGN || IsFoxDllAt(offset);
                case XsSyntaxKind.DLL:
                    return next is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE or XsSyntaxKind.METHOD or XsSyntaxKind.ACCESS or XsSyntaxKind.ASSIGN;
                case XsSyntaxKind.BEGIN:
                    return next == XsSyntaxKind.NAMESPACE;
                case XsSyntaxKind.NAMESPACE:
                    // the file-wide NAMESPACE name (XSharp.g4 namespace_)
                    return IsEntityName(next) && offset == 0;
                case XsSyntaxKind.USING:
                    // USING [STATIC] VAR / USING [STATIC] [LOCAL] IMPLIED declare locals (statements, as XsParser.ParseUsing rejects them)
                    if (next == XsSyntaxKind.STATIC)
                    {
                        next = PeekKind(offset + 2);
                    }
                    return IsEntityName(next) && offset == 0 && next is not (XsSyntaxKind.VAR or XsSyntaxKind.IMPLIED or XsSyntaxKind.LOCAL);
                default:
                    return false;
            }
        }

        /// <summary>
        /// Entities that end a type body without its END line (VO classes): FUNCTION, PROCEDURE (also behind INIT or EXIT), DEFINE,
        /// GLOBAL, _DLL, VOSTRUCT, UNION, USING, BEGIN/END NAMESPACE, the file-wide NAMESPACE and END FUNCTION/PROCEDURE. The
        /// file-wide MEMVAR, FIELD and PUBLIC lines (XSharp.g4 filewidevar) are not among them (behind a VO class
        /// PUBLIC name is a field of it, XsParser has no entity for the others and the class range goes on). A multi-line type
        /// keyword (CLASS, RECORD, STRUCTURE, INTERFACE, ENUM) is not one of them: it starts a nested type when the enclosing
        /// type has its END line and ends the enclosing type otherwise (<see cref="OuterTypeHasEnd"/>); a DELEGATE line is
        /// always a member. A file-wide STATIC variable (XSharp.g4 voglobal without GLOBAL) is not one either: behind
        /// a VO class it is a field of that class, as XsParser's parent rule makes it. The member loop of a
        /// namespace does not use this (it ends at END NAMESPACE only).
        /// Decided behind attribute lines (any number, <see cref="AttributesLength"/>), also for the END lines
        /// (<see cref="EndLineAttributesLength"/>): an attribute line above END NAMESPACE inside a type ends the type there.
        /// In the FoxPro dialect also the end line of a FoxPro class, ENDDEFINE or END DEFINE (<see cref="IsAtFoxClassEnd"/>):
        /// it ends a type nested in a FoxPro class (and stops the nested-type scan of such a type) instead of becoming a skipped
        /// member that takes the class's end line; the FoxPro class itself checks its end line first (<see cref="ParseFoxMember"/>).
        /// In the FoxPro dialect also DECLARE ... IN dll (<see cref="IsFoxDllAt"/>), as _DLL (XSharp.g4 foxdll is an
        /// entity, no class member).
        /// </summary>
        private bool IsAtTopLevelOnlyEntity()
        {
            if (_options.Dialect == XSharpDialect.FoxPro && IsAtFoxClassEnd(out _))
            {
                return true;
            }
            int end = EndLineAttributesLength();
            if (PeekKind(end) == XsSyntaxKind.END)
            {
                return PeekKind(end + 1) is XsSyntaxKind.NAMESPACE or XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE;
            }
            int head = AttributesLength(0);
            while (IsModifierAt(head))
            {
                head++;
            }
            switch (PeekKind(head))
            {
                case XsSyntaxKind.FUNCTION:
                case XsSyntaxKind.PROCEDURE:
                case XsSyntaxKind.INIT:
                case XsSyntaxKind.EXIT:
                case XsSyntaxKind.DEFINE:
                case XsSyntaxKind.GLOBAL:
                case XsSyntaxKind.DLL:
                case XsSyntaxKind.VOSTRUCT:
                case XsSyntaxKind.UNION:
                case XsSyntaxKind.USING:
                case XsSyntaxKind.BEGIN:
                case XsSyntaxKind.NAMESPACE:
                    return IsEntityKeywordAt(head);
                case XsSyntaxKind.DECLARE:
                    // FoxPro DECLARE ... IN dll (foxdll): an entity line like _DLL; DECLARE METHOD stays a type member
                    return IsFoxDllAt(head);
                default:
                    return false;
            }
        }

        // ---------------------------------------------------------------------------------------------------------
        // Nested types: does the enclosing type have its END line?
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>The types whose member loop is running (start token index, declaration kind), the innermost last.</summary>
        private readonly List<(int Start, XsSyntaxKind Kind)> _openTypes = new List<(int, XsSyntaxKind)>();

        /// <summary>Memo of <see cref="ScanTypeEnds"/>: start token index of a type -> the type has its END line.</summary>
        private readonly Dictionary<int, bool> _typeHasEnd = new Dictionary<int, bool>();

        /// <summary>The token index of the END keyword (behind attribute lines above it) at which the last
        /// <see cref="ScanTypeEnds"/> closed the type it started from; -1 when that type has no END line.</summary>
        private int _scannedTypeEnd = -1;

        /// <summary>
        /// For a parser over the members of one type only (incremental reparse of a type member, which calls
        /// <see cref="ParseTypeMemberInLoop"/> without the type around it): whether that type has its END line. Null: unknown.
        /// </summary>
        internal bool? EnclosingTypeHasEnd { get; set; }

        /// <summary>
        /// True when <see cref="OuterTypeHasEnd"/> decided at the end of the tokens (a scan ran into the end-of-file token) or
        /// for an unknown <see cref="EnclosingTypeHasEnd"/>: over a truncated token slice (incremental reparse) the answer may differ
        /// from that of the whole text.
        /// </summary>
        internal bool TypeEndScanReachedEnd { get; private set; }

        /// <summary>The number of forward scans <see cref="ScanTypeEnds"/> ran (tests: the scan is memoized).</summary>
        internal int TypeEndScans { get; private set; }

        /// <summary>Sets the answer of <see cref="OuterTypeHasEnd"/> for the type that starts at token <paramref name="start"/> (incremental reparse: known from the old tree).</summary>
        internal void PresetTypeHasEnd(int start, bool hasEnd) => _typeHasEnd[start] = hasEnd;

        /// <summary>
        /// The kind of the multi-line type keyword of the entity that starts at the cursor (after attribute groups, also on a
        /// line of their own, and modifiers): ClassDeclaration (CLASS), RecordDeclaration (RECORD [CLASS]), StructureDeclaration
        /// ([RECORD] STRUCTURE), InterfaceDeclaration, EnumDeclaration; None for any other line. A DELEGATE is a single-line
        /// type: None (it is a member of an enclosing type also when that type has no END line, as in XsParser, which
        /// never pushes a delegate on its entity stack).
        /// <paramref name="attributes"/> is the number of attribute tokens in front of the entity (AttributesLength).
        /// </summary>
        private XsSyntaxKind TypeKeywordAtCursor(out int attributes)
        {
            attributes = AttributesLength(0);
            int head = attributes;
            while (IsModifierAt(head))
            {
                head++;
            }
            if (!IsEntityKeywordAt(head))
            {
                return XsSyntaxKind.None;
            }
            switch (PeekKind(head))
            {
                case XsSyntaxKind.CLASS when _options.Dialect == XSharpDialect.XPP && XppMemberFormAt(attributes) != XppMemberForm.None:
                    // XPP: CLASS METHOD, CLASS VAR, STATIC CLASS METHOD ... are XBase++ class members (CLASS is a member modifier,
                    // XSharp.g4 xppmemberModifiers), no type: the nested-type scans open nothing for them
                    return XsSyntaxKind.None;
                case XsSyntaxKind.CLASS:
                    return XsSyntaxKind.ClassDeclaration;
                case XsSyntaxKind.RECORD:
                    return PeekKind(head + 1) == XsSyntaxKind.STRUCTURE ? XsSyntaxKind.StructureDeclaration : XsSyntaxKind.RecordDeclaration;
                case XsSyntaxKind.STRUCTURE:
                    return XsSyntaxKind.StructureDeclaration;
                case XsSyntaxKind.INTERFACE:
                    return XsSyntaxKind.InterfaceDeclaration;
                case XsSyntaxKind.ENUM:
                    return XsSyntaxKind.EnumDeclaration;
                default:
                    return XsSyntaxKind.None;
            }
        }

        /// <summary>A type whose member loop can hold nested types (an enum has only enum members, see <see cref="SkipEnumBody"/>).</summary>
        private static bool IsTypeOpener(XsSyntaxKind kind)
            => kind is XsSyntaxKind.ClassDeclaration or XsSyntaxKind.RecordDeclaration or XsSyntaxKind.StructureDeclaration or XsSyntaxKind.InterfaceDeclaration;

        /// <summary>What a line inside an enum body is (<see cref="EnumBodyLineAtCursor"/>).</summary>
        private enum EnumBodyLine
        {
            /// <summary>An enum member (also a line that does not parse: it becomes a member with skipped tokens).</summary>
            Member,
            /// <summary>The END line of the enum: END ENUM, END, or END followed by a token that is no entity END keyword.</summary>
            End,
            /// <summary>A line that ends the enum without END line: an entity, END CLASS/FUNCTION/..., ENDCLASS, the end of the file.</summary>
            Boundary,
        }

        /// <summary>
        /// XSharp.g4 315 enum_ / 321 enummember: what the line at the cursor is inside an enum body, decided behind the attribute
        /// groups in front of it (also on lines of their own; <paramref name="attributes"/> is their token count). The parse
        /// (<see cref="ParseEnum"/>) and the nested-type scan (<see cref="SkipEnumBody"/>) both use this, so they agree on where
        /// an enum ends. It reads only the first tokens of the line (attributes, END and the token after it, modifiers, an
        /// entity keyword and the token after it), none of which a member line ever turns into skipped tokens.
        /// </summary>
        private EnumBodyLine EnumBodyLineAtCursor(out int attributes)
        {
            int p = 0;
            while (PeekKind(p) == XsSyntaxKind.LBRKT)
            {
                int end = BracketGroupsEnd(p);
                if (end < 0)
                {
                    break;
                }
                p = end;
                if (PeekKind(p) == XsSyntaxKind.EOS)
                {
                    p++;
                }
            }
            attributes = p;
            var kind = PeekKind(p);
            if (_options.Dialect == XSharpDialect.FoxPro && (kind == XsSyntaxKind.ENDDEFINE || (kind == XsSyntaxKind.END && PeekKind(p + 1) == XsSyntaxKind.DEFINE)))
            {
                return EnumBodyLine.Boundary;       // the end line of a FoxPro class ends an enum in it (IsAtTopLevelOnlyEntity)
            }
            switch (kind)
            {
                case XsSyntaxKind.EndOfFileToken:
                case XsSyntaxKind.ENDCLASS:
                case XsSyntaxKind.ENDFUNC:
                case XsSyntaxKind.ENDPROC:
                    return EnumBodyLine.Boundary;
                case XsSyntaxKind.END:
                    var next = PeekKind(p + 1);
                    return next != XsSyntaxKind.ENUM && InSet(s_entityEndKeywords, next) ? EnumBodyLine.Boundary : EnumBodyLine.End;
            }
            int head = p;
            while (IsModifierAt(head))
            {
                head++;
            }
            if (IsEntityKeywordAt(head))
            {
                return EnumBodyLine.Boundary;
            }
            // modifiers and a name: a field line (IsAtMemberBoundary outside a body)
            return head > p && IsNameLike(PeekKind(head)) && PeekKind(head) != XsSyntaxKind.LOCAL ? EnumBodyLine.Boundary : EnumBodyLine.Member;
        }

        /// <summary>How <see cref="SkipEnumBody"/> left an enum body.</summary>
        private enum EnumBodyExit
        {
            /// <summary>At the end of the tokens or at the limit: the enum is still open there.</summary>
            Open,
            /// <summary>Behind its END line.</summary>
            EndLine,
            /// <summary>At a line that ends it without END line (not consumed).</summary>
            Boundary,
        }

        /// <summary>
        /// The nested-type scan over the body of an enum (the cursor is at the line after the ENUM line): moves behind its END
        /// line, or to the line that ends it without one (<see cref="EnumBodyLineAtCursor"/>, as <see cref="ParseEnum"/>), or to
        /// the end of the tokens or to token <paramref name="limit"/>.
        /// </summary>
        private EnumBodyExit SkipEnumBody(int limit)
        {
            while (_index < limit && !IsAtEnd)
            {
                if (CurrentKind == XsSyntaxKind.EOS)
                {
                    _index++;
                    continue;
                }
                var line = EnumBodyLineAtCursor(out int attributes);
                if (line == EnumBodyLine.Boundary)
                {
                    return EnumBodyExit.Boundary;
                }
                _index += attributes;
                SkipToNextLine();
                if (line == EnumBodyLine.End)
                {
                    return EnumBodyExit.EndLine;
                }
            }
            return EnumBodyExit.Open;
        }

        /// <summary>
        /// XSharp.g4 481 classmember #nestedClass, #nestedStructure, #nestedInterface, #nestedEnum, #nestedDelegate: a type
        /// keyword inside a type body starts a nested type only when the enclosing type (the innermost type whose member loop
        /// runs) has its END line; otherwise it ends the enclosing type (a VO class without END CLASS, or a type whose END line
        /// is missing). Decided by <see cref="ScanTypeEnds"/>, once per type (memoized).
        /// </summary>
        private bool OuterTypeHasEnd()
        {
            if (_openTypes.Count == 0)
            {
                if (EnclosingTypeHasEnd is bool known)
                {
                    return known;
                }
                TypeEndScanReachedEnd = true;
                return false;
            }
            var (start, kind) = _openTypes[_openTypes.Count - 1];
            if (!_typeHasEnd.TryGetValue(start, out bool hasEnd))
            {
                ScanTypeEnds(start, kind);
                hasEnd = _typeHasEnd[start];
            }
            return hasEnd;
        }

        /// <summary>
        /// A forward scan over the line-initial tokens from the type of kind <paramref name="kind"/> that starts at token
        /// <paramref name="start"/> (no token is consumed; disabled text is trivia, so it is skipped). It balances the type
        /// openers (CLASS, RECORD, STRUCTURE, INTERFACE lines, as <see cref="TypeKeywordAtCursor"/>) against their END lines (as
        /// <see cref="IsAtTypeEnd"/> of the innermost open type: an END line of another kind closes nothing, as in the parse, where
        /// it is a skipped member), and stops at the end of the file or at an entity that ends every type
        /// (<see cref="IsAtTopLevelOnlyEntity"/>: FUNCTION, END NAMESPACE, ...); the END FUNCTION / END PROCEDURE line of a local
        /// function is not such an entity (<see cref="LocalFunctionLineAtCursor"/>). Records in the memo, for the type and for every
        /// type opened during the scan, whether its END line was found: one scan answers a whole chain of END-less VO classes or
        /// all nested types of a class, so the scans are linear in the length of the file.
        /// A scan from a FoxPro class (<paramref name="kind"/> FoxClassDeclaration; never opened by a scan, a DEFINE
        /// line stops every scan) follows <see cref="ParseFoxMember"/>: its end line ENDDEFINE / END DEFINE closes it and ends every type
        /// still open in it (<see cref="IsAtTopLevelOnlyEntity"/>), a FoxPro method line or a method end line END FUNCTION / END
        /// PROCEDURE (<see cref="IsAtFoxMethodOrEndLine"/>) ends the types nested in it but not the class, and every other line that
        /// stops a scan stops it. No END CLASS line closes it.
        /// </summary>
        private void ScanTypeEnds(int start, XsSyntaxKind kind)
        {
            TypeEndScans++;
            _scannedTypeEnd = -1;
            bool fox = kind == XsSyntaxKind.FoxClassDeclaration;
            int saved = _index;
            // The local functions opened by LOCAL FUNCTION / LOCAL PROCEDURE lines whose END line was not seen yet. The count is NOT reset
            // at a member boundary (deliberately): the parse ends an END-less local function at the next member line, so a
            // stray END FUNCTION behind it is a line that stops every scan (IsAtTopLevelOnlyEntity) for the parse, while the scan takes it
            // as the local function's END and goes on. The two disagree only on whether a type has an END after such a recovery-only
            // shape; a reset needs its own TypeScanEvents event for the incremental reuse check, which is not worth a shape that never
            // occurs in valid code (no corpus case).
            int localFunctions = 0;
            var open = new List<(int Start, XsSyntaxKind Kind)> { (start, kind) };
            _index = start;
            SkipToNextLine();
            while (true)
            {
                if (IsAtEnd)
                {
                    TypeEndScanReachedEnd = true;
                    break;
                }
                if (CurrentKind == XsSyntaxKind.EOS)
                {
                    _index++;
                    continue;
                }
                var top = open[open.Count - 1];
                if (fox && IsAtFoxClassEnd(out _))
                {
                    _typeHasEnd[start] = true;
                    open.RemoveAt(0);           // the types nested in it stay open: they have no END line (below)
                    break;
                }
                if (top.Kind != XsSyntaxKind.FoxClassDeclaration && IsAtTypeEndLine(top.Kind, out int endAttributes))
                {
                    _typeHasEnd[top.Start] = true;
                    open.RemoveAt(open.Count - 1);
                    if (open.Count == 0)
                    {
                        _scannedTypeEnd = _index + endAttributes;     // the END keyword of the scanned type (ParseTooDeepMember)
                        break;
                    }
                    _index += endAttributes;    // an attribute line above the END line (as the parse, ParseTypeEnd)
                }
                else if (LocalFunctionLineAtCursor() is var local && local != LocalFunctionLine.None && (local == LocalFunctionLine.Start || localFunctions > 0))
                {
                    // the END line of a local function ends it, not the type (as the parse, IsInLocalFunctionBody)
                    localFunctions += local == LocalFunctionLine.Start ? 1 : -1;
                }
                else if (IsAtTopLevelOnlyEntity())
                {
                    if (!fox || !IsAtFoxMethodOrEndLine())
                    {
                        break;
                    }
                    // a method (end) line of the FoxPro class: the types nested in it end there (ParseTypeMemberInLoop), the class goes on
                    while (open.Count > 1)
                    {
                        _typeHasEnd[open[open.Count - 1].Start] = false;
                        open.RemoveAt(open.Count - 1);
                    }
                }
                else
                {
                    var opener = TypeKeywordAtCursor(out int attributes);
                    if (IsTypeOpener(opener))
                    {
                        open.Add((_index + attributes, opener));
                    }
                    _index += attributes;       // attributes on a line of their own: the entity line is the next one
                    if (opener == XsSyntaxKind.EnumDeclaration)
                    {
                        // an enum holds no types: skip its body as the parse reads it (a line that ends it is looked at again)
                        SkipToNextLine();
                        SkipEnumBody(int.MaxValue);
                        continue;
                    }
                }
                SkipToNextLine();
            }
            foreach (var type in open)
            {
                _typeHasEnd[type.Start] = false;
            }
            _index = saved;
        }

        /// <summary>Moves the cursor behind the next EOS (or to the end of file).</summary>
        private void SkipToNextLine()
        {
            while (!IsAtEnd && CurrentKind != XsSyntaxKind.EOS)
            {
                _index++;
            }
            if (!IsAtEnd)
            {
                _index++;
            }
        }

        /// <summary><see cref="TypeScanEvents"/>: a line that stops every scan (<see cref="IsAtTopLevelOnlyEntity"/>).</summary>
        private const int ScanStopEvent = 0;

        /// <summary><see cref="TypeScanEvents"/>: an enum body that ends at its END line.</summary>
        private const int EnumEndLineEvent = int.MinValue;

        /// <summary><see cref="TypeScanEvents"/>: an enum body that ends at a line that ends it without END line (EnumBodyExit.Boundary).</summary>
        private const int EnumEndedByBoundaryEvent = int.MinValue + 1;

        /// <summary><see cref="TypeScanEvents"/>: a LOCAL FUNCTION / LOCAL PROCEDURE line (<see cref="LocalFunctionLine.Start"/>).</summary>
        private const int LocalFunctionStartEvent = int.MinValue + 2;

        /// <summary><see cref="TypeScanEvents"/>: an END FUNCTION / END PROCEDURE line (closes an open local function, else stops the scan).</summary>
        private const int LocalFunctionEndEvent = int.MinValue + 3;

        /// <summary><see cref="TypeScanEvents"/>: an ENDFUNC / ENDPROC line (closes an open local function, else nothing).</summary>
        private const int LocalFunctionOneWordEndEvent = int.MinValue + 4;

        /// <summary><see cref="FoxClassScanEvents"/>: the end line of a FoxPro class (ENDDEFINE, END DEFINE).</summary>
        private const int FoxClassEndEvent = int.MinValue + 5;

        /// <summary><see cref="FoxClassScanEvents"/>: a FoxPro method (end) line, which stops other scans but not one from a FoxPro class.</summary>
        private const int FoxMethodLineEvent = int.MinValue + 6;

        /// <summary><see cref="TypeScanEvents"/>: a line whose look-ahead ran out of the nesting budget.</summary>
        private const int TooDeepLineEvent = int.MinValue + 7;

        /// <summary>
        /// <paramref name="check"/>, a line check of a recovery scan beyond the nesting budget (<see cref="ParseTooDeepBody"/>,
        /// <see cref="ParseTooDeepMember"/>), whose look-ahead counts levels (a FoxPro DECLARE scans its return type,
        /// <see cref="IsFoxDllAt"/>). Out of the budget it answers false (the line is no block end or member boundary and stays in the
        /// run) instead of letting the exception leave the handler.
        /// </summary>
        private bool WithinBudget(System.Func<bool> check)
        {
            int depth = _depth;
            try
            {
                return check();
            }
            catch (NestingTooDeepException)
            {
                _depth = depth;
                return false;
            }
        }

        /// <summary>What a line is for the local functions of the nested-type scan (<see cref="LocalFunctionLineAtCursor"/>).</summary>
        private enum LocalFunctionLine
        {
            /// <summary>Any other line.</summary>
            None,
            /// <summary>[UNSAFE | ASYNC ...] LOCAL FUNCTION | LOCAL PROCEDURE.</summary>
            Start,
            /// <summary>END FUNCTION or END PROCEDURE (without attributes in front of it).</summary>
            End,
            /// <summary>ENDFUNC or ENDPROC (keywords in FoxPro only).</summary>
            OneWordEnd,
        }

        /// <summary>
        /// The line at the cursor for the local functions of the nested-type scan (<see cref="ScanTypeEnds"/>): as in the parse, where
        /// the END line of a local function ends the local function (<see cref="IsInLocalFunctionBody"/>), the scan does not stop at
        /// an END FUNCTION / END PROCEDURE line while a LOCAL FUNCTION / LOCAL PROCEDURE line before it is still open.
        /// </summary>
        private LocalFunctionLine LocalFunctionLineAtCursor()
        {
            switch (CurrentKind)
            {
                case XsSyntaxKind.LOCAL:
                    return PeekKind(1) is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE ? LocalFunctionLine.Start : LocalFunctionLine.None;
                case XsSyntaxKind.UNSAFE:
                case XsSyntaxKind.ASYNC:
                    return LocalFunctionModifiersLength() > 0 ? LocalFunctionLine.Start : LocalFunctionLine.None;
                case XsSyntaxKind.END:
                    return PeekKind(1) is XsSyntaxKind.FUNCTION or XsSyntaxKind.PROCEDURE ? LocalFunctionLine.End : LocalFunctionLine.None;
                case XsSyntaxKind.ENDFUNC:
                case XsSyntaxKind.ENDPROC:
                    return LocalFunctionLine.OneWordEnd;
                default:
                    return LocalFunctionLine.None;
            }
        }

        /// <summary>
        /// Incremental reparse: the lines of tokens [0, <paramref name="end"/>) that <see cref="ScanTypeEnds"/> reacts to, in order
        /// (type openers by kind, END lines by the type kinds they close, entities that stop the scan, enums and how their body
        /// ends). Two token ranges with the same events give every scan that crosses them the same result. The tokens must start
        /// at the beginning of a line. Kinds the scan treats alike give the same event (<see cref="ScanKind"/>: a RECORD opens and
        /// END CLASS, END RECORD and ENDCLASS close what a CLASS does), so swapping them is no change.
        /// </summary>
        internal static List<int> TypeScanEvents(ImmutableArray<XsGreenToken> tokens, int end, CSharpParseOptions options)
            => ScanEvents(tokens, end, options, foxScan: false);

        /// <summary>
        /// Incremental reparse: the lines of tokens [0, <paramref name="end"/>) that the nested-type scan from a
        /// FoxPro class reacts to (<see cref="ScanTypeEnds"/>): the events of <see cref="TypeScanEvents"/>,
        /// with the end line of a FoxPro class and the FoxPro method (end) lines (<see cref="IsAtFoxMethodOrEndLine"/>) as events of
        /// their own. Two token ranges with the same events give every scan from a FoxPro class that crosses them the same answer.
        /// Bounded at the range end on both sides (as <see cref="XppClassScanEvents"/>): the tokens are cut at <paramref name="end"/> and
        /// get an end-of-file token, so no look-ahead behind the last line of the range (attribute lines above an end line) reads the
        /// token after the boundary in the new slice where the relexed old range has its end-of-file token. Empty outside FoxPro.
        /// </summary>
        internal static List<int> FoxClassScanEvents(ImmutableArray<XsGreenToken> tokens, int end, CSharpParseOptions options)
        {
            if (options.Dialect != XSharpDialect.FoxPro)
            {
                return new List<int>();
            }
            if (end < tokens.Length)
            {
                var builder = ImmutableArray.CreateBuilder<XsGreenToken>(end + 1);
                for (int i = 0; i < end; i++)
                {
                    builder.Add(tokens[i]);
                }
                builder.Add(new XsGreenToken(XsSyntaxKind.EndOfFileToken, string.Empty, null, null));
                tokens = builder.MoveToImmutable();
            }
            return ScanEvents(tokens, int.MaxValue, options, foxScan: true);
        }

        /// <summary><see cref="TypeScanEvents"/>, and with <paramref name="foxScan"/> <see cref="FoxClassScanEvents"/> over tokens that end at the range end.</summary>
        private static List<int> ScanEvents(ImmutableArray<XsGreenToken> tokens, int end, CSharpParseOptions options, bool foxScan)
        {
            var events = new List<int>();
            var parser = new XsLanguageParser(tokens, options);
            while (parser._index < end && !parser.IsAtEnd)
            {
                try
                {
                    if (parser.CurrentKind == XsSyntaxKind.EOS)
                    {
                        parser._index++;
                        continue;
                    }
                    if (foxScan && parser.IsAtFoxClassEnd(out int foxAttributes))
                    {
                        events.Add(FoxClassEndEvent);
                        parser._index += foxAttributes;
                        parser.SkipToNextLine();
                        continue;
                    }
                    // an END line, also behind attribute lines above it or attribute groups in front of it (IsAtTypeEndLine): the
                    // old tokens of a range have those attributes folded into the END token, the relexed ones have them as tokens,
                    // both give the same event
                    int endAttributes = parser.EndLineAttributesLength();
                    var closed = parser.PeekKind(endAttributes) is XsSyntaxKind.END or XsSyntaxKind.ENDCLASS ? parser.TypeEndKindAtCursor(endAttributes) : XsSyntaxKind.None;
                    if (closed != XsSyntaxKind.None)
                    {
                        events.Add(-(int)closed);
                        parser._index += endAttributes;
                    }
                    else if (parser.LocalFunctionLineAtCursor() is var local && local != LocalFunctionLine.None)
                    {
                        // the scan's reaction to an END line of a local function depends on the LOCAL FUNCTION lines before it
                        events.Add(local switch
                        {
                            LocalFunctionLine.Start => LocalFunctionStartEvent,
                            LocalFunctionLine.End => LocalFunctionEndEvent,
                            _ => LocalFunctionOneWordEndEvent,
                        });
                    }
                    else if (parser.IsAtTopLevelOnlyEntity())
                    {
                        events.Add(foxScan && parser.IsAtFoxMethodOrEndLine() ? FoxMethodLineEvent : ScanStopEvent);
                    }
                    else
                    {
                        var opener = parser.TypeKeywordAtCursor(out int attributes);
                        if (IsTypeOpener(opener))
                        {
                            events.Add((int)ScanKind(opener));
                        }
                        parser._index += attributes;
                        if (opener == XsSyntaxKind.EnumDeclaration)
                        {
                            // the enum and how its body ends (END line, a line that ends it, or still open at the range end)
                            events.Add((int)opener);
                            parser.SkipToNextLine();
                            var exit = parser.SkipEnumBody(end);
                            if (exit != EnumBodyExit.Open)
                            {
                                events.Add(exit == EnumBodyExit.EndLine ? EnumEndLineEvent : EnumEndedByBoundaryEvent);
                            }
                            continue;
                        }
                    }
                    parser.SkipToNextLine();
                }
                catch (NestingTooDeepException)
                {
                    // A line whose look-ahead runs out of the nesting budget (a FoxPro DECLARE with a type deeper than it) is one event
                    // of its own; the same line gives it on both sides of the comparison
                    events.Add(TooDeepLineEvent);
                    parser._depth = 0;
                    parser.SkipToNextLine();
                }
            }
            return events;
        }

        /// <summary>
        /// Incremental reparse: the tokens of [0, <paramref name="end"/>) that decide the forward scan of
        /// <see cref="IsXppClassAt"/>, in order (ENDCLASS, INLINE, END CLASS, a visibility word followed by ':', each by its own
        /// event). Two token ranges with the same events give every such scan that crosses them the same answer. Empty outside XPP.
        /// </summary>
        internal static List<int> XppClassScanEvents(ImmutableArray<XsGreenToken> tokens, int end, CSharpParseOptions options)
        {
            var events = new List<int>();
            if (options.Dialect != XSharpDialect.XPP)
            {
                return events;
            }
            for (int i = 0; i < end && i < tokens.Length; i++)
            {
                var kind = tokens[i].Kind;
                // bounded at the range end on both sides: behind the last token of the range the new slice has the token after the
                // boundary, the relexed old range its end-of-file token
                var next = i + 1 < end && i + 1 < tokens.Length ? tokens[i + 1].Kind : XsSyntaxKind.EndOfFileToken;
                if (kind is XsSyntaxKind.ENDCLASS or XsSyntaxKind.INLINE)
                {
                    events.Add((int)kind);
                }
                else if (kind == XsSyntaxKind.END && next == XsSyntaxKind.CLASS)
                {
                    events.Add(-(int)XsSyntaxKind.CLASS);
                }
                else if (IsXppVisibility(kind) && next == XsSyntaxKind.COLON)
                {
                    events.Add((int)XsSyntaxKind.COLON);
                }
            }
            return events;
        }

        /// <summary>
        /// The kind of type whose END line starts at token <paramref name="offset"/> from the cursor, as <see cref="IsAtTypeEnd"/>
        /// decides it (<see cref="ScanKind"/>: END CLASS, END RECORD and ENDCLASS give ClassDeclaration), or None.
        /// </summary>
        private XsSyntaxKind TypeEndKindAtCursor(int offset)
            => IsAtTypeEnd(XsSyntaxKind.ClassDeclaration, offset) ? XsSyntaxKind.ClassDeclaration
                : IsAtTypeEnd(XsSyntaxKind.StructureDeclaration, offset) ? XsSyntaxKind.StructureDeclaration
                : IsAtTypeEnd(XsSyntaxKind.InterfaceDeclaration, offset) ? XsSyntaxKind.InterfaceDeclaration
                : XsSyntaxKind.None;

        /// <summary>The kind the nested-type scan treats a type kind as: a record as a class (<see cref="IsAtTypeEnd"/> closes both alike).</summary>
        private static XsSyntaxKind ScanKind(XsSyntaxKind kind) => kind == XsSyntaxKind.RecordDeclaration ? XsSyntaxKind.ClassDeclaration : kind;

        /// <summary>
        /// The offset after the bracket groups ([...][...], nested brackets counted) that start at <paramref name="offset"/>;
        /// <paramref name="offset"/> itself when there is none, -1 when a group is not closed on this line. A VO bracketed string
        /// (BRACKETED_STRING_CONST, XSharp.g4 attributeBlock: String=BRACKETED_STRING_CONST) is a group of one token: VO lexes
        /// [ParamArray] behind '(' or ',' that way (C677); at the start of a line and behind a keyword it stays '['.
        /// </summary>
        private int BracketGroupsEnd(int offset)
        {
            int i = offset;
            while (true)
            {
                var kind = PeekKind(i);
                if (kind == XsSyntaxKind.BRACKETED_STRING_CONST)
                {
                    i++;
                    continue;
                }
                if (kind != XsSyntaxKind.LBRKT)
                {
                    return i;
                }
                i = BracketGroupEnd(i);
                if (i < 0)
                {
                    return -1;
                }
            }
        }

        /// <summary>
        /// The offset after the one bracket group ([...], nested brackets counted; string tokens are opaque) that starts at
        /// <paramref name="offset"/>; <paramref name="offset"/> itself when no group starts there, -1 when it is not closed on
        /// this line.
        /// </summary>
        private int BracketGroupEnd(int offset)
        {
            int i = offset;
            if (PeekKind(i) != XsSyntaxKind.LBRKT)
            {
                return i;
            }
            int depth = 0;
            do
            {
                var kind = PeekKind(i);
                if (kind is XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken)
                {
                    return -1;
                }
                depth += kind == XsSyntaxKind.LBRKT ? 1 : kind == XsSyntaxKind.RBRKT ? -1 : 0;
                i++;
            }
            while (depth > 0);
            return i;
        }

        /// <summary>
        /// The number of tokens of the attribute groups that start at <paramref name="offset"/> and are followed by an entity:
        /// any number of attribute lines of their own ([...][...] EOS; a ';' continuation is trivia, so [A];⏎METHOD is one
        /// line) and the groups on the entity line when a modifier or an entity keyword follows them. The own-line part is
        /// counted also when no entity follows it (the line after it is then not counted); 0 when there are no such groups.
        /// </summary>
        private int AttributesLength(int offset)
        {
            int i = offset + OwnLineAttributesLength(offset, stopAtGlobal: false);
            int end = BracketGroupsEnd(i);
            if (end > i && (IsModifierAt(end) || IsEntityKeywordAt(end)))
            {
                return end - offset;
            }
            return i - offset;
        }

        /// <summary>
        /// The number of tokens of the attribute lines of their own (bracket groups followed by EOS, each with its EOS) that
        /// start at <paramref name="offset"/>. With <paramref name="stopAtGlobal"/> it stops in front of a global attribute line
        /// (<see cref="IsGlobalAttributeAt"/>, a member at file and namespace level).
        /// </summary>
        private int OwnLineAttributesLength(int offset, bool stopAtGlobal)
        {
            int i = offset;
            while (!(stopAtGlobal && IsGlobalAttributeAt(i)))
            {
                int end = BracketGroupsEnd(i);
                if (end <= i || PeekKind(end) != XsSyntaxKind.EOS)
                {
                    break;
                }
                i = end + 1;
            }
            return i - offset;
        }

        /// <summary>
        /// The token count in front of an END line (END ..., ENDCLASS) at the cursor: the attribute lines above it
        /// (<see cref="AttributesLength"/>) and the attribute groups in front of it on its own line ([A] END CLASS). Such
        /// attributes belong to no member; they become skipped tokens on the END line. 0 when there are none; when no END
        /// line follows, the count of the attribute lines (the caller checks the token behind it).
        /// </summary>
        private int EndLineAttributesLength()
        {
            int i = AttributesLength(0);
            int end = BracketGroupsEnd(i);
            return end > i && PeekKind(end) is XsSyntaxKind.END or XsSyntaxKind.ENDCLASS ? end : i;
        }

        /// <summary>
        /// XSharp.g4 globalAttributes: a global attribute line starts at <paramref name="offset"/>: one bracket group whose target
        /// is an ID ([assembly: ...], [module: ...]) followed by EOS or by the end of the file.
        /// </summary>
        private bool IsGlobalAttributeAt(int offset)
        {
            if (PeekKind(offset) != XsSyntaxKind.LBRKT || PeekKind(offset + 1) != XsSyntaxKind.ID || PeekKind(offset + 2) != XsSyntaxKind.COLON)
            {
                return false;
            }
            int end = BracketGroupEnd(offset);
            return end > offset && PeekKind(end) is XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken;
        }

        /// <summary>
        /// The END NAMESPACE line of a namespace starts at the cursor or behind attribute lines (and attribute groups on its own
        /// line, <see cref="EndLineAttributesLength"/>) in front of it; <paramref name="attributes"/> is their token count. A
        /// global attribute line is not looked through: it is a member of the namespace.
        /// </summary>
        private bool IsAtNamespaceEndLine(out int attributes)
        {
            attributes = OwnLineAttributesLength(0, stopAtGlobal: true);
            int end = BracketGroupsEnd(attributes);
            if (end > attributes && PeekKind(end) == XsSyntaxKind.END)
            {
                attributes = end;
            }
            return PeekKind(attributes) == XsSyntaxKind.END && PeekKind(attributes + 1) == XsSyntaxKind.NAMESPACE;
        }

        // ---------------------------------------------------------------------------------------------------------
        // Folding tokens into trivia
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>
        /// Puts consumed tokens into the leading trivia of the current (not yet consumed) token: as one
        /// SkippedTokensTrivia (a syntax error), or, for stray EOS tokens (blank lines, ';'), as plain trivia.
        /// The token array always ends with an end-of-file token, so there is always a token to fold into. The missing tokens in
        /// <paramref name="consumed"/> (the missing EOS of an unclosed block lambda) are removed from the list in place: every caller
        /// passes a list it built for this call and does not use afterwards.
        /// </summary>
        private void FoldIntoCurrentToken(List<XsGreenToken> consumed, bool asSkipped)
        {
            Debug.Assert(_index < _tokens.Length, "the end-of-file token is never consumed before folding");
            consumed.RemoveAll(t => t.IsMissing);   // the missing EOS of an unclosed block lambda (EatToken) has no text
            if (consumed.Count == 0)
            {
                return;
            }
            if (_openCheckpoints > 0)
            {
                _foldLog.Add(new KeyValuePair<int, XsGreenToken>(_index, _tokens[_index]));     // Rewind puts it back
            }
            if (asSkipped)
            {
                _tokens[_index] = AddSkippedTokens(consumed, _tokens[_index]);
                return;
            }
            var trivia = new List<GreenNode>();
            foreach (var token in consumed)
            {
                AddTriviaPieces(trivia, token.LeadingTrivia);
                trivia.Add(new XsGreenTrivia(XsSyntaxKind.EndOfLineTrivia, token.Text));
                AddTriviaPieces(trivia, token.TrailingTrivia);
            }
            _tokens[_index] = PrependTrivia(trivia, _tokens[_index]);
        }

        /// <summary>EOS tokens between entities (blank lines, ';') become trivia of the next token; they are not errors (rule eos of entity).</summary>
        private void SkipBlankLines()
        {
            if (CurrentKind != XsSyntaxKind.EOS)
            {
                return;
            }
            var eos = new List<XsGreenToken>();
            while (CurrentKind == XsSyntaxKind.EOS)
            {
                eos.Add(EatToken());
            }
            FoldIntoCurrentToken(eos, asSkipped: false);
        }

        /// <summary>
        /// Attribute lines of their own (without ';', <see cref="OwnLineAttributesLength"/>): XSharp.g4 has no rule attributes
        /// eos, so they become skipped-tokens trivia (one diagnostic) on the token after them. With
        /// <paramref name="stopAtGlobal"/> a global attribute line (a member at file and namespace level) is not skipped.
        /// </summary>
        private void SkipOwnLineAttributes(bool stopAtGlobal) => SkipAsSkippedTokens(OwnLineAttributesLength(0, stopAtGlobal));

        /// <summary>Consumes the next <paramref name="count"/> tokens as skipped-tokens trivia (one diagnostic) on the token after them.</summary>
        private void SkipAsSkippedTokens(int count)
        {
            if (count <= 0)
            {
                return;
            }
            var skipped = new List<XsGreenToken>(count);
            for (int i = 0; i < count; i++)
            {
                skipped.Add(EatToken());
            }
            FoldIntoCurrentToken(skipped, asSkipped: true);
        }

        // ---------------------------------------------------------------------------------------------------------
        // Skipped entities
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>
        /// A run of whole lines that is not parsed: the current line and the following lines up to the next member
        /// boundary (<see cref="IsAtMemberBoundary"/>). Always consumes at least one token unless at end of file.
        /// <paramref name="attributeLists"/>: the attribute lists parsed in front of the entity (<see cref="ParseAttributeLists"/>);
        /// their tokens become the first tokens of the run.
        /// </summary>
        private SkippedEntitySyntax ParseSkippedEntity(Microsoft.CodeAnalysis.Syntax.InternalSyntax.SyntaxList<AttributeListSyntax> attributeLists = default)
        {
            var tokens = _pool.Allocate<XsGreenToken>();
            foreach (var token in TokensOf(attributeLists))
            {
                tokens.Add(token);
            }
            EatLine(tokens);
            while (!IsAtEnd)
            {
                if (IsAtMemberBoundary(inBody: false, inTypeMember: false))
                {
                    break;
                }
                EatLine(tokens);
            }
            // not via XsSyntaxFactory.SkippedEntity: that one may put the node into the shared green-node cache, and a cached
            // node must not change its flags afterwards (a later cache lookup that hits it fails Debug.Assert(IsCacheable))
            var skipped = new SkippedEntitySyntax(XsSyntaxKind.SkippedEntity, _pool.ToListAndFree(tokens).Node);
            skipped.SetFlags(XsParseDiagnostics.ErrorMark);     // before a parent is built, so that it is inherited upwards
            return skipped;
        }

        /// <summary>
        /// The member at token <paramref name="start"/> whose parse ran out of the nesting budget outside a body (<see cref="ParseMember"/>:
        /// a deep header, field or GLOBAL initializer, or nested namespaces or types beyond <see cref="MaxNestingDepth"/>), without parsing
        /// it: a run of whole lines as <see cref="ParseSkippedEntity"/> takes it (up to the next member boundary outside a body), with two
        /// additions so that the run is the whole member and the file goes on behind it: BEGIN NAMESPACE and END NAMESPACE lines are
        /// balanced (a namespace ends at its own END NAMESPACE, not at the first member in it), and the END line of the member's own entity
        /// keyword (END CLASS, ENDCLASS, END FUNCTION, END PROPERTY, ...) at which the run stops belongs to it. The run becomes a
        /// <see cref="SkippedEntitySyntax"/> with one token that carries it as a <see cref="XsSyntaxKind.NestingTooDeepTrivia"/>
        /// (<see cref="FoldAsTooDeep"/>; XsParseDiagnostics reports the depth XS9002, not the skipped entity's). Nested types beyond the
        /// budget are not balanced: each further type line is a run of its own.
        /// </summary>
        private SkippedEntitySyntax ParseTooDeepMember(int start, int limitIndex)
        {
            Debug.Assert(_index == start && !IsAtEnd);
            int head = AttributesLength(0);
            while (IsModifierAt(head))
            {
                head++;
            }
            var keyword = PeekKind(head);
            if (SkipTooDeepType())
            {
                return TooDeepRun(start, limitIndex);
            }
            int namespaces = 0;
            bool first = true;
            while (!IsAtEnd)
            {
                if (!first)
                {
                    if (IsAtNamespaceEndLine(out _))
                    {
                        if (namespaces == 0)
                        {
                            break;
                        }
                        namespaces--;
                        SkipToNextLine();
                        continue;
                    }
                    if (namespaces == 0 && WithinBudget(() => IsAtMemberBoundary(inBody: false, inTypeMember: false)))
                    {
                        if (IsOwnEndLine(keyword))
                        {
                            SkipToNextLine();
                        }
                        break;
                    }
                }
                if (CurrentKind == XsSyntaxKind.BEGIN && PeekKind(1) == XsSyntaxKind.NAMESPACE)
                {
                    namespaces++;
                }
                first = false;
                SkipToNextLine();
            }
            return TooDeepRun(start, limitIndex);
        }

        /// <summary>The run from token <paramref name="start"/> to the cursor as a skipped entity beyond the budget (<see cref="ParseTooDeepMember"/>).</summary>
        private SkippedEntitySyntax TooDeepRun(int start, int limitIndex)
        {
            var carrier = FoldAsTooDeep(start, limitIndex)!;     // the run has at least the tokens of its first line
            var skipped = new SkippedEntitySyntax(XsSyntaxKind.SkippedEntity, _pool.ToListAndFree(SingleToken(carrier)).Node);
            return skipped;     // the trivia sets the error mark (XsGreenTrivia), inherited upwards
        }

        /// <summary>
        /// When the member at the cursor is a type that can hold nested types (CLASS, RECORD, STRUCTURE, INTERFACE: a header beyond
        /// the budget, or a type nested beyond it), moves the cursor behind the whole type and answers true: with an END line
        /// (<see cref="ScanTypeEnds"/>, the balance the parse uses) behind that END line, so its members and nested types are one run;
        /// without one, to the line that ends it in the parse (the next type keyword line, or a line that ends every type,
        /// <see cref="IsAtTopLevelOnlyEntity"/>; the END line of a local function is none). False, the cursor unchanged, for any other member.
        /// </summary>
        private bool SkipTooDeepType()
        {
            var typeKind = XsSyntaxKind.None;
            int attributes = 0;
            if (!WithinBudget(() => IsTypeOpener(typeKind = TypeKeywordAtCursor(out attributes))))
            {
                return false;
            }
            int typeStart = _index + attributes;
            int saved = _index;
            WithinBudget(() =>
            {
                ScanTypeEnds(typeStart, typeKind);
                return true;
            });
            int end = _scannedTypeEnd;
            _index = saved;     // also when the scan ran out of the budget
            if (end >= 0)
            {
                _index = end;
                SkipToNextLine();
                return true;
            }
            _index = typeStart;
            SkipToNextLine();
            int localFunctions = 0;
            while (!IsAtEnd)
            {
                if (CurrentKind == XsSyntaxKind.EOS)
                {
                    _index++;
                    continue;
                }
                if (LocalFunctionLineAtCursor() is var local && local != LocalFunctionLine.None && (local == LocalFunctionLine.Start || localFunctions > 0))
                {
                    localFunctions += local == LocalFunctionLine.Start ? 1 : -1;
                }
                else if (WithinBudget(IsAtTopLevelOnlyEntity) || WithinBudget(() => TypeKeywordAtCursor(out _) is var kind && (IsTypeOpener(kind) || kind == XsSyntaxKind.EnumDeclaration)))
                {
                    break;
                }
                SkipToNextLine();
            }
            return true;
        }

        /// <summary>The line at the cursor is the END line of an entity with the keyword <paramref name="keyword"/> (<see cref="ParseTooDeepMember"/>).</summary>
        private bool IsOwnEndLine(XsSyntaxKind keyword)
        {
            switch (CurrentKind)
            {
                case XsSyntaxKind.END:
                    return PeekKind(1) == keyword && keyword != XsSyntaxKind.None;
                case XsSyntaxKind.ENDCLASS:
                    return keyword == XsSyntaxKind.CLASS;
                case XsSyntaxKind.ENDFUNC:
                    return keyword == XsSyntaxKind.FUNCTION;
                case XsSyntaxKind.ENDPROC:
                    return keyword == XsSyntaxKind.PROCEDURE;
                case XsSyntaxKind.ENDDEFINE:
                    return keyword == XsSyntaxKind.DEFINE;
                default:
                    return false;
            }
        }

        private SyntaxListBuilder<XsGreenToken> SingleToken(XsGreenToken token)
        {
            var tokens = _pool.Allocate<XsGreenToken>();
            tokens.Add(token);
            return tokens;
        }

        /// <summary>The tokens of <paramref name="attributeLists"/> with text (missing tokens are left out), in order.</summary>
        private static List<XsGreenToken> TokensOf(Microsoft.CodeAnalysis.Syntax.InternalSyntax.SyntaxList<AttributeListSyntax> attributeLists)
        {
            var tokens = new List<XsGreenToken>();
            for (int i = 0; i < attributeLists.Count; i++)
            {
                AddTokens(attributeLists[i]!, tokens);
            }
            return tokens;
        }

        /// <summary>
        /// Attribute lists that <see cref="ParseAttributeLists"/> consumed in front of an entity that takes none (BEGIN NAMESPACE,
        /// GLOBAL USING): their tokens become skipped-tokens trivia (one diagnostic) on the current token, so no text is lost.
        /// </summary>
        private void FoldAttributeListsAsSkipped(Microsoft.CodeAnalysis.Syntax.InternalSyntax.SyntaxList<AttributeListSyntax> attributeLists)
        {
            if (attributeLists.Count > 0)
            {
                FoldIntoCurrentToken(TokensOf(attributeLists), asSkipped: true);
            }
        }

        /// <summary>
        /// The tokens of <paramref name="root"/> with text (missing tokens are left out), in order. An explicit stack instead of
        /// recursion: a long operator chain in an attribute argument nests one node per operand.
        /// </summary>
        private static void AddTokens(GreenNode root, List<XsGreenToken> tokens)
        {
            var stack = new Stack<GreenNode>();
            stack.Push(root);
            while (stack.Count > 0)
            {
                var node = stack.Pop();
                if (node is XsGreenToken token)
                {
                    if (!token.IsMissing || token.FullWidth > 0)
                    {
                        tokens.Add(token);
                    }
                    continue;
                }
                for (int i = node.SlotCount - 1; i >= 0; i--)
                {
                    var child = node.GetSlot(i);
                    if (child != null)
                    {
                        stack.Push(child);      // the first child on top: text order
                    }
                }
            }
        }

        /// <summary>Consumes the tokens up to and including the next EOS (at least one token unless at end of file).</summary>
        private void EatLine(SyntaxListBuilder<XsGreenToken> tokens)
        {
            while (!IsAtEnd)
            {
                var token = EatToken();
                tokens.Add(token);
                if (token.Kind == XsSyntaxKind.EOS)
                {
                    break;
                }
            }
        }
    }
}
