//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using static XSharp.Syntax.Ide.XsParserConventions;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// Builds <see cref="IdeFile.LocalsByEntity"/>: the locals of every member, as the language service gets them
    /// (MemberExtensions.GetLocals: SourceWalker.ParseLocals on the member's source, XsParser.Parse with lLocals), keyed by
    /// the member's <see cref="IdeKeys.EntityKey"/>. Every entity whose Kind has a body (Kind.HasBody) gets a key, also
    /// when it has no locals, as in the XsParserBaseline dump.
    /// </summary>
    /// <remarks>
    /// Mirrored from XsParser (ParseDeclarationStatement, ParseLocalVar, ParseImpliedVar, ParseForLocalDeclaration):
    /// <list type="bullet">
    /// <item>LOCAL / STATIC LOCAL: one local per declarator; Name, TypeName (AS or IS type as ParseTypeName writes it),
    /// IsArray (DIM, a [dims] suffix, or a type ending in ']'), Expression (the initializer's text). A declarator without a
    /// type takes the type of the next typed declarator of the statement; the trailing ones get the dialect's missing type
    /// (OBJECT in Core, USUAL otherwise).</item>
    /// <item>VAR / LOCAL IMPLIED / IMPLIED: TypeName "$VAR$" (XLiterals.VarType), LocalKind Var.</item>
    /// <item>FOR VAR i := a TO b / FOREACH VAR x IN c: LocalKind Var, TypeName and Expression both the text after := or IN
    /// up to the end of the line (ParseExpressionAsTokens does not stop at TO or STEP). FOR LOCAL i := ...: LocalKind As,
    /// the dialect's missing type, the span starts at LOCAL; FOR LOCAL i := e AS T: TypeName T, Expression e (see
    /// <see cref="AddFor"/>). FOREACH x AS T IN c: TypeName T, no Expression.</item>
    /// <item>USING VAR / USING [LOCAL] IMPLIED (ParseUsingDeclarationStatement): as VAR. IS T VAR x and OUT VAR x / OUT x AS T
    /// (ParseForInlineLocals): see <see cref="AddPattern"/> and <see cref="AddOutArgument"/>.</item>
    /// <item>Spans as GetSourceInfo(start, LastToken): from the declarator's first token (CONST / DIM / the name) to its last
    /// token, with an inclusive end column (see <see cref="XsParserConventions.TokenRangeSpan"/>).</item>
    /// <item>Block lambdas and multi-line codeblocks (XSharp.g4 codeblockCode: eos statementBlock): XsParser reads the
    /// statements line by line, so a declaration with one gets the text of its first line as expression and span (see
    /// <see cref="XsParserConventions.LineTokens"/>), and the declarations inside the block are locals of the enclosing member (the
    /// tree walk below reaches them through the lambda). Q64, not reproduced: XsParser loses the AS type behind the closing '}'
    /// (LOCAL g := { =&gt; ... } AS T gets the dialect's missing type); the adapter keeps T.</item>
    /// </list>
    /// Not reproduced: Q2, LOCAL x IS T is LocalKind Is here (XsParser leaves As); Q10, the offsets are
    /// the token offsets (SourceWalker.ParseLocals adds one). CATCH x [AS T]: see <see cref="AddCatch"/>; RECOVER USING x
    /// declares no local (its name must be declared already, XsParser adds none either). CASE x AS T of a SWITCH: see
    /// <see cref="AddTypeCase"/>; Q55, BEGIN USING / BEGIN FIXED declarations: see <see cref="AddBlockDeclaration"/>. XsParser
    /// finds IS T VAR x and OUT VAR x only on the lines it scans with ParseForInlineLocals (not on LOCAL, VAR, FOR or FOREACH
    /// lines, and a line with OUT declares nothing else); the adapter declares every designation of the tree, as the compiler
    /// does. FIELD statements: see <see cref="AddFieldStatement"/>; MEMVAR / PARAMETERS / PRIVATE / PUBLIC statements declare
    /// locals only when the tree was parsed with the memvar option, as in XsParser (<see cref="AddMemvars"/>). The FoxPro
    /// declaration statements (LPARAMETERS, the FoxPro memvar statement, DIMENSION / DECLARE / PUBLIC [ARRAY] / LOCAL ARRAY): see
    /// <see cref="AddFoxDimension"/> and the region in front of it. The locals of the
    /// multi-line accessors of a property or event belong to that member, with the implicit Value local of every SET, INIT,
    /// ADD and REMOVE accessor (<see cref="AccessorLocals"/>). Operators and destructors have a body like methods. The locals of
    /// a LOCAL FUNCTION / LOCAL PROCEDURE belong to its LocalFunc / LocalProc entity, not to the member around it (Q59, see
    /// <see cref="Locals"/>); its parameters are no locals, as for every member.
    /// </remarks>
    internal sealed class LocalBuilder
    {
        /// <summary>XLiterals.VarType, the TypeName of an implied local declared with VAR.</summary>
        private const string VarType = "$VAR$";

        /// <summary>The Kind names for which Kind.HasBody() is true (ExtensionMethods.prg).</summary>
        private static readonly HashSet<string> s_kindsWithBody = new HashSet<string>(StringComparer.Ordinal)
        {
            "Function", "Procedure", "Method", "Access", "Assign", "Property", "Event", "Operator", "Constructor", "Destructor", "LocalFunc",
            "LocalProc",
        };

        private readonly SourceText _text;
        private readonly string _missingType;

        /// <summary>The tree was parsed with the memvar option (XsParser.SupportsMemVars: ParseOptions.SupportsMemvars).</summary>
        private readonly bool _supportsMemvars;

        private LocalBuilder(SourceText text, string dialect, bool supportsMemvars)
        {
            _text = text;
            _missingType = MissingLocalType(dialect);
            _supportsMemvars = supportsMemvars;
        }

        /// <param name="entities">The entities built for the tree (<see cref="EntityBuilder"/>), in document order.</param>
        /// <param name="dialect">The dialect name of <see cref="IdeOptions.Dialect"/>.</param>
        public static Dictionary<string, List<IdeLocal>> Build(XsSyntaxTree tree, List<IdeEntity> entities, string dialect)
        {
            var result = new Dictionary<string, List<IdeLocal>>(StringComparer.Ordinal);
            var keyByStart = new Dictionary<int, string>();
            var typeByStart = new Dictionary<int, string>();
            var counts = new Dictionary<string, int>(StringComparer.Ordinal);
            foreach (var e in entities)
            {
                var prefix = (e.ParentPath ?? "") + "|" + (e.Kind ?? "") + "|" + (e.Name ?? "");
                counts.TryGetValue(prefix, out int occurrence);
                counts[prefix] = occurrence + 1;
                if (!s_kindsWithBody.Contains(e.Kind ?? ""))
                {
                    continue;
                }
                var key = IdeKeys.EntityKey(e, occurrence);
                result[key] = new List<IdeLocal>();
                if (e.Span != null && !keyByStart.ContainsKey(e.Span.Start))
                {
                    keyByStart[e.Span.Start] = key;
                    typeByStart[e.Span.Start] = e.TypeName;
                }
            }

            var builder = new LocalBuilder(tree.Text, dialect, tree.Options.SupportsMemvars);
            // the members are not inside statement blocks; do not walk the bodies twice
            foreach (var node in tree.Root.DescendantNodes(n => !(n is StatementBlockSyntax)))
            {
                StatementBlockSyntax body;
                switch (node)
                {
                    case FunctionDeclarationSyntax function:
                        body = function.Body;
                        break;
                    case MethodDeclarationSyntax method:
                        body = method.Body;
                        break;
                    case ConstructorDeclarationSyntax constructor:
                        body = constructor.Body;
                        break;
                    case OperatorDeclarationSyntax operatorNode:
                        body = operatorNode.Body;
                        break;
                    case DestructorDeclarationSyntax destructor:
                        body = destructor.Body;
                        break;
                    case XppInlineMethodSyntax inline:
                        body = inline.Body;
                        break;
                    case XppMethodSyntax xppMethod:
                        body = xppMethod.Body;
                        break;
                    case FoxMethodSyntax foxMethod:
                        body = foxMethod.Body;
                        break;
                    case FoxMainProgramSyntax mainProgram:
                        body = mainProgram.Body;    // its locals under its Function entity
                        break;
                    case PropertyDeclarationSyntax property:
                        builder.AddAccessorLocals(node, property.Accessors, keyByStart, typeByStart, result);
                        builder.AddInitializerLocals(node, property.Initializer, keyByStart, result);
                        continue;
                    case EventDeclarationSyntax eventNode:
                        builder.AddAccessorLocals(node, eventNode.Accessors, keyByStart, typeByStart, result);
                        continue;
                    default:
                        continue;
                }
                if (body != null && keyByStart.TryGetValue(node.GetFirstToken().SpanStart, out var key))
                {
                    result[key].AddRange(builder.Locals(body));
                }
            }
            // the local functions found in the bodies (and in their own bodies): their locals under their LocalFunc / LocalProc entity
            for (int i = 0; i < builder._localFunctions.Count; i++)
            {
                var localFunction = builder._localFunctions[i];
                var locals = builder.Locals(localFunction.Body);
                if (keyByStart.TryGetValue(localFunction.GetFirstToken().SpanStart, out var key))
                {
                    result[key].AddRange(locals);
                }
            }
            return result;
        }

        /// <summary>The LOCAL FUNCTION / LOCAL PROCEDURE statements <see cref="Locals"/> met, whose locals are not yet built.</summary>
        private readonly List<LocalFunctionStatementSyntax> _localFunctions = new List<LocalFunctionStatementSyntax>();

        /// <summary>The accessor locals of a property or event (<paramref name="member"/>), added under the member's key.</summary>
        private void AddAccessorLocals(SyntaxNode member, SyntaxList<AccessorDeclarationSyntax> accessors, Dictionary<int, string> keyByStart,
            Dictionary<int, string> typeByStart, Dictionary<string, List<IdeLocal>> result)
        {
            int start = member.GetFirstToken().SpanStart;
            if (keyByStart.TryGetValue(start, out var key))
            {
                result[key].AddRange(AccessorLocals(accessors, typeByStart[start]));
            }
        }

        /// <summary>
        /// The locals of the block lambdas and multi-line codeblocks in a property's initializer (<c>PROPERTY P AS T AUTO GET SET :=
        /// T{{ =&gt; ... }}</c>), added under the property's key, as the block lambdas of a member body belong to the member
        /// (XsParser's locals pass reads the property's text and has them).
        /// </summary>
        private void AddInitializerLocals(SyntaxNode member, ExpressionSyntax initializer, Dictionary<int, string> keyByStart,
            Dictionary<string, List<IdeLocal>> result)
        {
            if (initializer == null || !keyByStart.TryGetValue(member.GetFirstToken().SpanStart, out var key))
            {
                return;
            }
            // the outermost statement blocks; Locals walks the ones nested in them
            foreach (var block in initializer.DescendantNodes(n => !(n is StatementBlockSyntax)).OfType<StatementBlockSyntax>())
            {
                result[key].AddRange(Locals(block));
            }
        }

        /// <summary>
        /// The locals of the multi-line accessors of a property (or event), in document order, all keyed by their member: per
        /// SET, INIT, ADD and REMOVE accessor the implicit Value local, then the locals of its body. XsParser.ParseBlockStart
        /// adds Value when an accessor block starts (also for SET =&gt; expr): TypeName the member's type, its span from the
        /// accessor keyword to the token after it (Lt1..Lt2: the EOS or the '=&gt;'). Line accessors (on the header line) get
        /// none, as XsParser does not parse the header line as a block start.
        /// </summary>
        private List<IdeLocal> AccessorLocals(SyntaxList<AccessorDeclarationSyntax> accessors, string typeName)
        {
            var result = new List<IdeLocal>();
            foreach (var accessor in accessors)
            {
                if (accessor.Kind() != XsSyntaxKind.GetAccessorDeclaration && Present(accessor.Keyword))
                {
                    var next = accessor.Keyword.GetNextToken();
                    result.Add(new IdeLocal
                    {
                        Name = "Value",
                        TypeName = typeName,
                        LocalKind = "As",
                        Span = TokenRangeSpan(_text, accessor.Keyword, next.RawKind != 0 ? next : accessor.Keyword),
                    });
                }
                if (accessor.Body != null)
                {
                    result.AddRange(Locals(accessor.Body));
                }
            }
            return result;
        }

        /// <summary>
        /// The locals of a member body, in document order. The body of a local function is not part of it: its locals belong to
        /// the local function (Q59, not reproduced: XsParser's locals pass reads the member's whole source text, so the member
        /// also gets the locals of its local functions); the local function is queued in <see cref="_localFunctions"/>.
        /// </summary>
        private List<IdeLocal> Locals(StatementBlockSyntax body)
        {
            var result = new List<IdeLocal>();
            foreach (var node in body.DescendantNodes(n => !(n is LocalFunctionStatementSyntax)))
            {
                switch (node)
                {
                    case LocalFunctionStatementSyntax localFunction:
                        _localFunctions.Add(localFunction);
                        break;
                    case LocalDeclarationStatementSyntax declaration:
                        AddDeclaration(declaration, result);
                        break;
                    case ForStatementSyntax forStatement:
                        AddFor(forStatement, result);
                        break;
                    case ForeachStatementSyntax foreachStatement:
                        AddForeach(foreachStatement, result);
                        break;
                    case CatchClauseSyntax catchClause:
                        AddCatch(catchClause, result);
                        break;
                    case SwitchSectionSyntax section when section.Kind() == XsSyntaxKind.TypeCaseSwitchSection:
                        AddTypeCase(section, result);
                        break;
                    case VariableDeclarationSyntax declaration:
                        AddBlockDeclaration(declaration, result);
                        break;
                    case IsPatternExpressionSyntax pattern:
                        AddPattern(pattern, result);
                        break;
                    case ArgumentSyntax argument:
                        AddOutArgument(argument, result);
                        break;
                    case DeclarationExpressionSyntax declaration:
                        AddDesignation(declaration, result);
                        break;
                    case FieldStatementSyntax field:
                        AddFieldStatement(field, result);
                        break;
                    case MemvarDeclarationStatementSyntax memvar when _supportsMemvars:
                        AddMemvars(memvar, result);
                        break;
                    case FoxLParametersStatementSyntax lparameters:
                        AddFoxLParameters(lparameters, result);
                        break;
                    case FoxMemvarDeclarationStatementSyntax foxMemvar when _supportsMemvars:
                        AddFoxMemvars(foxMemvar, result);
                        break;
                    case FoxDimensionStatementSyntax dimension:
                        AddFoxDimension(dimension, result);
                        break;
                    case UdcStatementSyntax udc:
                        AddUdcLocal(udc, result);
                        break;
                }
            }
            return result;
        }

        /// <summary>
        /// XsParser.ParseFieldStatement (in every dialect, with or without memvars): one local per name of FIELD a, b [IN alias],
        /// TypeName USUAL (XLiterals.UsualType, also in Core), LocalKind As, no expression; all names share the span from FIELD to
        /// the last token of the statement (GetSourceInfo(start, LastToken): the alias, or the last name). Without a first name
        /// XsParser declares nothing (IsId(La1) fails).
        /// </summary>
        private void AddFieldStatement(FieldStatementSyntax node, List<IdeLocal> result)
            => AddSharedSpanLocals(node.FieldKeyword, node.Eos, node.Fields.Select(f => f.Identifier).ToList(), result);

        /// <summary>
        /// The locals of a statement whose names all share its span (XsParser.ParseFieldStatement, ParseMemvarDeclarationStatement):
        /// one per present name, TypeName USUAL, LocalKind As, no expression, the span from <paramref name="keyword"/> to the last
        /// token before <paramref name="eos"/> (GetSourceInfo(start, LastToken)). Without a first name XsParser declares nothing
        /// (IsId(La1) fails).
        /// </summary>
        private void AddSharedSpanLocals(SyntaxToken keyword, SyntaxToken eos, List<SyntaxToken> names, List<IdeLocal> result)
        {
            if (names.Count == 0 || !Present(names[0]))
            {
                return;
            }
            var last = eos.GetPreviousToken();
            var end = last.RawKind != 0 && last.SpanStart >= keyword.SpanStart ? last : keyword;
            foreach (var name in names)
            {
                if (Present(name))
                {
                    // one IdeSpan per local: the names share the values, not the object
                    result.Add(new IdeLocal { Name = Clean(name), TypeName = UsualType, LocalKind = "As", Span = TokenRangeSpan(_text, keyword, end) });
                }
            }
        }

        /// <summary>
        /// The memvar statements, only when the tree was parsed with the memvar option (XsParser.ParseStatement calls
        /// ParseXBaseDeclarationStatement only with SupportsMemVars; without it these lines declare nothing, as the goldens of
        /// XsParserBaseline show, which parses without memvars). MEMVAR / PARAMETERS (ParseMemvarDeclarationStatement): one local
        /// per name, TypeName USUAL, LocalKind As, all names with the span from the keyword to the last name. PRIVATE / PUBLIC
        /// (ParseMemvarAllocationStatement, ParseXBaseVar): one local per variable, TypeName USUAL, LocalKind As, IsArray with
        /// [dims], Expression the initializer's text, the span from the variable's first token ('&amp;' or the name) to its last.
        /// </summary>
        private void AddMemvars(MemvarDeclarationStatementSyntax node, List<IdeLocal> result)
        {
            var variables = node.Variables;
            if (node.Keyword.Kind() is not (XsSyntaxKind.PRIVATE or XsSyntaxKind.PUBLIC))
            {
                // MEMVAR / PARAMETERS (ParseMemvarDeclarationStatement)
                AddSharedSpanLocals(node.Keyword, node.Eos, variables.Select(v => v.Identifier).ToList(), result);
                return;
            }
            foreach (var v in variables)
            {
                if (!Present(v.Identifier))
                {
                    continue;
                }
                var first = Present(v.AmpToken) ? v.AmpToken : v.Identifier;
                var last = v.GetLastToken();
                result.Add(new IdeLocal
                {
                    Name = Clean(v.Identifier),
                    TypeName = UsualType,
                    LocalKind = "As",
                    IsArray = Present(v.OpenBracketToken),
                    Expression = LineText(v.Initializer),
                    Span = TokenRangeSpan(_text, first, Present(last) ? LastOnLine(v.Initializer, last) : v.Identifier),
                });
            }
        }

        // ---- the FoxPro declaration statements ----
        //
        // Each variable gets the shape XsParser's routine for that statement gives it (ParseMemvarDeclarationStatement for LPARAMETERS,
        // PARAMETERS and MEMVAR; ParseXBaseVar for PRIVATE and PUBLIC; ParseLocalVar for LOCAL [ARRAY]; ParseDimensionVar with ParseArraySub /
        // ParseArraySubFox for DIMENSION and DECLARE), and the memvar condition is XsParser's (ParseStatement: LPARAMETERS and LOCAL always,
        // the others only with SupportsMemVars). Not as XsParser (quirk Q109 of the differential runner; XsParser's nameless
        // DIMENSION local is the generic allowlist entry for unnamed locals): XsParser stops
        // reading the line at the first token its routine does not read (an AS clause or '(' dims for the name lists and ParseXBaseVar, '('
        // dims for ParseLocalVar, ARRAY behind PUBLIC, the M. prefix, a '&' or member name in DIMENSION), so the variables behind it are
        // lost there and the adapter declares them; a typed LPARAMETERS parameter keeps its type (the compiler and FoxPro's IntelliSense use
        // it; XsParser stops at the AS); in the name lists and in the array statements a '&' name and a member array (DIMENSION
        // this.aRows(10)) declare no local (XsParser: a stop, or a nameless ARRAY local in DIMENSION), while PRIVATE / PUBLIC &name declares
        // name as ParseXBaseVar does; an M. name is the name behind the prefix.

        /// <summary>
        /// LPARAMETERS (ParseMemvarDeclarationStatement, every memvar setting): one local per name, TypeName the AS type (R10, see above) or
        /// USUAL, LocalKind As, all with the span from the keyword to the last name.
        /// </summary>
        private void AddFoxLParameters(FoxLParametersStatementSyntax node, List<IdeLocal> result)
            => AddFoxNameList(node.Keyword, node.Parameters, typed: true, result);

        /// <summary>
        /// The FoxPro memvar statement with the memvar option: MEMVAR and PARAMETERS as LPARAMETERS but always USUAL (ParseMemvarDeclarationStatement);
        /// PRIVATE and PUBLIC per variable as ParseXBaseVar: USUAL (the compiler ignores the AS type of a memvar), Expression the
        /// initializer's text, the span from the '&amp;' or the name to the initializer (the AS clause is not part of it). ParseXBaseVar reads
        /// the '&amp;' (Expect(AMP)), so a macro name declares a local of that name, as in XsParser (and in the Core form, AddMemvars).
        /// </summary>
        private void AddFoxMemvars(FoxMemvarDeclarationStatementSyntax node, List<IdeLocal> result)
        {
            if (node.Keyword.Kind() is not (XsSyntaxKind.PRIVATE or XsSyntaxKind.PUBLIC))
            {
                AddFoxNameList(node.Keyword, node.Variables, typed: false, result);
                return;
            }
            foreach (var v in node.Variables)
            {
                if (!Present(v.Identifier))
                {
                    continue;
                }
                var first = Present(v.AmpToken) ? v.AmpToken : v.Identifier;
                var last = v.Initializer != null ? v.Initializer.GetLastToken() : v.Identifier;
                result.Add(new IdeLocal
                {
                    Name = Clean(v.Identifier),
                    TypeName = UsualType,
                    LocalKind = "As",
                    Expression = LineText(v.Initializer),
                    Span = TokenRangeSpan(_text, first, Present(last) ? LastOnLine(v.Initializer, last) : v.Identifier),
                });
            }
        }

        /// <summary>
        /// The name lists of LPARAMETERS, PARAMETERS and MEMVAR (ParseMemvarDeclarationStatement): one local per present name ('&amp;' names
        /// declare none), the span from the keyword to the last present name of the statement (GetSourceInfo(start, LastToken) after the
        /// last name); with <paramref name="typed"/> the AS type of a name is its TypeName.
        /// </summary>
        private void AddFoxNameList(SyntaxToken keyword, SeparatedSyntaxList<FoxMemvarSyntax> variables, bool typed, List<IdeLocal> result)
        {
            var names = variables.Where(v => Present(v.Identifier) && !Present(v.AmpToken)).ToList();
            if (names.Count == 0)
            {
                return;
            }
            var end = names[names.Count - 1].Identifier;
            foreach (var v in names)
            {
                result.Add(new IdeLocal
                {
                    Name = Clean(v.Identifier),
                    TypeName = typed && v.TypeDecl != null ? NonEmptyType(TypeText(_text, v.TypeDecl.Type)) : UsualType,
                    LocalKind = "As",
                    Span = TokenRangeSpan(_text, keyword, end),
                });
            }
        }

        private static string NonEmptyType(string type) => type.Length == 0 ? UsualType : type;

        /// <summary>
        /// The FoxPro array statements. DIMENSION / DECLARE with the memvar option (ParseFoxProDim, ParseDimensionVar): TypeName the AS type
        /// (without OF) or ARRAY, IsArray only with a type, the span from the name to the type or the closing bracket. PUBLIC [ARRAY] with the
        /// memvar option (ParseXBaseVar): USUAL, IsArray for '[' dims, the span from the name to the ']' (ParseArraySub reads no '(' dims:
        /// the name only). LOCAL ARRAY in every setting (ParseLocalVar behind the skipped ARRAY): as a LOCAL with '[' dims (the dialect's
        /// missing type or the AS type, copied forward to the untyped ones before it), a '(' dims array as the name only. The expression
        /// form and '&amp;' names declare none.
        /// </summary>
        private void AddFoxDimension(FoxDimensionStatementSyntax node, List<IdeLocal> result)
        {
            var keyword = node.Keyword.Kind();
            if (keyword != XsSyntaxKind.LOCAL && !_supportsMemvars)
            {
                return;
            }
            var untyped = new List<IdeLocal>();
            foreach (var v in node.Variables)
            {
                if (!Present(v.Identifier) || Present(v.AmpToken))
                {
                    continue;
                }
                bool brackets = v.OpenToken.Kind() == XsSyntaxKind.LBRKT;
                var close = Present(v.CloseToken) ? v.CloseToken : v.Identifier;
                var type = v.TypeDecl != null ? TypeText(_text, v.TypeDecl.Type) : "";
                var local = new IdeLocal { Name = Clean(v.Identifier), LocalKind = "As" };
                switch (keyword)
                {
                    case XsSyntaxKind.DIMENSION:
                    case XsSyntaxKind.DECLARE:
                        local.TypeName = type.Length == 0 ? "ARRAY" : type;
                        local.IsArray = type.Length > 0;
                        local.Span = TokenRangeSpan(_text, v.Identifier, type.Length > 0 ? v.TypeDecl.Type.GetLastToken() : close);
                        break;
                    case XsSyntaxKind.PUBLIC:
                        local.TypeName = UsualType;
                        local.IsArray = brackets;
                        local.Span = TokenRangeSpan(_text, v.Identifier, brackets ? close : v.Identifier);
                        break;
                    default:
                        // LOCAL ARRAY (ParseLocalVar): the type is read behind '[' dims only, and only then copied forward
                        local.IsArray = brackets || type.EndsWith("]", StringComparison.Ordinal);
                        local.Span = TokenRangeSpan(_text, v.Identifier, !brackets ? v.Identifier : type.Length > 0 ? v.TypeDecl.Type.GetLastToken() : close);
                        if (brackets && type.Length > 0)
                        {
                            local.TypeName = type;
                            foreach (var u in untyped)
                            {
                                u.TypeName = type;
                            }
                            untyped.Clear();
                        }
                        else if (brackets)
                        {
                            untyped.Add(local);
                        }
                        else
                        {
                            local.TypeName = _missingType;
                            untyped.ForEach(u => u.TypeName = _missingType);
                            untyped.Clear();
                        }
                        break;
                }
                result.Add(local);
            }
            untyped.ForEach(u => u.TypeName = _missingType);
        }

        /// <summary>
        /// XsParser.ParseBlockMiddle on a CASE line of a SWITCH (ParseForInlineLocals: CASE name AS T): a local of type T,
        /// LocalKind As, its span from the name to the last token of the type.
        /// </summary>
        private void AddTypeCase(SwitchSectionSyntax node, List<IdeLocal> result)
        {
            var name = node.Identifier;
            if (!Present(name) || node.Type == null)
            {
                return;
            }
            result.Add(TypedLocal(name, node.Type, name));
        }

        /// <summary>
        /// Q55: the declaration of BEGIN USING / BEGIN FIXED (XSharp.g4 variableDeclaration). XsParser declares none (its
        /// ParseForLocalDeclaration handles a BEGIN USING line, but ParseStatement calls it for FOR and FOREACH only); the
        /// adapter declares every name as the compiler does, shaped as that ParseForLocalDeclaration code would: VAR / [LOCAL]
        /// IMPLIED as FOR VAR (LocalKind Var, TypeName and Expression the initializer's text, span from the name to the
        /// initializer), LOCAL as FOR LOCAL (LocalKind As, TypeName the declaration's type or the dialect's missing type,
        /// Expression the initializer's text, span from LOCAL, or from the name for a later declarator, to the type).
        /// </summary>
        private void AddBlockDeclaration(VariableDeclarationSyntax node, List<IdeLocal> result)
        {
            bool implied = Present(node.VarKeyword);
            bool typed = Present(node.AsKeyword) && node.Type != null;
            var type = typed ? TypeText(_text, node.Type) : "";
            var declarators = node.Declarators;
            for (int i = 0; i < declarators.Count; i++)
            {
                var d = declarators[i];
                if (!Present(d.Identifier))
                {
                    continue;
                }
                var expression = LineText(d.Initializer);
                var last = LastOnLine(d.Initializer, d.GetLastToken());
                if (implied)
                {
                    result.Add(new IdeLocal
                    {
                        Name = Clean(d.Identifier),
                        TypeName = expression,
                        LocalKind = "Var",
                        ImpliedKind = "Using",
                        Expression = expression,
                        Span = TokenRangeSpan(_text, d.Identifier, Present(last) ? last : d.Identifier),
                    });
                    continue;
                }
                bool first = i == 0 && Present(node.LocalKeyword);
                bool isLast = i == declarators.Count - 1;
                result.Add(new IdeLocal
                {
                    Name = Clean(d.Identifier),
                    TypeName = type.Length == 0 ? _missingType : type,
                    LocalKind = "As",
                    IsArray = type.EndsWith("]", StringComparison.Ordinal),
                    Expression = expression,
                    Span = TokenRangeSpan(_text, first ? node.LocalKeyword : d.Identifier,
                        typed && isLast ? node.Type.GetLastToken() : Present(last) ? last : d.Identifier),
                });
            }
        }

        /// <summary>
        /// XsParser.ParseBlockMiddle on a CATCH line with a name: CATCH e AS T is a local of type T, CATCH e one of type
        /// System.Exception; the span runs from the name to the last token of the type. Q52: CATCH TO e declares e (XsParser
        /// takes the TO keyword for the name). A CATCH without a name declares nothing.
        /// </summary>
        private void AddCatch(CatchClauseSyntax node, List<IdeLocal> result)
        {
            var name = node.Identifier;
            if (!Present(name))
            {
                return;
            }
            bool typed = Present(node.AsKeyword) && node.Type != null;
            result.Add(new IdeLocal
            {
                Name = Clean(name),
                TypeName = typed ? TypeText(_text, node.Type) : "System.Exception",
                LocalKind = "As",
                Span = TokenRangeSpan(_text, name, typed ? node.Type.GetLastToken() : name),
            });
        }

        private static bool IsImplied(SyntaxTokenList keywords)
            => keywords.Any(t => t.Kind() == XsSyntaxKind.VAR || t.Kind() == XsSyntaxKind.IMPLIED);

        /// <summary>The initializer's text on the declaration's line (<see cref="XsParserConventions.LineText"/>).</summary>
        private string LineText(SyntaxNode initializer) => XsParserConventions.LineText(_text, initializer);

        /// <summary>
        /// A local declared with an AS type (CASE x AS T, FOR LOCAL i := e AS T, OUT x AS T, FOREACH x AS T): TypeName the type's text
        /// (the dialect's missing type when it has none), LocalKind As, the span from <paramref name="start"/> to the last token of the
        /// type; with <paramref name="arrayFromType"/> IsArray when the type ends with ']'.
        /// </summary>
        private IdeLocal TypedLocal(SyntaxToken name, TypeSyntax type, SyntaxToken start, string expression = null, bool arrayFromType = false)
        {
            var typeName = TypeText(_text, type);
            return new IdeLocal
            {
                Name = Clean(name),
                TypeName = typeName.Length == 0 ? _missingType : typeName,
                LocalKind = "As",
                IsArray = arrayFromType && typeName.EndsWith("]", StringComparison.Ordinal),
                Expression = expression,
                Span = TokenRangeSpan(_text, start, type.GetLastToken()),
            };
        }

        /// <summary>
        /// R835, R895: a <c>LOCAL name := ...</c> line that is an opaque UDC statement because a #translate rule
        /// word stands in its initializer (<c>local o := new Example(2)</c> with <c>#xtranslate new &lt;Exp&gt; (...)</c>). The
        /// compiler declares the local (the rule only rewrites the initializer), and so does XsParser (ParseDeclarationStatement on the
        /// line's tokens): one local, the dialect's missing type, LocalKind As, Expression the text after := to the end of the line, the
        /// span from the name to the last token. Only that shape (LOCAL, one name, :=, no AS among the rest); any other UDC line declares
        /// nothing.
        /// </summary>
        private void AddUdcLocal(UdcStatementSyntax node, List<IdeLocal> result)
        {
            var tokens = node.Tokens;
            if (tokens.Count < 4 || tokens[0].Kind() != XsSyntaxKind.LOCAL || tokens[1].Kind() != XsSyntaxKind.ID
                || tokens[2].Kind() != XsSyntaxKind.ASSIGN_OP)
            {
                return;
            }
            var rest = new List<SyntaxToken>();
            for (int i = 3; i < tokens.Count; i++)
            {
                if (tokens[i].Kind() == XsSyntaxKind.AS)
                {
                    return;
                }
                rest.Add(tokens[i]);
            }
            result.Add(new IdeLocal
            {
                Name = Clean(tokens[1]),
                TypeName = _missingType,
                LocalKind = "As",
                Expression = XsParserConventions.TokensText(_text, rest),
                Span = TokenRangeSpan(_text, tokens[1], rest[rest.Count - 1]),
            });
        }

        /// <summary>ParseDeclarationStatement: ParseImpliedVar or ParseLocalVar per declarator, then the type copied forward.</summary>
        private void AddDeclaration(LocalDeclarationStatementSyntax node, List<IdeLocal> result)
        {
            bool implied = IsImplied(node.Keywords);
            var untyped = new List<IdeLocal>();
            foreach (var d in node.Declarators)
            {
                if (!Present(d.Identifier))
                {
                    continue;
                }
                var first = d.Modifiers.Count > 0 && Present(d.Modifiers[0]) ? d.Modifiers[0] : d.Identifier;
                var local = new IdeLocal
                {
                    Name = Clean(d.Identifier),
                    Expression = LineText(d.Initializer),
                    Span = TokenRangeSpan(_text, first, LastOnLine(d.Initializer, d.GetLastToken())),
                };
                if (implied)
                {
                    local.TypeName = VarType;
                    local.LocalKind = "Var";
                    // XsParser: a VAR line is an Assignment, a USING VAR line a Using
                    local.ImpliedKind = node.Keywords.Any(t => t.Kind() == XsSyntaxKind.USING) ? "Using" : "Assignment";
                }
                else if (d.OpenBracketToken.Kind() == XsSyntaxKind.LPAREN)
                {
                    // FoxPro LOCAL name(dims): ParseLocalVar reads no '(' dims (ParseArraySub takes brackets only), so
                    // XsParser declares the name only and stops the line there (the declarators behind it are R10 lines, Q109)
                    local.LocalKind = "As";
                    local.TypeName = _missingType;
                    local.Expression = null;
                    local.Span = TokenRangeSpan(_text, first, d.Identifier);
                    foreach (var u in untyped)
                    {
                        u.TypeName = _missingType;
                    }
                    untyped.Clear();
                }
                else
                {
                    bool typed = Present(d.AsKeyword) && d.Type != null;
                    var type = typed ? TypeText(_text, d.Type) : "";
                    local.LocalKind = typed && d.AsKeyword.Kind() == XsSyntaxKind.IS ? "Is" : "As";
                    local.IsArray = d.Modifiers.Any(t => t.Kind() == XsSyntaxKind.DIM) || Present(d.OpenBracketToken) || type.EndsWith("]", StringComparison.Ordinal);
                    if (type.Length == 0)
                    {
                        untyped.Add(local);
                    }
                    else
                    {
                        local.TypeName = type;
                        foreach (var u in untyped)
                        {
                            u.TypeName = type;
                        }
                        untyped.Clear();
                    }
                }
                result.Add(local);
            }
            foreach (var u in untyped)
            {
                u.TypeName = _missingType;
            }
        }

        /// <summary>The tokens after <paramref name="after"/> up to the end of the line (the statement's EOS).</summary>
        private static List<SyntaxToken> RestOfLine(SyntaxToken after, SyntaxToken eos)
        {
            var tokens = new List<SyntaxToken>();
            int end = eos.SpanStart;
            for (var t = after.GetNextToken(); t.RawKind != 0 && t.SpanStart < end && t.Kind() != XsSyntaxKind.EOS; t = t.GetNextToken())
            {
                tokens.Add(t);
            }
            return tokens;
        }

        /// <summary>
        /// ParseForLocalDeclaration on a FOR line: FOR VAR / IMPLIED / LOCAL IMPLIED i := ... (Var: TypeName and Expression the text
        /// after := up to the end of the line, span from the name), FOR LOCAL i := ... (As: the dialect's missing type, Expression
        /// the rest of the line, span from LOCAL to its last token) and FOR LOCAL i := e AS T (ParseExpressionAsTokens stops at AS:
        /// Expression e, TypeName T, span from LOCAL to the type).
        /// </summary>
        private void AddFor(ForStatementSyntax node, List<IdeLocal> result)
        {
            if (!Present(node.LocalKeyword) && !Present(node.VarKeyword) || node.Variable == null)
            {
                return;
            }
            var name = node.Variable.GetFirstToken();
            if (!Present(name))
            {
                return;
            }
            if (Present(node.AsKeyword) && node.Type != null)
            {
                result.Add(TypedLocal(name, node.Type, node.LocalKeyword, LineText(node.InitialValue)));
                return;
            }
            var expression = Present(node.AssignToken) ? RestOfLine(node.AssignToken, node.Eos) : new List<SyntaxToken>();
            var text = TokensText(_text, expression);
            var last = expression.Count > 0 ? expression[expression.Count - 1] : name;
            if (Present(node.VarKeyword))
            {
                result.Add(new IdeLocal
                {
                    Name = Clean(name),
                    TypeName = NullIfEmpty(text),
                    LocalKind = "Var",
                    ImpliedKind = "LoopCounter",
                    Expression = NullIfEmpty(text),
                    Span = TokenRangeSpan(_text, name, last),
                });
            }
            else
            {
                result.Add(new IdeLocal
                {
                    Name = Clean(name),
                    TypeName = _missingType,
                    LocalKind = "As",
                    Expression = NullIfEmpty(text),
                    Span = TokenRangeSpan(_text, node.LocalKeyword, last),
                });
            }
        }

        /// <summary>
        /// ParseForInlineLocals on IS T VAR x (XSharp.g4 #typeCheckExpression with a designation): a local of type T, LocalKind
        /// Var (an XSourceImpliedVariableSymbol of ImpliedKind TypeCheck), no expression, the span from IS to the name. IS T,
        /// IS NULL and ASTYPE declare nothing.
        /// </summary>
        private void AddPattern(IsPatternExpressionSyntax node, List<IdeLocal> result)
        {
            if (!Present(node.Designation) || node.Type == null)
            {
                return;
            }
            var type = TypeText(_text, node.Type);
            result.Add(new IdeLocal
            {
                Name = Clean(node.Designation),
                TypeName = type.Length == 0 ? _missingType : type,
                LocalKind = "Var",
                ImpliedKind = "TypeCheck",
                Span = TokenRangeSpan(_text, node.IsKeyword, node.Designation),
            });
        }

        /// <summary>
        /// ParseForInlineLocals on OUT VAR x (XsParser's XLiterals.VarType "$VAR$", LocalKind Var, the span from OUT to the name;
        /// the discard OUT VAR _ declares nothing) and on OUT x AS T (TypeName T, LocalKind As, the span from OUT to the type).
        /// OUT x, OUT NULL and REF x declare nothing.
        /// </summary>
        private void AddOutArgument(ArgumentSyntax node, List<IdeLocal> result)
        {
            var name = node.Identifier;
            if (!Present(name) || !Present(node.RefKindKeyword))
            {
                return;
            }
            if (Present(node.VarKeyword))
            {
                if (name.Text != "_")
                {
                    result.Add(new IdeLocal { Name = Clean(name), TypeName = VarType, LocalKind = "Var", ImpliedKind = "OutParam", Span = TokenRangeSpan(_text, node.RefKindKeyword, name) });
                }
                return;
            }
            if (Present(node.AsKeyword) && node.Type != null)
            {
                result.Add(TypedLocal(name, node.Type, node.RefKindKeyword));
            }
        }

        /// <summary>
        /// The variables of a deconstruction's designation (XSharp.g4 #varLocalDesignation VAR / IMPLIED (a, b) := e: TypeName "$VAR$",
        /// LocalKind Var; #typeLocalDesignation LOCAL (a AS T, ...) := e: TypeName T, LocalKind As), each with the span of its own
        /// tokens and no expression (its value is one element of e, not e). Q69, not reproduced: XsParser has no designation form and
        /// declares one nameless local for the line.
        /// </summary>
        private void AddDesignation(DeclarationExpressionSyntax node, List<IdeLocal> result)
        {
            foreach (var v in node.Variables)
            {
                if (!Present(v.Identifier))
                {
                    continue;
                }
                if (v.Type != null)
                {
                    // the LOCAL form (a variable without its AS type has a missing one: the dialect's missing type)
                    result.Add(TypedLocal(v.Identifier, v.Type, v.Identifier));
                }
                else
                {
                    result.Add(new IdeLocal { Name = Clean(v.Identifier), TypeName = VarType, LocalKind = "Var", Span = TokenRangeSpan(_text, v.Identifier, v.Identifier) });
                }
            }
        }

        /// <summary>ParseForLocalDeclaration on a FOREACH line: FOREACH VAR / IMPLIED x IN c (Var), FOREACH x AS T IN c (As).</summary>
        private void AddForeach(ForeachStatementSyntax node, List<IdeLocal> result)
        {
            var name = node.Identifier;
            if (!Present(name))
            {
                return;
            }
            bool typed = Present(node.AsKeyword) && node.Type != null;
            if (Present(node.VarKeyword))
            {
                // the expression (and the type) is the text after IN
                var expression = Present(node.InKeyword) ? RestOfLine(node.InKeyword, node.Eos) : new List<SyntaxToken>();
                var text = NullIfEmpty(TokensText(_text, expression));
                result.Add(new IdeLocal
                {
                    Name = Clean(name),
                    TypeName = text,
                    LocalKind = "Var",
                    ImpliedKind = "InCollection",
                    Expression = text,
                    Span = TokenRangeSpan(_text, name, expression.Count > 0 ? expression[expression.Count - 1] : name),
                });
                return;
            }
            if (!typed)
            {
                return;     // FOREACH x IN c: no declaration
            }
            result.Add(TypedLocal(name, node.Type, name, arrayFromType: true));
        }
    }
}
