# XNode / ANTLR-context dependencies downstream of the tree transformation

Worktree: `compiler-front-end-study-next` @ f3c02302ad (read-only survey, 2026-11-24).
Paths: `XCA/` = `src/Compiler/src/Compiler/XSharpCodeAnalysis/`, `RO/` = `src/Roslyn/src/Compilers/CSharp/Portable/`.

Categories: **G** position/Start/Stop/SourceFileName/line only · **K** kind test only · **F** kind test + field reads ·
**P** parent-chain navigation · **M** MemberData / IMemberContext · **T** token streams (XTokens etc.) · **O** other
(pass-through, type in a signature, propagation).

Flag **H** = the question depends on ANTLR tree shape in a way that is hard to answer from another tree
(parent hops, child index, wrapper unwrapping, which rule alternative was chosen, XNode inheritance).

## 0. The mechanism every site goes through

| file:line | code | note |
|---|---|---|
| XCA/Parser/XSharpSyntaxTree.cs:67 | `public IXParseTree XNode { get; internal set; }` (green node) | the hook; set by the transformation (`Put`, `node.XNode = ctx`) |
| XCA/Parser/XSharpSyntaxTree.cs:68 | `XRuleContext => XNode as XSharpParserRuleContext` (green) | |
| XCA/Parser/XSharpSyntaxTree.cs:241 | `XNode => CsNode.CsGreen.XNode ?? CsNode.Parent?.XNode` (red) | **H: inheritance.** A red node without its own XNode answers with the nearest ancestor's context. Many sites (E4/E5, RD1, X5..X9, CO1) silently rely on *which* C# nodes the transformation tagged. A facts layer must reproduce this "nearest tagged ancestor" rule or every site must be re-checked. |
| XCA/Parser/XSharpSyntaxTree.cs:242 | `XRuleContext => XNode as XSharpParserRuleContext` (red) | |

## 1. Main catalogue (103 sites)

### XCA/Lowering/DiagnosticsPass.cs (14)

| # | file:line | test / cast | reads afterwards | question | cat | fact |
|---|---|---|---|---|---|---|
| D1 | DiagnosticsPass.cs:21-30 | `xnode is AccessMemberContext \|\| xnode is DatatypeContext` | `xnode.GetText()` (contains ":" after "::"→".") | Was this type/namespace reference written with a single `:`? | F | TypeOrNamespaceWrittenWithColon (returns source text) |
| D2 | DiagnosticsPass.cs:36 | `GenerateColonWarning(node, node.Type, node.Syntax.XNode)` | – | pass-through for D1 (type expression) | O | TypeOrNamespaceWrittenWithColon |
| D3 | DiagnosticsPass.cs:42 | `GenerateColonWarning(node, node.NamespaceSymbol, node.Syntax.XNode)` | – | pass-through for D1 (namespace expression) | O | TypeOrNamespaceWrittenWithColon |
| D4 | DiagnosticsPass.cs:100-150 | parameter `XSharpParser.AccessMemberContext amc` | `amc.Op.Type` (COLONCOLON/DOTCOLON/DOT/COLON), `amc.Op.Text`, `amc.Name.GetText()` | Which member-access operator was written, and the member name as written (to compare with symbol name) | F | MemberAccessOperator + MemberAccessNameText |
| D5 | DiagnosticsPass.cs:160 | `node.Syntax?.XNode is AccessMemberContext amc` (field access) | → D4 | Is this field access a source member access; which operator? | F | MemberAccessOperator |
| D6 | DiagnosticsPass.cs:168 | same (property access) | → D4 | same | F | MemberAccessOperator |
| D7 | DiagnosticsPass.cs:176 | same (indexer access) | → D4 | same | F | MemberAccessOperator |
| D8 | DiagnosticsPass.cs:184 | `XNode is MethodCallContext mc && mc.Expr is AccessMemberContext amc` | `mc.Expr`, → D4 | Is the call target a member access; which operator? | F | MemberAccessOperator (of invoked expression) |
| D9 | DiagnosticsPass.cs:195 | `node.Syntax.XNode is XSharpParser.ICallContext icc` | (icc not read) | Is this call written in source (not a compiler-generated node)? | K | IsSourceCall |
| D10 | DiagnosticsPass.cs:224-227 | `arg.Syntax.XNode as NamedArgumentContext` | `RefOut?.Type != OUT` | Was the argument written without the OUT keyword? | F | ArgumentWrittenWithOut |
| D11 | DiagnosticsPass.cs:240-241 | `XNode is AssignmentExpressionContext aec && aec.Left is AccessMemberContext amc` | `aec.Left`, → D4 | Event `+=`: is the LHS a member access; which operator? | F | MemberAccessOperator (of assignment target) |
| D12 | DiagnosticsPass.cs:249 | `XNode is AccessMemberContext amc` (event access) | → D4 | same as D5 | F | MemberAccessOperator |
| D13 | DiagnosticsPass.cs:266-273 | `XNode is XSharpParserRuleContext context && context.Start.Type == NULL_PSZ`; `context.Parent is NamedArgumentContext \|\| UnnamedArgumentContext` | `Start`, `Parent` | Is the expression the NULL_PSZ literal and is it directly an argument? | P **H** | IsNullPszLiteral + IsDirectArgument |
| D14 | DiagnosticsPass.cs:277-286 | `... context2.Start.Type == NIL`; `Parent is NamedArgument \|\| UnnamedArgument \|\| AssignmentExpressionContext` | `Start`, `Parent` | Is the expression NIL and directly an argument or an assignment operand? | P **H** | StartsWithNil + IsDirectArgument / IsDirectAssignmentOperand |

D13/D14: "Start token is X" is not "is literal X" (`NIL + 1` starts with NIL too; contrast X7 which requires `ChildCount == 1`).
`Parent is AssignmentExpressionContext` does not distinguish left from right operand.

### XCA/LocalRewriter/LocalRewriter_Conversion.cs (2)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| C1 | LocalRewriter_Conversion.cs:294-301 | `rewrittenOperand.Syntax.Parent?.XNode as XSharpParserRuleContext; if (xnode is AssignmentExpressionContext aec) xnode = aec.Right; xnode.IsCastClass()` | C# `Parent`, `aec.Right`, `Start.Type == CASTCLASS` | Is the enclosing expression (or the RHS of the enclosing assignment) a `__CASTCLASS(...)`? | F **H** | IsCastClassExpression |
| C2 | LocalRewriter_Conversion.cs:383-384 | `rewrittenOperand.Syntax.Parent?.XNode as XSharpParserRuleContext; xnode.IsCastClass()` | C# `Parent`, `Start.Type` | same, without the assignment case | F | IsCastClassExpression |

### XCA/LocalRewriter/LocalRewriter_ClipperCall.cs (6)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| CC1 | LocalRewriter_ClipperCall.cs:127-129 | `decl?.XNode is XSharpParser.LocalvarContext lvc` | `lvc.As?.Type != IS` | Was the local declared with IS? | F | IsDeclaredWithIs (existing flag `XVoIsDecl` probably answers it) |
| CC2 | LocalRewriter_ClipperCall.cs:135-137 | `decl?.XNode is ClassvarContext cvc` | `cvc.As?.Type` | same for a field/global | F | IsDeclaredWithIs |
| CC3 | LocalRewriter_ClipperCall.cs:139-141 | `decl?.XNode is VostructmemberContext vmc` | `vmc.As?.Type` | same for a VOSTRUCT member | F | IsDeclaredWithIs |
| CC4 | LocalRewriter_ClipperCall.cs:166-171 | `dma.Syntax?.XNode is AccessMemberContext amc && amc.IsFox` | `IsFox` (foxFlags), `AreaName` (`Expr.GetText()` upper), `FieldName` (`Name.GetText()` upper) | FoxPro `alias.field` by reference: area and field name | F | GetFoxFieldAccess |
| CC5 | LocalRewriter_ClipperCall.cs:416-418 | `(oces.XNode as PrimaryExpressionContext)?.Expr as CtorCallContext` | `HasRefArguments` | Was the constructor call written with `@`/REF arguments? | F **H** (PrimaryExpression wrapper) | HasRefArguments |
| CC6 | LocalRewriter_ClipperCall.cs:520-523 | `ies.XNode as XSharpParser.ICallContext` | `HasRefArguments` | same for a method/function call | F | HasRefArguments |

### XCA/LocalRewriter/LocalRewriter_Latebound.cs (6)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| L1 | LocalRewriter_Latebound.cs:16-34 | `xNode is AccessMemberContext amc && amc.IsFox`; `amc.Expr is PrimaryExpressionContext pc && pc.Expr is NameExpressionContext` | `IsFox`, `HasThisReference` (Op DOT, Expr single token SELF), `Expr`, `AreaName` | FoxPro `name.field` with a plain name on the left? Is the receiver SELF? | F **H** (3 levels deep, single-token SELF test) | GetFoxFieldAccess (ReceiverIsSimpleName, ReceiverIsSelf, AreaName) |
| L2 | LocalRewriter_Latebound.cs:168 | `IsFoxAccessMember(loweredReceiver, node.Syntax.XNode, ...)` | – | pass-through to L1 (get) | O | GetFoxFieldAccess |
| L3 | LocalRewriter_Latebound.cs:180 | `node.Syntax.XNode is AccessMemberContext amc` → `HandleSelf(expr, amc, ...)` | none (HandleSelf ignores `amc`) | Is the syntax a member access at all? | K | IsMemberAccess |
| L4 | LocalRewriter_Latebound.cs:229 | `IsFoxAccessMember(loweredReceiver, node.Syntax.XNode, ...)` | – | pass-through to L1 (set) | O | GetFoxFieldAccess |
| L5 | LocalRewriter_Latebound.cs:241 | `node.Syntax.XNode is AccessMemberContext amc` | none | same as L3 | K | IsMemberAccess |
| L6 | LocalRewriter_Latebound.cs:291-298 | `syntax.XNode as XSharpParser.MethodCallContext` | `HasRefArguments` | Late-bound call written with REF arguments? | F | HasRefArguments |

### XCA/LocalRewriter/MethodCompiler.cs (2) and LocalRewriter_XBase.cs (1)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| MC1 | MethodCompiler.cs:19 | `containingType.GetNonNullSyntaxNode()?.XNode?.GetChild(0) is XSharpParser.FoxclassContext` | `GetChild(0)` | Is this type a FoxPro DEFINE CLASS? | K **H** (child index under EntityContext) | IsFoxDefineClass |
| MC2 | MethodCompiler.cs:77-88 | `methodNode.XNode as XSharpParserRuleContext`; `ClsmethodContext cmc → cmc.Member`; `FoxclsmethodContext fmc → fmc.Member`; `is IMemberContext iec` | `iec.Data` → RemoveUnusedVars reads `HasMemVarLevel`, `HasMemVars`, `HasUndeclared`, `HasClipperCallingConvention`, `UsesPCount` | Which helper locals (memvar level, PCount) can be removed from this member? | M **H** (wrapper unwrapping) | MemberLocalsUsage |
| X1 | LocalRewriter_XBase.cs:454-459 | parameter `XSharpParser.MemberData data` | `HasMemVarLevel`, `HasMemVars`, `HasUndeclared`, `HasClipperCallingConvention`, `UsesPCount` | same (consumer of MC2) | M | MemberLocalsUsage |

### XCA/Binder/Binder_Statements.cs (4)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| S1 | Binder_Statements.cs:69 | `op2.Syntax.XNode is XP.FoxdimvarContext` | none | Is the RHS part of a FoxPro DIMENSION/DECLARE? | K | IsFoxDimensionDeclaration |
| S2 | Binder_Statements.cs:262 | `expression.Syntax.XNode is AssignmentExpressionContext aec && aec.Op.Type == ASSIGN_EXP` | `Op` | Is this `^=` (exponent assignment)? | F | AssignmentOperatorToken (IsExponentAssignment) |
| S3 | Binder_Statements.cs:266 | `XNode is BinaryExpressionContext bec && bec.Op.Type == EXP` | `Op` | Is this an exponent expression (`^`/`**`)? | F | BinaryOperatorToken |
| S4 | Binder_Statements.cs:379-380 | `expression.Syntax.XRuleContext; rule?.IsNullPtr()` | `ChildCount == 1 && Start.Type == NULL_PTR` | Is the expression the literal NULL_PTR? | F | IsNullPtrLiteral |

### XCA/Binder/Binder_Operators.cs (7)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| O1 | Binder_Operators.cs:192-209 | `XNode as LiteralExpressionContext`; else `XNode is PrimaryExpressionContext` → `pexp.Expr as LiteralExpressionContext` | `Literal.Token.Type` (NULL/NULL_PTR/NULL_PSZ/INT_CONST), `Literal.Token.Text` | Is the operand NULL, NULL_PTR, NULL_PSZ or the integer 0 literal? | F **H** (two shapes) | IsNullOrZeroLiteral |
| O2 | Binder_Operators.cs:466-470 (+568, 656) | `node.XNode is CodeblockCodeContext` → `.Expr as BinaryExpressionContext`; else `XNode as BinaryExpressionContext` | `xnode.Op.Type` (EQ, NEQ, MINUS, PLUS, ...) | Which X# operator token was written (e.g. `=` vs `==`, `-` for string subtract)? | F **H** (codeblock wrapper) | BinaryOperatorToken |
| O3 | Binder_Operators.cs:742 | `xnode != null && xnode.Parent is XSharpParser.VodefineContext` | `Parent` | Is this binary expression the direct initializer of a DEFINE? | P **H** | IsDefineInitializer |
| O4 | Binder_Operators.cs:784-802 | `XNode is BinaryExpressionContext`; `is CodeblockCodeContext` → `.Expr`; `is ArrayElementContext actx` → `actx.Expr as BinaryExpressionContext` | `Op.Type` (LOGIC_AND/OR/XOR, FOX_*, AND, OR) | Is this a logical operator (to convert USUAL operands to LOGIC)? | F **H** (codeblock / array-element wrappers) | BinaryOperatorToken |
| O5 | Binder_Operators.cs:842-846 | `lit?.Syntax.XNode as XSharpParser.PrimaryExpressionContext` | `Start.Type` (INT_CONST/REAL_CONST), `Start.Text` (`$` prefix, L/U/M/S/... suffix) | Numeric literal's source text (suffix decides the type) | F | NumericLiteralText |
| O6 | Binder_Operators.cs:924-925 | `node.Operand.XNode is PrimaryExpressionContext pec && pec.Expr is AliasedExpressionContext` | `Expr` | Is the operand of `@` an aliased expression? | F **H** (rule alternative) | IsAliasedExpression |
| O7 | Binder_Operators.cs:991 | `syntaxNode.XNode is XSharpParser.LocalvarContext lvc && lvc.As.Type == XSharpParser.AS` | `As` | Was the local declared AS (not IS)? | F | IsDeclaredWithIs (negated) |

### XCA/Binder/Binder_Expressions.cs (8)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| E1 | Binder_Expressions.cs:105-107 | `node.XNode is PrimaryExpressionContext pe` && `pe.Expr is VoConversionExpressionContext` | `Expr` | Is the cast written `TYPE(expr)` (VO conversion, no _CAST)? | F **H** (rule alternative) | CastSyntaxKind |
| E2 | Binder_Expressions.cs:810-840 | `node.XNode as XSharpParser.PrimaryExpressionContext`; `pe.IsVoCast()`, `pe.IsCastClass()`, `pe.IsVoConvert()` | `Expr` kind, `Start.Type` | `TYPE(_CAST, x)` vs `TYPE(x)` vs `__CASTCLASS` | F **H** | CastSyntaxKind (+ IsCastClassExpression) |
| E3 | Binder_Expressions.cs:1147 | `node.XNode.GetText()` | text | source text for the ERR_InvalidExprTerm message | G | SourceText |
| E4 | Binder_Expressions.cs:1182-1197 | `node?.XNode is XSharpParserRuleContext xnode1`; `if (xnode1 is not AccessMemberContext) xnode1 = xnode1.Parent as ...`; `amc.IsFox && amc.IsDotExpression`; `amc.HasMPrefix` | `Parent`, `IsFox`, `Op`, `HasMPrefix` | Is this name the left/right of a FoxPro `M.x` / `alias.x` access? (so `M.Object` does not bind to type Object) | P **H** | GetFoxFieldAccess (IsMPrefixed) |
| E5 | Binder_Expressions.cs:1200-1225 | same pattern with `xnode` | `Parent`, `IsFox`, `IsDotExpression`, `HasMPrefix`, `FieldName` | same, then `M.x` → `Xs$Memvar->X` | P **H** | GetFoxFieldAccess |
| E6 | Binder_Expressions.cs:1244-1247 | `node.XRuleContext?.GetCurrentMember()` (walks `Parent` to first `IMemberContext`) | `member.Data.GetField(name)` (MemVarFieldInfo: IsLocal, FullName) | Was `name` declared as MEMVAR/FIELD/PARAMETERS etc. in the enclosing member? | M **H** (unbounded parent walk) | LookupMemberMemvarOrField(name) |
| E7 | Binder_Expressions.cs:1347-1357 | `var parent = node.XNode as XSharpParserRuleContext; while (parent != null) { if (parent is IMemberContext) break; parent = parent.Parent ... }` | **writes** `iec.Data.HasUndeclared = true` | Mark the enclosing member as using undeclared variables | M **H** **WRITE** | MarkEnclosingMemberHasUndeclared |
| E8 | Binder_Expressions.cs:1499-1506 | `node.Parent.XNode` (C# MemberAccess parent); `xnode is ArrayElementContext aec → aec.Expr`; `xnode is AccessMemberContext amc && amc.Op.Text == ":"` | `Expr`, `Op.Text` | Is the enclosing member access written with `:` (instance access)? | F **H** (array-element wrapper, C# parent hop) | MemberAccessOperator (IsColonMemberAccess) |

### XCA/Binder/Binder_Invocation.cs (6)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| I1 | Binder_Invocation.cs:428-433 | `xNode is XP.ClassvarContext cvc`; `cvc.DataType as XP.PtrDatatypeContext` | `DataType`, `TypeName.GetText()` | Name of the typed function pointer type of a field/global | F **H** (datatype alternative) | TypedPointerTypeName |
| I2 | Binder_Invocation.cs:436-440 | `xNode is XP.LocalvarContext lvc` → `DataType as PtrDatatypeContext` | same | same for a local | F | TypedPointerTypeName |
| I3 | Binder_Invocation.cs:442-446 | `xNode is XP.VostructmemberContext smc` → `DataType as PtrDatatypeContext` | same | same for a VOSTRUCT member | F | TypedPointerTypeName |
| I4 | Binder_Invocation.cs:454-455 | `node.XNode as XP.MethodCallContext` | `Expr.GetText()` | Invoked expression as written (PCALL/CCALL name for messages) | F | InvokedExpressionText |
| I5 | Binder_Invocation.cs:489-490 | `syntaxnode?.XNode` → `GetTypedPtrName(xNode)` | – | pass-through to I1..I3 | O | TypedPointerTypeName |
| I6 | Binder_Invocation.cs:600-601 | `node.XNode as XP.MethodCallContext` | `Expr.GetText()` | same as I4 (PCALLNATIVE/CCALLNATIVE) | F | InvokedExpressionText |

(Binder_Invocation.cs:234 `node.CsNode` is `SyntaxNode.CsNode`, a cast to the C# red node — not a context. False positive.)

### XCA/Binder/Semantics/Conversions.cs (3)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| V1 | Conversions.cs:217-218 | `sourceExpression.Syntax.XRuleContext; rule?.IsNullPtr()` | `ChildCount`, `Start.Type` | NULL_PTR literal? | F | IsNullPtrLiteral |
| V2 | Conversions.cs:417-418 | `sourceExpression.Syntax.XNode as XSharpParserRuleContext; xnode.IsCastClass()` | `Start.Type == CASTCLASS` | `__CASTCLASS(...)`? | F | IsCastClassExpression |
| V3 | Conversions.cs:500-520 | `XRuleContext`; `is XP.PrimaryExpressionContext pex → pex.Expr`; loop: `is AssignmentExpressionContext` break; `is VoCastExpressionContext`; `is VoConversionExpressionContext`; `xNode = xNode.XParent`; `is StatementContext` break | `Expr`, `XParent` (repeated) | Is the expression inside a `TYPE(_CAST, ...)` or `TYPE(...)` before reaching an assignment or statement? | P **H** (unbounded parent walk) | EnclosingCastSyntaxKind |

### XCA/Binder/Semantics/OverloadResolution.cs (4)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| R1 | OverloadResolution.cs:162-164 | `var xNode = argument.Syntax.XNode; ... xNode.Parent is not XP.QoutStmtContext` | `Parent` | Is the `@foo` argument directly an expression of a `?`/`??` statement? | P **H** | IsQoutStatementArgument |
| R2 | OverloadResolution.cs:1145-1151 | `IsVoCast(this XSharpParserRuleContext)`: `node is XP.PrimaryExpressionContext pec` → `pec.Expr is XP.VoCastExpressionContext` | `Expr` | `TYPE(_CAST, x)`? | F **H** (rule alternative) | CastSyntaxKind |
| R3 | OverloadResolution.cs:1153-1159 | `IsVoConvert`: `pec.Expr is XP.VoConversionExpressionContext` | `Expr` | `TYPE(x)`? | F **H** | CastSyntaxKind |
| R4 | OverloadResolution.cs:1161-1164 | `IsCastClass`: `node.Start?.Type == XSharpLexer.CASTCLASS` | `Start` | `__CASTCLASS(...)`? | F | IsCastClassExpression |

### XCA/Symbols (15)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| Y1 | MemberSymbolExtensions.cs:110-121 | `sms.SyntaxNode?.XNode`; `is ClsmethodContext clsmethod → clsmethod.Member`; `is IMemberContext member`; `is IXPPMemberContext xmember` | `Data.HasClipperCallingConvention` | Does the method use the Clipper calling convention? | M **H** (wrapper) | HasClipperCallingConvention |
| F1 | SourceMemberFieldSymbol.cs:29-33 | `xNode is XP.ClassvarContext cvc` → `dt = cvc.DataType` | `DataType` | typed PTR of a global/field | F | TypedPointerTypeName |
| F2 | SourceMemberFieldSymbol.cs:34-38 | `xNode is XP.VostructmemberContext smc` → `smc.DataType` | `DataType` | same, struct member | F | TypedPointerTypeName |
| F3 | SourceMemberFieldSymbol.cs:39-52 | `xNode is XP.LocalvarContext lvc` → `lvc.DataType`; `dt is XP.PtrDatatypeContext ptrdtc && ptrdtc.TypeName.Name != null` | `DataType`, `TypeName.Name.GetText()` | same, local; then type becomes IntPtr | F **H** (datatype alternative) | TypedPointerTypeName |
| F4 | SourceMemberFieldSymbol.cs:60-70 | `xNode is XP.VodefineContext` / `as XP.VodefineContext` | `vodef.Id.GetText()` | Is this a DEFINE; its name (recursion guard) | F | IsDefine + DefineName |
| F5 | SourceMemberFieldSymbol.cs:93 | (vodef from F4) | `vodef.DataType == null` | Was the DEFINE declared with an AS type? | F | DefineHasExplicitType |
| M1 | SourceOrdinaryMethodSymbol.cs:25-37 | `node is XP.IMemberContext ent` else `node.GetChild(0) is XP.IMemberContext entchild` | `GetChild(0)` | Find the member declaration context (self or first child) | M **H** (child index) | GetMemberDeclaration (internal) |
| M2 | SourceOrdinaryMethodSymbol.cs:160-161 | `GetEntity()` | `ent.Data.HasExplicitVirtual` | Was VIRTUAL written explicitly? | M | HasExplicitVirtual |
| M3 | SourceOrdinaryMethodSymbol.cs:177-178 | `GetEntity()` | `ent.Data.HasExplicitOverride` | Was OVERRIDE written explicitly? | M | HasExplicitOverride |
| P1 | SourcePropertySymbol.cs:48-55 | `this._property.GetEntity()` | `Data.HasExplicitOverride`, `Data.HasExplicitVirtual` | accessor: explicit OVERRIDE/VIRTUAL? | M | HasExplicitVirtual + HasExplicitOverride |
| P2 | SourcePropertySymbol.cs:81-89 | `GetEntity(this SourcePropertySymbolBase)`: `node is XP.IMemberContext ent` / `node.GetChild(0) is XP.IMemberContext` | `GetChild(0)` | member context of a property | M **H** | GetMemberDeclaration |
| P3 | SourcePropertySymbol.cs:91-99 | `GetEntity(this SourceEventSymbol)` same | `GetChild(0)` | member context of an event | M **H** | GetMemberDeclaration |
| P4 | SourcePropertySymbol.cs:107-114 | `this.GetEntity()` | `Data.HasExplicitOverride`, `Data.HasExplicitVirtual` | property: explicit OVERRIDE/VIRTUAL? | M | HasExplicitVirtual + HasExplicitOverride |
| P5 | SourcePropertySymbol.cs:148-153 | `GetMethod.GetNonNullSyntaxNode().XNode` | `xnode.GetLocation(tree)` (Start/Stop) | Error location of an ACCESS-generated property | G | GetSourceLocation |
| P6 | SourcePropertySymbol.cs:157-162 | `SetMethod...XNode` | `GetLocation` | same for ASSIGN | G | GetSourceLocation |

### XCA/Syntax/CSharpSyntaxTree.cs (9)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| T1 | CSharpSyntaxTree.cs:57 | `root.XNode != null` | – | Does this tree come from X# source (position mapping applies)? | G | HasXSharpSource |
| T2 | CSharpSyntaxTree.cs:110-121 | `cus.EndOfFileToken.Node is InternalSyntax.SyntaxToken st` → `eof = st.XNode` | – | Does the EOF token carry a source node (parser-error trees)? | G | EndOfFileSourceNode |
| T3 | CSharpSyntaxTree.cs:163-176 | `node.XNode?.Position`, `FullWidth`, `SourceFileName`, `SourceSymbol.StartIndex`, `SourceSymbol.SourceName` | `Position`, `FullWidth`, `SourceFileName`, `SourceSymbol` | Map a C# position to X# file/position (incl. define/UDC origin token) | G | GetSourceSpan |
| T4 | CSharpSyntaxTree.cs:211 | `f.XNode?.SourceFileName` (first terminal of structured trivia) | `SourceFileName` | Which (include) file does this parse-error trivia belong to? | G | SourceFileName |
| T5 | CSharpSyntaxTree.cs:229 | `root.XNode != null` | – | as T1 | G | HasXSharpSource |
| T6 | CSharpSyntaxTree.cs:257-299 | `snode.XNode as XSharpParserRuleContext; if (xNode is not XP.StatementContext) switch (xNode.Parent) { case CommonLocalDecl/VarLocalDecl/Memvardecl/Foxmemvardecl/Foxlparameters/Filewidevar/Classvars/Voglobal/Xppclassvars/Foxclassvars: break; case CaseStmt/IfStmt: break; case IMultiElementContext/AccessMember/AssignmentExpression/BinaryExpression/MethodCall/CtorCall/DelegateCtorCall/GlobalAttributes/StatementBlock/Statement/Classmember/Iif/LinqQuery: xNode = Parent; }` (25 case labels) | `Parent` | Which source range is the sequence point / diagnostic span of this node (the node or its parent)? | P **H** | SequencePointNode |
| T7 | CSharpSyntaxTree.cs:302-306 | `xNode.Position`, `FullWidth`, `Start.Line`, `Start.Column`, `SourceFileName` | position fields | span of the chosen node | G | GetSourceSpan |
| T8 | CSharpSyntaxTree.cs:308-330 | `xNode.SourceSymbol is XSharpToken symbol`; `while (pos < cs.XTokens.Size) { cs.XTokens.Get(pos) ... EOS/Eof }` | `StartIndex`, `StopIndex`, `OriginalTokenIndex`, `InputStream.SourceName`, `Line`, `Column`, lexer token stream | Span of a define/UDC use in the original source, up to end of statement | T **H** | DefineOrUdcOriginSpan |
| T9 | CSharpSyntaxTree.cs:341 | `root.XNode is XSharpParser.ScriptContext` | – | Is this a script tree? | K | IsScript |

(`RO/Syntax/CSharpSyntaxTree.cs:708, 731, 739, 763-764, 834` only call `GetXNodeSpan` / `GetXNodeVisibility` / `GetXNodePosition`; no direct XNode access — not counted.)

### XCA/CommandLine and XCA/Syntax/XSharpSourceLocation.cs (3)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| CL1 | CommandLine/Compilation.cs:26-31 | `root.XNode is XSharpParserRuleContext context → (XSharpToken)context.Start`; `else if (xnode is XSharpToken tok)` | `Start` | Location of the first token of the first tree (missing Start function) | G | GetSourceLocation (first token) |
| CO1 | CommandLine/XSharpCompilationOptions.cs:227-228 | `csn.XNode as XSharpParserRuleContext; context.Start.Line` | `Start.Line` | Source line of the node, for `#pragma options` scoping | G | SourceLine |
| SL1 | Syntax/XSharpSourceLocation.cs:47-51 | ctor `(XSharpParserRuleContext context, SyntaxTree)` | `context.Start`, `context.Stop` | Build a Location from a context's tokens | G | GetSourceLocation (infrastructure) |

CO1 uses `Start.Line`; the parse-phase twin `XSharpParseOptions.CheckOption` (XSharpParseOptions.cs:504-507) uses `SourceSymbol.Line` when present — the two disagree for code coming from a define/UDC. CO1 also dereferences `context` without a null check (terminal XNode or no XNode would throw).

### XCA/Parser/XSharpParserRuleContext.cs — doc-comment code (3)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| DC1 | XSharpParserRuleContext.cs:85-99 | `parent.XNode as XSharpParserRuleContext; xnode?.XStart` | `XStart.HasXmlComments`, `XmlComments`, `SourceSymbol.HasXmlComments`, `SourceSymbol.XmlComments` | XML doc comment of the declaration (stored on its first token) | G | GetDocComment |
| DC2 | XSharpParserRuleContext.cs:101-113 | `accessor.XNode as XSharpParserRuleContext; xnode?.XStart` | `HasXmlComments`, `XmlComments` | doc comment of a property accessor (ACCESS/ASSIGN) | G | GetDocComment |
| DC3 | XSharpParserRuleContext.cs:116-119 | `fdecl.XNode is XSharpParser.VodefineContext` | – | Is this field a DEFINE (emit `<exclude/>`)? | K | IsDefine |

### Roslyn `#if XSHARP` code (10)

| # | file:line | test / cast | reads | question | cat | fact |
|---|---|---|---|---|---|---|
| RB1 | RO/Binder/Binder_Expressions.cs:9079-9081 | `node.XNode is XSharpParser.AccessMemberContext amc && Dialect == XPP && amc.Op.Type == XSharpLexer.COLONCOLON` | `Op` | XPP `::member` access (static member without instance receiver allowed)? | F | MemberAccessOperator |
| RC1 | RO/Symbols/ConstantValueUtils.cs:132 | `fs.GetNonNullSyntaxNode().XNode is not ClassvarContext` | – | Field not declared by a class var/global (e.g. a DEFINE turned readonly field) | K | IsClassVarDeclaration |
| RD1 | RO/DocumentationComments/DocumentationCommentIDVisitor.PartVisitor.cs:82-92 | `parameters[0].DeclaringSyntaxReferences[0].GetSyntax().XNode as XSharpParser.IMemberContext` | `ent.Data.HasClipperCallingConvention`, `ent.Params._Params` (count) | Doc-ID of a Clipper method: number of declared parameters | M **H** (relies on parameter syntax inheriting the member's XNode) | HasClipperCallingConvention + ClipperParameterCount |
| RS1 | RO/Symbols/Source/SourceEventSymbol.cs:626-639 | `node is XP.IMemberContext ent` / `node.GetChild(0) is XP.IMemberContext` | `entity.Data.HasExplicitVirtual` | explicit VIRTUAL on an event in a sealed class? | M **H** (child index) | HasExplicitVirtual |
| RS2 | RO/Symbols/Source/SourceOrdinaryMethodSymbol.cs:904-913 | `node is not XP.IMemberContext ent` → `node.GetChild(0) as XP.IMemberContext` | `ent.Data.HasExplicitVirtual` | same for a method | M **H** | HasExplicitVirtual |
| RS3 | RO/Symbols/Source/SourcePropertySymbolBase.cs:130 | `syntax.XNode is XSharpParser.MethodContext` | – | Was this property generated from ACCESS/ASSIGN methods? | K **H** (rule kind) | IsAccessAssignProperty |
| RN1 | RO/Syntax/CSharpSyntaxNode.cs:173-188 | `this.XNode is XSharpParserRuleContext node` → `node.GetLeadingTrivia(this, cu)` / `node.GetFunctionDoc(this, cu)` | (DC1/DC2) | leading trivia (doc comment) of a C# node | G | GetDocComment |
| RP1 | RO/Syntax/CSharpPragmaWarningStateMap.cs:68-72 | `warning.XNode is XSharpParserRuleContext xNode` | `xNode.Start.Line` | line of a `#pragma warning` | G | SourceLine |
| RE1 | RO/Syntax/SyntaxTreeDiagnosticEnumerator.cs:79-81 | `n.XNode != null` → `n.XNode.GetLocation(_syntaxTree)` | Start/Stop | diagnostic location from the X# node | G | GetSourceLocation |
| RX1 | RO/Parser/SyntaxParser.cs:961-962 | `if (token.XNode != null) tk.XNode = token.XNode;` | – | keep XNode when trivia is split off a token (writes the C# token, not a context) | O | (XNode propagation) |

Not counted: `RO/Syntax/SyntaxTreeDiagnosticEnumerator.cs:59-60` is inside `#if XSHARP && false` (dead).
`RO/FlowAnalysis/DefiniteAssignment.cs:1206` (`.CsNode.XVoIsDecl`) is a flag on the C# node, not the tree.
`RO/Binder/Semantics/OverloadResolution/OverloadResolution.cs:20` declares `using XP = ...` but never uses it.
The VB `DocumentationCommentCompiler.Includes.vb` and `IncludeElementExpander.cs`/`XmlUtilities.cs` hits are `System.Xml.Linq.XNode`.

## 2. Existing fact layer already in XSharpSyntaxTree.cs (implementations count as tree-dependent; callers do not)

| # | file:line | implementation | reads | cat | callers |
|---|---|---|---|---|---|
| X5 | XSharpSyntaxTree.cs:260-266 `XIsExplicitTypeCastInCode` | `XRuleContext.ContainsCast` (XSharpParserRuleContext.cs:145-169: recursive child scan for VoCastExpression / VoConversionExpression / TypeCast) | whole subtree | F **H** (subtree scan) | DiagnosticsPass.cs:81, 310, 328, 338 (4) |
| X6 | XSharpSyntaxTree.cs:269-277 `XIsMissingArgument` | `XRuleContext is NamedArgumentContext nac → nac.IsMissing`; `UnnamedArgumentContext uac → uac.IsMissing` | `IsMissing` | F | Binder_Invocation.cs:40; RO OverloadResolution_ArgsToParameters.cs:72, OverloadResolution.cs:4538, Binder.ValueChecks.cs:1374 (4) |
| X7 | XSharpSyntaxTree.cs:283-289 `XIsNil` | `ChildCount == 1 && Start?.Type == NIL` | `ChildCount`, `Start` | F | DiagnosticsPass.cs:62, 206; RO OverloadResolutionResult.cs:1404 (3) |
| X8 | XSharpSyntaxTree.cs:293-297 `XIsCodeBlock` | `IsRealCodeBlock()` (XSharpParserCode.cs:1786-1812: unwraps ArrayElement / PrimaryExpression / CodeblockExpression, Aliased with XSharpRuntime, CodeblockCode → `XParent`, Codeblock `IsLambda` / `LambdaParamList.ImplicitParams`) | `Expr`, `CbExpr`, `XParent`, `LambdaParamList` | F **H** (recursive wrapper unwrapping + parent hop) | Binder_Statements.cs:369, Binder_Codeblock.cs:22, LocalRewriter_Latebound.cs:310, LocalRewriter_ClipperCall.cs:302, 619; RO Binder_Operators.cs:337 (6) |
| X9 | XSharpSyntaxTree.cs:299-307 `XCodeBlockSource` | `CodeBlockSource()` (same unwrapping, then `SourceText` = token texts + trivia) | as X8 + tokens | F **H** | Binder_Codeblock.cs:84 (1) |
| X10 | XSharpSyntaxTree.cs:204 / 359 `XSource` | `XNode as XSharpParser.SourceContext` | – | K | no downstream caller |
| X11 | XSharpSyntaxTree.cs:167-168 / 360, 363 `XTokens`, `XPPTokens` | lexer / preprocessor token streams on the compilation unit | – | T | XTokens: CSharpSyntaxTree.cs:318, 320 (T8); XPPTokens: no downstream caller |

These five properties (X5..X9) are the model the planned interface generalises: named question on the syntax node, tree walk behind it.

## 3. Front-end-adjacent code inside the scope (not counted in section 1)

### XCA/Parser/XSharpCompilerGeneratedCode.cs — cross-tree pass after all transformations (12)

`XSharpLanguageParser.ProcessTrees` (called from `RO/CommandLine/CSharpCompiler.cs:109`) merges partial classes,
generates default Clipper constructors and merges ACCESS/ASSIGN pairs across files. It calls back into the
transformation (`trans.GenerateDefaultCtor(classdecl.Identifier, classcontext, ...)`, `trans.GenerateVoProperty(prop, null)`)
with contexts, so it is effectively part of the front end; facts are the wrong tool for it — it should move behind
the transformation boundary (or be fed from a per-type summary produced by the transformation).

| # | line | code | reads | cat |
|---|---|---|---|---|
| CG1 | 44-46 | `node.XNode is XP.EntityContext` → `ProcessType(...)` | – | K |
| CG2 | 92-104 | `XP.IPartialPropertyContext ctxt`; `xnode.TypeData.HasInstanceCtor`, `.PartialProps` | TypeData | M |
| CG3 | 107-108 | `ctxt.CsNode is InterfaceDeclarationSyntax`; `ctxt.Get<InterfaceDeclarationSyntax>()` | CsNode (context → C# back-link) | O |
| CG4 | 112 | `ctxt.Parent.Parent as XP.Namespace_Context` | Parent×2 | P **H** |
| CG5 | 137-138 | `ctxt.CsNode is StructDeclarationSyntax`; `Get<>` | CsNode | O |
| CG6 | 142 | `ctxt.Parent.Parent as XP.Namespace_Context` | Parent×2 | P **H** |
| CG7 | 167, 174 | `ctxt.CsNode is ClassDeclarationSyntax`; `Get<ClassDeclarationSyntax>()` | CsNode | O |
| CG8 | 171 | `ctxt.Parent.Parent as XP.Namespace_Context` | Parent×2 | P **H** |
| CG9 | 176-179 | `ctxt as XP.Class_Context`; `_options.HasOption(..., classcontext, trans.PragmaOptions)`; `trans.GenerateDefaultCtor(..., classcontext, ...)` (sets `ctor.XNode = classctx`, XSharpTreeTransformationRT.cs:1649) | Start (pragma line) | O |
| CG10 | 288-343 | `XP.IMethodContext m`: `m.Id.Get<SyntaxToken>()`, `m.RealType == ACCESS`, `m.Mods._Tokens.Any(STATIC)`; `trans.GenerateVoProperty(prop, null)` | Id, RealType, Mods | F |
| CG11 | 352-365 | `xnode.ChildCount == 1`; `xnode.GetChild(0) as XP.IPartialPropertyContext`; `cls.TypeData.Partial/PartialProps`; `cls.Name` | child 0, TypeData, Name | F/M **H** |
| CG12 | 381-383 | `node.XNode is XP.EntityContext` (namespace members) | – | K |

### XCA/VsParser/VsParser.cs (1)
| VP1 | VsParser.cs:90, 96 | `out XSharpParserRuleContext tree` in the public VS parse API | O (API surface for the VS integration, not a compiler consumer) |

### Excluded after inspection (callers are all in the excluded transformation/parse phase)
- `XCA/Parser/XSharpClearSequences.cs:17` (`ClearSequencePoint`, only walked from XSharpTreeTransformationCore.cs:10687).
- `XCA/Parser/XSharpTokenExtensions.cs` (`r.XNode = new XTerminalNodeImpl(token)` ×6, `GetLiteralToken`, `IsLiteralString`, `IsAliasedExpression`, `GetValue(LiteralValueContext)`) — used by the transformation only.
- `XCA/CommandLine/XSharpParseOptions.cs:377-384` `HasOption(CompilerOption, XSharpParserRuleContext, ...)` — callers are XSharpParseErrorAnalysis.cs and XSharpCompilerGeneratedCode.cs:177 (CG9).
- `XCA/CommandLine/XSharpSpecificCompilationOptions.cs:343-385` (`PragmaBase(XSharpToken ...)`): pragma records hold an `XSharpToken`; downstream reads only `Line` / `Option` / `State` (CO1). Not a context dependency, but `PragmaOption`/`PragmaWarning` keep ANTLR tokens alive.
- `XCA/Binder/Binder_Invocation.cs:234`, `XCA/LocalRewriter/LocalRewriter_Call.cs:120`: `CsNode` = `SyntaxNode.CsNode` (C# red node cast), not the context's `CsNode`.

## 4. Counts

### Section 1 per category (103)

| cat | count |
|---|---|
| G | 17 |
| K | 9 |
| F | 47 |
| P | 8 |
| M | 15 |
| T | 1 |
| O | 6 |
| **total** | **103** |

Plus section 2 (facade implementations, 7 rows: F 5, K 1, T 1) and section 3 (CG 12 rows: K 2, M 1, O 4, P 3, F 1, F/M 1; VP1 O 1).
Also 4 rows in section 0 (the XNode/XRuleContext declarations themselves).

### Section 1 per file

| file | sites |
|---|---|
| XCA/Lowering/DiagnosticsPass.cs | 14 |
| XCA/Syntax/CSharpSyntaxTree.cs | 9 |
| XCA/Binder/Binder_Expressions.cs | 8 |
| XCA/Binder/Binder_Operators.cs | 7 |
| XCA/LocalRewriter/LocalRewriter_ClipperCall.cs | 6 |
| XCA/LocalRewriter/LocalRewriter_Latebound.cs | 6 |
| XCA/Binder/Binder_Invocation.cs | 6 |
| XCA/Symbols/SourcePropertySymbol.cs | 6 |
| XCA/Symbols/SourceMemberFieldSymbol.cs | 5 |
| XCA/Binder/Binder_Statements.cs | 4 |
| XCA/Binder/Semantics/OverloadResolution.cs | 4 |
| XCA/Binder/Semantics/Conversions.cs | 3 |
| XCA/Symbols/SourceOrdinaryMethodSymbol.cs | 3 |
| XCA/Parser/XSharpParserRuleContext.cs (doc comments) | 3 |
| XCA/LocalRewriter/LocalRewriter_Conversion.cs | 2 |
| XCA/LocalRewriter/MethodCompiler.cs | 2 |
| XCA/LocalRewriter/LocalRewriter_XBase.cs | 1 |
| XCA/Symbols/MemberSymbolExtensions.cs | 1 |
| XCA/CommandLine/Compilation.cs | 1 |
| XCA/CommandLine/XSharpCompilationOptions.cs | 1 |
| XCA/Syntax/XSharpSourceLocation.cs | 1 |
| RO/Binder/Binder_Expressions.cs | 1 |
| RO/Symbols/ConstantValueUtils.cs | 1 |
| RO/DocumentationComments/DocumentationCommentIDVisitor.PartVisitor.cs | 1 |
| RO/Symbols/Source/SourceEventSymbol.cs | 1 |
| RO/Symbols/Source/SourceOrdinaryMethodSymbol.cs | 1 |
| RO/Symbols/Source/SourcePropertySymbolBase.cs | 1 |
| RO/Syntax/CSharpSyntaxNode.cs | 1 |
| RO/Syntax/CSharpPragmaWarningStateMap.cs | 1 |
| RO/Syntax/SyntaxTreeDiagnosticEnumerator.cs | 1 |
| RO/Parser/SyntaxParser.cs | 1 |
| **31 files** | **103** |

Raw syntactic counts (for comparison with the earlier rough numbers): casts/tests to `XSharpParserRuleContext` in
section-1 files: 25 (`as`/`is`/cast incl. `XRuleContext` uses); `case XP.*Context` labels: 25, all in the one switch T6
(none in binder/lowering/symbols); specific-context `is`/`as` tests in section-1 files: 112 (137 incl. the 25 case labels; measured with rg).

## 5. Distinct facts (primary + secondary uses in section 1)

| fact | sites | uses |
|---|---|---|
| MemberAccessOperator (Dot / Colon / ColonColon / DotColon, of node, of invoked expr, of assignment target) | D4 D5 D6 D7 D8 D11 D12 E8 RB1 | 9 |
| TypedPointerTypeName (declaration's `X PTR` type name) | I1 I2 I3 I5 F1 F2 F3 | 7 |
| GetSourceLocation / GetSourceSpan | P5 P6 T3 T7 CL1 SL1 RE1 | 7 |
| GetFoxFieldAccess (IsFox, IsMPrefixed, AreaName, FieldName, ReceiverIsSimpleName, ReceiverIsSelf) | CC4 L1 L2 L4 E4 E5 | 6 |
| HasExplicitVirtual | M2 P1 P4 RS1 RS2 | 5 |
| IsCastClassExpression | C1 C2 V2 R4 (+E2) | 5 |
| CastSyntaxKind (None / VoCast / VoConversion) | E1 E2 R2 R3 | 4 |
| IsDeclaredWithIs | CC1 CC2 CC3 O7 | 4 |
| TypeOrNamespaceWrittenWithColon | D1 D2 D3 | 3 |
| HasRefArguments | CC5 CC6 L6 | 3 |
| BinaryOperatorToken | S3 O2 O4 | 3 |
| HasExplicitOverride | M3 (+P1 P4) | 3 |
| GetMemberDeclaration (internal helper, IMemberContext or child 0) | M1 P2 P3 | 3 |
| GetDocComment | DC1 DC2 RN1 | 3 |
| IsMemberAccess | L3 L5 | 2 |
| MemberLocalsUsage (HasMemVarLevel, HasMemVars, HasUndeclared, UsesPCount, Clipper) | MC2 X1 | 2 |
| IsNullPtrLiteral | S4 V1 | 2 |
| InvokedExpressionText | I4 I6 | 2 |
| HasClipperCallingConvention | Y1 RD1 | 2 |
| IsDefine | F4 DC3 | 2 |
| HasXSharpSource | T1 T5 | 2 |
| SourceLine | CO1 RP1 | 2 |
| IsDirectArgument | (D13 D14) | 2 |
| IsSourceCall | D9 | 1 |
| ArgumentWrittenWithOut | D10 | 1 |
| IsNullPszLiteral | D13 | 1 |
| StartsWithNil | D14 | 1 |
| IsDirectAssignmentOperand | (D14) | 1 |
| MemberAccessNameText | (D4) | 1 |
| IsFoxDefineClass | MC1 | 1 |
| IsFoxDimensionDeclaration | S1 | 1 |
| AssignmentOperatorToken (IsExponentAssignment) | S2 | 1 |
| IsNullOrZeroLiteral | O1 | 1 |
| IsDefineInitializer | O3 | 1 |
| NumericLiteralText | O5 | 1 |
| IsAliasedExpression | O6 | 1 |
| SourceText | E3 | 1 |
| LookupMemberMemvarOrField(name) | E6 | 1 |
| MarkEnclosingMemberHasUndeclared (write) | E7 | 1 |
| EnclosingCastSyntaxKind | V3 | 1 |
| IsQoutStatementArgument | R1 | 1 |
| DefineName | (F4) | 1 |
| DefineHasExplicitType | F5 | 1 |
| ClipperParameterCount | (RD1) | 1 |
| EndOfFileSourceNode | T2 | 1 |
| SourceFileName | T4 | 1 |
| SequencePointNode | T6 | 1 |
| DefineOrUdcOriginSpan | T8 | 1 |
| IsScript | T9 | 1 |
| IsClassVarDeclaration | RC1 | 1 |
| IsAccessAssignProperty | RS3 | 1 |
| (XNode propagation, infrastructure) | RX1 | 1 |

52 names. Existing facts that already cover their sites: ContainsExplicitCast (X5), IsMissingArgument (X6), IsNilLiteral (X7),
IsCodeblock (X8), CodeblockSourceText (X9). Merge candidates: StartsWithNil vs IsNilLiteral (different semantics today,
see D14); IsDeclaredWithIs vs the existing `XVoIsDecl` flag; IsNullPtrLiteral / IsNullPszLiteral / IsNullOrZeroLiteral /
NumericLiteralText → one `LiteralToken` fact; CastSyntaxKind + IsCastClassExpression + EnclosingCastSyntaxKind → one cast fact family;
MemberAccessOperator + MemberAccessNameText + GetFoxFieldAccess + IsMemberAccess → one `MemberAccessInfo`;
HasExplicitVirtual/Override + HasClipperCallingConvention + MemberLocalsUsage + LookupMemberMemvarOrField → one `MemberInfo`
(= today's MemberData) reachable from a symbol, not from a tree walk.

## 6. Hard sites (tree shape matters)

1. **Section 0, XSharpSyntaxTree.cs:241 — XNode inheritance.** Every red-node site gets the nearest tagged ancestor's context. E4/E5 explicitly depend on it (comment: "M.SomeVar ... AccessMember context is then connected to SomeVar ... Customer.SomeVar ... the AccessMember is then the XNode of the parent"); RD1 gets the method context from a parameter syntax; CO1 and the facade properties X5..X9 likewise.
2. **Parent checks:** D13/D14 (parent is Named/UnnamedArgument or AssignmentExpression, no left/right distinction), O3 (parent is Vodefine), R1 (parent is QoutStmt), T6 (switch over 25 parent rule kinds to pick the sequence-point node), CG4/CG6/CG8 (`Parent.Parent` is Namespace_).
3. **Unbounded parent walks:** V3 (up to Assignment/Statement looking for VoCast/VoConversion), E6/E7 (to the enclosing IMemberContext), X8/X9 (CodeblockCode → XParent).
4. **Child index:** MC1 (`GetChild(0) is FoxclassContext`), M1/P2/P3/RS1/RS2 (`GetChild(0) is IMemberContext`), CG11 (`ChildCount == 1`, `GetChild(0)`).
5. **Wrapper unwrapping (result depends on which wrapper rule the parser produced):** O1 (Literal or PrimaryExpression→Literal), O2/O4 (CodeblockCode / ArrayElement → BinaryExpression), CC5 (PrimaryExpression → CtorCall), E8 (ArrayElement → AccessMember), MC2/Y1 (Clsmethod / Foxclsmethod → Member), L1 (AccessMember → PrimaryExpression → NameExpression, 3 levels), C1 (C# parent, then assignment RHS).
6. **Rule alternative chosen:** E1/E2/R2/R3 (`primary` alternatives VoCastExpression vs VoConversionExpression), O6 (AliasedExpression), I1-I3/F3 (PtrDatatype alternative of `datatype`), S1 (Foxdimvar), RS3 (property built from `MethodContext`), RC1 (ClassvarContext vs others), X5 (TypeCast/VoCast/VoConversion anywhere in the subtree).
7. **Token-level tests that are not the question asked:** D13/D14 use "first token is NULL_PSZ/NIL" for "is the literal"; L1 `HasThisReference` = "Expr is a single SELF token"; D1 compares `GetText()` (whitespace-free token concatenation); T8 rescans the lexer token stream to find the statement end.

## 7. Writes to contexts from downstream

- **Binder_Expressions.cs:1356** `iec.Data.HasUndeclared = true;` — the binder writes into the enclosing member's MemberData
  (found by a parent walk, E7). It is read later in lowering: MethodCompiler.cs:88 → LocalRewriter_XBase.cs:458
  (`removeMemvars = data.HasMemVarLevel && !(data.HasMemVars || data.HasUndeclared)`). This is a binder → lowering
  channel that goes through the parse tree, so the facts interface needs a writable per-member slot (or the flag
  must move to the method symbol / compilation state). `MemberData` flags are a plain field updated with
  read-modify-write (`setFlags`), and binding can run concurrently — worth checking when it moves.
- **RO/Parser/SyntaxParser.cs:962** `tk.XNode = token.XNode;` — writes the C# green token, not a context (keeps the link when trivia is split off).
- **XSharpCompilerGeneratedCode.cs (section 3)** calls `trans.GenerateDefaultCtor(..., classcontext, ...)`, which sets
  `ctor.XNode = classctx` (XSharpTreeTransformationRT.cs:1649) — a transformation-side write invoked from the cross-tree pass;
  it reads `ctxt.CsNode` / `Get<T>()` (context → C# back-link) but does not write contexts itself.
- No downstream site writes `Start`, `Stop`, `CsNode` or sequence-point fields.
