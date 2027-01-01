//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using Microsoft.CodeAnalysis.CSharp.Symbols;
using Microsoft.CodeAnalysis.CSharp.Syntax;
using CallerLocals = Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax.CompilationUnitSyntax.CallerLocals;

namespace Microsoft.CodeAnalysis.CSharp
{
    // Build the accessors before closure conversion. The call rewriter still owns
    // evaluation order, result temporaries and the try/finally around each call.
    internal sealed class CallerLocalRewriter : BoundTreeRewriterWithStackGuardWithoutRecursionOnTheLeftOfBinaryOperator
    {
        private readonly CompilationUnitSyntax _root;
        private readonly SyntheticBoundNodeFactory _factory;
        private readonly MethodSymbol _enter;
        private readonly int _methodOrdinal;
        private int _layoutOrdinal;
        private readonly Stack<(BoundNode Node, ImmutableArray<LocalSymbol> Locals)> _scopes = new();
        private readonly Dictionary<BoundNode, List<CallerLocals>> _calls = new();

        private CallerLocalRewriter(CompilationUnitSyntax root, SyntheticBoundNodeFactory factory, MethodSymbol enter, int methodOrdinal)
        {
            _root = root;
            _factory = factory;
            _enter = enter;
            _methodOrdinal = methodOrdinal;
        }

        internal static BoundStatement Rewrite(MethodSymbol method, BoundStatement body, int methodOrdinal, TypeCompilationState state, BindingDiagnosticBag diagnostics)
        {
            if (method.IsAsync || method.IsIterator || method.ContainingType.IsValueType && !method.IsStatic ||
                body.SyntaxTree?.GetRoot() is not CompilationUnitSyntax { HasCallerLocals: true } root)
                return body;

            var rt = state.Compilation.RuntimeFunctionsType();
            if (rt?.GetMembers(ReservedNames.LocalsEnterLayout).FirstOrDefault() is not MethodSymbol { ParameterCount: 3 } enter ||
                rt.GetMembers(ReservedNames.InitLocalsLayout).IsEmpty || rt.GetMembers(ReservedNames.LocalsExit).IsEmpty)
                return body;

            var factory = new SyntheticBoundNodeFactory(method, body.Syntax, state, diagnostics);
            var rewriter = new CallerLocalRewriter(root, factory, enter, methodOrdinal);
            return (BoundStatement)rewriter.Visit(body);
        }

        private NamedTypeSymbol DelegateType => (NamedTypeSymbol)_enter.Parameters[1].Type;

        public override BoundNode VisitBlock(BoundBlock node)
        {
            _scopes.Push((node, node.Locals));
            var block = (BoundBlock)base.VisitBlock(node)!;
            _scopes.Pop();
            if (!_calls.TryGetValue(node, out var calls))
                return block;

            _factory.Syntax = node.Syntax;
            var locals = block.Locals.ToBuilder();
            var initializers = Accessors(calls, locals);
            return block.Update(locals.ToImmutable(), block.LocalFunctions, block.HasUnsafeModifier,
                block.Instrumentation, block.Statements.InsertRange(0, initializers));
        }

        // FOR VAR declares its control variable outside the repeated body.
        public override BoundNode VisitForStatement(BoundForStatement node)
        {
            _scopes.Push((node, node.OuterLocals));
            var loop = (BoundForStatement)base.VisitForStatement(node)!;
            _scopes.Pop();
            if (!_calls.TryGetValue(node, out var calls))
                return loop;

            _factory.Syntax = node.Syntax;
            var locals = loop.OuterLocals.ToBuilder();
            var initializers = Accessors(calls, locals);
            if (loop.Initializer != null)
                initializers.Add(loop.Initializer);
            return loop.Update(locals.ToImmutable(), _factory.StatementList(initializers.ToImmutableArray()),
                loop.InnerLocals, loop.Condition, loop.Increment, loop.Body, loop.BreakLabel, loop.ContinueLabel);
        }

        private List<BoundStatement> Accessors(List<CallerLocals> calls, ImmutableArray<LocalSymbol>.Builder locals)
        {
            var initializers = new List<BoundStatement>();
            // Only merge calls that refer to the very same declarations.
            while (calls.Count != 0)
            {
                var first = calls[0];
                var names = first.Symbols.Where(s => s.Name.IndexOf('$') < 0).Select(s => s.Name).ToList();
                if (IncludeReceiver)
                    names.Insert(0, "_THIS");
                if (names.Distinct(StringComparer.OrdinalIgnoreCase).Count() != names.Count)
                {
                    calls.RemoveAt(0);
                    continue;
                }

                var layout = _factory.SynthesizedLocal(_enter.Parameters[0].Type);
                locals.Add(layout);
                initializers.Add(_factory.Assignment(_factory.Local(layout), CachedLayout(names)));
                var accessor = _factory.SynthesizedLocal(DelegateType);
                locals.Add(accessor);
                bool writable = false;
                for (int i = calls.Count - 1; i >= 0; i--)
                {
                    var call = calls[i];
                    if (!call.Symbols.SequenceEqual(first.Symbols))
                        continue;
                    call.Layout = layout;
                    call.Accessor = accessor;
                    writable |= call.WriteAccess;
                    calls.RemoveAt(i);
                }
                var lambda = MakeAccessor(first.Symbols, writable);
                initializers.Add(_factory.Assignment(_factory.Local(accessor), lambda));
            }
            return initializers;
        }

        // Only the name-to-slot map is shared across invocations. The array of
        // names is constructed on a cache miss, outside the repeated calls.
        private BoundExpression CachedLayout(List<string> names)
        {
            var f = _factory;
            var owner = f.TopLevelMethod!.ContainingType;
            var field = new SynthesizedFieldSymbol(owner, _enter.Parameters[0].Type,
                $"<>locals__{_methodOrdinal}_{_layoutOrdinal++}", isStatic: true);
            f.AddField(owner, field);
            var array = f.Array(f.SpecialType(SpecialType.System_String),
                names.Select(name => (BoundExpression)f.Literal(name)).ToImmutableArray());
            var init = f.StaticCall(_enter.ContainingType, ReservedNames.InitLocalsLayout, f.Field(null, field), array);
            return f.Coalesce(f.Field(null, field), init);
        }

        public override BoundNode VisitCall(BoundCall node)
        {
            if (_scopes.Count != 0 && node.Syntax is InvocationExpressionSyntax syntax &&
                _root.GetLocalsForFunction(syntax.CsNode, out var call, remove: false) &&
                node.Method.NeedAccessToLocals(out _))
                Register(call);
            return base.VisitCall(node)!;
        }

        private bool IncludeReceiver => !_factory.CurrentFunction!.IsStatic && !_factory.TopLevelMethod!.IsStatic;

        private void Register(CallerLocals call)
        {
            var symbols = call.Symbols.Where(s => s.Name.IndexOf('$') < 0).ToArray();
            if (symbols.Length == 0 && !IncludeReceiver || !symbols.All(CanCapture))
                return;

            // Use the innermost declaring scope. A foreach/catch variable or a
            // nested lambda needs its own activation in the current block.
            var scope = _scopes.FirstOrDefault(b => b.Locals.Any(l => symbols.Contains(l))).Node ?? _scopes.Last().Node;
            if (_factory.CurrentFunction is LambdaSymbol || symbols.OfType<LocalSymbol>().Any(l => !_scopes.Any(b => b.Locals.Contains(l))))
                scope = _scopes.Peek().Node;
            if (!_calls.TryGetValue(scope, out var calls))
                _calls.Add(scope, calls = new List<CallerLocals>());
            calls.Add(call);
        }

        private static bool CanCapture(Symbol symbol) => symbol switch
        {
            LocalSymbol l => l.RefKind == RefKind.None && !l.IsConst && !l.IsFixed &&
                !l.Type.IsRefLikeType && !l.Type.IsPointerType(),
            ParameterSymbol p => p.RefKind == RefKind.None && !p.Type.IsRefLikeType && !p.Type.IsPointerType(),
            _ => false
        };

        public override BoundNode VisitLambda(BoundLambda node)
        {
            if (node.Symbol.IsAsync || node.Type?.IsExpressionTree() == true)
                return node;
            var outer = _factory.CurrentFunction;
            _factory.CurrentFunction = node.Symbol;
            var result = base.VisitLambda(node)!;
            _factory.CurrentFunction = outer;
            return result;
        }

        public override BoundNode VisitLocalFunctionStatement(BoundLocalFunctionStatement node) => node;

        private BoundExpression MakeAccessor(List<Symbol> symbols, bool writable)
        {
            var f = _factory;
            var owner = f.CurrentFunction!;
            var parent = (CSharpSyntaxNode)f.Syntax;
            var binder = f.Compilation.GetBinder(parent);
            // Give the synthesized anonymous method a location in the enclosing
            // block so closure debug information uses the original syntax tree.
            var template = SyntaxFactory.AnonymousMethodExpression(default(SyntaxTokenList), SyntaxFactory.MissingToken(SyntaxKind.DelegateKeyword),
                null, SyntaxFactory.Block(), null);
            var syntax = (CSharpSyntaxNode)template.Green.CreateRed(parent, parent.SpanStart);
            var unbound = UnboundLambda.Create(syntax, binder, false, RefKind.None, default,
                default, default, default, default, default, default, null, default, false, false);
            unbound.WasCompilerGenerated = true;
            var lambda = unbound.Data.CreateLambdaSymbol(DelegateType, owner);
            var usual = f.Compilation.UsualType();
            bool receiverNeeded = IncludeReceiver;
            f.CurrentFunction = lambda;
            var slot = f.Parameter(lambda.Parameters[0]);
            var write = f.Parameter(lambda.Parameters[1]);
            var value = f.Parameter(lambda.Parameters[2]);
            var cases = ImmutableArray.CreateBuilder<SyntheticBoundNodeFactory.SyntheticSwitchSection>();
            if (receiverNeeded)
            {
                var receiver = new BoundThisReference(parent, f.TopLevelMethod!.ContainingType);
                cases.Add(f.SwitchSection(0, f.Return(f.Convert(usual, f.Convert(f.SpecialType(SpecialType.System_Object), receiver)))));
            }
            foreach (var symbol in symbols)
            {
                if (symbol.Name.IndexOf('$') >= 0)
                    continue;
                BoundExpression target = symbol is LocalSymbol local ? f.Local(local) : f.Parameter((ParameterSymbol)symbol);
                var get = f.Return(f.Convert(usual, target));
                if (!writable)
                {
                    cases.Add(f.SwitchSection(cases.Count, get));
                    continue;
                }
                BoundExpression input = value;
                var type = target.Type!;
                if (type.IsArray() || type.IsTypeParameter())
                    input = f.Convert(f.SpecialType(SpecialType.System_Object), input);
                var set = f.Assignment(target, f.Convert(type, input));
                cases.Add(f.SwitchSection(cases.Count, f.If(write, f.Block(set, f.Return(value))), get));
            }
            var body = f.Block(f.Switch(slot, cases.ToImmutable()), f.Return(value));
            f.CurrentFunction = owner;
            var bound = new BoundLambda(syntax, unbound, lambda, body, ReadOnlyBindingDiagnostic<AssemblySymbol>.Empty,
                binder, DelegateType) { WasCompilerGenerated = true };
            return new BoundDelegateCreationExpression(parent, bound, null, false, false, DelegateType) { WasCompilerGenerated = true };
        }
    }
}
