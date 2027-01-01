//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using System;
using System.Collections.Immutable;
using System.Linq;
using System.Linq.Expressions;
using Microsoft.CodeAnalysis.CSharp.Symbols;
using Microsoft.CodeAnalysis.CSharp.Syntax;
using Roslyn.Utilities;

namespace Microsoft.CodeAnalysis.CSharp
{

    // extension for _factory StaticCal
    static class FactoryExtensions
    {
        public static BoundExpression StaticCall(this SyntheticBoundNodeFactory factory, NamedTypeSymbol type, string name, params BoundExpression[] arguments)
        {
            var method = type.GetMembers(name).OfType<MethodSymbol>().Where(m => m.GetParameterCount() == arguments.Length).FirstOrDefault();
            if (method is null)
                throw new InvalidOperationException($"Method {name} not found in type {type.Name}");
            return factory.Call(factory.Type(type), method, arguments);
        }
    }

    internal partial class LocalRewriter
    {
        private BoundExpression XsAdjustBoundCall(BoundExpression expression)
        {
            BoundExpression newExpression = expression;
            if (expression.Syntax is null || expression.SyntaxTree is null)
                return expression;
            var root = expression.SyntaxTree.GetRoot() as CompilationUnitSyntax;
            if (root is null)
                return expression;

            bool isStatic = _factory.CurrentFunction != null && _factory.CurrentFunction.IsStatic;

            if (expression is BoundCall bc)
            {
                // In expression lambdas the initializer can share the marked call's syntax.
                // Leave the binder registration for the original invocation.
                if (bc.WasCompilerGenerated && bc.Method?.Name == ReservedNames.InitLocalsLayout)
                    return expression;

                if (bc.Method?.Name == ReservedNames.MemVarInit && _compilation.Options.HasOption(CompilerOption.Fox3, expression.Syntax))
                {
                    if (!isStatic)
                    {
                        // For /fox3 find the __MemVarInit() call that has an object parameter
                        // and call it with Self, so that the runtime can switch the DataSession inside the method
                        var arg = _factory.This();
                        var rtType = _compilation.RuntimeFunctionsType();
                        var methods = rtType.GetMembers(ReservedNames.MemVarInit);
                        foreach (MethodSymbol m in methods)
                        {
                            if (m.ParameterCount == 1 && m.Parameters[0].Type?.SpecialType == SpecialType.System_Object)
                            {
                                var newCall = _factory.Call(null, m, arg);
                                return newCall;
                            }
                        }
                    }
                }

                // check for the FoxArrayParameter Attribute
                if (bc.Method != null && bc.Method.HasFoxArrayParameter(out var attr))
                {
                    // get the attribute and retrieve the parameter index
                    if (attr.ConstructorArguments.Count() > 0)
                    {
                        var oIndex = attr.ConstructorArguments.First().Value;
                        if (oIndex is not null)
                        {
                            var index = (int)oIndex;
                            var args = bc.Arguments;

                            if (index > 0 && index <= args.Length)
                            {
                                var arg = args[index - 1]; // index is 1 based

                                BoundExpression argToCheck = arg;
                                while (argToCheck is BoundConversion bconv)
                                {
                                    argToCheck = bconv.Operand;
                                }

                                if (argToCheck is BoundCall bc2)
                                {
                                    var method2 = bc2.Method;
                                    if (method2.Name == ReservedNames.VarGet)
                                    {
                                        var margs = bc2.Arguments;
                                        var vfpRuntimeType = _compilation.GetWellKnownType(WellKnownType.XSharp_VFP_Functions);
                                        var funcs = vfpRuntimeType.GetMembers(ReservedNames.VarGetOrCreateFoxArray);
                                        if (funcs.Length == 1 && funcs[0] is MethodSymbol symMethod)
                                        {
                                            var newCall = _factory.StaticCall(symMethod, margs);

                                            BoundExpression finalArg = newCall;
                                            if (arg is BoundConversion originalConv)
                                            {
                                                finalArg = MakeConversionNode(newCall, originalConv.Type, originalConv.Checked);
                                            }

                                            var newArgs = args.ToBuilder();
                                            newArgs[index - 1] = finalArg;
                                            newExpression = _factory.Call(bc.ReceiverOpt, bc.Method, newArgs.ToImmutable());
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }


            // The binder records calls that need access to the caller's locals under /memvar+.
            if (root.GetLocalsForFunction(expression.Syntax.CsNode, out var call))
            {
                var localsymbols = call.Symbols;
                var writeAccess = call.WriteAccess;
                if (isStatic && !localsymbols.Any(sym => sym.Name.IndexOf('$') < 0))
                    return newExpression;

                var rtType = _compilation.RuntimeFunctionsType();
                var exprs = ImmutableArray.CreateBuilder<BoundExpression>();
                var block = ImmutableArray.CreateBuilder<BoundExpression>();
                var locals = ImmutableArray.CreateBuilder<LocalSymbol>();

                var usual = _compilation.UsualType();
                _factory.Syntax = expression.Syntax;

                BoundExpression cleanup;
                if (call.Accessor != null)
                {
                    exprs.Add(_factory.StaticCall(rtType, ReservedNames.LocalsEnterLayout,
                        _factory.Local(call.Layout), _factory.Local(call.Accessor), _factory.Literal(writeAccess)));
                    cleanup = _factory.StaticCall(rtType, ReservedNames.LocalsExit);
                }
                else
                {
                    // Save the current 'HasLocals' state so we will not clear inside a recursive loop
                    // $hasLocal := __HasLocals()
                    var hasLocalvar = CreateHasLocalVar(rtType, locals, exprs);
                    cleanup = CreateLocalsClear(rtType, hasLocalvar);

                    if (!isStatic)
                    {
                        BoundExpression value = new BoundThisReference(expression.Syntax, _compilation.GetSpecialType(SpecialType.System_Object));
                        value = MakeConversionNode(value, usual, false);
                        var localname = _factory.Literal("_THIS");
                        var mcall = _factory.StaticCall(rtType, ReservedNames.LocalPut, localname, value);
                        exprs.Add(mcall);
                    }

                    foreach (var symbol in localsymbols)
                    {
                        var name = symbol.Name;
                        if (name.IndexOf('$') >= 0)
                            continue;
                        BoundExpression? localvar = null;
                        if (symbol is LocalSymbol ls)
                        {
                            localvar = _factory.Local(ls);
                        }
                        else if (symbol is ParameterSymbol ps)
                        {
                            localvar = _factory.Parameter(ps);
                        }
                        else
                        {
                            continue;
                        }
                        var varType = localvar.Type!;
                        var localname = _factory.Literal(name);
                        // __LocalPut("name", (USUAL) localvar)
                        var value = MakeConversionNode(localvar, usual, false);
                        value.WasCompilerGenerated = true;
                        var mcall = _factory.StaticCall(rtType, ReservedNames.LocalPut, localname, value);
                        exprs.Add(mcall);

                        if (!writeAccess)
                            continue;

                        // create assignment expression for inside the block that is executed when locals are updated
                        // LocalVar := (CorrectType) __LocalGet("name")
                        mcall = _factory.StaticCall(rtType, ReservedNames.LocalGet, localname);
                        value = mcall;
                        if (varType.IsArray() || varType.IsTypeParameter())
                        {
                            // There is no conversion from USUAL to these types: LocalVar := (CorrectType) (OBJECT) __LocalGet("name")
                            value = MakeConversionNode(value, _compilation.GetSpecialType(SpecialType.System_Object), false);
                        }
                        value = MakeConversionNode(value, varType, false);
                        value.WasCompilerGenerated = true;
                        var ass2 = _factory.AssignmentExpression(localvar, value);
                        block.Add(ass2);
                    }
                }
                var type = expression.Type ?? _compilation.GetSpecialType(SpecialType.System_Object);
                var isVoid = type.SpecialType == SpecialType.System_Void;
                var tempSym = _factory.SynthesizedLocal(isVoid ? usual : type);
                locals.Add(tempSym);
                var tempLocal = _factory.Local(tempSym);
                if (!isVoid)
                {
                    var callorig = _factory.AssignmentExpression(tempLocal, newExpression);
                    exprs.Add(callorig);
                }
                else
                {
                    exprs.Add(newExpression);
                }
                if (block.Count != 0)
                {
                    // create condition  __LocalsUpdated()
                    var cond = _factory.StaticCall(rtType, ReservedNames.LocalsUpdated);
                    var t = _factory.Literal(true);
                    var f = _factory.Literal(false);
                    // create a sequence with the assignment expressions, return true (because the conditional expression needs a value)
                    var assignmentsequence = _factory.Sequence(block.ToArray(), t);
                    // iif ( __localupdated(), <assignmentsequence>, false)
                    var condexpr = _factory.Conditional(cond, assignmentsequence, f, _compilation.GetSpecialType(SpecialType.System_Boolean));
                    exprs.Add(condexpr);
                }
                var enter = _factory.ExpressionStatement(exprs[0]);
                var protectedBody = _factory.Block(exprs.Skip(1).Select(_factory.ExpressionStatement).ToArray());
                var guardedCall = _factory.Try(protectedBody, ImmutableArray<BoundCatchBlock>.Empty, _factory.Block(_factory.ExpressionStatement(cleanup)));

                _needsSpilling = true;
                newExpression = _factory.SpillSequence(locals.ToImmutable(),
                    ImmutableArray.Create<BoundStatement>(enter, guardedCall),
                    isVoid ? _factory.Default(usual) : tempLocal);

            }
            return newExpression;
        }
    }
}
