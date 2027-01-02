//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable

using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.Linq;
using System.Reflection;
using Microsoft.CodeAnalysis.CSharp.Symbols;
using Microsoft.CodeAnalysis.CSharp.Syntax;
using Microsoft.CodeAnalysis.Text;
using Roslyn.Utilities;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.PooledObjects;

namespace Microsoft.CodeAnalysis.CSharp
{

    /// <summary>
    /// This portion of the binder converts an <see cref="ExpressionSyntax"/> into a <see cref="BoundExpression"/>.
    /// </summary>
    internal partial class Binder
    {

        ArrayBuilder<BoundExpression> XsGetDefaultArguments(ArrayBuilder<BoundExpression> arguments, ImmutableArray<ParameterSymbol> parameters, BindingDiagnosticBag diagnostics)
        {
            if (parameters.Length == 0)
            {
                return arguments;
            }
            for (var i = 0; i < arguments.Count; i++)
            {
                var arg = arguments[i];
                if (arg.Syntax.XIsMissingArgument)
                {

                    if (i < parameters.Length && !parameters[i].IsParams)
                    {
                        var parameter = parameters[i];
                        arguments[i] = XsDefaultValue(parameter, arg.Syntax, Compilation, diagnostics);
                    }
                    else
                    {
                        var parameter = parameters[parameters.Length - 1];
                        if (parameter.IsParams && parameter.Type.IsArray())
                        {
                            var at = (ArrayTypeSymbol)parameter.Type;
                            if (!Equals(at.ElementType, arg.Type))
                            {
                                arguments[i] = new BoundDefaultExpression(arg.Syntax, at.ElementType, false);
                            }
                        }
                    }

                }
            }
            return arguments;
        }


        private static BoundExpression XsDefaultValue(ParameterSymbol parameter, SyntaxNode syntax, CSharpCompilation compilation, BindingDiagnosticBag diagnostics)
        {
            TypeSymbol parameterType = parameter.Type;
            var defaultExpr = parameter.GetVODefaultParameter(syntax, compilation, diagnostics);
            if (defaultExpr == null)
                return null;
            if (!Equals(defaultExpr.Type, parameterType))
            {
                if (defaultExpr.Type.IsUsualType() && parameterType.IsSymbolType())
                {
                    if (defaultExpr is BoundFieldAccess bfa && bfa.FieldSymbol.Name == "_NIL")
                    {
                        Error(diagnostics, ErrorCode.WRN_ConversionFromNilNotSupported, syntax.Location, parameterType);
                    }
                }
                var implicitop = LocalRewriter.getImplicitOperatorByParameterType(parameterType, defaultExpr.Type);
                if (implicitop != null)
                {
                    var args = ImmutableArray.Create(defaultExpr);
                    var mcall = new BoundCall(syntax, null, ThreeState.False, implicitop, args, default, default, false, false, false, default, default, default, parameterType);
                    mcall.WasCompilerGenerated = true;
                    return mcall;
                }
            }
            if (parameterType is NamedTypeSymbol nts && nts.ConstructedFrom.IsPszType())
            {


                if (defaultExpr is BoundDefaultExpression)
                {
                    // ToDo
                    // when the parameter is of type PSZ and there was a literal default string
                    // then Vulcan generates a special literal array in the calling code.
                    // For example Foo(s := "abcë" AS PSZ) becomes a
                    // Foo([DefaultParameterValue("abc\x00eb", 0)] __Psz s)
                    //
                    // and in the calling code the default parameter is stored as a field of the <Module> class
                    //
                    // .field assembly static valuetype $ArrayType$5 䌤㘲␵$PSZ$_15_1 = ((61 62 63 EB 00))
                    //
                    // and a type is declared for the array size of 5 bytes. This type is declared in the global namespace:
                    //
                    // [StructLayout(LayoutKind.Explicit, Size=5, Pack=1)]
                    //    public struct $ArrayType$5
                    //    {
                    //    }
                    //
                    // The call to the function becomes
                    // Foo((__Psz) &䌤㘲␵$PSZ$_15_1);
                    // Nikos can you implement something like this ?
                    //
                    // defaultConstantValue = ConstantValue.Null;
                }
            }
            return defaultExpr;
        }
        private BoundExpression BindXsInvocationExpression(
            InvocationExpressionSyntax node,
            BindingDiagnosticBag diagnostics)
        {
            if (XsIsControlDoDefault(node))
            {
                return new BoundLiteral(node, ConstantValue.True, GetSpecialType(SpecialType.System_Boolean, diagnostics, node));
            }
            // Handle PCall() and Chr() in this special method
            BoundExpression result;
            var originalErrors = diagnostics.DiagnosticBag?.AsEnumerable().ToArray();
            if (TryBindNameofOperator(node, diagnostics, out result))
            {
                return result; // all of the binding is done by BindNameofOperator
            }
            // M(__arglist()) is legal, but M(__arglist(__arglist()) is not!
            bool isArglist = node.Expression.Kind() == SyntaxKind.ArgListExpression;
            AnalyzedArguments analyzedArguments = AnalyzedArguments.GetInstance();

            BindArgumentsAndNames(node.ArgumentList, diagnostics, analyzedArguments, allowArglist: !isArglist);
            BindPCall(node, diagnostics, analyzedArguments);

            if (isArglist)
            {
                result = BindArgListOperator(node, diagnostics, analyzedArguments);
            }
            else if (node.Expression.Kind() == SyntaxKind.ParenthesizedLambdaExpression)
            {
                UnboundLambda unboundLambda = BindAnonymousFunction((AnonymousFunctionExpressionSyntax)node.Expression, diagnostics);
                var t = TypeWithAnnotations.Create(analyzedArguments.Arguments[0].Type);
                var ts = new TypeWithAnnotations[] { t, TypeWithAnnotations.Create(Compilation.GetSpecialType(SpecialType.System_Object)) };
                var action = Compilation.GetWellKnownType(WellKnownType.System_Func_T2).ConstructIfGeneric(ts.ToImmutableArray());
                BoundLambda boundLambda = unboundLambda.BindForReturnTypeInference(action);
                ts[1] = boundLambda.InferredReturnType.TypeWithAnnotations;
                action = Compilation.GetWellKnownType(WellKnownType.System_Func_T2).ConstructIfGeneric(ts.ToImmutableArray());
                BoundExpression boundLambdaExpression = unboundLambda.Bind(action, isExpressionTree: false);
                BoundExpression boundExpression = new BoundDelegateCreationExpression(node, boundLambdaExpression, methodOpt: null, isExtensionMethod: false, wasTargetTyped: false, type: action);
                boundExpression = CheckValue(boundExpression, BindValueKind.RValueOrMethodGroup, diagnostics);
                string name = boundExpression.Kind == BoundKind.MethodGroup ? GetName(node.Expression) : null;
                result = BindInvocationExpression(node, node.Expression, name, boundExpression, analyzedArguments, diagnostics);
            }
            else
            {
                if (node.XIsChr && analyzedArguments.Arguments.Count == 1 && analyzedArguments.Arguments[0].ConstantValueOpt != null)
                {
                    var value = analyzedArguments.Arguments[0].ConstantValueOpt.Int32Value;
                    var str = new string((char)value, 1);
                    result = new BoundLiteral(node, ConstantValue.Create(str), Compilation.GetSpecialType(SpecialType.System_String));
                }
                else
                {
                    // FoxPro allows () for array indexes
                    if (Compilation.Options.HasOption(CompilerOption.FoxArraySupport, node))
                    {
                        result = BindFoxProArrayPossibleAccess(node, analyzedArguments, diagnostics);
                        if (result != null)
                        {
                            return result;
                        }
                    }

                    var methodGroupBag = BindingDiagnosticBag.GetInstance(diagnostics);
                    BoundExpression boundExpression = BindMethodGroup(node.Expression, invoked: true, indexed: false, diagnostics: methodGroupBag);
                    if (Compilation.Options.HasOption(CompilerOption.FoxArraySupport, node))
                    {
                        result = BindFoxProMemberIndexer(node, boundExpression, methodGroupBag, analyzedArguments, diagnostics);
                        if (result != null)
                        {
                            methodGroupBag.Free();
                            return result;
                        }
                    }
                    diagnostics.AddRangeAndFree(methodGroupBag);
                    boundExpression = CheckValue(boundExpression, BindValueKind.RValueOrMethodGroup, diagnostics);
                    string name = boundExpression.Kind == BoundKind.MethodGroup ? GetName(node.Expression) : null;
                    result = BindInvocationExpression(node, node.Expression, name, boundExpression, analyzedArguments, diagnostics);
                    if (result is BoundCall bc && bc.Method != null)
                    {
                        // Remove errors about passing property by reference for Clipper Calling Convention
                        if (bc.Method.HasClipperCallingConvention())
                        {
                            // when inferring a implicit variable (VAR, LOCAL IMPLIED) then we
                            // have a diagnostics object without a DiagnosticBag, so we need to check for that as well
                            if (diagnostics.DiagnosticBag?.HasAnyErrors() is true)
                            {
                                var errors = new List<Diagnostic>();
                                foreach (var error in diagnostics.DiagnosticBag.AsEnumerable())
                                {
                                    if (error.Code != (int)ErrorCode.ERR_RefProperty)
                                    {
                                        errors.Add(error);
                                    }
                                }
                                diagnostics.DiagnosticBag.Clear();
                                diagnostics.DiagnosticBag.AddRange(errors);
                            }
                        }

                        if (Compilation.Options.HasOption(CompilerOption.MemVars, node))
                        {
                            var accessLocals = bc.Method.NeedAccessToLocals(out var writeAccess);
                            var arrayParam = Compilation.Options.Dialect == XSharpDialect.FoxPro &&
                                             bc.Method.HasFoxArrayParameter(out _);
                            if (accessLocals || arrayParam)
                            {
                                var localsymbols = new List<Symbol>();
                                var binder = this;
                                if (accessLocals)
                                {
                                    while (binder != null)
                                    {
                                        localsymbols.AddRange(binder.Locals);
                                        if (binder is InMethodBinder imb)
                                        {
                                            var ms = imb.ContainingMemberOrLambda as MethodSymbol;
                                            localsymbols.AddRange(ms.Parameters);
                                            break;
                                        }
                                        binder = binder.Next;
                                    }
                                }
                                var root = node.SyntaxTree.GetRoot() as CompilationUnitSyntax;
                                if (localsymbols.Count > 0 || arrayParam)
                                {
                                    root.RegisterLocalsForFunction(node.CsNode, writeAccess, localsymbols);
                                }
                            }
                        }
                    }
                }
            }
            analyzedArguments.Free();
            // Sometimes the /vo4 rules cause an ERR_AmbigCall
            // When there was no other error then we try again
            // See https://github.com/X-Sharp/XSharpPublic/issues/1211
            if (diagnostics.DiagnosticBag?.HasAnyErrors() is true && Compilation.Options.HasOption(CompilerOption.VOSignedUnsignedConversion, node))
            {
                var hasAmbigCall = diagnostics.DiagnosticBag?.AsEnumerable().Where(e => e.Code == (int)ErrorCode.ERR_AmbigCall).Any();
                if (hasAmbigCall is true)
                {
                    // We have saved errors that were there before resolving the invocation expression in an array
                    try
                    {
                        diagnostics.Clear();
                        CSharpCompilationOptions.EnterSuppressVo4();
                        result = BindXsInvocationExpression(node, diagnostics);
                    }
                    finally
                    {
                        if (originalErrors is not null)
                            diagnostics.AddRange(originalErrors);
                        CSharpCompilationOptions.ExitSuppressVo4();
                    }
                }
            }
            return result;

        }

        private BoundExpression BindFoxProArrayPossibleAccess(InvocationExpressionSyntax node, AnalyzedArguments analyzedArguments, BindingDiagnosticBag diagnostics)
        {

            if (node.XGenerated)
                return null;
            if (node.Parent is ExpressionStatementSyntax)
            {
                //SomeFunc(1,2) is never a FoxPro array access
                return null;
            }
            // We only resolve Foo(1,2) to array access for 1 or 2 arguments that have (possible) numeric indices
            // when a different number of arguments or not numeric arguments this must be a function / method call
            var argCount = analyzedArguments.Arguments.Count;
            if (argCount == 0 || argCount > 2)
                return null;
            // Foo(@n) is always a call. The code for normal calls assigns the new value back to the variable.
            for (int i = 0; i < argCount; i++)
            {
                if (analyzedArguments.RefKind(i) != RefKind.None)
                    return null;
            }
            var arg = analyzedArguments.Arguments[0];
            if (!arg.Type.IsPossibleArrayIndex())
            {
                return null;
            }
            if (argCount == 2)
            {
                arg = analyzedArguments.Arguments[1];
                if (!arg.Type.IsPossibleArrayIndex())
                {
                    return null;
                }
            }
            var count = diagnostics.DiagnosticBag?.Count ?? 0;
            var expression = BindExpression(node.Expression, diagnostics);
            // A function call Test() should not throw an error when the function exists and no variable name 'Test' has been defined.
            if ((diagnostics.DiagnosticBag?.Count ?? 0) != count)
            {
                var tmp = DiagnosticBag.GetInstance();
                tmp.AddRange(diagnostics.DiagnosticBag.AsEnumerable().Where(d => d.Code != (int)ErrorCode.WRN_UndeclaredVariable));
                diagnostics.Clear();
                diagnostics.DiagnosticBag.AddRangeAndFree(tmp);
            }
            if (node.Parent is AssignmentExpressionSyntax aes && aes.Left == node)
            {
                // a(1,2) := something
                // this cannot be function call, so must be an array assignment
                if (expression.Kind != BoundKind.BadExpression)
                {
                    var type = expression.Type;
                    if (type.IsArrayType() || type.IsUsualType() || type.IsFoxArrayType())
                    {
                        return BindIndexerOrVOArrayAccess(node.Expression, expression, analyzedArguments, diagnostics);
                    }
                }
                // when undeclared variables are allowed then this will never happen
                // without undeclared variable this means that the variable has not been declared
                // In that case the diagnostics are OK
                return null;
            }
            if (node.Expression is SimpleNameSyntax simple)
            {
                var bag = BindingDiagnosticBag.GetInstance();
                var idVar = BindXSIdentifier(simple, invoked: false, indexed: true, diagnostics: bag, bindMethod: false,
                    bindSafe: Compilation.Options.HasOption(CompilerOption.UndeclaredMemVars, node));
                if (idVar != null && (idVar.Type.IsFoxArrayType() || idVar.Type.IsArrayType()))
                {
                    // if we find a local variable of Array Type or FoxPro Array Type then resolve to Array Access
                    // in that case NEVER a function call.
                    return BindIndexerOrVOArrayAccess(node, idVar, analyzedArguments, diagnostics);
                }
                if (idVar.Kind is BoundKind.BadExpression || idVar.Kind is BoundKind.MethodGroup)
                {
                    // this happens when undeclared variables are not allowed and the ID cannot be found
                    // return null, so the normal Binding for function / method calls can be used
                    return null;
                }
                bag.Clear();
                var idMethod = BindXSIdentifier(simple, invoked: true, indexed: false, diagnostics: bag, bindMethod: true, bindSafe: false);
                if (idMethod != null && idMethod is BoundMethodGroup bmg)
                {
                    // If the invocationExpression binds to a method or function in the runtime
                    // then we NEVER see this as a parenthesized array access
                    if (bmg.Methods.Length > 0 && bmg.Methods[0].ContainingAssembly.IsRT())
                        return null;
                    if (!bmg.Methods[0].IsStatic)
                    {
                        // instance method calls should have this. or self: prefix to distinguish from array access
                        idMethod = null;
                    }
                }
                if (idMethod == null)
                {
                    // so we have an id and we cannot find a static method call.
                    return BindIndexerOrVOArrayAccess(node, idVar, analyzedArguments, diagnostics);
                }
                // when we get here then we have found both a function and a (undeclared) variable
                string strName = simple.Identifier.Text;
                if (idVar is BoundPropertyAccess bpa)
                    strName = bpa.PropertySymbol.Name;
                var name = ConstantValue.Create(strName);
                var args = new List<BoundExpression>();
                args.Add(new BoundLiteral(node, name, Compilation.GetSpecialType(SpecialType.System_String)));
                args.Add(idVar);
                args.AddRange(analyzedArguments.Arguments);
                // Generate __FoxArrayAccess(name, value, dim1)
                // or Generate __FoxArrayAccess(name, value, dim1, dim2)
                var type = new BoundTypeExpression(node, null, Compilation.GetWellKnownType(WellKnownType.XSharp_VFP_Functions));
                return MakeInvocationExpression(node, type, ReservedNames.FoxArrayAccess, args.ToImmutableArray(), diagnostics);
            }
            if (node.Expression.Kind() == SyntaxKind.SimpleMemberAccessExpression
                && node.Expression is MemberAccessExpressionSyntax maes &&
                maes.Expression is IdentifierNameSyntax ins)
            {
                // oTest:DoSomething(1)
                // this may be a method call or a array access
                // we have to decide at runtime


                var bag = BindingDiagnosticBag.GetInstance();
                var idVar = BindXSIdentifier(ins, invoked: false, indexed: false, diagnostics: bag, bindMethod: false, bindSafe: false);
                if (idVar.Type.IsUsualType() || idVar.Type.IsObjectType())
                {

                    var strName = maes.Name.Identifier.Text.Trim();       // DoSomething
                    return MakeFoxIVarGetOrSend(node, idVar, strName, analyzedArguments, diagnostics);
                }
            }
            return null;
        }

        /// <summary>
        /// Generate __IVarGetOrSend(receiver, name, args): the runtime decides if this calls a method or reads an element.
        /// </summary>
        private BoundExpression MakeFoxIVarGetOrSend(SyntaxNode node, BoundExpression receiver, string memberName,
            AnalyzedArguments analyzedArguments, BindingDiagnosticBag diagnostics)
        {
            if (!Compilation.Options.HasOption(CompilerOption.LateBinding, node))
            {
                diagnostics.Add(new CSDiagnostic(new CSDiagnosticInfo(ErrorCode.WRN_UndeclaredMember, receiver.Type, memberName, "property or method", "call"), node.Location));
            }
            var args = new List<BoundExpression>();
            args.Add(receiver);
            args.Add(new BoundLiteral(node, ConstantValue.Create(memberName), Compilation.GetSpecialType(SpecialType.System_String)));
            foreach (var arg in analyzedArguments.Arguments)
            {
                // A method can have parameters of any type, so pass the arguments as USUAL.
                // Otherwise a string in a USUAL is converted to a number, and 2.5 becomes 2.
                if (arg.Type is null || arg.Type.IsUsualType())
                {
                    args.Add(arg);
                }
                else
                {
                    args.Add(CreateConversion(arg, Compilation.UsualType(), diagnostics));
                }
            }
            var type = new BoundTypeExpression(node, null, Compilation.GetWellKnownType(WellKnownType.XSharp_VFP_Functions));
            return MakeInvocationExpression((ExpressionSyntax)node, type, ReservedNames.FoxIVarGetOrSend, args.ToImmutableArray(), diagnostics);
        }

        /// <summary>
        /// FoxPro allows [] for method calls: oCollection.Item[1] is the same as oCollection.Item(1).
        /// </summary>
        /// <returns>The call, or null when this must be bound as an element access</returns>
        private BoundExpression TryBindFoxProBracketCall(ElementAccessExpressionSyntax node, BoundExpression receiver, BindingDiagnosticBag diagnostics)
        {
            if (Compilation.Options.Dialect != XSharpDialect.FoxPro || node.XGenerated)
                return null;
            if (node.Expression is not MemberAccessExpressionSyntax memberAccess ||
                memberAccess.Kind() != SyntaxKind.SimpleMemberAccessExpression)
                return null;
            var isMethod = receiver is BoundMethodGroup group && group.Methods.Length > 0;
            // The indexes of an element access must be adjusted when /az is used. __IVarGetOrSend() does not do that.
            var isLateBound = receiver is BoundDynamicMemberAccess dynamicMember &&
                (dynamicMember.Receiver.Type.IsUsualType() || dynamicMember.Receiver.Type.IsObjectType()) &&
                !Compilation.Options.HasOption(CompilerOption.ArrayZero, node);
            if (!isMethod && !isLateBound)
                return null;
            if (IsWrittenElement(node))
                return null;

            var analyzedArguments = AnalyzedArguments.GetInstance();
            try
            {
                BindArgumentsAndNames(node.ArgumentList, diagnostics, analyzedArguments);
                if (isMethod)
                {
                    return BindInvocationExpression(node, node.Expression, GetName(node.Expression), receiver, analyzedArguments, diagnostics);
                }
                var member = (BoundDynamicMemberAccess)receiver;
                return MakeFoxIVarGetOrSend(node, member.Receiver, member.Name, analyzedArguments, diagnostics);
            }
            finally
            {
                analyzedArguments.Free();
            }
        }

        /// <summary>
        /// Is this element assigned or passed by reference? Then it cannot be a method call.
        /// </summary>
        private static bool IsWrittenElement(ElementAccessExpressionSyntax node)
        {
            return node.Parent switch
            {
                AssignmentExpressionSyntax assignment => assignment.Left == node,
                PostfixUnaryExpressionSyntax postfix => postfix.Kind() is SyntaxKind.PostIncrementExpression or SyntaxKind.PostDecrementExpression,
                PrefixUnaryExpressionSyntax prefix => prefix.Kind() is SyntaxKind.PreIncrementExpression or SyntaxKind.PreDecrementExpression or SyntaxKind.AddressOfExpression,
                ArgumentSyntax argument => argument.RefKindKeyword.Kind() != SyntaxKind.None,
                RefExpressionSyntax => true,
                _ => false,
            };
        }
        /// <summary>
        /// oForm.Pages(2), _SCREEN.Forms(1), oColl("key"): in FoxPro a property or field that holds an indexed
        /// object (a collection, an array) is indexed with (), like an array. Such a member can never be called,
        /// so this is only tried when the member was found but is not invocable (ERR_NonInvocableMemberCalled), and
        /// the normal binding is not slowed down.
        /// </summary>
        private BoundExpression BindFoxProMemberIndexer(InvocationExpressionSyntax node, BoundExpression methodGroup, BindingDiagnosticBag methodGroupDiagnostics,
            AnalyzedArguments analyzedArguments, BindingDiagnosticBag diagnostics)
        {
            if (node.XGenerated || node.Parent is ExpressionStatementSyntax)
                return null;
            if (node.Expression is not MemberAccessExpressionSyntax memberAccess || analyzedArguments.Arguments.Count == 0)
                return null;
            if (methodGroup.ResultKind != LookupResultKind.NotInvocable &&
                methodGroupDiagnostics.DiagnosticBag?.AsEnumerable().Any(d => d.Code == (int)ErrorCode.ERR_NonInvocableMemberCalled) != true)
                return null;
            var memberBag = BindingDiagnosticBag.GetInstance(diagnostics);
            var member = BindExpression(memberAccess, memberBag, invoked: false, indexed: true);
            if (member is BoundPropertyGroup propertyGroup)
            {
                // PROPERTY Buttons[i AS INT]: oGroup.Buttons(2) is the same as oGroup.Buttons[2]
                diagnostics.AddRangeAndFree(memberBag);
                return BindIndexedPropertyAccess(node, propertyGroup.ReceiverOpt, propertyGroup.Properties, analyzedArguments, diagnostics);
            }
            if ((member.Kind == BoundKind.PropertyAccess || member.Kind == BoundKind.FieldAccess)
                && !memberBag.HasAnyErrors() && IsFoxIndexableMemberType(member.Type))
            {
                diagnostics.AddRangeAndFree(memberBag);
                if (analyzedArguments.Arguments.Count == 1 && IsFoxMemberArray(member) && !analyzedArguments.Arguments[0].Type.IsStringType())
                {
                    // oForm.Controls(1), oGrid.Columns(1): these collections start with 0, but in VFP the first element is 1
                    var int32 = Compilation.GetSpecialType(SpecialType.System_Int32);
                    var index = CreateConversion(analyzedArguments.Arguments[0], int32, diagnostics);
                    index = SubtractIndex(index, diagnostics, SpecialType.System_Int32);
                    index.WasCompilerGenerated = true;
                    analyzedArguments.Arguments[0] = index;
                }
                // bound exactly like x.Prop[i]
                return BindElementAccessCore(node, member, analyzedArguments, diagnostics);
            }
            memberBag.Free();
            return null;
        }

        /// <summary>
        /// Is this a property such as Controls or Columns: a member array in VFP, but a zero based list in Windows Forms?
        /// The same rule is used at run time by __FoxGetMemberElement() in XSharp.VFP.
        /// </summary>
        private static bool IsFoxMemberArray(BoundExpression member)
        {
            if (member is not BoundPropertyAccess access || member.Type is not NamedTypeSymbol type)
                return false;
            if (!type.AllInterfacesNoUseSiteDiagnostics.Any(i => i.Name == "IList" && i.Arity == 0))
                return false;
            return type.ContainingAssembly?.Name == "System.Windows.Forms" ||
                access.PropertySymbol.ContainingAssembly?.Name == "XSharp.VFP.UI";
        }

        private static bool IsFoxIndexableMemberType(TypeSymbol type)
        {
            // USUAL, OBJECT and dynamic members are resolved at run time; a delegate can really be called
            if (type is null || type.IsUsualType() || type.IsObjectType() || type.IsDynamic() || type.IsDelegateType())
                return false;
            if (type.IsArray() || type.IsArrayType() || type.IsFoxArrayType())
                return true;
            if (type is not NamedTypeSymbol named)
                return false;
            for (var t = named; t is not null; t = t.BaseTypeNoUseSiteDiagnostics)
            {
                if (t.GetMembers(WellKnownMemberNames.Indexer).Any(m => m is PropertySymbol))
                    return true;
            }
            foreach (var iface in named.AllInterfacesNoUseSiteDiagnostics)
            {
                if (iface.GetMembers(WellKnownMemberNames.Indexer).Any(m => m is PropertySymbol))
                    return true;
            }
            return false;
        }

        private void BindPCall(InvocationExpressionSyntax node, BindingDiagnosticBag diagnostics, AnalyzedArguments analyzedArguments)
        {
            if (node.XPCall && node.Expression is GenericNameSyntax)
            {
                var gns = node.Expression as GenericNameSyntax;
                var arg = gns.TypeArgumentList.Arguments[0];
                var method = arg.ToFullString();
                bool native = method.IndexOf(XSharpSpecialNames.NativePrefix, XSharpString.Comparison) >= 0;
                bool pcall = method.IndexOf(XSharpSpecialNames.PCallPrefix) >= 0;
                if (native)
                {
                    BindCallNativeAndDelegate(node, analyzedArguments.Arguments, diagnostics, arg, pcall);
                }
                else
                {
                    BindCallAndDelegate(node, analyzedArguments.Arguments, diagnostics, arg, pcall);
                }

            }

        }
        private string GetTypedPtrName(IXParseTree xNode)
        {
            // GLobals and Instance variables are all of type ClassvarContext
            if (xNode is XP.ClassvarContext cvc)
            {
                var pdtc = cvc.DataType as XP.PtrDatatypeContext;
                if (pdtc != null)
                    return pdtc.TypeName.GetText();

            }
            // Locals are of type LocalVarContext
            else if (xNode is XP.LocalvarContext lvc)
            {
                var pdtc = lvc.DataType as XP.PtrDatatypeContext;
                if (pdtc != null)
                    return pdtc.TypeName.GetText();
            }
            else if (xNode is XP.VostructmemberContext smc)
            {
                var pdtc = smc.DataType as XP.PtrDatatypeContext;
                if (pdtc != null)
                    return pdtc.TypeName.GetText();

            }
            return null;
        }
        private void BindCallAndDelegate(InvocationExpressionSyntax node, ArrayBuilder<BoundExpression> args,
                BindingDiagnosticBag diagnostics, TypeSyntax type, bool pcall)
        {
            var XNode = node.XNode as XP.MethodCallContext;
            string method = XNode?.Expr.GetText();
            if (string.IsNullOrEmpty(method))
                method = pcall ? "PCALL" : "CCALL";
            if (!ValidatePCallArguments(node, args, diagnostics, method))
                return;
            var kind = args[0].Kind;
            if (kind != BoundKind.Local && kind != BoundKind.FieldAccess)
            {
                Error(diagnostics, ErrorCode.ERR_PCallFirstArgument, node, method, "typed function pointer");
                return;
            }
            string methodName = null;
            // Note that this does not get the syntax of the argument itself
            // but the syntax of the place where the symbol (Global, Field or Local) that the argument points to was defined
            SyntaxReference syntaxref = null;
            if (kind == BoundKind.FieldAccess)
            {
                var bfa = args[0] as BoundFieldAccess;  // Global or Field
                if (bfa != null && bfa.ExpressionSymbol.DeclaringSyntaxReferences.Length > 0)
                {
                    syntaxref = bfa.ExpressionSymbol.DeclaringSyntaxReferences[0] as SyntaxReference;
                }
            }
            else if (kind == BoundKind.Local)
            {
                var bl = args[0] as BoundLocal;         // Local
                if (bl != null && bl.LocalSymbol?.DeclaringSyntaxReferences.Length > 0)
                {
                    syntaxref = bl.LocalSymbol.DeclaringSyntaxReferences[0] as SyntaxReference;
                }
            }
            if (syntaxref != null)
            {
                CSharpSyntaxNode syntaxnode = syntaxref.GetSyntax() as CSharpSyntaxNode;
                var xNode = syntaxnode?.XNode;
                methodName = GetTypedPtrName(xNode);
            }

            if (methodName == null)
            {
                // first argument for pcall must be typed ptr
                Error(diagnostics, ErrorCode.ERR_PCallFirstArgument, node, method, "typed function pointer");
                return;
            }
            var lookupResult = LookupResult.GetInstance();
            var useSiteInfo = new CompoundUseSiteInfo<AssemblySymbol>(null, Compilation.Assembly);
            LookupOptions options = LookupOptions.AllMethodsOnArityZero;
            options |= LookupOptions.MustNotBeInstance;
            this.LookupSymbolsWithFallback(lookupResult, methodName, arity: 0, useSiteInfo: ref useSiteInfo, options: options);
            SourceMethodSymbol methodSym = null;
            if (lookupResult.IsClear)
            {
                // Cannot locate types pointer for pcall
                Error(diagnostics, ErrorCode.ERR_PCallTypedPointerName, node, method, methodName);
                methodSym = null;
            }
            else if (lookupResult.IsMultiViable)
            {
                foreach (var symbol in lookupResult.Symbols)
                {
                    if (symbol.DeclaringCompilation == this.Compilation && symbol is SourceMethodSymbol)
                    {
                        methodSym = (SourceMethodSymbol)symbol;
                        break;
                    }
                }
            }
            else
            {
                methodSym = (SourceMethodSymbol)lookupResult.Symbols[0];
            }
            if (methodSym != null)
            {
                lookupResult.Clear();
                var ts = FindPCallDelegateType(type as IdentifierNameSyntax);
                if (ts is { } && ts.IsDelegateType())
                {
                    SourceDelegateMethodSymbol delmeth = ts.DelegateInvokeMethod() as SourceDelegateMethodSymbol;
                    // clone the parameters from the methodSym
                    var builder = ArrayBuilder<ParameterSymbol>.GetInstance();
                    foreach (var par in methodSym.Parameters)
                    {
                        var parameter = new SourceSimpleParameterSymbol(
                            owner: delmeth,
                            parameterType: TypeWithAnnotations.Create(par.Type),
                            ordinal: par.Ordinal,
                            refKind: par.RefKind,
                            name: par.Name,
                            locations: par.Locations);
                        builder.Add(parameter);
                    }
                    delmeth.InitializeParameters(builder.ToImmutableAndFree());
                    delmeth.SetReturnType(TypeWithAnnotations.Create(methodSym.ReturnType));
                }
                else
                {
                    Error(diagnostics, ErrorCode.ERR_PCallResolveGeneratedDelegate, node, method, type.ToString());
                }
            }
            return;
        }
        private TypeSymbol FindPCallDelegateType(IdentifierNameSyntax type)
        {
            if (type == null)
                return null;
            var lookupResult = LookupResult.GetInstance();
            try
            {
                var useSiteInfo = new CompoundUseSiteInfo<AssemblySymbol>(null, Compilation.Assembly);
                LookupOptions options = LookupOptions.NamespacesOrTypesOnly;
                this.LookupSymbolsSimpleName(lookupResult, null, type.Identifier.Text, 0, null, options, false, ref useSiteInfo);
                if (lookupResult.IsSingleViable)
                {
                    return lookupResult.Symbols[0] as TypeSymbol;
                }

                return null;
            }
            finally
            {
                lookupResult.Free();
            }
        }

        private bool ValidatePCallArguments(InvocationExpressionSyntax node, ArrayBuilder<BoundExpression> args,
                BindingDiagnosticBag diagnostics, string method)
        {
            bool ok = args.Count == 1;
            if (ok)
            {
                var argType = args[0].Type;
                ok = TypeSymbol.Equals(argType, Compilation.GetSpecialType(SpecialType.System_IntPtr));
                ok = ok | argType.IsVoidPointer();
                ok = ok | argType.IsPointerType();
            }
            if (!ok)
            {
                Error(diagnostics, ErrorCode.ERR_PCallFirstArgument, node, method, "pointer");
            }
            return ok;
        }

        private void BindCallNativeAndDelegate(InvocationExpressionSyntax node, ArrayBuilder<BoundExpression> args,
                BindingDiagnosticBag diagnostics, TypeSyntax type, bool pcall)
        {
            var XNode = node.XNode as XP.MethodCallContext;
            string method = XNode?.Expr.GetText();
            if (string.IsNullOrEmpty(method))
                method = pcall ? "PCALLNATIVE" : "CCALLNATIVE";
            if (!ValidatePCallArguments(node, args, diagnostics, method))
                return;
            // Our parent is the invocation expression of the delegate
            AnalyzedArguments analyzedArguments = AnalyzedArguments.GetInstance();
            try
            {
                var ts = FindPCallDelegateType(type as IdentifierNameSyntax);
                if (ts is { } && ts.IsDelegateType())
                {
                    var delmeth = ts.DelegateInvokeMethod() as SourceDelegateMethodSymbol;
                    // create new parameters based on the parameters from out parent call
                    var invoke = node.Parent as InvocationExpressionSyntax;
                    var realargs = invoke.ArgumentList;
                    var delparams = ts.DelegateParameters();
                    BindArgumentsAndNames(realargs, diagnostics, analyzedArguments);
                    var builder = ArrayBuilder<ParameterSymbol>.GetInstance();
                    int i = 0;
                    foreach (var expr in analyzedArguments.Arguments)
                    {
                        var ptype = expr.Type;
                        if (ptype is null)
                            ptype = new PointerTypeSymbol(TypeWithAnnotations.Create(Compilation.GetSpecialType(SpecialType.System_Void)));
                        var parameter = new SourceSimpleParameterSymbol(
                            owner: delmeth,
                            parameterType: TypeWithAnnotations.Create(ptype),
                            ordinal: i,
                            refKind: delparams[i].RefKind,
                            name: delparams[i].Name,
                            locations: delparams[i].Locations);
                        builder.Add(parameter);
                        i++;
                    }
                    delmeth.InitializeParameters(builder.ToImmutableAndFree());
                }
                else
                {
                    Error(diagnostics, ErrorCode.ERR_PCallResolveGeneratedDelegate, node, method, type.ToString());
                }

                return;
            }
            finally
            {
                analyzedArguments.Free();
            }
        }

        internal void RemoveNamespacesFromResult(LookupResult result)
        {
            var correctSymbols = ArrayBuilder<Symbol>.GetInstance();
            try
            {
                foreach (var s in result.Symbols)
                {
                    if (s.Kind != SymbolKind.Namespace)
                        correctSymbols.Add(s);
                }
                if (correctSymbols.Count != result.Symbols.Count)
                {
                    result.Clear();
                    result.Symbols.AddRange(correctSymbols);
                }
                return;
            }
            finally
            {
                correctSymbols.Free();
            }
        }

    }
}
