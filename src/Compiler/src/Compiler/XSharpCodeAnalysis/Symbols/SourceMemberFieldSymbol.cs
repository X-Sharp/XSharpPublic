//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using Microsoft.CodeAnalysis.CSharp.Emit;
using Microsoft.CodeAnalysis.CSharp.Syntax;
using Roslyn.Utilities;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.Threading;
using Microsoft.CodeAnalysis.Text;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

namespace Microsoft.CodeAnalysis.CSharp.Symbols
{
    internal partial class SourceMemberFieldSymbol : SourceFieldSymbolWithSyntaxReference
    {
        string currentDefine = null; // to detect recursion
        internal TypeWithAnnotations GetVOGlobalType(CSharpCompilation compilation, TypeSyntax typeSyntax, Binder binder, ConsList<FieldSymbol> fieldsBeingBound)
        {
            var xNode = this.SyntaxNode.XFacts;
            if (compilation.Options.HasOption(CompilerOption.ResolveTypedFunctionPointersToPtr,this.SyntaxNode))
            {
                // A typed PTR in a Class Var / VO Global, a Structure or Union Member or a Local Variable:
                // User Define Typename PTR
                // change the type from typed ptr to just ptr
                if (xNode?.IsNamedTypedPointer == true)
                {
                    // So we have a global as typed ptr
                    return TypeWithAnnotations.Create(compilation.GetSpecialType(SpecialType.System_IntPtr));
                }

            }
            TypeSymbol type;
            // HACK: RvdH: I am not sure why, but we need to make sure this code is only run synchronously.
            // This seems to be related to defines that are dependent on other defines.
            lock (this)
            {
                if (xNode?.IsDefine == true)
                {
                    var vodef = xNode;
                    BindingDiagnosticBag diagnostics = BindingDiagnosticBag.GetInstance();
                    // detect recursion: define depends on itself, like in DEFINE FOO := FOO + 1
                    if (XSharpString.Equals(vodef.DefineName, currentDefine))
                    {
                        currentDefine = null;
                        return default;
                    }
                    // now try to deduce the type from the assignment expression of the VODEFINE
                    currentDefine = vodef.DefineName;
                    type = binder.BindType(typeSyntax, diagnostics).Type;
                    fieldsBeingBound = new ConsList<FieldSymbol>(this, fieldsBeingBound);
                    var declarator = (VariableDeclaratorSyntax)this.DeclaringSyntaxReferences.AsSingleton().GetSyntax();
                    var initializerBinder = new ImplicitlyTypedFieldBinder(binder, fieldsBeingBound);
                    var initializerOpt = initializerBinder.BindInferredVariableInitializer(diagnostics, RefKind.None, declarator.Initializer, declarator);
                    var repeat = 0;
                    while (initializerOpt is { } && initializerOpt.ConstantValueOpt == null && repeat < 5)
                    {
                        repeat += 1;
                        diagnostics.Clear();
                        initializerOpt = initializerBinder.BindInferredVariableInitializer(diagnostics, RefKind.None, declarator.Initializer, declarator);
                    }
                    if (initializerOpt is { } && !Equals(type, initializerOpt.Type))
                    {
                        type = initializerOpt.Type;
                    }
                    if (initializerOpt != null && !type.IsPszType())
                    {
                        if (initializerOpt.Type is { } && !initializerOpt.Type.IsErrorType())
                        {
                            // If they have declared the Define with a type clause then we keep that type
                            if (!vodef.DefineHasType)
                            {
                                type = initializerOpt.Type;
                            }
                            else
                            {
                                type = this.Type;
                            }
                            if (!type.IsVoidPointer() && initializerOpt.ConstantValueOpt != null
                                && !this.IsConst && type.CanBeConst() && !type.IsObjectType())
                            {
                                this._modifiers |= DeclarationModifiers.Const;
                                this._modifiers |= DeclarationModifiers.Static;
                                this._modifiers &= ~DeclarationModifiers.ReadOnly;
                            }
                            if (type.IsEnumType())
                            {
                                type = type.GetEnumUnderlyingType();
                            }
                        }
                    }
                    if (type is null)
                    {
                        type = compilation.GetSpecialType(SpecialType.System_Object);
                    }
                    //System.Diagnostics.Debug.WriteLine($"Looking for type of define {vodef.Name.ToString()}, found {type.ToString()}, const: {IsConst}");
                    currentDefine = null;

                    return TypeWithAnnotations.Create(type);
                }
            }
            return default;
        }
    }
}
