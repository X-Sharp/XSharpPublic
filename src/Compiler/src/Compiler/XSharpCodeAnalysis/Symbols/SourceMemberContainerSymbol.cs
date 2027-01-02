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
using System.Runtime.InteropServices;
using System.Threading;
using Microsoft.CodeAnalysis.Collections;
using Microsoft.CodeAnalysis.CSharp.Symbols;
using Microsoft.CodeAnalysis.CSharp.Syntax;
using Roslyn.Utilities;
using static LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

namespace Microsoft.CodeAnalysis.CSharp.Symbols
{
    internal static class FoxClassSyntaxExtensions
    {
        internal static FoxclassContext GetFoxClass(this ClassDeclarationSyntax node)
        {
            return node.XNode as FoxclassContext ?? node.XNode?.GetChild(0) as FoxclassContext;
        }

        /// <summary>Is this the generated method that sets the inherited properties of a DEFINE CLASS ?</summary>
        internal static bool IsFoxInitProperties(this MethodDeclarationSyntax node)
        {
            return node.XGenerated && node.Identifier.ValueText == XSharpSpecialNames.FoxInitProperties;
        }

        internal static bool HasFoxInitProperties(this ClassDeclarationSyntax node)
        {
            foreach (var member in node.Members)
            {
                if (member is MethodDeclarationSyntax method && method.IsFoxInitProperties())
                    return true;
            }
            return false;
        }

        /// <summary>Is this the generated call for ADD OBJECT ?</summary>
        internal static bool IsFoxAddObject(this StatementSyntax node)
        {
            return node.XGenerated && node is ExpressionStatementSyntax { Expression: InvocationExpressionSyntax { Expression: MemberAccessExpressionSyntax call } } &&
                call.Name.Identifier.ValueText == XSharpSpecialNames.FoxAddObject;
        }

        /// <summary>Name of the property when this is an assignment in the generated method, otherwise null</summary>
        internal static string GetFoxInitPropertyName(this StatementSyntax node)
        {
            if (node.XNode is FoxclsfieldContext && node.Parent?.Parent is MethodDeclarationSyntax method && method.IsFoxInitProperties() &&
                node is ExpressionStatementSyntax { Expression: AssignmentExpressionSyntax { Left: MemberAccessExpressionSyntax left } })
            {
                return left.Name.Identifier.ValueText;
            }
            return null;
        }
    }

    /// <summary>
    /// Represents a named type symbol whose members are declared in source.
    /// </summary>
    internal abstract partial class SourceMemberContainerTypeSymbol : NamedTypeSymbol
    {
        /// <summary>
        /// Must "Name = value" in a DEFINE CLASS set the inherited property Name, instead of creating a new property ?
        /// </summary>
        internal static bool XsSetsInheritedProperty(NamedTypeSymbol type, CSharpSyntaxNode declaration, string name)
        {
            if ((declaration as ClassDeclarationSyntax)?.GetFoxClass()?.InheritableProperties.Contains(name) != true)
                return false;
            var baseType = type.BaseTypeNoUseSiteDiagnostics;
            // other base classes are not allowed, and do not have the method that sets the initial values
            if (baseType is null || !baseType.InheritsFromVfpBaseClass())
                return false;
            for (; baseType is { }; baseType = baseType.BaseTypeNoUseSiteDiagnostics)
            {
                foreach (var member in baseType.GetMembers(name))
                {
                    if (member.IsStatic)
                        continue;
                    if (member is PropertySymbol prop && prop.ParameterCount == 0)
                        return canAccess(prop) && prop.SetMethod is { } setter && !setter.IsInitOnly && canAccess(setter);
                    if (member is FieldSymbol fld && canAccess(fld))
                        return !fld.IsReadOnly && !fld.IsConst;
                }
            }
            return false;

            bool canAccess(Symbol symbol)
            {
                switch (symbol.DeclaredAccessibility)
                {
                    case Accessibility.Public:
                    case Accessibility.Protected:
                    case Accessibility.ProtectedOrInternal:
                        return true;
                    case Accessibility.Internal:
                    case Accessibility.ProtectedAndInternal:
                        return ReferenceEquals(symbol.ContainingAssembly, type.ContainingAssembly);
                }
                return false;
            }
        }

        /// <summary>Is this a DEFINE CLASS ?</summary>
        internal bool XsIsFoxClass() => (this.GetNonNullSyntaxNode() as ClassDeclarationSyntax)?.GetFoxClass() is { };

        /// <summary>
        /// Is this a method such as PROCEDURE Click in a DEFINE CLASS AS CommandButton ? It handles the event, and does not override
        /// or hide a method of the control. See SourceOrdinaryMethodSymbol.XsReplacesControlMethod()
        /// </summary>
        private static bool XsHandlesControlEvent(Symbol member, OverriddenOrHiddenMembersResult members)
        {
            if (member is not MethodSymbol method || method.ContainingType is not SourceMemberContainerTypeSymbol type || !type.XsIsFoxClass() ||
                !type.BaseTypeNoUseSiteDiagnostics.InheritsFromVfpControl())
                return false;
            // This makes sure that validateMethod() has been called, which can clear IsOverride
            _ = method.ReturnTypeWithAnnotations;
            if (method.IsOverride)
                return false;
            foreach (var other in members.OverriddenMembers)
            {
                if (!other.IsVfpControlMember())
                    return false;
            }
            foreach (var other in members.HiddenMembers)
            {
                if (!other.IsVfpControlMember())
                    return false;
            }
            return true;
        }

        /// <summary>
        /// Leave out the properties of a DEFINE CLASS that a base class already has, and the generated method that sets
        /// the inherited properties when there is nothing to set.
        /// </summary>
        private bool XsSkipMember(MemberDeclarationSyntax member)
        {
            if (member.Parent is not ClassDeclarationSyntax cls || cls.GetFoxClass() is not { } foxClass)
                return false;
            if (member is PropertyDeclarationSyntax prop && foxClass.InheritableProperties.Count > 0)
                return XsSetsInheritedProperty(this, cls, prop.Identifier.ValueText);
            if (member is MethodDeclarationSyntax method && method.IsFoxInitProperties())
            {
                foreach (var stmt in method.Body.Statements)
                {
                    if (stmt.IsFoxAddObject() && !this.BaseTypeNoUseSiteDiagnostics.InheritsFromVfpControl())
                        return false;
                    if (stmt.GetFoxInitPropertyName() is { } name && XsSetsInheritedProperty(this, cls, name))
                        return false;
                }
                return true;
            }
            return false;
        }

        bool XsHasClipperProblems(BindingDiagnosticBag diagnostics)
        {
            Dictionary<ReadOnlyMemory<char>, ImmutableArray<Symbol>> membersByName = GetMembersByName();
            foreach (var members in membersByName.Values)
            {
                int clipper = 0;
                int paramless = 0;
                int withparams = 0;
                Symbol clipperSym = null;
                foreach (var member in members)
                {
                    if (member is MethodSymbol method)
                    {
                        if (method.ParameterCount == 0)
                            paramless++;
                        else if (method.HasClipperCallingConvention())
                        {
                            clipper++;
                            clipperSym = method;
                        }
                        else
                        {
                            withparams++;
                        }
                    }
                }
                if (clipper > 0)
                {
                    if (withparams > 0 || paramless > 1 || clipper > 1)
                    {
                        diagnostics.Add(ErrorCode.ERR_ClipperOverloaded, clipperSym.Locations[0], clipperSym.ContainingType, clipperSym.Name);
                        return true;
                    }
                }
            }
            return false;
        }
        void XsHandlePropertyErrors(Symbol symbol, Symbol lastSym, BindingDiagnosticBag diagnostics)
        {
            // Properties that are generated from an ACCESS and ASSIGN need special handling
            // for their location. We have added a ErrorLocation property for this.
            // We also suppress the error for protected fields when the conflicting member is a property
            bool suppressError = false;
            if (symbol.Kind == SymbolKind.Property)
            {
                suppressError = lastSym.Kind == SymbolKind.Field && lastSym.DeclaredAccessibility <= Accessibility.Protected;
            }
            else if (symbol.Kind == SymbolKind.Field)
            {
                suppressError = lastSym.Kind == SymbolKind.Property && symbol.DeclaredAccessibility <= Accessibility.Protected;
            }
            if (!suppressError)
            {
                if (symbol is SourcePropertySymbol ps)
                {
                    diagnostics.Add(ErrorCode.ERR_DuplicateNameInClass, ps.ErrorLocation, this, symbol.Name);
                }
                else
                {
                    diagnostics.Add(ErrorCode.ERR_DuplicateNameInClass, symbol.Locations[0], this, symbol.Name);
                }
            }
        }

        void XsCheckVoStructMembers(MembersAndInitializers membersAndInitializers, BindingDiagnosticBag diagnostics)
        {
            if ((this as SourceNamedTypeSymbol)?.IsSourceVoStructOrUnion == true && DeclaringCompilation.Options.HasRuntime)
            {
                foreach (var m in membersAndInitializers.NonTypeMembers)
                {
                    if (m is FieldSymbol f)
                    {
                        if (f.Type.IsPointerType())
                            continue;
                        if (f.Type.SpecialType == SpecialType.System_IntPtr)
                            continue;
                        if (f.Type.SpecialType == SpecialType.System_UIntPtr)
                            continue;
                        var fType = f.Type as NamedTypeSymbol;
                        if (fType.IsVoStructOrUnion())
                            continue;
                        if (fType.IsPszType())
                            continue;
                        if (fType.IsWinBoolType())
                            continue;
                        if (fType.IsWinDateType())
                            continue;
                        if (fType.IsSymbolType())
                            continue;
                        if (fType.IsDateType())
                            continue;
                        if (f.Type.FixedBufferElementSizeInBytes() != 0)
                            continue;
                        diagnostics.Add(ErrorCode.ERR_IllegalVoStructMemberType, f.Locations[0], f.Type);
                    }
                }
            }
        }

        //ConstructorDeclarationSyntax AdjustGeneratedContructor(ConstructorDeclarationSyntax ctor, SourceMemberContainerTypeSymbol type)
        //{
        //    // not generated or inherit from nothing (OBJECT)
        //    if (!ctor.XGenerated || ctor.ParameterList.ParameterCount == 0)
        //        return ctor;
        //    var parentType = type.BaseTypeNoUseSiteDiagnostics;
        //    while (parentType is { })
        //    {
        //        // we expect exactly 1 parent ctor
        //        var ctors = parentType.GetMembers(WellKnownMemberNames.InstanceConstructorName);
        //        if (ctors.Length != 1)
        //            return ctor;
        //        var parentctor = ctors[0] as MethodSymbol;
        //        if (parentctor.MethodKind != MethodKind.Constructor)
        //            return ctor;
        //        // now check for # of parameters and type of parameters
        //        //if (parentctor.Parameters.Length == 0)
        //        //{
        //        //    // remove parameters and return
        //        //    var pars = ctor.ParameterList;
        //        //    pars = pars.Update(pars.OpenParenToken, new SeparatedSyntaxList<ParameterSyntax>(), pars.CloseParenToken);
        //        //    var init = ctor.Initializer;
        //        //    var args = init.ArgumentList;
        //        //    args = args.Update(args.OpenParenToken, new SeparatedSyntaxList<ArgumentSyntax>(), args.CloseParenToken);
        //        //    init = init.Update(init.ColonToken, init.ThisOrBaseKeyword, args);
        //        //    ctor = ctor.Update(ctor.AttributeLists, ctor.Modifiers, ctor.Identifier, pars, init, ctor.Body, ctor.SemicolonToken);
        //        //    return ctor;
        //        //}
        //        parentType = parentType.BaseTypeNoUseSiteDiagnostics;
        //    }
        //    return ctor;
        //}
    }
}
