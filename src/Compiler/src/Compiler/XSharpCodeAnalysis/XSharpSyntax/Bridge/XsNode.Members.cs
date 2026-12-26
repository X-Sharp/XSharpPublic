//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis;
using Green = XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Bridge
{
    /// <summary>
    /// The member info facts of a side object, from the new tree. Which side object declares a member is read off the node and the
    /// role it is registered with; the enclosing member is the member declaration of the new tree the bridge was in when it created
    /// the side object. All of it is set while the bridge runs (<see cref="ContextBridge"/>); the facts only read it.
    /// </summary>
    /// <remarks>
    /// The member data (<see cref="MemberData"/>) is a mutable object the tree transformation fills in, created with the member's
    /// context: the tree chooses the declaration, its data is the instance of that declaration's context, taken when the declaration
    /// is registered.
    /// </remarks>
    internal sealed partial class XsNode
    {
        private bool _declaresMember;       // the context of a member declaration (IMemberContext)
        private MemberData _memberData;     // its member data: the instance of the context
        private XsNode _wrapped;            // the member declaration of the same node directly below (a class member, a local function statement)
        private XsNode _enclosingMember;    // the member declaration the bridge was in when it created the side object
        private bool _inImpliedMember;      // outside a member declaration, in FoxPro's main program (a function the transformation makes)

        /// <summary>Is this the side object of a member declaration (a function, method, property, accessor, local function, ...)?</summary>
        internal bool DeclaresMember => _declaresMember;

        /// <summary>The member declaration the bridge was in when it created this side object; null outside a member.</summary>
        internal XsNode EnclosingMemberNode => _enclosingMember;

        /// <summary>
        /// The bridge creates this side object inside the member declaration <paramref name="member"/> (null: outside a member);
        /// <paramref name="inFoxMainProgram"/>: in the statements of a FoxPro main program (<c>FoxMainProgramSyntax</c>).
        /// </summary>
        internal void InMember(XsNode member, bool inFoxMainProgram)
        {
            _enclosingMember = member;
            // the transformation makes the main program a function of its own (CreateDefaultEntity), whose member data has no
            // declaration in the new tree
            _inImpliedMember = member == null && inFoxMainProgram;
        }

        /// <summary>The first registration (<see cref="Register"/>): a member declaration is registered under its own node with the declaration role.</summary>
        private void Registered(GreenNode node, int ordinal, XsRole role)
        {
            if (ReferenceEquals(node, Origin.Green) && ordinal == Origin.Ordinal && IsMemberDeclaration(node, role))
            {
                _declaresMember = true;
                _memberData = (Context as XSharpParser.IMemberContext)?.Data;
                LinkWrapper();
            }
        }

        /// <summary>
        /// The node kinds whose context declares a member, with the role it is registered with: <c>localfuncproc</c> is the
        /// declaration of a local function statement (the statement is its own context); a property's AUTO accessor and the
        /// accessors of an event written on one line are no members.
        /// </summary>
        private bool IsMemberDeclaration(GreenNode node, XsRole role)
        {
            switch (node)
            {
                case Green.LocalFunctionStatementSyntax:
                    return role == XsRole.Declaration;
                case Green.AccessorDeclarationSyntax:
                    // propertyAccessor, propertyLineAccessor, eventAccessor; not propertyAutoAccessor, not eventLineAccessor (an event
                    // without accessor blocks)
                    return role == XsRole.Node
                        && !(Parent?.Origin.Green is Green.PropertyDeclarationSyntax p && Present(p.AutoKeyword))
                        && !(Parent?.Origin.Green is Green.EventDeclarationSyntax e && e.Accessors.Count == 0);
                case Green.FunctionDeclarationSyntax:
                case Green.MethodDeclarationSyntax:
                case Green.ConstructorDeclarationSyntax:
                case Green.DestructorDeclarationSyntax:
                case Green.PropertyDeclarationSyntax:
                case Green.EventDeclarationSyntax:
                case Green.OperatorDeclarationSyntax:
                case Green.DelegateDeclarationSyntax:
                case Green.DefineDeclarationSyntax:
                case Green.GlobalDeclarationSyntax:
                case Green.DllDeclarationSyntax:
                case Green.FoxDllDeclarationSyntax:
                case Green.FoxMethodSyntax:
                case Green.XppMethodSyntax:
                case Green.XppInlineMethodSyntax:
                case Green.XppPropertyDeclarationSyntax:
                    return role == XsRole.Node;
            }
            return false;
        }

        /// <summary>
        /// A member declaration directly below a side object of the same node: the enclosing rule wraps it (<c>classmember</c>,
        /// <c>foxclassmember</c>, <c>xppclassMember</c>, the local function statement), and the declaration is its first child.
        /// </summary>
        private void LinkWrapper()
        {
            if (_declaresMember && Parent != null && SameNode(Parent, this) && Parent._wrapped == null)
            {
                Parent._wrapped = this;
            }
        }

        /// <summary>
        /// The member data <see cref="IXNodeFacts.MarkEnclosingMemberHasUndeclared"/> marks: of this member declaration, else of the
        /// enclosing one; false in FoxPro's main program outside a member declaration (the context marks the function the
        /// transformation makes).
        /// </summary>
        internal bool TryMarkTarget(out MemberData target)
        {
            if (_declaresMember)
            {
                target = _memberData;
                return true;
            }
            target = _enclosingMember?._memberData;
            return !_inImpliedMember;
        }

        /// <summary>A class member around a method (<c>clsmethod</c>) or a FoxPro method (<c>foxclsmethod</c>).</summary>
        private bool IsMethodWrapper(bool fox) => Role == XsRole.Member && (Origin.Green is Green.MethodDeclarationSyntax || (fox && Origin.Green is Green.FoxMethodSyntax));

        // ---------------------------------------------------------------- the facts

        /// <summary>The member data of the declaration, or of the declaration the node wraps (its first child).</summary>
        private object TreeEntityMemberData() => _declaresMember ? _memberData : _wrapped?._memberData;

        /// <summary>The member data of the declaration, or of the method a class member wraps (<c>clsmethod</c>, <c>foxclsmethod</c>).</summary>
        private object TreeDeclaredMemberData() => _declaresMember ? _memberData : IsMethodWrapper(fox: true) ? _wrapped?._memberData : null;

        /// <summary>The calling convention of the declaration, or of the method a <c>clsmethod</c> wraps (not a FoxPro method's); null else.</summary>
        private object TreeHasClipperCallingConvention()
        {
            var data = _declaresMember ? _memberData : IsMethodWrapper(fox: false) ? _wrapped?._memberData : null;
            return data?.HasClipperCallingConvention;
        }

        private object TreeOwnMemberData() => _declaresMember ? _memberData : null;

        /// <summary>
        /// The parameters of the parameter list of the declaration; 0 when the node declares no member. A member without a parameter
        /// list (a property, also an indexed one, whose context has no parameter list; an event, a DEFINE, ..., or a function or method
        /// written without parentheses) stays with the context, whose answer throws.
        /// </summary>
        private object TreeDeclaredParameterCount()
        {
            if (!_declaresMember)
            {
                return 0;
            }
            var list = Origin.Green switch
            {
                Green.FunctionDeclarationSyntax f => f.ParameterList,
                Green.MethodDeclarationSyntax m => m.ParameterList,
                Green.ConstructorDeclarationSyntax c => c.ParameterList,
                Green.OperatorDeclarationSyntax o => o.ParameterList,
                Green.DelegateDeclarationSyntax d => d.ParameterList,
                Green.DllDeclarationSyntax d => d.ParameterList,
                Green.LocalFunctionStatementSyntax lf => lf.ParameterList,
                Green.FoxMethodSyntax fm => fm.ParameterList,
                Green.XppMethodSyntax xm => xm.ParameterList,
                Green.XppInlineMethodSyntax im => im.ParameterList,
                _ => null,
            };
            return list != null ? list.Parameters.Count : Unanswered;
        }

        /// <summary>
        /// The member data of the member declaration that encloses the node (not the node itself). In FoxPro's main program outside a
        /// member declaration the fact stays with the context: the enclosing function is made by the transformation.
        /// </summary>
        private object TreeEnclosingMemberData() => _inImpliedMember ? Unanswered : _enclosingMember?._memberData;

        /// <summary>A FoxPro DEFINE CLASS wrapped by the node: the <c>entity</c> around it, which has no side object.</summary>
        private object TreeIsFoxDefineClass() => Role == XsRole.Member && Origin.Green is Green.FoxClassDeclarationSyntax;

        /// <summary>Filled by the transformation: for a DEFINE CLASS (the declaration or the <c>entity</c> around it) the context answers.</summary>
        private object TreeFoxInheritableProperties()
            => Role is XsRole.Node or XsRole.Member && Origin.Green is Green.FoxClassDeclarationSyntax ? Unanswered : null;

        /// <summary>The class member around a FoxPro property with a value (<c>foxclsfield</c>).</summary>
        private object TreeIsFoxClassField() => Role == XsRole.Member && Origin.Green is Green.FoxFieldSyntax;
    }
}
