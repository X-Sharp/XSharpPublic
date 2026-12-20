//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Runtime.CompilerServices;
using System.Text.RegularExpressions;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The progress of the tree transformation's move from the contexts to their side objects (<see cref="XsNode"/>): the methods
    /// that still take a context and the reads of child contexts are pinned by allow-lists, which shrink until they are empty.
    /// </summary>
    public class LoweringGuardTests
    {
        /// <summary>The classes of the tree transformation (with their nested types).</summary>
        private static readonly string[] TransformationClasses =
        {
            "XSharpTreeTransformationCore",
            "XSharpTreeTransformationRT",
            "XSharpTreeTransformationVO",
            "XSharpTreeTransformationFox",
            "XSharpTreeTransformationXPP",
        };

        /// <summary>
        /// The methods (declaring type and name, all overloads) that still take a context: a <c>Lower*</c> method with a context
        /// parameter, or a method with an <see cref="XsOrigin"/> or <see cref="XsNode"/> parameter that takes or returns a context (also
        /// through a field or property of a result type declared in the transformation classes).
        /// </summary>
        private static readonly HashSet<string> StillOnContexts = new HashSet<string>(StringComparer.Ordinal)
        {
            "XSharpTreeTransformationCore.AccessMemberLateParts",
            "XSharpTreeTransformationCore.AccessMemberParts",
            "XSharpTreeTransformationCore.AliasQualifiedNameParts",
            "XSharpTreeTransformationCore.AliasedNamePart",
            "XSharpTreeTransformationCore.AnonymousMemberParts",
            "XSharpTreeTransformationCore.AnonymousMembers",
            "XSharpTreeTransformationCore.AnonymousMethodParts",
            "XSharpTreeTransformationCore.ArgumentContexts",
            "XSharpTreeTransformationCore.ArrayAccessParts",
            "XSharpTreeTransformationCore.ArrayDatatypeParts",
            "XSharpTreeTransformationCore.ArrayElementExpr",
            "XSharpTreeTransformationCore.ArraySizeParts",
            "XSharpTreeTransformationCore.ArraySubParts",
            "XSharpTreeTransformationCore.AssignmentParts",
            "XSharpTreeTransformationCore.AwaitOperand",
            "XSharpTreeTransformationCore.BinaryParts",
            "XSharpTreeTransformationCore.BindMemberName",
            "XSharpTreeTransformationCore.BlockAccessorParts",
            "XSharpTreeTransformationCore.BlockStatements",
            "XSharpTreeTransformationCore.BodyFromClause",
            "XSharpTreeTransformationCore.BoundAccessMemberParts",
            "XSharpTreeTransformationCore.BoundArrayAccessParts",
            "XSharpTreeTransformationCore.BoundMethodCallParts",
            "XSharpTreeTransformationCore.CallingConvention",
            "XSharpTreeTransformationCore.CheckedParts",
            "XSharpTreeTransformationCore.ClassMembers",
            "XSharpTreeTransformationCore.Classvars",
            "XSharpTreeTransformationCore.ClipperInputs",
            "XSharpTreeTransformationCore.CodeblockCodeParts",
            "XSharpTreeTransformationCore.CodeblockExprListParts",
            "XSharpTreeTransformationCore.CodeblockParamIds",
            "XSharpTreeTransformationCore.CodeblockParts",
            "XSharpTreeTransformationCore.CollectionInitializerMembers",
            "XSharpTreeTransformationCore.CondAccessParts",
            "XSharpTreeTransformationCore.Constraints",
            "XSharpTreeTransformationCore.ConstructorParts",
            "XSharpTreeTransformationCore.CtorCallParts",
            "XSharpTreeTransformationCore.Datatypes",
            "XSharpTreeTransformationCore.DelegateCtorCallParts",
            "XSharpTreeTransformationCore.DestructorParts",
            "XSharpTreeTransformationCore.ElementTypeName",
            "XSharpTreeTransformationCore.ExplicitParamParts",
            "XSharpTreeTransformationCore.ExplicitParams",
            "XSharpTreeTransformationCore.FromClauseParts",
            "XSharpTreeTransformationCore.GenericArguments",
            "XSharpTreeTransformationCore.GlobalQualifiedNameParts",
            "XSharpTreeTransformationCore.GlobalVars",
            "XSharpTreeTransformationCore.GroupClauseParts",
            "XSharpTreeTransformationCore.IdentifierNamePart",
            "XSharpTreeTransformationCore.IdentifierPart",
            "XSharpTreeTransformationCore.IifOf",
            "XSharpTreeTransformationCore.IifParts",
            "XSharpTreeTransformationCore.InitializerContent",
            "XSharpTreeTransformationCore.InitializerInner",
            "XSharpTreeTransformationCore.InnerContext",
            "XSharpTreeTransformationCore.JoinClauseParts",
            "XSharpTreeTransformationCore.JoinIntoParts",
            "XSharpTreeTransformationCore.LambdaParameterListInner",
            "XSharpTreeTransformationCore.LetClauseParts",
            "XSharpTreeTransformationCore.LineAccessorParts",
            "XSharpTreeTransformationCore.LinqQuery",
            "XSharpTreeTransformationCore.LinqQueryParts",
            "XSharpTreeTransformationCore.LiteralArrayParts",
            "XSharpTreeTransformationCore.LowerAttribute",
            "XSharpTreeTransformationCore.LowerAttributeBlock",
            "XSharpTreeTransformationCore.LowerAttributeParam",
            "XSharpTreeTransformationCore.LowerAttributeTarget",
            "XSharpTreeTransformationCore.LowerAttributes",
            "XSharpTreeTransformationCore.LowerBlock",
            "XSharpTreeTransformationCore.LowerCase",
            "XSharpTreeTransformationCore.LowerCatch",
            "XSharpTreeTransformationCore.LowerClass",
            "XSharpTreeTransformationCore.LowerClassOrStructConstraint",
            "XSharpTreeTransformationCore.LowerClassvars",
            "XSharpTreeTransformationCore.LowerClsproperty",
            "XSharpTreeTransformationCore.LowerClsvars",
            "XSharpTreeTransformationCore.LowerCommonLocalDecl",
            "XSharpTreeTransformationCore.LowerCondBlock",
            "XSharpTreeTransformationCore.LowerConstraintsClause",
            "XSharpTreeTransformationCore.LowerConstructor",
            "XSharpTreeTransformationCore.LowerDeclarationStmt",
            "XSharpTreeTransformationCore.LowerDelegate",
            "XSharpTreeTransformationCore.LowerDesignationExpr",
            "XSharpTreeTransformationCore.LowerDesignationTypeExpr",
            "XSharpTreeTransformationCore.LowerDestructor",
            "XSharpTreeTransformationCore.LowerDo",
            "XSharpTreeTransformationCore.LowerEnterFuncproc",
            "XSharpTreeTransformationCore.LowerEnterMethod",
            "XSharpTreeTransformationCore.LowerEnterParameter",
            "XSharpTreeTransformationCore.LowerEnum",
            "XSharpTreeTransformationCore.LowerEnummember",
            "XSharpTreeTransformationCore.LowerEvent",
            "XSharpTreeTransformationCore.LowerExpressionStmt",
            "XSharpTreeTransformationCore.LowerFieldStmt",
            "XSharpTreeTransformationCore.LowerFor",
            "XSharpTreeTransformationCore.LowerForeach",
            "XSharpTreeTransformationCore.LowerFuncproc",
            "XSharpTreeTransformationCore.LowerFuncprocModifiers",
            "XSharpTreeTransformationCore.LowerGlobalAttributeTarget",
            "XSharpTreeTransformationCore.LowerGlobalAttributes",
            "XSharpTreeTransformationCore.LowerIf",
            "XSharpTreeTransformationCore.LowerImpliedvar",
            "XSharpTreeTransformationCore.LowerInterface",
            "XSharpTreeTransformationCore.LowerJump",
            "XSharpTreeTransformationCore.LowerLocalDesignation",
            "XSharpTreeTransformationCore.LowerLocalFunctionStmt",
            "XSharpTreeTransformationCore.LowerLocalfuncproc",
            "XSharpTreeTransformationCore.LowerMemberModifiers",
            "XSharpTreeTransformationCore.LowerMemberWrapper",
            "XSharpTreeTransformationCore.LowerMethod",
            "XSharpTreeTransformationCore.LowerNamespace",
            "XSharpTreeTransformationCore.LowerNestedType",
            "XSharpTreeTransformationCore.LowerNop",
            "XSharpTreeTransformationCore.LowerOperator",
            "XSharpTreeTransformationCore.LowerParameter",
            "XSharpTreeTransformationCore.LowerParameterDeclMods",
            "XSharpTreeTransformationCore.LowerParameterList",
            "XSharpTreeTransformationCore.LowerProperty",
            "XSharpTreeTransformationCore.LowerPropertyLineAccessor",
            "XSharpTreeTransformationCore.LowerQout",
            "XSharpTreeTransformationCore.LowerRepeat",
            "XSharpTreeTransformationCore.LowerReturn",
            "XSharpTreeTransformationCore.LowerStatementBlock",
            "XSharpTreeTransformationCore.LowerStructure",
            "XSharpTreeTransformationCore.LowerSwitch",
            "XSharpTreeTransformationCore.LowerSwitchBlock",
            "XSharpTreeTransformationCore.LowerTry",
            "XSharpTreeTransformationCore.LowerTypeConstraint",
            "XSharpTreeTransformationCore.LowerTypeLocalDesignation",
            "XSharpTreeTransformationCore.LowerTypeparameter",
            "XSharpTreeTransformationCore.LowerTypeparameters",
            "XSharpTreeTransformationCore.LowerUsing",
            "XSharpTreeTransformationCore.LowerVarLocalDecl",
            "XSharpTreeTransformationCore.LowerVarLocalDesignation",
            "XSharpTreeTransformationCore.LowerVariableDeclaration",
            "XSharpTreeTransformationCore.LowerVariableDeclarator",
            "XSharpTreeTransformationCore.LowerVodefine",
            "XSharpTreeTransformationCore.LowerVoglobal",
            "XSharpTreeTransformationCore.LowerWhile",
            "XSharpTreeTransformationCore.LowerWith",
            "XSharpTreeTransformationCore.LowerYield",
            "XSharpTreeTransformationCore.MakeCondPart",
            "XSharpTreeTransformationCore.MemberinitializerParts",
            "XSharpTreeTransformationCore.MethodCallParts",
            "XSharpTreeTransformationCore.MethodParts",
            "XSharpTreeTransformationCore.NamedArgumentParts",
            "XSharpTreeTransformationCore.ObjectInitializerMembers",
            "XSharpTreeTransformationCore.OrderByParts",
            "XSharpTreeTransformationCore.OrderingParts",
            "XSharpTreeTransformationCore.OwnTypeName",
            "XSharpTreeTransformationCore.ParameterModifierTokens",
            "XSharpTreeTransformationCore.ParenExpressions",
            "XSharpTreeTransformationCore.PostfixParts",
            "XSharpTreeTransformationCore.PrefixParts",
            "XSharpTreeTransformationCore.PropertyAccessorParts",
            "XSharpTreeTransformationCore.PropertyParameters",
            "XSharpTreeTransformationCore.QoutExpressions",
            "XSharpTreeTransformationCore.QualifiedNameDotParts",
            "XSharpTreeTransformationCore.QualifiedNameParts",
            "XSharpTreeTransformationCore.QueryBodyParts",
            "XSharpTreeTransformationCore.QueryContinuationParts",
            "XSharpTreeTransformationCore.ReturnExpression",
            "XSharpTreeTransformationCore.SelectClauseParts",
            "XSharpTreeTransformationCore.SimpleNamePart",
            "XSharpTreeTransformationCore.SimpleNameParts",
            "XSharpTreeTransformationCore.StackAllocOperand",
            "XSharpTreeTransformationCore.TupleTypeElementParts",
            "XSharpTreeTransformationCore.TupleTypeElements",
            "XSharpTreeTransformationCore.TupleTypePart",
            "XSharpTreeTransformationCore.TypeArgumentParts",
            "XSharpTreeTransformationCore.TypeCastParts",
            "XSharpTreeTransformationCore.TypeCheckParts",
            "XSharpTreeTransformationCore.TypeDeclParts",
            "XSharpTreeTransformationCore.TypeModifiers",
            "XSharpTreeTransformationCore.TypeNamePart",
            "XSharpTreeTransformationCore.UnnamedArgumentExpr",
            "XSharpTreeTransformationCore.ValueContext",
            "XSharpTreeTransformationCore.VoCastPtrParts",
            "XSharpTreeTransformationCore.VoConversionParts",
            "XSharpTreeTransformationCore.VodllParts",
            "XSharpTreeTransformationCore.WhereClauseParts",
            "XSharpTreeTransformationCore.WithSignature",
            "XSharpTreeTransformationCore.XFunctionParts",
            "XSharpTreeTransformationRT.AliasIdentifier",
            "XSharpTreeTransformationRT.LateField",
            "XSharpTreeTransformationRT.LowerJump",
            "XSharpTreeTransformationRT.LowerParameterList",
            "XSharpTreeTransformationRT.LowerQout",
            "XSharpTreeTransformationRT.LowerRecover",
            "XSharpTreeTransformationRT.LowerReturn",
            "XSharpTreeTransformationRT.LowerSeq",
            "XSharpTreeTransformationRT.Memvars",
            "XSharpTreeTransformationVO.VoMemberParts.Of",
            "XSharpTreeTransformationVO.VoStructParts.Of",
        };

        /// <summary>The calls that read a child's context from an origin, per in-scope file.</summary>
        private static readonly Dictionary<string, int> ExpectedContextReads = new Dictionary<string, int>(StringComparer.Ordinal)
        {
            ["XSharpTreeTransformationCore.Lowering.cs"] = 382,
            ["XSharpTreeTransformationCore.cs"] = 0,
            ["XSharpTreeTransformationRT.Lowering.cs"] = 119,
            ["XSharpTreeTransformationRT.cs"] = 0,
            ["XSharpTreeTransformationVO.cs"] = 8,
            ["XSharpTreeTransformationFox.cs"] = 0,
            ["XSharpTreeTransformationXPP.cs"] = 0,
        };

        private static readonly Regex ContextRead = new Regex(@"\.(Context|ContextOpt|Own|OwnOpt|TryContext|Attributes)<", RegexOptions.CultureInvariant);

        /// <summary>The namespace of the transformation classes (the one of the compiler's internal syntax nodes).</summary>
        private static readonly string TransformationNamespace = typeof(LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode).Namespace!;

        private static IEnumerable<Type> WithNested(Type type)
        {
            yield return type;
            foreach (var nested in type.GetNestedTypes(BindingFlags.Public | BindingFlags.NonPublic))
            {
                foreach (var t in WithNested(nested))
                {
                    yield return t;
                }
            }
        }

        /// <summary>Does <paramref name="type"/> name a context type: itself, by reference, as array element or as generic argument (a tuple, a list)?</summary>
        private static bool MentionsContext(Type type)
        {
            if (type.IsByRef || type.IsArray || type.IsPointer)
            {
                return MentionsContext(type.GetElementType()!);
            }
            if (typeof(XSharpParserRuleContext).IsAssignableFrom(type))
            {
                return true;
            }
            return type.IsGenericType && type.GetGenericArguments().Any(MentionsContext);
        }

        /// <summary>
        /// Does a return type name a context: as <see cref="MentionsContext"/>, or through a field or property of a struct or class declared
        /// in the transformation classes (a <c>*Parts</c> result type), also as element of a tuple, list or array.
        /// </summary>
        private static bool ReturnMentionsContext(Type type) => ReturnMentionsContext(type, new HashSet<Type>());

        private static bool ReturnMentionsContext(Type type, HashSet<Type> seen)
        {
            if (type.IsByRef || type.IsArray || type.IsPointer)
            {
                return ReturnMentionsContext(type.GetElementType()!, seen);
            }
            if (MentionsContext(type))
            {
                return true;
            }
            if (type.IsGenericType && type.GetGenericArguments().Any(t => ReturnMentionsContext(t, seen)))
            {
                return true;
            }
            if (!IsDeclaredInTransformation(type) || !seen.Add(type))
            {
                return false;
            }
            const BindingFlags members = BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.DeclaredOnly;
            return type.GetFields(members).Any(f => ReturnMentionsContext(f.FieldType, seen))
                || type.GetProperties(members).Any(p => ReturnMentionsContext(p.PropertyType, seen));
        }

        /// <summary>Is <paramref name="type"/> a type nested (at any depth) in one of the transformation classes?</summary>
        private static bool IsDeclaredInTransformation(Type type)
        {
            for (var t = type.DeclaringType; t != null; t = t.DeclaringType)
            {
                if (t.Namespace == TransformationNamespace && TransformationClasses.Contains(t.Name))
                {
                    return true;
                }
            }
            return false;
        }

        private static bool IsSideObjectAccess(Type type)
        {
            var t = type.IsByRef ? type.GetElementType()! : type;
            return t == typeof(XsOrigin) || t == typeof(XsNode);
        }

        private static string NameOf(Type type) => type.DeclaringType == null ? type.Name : NameOf(type.DeclaringType) + "." + type.Name;

        /// <summary>The methods of the transformation classes that take (or, with a side-object parameter, return) a context.</summary>
        private static SortedSet<string> MethodsOnContexts()
        {
            var assembly = typeof(XSharpParserRuleContext).Assembly;
            var result = new SortedSet<string>(StringComparer.Ordinal);
            foreach (var name in TransformationClasses)
            {
                var root = assembly.GetType(TransformationNamespace + "." + name, throwOnError: true)!;
                foreach (var type in WithNested(root))
                {
                    if (type.IsDefined(typeof(CompilerGeneratedAttribute), false))
                    {
                        continue;
                    }
                    var methods = type.GetMethods(BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static | BindingFlags.DeclaredOnly);
                    foreach (var m in methods)
                    {
                        if (m.IsDefined(typeof(CompilerGeneratedAttribute), false) || m.Name.Contains('<'))
                        {
                            continue;
                        }
                        var parameters = m.GetParameters();
                        bool lowerOnContext = m.Name.StartsWith("Lower", StringComparison.Ordinal) && parameters.Any(p => MentionsContext(p.ParameterType));
                        bool sideObjectOnContext = parameters.Any(p => IsSideObjectAccess(p.ParameterType))
                            && (parameters.Any(p => MentionsContext(p.ParameterType)) || ReturnMentionsContext(m.ReturnType));
                        if (lowerOnContext || sideObjectOnContext)
                        {
                            result.Add(NameOf(type) + "." + m.Name);
                        }
                    }
                }
            }
            return result;
        }

        [Fact]
        public void LowerMethods_TakeNoContext()
        {
            var actual = MethodsOnContexts();
            var notAllowed = actual.Where(m => !StillOnContexts.Contains(m)).ToList();
            var stale = StillOnContexts.Where(m => !actual.Contains(m)).OrderBy(m => m, StringComparer.Ordinal).ToList();
            Assert.True(notAllowed.Count == 0 && stale.Count == 0,
                "take a context but are not on StillOnContexts:\n" + string.Join("\n", notAllowed.Select(m => "            \"" + m + "\",")) +
                "\non StillOnContexts but take no context any more:\n" + string.Join("\n", stale));
        }

        [Fact]
        public void TransformationSources_ReadNoChildContexts()
        {
            var dir = Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpCodeAnalysis", "Parser");
            var differences = new List<string>();
            foreach (var (file, expected) in ExpectedContextReads.OrderBy(e => e.Key, StringComparer.Ordinal))
            {
                var path = Path.Combine(dir, file);
                Assert.True(File.Exists(path), "not found: " + path);
                int actual = ContextRead.Matches(File.ReadAllText(path)).Count;
                if (actual != expected)
                {
                    differences.Add("            [\"" + file + "\"] = " + actual + ",   // expected " + expected);
                }
            }
            Assert.True(differences.Count == 0, "context reads per file:\n" + string.Join("\n", differences));
        }
    }
}
