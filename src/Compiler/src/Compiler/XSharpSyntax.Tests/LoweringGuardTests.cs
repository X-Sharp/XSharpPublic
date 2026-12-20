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
            "XSharpTreeTransformationCore.LowerClass",
            "XSharpTreeTransformationCore.LowerClassOrStructConstraint",
            "XSharpTreeTransformationCore.LowerClassvars",
            "XSharpTreeTransformationCore.LowerClsproperty",
            "XSharpTreeTransformationCore.LowerClsvars",
            "XSharpTreeTransformationCore.LowerConstraintsClause",
            "XSharpTreeTransformationCore.LowerConstructor",
            "XSharpTreeTransformationCore.LowerDelegate",
            "XSharpTreeTransformationCore.LowerDestructor",
            "XSharpTreeTransformationCore.LowerEnterFuncproc",
            "XSharpTreeTransformationCore.LowerEnterMethod",
            "XSharpTreeTransformationCore.LowerEnterParameter",
            "XSharpTreeTransformationCore.LowerEnum",
            "XSharpTreeTransformationCore.LowerEnummember",
            "XSharpTreeTransformationCore.LowerEvent",
            "XSharpTreeTransformationCore.LowerFuncproc",
            "XSharpTreeTransformationCore.LowerFuncprocModifiers",
            "XSharpTreeTransformationCore.LowerGlobalAttributeTarget",
            "XSharpTreeTransformationCore.LowerGlobalAttributes",
            "XSharpTreeTransformationCore.LowerInterface",
            "XSharpTreeTransformationCore.LowerLocalFunctionStmt",
            "XSharpTreeTransformationCore.LowerLocalfuncproc",
            "XSharpTreeTransformationCore.LowerMemberModifiers",
            "XSharpTreeTransformationCore.LowerMemberWrapper",
            "XSharpTreeTransformationCore.LowerMethod",
            "XSharpTreeTransformationCore.LowerNamespace",
            "XSharpTreeTransformationCore.LowerNestedType",
            "XSharpTreeTransformationCore.LowerOperator",
            "XSharpTreeTransformationCore.LowerParameter",
            "XSharpTreeTransformationCore.LowerParameterDeclMods",
            "XSharpTreeTransformationCore.LowerParameterList",
            "XSharpTreeTransformationCore.LowerProperty",
            "XSharpTreeTransformationCore.LowerPropertyLineAccessor",
            "XSharpTreeTransformationCore.LowerStructure",
            "XSharpTreeTransformationCore.LowerTypeConstraint",
            "XSharpTreeTransformationCore.LowerTypeparameter",
            "XSharpTreeTransformationCore.LowerTypeparameters",
            "XSharpTreeTransformationCore.LowerUsing",
            "XSharpTreeTransformationCore.LowerVodefine",
            "XSharpTreeTransformationCore.LowerVoglobal",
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
            "XSharpTreeTransformationCore.QualifiedNameDotParts",
            "XSharpTreeTransformationCore.QualifiedNameParts",
            "XSharpTreeTransformationCore.QueryBodyParts",
            "XSharpTreeTransformationCore.QueryContinuationParts",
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
            "XSharpTreeTransformationRT.LowerParameterList",
            "XSharpTreeTransformationRT.Memvars",
            "XSharpTreeTransformationVO.VoMemberParts.Of",
            "XSharpTreeTransformationVO.VoStructParts.Of",
        };

        /// <summary>The calls that read a child's context from an origin, per in-scope file.</summary>
        private static readonly Dictionary<string, int> ExpectedContextReads = new Dictionary<string, int>(StringComparer.Ordinal)
        {
            ["XSharpTreeTransformationCore.Lowering.cs"] = 294,
            ["XSharpTreeTransformationCore.cs"] = 0,
            ["XSharpTreeTransformationRT.Lowering.cs"] = 108,
            ["XSharpTreeTransformationRT.cs"] = 0,
            ["XSharpTreeTransformationVO.cs"] = 8,
            ["XSharpTreeTransformationFox.cs"] = 0,
            ["XSharpTreeTransformationXPP.cs"] = 0,
        };

        private static readonly Regex ContextRead = new Regex(@"\.(Context|ContextOpt|Own|OwnOpt|TryContext|Attributes)<", RegexOptions.CultureInvariant);

        /// <summary>
        /// The methods (declaring class and name, all overloads) that read the context of a side object (<c>n.Context</c>), with the
        /// count of reads. In scope: the <c>Lower*</c> methods and the methods with a side-object parameter (<see cref="XsNode"/>,
        /// <see cref="XsOrigin"/>, <c>IXLowerNode</c>).
        /// </summary>
        private static readonly Dictionary<string, int> SideObjectContextReads = new Dictionary<string, int>(StringComparer.Ordinal)
        {
            // S3: transformation state set in Enter* (the local is lowered by VisitLocalvar, on the context)
            ["XSharpTreeTransformationCore.LowerCommonLocalDecl"] = 1,
            // S3: transformation state set in Enter* (the default CATCH is built from generated contexts below the TRY's context)
            ["XSharpTreeTransformationCore.LowerTry"] = 1,
            // S3: transformation state set in Enter* (WithBlockContext.VarName, set in EnterWithBlock)
            ["XSharpTreeTransformationCore.LowerWith"] = 1,
        };

        /// <summary>A read of the <c>Context</c> property: not the <c>Context&lt;T&gt;(...)</c> calls of an origin (see <see cref="ContextRead"/>).</summary>
        private static readonly Regex ContextPropertyRead = new Regex(@"\.Context\b(?!\s*[<(])", RegexOptions.CultureInvariant);

        /// <summary>The start of a method declaration: modifiers, the return type and the name before the parameter list.</summary>
        private static readonly Regex MethodStart = new Regex(
            @"(?m)^[ \t]*(?:(?:public|private|protected|internal|static|virtual|override|abstract|sealed|new|unsafe|async|extern)\s+)+[^;={}]*?\b(\w+)\s*(?:<[^<>]*>)?\s*\(",
            RegexOptions.CultureInvariant);

        private static readonly Regex SideObjectParameter = new Regex(@"\b(XsNode|XsOrigin|IXLowerNode)\b", RegexOptions.CultureInvariant);

        /// <summary>The source with comments and the contents of string and character literals blanked (line breaks kept).</summary>
        internal static string StripCommentsAndLiterals(string text)
        {
            var sb = new System.Text.StringBuilder(text.Length);
            int i = 0;
            while (i < text.Length)
            {
                char c = text[i];
                char next = i + 1 < text.Length ? text[i + 1] : '\0';
                if (c == '/' && next == '/')
                {
                    while (i < text.Length && text[i] != '\n')
                    {
                        sb.Append(' ');
                        i++;
                    }
                }
                else if (c == '/' && next == '*')
                {
                    int end = text.IndexOf("*/", i + 2, StringComparison.Ordinal);
                    end = end < 0 ? text.Length : end + 2;
                    for (; i < end; i++)
                    {
                        sb.Append(text[i] == '\n' ? '\n' : ' ');
                    }
                }
                else if (c == '"' || c == '\'' || (c == '@' && next == '"'))
                {
                    bool verbatim = c == '@';
                    char quote = verbatim ? '"' : c;
                    sb.Append(' ');
                    i += verbatim ? 2 : 1;
                    if (verbatim)
                    {
                        sb.Append(' ');
                    }
                    while (i < text.Length)
                    {
                        char d = text[i];
                        if (!verbatim && d == '\\')
                        {
                            sb.Append("  ");
                            i += 2;
                            continue;
                        }
                        if (d == quote)
                        {
                            if (verbatim && i + 1 < text.Length && text[i + 1] == '"')
                            {
                                sb.Append("  ");
                                i += 2;
                                continue;
                            }
                            sb.Append(' ');
                            i++;
                            break;
                        }
                        sb.Append(d == '\n' ? '\n' : ' ');
                        i++;
                    }
                }
                else
                {
                    sb.Append(c);
                    i++;
                }
            }
            return sb.ToString();
        }

        /// <summary>The index of the bracket that closes the one at <paramref name="open"/>.</summary>
        private static int Closing(string text, int open, char openChar, char closeChar)
        {
            int depth = 0;
            for (int i = open; i < text.Length; i++)
            {
                if (text[i] == openChar)
                {
                    depth++;
                }
                else if (text[i] == closeChar && --depth == 0)
                {
                    return i;
                }
            }
            return text.Length - 1;
        }

        /// <summary>
        /// The methods of a source file (stripped by <see cref="StripCommentsAndLiterals"/>): name, parameter list and body (block or
        /// expression body); declarations without a body are skipped.
        /// </summary>
        internal static IEnumerable<(string Name, string Parameters, string Body)> Methods(string stripped)
        {
            foreach (Match m in MethodStart.Matches(stripped))
            {
                int open = m.Index + m.Length - 1;
                int close = Closing(stripped, open, '(', ')');
                var parameters = stripped.Substring(open + 1, close - open - 1);
                int i = close + 1;
                while (i < stripped.Length && char.IsWhiteSpace(stripped[i]))
                {
                    i++;
                }
                if (stripped.Length > i + 4 && stripped.Substring(i, 5) == "where")
                {
                    // generic constraints: up to the body
                    while (i < stripped.Length && stripped[i] != '{' && !(stripped[i] == '=' && i + 1 < stripped.Length && stripped[i + 1] == '>'))
                    {
                        i++;
                    }
                }
                if (i < stripped.Length && stripped[i] == '{')
                {
                    int end = Closing(stripped, i, '{', '}');
                    yield return (m.Groups[1].Value, parameters, stripped.Substring(i, end - i + 1));
                }
                else if (i + 1 < stripped.Length && stripped[i] == '=' && stripped[i + 1] == '>')
                {
                    int end = stripped.IndexOf(';', i);
                    yield return (m.Groups[1].Value, parameters, stripped.Substring(i, (end < 0 ? stripped.Length : end) - i));
                }
            }
        }

        /// <summary>The reads of the <c>Context</c> property in the in-scope methods of the transformation files, per class and method.</summary>
        private static SortedDictionary<string, int> ContextPropertyReads()
        {
            var dir = Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpCodeAnalysis", "Parser");
            var result = new SortedDictionary<string, int>(StringComparer.Ordinal);
            foreach (var file in ExpectedContextReads.Keys)
            {
                var cls = Path.GetFileNameWithoutExtension(file).Split('.')[0];
                var stripped = StripCommentsAndLiterals(File.ReadAllText(Path.Combine(dir, file)));
                foreach (var (name, parameters, body) in Methods(stripped))
                {
                    if (!name.StartsWith("Lower", StringComparison.Ordinal) && !SideObjectParameter.IsMatch(parameters))
                    {
                        continue;
                    }
                    int reads = ContextPropertyRead.Matches(body).Count;
                    if (reads > 0)
                    {
                        var key = cls + "." + name;
                        result[key] = (result.TryGetValue(key, out var n) ? n : 0) + reads;
                    }
                }
            }
            return result;
        }

        [Fact]
        public void LowerMethods_ReadNoSideObjectContext()
        {
            var actual = ContextPropertyReads();
            var differences = actual.Where(a => !SideObjectContextReads.TryGetValue(a.Key, out var n) || n != a.Value)
                .Select(a => "            [\"" + a.Key + "\"] = " + a.Value + ",")
                .Concat(SideObjectContextReads.Where(e => !actual.ContainsKey(e.Key)).Select(e => "            no read any more: " + e.Key))
                .ToList();
            Assert.True(differences.Count == 0, "reads of a side object's Context outside SideObjectContextReads:\n" + string.Join("\n", differences));
        }

        [Fact]
        public void ContextPropertyReads_FindsAReadAndSkipsCommentsLiteralsAndCalls()
        {
            const string source =
                "class C\r\n{\r\n" +
                "    private void LowerA(XsNode n)\r\n    {\r\n        var c = n.Context; // x.Context\r\n        var s = \"y.Context\";\r\n        o.Context<T>(z); o.Context(q);\r\n    }\r\n" +
                "    private static bool Helper(XsOrigin o) => o.Node(a)?.Context != null;\r\n" +
                "    private void Other(int i)\r\n    {\r\n        var c = m.Context;\r\n    }\r\n" +
                "}\r\n";
            var methods = Methods(StripCommentsAndLiterals(source)).ToList();
            Assert.Equal(new[] { "LowerA", "Helper", "Other" }, methods.Select(m => m.Name));
            Assert.Equal(new[] { 1, 1, 1 }, methods.Select(m => ContextPropertyRead.Matches(m.Body).Count));
            Assert.Matches(SideObjectParameter, methods[1].Parameters);
            Assert.DoesNotMatch(SideObjectParameter, methods[2].Parameters);
        }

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
