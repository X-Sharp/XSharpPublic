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
            "XSharpTreeTransformationCore.BodyFromClause",
            "XSharpTreeTransformationCore.BoundAccessMemberParts",
            "XSharpTreeTransformationCore.BoundArrayAccessParts",
            "XSharpTreeTransformationCore.BoundMethodCallParts",
            "XSharpTreeTransformationCore.CheckedParts",
            "XSharpTreeTransformationCore.ClipperInputs",
            "XSharpTreeTransformationCore.CodeblockCodeParts",
            "XSharpTreeTransformationCore.CodeblockExprListParts",
            "XSharpTreeTransformationCore.CodeblockParamIds",
            "XSharpTreeTransformationCore.CodeblockParts",
            "XSharpTreeTransformationCore.CollectionInitializerMembers",
            "XSharpTreeTransformationCore.CondAccessParts",
            "XSharpTreeTransformationCore.CtorCallParts",
            "XSharpTreeTransformationCore.DelegateCtorCallParts",
            "XSharpTreeTransformationCore.ElementTypeName",
            "XSharpTreeTransformationCore.ExplicitParamParts",
            "XSharpTreeTransformationCore.ExplicitParams",
            "XSharpTreeTransformationCore.FromClauseParts",
            "XSharpTreeTransformationCore.GenericArguments",
            "XSharpTreeTransformationCore.GlobalQualifiedNameParts",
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
            "XSharpTreeTransformationCore.LinqQuery",
            "XSharpTreeTransformationCore.LinqQueryParts",
            "XSharpTreeTransformationCore.LiteralArrayParts",
            "XSharpTreeTransformationCore.MemberinitializerParts",
            "XSharpTreeTransformationCore.MethodCallParts",
            "XSharpTreeTransformationCore.NamedArgumentParts",
            "XSharpTreeTransformationCore.ObjectInitializerMembers",
            "XSharpTreeTransformationCore.OrderByParts",
            "XSharpTreeTransformationCore.OrderingParts",
            "XSharpTreeTransformationCore.OwnTypeName",
            "XSharpTreeTransformationCore.ParenExpressions",
            "XSharpTreeTransformationCore.PostfixParts",
            "XSharpTreeTransformationCore.PrefixParts",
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
            "XSharpTreeTransformationCore.TypeNamePart",
            "XSharpTreeTransformationCore.UnnamedArgumentExpr",
            "XSharpTreeTransformationCore.ValueContext",
            "XSharpTreeTransformationCore.VoCastPtrParts",
            "XSharpTreeTransformationCore.VoConversionParts",
            "XSharpTreeTransformationCore.VodllParts",
            "XSharpTreeTransformationCore.WhereClauseParts",
            "XSharpTreeTransformationCore.XFunctionParts",
            "XSharpTreeTransformationRT.AliasIdentifier",
            "XSharpTreeTransformationRT.LateField",
            "XSharpTreeTransformationRT.Memvars",
            "XSharpTreeTransformationVO.VoMemberParts.Of",
            "XSharpTreeTransformationVO.VoStructParts.Of",
        };

        /// <summary>The calls that read a child's context from an origin, per in-scope file.</summary>
        private static readonly Dictionary<string, int> ExpectedContextReads = new Dictionary<string, int>(StringComparer.Ordinal)
        {
            ["XSharpTreeTransformationCore.Lowering.cs"] = 156,
            ["XSharpTreeTransformationCore.cs"] = 0,
            ["XSharpTreeTransformationRT.Lowering.cs"] = 107,
            ["XSharpTreeTransformationRT.cs"] = 0,
            ["XSharpTreeTransformationVO.cs"] = 8,
            ["XSharpTreeTransformationFox.cs"] = 0,
            ["XSharpTreeTransformationXPP.cs"] = 0,
        };

        private static readonly Regex ContextRead = new Regex(@"\.(Context|ContextOpt|Own|OwnOpt|TryContext|Attributes)<", RegexOptions.CultureInvariant);

        /// <summary>
        /// The methods (declaring class and name, all overloads) that read the context of a side object (<c>n.Context</c> or
        /// <c>ContextOf()</c>), with the count of reads; each with the stage that takes it off the context. In scope: the
        /// <c>Lower*</c> methods, the methods with a side-object parameter (<see cref="XsNode"/>, <see cref="XsOrigin"/>,
        /// <c>IXLowerNode</c>, <c>IXParseTree</c>) and the helpers of the new-tree path in <see cref="NewTreeHelpers"/>.
        /// </summary>
        private static readonly Dictionary<string, int> SideObjectContextReads = new Dictionary<string, int>(StringComparer.Ordinal)
        {
            // S3: VisitClassvar lowers the classvars from their contexts, so EnterClassvars writes the propagated type to them
            ["XSharpTreeTransformationCore.EnterClassvars"] = 1,
            // S3: VisitClassvar lowers the GLOBAL vars from their contexts, so EnterVoglobal writes the propagated type to them
            ["XSharpTreeTransformationCore.EnterVoglobal"] = 1,
            // S2 Task 5: expressions (the option test of the statement inside #if LINEERRORHANDLING)
            ["XSharpTreeTransformationCore.GenerateExpressionStatement"] = 1,
            // S2 Task 5: expressions (old-style assignment: an ANTLR type test of the XNode of a binary expression or a $ call)
            ["XSharpTreeTransformationCore.RebuildOldStyleAssignment"] = 2,
            // S3: PutClass sets TypeData.Partial on the context and passes it to GetMembers and the type/namespace name check
            ["XSharpTreeTransformationCore.LowerClass"] = 1,
            // S3: the local is lowered by VisitLocalvar, on the context
            ["XSharpTreeTransformationCore.LowerCommonLocalDecl"] = 1,
            // S3: PutConstructor reads the entity from the context (processEntityBody, ImplementClipperAndPSZ, getParentId)
            ["XSharpTreeTransformationCore.LowerConstructor"] = 1,
            // S3: PutDelegate passes the entity context to ImplementClipperAndPSZ and the type/namespace name check
            ["XSharpTreeTransformationCore.LowerDelegate"] = 1,
            // S3: PutDestructor reads the entity from the context (processEntityBody, getParentId)
            ["XSharpTreeTransformationCore.LowerDestructor"] = 1,
            // S3: SetFuncprocData writes the member data (Data) to the context in Enter*
            ["XSharpTreeTransformationCore.LowerEnterFuncproc"] = 1,
            // S3: SetMethodData writes the member data and RealType to the context in Enter*
            ["XSharpTreeTransformationCore.LowerEnterMethod"] = 1,
            // S3: ParameterContext.ExtensionSelf, set by SetExtensionSelf in EnterParameter
            ["XSharpTreeTransformationCore.LowerEnterParameter"] = 1,
            // S3: PutEvent reads the return type and the default modifiers from the entity context
            ["XSharpTreeTransformationCore.LowerEvent"] = 1,
            // S3: PutFuncproc reads the member data from the context (Data, handleInitExit, processEntityBody, GenerateEntryPoint)
            ["XSharpTreeTransformationCore.LowerFuncproc"] = 1,
            // S3: FuncprocModifiersContext.ExternToken (set in EnterVodll) and IsStaticVisible, state on the context
            ["XSharpTreeTransformationCore.LowerFuncprocModifiers"] = 1,
            // S3: PutInterface sets TypeData.Partial on the context and passes it to GetMembers and the type/namespace name check
            ["XSharpTreeTransformationCore.LowerInterface"] = 1,
            // S3: PutLocalfuncproc reads the entity from the context (processEntityBody, ImplementClipperAndPSZ)
            ["XSharpTreeTransformationCore.LowerLocalfuncproc"] = 1,
            // S3: PutMethod reads the member data and moves the context below a generated class context
            ["XSharpTreeTransformationCore.LowerMethod"] = 1,
            // S3: PutOperator reads the entity body and the return type from the context (processEntityBody, getReturnType)
            ["XSharpTreeTransformationCore.LowerOperator"] = 1,
            // S3: PutProperty reads the return type from the entity context and parents a generated accessor context to it
            ["XSharpTreeTransformationCore.LowerProperty"] = 1,
            // S3: PutStructure sets TypeData.Partial on the context and passes it to GetMembers and the type/namespace name check
            ["XSharpTreeTransformationCore.LowerStructure"] = 1,
            // S3: the default CATCH is built from generated contexts below the TRY's context
            ["XSharpTreeTransformationCore.LowerTry"] = 1,
            // S3: WithBlockContext.VarName, set in EnterWithBlock
            ["XSharpTreeTransformationCore.LowerWith"] = 1,
            // S3: VisitClassvar lowers each classvar from its context, with the type EnterClassvars wrote to it
            ["XSharpTreeTransformationCore.PutClassvars"] = 1,
            // S3: the generated class context of a method with a CLASS clause goes into the tree of contexts, with that clause's context as Id
            ["XSharpTreeTransformationCore.PutMethod"] = 1,
            // S3: the generated GET accessor is a context in the tree of contexts, copied from the SET's context
            ["XSharpTreeTransformationCore.PutProperty"] = 1,
            // S2 Task 5: expression type inference
            ["XSharpTreeTransformationCore.PutVodefine"] = 1,
            // S3: VisitClassvar lowers each GLOBAL var from its context, with the type EnterVoglobal wrote to it
            ["XSharpTreeTransformationCore.PutVoglobal"] = 1,
            // S3: NeedsReturn reads the statement contexts, including the default CATCH LowerTry adds as generated contexts
            ["XSharpTreeTransformationRT.AddMissingReturnStatement"] = 1,
            // S2 Task 5: expressions (late-bound/macro LHS of an old-style assignment: an ANTLR type test of its XNode)
            ["XSharpTreeTransformationRT.HandleExpressionStmt"] = 1,
            // S2 Task 5: expression type inference
            ["XSharpTreeTransformationRT.LowerParameterList"] = 1,
            // S4: the parse error analysis reads the XBase++ method body as contexts
            ["XSharpTreeTransformationRT.XppMethodBody"] = 2,
        };

        /// <summary>The helpers that the <c>Lower*</c> methods call on the new-tree path without a side-object parameter.</summary>
        private static readonly HashSet<string> NewTreeHelpers = new HashSet<string>(StringComparer.Ordinal)
        {
            "XSharpTreeTransformationCore.EnterClassvars",
            "XSharpTreeTransformationCore.EnterVoglobal",
            "XSharpTreeTransformationCore.PutMethod",
            "XSharpTreeTransformationCore.PutProperty",
            "XSharpTreeTransformationCore.RebuildOldStyleAssignment",
            "XSharpTreeTransformationRT.XppMethodBody",
        };

        /// <summary>
        /// A read of the <c>Context</c> property or a <c>ContextOf()</c> call: not the <c>Context&lt;T&gt;(...)</c> calls of an origin
        /// (see <see cref="ContextRead"/>).
        /// </summary>
        private static readonly Regex ContextPropertyRead = new Regex(@"\.Context\b(?!\s*[<(])|\bContextOf\s*\(", RegexOptions.CultureInvariant);

        /// <summary>The start of a method declaration: modifiers, the return type and the name before the parameter list.</summary>
        private static readonly Regex MethodStart = new Regex(
            @"(?m)^[ \t]*(?:(?:public|private|protected|internal|static|virtual|override|abstract|sealed|new|unsafe|async|extern)\s+)+[^;={}]*?\b(\w+)\s*(?:<[^<>]*>)?\s*\(",
            RegexOptions.CultureInvariant);

        private static readonly Regex SideObjectParameter = new Regex(@"\b(XsNode|XsOrigin|IXLowerNode|IXParseTree)\b", RegexOptions.CultureInvariant);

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
                    if (!name.StartsWith("Lower", StringComparison.Ordinal) && !SideObjectParameter.IsMatch(parameters)
                        && !NewTreeHelpers.Contains(cls + "." + name))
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
        public void SideObjectContextReads_EachHaveTheirOwnReason()
        {
            var path = Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Tests", "LoweringGuardTests.cs");
            var lines = File.ReadAllLines(path);
            int start = Array.FindIndex(lines, l => l.Contains("Dictionary<string, int> SideObjectContextReads ="));
            var missing = new List<string>();
            for (int i = start + 2; i < lines.Length && lines[i].Trim() != "};"; i++)
            {
                var line = lines[i].Trim();
                if (line.StartsWith("[\"", StringComparison.Ordinal))
                {
                    var reason = lines[i - 1].Trim();
                    if (!(reason.StartsWith("// S3:", StringComparison.Ordinal) || reason.StartsWith("// S4:", StringComparison.Ordinal)
                        || reason.StartsWith("// S2 Task 5:", StringComparison.Ordinal)))
                    {
                        missing.Add(line);
                    }
                }
            }
            Assert.True(missing.Count == 0, "entries without a reason of their own (S3:, S4: or S2 Task 5:):\n" + string.Join("\n", missing));
        }

        [Fact]
        public void ContextPropertyReads_FindsAReadAndSkipsCommentsLiteralsAndCalls()
        {
            const string source =
                "class C\r\n{\r\n" +
                "    private void LowerA(XsNode n)\r\n    {\r\n        var c = n.Context; // x.Context\r\n        var s = \"y.Context\";\r\n        o.Context<T>(z); o.Context(q);\r\n    }\r\n" +
                "    private static bool Helper(XsOrigin o) => o.Node(a)?.Context != null;\r\n" +
                "    private void Other(int i)\r\n    {\r\n        var c = m.Context; var d = t.ContextOf();\r\n    }\r\n" +
                "}\r\n";
            var methods = Methods(StripCommentsAndLiterals(source)).ToList();
            Assert.Equal(new[] { "LowerA", "Helper", "Other" }, methods.Select(m => m.Name));
            Assert.Equal(new[] { 1, 1, 2 }, methods.Select(m => ContextPropertyRead.Matches(m.Body).Count));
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
