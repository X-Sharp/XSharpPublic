using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using System.Reflection;
using XSharp.MacroCompiler.Syntax;

namespace XSharp.MacroCompiler
{
    internal static class SymbolExtensions
    {
        internal static bool IsUsualOrObject(this TypeSymbol s) => s.NativeType == NativeType.Usual || s.NativeType == NativeType.Object;

        internal static bool IsSubclassOf(this TypeSymbol ts, TypeSymbol tb) => ts.Type.IsSubclassOf(tb.Type);

        internal static bool IsAssignableFrom(this TypeSymbol ts, TypeSymbol tb) => ts.Type.IsAssignableFrom(tb.Type);

        internal static bool HasMethods(this Symbol s) => (s is MethodBaseSymbol) || (s as SymbolList)?.HasMethodBase == true;

        internal static bool HasFunctions(this Symbol s) => (s.FunctionSources() & ~FunctionSource.Instance) != 0;

        internal static bool IsRuntimeFunctionGroup(this Symbol symbol)
        {
            var sources = symbol.FunctionSources();
            return sources != 0 && (sources & (FunctionSource.Instance | FunctionSource.Application)) == 0;
        }

        internal static FunctionSource FunctionSources(this Symbol symbol)
        {
            if (symbol is SymbolList list)
                return list.Sources;
            if (symbol is not MethodSymbol method)
                return FunctionSource.None;
            if (!method.IsStatic)
                return FunctionSource.Instance;
            return method.Method.DeclaringType.FullName switch
            {
                XSharpSpecialNames.XSharpCoreFunctionsClass or XSharpSpecialNames.XSharpRTFunctionsClass => FunctionSource.Shared,
                XSharpSpecialNames.XSharpRDDFunctionsClass or XSharpSpecialNames.XSharpDataFunctionsClass => FunctionSource.Runtime,
                XSharpSpecialNames.XSharpVFPFunctionsClass => FunctionSource.FoxPro,
                XSharpSpecialNames.XSharpVOFunctionsClass => FunctionSource.VO,
                XSharpSpecialNames.XSharpXPPFunctionsClass => FunctionSource.XPP,
                XSharpSpecialNames.XSharpHarbourFunctionsClass => FunctionSource.Harbour,
                _ => FunctionSource.Application
            };
        }

        internal static bool IsInXSharpRuntime(this Assembly a) => a.GetName().Name.ToLower().StartsWith("xsharp.");

        internal static bool IsInXSharpRuntime(this MethodSymbol s) => s.Method.DeclaringType.Assembly.IsInXSharpRuntime();

        internal static Symbol UniqueIdent(this Symbol s)
        {
            if (s is SymbolList)
            {
                Symbol u = null;
                var list = (s as SymbolList).Symbols;
                if (list.Count == 2)
                {
                    // in .net 8 some types have both a constant and a property (Int32.MaxValue) (the property is declared in IMinMaxValue<T>)
                    // or both a field and a property (IntPtr.Zero) (The property is declared in INumberBase)
                    // We have hardcoded a preference here: constant before field before property
                    switch (list[0])
                    {
                        case Constant c when list[1] is PropertySymbol:
                            return c;
                        case FieldSymbol f when list[1] is PropertySymbol:
                            return f;
                    }
                    switch (list[1])
                    {
                        case Constant c when list[0] is PropertySymbol:
                            return c;
                        case FieldSymbol f when list[0] is PropertySymbol:
                            return f;
                    }
                }


                foreach (var m in list)
                {
                    if (m is FieldSymbol && list.Count == 2)
                        return m;

                    if (!(m is MethodBaseSymbol) && !(m is TypeSymbol) && !(m is NamespaceSymbol))
                    {
                        if (u != null)
                            return null;
                        u = m;
                    }
                }
                return u;
            }
            return s;
        }

        internal static Symbol UniqueType(this Symbol s)
        {
            if (s is SymbolList)
            {
                Symbol u = null;
                foreach (var m in (s as SymbolList).Symbols)
                {
                    if (m is TypeSymbol)
                    {
                        if (u != null)
                            return s;
                        u = m;
                    }
                }
                return u;
            }
            return s;
        }

        internal static Symbol UniqueTypeOrNamespace(this Symbol s)
        {
            if (s is SymbolList)
            {
                Symbol u = null;
                foreach (var m in (s as SymbolList).Symbols)
                {
                    if (m is TypeSymbol || m is NamespaceSymbol)
                    {
                        if (u != null)
                            return s;
                        u = m;
                    }
                }
                return u;
            }
            return s;
        }

        internal static TypeSymbol Type(this Symbol s) => (s as TypedSymbol)?.Type;

        internal static bool IsStaticMember(this Symbol s) => (s is FieldSymbol fs)? fs.IsStatic :
            (s is MethodSymbol ms) ? ms.IsStatic :
            (s is PropertySymbol ps) ? ps.IsStatic :
            false;

        internal static string MemberName(this Symbol s)
        {
            return
                (s as MemberSymbol)?.FullName
                ?? (s as SymbolList)?.Symbols.First().MemberName();
        }

        internal static bool IsConstant(this Symbol s) => (s as Constant)?.Type.IsUsualOrObject() == false;

        internal static bool Matches(this TypeSymbol s, TypeSymbol other) => Binder.TypesMatch(s, other);

        internal static bool IsEnumeratorGetter(this MethodSymbol s) => s.Parameters.Parameters.Length == 0 &&
            (s.Type.Matches(Compilation.Get(WellKnownTypes.System_Collections_IEnumerator)) || s.Type.DeclaringType.Matches(Compilation.Get(WellKnownTypes.System_Collections_Generic_IEnumerator_T1)));

        internal static MethodSymbol GetEnumeratorGetter(this Symbol s)
        {
            var members = s.Lookup(SystemNames.GetEnumerator);
            if (members is MethodSymbol singleGetter && singleGetter.IsEnumeratorGetter())
                return singleGetter;
            if (members is SymbolList memberList && memberList.HasMethod)
            {
                MethodSymbol getter = null;
                foreach (var member in memberList.Symbols)
                {
                    if (member is MethodSymbol method && method.IsEnumeratorGetter())
                    {
                        if (getter == null)
                            getter = method;
                        else if (!getter.Type.IsGenericType && method.Type.IsGenericType)
                            getter = method;
                        else if (getter.Type.IsGenericType && method.Type.IsGenericType)
                            return null;
                    }
                }
                return getter;
            }
            return null;
        }

        internal static bool IsIndirectRefConversion(this Symbol s) => (s is ConversionChain ch) && (ch.Conversion is ConversionByRef && ch.Previous is ConversionToTemp || ch.Conversion.IsIndirectRefConversion());
        internal static LocalSymbol IndirectRefConversionTempLocal(this Symbol s) => ((s as ConversionChain)?.Previous as ConversionToTemp)?.Local ?? (s as ConversionChain)?.Conversion.IndirectRefConversionTempLocal();

        internal static void AddExpr(ref Expr c, Expr e)
        {
            if (c == null)
                c = e;
            else if (c is ExprList el)
                el.Exprs.Add(e);
            else
                c = new ExprList(new List<Expr> { c, e });
        }
    }
}
