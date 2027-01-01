namespace XSharp.MacroCompiler
{
    internal static class XSharpQualifiedTypeNames
    {
        internal const string Usual = "global::XSharp.__Usual";
        internal const string Float = "global::XSharp.__Float";
        internal const string Date = "global::XSharp.__Date";
        internal const string Array = "global::XSharp.__Array";
        internal const string Symbol = "global::XSharp.__Symbol";
        internal const string Psz = "global::XSharp.__Psz";
        internal const string Codeblock = "global::XSharp.Codeblock";
        internal const string WinBool = "global::XSharp.__WinBool";
        internal const string RuntimeState = "global::XSharp.RuntimeState";
        internal const string ClipperCallingConvention = "global::XSharp.Internal.ClipperCallingConventionAttribute";
        internal const string DefaultParameterAttribute = "global::XSharp.Internal.DefaultParameterValueAttribute";
        internal const string WrappedException = "global::XSharp.Internal.WrappedException";
        internal const string DefaultParameter = "global::XSharp.Internal.DefaultParameterValueAttribute";
        internal const string ActualType = "global::XSharp.Internal.ActualTypeAttribute";
        internal const string Error = "global::XSharp.Error";
        internal const string ClassLibrary = "global::XSharp.Internal.ClassLibraryAttribute";
        internal const string CompilerVersion = "global::XSharp.Internal.CompilerVersion";

        internal const string VOStructAttribute = "global::XSharp.Internal.VOStructAttribute";
        internal const string CompilerServices = "global::XSharp.Internal.CompilerServices";
        internal const string ImplicitNamespaceAttribute = "global::XSharp.ImplicitNamespaceAttribute";
        internal const string Functions = "global::XSharp.RT.Functions";
        internal const string ArrayBase = "global::XSharp.__ArrayBase`1";
    }
    internal static class XSharpSpecialNames
    {
        internal const string ImpliedTypeName = "Xs$var";
        internal const string ScriptDummy = "XS$dummy";
        internal const string StaticLocalFieldNamePrefix = "Xs$StaticLocal$";
        internal const string StaticLocalInitFieldNameSuffix = "$init";
        internal const string StaticLocalLockFieldNameSuffix = "$lock";
        internal const string EventFieldNamePrefix = "Xs$Event$";
        internal const string AccessSuffix = "$Access";
        internal const string AssignSuffix = "$Assign";

        internal const string DelegateNameSpace = "Xs$Delegates";
        internal const string PCallPrefix = "$PCall";
        internal const string PCallNativePrefix = "$PCallNative";
        internal const string AppInit = "$AppInit";
        internal const string AppExit = "$AppExit";
        internal const string InitProc1 = "$Init1";
        internal const string InitProc2 = "$Init2";
        internal const string InitProc3 = "$Init3";
        internal const string ExitProc = "$Exit";
        internal const string PCallProc = "$PCallGetDelegate";
        internal const string SymbolTable = "Xs$SymbolTable";
        internal const string PSZTable = "Xs$PSZLiteralsTable";

        internal const string VoPszList = "Xs$PszList";
        internal const string ClipperArgs = "Xs$Args";
        internal const string NestedCodeblockArgs = "Xs$NstCbs";
        internal const string ClosureEnv = "Xs$Env";
        internal const string ClipperPCount = "Xs$PCount";
        internal const string ClipperArgCount = "Xs$ArgCount";
        internal const string RecoverVarName = "Xs$Obj";
        internal const string ExVarName = "Xs$Exception";
        internal const string ReturnName = "Xs$Return";
        internal const string LocalPrefix = "Xs$Local";

        internal const string FunctionsClass = "Functions";
        internal const string VOExeFunctionsClass = ".Exe.Functions";
        internal const string XSharpCoreFunctionsClass = "XSharp.Core.Functions";
        internal const string XSharpRDDFunctionsClass = "XSharp.RDD.Functions";
        internal const string XSharpRTFunctionsClass = "XSharp.RT.Functions";
        internal const string XSharpVOFunctionsClass = "XSharp.VO.Functions";
        internal const string XSharpVFPFunctionsClass = "XSharp.VFP.Functions";
        internal const string XSharpXPPFunctionsClass = "XSharp.XPP.Functions";
        internal const string XSharpDataFunctionsClass = "XSharp.Data.Functions";
        internal const string XSharpHarbourFunctionsClass = "XSharp.Harbour.Functions";
        internal const string VODllFunctionsClass = ".Functions";
        internal const string ModuleName = "<Module>";
    }
    internal static class XSharpFunctionNames
    {
        // these are all expected in the VO Function type
        internal const string StringCompare = "__StringCompare";
        internal const string StringEquals = "__StringEquals";
        internal const string StringSubtract = "StringSubtract";
        internal const string InExactEquals = "__InexactEquals";
        internal const string InExactNotEquals = "__InexactNotEquals";
        internal const string ToObject = "ToObject";
        internal const string IVarGet = "IVarGet";
        internal const string IVarPut = "IVarPut";
        internal const string IVarGetSelf = "IVarGetSelf";
        internal const string IVarPutSelf = "IVarPutSelf";
        internal const string InternalSend = "__InternalSend";
        internal const string ASend = "ASend";
        internal const string Eval = "Eval";
        internal const string StringAlloc = "StringAlloc";
        internal const string GetElement = "__GetElement";
        internal const string SetElement = "__SetElement";
        internal const string QOut = "QOut";
        internal const string QQOut = "QQOut";
        // FoxPro runtime helpers
        internal const string FoxCast = "__FoxCast";
        internal const string VfpVarType = "__VfpVarType";
        // These are in the generated code
        internal const string RunInitProcs = "RunInitProcs";
    }
    internal static class SystemQualifiedFunctionNames
    {
        internal const string StringConcat = "global::System.String.Concat";
    }
    internal static class XSharpQualifiedFunctionNames
    {
        // In core
        internal const string Chr = "global::XSharp.Core.Functions.Chr";
        internal const string InStr = "global::XSharp.Core.Functions.Instr";
        internal const string WrapException = "global::XSharp.Error.WrapRawException";
        // In RT assembly
        internal const string StringCompare = "global::XSharp.RT.Functions.__StringCompare";
        internal const string StringEquals = "global::XSharp.RT.Functions.__StringEquals";
        internal const string StringNotEquals = "global::XSharp.RT.Functions.__StringNotEquals";
        internal const string VarGet = "global::XSharp.RT.Functions.__VarGet";
        internal const string VarPut = "global::XSharp.RT.Functions.__VarPut";
        internal const string FieldGet = "global::XSharp.RT.Functions.__FieldGet";
        internal const string FieldGetWa = "global::XSharp.RT.Functions.__FieldGetWa";
        internal const string FieldGetWa2 = "global::XSharp.RT.Functions.__FieldGetWa2";
        internal const string FieldSet = "global::XSharp.RT.Functions.__FieldSet";
        internal const string FieldSetWa = "global::XSharp.RT.Functions.__FieldSetWa";
        internal const string FieldSetWa2 = "global::XSharp.RT.Functions.__FieldSetWa2";
        internal const string MemVarGet = "global::XSharp.RT.Functions.__MemVarGet";
        internal const string MemVarPut = "global::XSharp.RT.Functions.__MemVarPut";
        internal const string IVarGet = "global::XSharp.RT.Functions.IVarGet";
        internal const string IVarPut = "global::XSharp.RT.Functions.IVarPut";
        internal const string IVarGetSelf = "global::XSharp.RT.Functions.IVarGetSelf";
        internal const string IVarPutSelf = "global::XSharp.RT.Functions.IVarPutSelf";
        internal const string InternalSend = "global::XSharp.RT.Functions.__InternalSend";
        internal const string ASend = "global::XSharp.RT.Functions.ASend";
        internal const string NullDate = "global::XSharp.__VODate.NullDate";
        //internal const string UsualNIL = "global::XSharp.__Usual._NIL";
        internal const string PszRelease = "global::XSharp.Internal.CompilerServices.String2PszRelease";
        internal const string String2Psz = "global::XSharp.Internal.CompilerServices.String2Psz";
        internal const string ArrayNew = "global::XSharp.__Array.__ArrayNew";
        internal const string EnterSequence = "global::XSharp.Internal.CompilerServices.EnterBeginSequence";
        internal const string ExitSequence = "global::XSharp.Internal.CompilerServices.ExitBeginSequence";
        internal const string QQout = "global::XSharp.RT.Functions.QQOut";
        internal const string Qout = "global::XSharp.RT.Functions.QOut";
        internal const string StringAlloc = "global::XSharp.RT.Functions.StringAlloc";
        internal const string PushWorkarea = "global::XSharp.RT.Functions.__pushWorkarea";
        internal const string PopWorkarea = "global::XSharp.RT.Functions.__popWorkarea";
        internal const string Evaluate = "global::XSharp.RT.Functions.Evaluate$(System.String)";
        internal const string VarGetSafe = "global::XSharp.RT.Functions.__VarGetSafe";
        internal const string MemVarGetSafe = "global::XSharp.RT.Functions.__MemVarGetSafe";
        // In VFP assembly
        internal const string FoxArrayAccess_1 = "XSharp.VFP.Functions.__FoxArrayAccess$(System.String,XSharp.__Usual,XSharp.__Usual)";
        internal const string FoxArrayAccess_2 = "XSharp.VFP.Functions.__FoxArrayAccess$(System.String,XSharp.__Usual,XSharp.__Usual,XSharp.__Usual)";
    }
    internal static class OurAssemblyNames
    {
        // please note that these MUST be lowercase !
        internal const string XSharpCore = "xsharp.core";
        internal const string XSharpVO = "xsharp.vo";
    }
    internal static class OurNameSpaces
    {
        internal const string System = "System";
        internal const string XSharp = "XSharp";
    }
    internal static class SystemNames
    {
        internal const string IndexerName = "Item";
        internal const string DelegateInvokeName = "Invoke";
        internal const string CtorName = ".ctor";
        internal const string ArrayGetValue = "GetValue";
        internal const string ArraySetValue = "SetValue";
        internal const string GetEnumerator = "GetEnumerator";
        internal const string MoveNext = "MoveNext";
        internal const string Current = "Current";
        internal const string CurrentGetter = "get_Current";
        internal const string Dispose = "Dispose";
        internal const string Length = "Length";
    }
    internal static class SystemQualifiedNames
    {
        internal const string Cdecl = "global::System.Runtime.InteropServices.CallingConvention.Cdecl";
        internal const string ThisCall = "global::System.Runtime.InteropServices.CallingConvention.ThisCall";
        internal const string CompilerGenerated = "global::System.Runtime.CompilerServices.CompilerGenerated";
        internal const string CompilerGlobalScope = "global::System.Runtime.CompilerServices.CompilerGlobalScope";
        internal const string IntPtr = "global::System.IntPtr";
        internal const string DllImport = "global::System.Runtime.InteropServices.DllImportAttribute";
        internal const string CharSet = "global::System.Runtime.InteropServices.CharSet";
        internal const string WriteLine = "global::System.Console.WriteLine";
        internal const string Write = "global::System.Console.Write";
        internal const string Pow = "global::System.Math.Pow";
        internal const string DebuggerBreak = "global::System.Diagnostics.Debugger.Break";
        internal const string Debugger = "global::System.Diagnostics.Debugger";
        internal const string GetHInstance = "global::System.Runtime.InteropServices.Marshal.GetHINSTANCE";
        internal const string Exception = "global::System.Exception";
        internal const string StructLayout = "global::System.Runtime.InteropServices.StructLayout";
        internal const string LayoutExplicit = "global::System.Runtime.InteropServices.LayoutKind.Explicit";
        internal const string LayoutSequential = "global::System.Runtime.InteropServices.LayoutKind.Sequential";
        internal const string FieldOffset = "global::System.Runtime.InteropServices.FieldOffset";
        internal const string GetDelegate = "global::System.Runtime.InteropServices.Marshal.GetDelegateForFunctionPointer";
        internal const string GcCollect = "global::System.Gc.Collect";
        internal const string GcWait = "global::System.Gc.WaitForPendingFinalizers";
        internal const string Void1 = "System.Void";
        internal const string Void2 = "global::System.Void";
        internal const string CollectionsGeneric = "global::System.Collections.Generic";
        internal const string IEnumerator = "global::System.Collections.IEnumerator";
        internal const string IEnumeratorOfT = "global::System.Collections.Generic.IEnumerator`1";
    }
    internal static class OperatorNames
    {
        internal const string Implicit = "op_Implicit";
        internal const string Explicit = "op_Explicit";
        internal const string Addition = "op_Addition";
        internal const string BitwiseAnd = "op_BitwiseAnd";
        internal const string BitwiseOr = "op_BitwiseOr";
        internal const string Decrement = "op_Decrement";
        internal const string Division = "op_Division";
        internal const string Equality = "op_Equality";
        internal const string ExclusiveOr = "op_ExclusiveOr";
        internal const string False = "op_False";
        internal const string GreaterThan = "op_GreaterThan";
        internal const string GreaterThanOrEqual = "op_GreaterThanOrEqual";
        internal const string Increment = "op_Increment";
        internal const string Inequality = "op_Inequality";
        internal const string LeftShift = "op_LeftShift";
        internal const string UnsignedLeftShift = "op_UnsignedLeftShift";
        internal const string LessThan = "op_LessThan";
        internal const string LessThanOrEqual = "op_LessThanOrEqual";
        internal const string LogicalNot = "op_LogicalNot";
        internal const string LogicalOr = "op_LogicalOr";
        internal const string LogicalAnd = "op_LogicalAnd";
        internal const string Modulus = "op_Modulus";
        internal const string Multiply = "op_Multiply";
        internal const string OnesComplement = "op_OnesComplement";
        internal const string RightShift = "op_RightShift";
        internal const string UnsignedRightShift = "op_UnsignedRightShift";
        internal const string Subtraction = "op_Subtraction";
        internal const string True = "op_True";
        internal const string UnaryNegation = "op_UnaryNegation";
        internal const string UnaryPlus = "op_UnaryPlus";
        internal const string Concatenate = "op_Concatenate";
        internal const string Exponent = "op_Exponent";
        internal const string IntegerDivision = "op_IntegerDivision";
        internal const string Like = "op_Like";
        internal const string __UsualExponent = "__Pow";
        internal const string __UsualInExactEquals = "__InexactEquals";
        internal const string __UsualInExactNotEquals = "__InexactNotEquals";
    }
    internal static class XSharpAssemblyNames
    {
        // please note that these MUST be lowercase !
        internal const string XSharpCore = "xsharp.core";
        internal const string XSharpData = "xsharp.data";
        internal const string XSharpRT = "xsharp.rt";
        internal const string XSharpVO = "xsharp.vo";
        internal const string XSharpXPP = "xsharp.xpp";
        internal const string XSharpVFP = "xsharp.vfp";
        internal const string SdkDefines = "sdkdefines";
        internal const string VoGui = "voguiclasses";
        internal const string VoSystem = "vosystemclasses";
        internal const string VoRdd = "vorddclasses";
        internal const string VoSql = "vosqlclasses";
        internal const string VoConsole = "voconsoleclasses";
        internal const string VoWin32 = "vowin32apilibrary";
        internal const string VoInet = "vointernetclasses";
        internal const string VoReport = "voreportclasses";
    }
}
