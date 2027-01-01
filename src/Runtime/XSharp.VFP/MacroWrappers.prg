//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING XSharp.Internal

/// <inheritdoc cref="M:XSharp.RT.Functions.Evaluate(System.String)" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(TRUE)];
[FoxProFunction("EVALUATE", FoxFunctionCategory.General, FoxEngine.Macro, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Evaluate(cString AS STRING) AS USUAL
    RETURN XSharp.RT.Functions.Evaluate(cString)

/// <inheritdoc cref="M:XSharp.RT.Functions.Evaluate(System.String, System.Boolean)" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(TRUE)];
[FoxProFunction("EVALUATE", FoxFunctionCategory.General, FoxEngine.Macro, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Evaluate(cString AS STRING, lAllowSingleQuotes AS LOGIC) AS USUAL
    RETURN XSharp.RT.Functions.Evaluate(cString, lAllowSingleQuotes)


/// <include file="VfpDocs.xml" path="Runtimefunctions/execscript/*" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(TRUE)];
[FoxProFunction("EXECSCRIPT", FoxFunctionCategory.General, FoxEngine.Macro, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION ExecScript(cExpression, eParameter1, eParameter2, eParameterN) AS USUAL CLIPPER
    RETURN XSharp.RT.Functions.ExecScript(_Args())

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/type/*" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
[FoxProFunction("TYPE", FoxFunctionCategory.General, FoxEngine.NameResolution, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Type(cExpression AS STRING) AS STRING
    RETURN Type(cExpression, 0)

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/type/*" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[FoxProFunction("TYPE", FoxFunctionCategory.General, FoxEngine.NameResolution, FoxFunctionStatus.Full, FoxCriticality.High)];
[NeedsAccessToLocals(FALSE)];
FUNCTION Type(cExpression AS STRING, nArray AS LONG) AS STRING
    IF nArray != 1
        // FoxPro returns the type of the column for a field, and not the type of its value
        VAR cType := __TypeOfField(cExpression)
        IF cType != NULL
            RETURN cType
        ENDIF
    ENDIF
    RETURN XSharp.RT.Functions.Type(cExpression, nArray)

/// <summary>Get the FoxPro type of a field, when the expression is only a field name:
/// field, alias.field or alias->field, optionally between parentheses.</summary>
/// <returns>The type, or NULL when the expression is not the name of a field in an open table.</returns>
INTERNAL FUNCTION __TypeOfField(cExpression AS STRING) AS STRING
    IF String.IsNullOrWhiteSpace(cExpression)
        RETURN NULL
    ENDIF
    VAR cField := cExpression:Trim()
    DO WHILE cField:Length > 2 .AND. cField[0] == c'(' .AND. cField[cField:Length-1] == c')'
        cField := cField:Substring(1, cField:Length-2):Trim()
    ENDDO
    VAR nArea := RuntimeState.DataSession:CurrentWorkareaNO
    VAR nLen  := 2
    VAR nPos  := cField:IndexOf("->")
    IF nPos < 0
        nLen := 1
        nPos := cField:IndexOf('.')
    ENDIF
    IF nPos >= 0
        VAR cAlias := cField:Substring(0, nPos):Trim()
        cField := cField:Substring(nPos + nLen):Trim()
        // m.name is always a memory variable
        IF String.Equals(cAlias, "m", StringComparison.OrdinalIgnoreCase)
            RETURN NULL
        ENDIF
        nArea := RuntimeState.DataSession:FindAlias(cAlias)
    ENDIF
    IF nArea == 0 .OR. cField:Length == 0
        RETURN NULL
    ENDIF
    VAR oRdd := RuntimeState.DataSession:GetRDD(nArea)
    IF oRdd == NULL
        RETURN NULL
    ENDIF
    VAR nField := oRdd:FieldIndex(cField)
    IF nField <= 0
        RETURN NULL
    ENDIF
    LOCAL cType AS STRING
    cType := oRdd:FieldInfo(nField, DBS_TYPE, NULL) ASTYPE STRING
    IF String.IsNullOrEmpty(cType)
        RETURN NULL
    ENDIF
    SWITCH cType:Substring(0,1):ToUpperInvariant()
    CASE "C"
    CASE "V"    // Varchar
        RETURN "C"
    CASE "N"
    CASE "F"    // Float
    CASE "B"    // Double
    CASE "I"    // Integer
        RETURN "N"
    CASE "M"
        RETURN "M"
    CASE "G"
        RETURN "G"
    CASE "L"
        RETURN "L"
    CASE "D"
        RETURN "D"
    CASE "T"
        RETURN "T"
    CASE "Y"
        RETURN "Y"
    CASE "Q"
        RETURN "Q"
    CASE "W"
        RETURN "W"
    END SWITCH
    RETURN NULL

/// <inheritdoc cref="M:XSharp.RT.Functions.MExec(XSharp.Codeblock)" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(TRUE)];
FUNCTION MExec(oBlock AS CODEBLOCK) AS USUAL
    RETURN XSharp.RT.Functions.MExec(oBlock)

/// <inheritdoc cref="M:XSharp.RT.Functions.StrEvaluate(System.String)" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
FUNCTION StrEvaluate( cString AS STRING ) AS STRING
    RETURN XSharp.RT.Functions.StrEvaluate(cString)

/// <inheritdoc cref="M:XSharp.RT.Functions.StrEvaluate(XSharp.__Usual[])" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
FUNCTION ExecScriptFast( cExpression, eParameter1, eParameter2, eParameterN ) AS USUAL CLIPPER
    RETURN XSharp.RT.Functions.ExecScriptFast(_Args())

/// <inheritdoc cref="M:XSharp.RT.Functions.Eval(XSharp.ICodeblock,XSharp.__Usual[])"/>
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
FUNCTION Eval(block AS ICodeblock, args PARAMS USUAL[]) AS USUAL
    RETURN XSharp.RT.Functions.Eval(block, args)

/// <inheritdoc cref="M:XSharp.RT.Functions.Eval(XSharp.__Usual,XSharp.__Usual[])"/>
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
FUNCTION Eval( uCodeBlock AS USUAL, args PARAMS USUAL[] ) AS USUAL
    RETURN XSharp.RT.Functions.Eval(uCodeBlock, args)

/// <inheritdoc cref="M:XSharp.RT.Functions.Eval(System.Object,XSharp.__Usual[])"/>
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
FUNCTION Eval( obj AS OBJECT,  args PARAMS USUAL[] ) AS USUAL
    RETURN XSharp.RT.Functions.Eval(obj, args)
