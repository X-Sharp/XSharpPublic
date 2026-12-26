//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Diagnostics
USING System.IO
USING XSharp.Internal

// The class has its own namespace: Exception in code with USING XSharp.VFP must remain System.Exception.
BEGIN NAMESPACE XSharp.VFP.Exceptions

    /// <summary>Makes it possible that the Message property of the Exception class can be assigned.</summary>
    /// <exclude/>
    ABSTRACT CLASS ExceptionBase INHERIT System.Exception
        PROTECTED _message := "" AS STRING
        PROTECTED CONSTRUCTOR(innerException AS System.Exception)
            SUPER("", innerException)
        OVERRIDE PROPERTY Message AS STRING GET _message
    END CLASS

    /// <summary>
    /// The FoxPro Exception object, for CATCH TO oErr and CREATEOBJECT("Exception").
    /// </summary>
    /// <remarks>
    /// The InnerException property has the .NET exception that was caught. The class is also a .NET exception, so code
    /// that uses .NET members, such as StackTrace, works too.
    /// </remarks>
    [AllowLateBinding];
    [DebuggerDisplay("{ErrorNo} {Message,nq}")];
    CLASS Exception INHERIT ExceptionBase IMPLEMENTS XSharp.IDynamicProperties, XSharp.IDynamicProperties2
        PRIVATE _lineNo     := 0  AS LONG
        PRIVATE _procedure  := "" AS STRING
        PRIVATE _located    := TRUE AS LOGIC

        CONSTRUCTOR()
            SUPER(NULL)

        INTERNAL CONSTRUCTOR(ex AS System.Exception)
            SUPER(ex)
            SELF:_located   := FALSE
            VfpErrorInfo.Fill(SELF, ex)

        /// <summary>The VFP error number, 1098 (user-defined error) when there is no VFP number for the .NET exception.</summary>
        PROPERTY ErrorNo        AS LONG   AUTO := 0
        NEW PROPERTY Message    AS STRING GET _message SET _message := VALUE
        /// <summary>The name that the error is about, such as the name of a variable, property, class or file.</summary>
        PROPERTY Details        AS STRING AUTO := ""
        /// <summary>Line number in the source. This is 0 when there is no debug information (.pdb).</summary>
        PROPERTY LineNo         AS LONG   GET SELF:Locate():_lineNo      SET SELF:Locate():_lineNo := VALUE
        /// <summary>The function or method where the error occurred.</summary>
        PROPERTY Procedure      AS STRING GET SELF:Locate():_procedure   SET SELF:Locate():_procedure := VALUE
        /// <summary>The source line. This is not available in X#, so it is empty.</summary>
        PROPERTY LineContents   AS STRING AUTO := ""
        PROPERTY StackLevel     AS LONG   AUTO := 0
        PROPERTY UserValue      AS USUAL  AUTO := ""

        PROPERTY Name           AS STRING AUTO := FoxClassInfo.Get(SELF:GetType()):Name
        PROPERTY @@Class        AS STRING GET FoxClassInfo.Get(SELF:GetType()):Name
        PROPERTY BaseClass      AS STRING GET "Exception"
        PROPERTY ParentClass    AS STRING GET FoxClassInfo.Get(SELF:GetType()):ParentClass
        PROPERTY ClassLibrary   AS STRING GET ""
        PROPERTY Comment        AS STRING AUTO := ""
        PROPERTY Tag            AS STRING AUTO := ""
        PROPERTY Parent         AS OBJECT AUTO

        OVERRIDE PROPERTY StackTrace AS STRING GET IIF(SELF:InnerException == NULL, SUPER:StackTrace, SELF:InnerException:StackTrace)

        OVERRIDE METHOD ToString() AS STRING
            RETURN IIF(SELF:InnerException == NULL, SUPER:ToString(), SELF:InnerException:ToString())

        // Reading the line numbers from the .pdb takes time, so only do that when they are used
        PRIVATE METHOD Locate() AS XSharp.VFP.Exceptions.Exception
            IF ! SELF:_located
                SELF:_located := TRUE
                VAR oFrame := VfpErrorInfo.FindFrame(StackTrace{SELF:InnerException, TRUE})
                IF oFrame != NULL
                    SELF:_lineNo    := oFrame:GetFileLineNumber()
                    SELF:_procedure := oFrame:GetMethod():Name:ToLower()
                ENDIF
            ENDIF
            RETURN SELF

        #include "../vfpproperties.xh"
    END CLASS

    /// <summary>Finds the values of the FoxPro Exception object for a .NET exception.</summary>
    INTERNAL STATIC CLASS VfpErrorInfo
        INTERNAL CONST UserDefined := 1098 AS LONG

        STATIC METHOD Fill(oErr AS XSharp.VFP.Exceptions.Exception, ex AS System.Exception) AS VOID
            oErr:Message := ex:Message
            IF ex IS XSharp.Error VAR oError .AND. ! String.IsNullOrEmpty(oError:Description)
                // the description also has the name of the variable, class etc.
                oErr:Message := oError:Description
            ENDIF
            oErr:StackLevel := UserFrames(StackTrace{FALSE}) + UserFrames(StackTrace{ex, FALSE}) - 1
            IF CopyProperties(oErr, ex)
                RETURN
            ENDIF
            // An Error can be a wrapper around the exception that has the information
            DO WHILE ex IS XSharp.Error VAR oWrapper .AND. oWrapper:Gencode == EG_EXCEPTION .AND. ex:InnerException != NULL
                ex := ex:InnerException
            ENDDO
            oErr:ErrorNo := FindNumber(ex, OUT VAR cDetails)
            oErr:Details := cDetails

        // Exceptions that already have the FoxPro values, such as the one of the ERROR command of the VFPXPorter
        PRIVATE STATIC METHOD CopyProperties(oErr AS XSharp.VFP.Exceptions.Exception, ex AS System.Exception) AS LOGIC
            VAR oType  := ex:GetType()
            VAR oProp  := oType:GetProperty("ErrorNo")
            IF oProp == NULL .OR. ! oProp:CanRead
                RETURN FALSE
            ENDIF
            VAR uNumber := GetValue(ex, "ErrorNo")
            IF ! IsNumeric(uNumber)
                RETURN FALSE
            ENDIF
            oErr:ErrorNo := (LONG) uNumber
            VAR uDetails := GetValue(ex, "Details")
            IF IsString(uDetails)
                oErr:Details := (STRING) uDetails
            ENDIF
            VAR uValue := GetValue(ex, "UserValue")
            IF ! IsNil(uValue)
                oErr:UserValue := uValue
            ENDIF
            RETURN TRUE

        PRIVATE STATIC METHOD GetValue(ex AS System.Exception, cName AS STRING) AS USUAL
            VAR oProp := ex:GetType():GetProperty(cName)
            IF oProp == NULL .OR. ! oProp:CanRead
                RETURN NIL
            ENDIF
            RETURN oProp:GetValue(ex)

        PRIVATE STATIC METHOD FindNumber(ex AS System.Exception, cDetails OUT STRING) AS LONG
            cDetails := ""
            IF ex IS XSharp.Error VAR oError
                RETURN FindNumber(oError, OUT cDetails)
            ENDIF
            SWITCH ex
            CASE oNotFound AS PropertyNotFoundException
                cDetails := oNotFound:PropertyName:ToUpper()
                RETURN 1734     // Property is not found
            CASE oFile AS FileNotFoundException
                cDetails := oFile:FileName
                RETURN 1        // File does not exist
            CASE oDir AS DirectoryNotFoundException
                RETURN 1
            CASE oAccess AS UnauthorizedAccessException
                RETURN 1705     // File access is denied
            CASE oIndex AS IndexOutOfRangeException
                RETURN 1234     // Subscript is outside defined range
            CASE oZero AS DivideByZeroException
                RETURN 1307     // Cannot divide by 0
            CASE oCast AS InvalidCastException
                RETURN 9        // Data type mismatch
            CASE oNull AS NullReferenceException
                RETURN 1924     // is not an object
            CASE oArg AS ArgumentException
                RETURN 11       // Function argument value, type, or count is invalid
            CASE oImpl AS NotImplementedException
                RETURN 1001     // Feature is not available
            CASE oSupp AS NotSupportedException
                RETURN 1001
            END SWITCH
            IF ex:GetType():FullName == "XSharp.MacroCompiler.CompilationError"
                RETURN 10       // Syntax error
            ENDIF
            RETURN UserDefined

        PRIVATE STATIC METHOD FindNumber(oError AS XSharp.Error, cDetails OUT STRING) AS LONG
            cDetails := ""
            SWITCH oError:Gencode
            CASE EG_NOVAR
                cDetails := LastName(oError)
                RETURN 12       // Variable is not found
            CASE EG_NOCLASS
                cDetails := LastName(oError)
                RETURN 1733     // Class definition is not found
            CASE EG_NOMETHOD
            CASE EG_NOVARMETHOD
                cDetails := LastName(oError)
                IF oError:Args != NULL .AND. oError:Args:Length > 1 .AND. IsValue(oError:Args:GetValue(0))
                    RETURN 1924 // is not an object
                ENDIF
                RETURN 1734     // Property is not found
            CASE EG_NOALIAS
            CASE EG_BADALIAS
                cDetails := LastName(oError)
                RETURN 13       // Alias is not found
            CASE EG_OPEN
                cDetails := oError:FileName
                RETURN 1        // File does not exist
            CASE EG_ARG
                IF oError:SubCode == EDB_FIELDNAME
                    cDetails := LastName(oError)
                    RETURN 12
                ENDIF
                IF oError:Arg != NULL .AND. oError:Arg:EndsWith("operand")
                    RETURN 107  // Operator/operand type mismatch
                ENDIF
                IF oError:InnerException IS ArgumentNullException .AND. oError:Arg == "oObject"
                    RETURN 1924 // is not an object
                ENDIF
                RETURN 11       // Function argument value, type, or count is invalid
            CASE EG_BOUND
                RETURN 1234     // Subscript is outside defined range
            CASE EG_ZERODIV
                RETURN 1307     // Cannot divide by 0
            CASE EG_DATATYPE
            CASE EG_WRONGCLASS
                RETURN 9        // Data type mismatch
            CASE EG_NULLVAR
                RETURN 1924     // is not an object
            CASE EG_NOTABLE
                RETURN 52       // No table is open in the current work area
            CASE EG_READONLY
                RETURN 111      // Cannot update the cursor, since it is read-only
            CASE EG_SHARED
                RETURN 3        // File is in use
            CASE EG_UNLOCKED
                RETURN 130      // Record is not locked
            CASE EG_LOCK
                RETURN 109      // Record is in use by another user
            CASE EG_SYNTAX
                RETURN 10       // Syntax error
            END SWITCH
            RETURN UserDefined

        // The arguments are the object and/or the name. FoxPro returns the name in upper case.
        PRIVATE STATIC METHOD LastName(oError AS XSharp.Error) AS STRING
            VAR cName := ""
            IF oError:Args != NULL
                FOREACH VAR oArg IN oError:Args
                    IF oArg IS STRING VAR cArg
                        cName := cArg
                    ELSEIF oArg IS USUAL VAR uArg .AND. IsString(uArg)
                        cName := (STRING) uArg
                    ENDIF
                NEXT
            ENDIF
            RETURN cName:ToUpper()

        // Is this a value (number, string, logic, date) and not an object?
        PRIVATE STATIC METHOD IsValue(oArg AS OBJECT) AS LOGIC
            IF oArg IS USUAL VAR uArg
                RETURN ! IsObject(uArg)
            ENDIF
            RETURN oArg IS STRING .OR. oArg IS System.ValueType

        STATIC METHOD FindFrame(oTrace AS StackTrace) AS StackFrame
            LOCAL oFound := NULL AS StackFrame
            FOR VAR i := 0 TO oTrace:FrameCount - 1
                VAR oFrame := oTrace:GetFrame(i)
                IF IsUserFrame(oFrame)
                    oFound := oFrame
                    EXIT
                ENDIF
            NEXT
            RETURN oFound

        PRIVATE STATIC METHOD UserFrames(oTrace AS StackTrace) AS LONG
            VAR nCount := 0
            FOR VAR i := 0 TO oTrace:FrameCount - 1
                IF IsUserFrame(oTrace:GetFrame(i))
                    nCount += 1
                ENDIF
            NEXT
            RETURN nCount

        // not a function of the X# runtime or the .NET framework
        PRIVATE STATIC METHOD IsUserFrame(oFrame AS StackFrame) AS LOGIC
            VAR oType := oFrame:GetMethod()?:DeclaringType
            IF oType == NULL
                RETURN FALSE
            ENDIF
            VAR cName := oType:Assembly:GetName():Name
            RETURN ! (cName == "mscorlib" .OR. cName:StartsWith("System.") .OR. ;
                cName == "XSharp.Core" .OR. cName == "XSharp.RT" .OR. cName == "XSharp.VFP" .OR. cName == "XSharp.VFP.UI" .OR. ;
                String.Equals(cName, "XSharp.Rdd", StringComparison.OrdinalIgnoreCase) .OR. cName == "XSharp.Data" .OR. cName == "XSharp.MacroCompiler")
    END CLASS
END NAMESPACE

/// <summary>Used by the compiler for CATCH TO oErr: the FoxPro Exception object for a .NET exception.</summary>
/// <exclude/>
FUNCTION __VfpException(ex AS System.Exception) AS XSharp.VFP.Exceptions.Exception
    IF ex IS XSharp.VFP.Exceptions.Exception VAR oErr
        RETURN oErr
    ENDIF
    RETURN XSharp.VFP.Exceptions.Exception{ex}

/// <summary>
/// Used by the compiler for CATCH TO oErr WHEN lExpression. The first argument stores the exception in oErr,
/// before the second argument, which can use oErr, is evaluated.
/// </summary>
/// <exclude/>
FUNCTION __VfpCatchWhen(uAssigned AS USUAL, lWhen AS LOGIC) AS LOGIC
    RETURN lWhen
