// VFPDll.prg
//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// !!! WARNING !!!
// This file is copied as-is in the destination project

USING System
USING System.Runtime.InteropServices
USING XSharp

BEGIN NAMESPACE XSharp.VFP.UI

    /// <summary>
    /// Conversions used by the DLL function wrappers that VFPXPorter generates for the VFP
    /// <c>DECLARE ... IN</c> statements (see &lt;Project&gt;.DllDeclarations.prg).<br/>
    /// VFP converts the arguments to the declared types and passes strings as their bytes
    /// (binary buffers, GUIDs, structures...): these helpers do the same.
    /// </summary>
    STATIC CLASS __VFPDll

        /// <summary>INTEGER / LONG argument. .F., NULL or a missing argument give 0; larger values wrap as in VFP.</summary>
        STATIC METHOD ToInt( u AS USUAL ) AS LONG
            IF IsNumeric( u )
                RETURN (LONG) (INT64) (REAL8) u
            ELSEIF IsLogic( u )
                RETURN IIF( (LOGIC) u, 1, 0 )
            ENDIF
            RETURN 0

        /// <summary>SHORT argument.</summary>
        STATIC METHOD ToShort( u AS USUAL ) AS SHORT
            RETURN (SHORT) ToInt( u )

        /// <summary>SINGLE argument.</summary>
        STATIC METHOD ToSingle( u AS USUAL ) AS REAL4
            RETURN IIF( IsNumeric( u ), (REAL4) (REAL8) u, 0 )

        /// <summary>DOUBLE argument.</summary>
        STATIC METHOD ToDouble( u AS USUAL ) AS REAL8
            RETURN IIF( IsNumeric( u ), (REAL8) u, 0 )

        /// <summary>OBJECT argument.</summary>
        STATIC METHOD ToObject( u AS USUAL ) AS OBJECT
            RETURN IIF( IsObject( u ), (OBJECT) u, NULL )

        /// <summary>
        /// STRING argument: the bytes of the string (Windows code page) followed by a zero byte.
        /// A non-string argument (0, .NULL.) gives a NULL pointer.
        /// </summary>
        STATIC METHOD ToBytes( u AS USUAL ) AS BYTE[]
            IF ! IsString( u )
                RETURN NULL
            ENDIF
            VAR cText := (STRING) u
            VAR bytes := BYTE[]{ cText:Length + 1 }
            RuntimeState.WinEncoding:GetBytes( cText, 0, cText:Length, bytes, 0 )
            RETURN bytes

        /// <summary>
        /// STRING @ argument after the call: the buffer, with the same length as the string that was passed
        /// (VFP returns the whole buffer).
        /// </summary>
        STATIC METHOD FromBytes( bytes AS BYTE[], original AS USUAL ) AS USUAL
            IF bytes == NULL
                RETURN original
            ENDIF
            VAR length := Math.Min( bytes:Length - 1, IIF( IsString( original ), ((STRING) original):Length, bytes:Length - 1 ) )
            RETURN RuntimeState.WinEncoding:GetString( bytes, 0, length )

        /// <summary>STRING result: the zero-terminated text at the returned address.</summary>
        STATIC METHOD PtrToString( p AS IntPtr ) AS STRING
            IF p == IntPtr.Zero
                RETURN ""
            ENDIF
            RETURN Marshal.PtrToStringAnsi( p )

    END CLASS

END NAMESPACE
