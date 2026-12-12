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
        /// STRING argument: the bytes of the string (Windows code page, one byte per character, as VFP stores
        /// strings) or of a binary, followed by two zero bytes, so that a Unicode string made by STRCONV(x,5) is
        /// terminated too. Another argument (0, .NULL.) gives a NULL pointer.
        /// </summary>
        STATIC METHOD ToBytes( u AS USUAL ) AS BYTE[]
            LOCAL data AS BYTE[]
            IF IsString( u )
                data := RuntimeState.WinEncoding:GetBytes( (STRING) u )
            ELSEIF IsBinary( u )
                data := (BYTE[]) (BINARY) u
            ELSE
                RETURN NULL
            ENDIF
            VAR bytes := BYTE[]{ data:Length + 2 }
            Array.Copy( data, bytes, data:Length )
            RETURN bytes

        /// <summary>
        /// STRING @ argument after the call: the buffer, with the same length as the string that was passed
        /// (VFP returns the whole buffer).
        /// </summary>
        STATIC METHOD FromBytes( bytes AS BYTE[], original AS USUAL ) AS USUAL
            IF bytes == NULL
                RETURN original
            ENDIF
            IF IsBinary( original )
                VAR data := BYTE[]{ Math.Min( bytes:Length - 2, ((BYTE[]) (BINARY) original):Length ) }
                Array.Copy( bytes, data, data:Length )
                RETURN (BINARY) data
            ENDIF
            VAR length := Math.Min( bytes:Length - 2, IIF( IsString( original ), RuntimeState.WinEncoding:GetByteCount( (STRING) original ), bytes:Length - 2 ) )
            RETURN RuntimeState.WinEncoding:GetString( bytes, 0, length )

        /// <summary>STRING result: the zero-terminated text at the returned address.</summary>
        STATIC METHOD PtrToString( p AS IntPtr ) AS STRING
            IF p == IntPtr.Zero
                RETURN ""
            ENDIF
            RETURN Marshal.PtrToStringAnsi( p )

    END CLASS

END NAMESPACE
