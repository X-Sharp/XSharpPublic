// VFPError.prg
//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// !!! WARNING !!!
// This file is copied as-is in the destination project

USING System
USING XSharp

BEGIN NAMESPACE XSharp.VFP.UI

    /// <summary>
    /// Error raised by the VFP <c>ERROR</c> command (see the <c>ERROR</c> rule in VFPCmd.xh).<br/>
    /// Carries the members of the VFP Exception object, so <c>CATCH TO oErr</c> code can read
    /// <c>oErr.ErrorNo</c>, <c>oErr.Message</c> and <c>oErr.Details</c>.
    /// </summary>
    CLASS VFPErrorException INHERIT XSharp.Error
        /// <summary>VFP error number (1098 for a user-defined message).</summary>
        PROPERTY ErrorNo        AS USUAL AUTO
        /// <summary>Additional information given to ERROR, if any.</summary>
        PROPERTY Details        AS USUAL AUTO
        /// <summary>Free value, as in VFP.</summary>
        PROPERTY UserValue      AS USUAL AUTO
        PROPERTY LineNo         AS USUAL AUTO
        PROPERTY LineContents   AS USUAL AUTO
        PROPERTY Procedure      AS USUAL AUTO
        PROPERTY StackLevel     AS USUAL AUTO

        CONSTRUCTOR( nError AS LONG, cMessage AS STRING, uDetails AS USUAL )
            SUPER( cMessage )
            SELF:ErrorNo     := nError
            SELF:Details     := uDetails
            SELF:Description := cMessage
    END CLASS

    /// <summary>
    /// Implements the VFP <c>ERROR nErrorNumber [, cMessageText]</c> and <c>ERROR cMessageText</c> commands.
    /// </summary>
    STATIC CLASS __VFPError

        /// <summary>
        /// Throws a <see cref="VFPErrorException"/>: a number gives that VFP error, a string gives
        /// error 1098 (user-defined error) with that text as message.
        /// </summary>
        STATIC METHOD Raise( uError AS USUAL, uDetails := NIL AS USUAL ) AS VOID
            IF IsString( uError )
                THROW VFPErrorException{ 1098, (STRING) uError, uDetails }
            ENDIF
            LOCAL nError := (LONG) uError AS LONG
            VAR cMessage := "VFP error " + nError:ToString()
            IF ! IsNil( uDetails )
                cMessage += ": " + AsString( uDetails )
            ENDIF
            THROW VFPErrorException{ nError, cMessage, uDetails }

    END CLASS

END NAMESPACE
