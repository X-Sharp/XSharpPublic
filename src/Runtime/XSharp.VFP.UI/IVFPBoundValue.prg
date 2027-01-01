//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

BEGIN NAMESPACE XSharp.VFP.UI

	/// <summary>
	/// A control with a <c>Value</c> of the type USUAL. Windows Forms can't bind such a property,
	/// so these controls create the binding themselves.
	/// </summary>
	INTERNAL INTERFACE IVFPBoundValue
		METHOD CreateBinding( oSource AS OBJECT, cField AS STRING ) AS System.Windows.Forms.Binding
	END INTERFACE

END NAMESPACE
