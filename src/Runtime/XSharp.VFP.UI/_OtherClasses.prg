// _OtherClasses.prg

//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.


USING System
USING System.Collections.Generic
USING System.Text

BEGIN NAMESPACE XSharp.VFP.UI

	/// <summary>
	/// The VFP compatible CursorAdapter class.
	/// </summary>
PARTIAL CLASS CursorAdapter
END CLASS

/// <summary>
/// The VFP compatible Control class: CREATEOBJECT("Control") creates an object of this class.
/// The name is different because of the class System.Windows.Forms.Control.
/// </summary>
CLASS FoxControl INHERIT Container
END CLASS

/// <summary>
/// The VFP compatible Line class.
/// </summary>
PARTIAL CLASS Line
END CLASS
/// <summary>
/// The VFP compatible ProjectHook class.
/// </summary>
PARTIAL CLASS ProjectHook
	/// <summary>
	/// The name of the object. <c>CREATEOBJECT()</c> fills it with the name of the class.
	/// </summary>
	PROPERTY Name AS STRING AUTO := ""
END CLASS

/// <summary>
/// The VFP compatible Session class.
/// </summary>
PARTIAL CLASS Session
	/// <summary>
	/// The name of the object. <c>CREATEOBJECT()</c> fills it with the name of the class.
	/// </summary>
	PROPERTY Name AS STRING AUTO := ""
END CLASS

/// <summary>
/// The VFP compatible ReportListener class.
/// </summary>
PARTIAL CLASS ReportListener
END CLASS
/// <summary>
/// The VFP compatible OLEBoundControl class.
/// </summary>
PARTIAL CLASS OLEBoundControl
END CLASS

/// <summary>
/// The VFP compatible OLEControl class.
/// </summary>
PARTIAL CLASS OLEControl
END CLASS


/// <summary>
/// The VFP compatible Page class.
/// </summary>
PARTIAL CLASS Page
END CLASS
/// <summary>
/// The VFP compatible PageFrame class.
/// </summary>
PARTIAL CLASS PageFrame
END CLASS
/// <summary>
/// The VFP compatible Relation class.
/// </summary>
PARTIAL CLASS Relation
END CLASS
/// <summary>
/// The VFP compatible Separator class.
/// </summary>
PARTIAL CLASS Separator
END CLASS
/// <summary>
/// The VFP compatible Session class.
/// </summary>
PARTIAL CLASS Shape
END CLASS

/// <summary>
/// The VFP compatible Shape class.
/// </summary>
PARTIAL CLASS Shape
END CLASS

/// <summary>
/// The VFP compatible ToolBar class.
/// </summary>
PARTIAL CLASS ToolBar
END CLASS

/// <summary>
/// The VFP compatible XMLAdapter class.
/// </summary>
PARTIAL CLASS XMLAdapter
	/// <summary>
	/// The name of the object. <c>CREATEOBJECT()</c> fills it with the name of the class.
	/// </summary>
	PROPERTY Name AS STRING AUTO := ""
END CLASS

/// <summary>
/// The VFP compatible XMLAdapter class.
/// </summary>
PARTIAL CLASS XMLField
	/// <summary>
	/// The name of the object. <c>CREATEOBJECT()</c> fills it with the name of the class.
	/// </summary>
	PROPERTY Name AS STRING AUTO := ""
END CLASS


/// <summary>
/// The VFP compatible XMLAdapter class.
/// </summary>
PARTIAL CLASS XMLTable
	/// <summary>
	/// The name of the object. <c>CREATEOBJECT()</c> fills it with the name of the class.
	/// </summary>
	PROPERTY Name AS STRING AUTO := ""
END CLASS


END NAMESPACE
