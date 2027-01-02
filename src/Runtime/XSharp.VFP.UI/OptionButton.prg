// OptionButton.prg
//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.

USING System
USING System.Collections.Generic
USING System.Text
USING System.Windows.Forms
USING System.ComponentModel
USING System.Drawing

BEGIN NAMESPACE XSharp.VFP.UI
	/// <summary>
	/// VFP-compatible radio button control that wraps <see cref="System.Windows.Forms.RadioButton"/>.<br/>
	/// Exposes <see cref="Value"/> (<c>.T.</c>/<c>.F.</c> mapped to <c>Checked</c>),
	/// fires <c>vfpInteractiveChange</c> on <c>CheckedChanged</c>, and dispatches
	/// <c>vfpKeyPress</c> via the overridden <c>OnKeyPress</c> (WinForms <c>RadioButton</c>
	/// does not raise <c>KeyPress</c> automatically). Typically hosted inside an
	/// <see cref="OptionGroup"/> which manages mutual exclusion and the group <c>Value</c>.
	/// </summary>
	PARTIAL CLASS OptionButton INHERIT System.Windows.Forms.RadioButton
		// Common properties that all VFP Objects support
		#include "Headers/VFPObject.xh"

		#include "VFPProperties.xh"
		#include "VFPPropertiesDynamic.xh"

		#include "ControlProperties.xh"

		#include "FontProperties.xh"

		#include "ControlSource.xh"

		#include "Headers/VFPButtonImage.xh"

		/// <summary>
		/// <c>.T.</c> when this button is selected, <c>.F.</c> otherwise. Maps directly to <see cref="System.Windows.Forms.RadioButton.Checked"/>.
		/// </summary>
		PROPERTY Value AS LOGIC
			GET ; RETURN SELF:Checked ; END GET
			SET ; SELF:Checked := VALUE ; END SET
		END PROPERTY

		// WinForms RadioButton does not raise KeyPress automatically.
		// Override so vfpKeyPress subscribers fire correctly.
		PROTECTED OVERRIDE METHOD OnKeyPress(e AS System.Windows.Forms.KeyPressEventArgs) AS VOID
			SELF:OnVFPKeyPress(SELF, e)
			SUPER:OnKeyPress(e)

		// Windows Forms clicks (and selects) a radio button when it gets the focus. VFP does not: showing a form,
		// or SetFocus(), must not change the value and the field that is bound to it.
		// The arrow keys still select the next button of the group.
		PRIVATE _isEntering AS LOGIC

		[System.Runtime.InteropServices.DllImport("user32.dll")];
		PRIVATE STATIC EXTERN METHOD GetKeyState( nVirtKey AS INT ) AS SHORT

		PRIVATE STATIC METHOD _IsArrowKeyDown() AS LOGIC
			// VK_LEFT, VK_UP, VK_RIGHT, VK_DOWN
			FOR VAR nKey := 0x25 TO 0x28
				IF GetKeyState( nKey ) < 0
					RETURN TRUE
				ENDIF
			NEXT
			RETURN FALSE

		PROTECTED OVERRIDE METHOD OnEnter( e AS System.EventArgs ) AS VOID
			SELF:_isEntering := ! _IsArrowKeyDown()
			TRY
				SUPER:OnEnter( e )
			FINALLY
				SELF:_isEntering := FALSE
			END TRY

		PROTECTED OVERRIDE METHOD OnClick( e AS System.EventArgs ) AS VOID
			IF ! SELF:_isEntering
				SUPER:OnClick( e )
			ENDIF

		// ── InteractiveChange ────────────────────────────────────────────────

		PROTECTED METHOD OnCheckedChanged(e AS System.EventArgs) AS VOID
			SUPER:OnCheckedChanged(e)
			SELF:_ApplyPicture()
			SELF:OnVFPInteractiveChange(SELF, e)
		END METHOD

		CONSTRUCTOR() STRICT
			SUPER()
			SELF:Size := Size{10, 16}

	END CLASS

END NAMESPACE
