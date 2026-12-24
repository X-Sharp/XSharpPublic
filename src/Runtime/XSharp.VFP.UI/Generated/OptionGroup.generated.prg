
// Class OptionGroup  BaseClass   Optiongroup  Class  Optiongroup
BEGIN NAMESPACE XSharp.VFP.UI
	PARTIAL CLASS OptionGroup  IMPLEMENTS IVFPControl, IVFPOwner
#define VFP_CONTROLCOUNT_OVERRIDE
#include "VFPControl.xh"
#define VFP_NAMED_MEMBERS   // __NamedMembers() is in OptionGroup.prg
#include "VFPContainer.xh"
#include "VFPPropertiesDynamic.xh"

		// BorderColor, BackStyle, ControlCount, Resize/Moved, ProgrammaticChange — implemented in OptionGroup.prg
		// SetFocus() provided by ControlProperties.xh in OptionGroup.prg
		PROPERTY FontOutline AS LOGIC AUTO
		PROPERTY FontShadow  AS LOGIC AUTO



	END CLASS
	END NAMESPACE      
