
PUBLIC CONSTRUCTOR( InitParamsList PARAMS USUAL[] )
	SUPER( InitParamsList )

/// <summary>
/// Default values of the properties. Called by the base class constructor (XSharp.VFP.Empty), before Init().
/// </summary>
PROTECTED OVERRIDE METHOD _InitProperties() AS VOID
	SUPER:_InitProperties()

	<@formProps@>

	<@userdefProps@>

	<@EventHandlers@>
