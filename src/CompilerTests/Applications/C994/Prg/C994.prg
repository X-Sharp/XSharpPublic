// 994. FoxPro: M.<parameter> must find the parameter of a Clipper calling convention method or function,
// also when the parameter is only accessed with the M. prefix.
// Since the change "Only generate local variables for Clipper calling convention when any of the parameters is used"
// M.Name was not registered as a parameter access, so no local was generated and M.Name was looked up as a memvar
// (VarType() returned "U", reading it threw "Variable does not exist").

#pragma options("allowdot", enable)
#pragma options("lb", enable)
#pragma options("memvar", enable)
#pragma options("undeclared", enable)
#pragma options("vo15", enable)
#pragma options("allowoldstyleassignments", enable)

CLASS TestMDot
    METHOD LParamOnlyMDot()
        LPARAMETERS lcString AS USUAL
        RETURN VarType( m.lcString )

    METHOD LParamUntypedOnlyMDot()
        LPARAMETERS tvParam1, tvParam2
        RETURN VarType( m.tvParam1 ) + VarType( m.tvParam2 )

    METHOD LParamValueOnlyMDot()
        LPARAMETERS lcString AS USUAL
        RETURN m.lcString + "!"

    METHOD DeclaredParamOnlyMDot( lcString )
        RETURN VarType( m.lcString )

    METHOD AssignOnlyMDot()
        LPARAMETERS lnValue
        m.lnValue = m.lnValue + 1
        RETURN m.lnValue
END CLASS

FUNCTION FuncParamOnlyMDot( tnValue )
    RETURN VarType( m.tnValue )

FUNCTION Start() AS VOID
    LOCAL o := TestMDot{} AS TestMDot
    xAssert( o:LParamOnlyMDot( "x" ) == "C" )
    xAssert( o:LParamUntypedOnlyMDot( 1, "y" ) == "NC" )
    xAssert( o:LParamValueOnlyMDot( "x" ) == "x!" )
    xAssert( o:DeclaredParamOnlyMDot( "x" ) == "C" )
    xAssert( o:AssignOnlyMDot( 41 ) == 42 )
    xAssert( FuncParamOnlyMDot( 5 ) == "N" )
    // late bound call
    LOCAL u := o AS USUAL
    xAssert( u:LParamOnlyMDot( "late" ) == "C" )

PROC xAssert( l AS LOGIC ) AS VOID
    IF .NOT. l
        THROW Exception{ "Incorrect result in line " + System.Diagnostics.StackTrace{ TRUE }:GetFrame( 1 ):GetFileLineNumber():ToString() }
    ENDIF
    ? "Assertion passed"
