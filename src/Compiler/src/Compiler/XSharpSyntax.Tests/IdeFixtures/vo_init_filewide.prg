// dialect: VO
MEMVAR myArg
MEMVAR a, b
FIELD f1, f2 IN Customer
FIELD f3
PUBLIC gnew1
PUBLIC arr[3], b2 := 1

FUNCTION Start() AS VOID
    RETURN

PROCEDURE InitA() _INIT1
    RETURN
PROC InitB _INIT3
    RETURN
STATIC PROCEDURE InitC() _INIT3
    RETURN
INTERNAL PROCEDURE InitD() AS VOID _INIT3
    RETURN
PROCEDURE InitE AS VOID INIT3
    RETURN
procedure initf init2
    RETURN
PROCEDURE ExitG() EXIT
    RETURN
FUNCTION InitH() AS INT INIT1
    RETURN 1

init procedure Input()
    LOCAL n := 1 AS INT
    return
exit procedure Output()
    LOCAL m := 2 AS INT
    return
STATIC init procedure p()
    return

DEFINE D1 := 1
MEMVAR afterDefine
PUBLIC afterDefine2
FIELD afterDefine3 IN Orders

CLASS VoC
EXPORT x AS INT
PUBLIC y
MEMVAR inClass
FIELD fInClass
EXPORT z AS INT

METHOD M() CLASS VoC
    RETURN

init procedure LastInit()
    return
