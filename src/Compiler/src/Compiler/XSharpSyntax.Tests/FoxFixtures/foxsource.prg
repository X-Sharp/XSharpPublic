* FoxPro main program (foxsource): statements in front of the first entity, compiled as a FUNCTION named after the file
LOCAL nCount
nCount = 0
IF nCount = 0
	? "start"
ENDIF
DO Work WITH nCount
FUNCTION Work(n)
	RETURN n + 1
ENDFUNC
PROCEDURE Done
	? "done"
ENDPROC
