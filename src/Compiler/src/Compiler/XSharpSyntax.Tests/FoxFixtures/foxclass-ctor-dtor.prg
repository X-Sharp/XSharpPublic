* FoxPro class members: CONSTRUCTOR and DESTRUCTOR
DEFINE CLASS Life AS Custom
	nValue = 0

	CONSTRUCTOR(a)
		This.nValue = a
	END CONSTRUCTOR

	DESTRUCTOR
		This.nValue = 0
	END DESTRUCTOR
ENDDEFINE

DEFINE CLASS LifeShort AS Custom
	CONSTRUCTOR()
		This.nValue = 1
	DESTRUCTOR()
		This.nValue = 2
ENDDEFINE
