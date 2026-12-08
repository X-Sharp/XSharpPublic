* File-wide PUBLIC variables before the first statement
PUBLIC gOne, gTwo = 5
PUBLIC gThree AS String

FUNCTION UsesGlobals
	RETURN gOne
