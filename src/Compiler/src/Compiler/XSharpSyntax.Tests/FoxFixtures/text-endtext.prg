* TEXT ... ENDTEXT (the #text rule of the standard header)
FUNCTION Texts
	TEXT TO cOut
		Some free text
		on two lines
	ENDTEXT
	TEXT TO cMore ADDITIVE NOSHOW
		more
	ENDTEXT
	TEXT TO cMerged TEXTMERGE FLAGS 1 PRETEXT 2
		merged <<cOut>> text
	ENDTEXT
	RETURN cOut
