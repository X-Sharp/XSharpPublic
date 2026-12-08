* FOR EACH loops
FUNCTION Loops
	FOR EACH oItem IN oColl
		x = oItem
	ENDFOR
	FOR EACH oTyped AS Custom IN oColl
		x = oTyped
	NEXT
	FOR EACH m.item IN oColl
		x = m.item
	ENDFOR
	RETURN
