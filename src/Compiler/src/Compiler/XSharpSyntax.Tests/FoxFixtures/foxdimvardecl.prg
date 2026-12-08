* Array declarations: DIMENSION/DECLARE, PUBLIC [ARRAY], LOCAL ARRAY, DIMENSION of an expression and of a macro name
FUNCTION Arrays
	DIMENSION a(10), b[3, 4] AS Integer
	DECLARE c(5)
	PUBLIC ARRAY d(10)
	LOCAL ARRAY e(2, 3)
	DIMENSION This.aItems(10)
	DIMENSION &cArrayName(4)
	RETURN a
