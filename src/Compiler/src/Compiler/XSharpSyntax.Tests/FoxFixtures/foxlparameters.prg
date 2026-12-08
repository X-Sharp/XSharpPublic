* LPARAMETERS: plain, typed and with a class library
FUNCTION WithLParams
	LPARAMETERS a, b AS String, c AS Custom OF mylib
	RETURN a

PROCEDURE OneParam
	LPARAMETERS only
	RETURN
