* WITH ... ENDWITH and END WITH (ENDWITH is a keyword in FoxPro)
FUNCTION WithForms(oObj)
	WITH oObj
		.Caption = "x"
	ENDWITH
	WITH oObj
		.Name = "y"
	END WITH
	RETURN oObj
