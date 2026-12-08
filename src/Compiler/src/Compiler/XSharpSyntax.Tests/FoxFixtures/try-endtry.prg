* TRY ... ENDTRY and END TRY (ENDTRY is a keyword in FoxPro)
FUNCTION TryForms
	TRY
		x = 1
	CATCH TO oErr
		x = oErr.Message
	FINALLY
		x = 2
	ENDTRY
	TRY
		x = 3
	END TRY
	RETURN x
