// dialect: VO
// OI-136: the primary-constructor member in the VO dialect (untyped and typed parameters)
CLASS VoPoint(X AS INT, Y AS INT)
END CLASS

CLASS VoNamed(cName AS STRING, nAge := 0 AS LONG) INHERIT VoPoint
    EXPORT Note AS STRING
END CLASS

STRUCTURE VoPair(A AS INT, B AS INT)
END STRUCTURE

FUNCTION Start() AS VOID
    LOCAL o := VoPoint{1, 2} AS VoPoint
    RETURN
