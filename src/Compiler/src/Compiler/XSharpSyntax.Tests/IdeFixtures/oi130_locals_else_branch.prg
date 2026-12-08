// dialect: VO
// OI-130 Q84: SourceWalker.ParseLocals lexes the member's text alone (SourceWalker.prg:106-146); FUNCTION Active's text runs
// over #else ... #endif, whose #ifndef lies before it, so XsParser takes the locals of the excluded branch for it.
#ifndef OI130_UNDEFINED
FUNCTION Active(n AS INT) AS INT
    LOCAL nResult AS INT
    nResult := n * 2
    RETURN nResult
#else
FUNCTION Inactive(c AS STRING) AS STRING
    LOCAL cResult AS STRING
    VAR nLen := SLen(c)
    cResult := Left(c, nLen - 1)
    RETURN cResult
#endif

FUNCTION After() AS INT
    LOCAL nAfter := 1 AS INT
    RETURN nAfter
