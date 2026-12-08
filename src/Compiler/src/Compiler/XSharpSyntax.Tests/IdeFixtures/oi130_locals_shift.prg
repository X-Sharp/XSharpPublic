// dialect: Core
// OI-130 S2 and Q53: the line behind an ELSEIF line reaches only ParseStatement in XsParser's locals pass (no block, no
// modifiers), so the TRY there is not pushed and its CATCH declares no local, and a STATIC LOCAL there is no declaration.
// The later oError locals shift by one occurrence.
FUNCTION Shift(n AS INT) AS INT
    TRY
        n := n + 1
    CATCH oError AS Exception
        n := 0
    END TRY
    IF n > 1
        n := 2
    ELSEIF n > 0
        TRY
            n := 3
        CATCH oError AS Exception
            n := 0
        END TRY
    ENDIF
    TRY
        n := n * 2
    CATCH oError AS Exception
        n := -1
    END TRY
    IF n > 5
        n := 5
    ELSEIF n > 4
        STATIC LOCAL nCount AS INT
        nCount += 1
    ENDIF
    RETURN n
