// dialect: Core
// OI-130 S1: a file wrapped whole in an active #ifndef region; the Q42 lone accessor END inside it is Q42, not if-region.
#ifndef OI130_UNDEFINED
CLASS Wrapped
    PRIVATE _n AS INT

    PROPERTY Count AS INT
        GET
            IF _n > 0
                RETURN _n
            ENDIF
            RETURN 0
        END
    END

    METHOD Reset() AS VOID
        LOCAL nOld AS INT
        nOld := _n
        _n := 0
        RETURN
END CLASS
#endif
