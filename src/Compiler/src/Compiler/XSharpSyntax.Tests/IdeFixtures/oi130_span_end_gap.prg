// dialect: VO
// OI-130 Q85: XsParser's range of an entity runs to the last end of statement in front of the next entity; a ';' in a
// directive's text (#region a; b) is one, so the directive lines behind the last code line are inside the range. Q86:
// DECLARE METHOD/ACCESS lines make no entity, so they stay in the range of the field in front of them.
CLASS Gaps
    PROTECT _nCount AS INT
    PROTECT _oOwner AS USUAL
    DECLARE METHOD Refresh
    DECLARE ACCESS Owner

    #region First group
    METHOD First() AS VOID
        _nCount := 1
        RETURN
    #endregion

    #region Second group; the helpers
    // a comment between the groups
    // and another one
    METHOD Second() AS VOID
        _nCount := 2
        RETURN
    #endregion
END CLASS
