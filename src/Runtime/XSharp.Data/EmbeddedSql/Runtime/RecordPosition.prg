//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL STRUCTURE SqlRecordPosition
    INTERNAL Rdd AS IRdd
    PRIVATE _record AS LONG
    PRIVATE _bof AS LOGIC
    PRIVATE _eof AS LOGIC

    INTERNAL CONSTRUCTOR(source AS IRdd)
        SELF:Rdd := source
        SELF:_record := (LONG)source:RecNo
        SELF:_bof := source:BoF
        SELF:_eof := source:EoF
        RETURN

    INTERNAL METHOD RestoreIfChanged() AS VOID
        IF SELF:Rdd:RecNo != SELF:_record .OR. SELF:Rdd:BoF != SELF:_bof .OR. SELF:Rdd:EoF != SELF:_eof
            SELF:Restore()
        ENDIF
        RETURN

    INTERNAL METHOD Restore() AS VOID
        SqlWorkarea.RestoreRecordPosition(SELF:Rdd, SELF:_record, SELF:_bof, SELF:_eof)
        RETURN
END STRUCTURE

// Reading RecNo can force a pending relation and fail after the work area changed.
INTERNAL STRUCTURE SqlSubqueryPosition
    PRIVATE _area AS SqlWorkAreaScope
    PRIVATE _saved AS SqlRecordPosition
    PRIVATE _found AS LOGIC

    INTERNAL STATIC METHOD TryEnter(table AS STRING, position OUT SqlSubqueryPosition, rdd OUT IRdd) AS LOGIC
        position := SqlSubqueryPosition{}
        IF !SqlWorkAreaScope.TryEnter(table, OUT position:_area, OUT rdd)
            RETURN FALSE
        ENDIF
        TRY
            position:_saved := SqlRecordPosition{rdd}
            position:_found := rdd:Found
        CATCH
            position:_area:Restore()
            THROW
        END TRY
        RETURN TRUE

    INTERNAL METHOD Restore() AS VOID
        TRY
            SELF:_saved:Restore()
        FINALLY
            SELF:_area:Restore()
        END TRY
        SELF:_saved:Rdd:Found := SELF:_found
        RETURN
END STRUCTURE

END NAMESPACE
