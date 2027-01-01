USING System
USING XSharp
USING XSharp.VFP

FUNCTION BufferingExamples() AS VOID
    VAR previousMultiLocks := RuntimeState.GetValue<LOGIC>(Set.MultiLocks)
    // Work on a private copy so the other reports keep their original stock.
    SELECT prodid, stock FROM products WHERE prodid = 1 INTO CURSOR inventory READWRITE
    TRY
        SET MULTILOCKS ON
        Require(CursorSetProp("Buffering", 5, "inventory"), "optimistic table buffering")
        UPDATE inventory SET stock = stock + 10 WHERE prodid = 1
        INSERT INTO inventory VALUES (2, 20)
        VAR temporaryRecNo := RecNo("inventory")
        Require(temporaryRecNo == -1, "pending append")
        Console.WriteLine("Pending product has RECNO() = {0}", temporaryRecNo)

        // Start from the buffered rows so the new product appears with no stored stock.
        SELECT p.prodid, s.stock AS stored, p.stock AS pending ;
            FROM inventory p WITH (BUFFERING = .T.) ;
            LEFT JOIN inventory s WITH (BUFFERING = .F.) ON p.prodid = s.prodid ;
            ORDER BY p.prodid INTO CURSOR stockview
        ShowRows("Stock before TABLEUPDATE()")
        Require(RecCount() == 2 .AND. (INT)FIELD->stored == 1 .AND. (INT)FIELD->pending == 11, "pending delivery")
        SKIP
        Require(IsNull(FIELD->stored) .AND. (INT)FIELD->pending == 20, "private append")

        Require(TableUpdate(1, FALSE, "inventory"), "save both changes")
        SELECT prodid, stock FROM inventory WITH (BUFFERING = .F.) ORDER BY prodid INTO CURSOR stockview
        ShowRows("Stored stock after TABLEUPDATE()")
        Require(RecCount() == 2 .AND. (INT)FIELD->stock == 11, "saved delivery")
        SKIP
        Require((INT)FIELD->stock == 20, "saved append")

        UPDATE inventory SET stock = 0 WHERE prodid = 1
        DbSelectArea("inventory")
        DbGoTop()
        Require((INT)FIELD->stock == 0, "proposed correction")
        ShowRows("Proposed stock correction")
        Require(TableRevert(TRUE, "inventory") == 1, "discard the correction")
        Require((INT)FIELD->stock == 11, "restored stock")
        ShowRows("Stock after TABLEREVERT()")
    FINALLY
        IF Used("stockview")
            USE IN stockview
        ENDIF
        USE IN inventory
        RuntimeState.SetValue(Set.MultiLocks, previousMultiLocks)
    END TRY
    RETURN
