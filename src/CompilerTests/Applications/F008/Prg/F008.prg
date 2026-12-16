// F008. FoxPro: a property or field that holds an indexed object (collection, dictionary, array) is
// indexed with parentheses, like an array: oForm.Pages(2), _SCREEN.Forms(1), oColl("key").
// The member can never be called, so x.Prop(i) means x.Prop[i] (needs /fox2, like laX(i)).
USING System.Collections.Generic

// a VFP style collection: 1-based, also indexed by key
CLASS FoxStyleCollection
    PROTECTED _items := List<STRING>{} AS List<STRING>
    METHOD Add(cItem AS STRING) AS VOID
        _items:Add(cItem)
    PROPERTY Count AS INT GET _items:Count
    PROPERTY SELF[nIndex AS INT] AS STRING
        GET
            RETURN _items[nIndex - 1]
        END GET
        SET
            _items[nIndex - 1] := value
        END SET
    END PROPERTY
    PROPERTY SELF[cKey AS STRING] AS STRING GET _items:Find({c => c == cKey})
END CLASS

CLASS Grid
    PROPERTY Columns AS FoxStyleCollection AUTO
    CONSTRUCTOR()
        Columns := FoxStyleCollection{}
        Columns:Add("Name")
        Columns:Add("City")
    END CONSTRUCTOR
END CLASS

CLASS Holder
    PROPERTY Items AS List<STRING> AUTO
    PROPERTY Map AS Dictionary<STRING, INT> AUTO
    PROPERTY Grid1 AS Grid AUTO
    EXPORT Matrix AS INT[,]
    CONSTRUCTOR()
        Items := List<STRING>{}{"zero", "one", "two"}
        Map := Dictionary<STRING, INT>{}
        Map["a"] := 1
        Grid1 := Grid{}
        Matrix := INT[,]{2, 2}
        Matrix[1, 2] := 12
    END CONSTRUCTOR
    METHOD GetItem(n AS INT) AS STRING
        RETURN Items[n]
END CLASS

FUNCTION Start() AS VOID
    LOCAL o AS Holder
    LOCAL c := ""
    LOCAL i AS INT
    o = Holder{}
    // property of a .NET list / dictionary: same element as with []
    xAssert( o.Items(1) == "one" )
    xAssert( o.Items(1) == o.Items[1] )
    xAssert( o:Items(2) == "two" )
    xAssert( o.Map("a") == 1 )
    // assignment
    o.Items(2) = "TWO"
    xAssert( o.Items[2] == "TWO" )
    // a VFP style collection behind two properties, by number and by key
    xAssert( o.Grid1.Columns(1) == "Name" )
    xAssert( o.Grid1.Columns(2) == "City" )
    xAssert( o.Grid1.Columns("City") == "City" )
    o.Grid1.Columns(1) = "Customer"
    xAssert( o.Grid1.Columns[1] == "Customer" )
    xAssert( o.Grid1.Columns.Count == 2 )
    // a field holding a .NET array with two dimensions
    xAssert( o.Matrix(1, 2) == o.Matrix[1, 2] )
    o.Matrix(2, 1) = 21
    xAssert( o.Matrix[2, 1] == 21 )
    // in an expression and in a FOR loop
    FOR i = 1 TO o.Grid1.Columns.Count
        c = c + o.Grid1.Columns(i) + ";"
    NEXT
    xAssert( c == "Customer;City;" )
    // a real method is still called
    xAssert( o.GetItem(0) == "zero" )
    RETURN

PROC xAssert(l AS LOGIC)  AS VOID
    IF .NOT. l
        THROW Exception{"Incorrect result in line " + System.Diagnostics.StackTrace{TRUE}:GetFrame(1):GetFileLineNumber():ToString()}
    ENDIF
    ? "Assertion passed"
RETURN
