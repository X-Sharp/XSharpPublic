// dialect: Core
// W5 Task 3: conditional access (?: ?. ?[), GLOBAL:: and alias:: in expressions, ::Name, late members, generic method names, alias forms
USING System.Collections.Generic

FUNCTION Conditional(a AS OBJECT, o AS Foo) AS VOID
    LOCAL b := a?:ToString() AS STRING
    VAR n := o?:Items?:Count
    VAR first := o?:Items[1]
    ? o?:Name
    Use(GetEntryAssembly()?:Location, (o?:Items?:Count DEFAULT 0))
    o?:Items?:Clear()
    RETURN

FUNCTION Globals() AS VOID
    GLOBAL::System.Console.WriteLine()
    VAR s := GLOBAL::System.String.Empty
    VAR l := GLOBAL::System.Collections.Generic.List<INT>{}
    LOCAL o := (GLOBAL::System.Object) s AS OBJECT
    RETURN

FUNCTION Late(o AS OBJECT, cName AS STRING) AS USUAL
    LOCAL x := o:&cName AS USUAL
    o:&cName := 1
    x := o.&cName
    x := o:&(cName)
    RETURN x

FUNCTION Generics(o AS Foo) AS VOID
    VAR s := o:Items:OfType<STRING>()
    VAR t := GenericTest<INT>()
    IF o:Count < 1 .AND. 2 > o:Count
        ? o:Count < 1
    ENDIF
    RETURN

FUNCTION Aliases(nArea AS INT, fld AS STRING) AS VOID
    LOCAL x := (nArea)->Name AS USUAL
    x := (nArea)->(Eof())
    x := CUSTOMER->&fld
    x := _FIELD->Name
    RETURN

CLASS Foo
    PRIVATE _f AS OBJECT
    PROPERTY Items AS List<STRING> AUTO
    PROPERTY Name AS STRING GET _f?:ToString()
    PROPERTY Count AS INT GET Items?:Count DEFAULT 0

    METHOD Members(cName AS STRING) AS VOID
        LOCAL c := ::Count AS INT
        ::_f := NULL
        WITH SELF
            ? .&cName
        END WITH
        RETURN
END CLASS
