// D007. Conditional element access x?[i] lost its index arguments and always became x?[],
// which gave XS0022 "Wrong number of indices" for arrays and the wrong overload for indexers.
USING System.Collections.Generic

CLASS D007Holder
    PROPERTY Name   AS STRING AUTO
    PROPERTY Values AS INT[]  AUTO
    PROPERTY Child  AS D007Holder AUTO
END CLASS

FUNCTION Start() AS VOID
    // one-dimensional array
    LOCAL a := <INT>{4, 5} AS INT[]
    LOCAL aNull := NULL AS INT[]
    xAssert( a?[1] == 4 )
    xAssert( a?[2] == 5 )
    xAssert( aNull?[1] == NULL )

    // two-dimensional array
    LOCAL m := INT[,]{2, 2} AS INT[,]
    LOCAL mNull := NULL AS INT[,]
    m[2, 1] := 21
    xAssert( m?[2, 1] == 21 )
    xAssert( mNull?[2, 1] == NULL )

    // indexer on a string and on a generic list
    LOCAL s := "abc" AS STRING
    LOCAL sNull := NULL AS STRING
    xAssert( s?[1] == c'b' )
    xAssert( sNull?[1] == NULL )
    LOCAL l := List<INT>{} AS List<INT>
    LOCAL lNull := NULL AS List<INT>
    l:Add(10)
    l:Add(20)
    xAssert( l?[1] == 20 )
    xAssert( lNull?[0] == NULL )

    // nested o?:Prop?[i]
    LOCAL o := D007Holder{} AS D007Holder
    LOCAL oNull := NULL AS D007Holder
    o:Name   := "xyz"
    o:Values := <INT>{7, 8, 9}
    xAssert( o?:Name?[2] == c'z' )
    xAssert( o?:Values?[3] == 9 )
    xAssert( oNull?:Name?[2] == NULL )
    xAssert( oNull?:Values?[3] == NULL )
    o:Child := D007Holder{}
    xAssert( o?:Child?:Name?[0] == NULL )
    o:Child:Name := "def"
    xAssert( o?:Child?:Name?[0] == c'd' )
RETURN

PROC xAssert( l AS LOGIC ) AS VOID
    IF .NOT. l
        THROW Exception{ "Incorrect result in line " + System.Diagnostics.StackTrace{ TRUE }:GetFrame( 1 ):GetFileLineNumber():ToString() }
    ENDIF
    ? "Assertion passed"
