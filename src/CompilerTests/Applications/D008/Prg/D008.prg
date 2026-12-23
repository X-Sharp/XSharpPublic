// D008 - ... in the parameter list of a property or indexer
// Core dialect
// Must report errors on the lines marked below, in the same way as for a method.
// The compiler reported an internal compiler error (XS9999, NullReferenceException) instead.

FUNCTION Start( ) AS VOID
    System.Console.WriteLine("Must report error")
RETURN

CLASS TestClass
    METHOD NotLast(a AS INT, ..., b AS INT) AS INT                  // error XS0257
    RETURN 1

    PROPERTY NotLast2[a AS INT, ..., b AS INT] AS INT GET 1         // error XS0257

    PROPERTY SELF[a AS INT, ..., b AS INT] AS INT GET 1             // error XS0257

    PROPERTY NotLast3(a, ..., b)                                    // error XS0257
        GET
            RETURN 1
        END GET
    END PROPERTY
END CLASS
