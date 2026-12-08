// dialect: Core
USING System
USING System.Collections.Generic

BEGIN NAMESPACE Fixture.Types

    INTERFACE IShape INHERIT IDisposable, ICloneable
        METHOD Area() AS REAL8
        PROPERTY Name AS STRING GET
    END INTERFACE

    PUBLIC INTERFACE IConverter<IN TIn, OUT TOut>
        METHOD Convert(input AS TIn) AS TOut
    END INTERFACE

    CLASS Shape INHERIT Object IMPLEMENTS IShape, IComparable<Shape>
        EXPORT Width AS REAL8
        METHOD Area() AS REAL8
            RETURN Width
    END CLASS

    PUBLIC CLASS Repository<T, U> WHERE T IS CLASS, NEW() WHERE U IS IDisposable
        METHOD Find(key AS U) AS T
            RETURN NULL
    END CLASS

    CLASS Geometry.Shapes.Circle INHERIT Shape
        EXPORT Radius AS REAL8
    END CLASS

    CLASS Point(X AS INT, Y AS INT)
    END CLASS

    STRUCTURE Pair IMPLEMENTS IEquatable<Pair>
        EXPORT A AS INT
        METHOD Equals(other AS Pair) AS LOGIC
            RETURN TRUE
    END STRUCTURE

    RECORD CLASS Person(Name AS STRING)
    END RECORD

    RECORD Money(Amount AS DECIMAL)
    END RECORD

    RECORD STRUCTURE Coord(Lat AS REAL8, Lon AS REAL8)
    END STRUCTURE

END NAMESPACE

CLASS Top.Level.Thing<T> INHERIT List<T> WHERE T IS STRUCTURE
END CLASS
