// dialect: Core
USING System

BEGIN NAMESPACE Fixture.Events

    INTERFACE INotify
        EVENT Changed AS EventHandler
    END INTERFACE

    DELEGATE ValueHandler(sender AS OBJECT, n AS INT) AS VOID

    CLASS TestClass IMPLEMENTS INotify
        PRIVATE _e AS EventHandler
        PRIVATE _v AS ValueHandler
        PRIVATE _n AS INT

        EVENT Simple AS EventHandler
        PUBLIC EVENT Wide AS EventHandler ADD _e += value REMOVE _e -= value
        EVENT Lists AS EventHandler ADD Log(), _e := (EventHandler) value REMOVE

        EVENT Multi AS ValueHandler
            ADD
                LOCAL old := _v AS ValueHandler
                _v += value
            END ADD
            REMOVE
                _v -= value
            END REMOVE
        END EVENT

        EVENT Arrows AS EventHandler
            ADD => _e += value
            REMOVE => _e -= value
        END EVENT

        EVENT INotify.Changed AS EventHandler
            ADD
                _e += value
            END ADD
            REMOVE
                _e -= value
            END REMOVE
        END EVENT

        EVENT LoneEnd AS EventHandler
            ADD
                _e += value
            END
            REMOVE => _e -= value
        END

        [Obsolete] EVENT Attributed AS EventHandler

        STATIC OPERATOR +(a AS TestClass, b AS TestClass) AS TestClass
            LOCAL r := TestClass{} AS TestClass
            r:_n := a:_n + b:_n
            RETURN r
        END OPERATOR

        STATIC OPERATOR >>(a AS TestClass, n AS INT) AS TestClass
            IF n > 0
                RETURN a
            ENDIF
            RETURN a
        END OPERATOR

        STATIC OPERATOR <<(a AS TestClass, n AS INT) AS TestClass => a

        STATIC OPERATOR >(a AS TestClass, b AS TestClass) AS LOGIC
            RETURN a:_n > b:_n

        STATIC OPERATOR <(a AS TestClass, b AS TestClass) AS LOGIC => a:_n < b:_n

        STATIC OPERATOR IMPLICIT(a AS TestClass) AS INT
            LOCAL n := a:_n AS INT
            RETURN n
        END OPERATOR

        STATIC OPERATOR EXPLICIT(n AS INT) AS TestClass => TestClass{}

        STATIC OPERATOR -(a AS TestClass) AS TestClass => a

        DESTRUCTOR()
            LOCAL done := TRUE AS LOGIC
            _e := NULL
        END DESTRUCTOR

        METHOD Log() AS VOID
            RETURN
    END CLASS

    CLASS Arrow
        DESTRUCTOR() => Close()
        METHOD Close() AS VOID
            RETURN
    END CLASS

    CLASS VoStyle
        PRIVATE _e AS EventHandler
        EVENT Changed AS EventHandler
            ADD
                _e += value
            REMOVE
                _e -= value
        METHOD M() AS VOID
            RETURN
        DESTRUCTOR
            M()
        EVENT Last AS EventHandler
    END CLASS

    CLASS Foo
    END CLASS

END NAMESPACE

DESTRUCTOR CLASS Foo
    RETURN
