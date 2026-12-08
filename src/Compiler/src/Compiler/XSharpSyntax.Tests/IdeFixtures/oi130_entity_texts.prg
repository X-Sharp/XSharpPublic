// dialect: VO
// OI-130 entity and text quirks: Q42 an ENUM and EVENT accessors closed by a lone END; Q81 a U+FEFF in front of an entity
// and "" in an extended string; Q82 the start column of enum members separated by ';'; Q23 a qualified name behind a
// generic type; Q22 '>>' on a declaration line behind an attribute line, a cut type naming the next declarator, and a
// tuple with a generic inside a generic; Q84 a property type in an #ifndef / #else.
USING System.Collections.Generic
USING System.Collections.Concurrent

﻿CLASS Texts
    PRIVATE _rx := System.Text.RegularExpressions.Regex{e"(?<=""key"")\s*"} AS System.Text.RegularExpressions.Regex
    PRIVATE _cache := ConcurrentDictionary<ValueTuple<STRING, DWORD>, Texts>{} AS ConcurrentDictionary<ValueTuple<STRING, DWORD>, Texts>
    PRIVATE PROPERTY Buttons AS List<tuple(Caption AS STRING, IsVisible AS Func<LOGIC>)> AUTO GET SET

    PRIVATE ENUM Modes ; MEMBER First ; MEMBER Second ; END ENUM

    PUBLIC EVENT Changed AS EventHandler
        ADD
            ? value
        END
        REMOVE
            ? value
        END
    END

    [Obsolete("old")];
    PUBLIC PROPERTY Old AS INT
        GET
            RETURN 1
        END
    END

#ifndef OI130_UNDEFINED
    PUBLIC PROPERTY Handle AS PTR
#else
    PUBLIC PROPERTY Handle AS IntPtr
#endif
        GET
            RETURN NULL_PTR
        END GET
        SET
            ? value
        END SET
    END PROPERTY

    [Obsolete("test only", FALSE)];
        PUBLIC METHOD Group(data AS Dictionary<STRING, List<INT>>, nMax AS INT) AS Dictionary<STRING, List<INT>>
        RETURN data

    PUBLIC METHOD Items() AS List<INT>.Enumerator
        RETURN List<INT>{}:GetEnumerator()
END CLASS

INTERNAL STATIC CLASS NativeMethods
    PUBLIC ENUM KeyState AS INT
        VK_TAB := 0x09
    END

    PUBLIC STATIC METHOD IsPressed(nKey AS KeyState) AS LOGIC
        RETURN FALSE
END CLASS
