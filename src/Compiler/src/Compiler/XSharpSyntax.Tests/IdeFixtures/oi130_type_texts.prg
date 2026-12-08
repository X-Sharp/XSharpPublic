// dialect: VO
// OI-130 Q87: XsParser reads a generic argument list up to the first '>' without counting nested lists (ParseTypeSuffix,
// XsParser.prg:2807-2815); '>>' is one token, so behind it the list runs to the next '>' of the line or its end, and the
// return type and the parameters behind are lost. Q88: an initializer continued over ';' lines hides the AS clause.
// Q69: tuple type texts inside a generic lose their blanks.
USING System.Collections.Generic
USING System.Collections.Concurrent

CLASS TypeTexts IMPLEMENTS IEnumerable<KeyValuePair<STRING, USUAL>>
    PRIVATE _cache := ConcurrentDictionary<ValueTuple<STRING, DWORD>, OBJECT>{} AS ConcurrentDictionary<ValueTuple<STRING, DWORD>, OBJECT>
    PRIVATE _pairs := List<Tuple(nKey AS INT, cText AS STRING)>{} AS List<Tuple(nKey AS INT, cText AS STRING)>
    PUBLIC STATIC Data := List<USUAL>{}{;
        { (USUAL){|x| x > 5} };
        } AS List<USUAL>

    PUBLIC PROPERTY Values AS Dictionary<ValueTuple<SYMBOL, USUAL>, USUAL> AUTO GET SET
    PUBLIC PROPERTY Total AS Func<List<OBJECT>, FLOAT> AUTO GET SET

    METHOD Lookup(map AS Dictionary<STRING, List<STRING>>, cKey AS STRING, lAll AS LOGIC) AS STRING
        RETURN cKey

    METHOD GetEnumerator() AS IEnumerator<KeyValuePair<STRING, USUAL>>
        RETURN NULL
END CLASS
