// dialect: Core
FUNCTION UseTypes(list AS List<STRING>, map AS Dictionary<STRING, List<INT>>, n AS INT?, p AS BYTE PTR) AS List<INT>
    LOCAL a AS System.Collections.Generic.List<INT>[]
    LOCAL d AS Dictionary<STRING, List<INT>>
    LOCAL g AS GLOBAL::System.String
    LOCAL l := List<INT>{} AS List<INT>
    LOCAL m AS INT[,]
    LOCAL q AS INT?
    LOCAL b AS BYTE PTR
    FOREACH s AS STRING IN list
        q := s:Length
    NEXT
    RETURN l

FUNCTION Compare(a AS INT, b AS INT, c AS INT, d AS INT) AS LOGIC
    RETURN a < b .AND. c > d

FUNCTION NestedSuffixes(a AS List<INT?>, b AS List<INT PTR>) AS List<INT?>
    LOCAL c AS Dictionary<STRING, INT?>
    RETURN NULL

CLASS TypeHolder INHERIT List<INT>
    EXPORT items AS List<STRING>
    EXPORT nested AS Dictionary<STRING, List<INT>>
    EXPORT matrix AS INT[,]
    EXPORT flag AS LOGIC?
    PROPERTY Stamp AS DateTime? GET DateTime.Now
    METHOD Lookup(key AS STRING, buffer AS BYTE PTR) AS List<STRING>[]
        LOCAL found AS List<STRING>
        RETURN NULL
END CLASS
