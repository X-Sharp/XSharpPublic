// dialect: Core
// W5 Task 5: Q70 (XsParser ends a local's initializer at the first AS or ',' outside brackets, also inside a LINQ query) and
// Q71 (XsParser reads a statement line with an OUT token only for inline OUT locals, so a lambda's OUT parameter hides the local)
USING System.Collections.Generic

FUNCTION Queries(list AS List<STRING>) AS VOID
    VAR typed := FROM c AS STRING IN list SELECT c:Length
    VAR sorted := FROM c IN list ORDERBY c:Length, c SELECT c
    VAR byRef := { a REF INT, b OUT INT => b := a }
    RETURN
