// dialect: Core
// W5 Task 5: LINQ queries, AWAIT, lambda comma bodies, typed codeblock parameters and lambda parameter modifiers
// (the shapes XsParser misreads in a local declaration: queries_await_q70.prg)
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Threading.Tasks

FUNCTION Queries(dirs AS DirectoryInfo[], list AS List<Customer>, x AS INT) AS VOID
    VAR selectedDirs := FROM d IN dirs WHERE (d:Attributes & FileAttributes.Hidden) != 0 SELECT d
    VAR joined := FROM a IN list JOIN b IN list ON a:Id EQUALS b:Id INTO g SELECT g
    LOCAL doubled := FROM c IN list LET n := c:Id * 2 WHERE n != x SELECT n AS IEnumerable<INT>
    VAR byCity := FROM c IN list GROUP c BY c:City INTO grp SELECT grp
    VAR paren := FROM c IN (list) WHERE (c:Id == 1) SELECT (c:Name)
    VAR sorted := FROM c IN list ORDERBY (c:Name) DESCENDING SELECT c
    ? FROM c AS Customer IN list ORDERBY c:Name DESCENDING, c:City SELECT c:Name
    Use((FROM c IN list SELECT c):ToList())
    LOCAL from := 1 AS INT
    from := from + 1
    RETURN

FUNCTION Lambdas() AS VOID
    VAR f := { a => Use(a), a + 1 }
    VAR cb := {|n AS INT| n++, n++, n}
    VAR cmp := {|x AS ARRAY , y AS ARRAY| (STRING) x[1] <= (STRING) y[1] }
    VAR omitted := { |x|, x[1] == 1 }
    VAR byRef := { a REF INT, b IN INT => a + b }
    VAR multi := {|n AS INT|
        RETURN n + 1
    }
    RETURN

FUNCTION Use(o AS OBJECT) AS VOID
    RETURN

CLASS Scanner
    PROPERTY Id AS INT AUTO

    ASYNC METHOD Scan(n AS INT) AS Task
        VAR result := AWAIT Task.Run({=> SELF:Work(n)})
        LOCAL await := 2 AS INT
        await := await + AWAIT SELF:Twice(result)
        ? result, await
        RETURN

    ASYNC METHOD Twice(n AS INT) AS Task<INT>
        RETURN AWAIT Task.FromResult(n * 2)

    METHOD Work(n AS INT) AS INT
        RETURN n * 2
END CLASS
