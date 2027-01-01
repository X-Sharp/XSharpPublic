USING System
USING System.Collections.Generic
USING System.Globalization
USING XSharp

// Only visit the preview rows. Keep the caller's selection, record and
// SQL tally intact so looking at a result doesn't change the next example.
FUNCTION ShowRows(title AS STRING, sourceName := "" AS STRING) AS VOID
    VAR area := RuntimeState.CurrentWorkarea
    TRY
        IF !String.IsNullOrEmpty(sourceName)
            DbSelectArea(sourceName)
        ENDIF
        VAR cursor := RuntimeState.Workareas:CurrentWorkarea
        VAR count := (INT)RecCount()
        VAR headers := STRING[]{cursor:FieldCount}
        VAR numeric := LOGIC[]{cursor:FieldCount}
        FOR VAR col := 1 TO cursor:FieldCount
            VAR info := cursor:GetField(col)
            headers[col] := info:Name
            numeric[col] := "NIFBY":Contains(info:FieldTypeStr)
        NEXT

        VAR rows := List<STRING[]>{}
        IF count > 0
            VAR saved := RecNo()
            TRY
                DbGoTop()
                VAR preview := Math.Min(15, count)
                FOR VAR row := 1 TO preview
                    VAR cells := STRING[]{cursor:FieldCount}
                    FOR VAR col := 1 TO cursor:FieldCount
                        cells[col] := FormatCell(cursor:GetValue(col))
                    NEXT
                    rows:Add(cells)
                    IF row < preview
                        DbSkip()
                    ENDIF
                NEXT
            FINALLY
                DbGoTo(saved)
            END TRY
        ENDIF
        PrintTable(title, headers, numeric, rows, count)
    FINALLY
        IF RuntimeState.CurrentWorkarea != area
            DbSelectArea(area)
        ENDIF
    END TRY
    RETURN

// With FOX2, a call to a file-local FormatCell can bind as an array lookup.
FUNCTION FormatCell(cell AS OBJECT) AS STRING
    IF cell == NULL .OR. cell == DBNull.Value
        RETURN "NULL"
    ENDIF
    IF cell IS IDate VAR day
        IF day:IsEmpty
            RETURN "(empty)"
        ENDIF
        RETURN day:Value:ToString("yyyy-MM-dd", CultureInfo.InvariantCulture)
    ENDIF
    RETURN Convert.ToString(cell, CultureInfo.InvariantCulture):TrimEnd()

FUNCTION ShowSchema(title AS STRING) AS VOID
    VAR cursor := RuntimeState.Workareas:CurrentWorkarea
    VAR rows := List<STRING[]>{}
    FOR VAR col := 1 TO cursor:FieldCount
        VAR info := cursor:GetField(col)
        rows:Add(<STRING>{info:Name, info:FieldTypeStr, info:Length:ToString(), ;
            info:Decimals:ToString(), IIF(info:IsNullable, "Yes", "No"), info:DefaultValue})
    NEXT
    PrintTable(title, <STRING>{"Field", "Type", "Width", "Scale", "Nullable", "Default"}, ;
        <LOGIC>{FALSE, FALSE, TRUE, TRUE, FALSE, FALSE}, rows, rows:Count)
    RETURN

FUNCTION ShowShortlist(shortlist AS ARRAY, count AS INT) AS VOID
    VAR rows := List<STRING[]>{}
    FOR VAR row := 1 TO count
        rows:Add(<STRING>{((INT)shortlist[row, 1]):ToString(), ((STRING)shortlist[row, 2]):TrimEnd()})
    NEXT
    PrintTable("Product shortlist from INTO ARRAY", <STRING>{"Product ID", "Item"}, ;
        <LOGIC>{TRUE, FALSE}, rows, count)
    RETURN

STATIC FUNCTION PrintTable(title AS STRING, headers AS STRING[], numeric AS LOGIC[], ;
        rows AS List<STRING[]>, count AS INT) AS VOID
    Console.WriteLine()
    Console.WriteLine(title)
    VAR widths := INT[]{headers:Length}
    VAR divider := STRING[]{headers:Length}
    FOR VAR col := 1 TO headers:Length
        widths[col] := headers[col]:Length
        FOREACH VAR cells IN rows
            widths[col] := Math.Max(widths[col], cells[col]:Length)
        NEXT
        divider[col] := String{c'-', widths[col]}
    NEXT
    PrintRow(headers, widths, numeric)
    PrintRow(divider, widths, numeric)
    FOREACH VAR cells IN rows
        PrintRow(cells, widths, numeric)
    NEXT
    IF count > rows:Count
        Console.WriteLine("Showing {0} of {1} rows.", rows:Count, count:ToString("N0", CultureInfo.InvariantCulture))
    ELSEIF count == 1
        Console.WriteLine("1 row returned.")
    ELSE
        Console.WriteLine("{0} rows returned.", count)
    ENDIF
    RETURN

STATIC FUNCTION PrintRow(cells AS STRING[], widths AS INT[], numeric AS LOGIC[]) AS VOID
    FOR VAR col := 1 TO cells:Length
        IF col > 1
            Console.Write("  ")
        ENDIF
        IF numeric[col]
            Console.Write(cells[col]:PadLeft(widths[col]))
        ELSEIF col == cells:Length
            Console.Write(cells[col])
        ELSE
            Console.Write(cells[col]:PadRight(widths[col]))
        ENDIF
    NEXT
    Console.WriteLine()
    RETURN
