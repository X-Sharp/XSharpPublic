// SelectTests.prg
USING System
USING System.Diagnostics
USING System.Collections.Generic
USING System.Linq
USING System.Text
USING XSharp.Parsers
USING XSharp.RDD.Enums
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.VFP

#undef FOXPROSQL_XH
#include "FoxProSql.xh"

GLOBAL SqlExpressionEvaluationCount := 0 AS INT

FUNCTION CountSqlExpression(value AS USUAL) AS USUAL
    SqlExpressionEvaluationCount++
    RETURN value

FUNCTION TestSelectFunctionality() AS VOID

    // Create a test table
    CREATE CURSOR test_select_table ;
        (ID N(5), Name C(20), Age N(3))

    IF !Used()
        THROW Exception{"Failed: Failed to create test table for SELECT testing"}
    ENDIF


    // Insert some test data
    INSERT INTO test_select_table VALUES (1, "John Doe", 30)
    INSERT INTO test_select_table VALUES (2, "Jane Smith", 25)
    INSERT INTO test_select_table VALUES (3, "Bob Johnson", 35)
    INSERT INTO test_select_table VALUES (4, "Alice Brown", 30)  // Duplicate age for DISTINCT test


// Test basic SELECT

    SELECT * FROM test_select_table
    VerifyTable(4, "Failed: Expected 4 records from SELECT *", TRUE, ;
        { {1, "John Doe", 30}, ;
          {2, "Jane Smith", 25}, ;
          {3, "Bob Johnson", 35}, ;
          {4, "Alice Brown", 30} } )

// Test SELECT with WHERE

    SELECT * FROM test_select_table WHERE Age > 25
    VerifyTable(3, "Failed: Expected 3 records from SELECT with WHERE", TRUE, ;
            { {1, "John Doe", 30}, ;
              {3, "Bob Johnson", 35}, ;
              {4, "Alice Brown", 30} } )

// Test SELECT with specific columns

    SELECT Name, Age FROM test_select_table WHERE Age > 25
    VerifyTable(3, "Failed: Expected 3 records from SELECT specific columns", TRUE, ;
            { {"John Doe", 30}, ;
              {"Bob Johnson", 35}, ;
              {"Alice Brown", 30} } )

// Test SELECT with DISTINCT

    SELECT DISTINCT Age FROM test_select_table
    VerifyTable(3, "Failed: Expected 3 distinct ages", TRUE, ;
            { {30}, ;
              {25}, ;
              {35} } )

// Test SELECT with TOP

    SELECT TOP 2 * FROM test_select_table
    VerifyTable(2, "Failed: Expected 2 records from SELECT TOP 2", TRUE, ;
            { {1, "John Doe", 30}, ;
              {2, "Jane Smith", 25} } )

    // ORDER BY supports multiple keys and applies TOP after sorting.
    SELECT Id, Age FROM test_select_table ORDER BY Age DESC, Id ASC
    VerifyTable(4, "Failed: Expected all records from multi-key ORDER BY", TRUE, ;
            { {3, 35}, ;
              {1, 30}, ;
              {4, 30}, ;
              {2, 25} } )

    SELECT TOP 2 Id, Age FROM test_select_table ORDER BY Age DESC, Id ASC
    VerifyTable(2, "Failed: TOP should be applied after ORDER BY", TRUE, ;
            { {3, 35}, ;
              {1, 30} } )

    SELECT Id, Age FROM test_select_table ORDER BY Age DESC, Id ASC INTO CURSOR OrderedCursor
    VerifyTable(4, "Failed: Ordered INTO CURSOR should preserve sorted rows", FALSE, ;
            { {3, 35}, ;
              {1, 30}, ;
              {4, 30}, ;
              {2, 25} } )
    USE IN OrderedCursor

    SELECT DISTINCT Age FROM test_select_table ORDER BY Age DESC
    VerifyTable(3, "Failed: DISTINCT rows should be ordered", TRUE, ;
            { {35}, ;
              {30}, ;
              {25} } )

    SELECT Id FROM test_select_table ORDER BY Age + Id DESC
    VerifyTable(4, "Failed: ORDER BY should accept unprojected expressions", TRUE, ;
            { {3}, ;
              {4}, ;
              {1}, ;
              {2} } )

    // GROUP BY, aggregate execution, HAVING aliases, and aggregate schema.
    SELECT Age, COUNT(*) AS OrderCount, SUM(Id) AS TotalId ;
        FROM test_select_table GROUP BY Age HAVING OrderCount >= 2 ORDER BY TotalId DESC
    VerifyTable(1, "Failed: GROUP BY/HAVING should return the matching age group", FALSE, ;
        { {30, 2, 5} } )
    VAR groupedStruct := DbStruct()
    IF FCount() != 3 .OR. groupedStruct[2][1]:ToString():Trim():ToUpperInvariant() != "ORDERCOUNT" .OR. ;
       groupedStruct[3][1]:ToString():Trim():ToUpperInvariant() != "TOTALID" .OR. ;
       groupedStruct[2][2]:ToString():Trim():ToUpperInvariant() != "N" .OR. ;
       groupedStruct[3][2]:ToString():Trim():ToUpperInvariant() != "N"
        THROW Exception{"Aggregate aliases and numeric DBF field types should be preserved"}
    ENDIF
    USE IN QUERY

    SELECT Age, SUM(Id) / COUNT(*) + Age AS Adjusted ;
        FROM test_select_table GROUP BY Age HAVING COUNT(*) > 1 ORDER BY Adjusted
    VerifyTable(1, "Failed: composed aggregate expressions should use grouped values", TRUE, ;
        { {30, 32.5} } )

    SELECT AVG(Id), MIN(Name), MAX(Name), CNT(Name) FROM test_select_table
    VerifyTable(1, "Failed: AVG/MIN/MAX/CNT should calculate over the global group", FALSE, ;
        { {2.5, "Alice Brown", "John Doe", 4} } )
    VAR aggregateStruct := DbStruct()
    IF FCount() != 4 .OR. aggregateStruct[1][2] != "N" .OR. ;
       aggregateStruct[2][2] != "C" .OR. aggregateStruct[3][2] != "C" .OR. aggregateStruct[4][2] != "N"
        THROW Exception{"Implicit aggregate columns should retain aggregate result types"}
    ENDIF
    USE IN QUERY

    LOCAL rejectedAggregateQuery := FALSE AS LOGIC
    TRY
        SELECT SUM(COUNT(Id)) FROM test_select_table
    CATCH AS Exception
        rejectedAggregateQuery := TRUE
    END TRY
    IF !rejectedAggregateQuery
        THROW Exception{"Nested aggregate functions should be rejected"}
    ENDIF

    rejectedAggregateQuery := FALSE
    TRY
        SELECT Name, COUNT(*) FROM test_select_table GROUP BY Age
    CATCH AS Exception
        rejectedAggregateQuery := TRUE
    END TRY
    IF !rejectedAggregateQuery
        THROW Exception{"Ungrouped projected fields should be rejected"}
    ENDIF

    SELECT Age AS GroupAge, COUNT(*) AS RowCount FROM test_select_table GROUP BY GroupAge ORDER BY GroupAge
    VerifyTable(3, "Failed: GROUP BY should resolve a SELECT-list alias", TRUE, ;
        { {25, 1}, {30, 2}, {35, 1} } )

    SELECT Age, COUNT(*) AS RowCount FROM test_select_table GROUP BY 1 ORDER BY Age
    VerifyTable(3, "Failed: GROUP BY should resolve a SELECT-list ordinal", TRUE, ;
        { {25, 1}, {30, 2}, {35, 1} } )

    SELECT Name FROM test_select_table HAVING Id > 2 ORDER BY Id
    VerifyTable(2, "Failed: HAVING without grouping should filter source rows", TRUE, ;
        { {"Bob Johnson"}, {"Alice Brown"} } )

    SELECT Age, Name, COUNT(*) AS RowCount FROM test_select_table GROUP BY Age, Name ORDER BY Age, Name
    VerifyTable(4, "Failed: multiple GROUP BY keys should form distinct groups", TRUE, ;
        { {25, "Jane Smith", 1}, ;
          {30, "Alice Brown", 1}, ;
          {30, "John Doe", 1}, ;
          {35, "Bob Johnson", 1} } )

    SELECT COUNT(*), SUM(Id) FROM test_select_table
    VerifyTable(1, "Failed: global aggregate should return one row", TRUE, { {4, 10} } )

    CREATE CURSOR empty_aggregate_source (Id N(5))
    SELECT COUNT(*), SUM(Id) FROM empty_aggregate_source
    IF RecCount() != 1
        THROW Exception{"Failed: empty global aggregate should return one result row"}
    ENDIF
    GO TOP
    IF IsNull(FieldGet(1)) .OR. FieldGet(1) != 0 .OR. !IsNull(FieldGet(2))
        THROW Exception{"Failed: empty global COUNT should be zero and SUM should be NULL"}
    ENDIF
    DbCloseArea()
    USE IN empty_aggregate_source

    // Test cross join with multiple tables

    CREATE CURSOR test_table_a (Id N(5), Name C(20))
    CREATE CURSOR test_table_b (Id N(5), Desc C(30))

    IF !Used("test_table_a") .OR. !Used("test_table_b")
        THROW Exception{"Failed: Failed to create additional test tables"}
    ENDIF


    // Insert test data for cross join
    INSERT INTO test_table_a VALUES (1, "Item A1")
    INSERT INTO test_table_a VALUES (2, "Item A2")

    INSERT INTO test_table_b VALUES (1, "Description B1")
    INSERT INTO test_table_b VALUES (2, "Description B2")
    INSERT INTO test_table_b VALUES (3, "Description B3")


    SELECT a.Id, COUNT(*) AS MatchCount FROM test_table_a a ;
        INNER JOIN test_table_b b ON a.Id = b.Id GROUP BY 1 ORDER BY a.Id
    VerifyTable(2, "Failed: aggregate execution should consume joined rows", TRUE, ;
        { {1, 1}, {2, 1} } )

// Test cross join (Cartesian product)

    SELECT test_table_a.Name, test_table_b.Desc FROM test_table_a, test_table_b
    VerifyTable(6, "Failed: Expected 6 records from cross join", TRUE, ;
            { {"Item A1", "Description B1"}, ;
              {"Item A1", "Description B2"}, ;
              {"Item A1", "Description B3"}, ;
              {"Item A2", "Description B1"}, ;
              {"Item A2", "Description B2"}, ;
              {"Item A2", "Description B3"} } )

    // Close the additional test tables
    USE IN test_table_a
    USE IN test_table_b

    // Test field name resolution and aliasing

    CREATE CURSOR test_field_resolution (Id N(5), Name C(20), Value N(10,2))

    IF !Used("test_field_resolution")
        THROW Exception{"Failed: Failed to create test table for field name resolution"}
    ENDIF


    // Insert test data
    INSERT INTO test_field_resolution VALUES (1, "Test Item", 100.50)
    INSERT INTO test_field_resolution VALUES (2, "Another Item", 200.75)


// Test field aliasing with AS

    SELECT Id AS Identifier, Name AS ItemName, Value AS Amount FROM test_field_resolution
    VerifyTable(2, "Failed: Expected 2 records from field aliasing", TRUE, ;
            { {1, "Test Item", 100.50}, ;
              {2, "Another Item", 200.75} } )

    // Test expression aliasing with AS

    SELECT Id, Name, Value, Value * 1.1 AS TaxedValue FROM test_field_resolution
    VerifyTable(2, "Failed: Expected 2 records from expression aliasing", TRUE)

// Test field name conflict resolution

    CREATE CURSOR test_conflict (Id N(5), Name C(20), Desc C(30))

    IF !Used("test_conflict")
        THROW Exception{"Failed: Failed to create test table for conflict resolution"}
    ENDIF

    INSERT INTO test_conflict VALUES (1, "Conflict Name", "Description 1")
    INSERT INTO test_conflict VALUES (2, "Another Name", "Description 2")


    SELECT test_field_resolution.Name, test_conflict.Name ;
        FROM test_field_resolution, test_conflict ;
        WHERE test_field_resolution.Id = 1 AND test_conflict.Id = 1
    VerifyTable(1, "Failed: Expected 1 record from conflict resolution", TRUE, { {"Test Item", "Conflict Name"} } )

    USE IN test_conflict

    // Close the test table
    USE IN test_field_resolution

    // Test INTO CURSOR functionality

    CREATE CURSOR test_cursor_target (Id N(5), Name C(20), Value N(10,2))

    IF !Used("test_cursor_target")
        THROW Exception{"Failed: Failed to create test table for INTO CURSOR test"}
    ENDIF


    // Insert test data
    INSERT INTO test_cursor_target VALUES (1, "Test Item 1", 100.50)
    INSERT INTO test_cursor_target VALUES (2, "Test Item 2", 200.75)
    INSERT INTO test_cursor_target VALUES (3, "Test Item 3", 300.25)


// Test SELECT INTO CURSOR

    SELECT * FROM test_cursor_target INTO CURSOR MyTestCursor
    VerifyTable(3, "Failed: Expected 3 records in MyTestCursor", FALSE, ;
            { {1, "Test Item 1", 100.50}, ;
              {2, "Test Item 2", 200.75}, ;
              {3, "Test Item 3", 300.25} } )

    // Verify the cursor exists and has the correct data
    IF !Used("MyTestCursor")
        THROW Exception{"Failed: MyTestCursor was not created!"}
    ENDIF

    SELECT MyTestCursor
    GO TOP
    LOCAL verifiedCount AS DWORD
    verifiedCount := 0
    DO WHILE !EOF()
        verifiedCount++
        SKIP
    ENDDO

    VerifyTable(verifiedCount, "Failed: Verified record count mismatch in MyTestCursor", TRUE)

// Test SELECT with field aliasing INTO CURSOR

    SELECT Id AS ItemId, Name AS ItemName, Value AS ItemValue FROM test_cursor_target INTO CURSOR AliasedCursor
    VerifyTable(3, "Failed: Expected 3 records in AliasedCursor", FALSE, ;
            { {1, "Test Item 1", 100.50}, ;
              {2, "Test Item 2", 200.75}, ;
              {3, "Test Item 3", 300.25} } )

    // Verify the aliased cursor exists and has the correct data
    IF !Used("AliasedCursor")
        THROW Exception{"Failed: AliasedCursor was not created!"}
    ENDIF

    SELECT AliasedCursor
    GO TOP

    LOCAL aliasCount AS DWORD
    aliasCount := 0
    DO WHILE !EOF()
        aliasCount++
        SKIP
    ENDDO

    VerifyTable(aliasCount, "Failed: Verified record count mismatch in AliasedCursor", TRUE)

    // Close the test table
    USE IN test_cursor_target

    // Close the test table
    USE IN test_select_table

    RETURN

FUNCTION TestMachineGroupOrder() AS VOID
    LOCAL previousCollation := SetFoxCollation("MACHINE") AS STRING
    LOCAL previousCodePage := RuntimeState.WinCodePage AS LONG
    TRY
        RuntimeState.WinCodePage := 1252
        CREATE CURSOR machine_group_source (Bucket I, Label C(4) NULL, Amount I)
        SELECT COUNT(*) AS Hits FROM machine_group_source INTO CURSOR machine_group_result
        VerifyTable(1, "An empty ungrouped aggregate produces one row", TRUE, {{0}})

        INSERT INTO machine_group_source VALUES (2, "a", 9)
        INSERT INTO machine_group_source VALUES (1, "b", 3)
        INSERT INTO machine_group_source VALUES (1, "A", 4)
        INSERT INTO machine_group_source VALUES (2, "A", 1)
        INSERT INTO machine_group_source VALUES (1, "A", 1)
        INSERT INTO machine_group_source VALUES (1, .NULL., 6)
        LOCAL eAcute := RuntimeState.WinEncoding:GetString(<BYTE>{233}) AS STRING
        LOCAL euro := RuntimeState.WinEncoding:GetString(<BYTE>{128}) AS STRING
        INSERT INTO machine_group_source VALUES (1, eAcute, 7)
        INSERT INTO machine_group_source VALUES (1, euro, 8)
        INSERT INTO machine_group_source VALUES (1, "a", 2)
        SELECT SUM(Amount) AS Total FROM machine_group_source INTO CURSOR machine_group_result
        VerifyTable(1, "Ungrouped aggregation consumes every row", TRUE, {{41}})

        SELECT SUM(Amount) AS Total FROM machine_group_source GROUP BY Bucket, Label ;
            HAVING SUM(Amount) > 1 INTO CURSOR machine_group_result
        VerifyTable(7, "Implicit MACHINE ordering uses composite keys and code-page bytes", TRUE, ;
            {{6}, {5}, {2}, {3}, {8}, {7}, {9}})
        SELECT SUM(Amount) AS Total FROM machine_group_source GROUP BY Bucket, Label ;
            HAVING SUM(Amount) > 1 ORDER BY Total DESC INTO CURSOR machine_group_result
        VerifyTable(7, "Explicit ordering takes precedence", TRUE, {{9}, {8}, {7}, {6}, {5}, {3}, {2}})
    FINALLY
        IF Used("machine_group_result")
            USE IN machine_group_result
        ENDIF
        IF Used("machine_group_source")
            USE IN machine_group_source
        ENDIF
        RuntimeState.WinCodePage := previousCodePage
        SetFoxCollation(previousCollation)
    END TRY
    RETURN

FUNCTION TestTrailingTabKeys() AS VOID
    VAR previousCollation := SetFoxCollation("MACHINE")
    VAR previousAnsi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi)
    TRY
        CREATE CURSOR sql_text_keys (Id I, FixedKey C(6) NULL, VarKey V(6) NULL)
        LOCAL tabKey := "AB" + Chr(9) AS STRING
        INSERT INTO sql_text_keys VALUES (1, "AB", "AB")
        INSERT INTO sql_text_keys VALUES (2, tabKey, tabKey)
        INSERT INTO sql_text_keys VALUES (3, tabKey, tabKey + " ")
        INSERT INTO sql_text_keys VALUES (4, "AB  ", "AB  ")
        INSERT INTO sql_text_keys VALUES (5, .NULL., .NULL.)

        FOR LOCAL ansiMode := 0 AS INT TO 1
            RuntimeState.SetValue(Set.SqlAnsi, ansiMode == 1)
            FOREACH VAR fieldName IN <STRING>{"FixedKey", "VarKey"}
                SELECT COUNT(*) AS Hits FROM sql_text_keys GROUP BY &fieldName ORDER BY Hits INTO CURSOR sql_text_result
                VerifyTable(3, fieldName + " GROUP BY keeps tab, space-padded, and NULL keys separate", TRUE, {{1}, {2}, {2}})

                SELECT DISTINCT &fieldName FROM sql_text_keys INTO CURSOR sql_text_result
                VerifyTable(3, "DISTINCT retains the tab and NULL keys", TRUE)

                SELECT COUNT(DISTINCT &fieldName) AS Hits FROM sql_text_keys INTO CURSOR sql_text_result
                VerifyTable(1, "COUNT(DISTINCT) retains the tab key and skips NULL", TRUE, {{2}})

                SELECT &fieldName FROM sql_text_keys WHERE Id <= 2 UNION SELECT &fieldName FROM sql_text_keys WHERE Id > 2 INTO CURSOR sql_text_result
                VerifyTable(3, "UNION deduplicates blank padding and retains the tab and NULL keys", TRUE)
            NEXT

            VAR hashJoinsBefore := SqlOptimizationCount("HashJoins")
            SELECT COUNT(*) AS Hits FROM sql_text_keys l INNER JOIN sql_text_keys r ON l.FixedKey = r.FixedKey ;
                INTO CURSOR sql_text_result
            VerifyTable(1, "Character joins keep duplicate matches and reject NULL and tab/blank mismatches", TRUE, {{8}})
            VerifySqlOptimization("HashJoins", hashJoinsBefore)

            FOREACH VAR fieldName IN <STRING>{"FixedKey", "VarKey"}
                VAR predicate := "(l." + fieldName + ") == r." + fieldName
                hashJoinsBefore := SqlOptimizationCount("HashJoins")
                SELECT COUNT(*) FROM sql_text_keys l JOIN sql_text_keys r ON &predicate INTO CURSOR sql_text_result
                VerifyTable(1, predicate, TRUE, {{8}})
                IF ansiMode == 0 .AND. fieldName == "VarKey"
                    Xunit.Assert.Equal(hashJoinsBefore, SqlOptimizationCount("HashJoins"))
                ELSE
                    VerifySqlOptimization("HashJoins", hashJoinsBefore)
                ENDIF
            NEXT
        NEXT

        SetFoxCollation("GENERAL")
        VAR before := SqlOptimizationCount("HashJoins")
        SELECT COUNT(*) FROM sql_text_keys l JOIN sql_text_keys r ON (l.FixedKey) == r.FixedKey INTO CURSOR sql_text_result
        VerifyTable(1, "Non-MACHINE collation keeps the comparison on the scan path", TRUE, {{8}})
        Xunit.Assert.Equal(before, SqlOptimizationCount("HashJoins"))

        VAR streams := SqlOptimizationCount("StreamingMultiTableJoins")
        SELECT COUNT(*) FROM sql_text_keys l, sql_text_keys r, sql_text_keys t ;
            WHERE (l.FixedKey) == r.FixedKey INTO CURSOR sql_text_result
        VerifyTable(1, "An unusable key must not select the multi-table join path", TRUE, {{40}})
        Xunit.Assert.Equal(streams, SqlOptimizationCount("StreamingMultiTableJoins"))
    FINALLY
        IF Used("sql_text_result")
            USE IN sql_text_result
        ENDIF
        IF Used("sql_text_keys")
            USE IN sql_text_keys
        ENDIF
        RuntimeState.SetValue(Set.SqlAnsi, previousAnsi)
        SetFoxCollation(previousCollation)
    END TRY
    RETURN

FUNCTION TestDistinctGroupKeys() AS VOID
    LOCAL previousCollation := SetFoxCollation("MACHINE") AS STRING
    TRY
        CREATE CURSOR select_key_source ;
            (TextValue V(10) NULL, NumVal I NULL, LeftPart V(10), RightPart V(10))
        INSERT INTO select_key_source VALUES ("A", 1, "A|B", "C")
        INSERT INTO select_key_source VALUES ("a", 1, "A", "B|C")
        INSERT INTO select_key_source VALUES ("A ", NULL, "A|B", "C")
        INSERT INTO select_key_source VALUES (NULL, NULL, "A", "B|C")
        INSERT INTO select_key_source VALUES (NULL, 1, "A", "B|C")

        SELECT DISTINCT TextValue FROM select_key_source INTO CURSOR DistinctKeyValues
        VerifyTable(3, "MACHINE keeps case and ignores trailing spaces", TRUE, {{"A"}, {"a"}, {NULL}})
        SetFoxCollation("GENERAL")
        SELECT DISTINCT TextValue FROM select_key_source INTO CURSOR DistinctKeyValues
        VerifyTable(2, "GENERAL retains the first spelling and one NULL", TRUE, {{"A"}, {NULL}})
        SELECT DISTINCT TOP (LEN(SetFoxCollation('MACHINE'))) TextValue FROM select_key_source ORDER BY 1
        VerifyTable(2, "DISTINCT keeps the collation captured before TOP evaluation", TRUE, {{NULL}, {"A"}})

        SELECT TextValue, COUNT(*) AS RowCount FROM select_key_source GROUP BY TextValue INTO CURSOR GroupedTextKeys
        IF RecCount() != 3
            THROW Exception{"GROUP BY under MACHINE should retain case and NULL distinctions while ignoring trailing spaces"}
        ENDIF
        USE IN GroupedTextKeys

        SELECT DISTINCT s.NumVal FROM select_key_source s INTO CURSOR DistinctNumberKeys
        IF RecCount() != 2
            THROW Exception{"DISTINCT should collapse duplicate numeric and NULL values"}
        ENDIF
        USE IN DistinctNumberKeys

        SELECT s.NumVal, COUNT(*) AS RowCount FROM select_key_source s GROUP BY s.NumVal INTO CURSOR GroupedNumberKeys
        IF RecCount() != 2
            THROW Exception{"GROUP BY should collapse duplicate numeric and NULL values"}
        ENDIF
        USE IN GroupedNumberKeys

        SELECT DISTINCT ALLTRIM(LeftPart) AS LeftValue, ALLTRIM(RightPart) AS RightValue ;
            FROM select_key_source INTO CURSOR CompositeKeyValues
        IF RecCount() != 2
            THROW Exception{"Composite DISTINCT keys should not collide when values contain the old delimiter"}
        ENDIF

        CREATE CURSOR distinct_rows (Id I, Score I, Label C(160))
        INSERT INTO distinct_rows VALUES (1, 50, "one")
        INSERT INTO distinct_rows VALUES (1, 0, "one")
        INSERT INTO distinct_rows VALUES (2, 30, "two")
        INSERT INTO distinct_rows VALUES (3, 20, "three")
        INSERT INTO distinct_rows VALUES (4, 10, "four")
        INSERT INTO distinct_rows VALUES (5, 60, "five")
        INSERT INTO distinct_rows VALUES (1, 0, "one")
        INSERT INTO distinct_rows VALUES (2, 0, "two")
        INSERT INTO distinct_rows VALUES (5, 0, "five")
        INSERT INTO distinct_rows VALUES (6, 20, "six")

        SELECT DISTINCT IIF(Score == 10, 2.0, Id) AS MixedId FROM distinct_rows
        VerifyTable(5, "Mixed numeric keys compare equal before and after the type changes", TRUE, {{1}, {2}, {3}, {5}, {6}})

        // Later copies have better scores, but even a discarded TOP row owns its DISTINCT key.
        SELECT DISTINCT TOP 2 Id FROM distinct_rows ORDER BY Score
        CheckImplicitSelectResult(3)
        VerifyTable(3, "Scalar DISTINCT retains evicted and rejected keys", TRUE, {{4}, {3}, {6}})

        SELECT DISTINCT TOP 2 Id, Label FROM distinct_rows ORDER BY Score
        CheckImplicitSelectResult(3)
        VerifyTable(3, "DISTINCT retains the first score and all cutoff ties", TRUE, ;
            {{4, "four"}, {3, "three"}, {6, "six"}})

        SELECT DISTINCT * FROM distinct_rows WHERE Id <= 2
        VerifyTable(4, "Wildcard DISTINCT compares every expanded column", TRUE, ;
            {{1,50,"one"}, {1,0,"one"}, {2,30,"two"}, {2,0,"two"}})

        // Keep the result dynamic by including a caller variable in the argument.
        PRIVATE probeOffset := 0
        SELECT DISTINCT SqlDynamicIntUdf(Id+m.probeOffset) AS DynId FROM distinct_rows
        VerifySchemaColumn(DbStruct(), 1, "I", 4, 0, TRUE)
        VerifyTable(6, "DISTINCT preserves pending NULLs and later unique dynamic values", TRUE, ;
            {{NULL}, {200}, {300}, {400}, {500}, {600}})
        SELECT DISTINCT TOP 1 SqlDynamicIntUdf(Id+m.probeOffset) AS DynId FROM distinct_rows ORDER BY 1
        VerifySchemaColumn(DbStruct(), 1, "I", 4, 0, TRUE)
        VerifyTable(1, "DISTINCT TOP infers the type of the winning NULL beyond the cutoff", TRUE, {{NULL}})
    FINALLY
        IF Used("distinct_rows")
            USE IN distinct_rows
        ENDIF
        IF Used("DistinctKeyValues")
            USE IN DistinctKeyValues
        ENDIF
        IF Used("GroupedTextKeys")
            USE IN GroupedTextKeys
        ENDIF
        IF Used("DistinctNumberKeys")
            USE IN DistinctNumberKeys
        ENDIF
        IF Used("GroupedNumberKeys")
            USE IN GroupedNumberKeys
        ENDIF
        IF Used("CompositeKeyValues")
            USE IN CompositeKeyValues
        ENDIF
        IF Used("select_key_source")
            USE IN select_key_source
        ENDIF
        SetFoxCollation(previousCollation)
    END TRY
    RETURN

FUNCTION TestMixedWildcardProjection() AS VOID
    CREATE CURSOR wildcard_projection_source (Id I, Label C(10))
    CREATE CURSOR wildcard_projection_details (Id I, Detail C(8))
    TRY
        INSERT INTO wildcard_projection_source VALUES (1, "one")
        INSERT INTO wildcard_projection_source VALUES (2, "two")
        INSERT INTO wildcard_projection_details VALUES (1, "first")
        INSERT INTO wildcard_projection_details VALUES (2, "second")

        SELECT p.Id + 10 AS PlusTen, p.*, p.Label + '!' AS Decorated ;
            FROM wildcard_projection_source p INTO CURSOR MixedWildcardCursor
        VerifyTable(2, "Mixed projection should preserve wildcard position and expression values", FALSE, ;
            {{11, 1, "one", "one       !"}, {12, 2, "two", "two       !"}})
        VAR mixedStruct := DbStruct()
        IF FCount() != 4 .OR. FieldName(1) != "PLUSTEN" .OR. FieldName(2) != "ID" .OR. ;
           FieldName(3) != "LABEL" .OR. FieldName(4) != "DECORATED" .OR. ;
           mixedStruct[1][2] != "N" .OR. mixedStruct[1][3] != 12 .OR. mixedStruct[1][4] != 0 .OR. ;
           mixedStruct[2][2] != "I" .OR. mixedStruct[3][2] != "C" .OR. mixedStruct[3][3] != 10 .OR. ;
           mixedStruct[4][2] != "C" .OR. mixedStruct[4][3] != 11
            THROW Exception{"Mixed projection schema should match the VFP reference"}
        ENDIF
        USE IN MixedWildcardCursor

        SELECT *, Id AS Id FROM wildcard_projection_source INTO CURSOR DuplicateWildcardCursor
        IF FCount() != 3 .OR. FieldName(1) != "ID_A" .OR. FieldName(2) != "LABEL" .OR. ;
           FieldName(3) != "ID_B"
            THROW Exception{"VFP duplicate output names should receive alphabetic suffixes"}
        ENDIF
        VerifyTable(2, "Duplicate wildcard names should preserve both projected values", TRUE, ;
            {{1, "one", 1}, {2, "two", 2}})

        // Both scalar subqueries need a refresh, even though the wildcard shifts the second one.
        SELECT (SELECT COUNT(*) FROM wildcard_projection_details d WHERE d.Id > p.Id) AS Id, p.*, ;
               (SELECT d.Detail FROM wildcard_projection_details d WHERE d.Id < p.Id) AS Id_A ;
            FROM wildcard_projection_source p ORDER BY p.Id INTO CURSOR MixedWildcardCursor
        Xunit.Assert.Equal("ID_B", FieldName(1))
        Xunit.Assert.Equal("ID_C", FieldName(2))
        Xunit.Assert.Equal("ID_A", FieldName(4))
        VerifySchemaColumn(DbStruct(), 4, "C", 8, 0, TRUE)
        VerifyTable(2, "Correlated projections reserve the explicit suffix across a wildcard", TRUE, ;
            {{1, 1, "one", NULL}, {0, 2, "two", "first"}})

        SELECT * FROM wildcard_projection_source a ;
            INNER JOIN wildcard_projection_details b ON a.Id = b.Id ;
            INTO CURSOR JoinedWildcardCursor
        IF FCount() != 4 .OR. FieldName(1) != "ID_A" .OR. FieldName(2) != "LABEL" .OR. ;
           FieldName(3) != "ID_B" .OR. FieldName(4) != "DETAIL"
            THROW Exception{"Bare wildcard across joined sources should expand in FROM order"}
        ENDIF
        VerifyTable(2, "Joined wildcard projection should retain both sources", TRUE, ;
            {{1, "one", 1, "first"}, {2, "two", 2, "second"}})

        SELECT b.*, a.* FROM wildcard_projection_source a ;
            INNER JOIN (SELECT Id, Detail FROM wildcard_projection_details) b ON a.Id = b.Id ;
            ORDER BY a.Id INTO CURSOR reversed_wildcards
        Xunit.Assert.Equal("DETAIL", FieldName(2))
        Xunit.Assert.Equal("LABEL", FieldName(4))
        VerifyTable(2, "Qualified wildcards should follow projection order across a derived join", TRUE, ;
            {{1, "first", 1, "one"}, {2, "second", 2, "two"}})

        SELECT d.Id + 10 AS PlusTen, d.Decorated FROM ;
            (SELECT *, Label + '!' AS Decorated FROM wildcard_projection_source) d ;
            INTO CURSOR DerivedWildcardCursor
        VerifyTable(2, "Derived SELECT should expose fields from a mixed wildcard projection", FALSE, ;
            {{11, "one       !"}, {12, "two       !"}})
        VAR derivedStruct := DbStruct()
        IF derivedStruct[1][2] != "N" .OR. derivedStruct[1][3] != 12 .OR. ;
           derivedStruct[2][2] != "C" .OR. derivedStruct[2][3] != 11
            THROW Exception{"Derived wildcard expression metadata should use the expanded source schema"}
        ENDIF
        USE IN DerivedWildcardCursor

        SELECT TOP 1 p.Id + 10 AS PlusTen, p.*, p.Label + '!' AS Decorated ;
            FROM wildcard_projection_source p ORDER BY p.Id DESC INTO CURSOR MixedWildcardTop
        VerifyTable(1, "TOP should apply after ORDER BY to mixed wildcard projections", TRUE, ;
            {{12, 2, "two", "two       !"}})

        INSERT INTO wildcard_projection_details VALUES (1, "again")
        VAR failure := Xunit.Assert.ThrowsAny<Error>({ =>
            SELECT p.*, (SELECT d.Detail FROM wildcard_projection_details d WHERE d.Id < p.Id) AS PriorDetail ;
                FROM wildcard_projection_source p INTO CURSOR MixedWildcardCursor
        })
        Xunit.Assert.Contains("more than one record", failure:Message)
        Xunit.Assert.False(Used("MixedWildcardCursor"))
    FINALLY
        IF Used("MixedWildcardCursor")
            USE IN MixedWildcardCursor
        ENDIF
        IF Used("DuplicateWildcardCursor")
            USE IN DuplicateWildcardCursor
        ENDIF
        IF Used("JoinedWildcardCursor")
            USE IN JoinedWildcardCursor
        ENDIF
        IF Used("DerivedWildcardCursor")
            USE IN DerivedWildcardCursor
        ENDIF
        IF Used("MixedWildcardTop")
            USE IN MixedWildcardTop
        ENDIF
        IF Used("wildcard_projection_source")
            USE IN wildcard_projection_source
        ENDIF
        IF Used("wildcard_projection_details")
            USE IN wildcard_projection_details
        ENDIF
    END TRY
    RETURN

FUNCTION TestDynamicSqlNames() AS VOID
    LOCAL tableName := "dynamic_names" AS STRING
    LOCAL cursorName := "dynamic_result" AS STRING
    LOCAL columnList := "Id, Label" AS STRING
    LOCAL filterClause := "WHERE Id >= 2" AS STRING
    LOCAL nestedName := Chr(38) + "cursorName" AS STRING
    LOCAL arrayName := "dynamicValues" AS STRING
    LOCAL dynamicValues := __FoxArray{1, 1} AS __FoxArray
    CREATE CURSOR (tableName) (Id I, Label C(8))
    INSERT INTO &tableName VALUES (1, "one")
    INSERT INTO (tableName) (Id, Label) VALUES (2, "two")
    UPDATE (tableName) SET Label = "updated" WHERE Id = 2
    SELECT &columnList FROM (m.tableName) &filterClause INTO CURSOR &nestedName.
    Xunit.Assert.Equal(cursorName:ToUpperInvariant(), Alias())
    VerifyTable(1, "Macros should expand names and SQL fragments", TRUE, {{2, "updated"}})
    SELECT Id FROM &tableName ORDER BY Id INTO ARRAY (arrayName)
    Xunit.Assert.Equal(2, dynamicValues:Rows)
    Xunit.Assert.Equal(2, (INT)dynamicValues[2, 1])
    DELETE FROM (tableName) WHERE Id = 1
    Xunit.Assert.Equal(1, (INT)_TALLY)

    LOCAL prefix := "dynamic_" AS STRING
    SELECT Id FROM (tableName) WHERE Id = 2 INTO CURSOR (prefix + "computed")
    Xunit.Assert.Equal("DYNAMIC_COMPUTED", Alias())
    Xunit.Assert.Equal("dynamic_", prefix)
    Xunit.Assert.Equal("Id, Label", columnList)
    Xunit.Assert.Equal("WHERE Id >= 2", filterClause)
    Xunit.Assert.Equal(Chr(38) + "cursorName", nestedName)
    Xunit.Assert.Equal("dynamicValues", arrayName)
    Xunit.Assert.Equal("dynamic_names", tableName)

    VAR amp := Chr(38)
    VAR cycle := amp + "cycle"
    FOR VAR invalidCase := 1 TO 3
        LOCAL rejected := FALSE AS LOGIC
        TRY
            DO CASE
            CASE invalidCase == 1
                SELECT Id FROM dynamic_names INTO CURSOR &missingSqlMacro
            CASE invalidCase == 2
                SELECT Id FROM dynamic_names INTO CURSOR &cycle
            OTHERWISE
                SELECT Id FROM dynamic_names INTO CURSOR (42)
            ENDCASE
        CATCH AS Exception
            rejected := TRUE
        END TRY
        Xunit.Assert.True(rejected)
        Xunit.Assert.Equal("DYNAMIC_COMPUTED", Alias())
    NEXT
    Xunit.Assert.Equal(amp + "cycle", cycle)
    LOCAL fileName := "dynamic_ddl" AS STRING
    LOCAL projectionName := "MacroText" AS STRING
    CREATE TABLE &fileName FREE (Id I)
    ALTER TABLE (fileName) ADD COLUMN Label C(8)
    VAR sourceArray := {3, "three"}
    INSERT INTO (fileName) FROM ARRAY sourceArray
    LOCAL Id := 4 AS INT
    LOCAL Label := "four" AS STRING
    INSERT INTO &fileName FROM MEMVAR
    SELECT '&prefix.done' AS (projectionName), f.Id FROM (fileName) AS f ;
        WHERE f.Id = 4 INTO CURSOR &cursorName.
    Xunit.Assert.Equal(projectionName:ToUpperInvariant(), FieldName(1))
    VerifyTable(1, "Quoted macro expansion should consume the terminating dot", TRUE, {{ "dynamic_done", 4 }})
    DROP TABLE (fileName)
    Xunit.Assert.False(Used(fileName))
    Xunit.Assert.Equal(4, Id)
    Xunit.Assert.Equal("four", Label)
    RETURN

FUNCTION TestSelectIntoArray() AS VOID
    CREATE CURSOR sql_array_source (Id I NULL, Label C(10) NULL)
    INSERT INTO sql_array_source VALUES (1, "One")
    INSERT INTO sql_array_source VALUES (2, NULL)
    INSERT INTO sql_array_source VALUES (3, "Three")

    LOCAL arrayResult AS __FoxArray
    arrayResult := __FoxArray{1, 1}
    SELECT TOP 2 Id, Label INTO ARRAY arrayResult FROM sql_array_source ORDER BY Id DESC
    IF ALen(arrayResult, 1) != 2 .OR. ALen(arrayResult, 2) != 2 .OR. ;
       arrayResult[1, 1] != 3 .OR. arrayResult[1, 2] != "Three" .OR. ;
       arrayResult[2, 1] != 2 .OR. !IsNull(arrayResult[2, 2])
        THROW Exception{"SELECT INTO ARRAY should resize and populate a rows-by-columns array after ORDER BY and TOP"}
    ENDIF
    IF Alias() != "SQL_ARRAY_SOURCE"
        THROW Exception{"SELECT INTO ARRAY should restore the source work area"}
    ENDIF

    LOCAL plainResult := __Array{1u, TRUE} AS ARRAY
    Xunit.Assert.False(plainResult IS __FoxArray)
    SELECT Id, Label FROM sql_array_source WHERE Id = 3 INTO ARRAY plainResult
    Xunit.Assert.True(plainResult IS __FoxArray)
    VAR replacement := (__FoxArray)plainResult
    Xunit.Assert.Equal(1, replacement:Rows)
    Xunit.Assert.Equal(2, replacement:Columns)
    Xunit.Assert.Equal(3, (INT)replacement[1, 1])
    Xunit.Assert.Equal("Three", ((STRING)replacement[1, 2]):TrimEnd())

    LOCAL singleColumnResult AS __FoxArray
    singleColumnResult := __FoxArray{1}
    SELECT Id FROM sql_array_source WHERE Id = 1 INTO ARRAY singleColumnResult
    IF ALen(singleColumnResult, 1) != 1 .OR. ALen(singleColumnResult, 2) != 1 .OR. singleColumnResult[1, 1] != 1
        THROW Exception{"Single-column SELECT INTO ARRAY should produce a rows-by-one array"}
    ENDIF

    IF XSharp.MemVar.TryGet("FoxSqlCreatedArrayTarget", OUT VAR _)
        XSharp.MemVar.Release("FoxSqlCreatedArrayTarget")
    ENDIF
    SELECT Id, Label FROM sql_array_source WHERE Id = 3 INTO ARRAY FoxSqlCreatedArrayTarget
    IF !XSharp.MemVar.TryGet("FoxSqlCreatedArrayTarget", OUT VAR createdArrayValue) .OR. ;
       !(createdArrayValue IS __FoxArray VAR createdArray) .OR. ;
       ALen(createdArray, 1) != 1 .OR. ALen(createdArray, 2) != 2 .OR. ;
       createdArray[1, 1] != 3 .OR. createdArray[1, 2] != "Three"
        THROW Exception{"Nonempty SELECT INTO ARRAY should create and fill an undefined target"}
    ENDIF
    XSharp.MemVar.Release("FoxSqlCreatedArrayTarget")

    LOCAL unionResult AS __FoxArray
    unionResult := __FoxArray{1, 1}
    SELECT Id, Label FROM sql_array_source WHERE Id = 1 UNION ALL ;
        SELECT Id, Label FROM sql_array_source WHERE Id = 3 INTO ARRAY unionResult
    IF ALen(unionResult, 1) != 2 .OR. ALen(unionResult, 2) != 2 .OR. ;
       unionResult[1, 1] != 1 .OR. unionResult[2, 1] != 3
        THROW Exception{"UNION SELECT INTO ARRAY should export the combined result"}
    ENDIF

    LOCAL unchangedArray AS __FoxArray
    unchangedArray := __FoxArray{2, 2}
    unchangedArray[1, 1] := 71
    unchangedArray[1, 2] := "KEEP"
    SELECT Id, Label FROM sql_array_source WHERE Id < 0 INTO ARRAY unchangedArray
    IF ALen(unchangedArray, 1) != 2 .OR. ALen(unchangedArray, 2) != 2 .OR. ;
       unchangedArray[1, 1] != 71 .OR. unchangedArray[1, 2] != "KEEP"
        THROW Exception{"Empty SELECT INTO ARRAY should preserve the existing array"}
    ENDIF

    IF XSharp.MemVar.TryGet("FoxSqlEmptyArrayTarget", OUT VAR _)
        XSharp.MemVar.Release("FoxSqlEmptyArrayTarget")
    ENDIF
    SELECT Id FROM sql_array_source WHERE Id < 0 INTO ARRAY FoxSqlEmptyArrayTarget
    IF XSharp.MemVar.TryGet("FoxSqlEmptyArrayTarget", OUT VAR _)
        THROW Exception{"Empty SELECT INTO ARRAY should not create an undefined target"}
    ENDIF

    LOCAL scalarTarget := 42 AS INT
    LOCAL scalarTargetRejected := FALSE AS LOGIC
    TRY
        SELECT Id FROM sql_array_source WHERE Id = 1 INTO ARRAY scalarTarget
    CATCH ex AS Exception
        scalarTargetRejected := ex:Message:Contains("not an array")
    END TRY
    IF !scalarTargetRejected
        THROW Exception{"SELECT INTO ARRAY should reject a scalar target"}
    ENDIF
    IF scalarTarget != 42
        THROW Exception{"Rejected SELECT INTO ARRAY should leave the scalar target unchanged"}
    ENDIF

    USE IN sql_array_source
    RETURN

FUNCTION TestSelectIntoTable() AS VOID
    LOCAL previousSafety := SetSafety() AS LOGIC
    LOCAL tablePath := System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), "FoxSqlIntoTableTest.DBF") AS STRING
    LOCAL emptyTablePath := System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), "FoxSqlIntoTableEmptyTest.DBF") AS STRING
    TRY
        SetSafety(FALSE)
        IF Used("FoxSqlIntoTableTest")
            DbCloseArea("FoxSqlIntoTableTest")
        ENDIF
        IF Used("FoxSqlIntoTableEmptyTest")
            DbCloseArea("FoxSqlIntoTableEmptyTest")
        ENDIF
        IF System.IO.File.Exists(tablePath)
            System.IO.File.Delete(tablePath)
        ENDIF
        IF System.IO.File.Exists(emptyTablePath)
            System.IO.File.Delete(emptyTablePath)
        ENDIF

        CREATE CURSOR sql_table_source (Id I NULL, Label C(10) NULL)
        INSERT INTO sql_table_source VALUES (1, "One")
        INSERT INTO sql_table_source VALUES (2, NULL)
        INSERT INTO sql_table_source VALUES (3, "Three")
        CREATE TABLE (tablePath) (OldValue I, OldMemo M)
        INSERT INTO FoxSqlIntoTableTest VALUES (99, "original memo")
        USE IN FoxSqlIntoTableTest

        LOCAL blockedSwap := FALSE AS LOGIC
        VAR lockedTable := System.IO.File.Open(System.IO.Path.ChangeExtension(tablePath, ".FPT"), System.IO.FileMode.Open, ;
            System.IO.FileAccess.Read, System.IO.FileShare.ReadWrite)
        TRY
            SELECT Id, Label FROM sql_table_source INTO TABLE (tablePath)
        CATCH AS System.IO.IOException
            blockedSwap := TRUE
        FINALLY
            lockedTable:Dispose()
        END TRY
        Xunit.Assert.True(blockedSwap)
        Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "FoxSqlIntoTableTest", TRUE, FALSE))
        VerifyTable(1, "A blocked SELECT destination swap must preserve original rows", TRUE, {{99, "original memo"}})

        SELECT Id, Label FROM sql_table_source INTO TABLE (tablePath) ORDER BY Id DESC
        IF !Used("FoxSqlIntoTableTest") .OR. Alias() != "FOXSQLINTOTABLETEST" .OR. ;
           RecCount() != 3 .OR. FCount() != 2 .OR. FieldName(1) != "ID" .OR. FieldName(2) != "LABEL"
            THROW Exception{"SELECT INTO TABLE should replace the existing table and select the new DBF"}
        ENDIF
        GO TOP
        IF FieldGet(1) != 3 .OR. FieldGet(2) != "Three"
            THROW Exception{"SELECT INTO TABLE should preserve ordered result rows"}
        ENDIF
        IF !Used("sql_table_source")
            THROW Exception{"SELECT INTO TABLE should leave its source cursor open"}
        ENDIF

        LOCAL stageFailed := FALSE AS LOGIC
        LOCAL failStage := { sender, args =>
            IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileCreate .AND. ;
                sender:Alias:StartsWith("SQLSEL", StringComparison.OrdinalIgnoreCase)
                THROW InvalidOperationException{"Injected SELECT destination stage failure"}
            ENDIF
        } AS XSharp.DbNotifyEventHandler
        CoreDb.Notify += failStage
        TRY
            SELECT Id FROM sql_table_source INTO TABLE (emptyTablePath)
        CATCH AS Exception
            stageFailed := TRUE
        FINALLY
            CoreDb.Notify -= failStage
        END TRY
        Xunit.Assert.True(stageFailed)
        Xunit.Assert.False(System.IO.File.Exists(emptyTablePath))

        SELECT Id, Label FROM sql_table_source WHERE Id < 0 INTO TABLE (emptyTablePath)
        IF Alias() != "FOXSQLINTOTABLEEMPTYTEST" .OR. RecCount() != 0 .OR. ;
           FCount() != 2 .OR. FieldName(1) != "ID" .OR. FieldName(2) != "LABEL"
            THROW Exception{"Empty SELECT INTO TABLE should create an empty DBF with the result schema"}
        ENDIF
    FINALLY
        IF Used("FoxSqlIntoTableTest")
            DbCloseArea("FoxSqlIntoTableTest")
        ENDIF
        IF Used("FoxSqlIntoTableEmptyTest")
            DbCloseArea("FoxSqlIntoTableEmptyTest")
        ENDIF
        IF Used("sql_table_source")
            DbCloseArea("sql_table_source")
        ENDIF
        IF System.IO.File.Exists(tablePath)
            System.IO.File.Delete(tablePath)
        ENDIF
        IF System.IO.File.Exists(emptyTablePath)
            System.IO.File.Delete(emptyTablePath)
        ENDIF
        SetSafety(previousSafety)
    END TRY
    RETURN

FUNCTION CheckImplicitSelectResult(expected AS INT) AS VOID
    Xunit.Assert.Equal("QUERY", Alias())
    Xunit.Assert.True((LOGIC)DbInfo(DBI_READONLY))
    Xunit.Assert.True((LOGIC)DbInfo(DBI_ISTEMPORARY))
    Xunit.Assert.Equal(expected, (INT)RecCount())
    Xunit.Assert.Equal(expected, (INT)_TALLY)
    Xunit.Assert.Equal(expected, RuntimeState.Tally)
    Xunit.Assert.Equal(1, (INT)RecNo())
    Xunit.Assert.Equal(expected == 0, Eof())
    RETURN

FUNCTION TestImplicitSelectCursor() AS VOID
    CREATE CURSOR implicit_src (Id I)
    INSERT INTO implicit_src VALUES (1)
    INSERT INTO implicit_src VALUES (2)
    SELECT * FROM implicit_src
    CheckImplicitSelectResult(2)
    Xunit.Assert.False(Used("QUERYRESULT"))
    VAR firstPath := (STRING)DbInfo(DBI_FULLPATH)
    VAR denied := Xunit.Assert.ThrowsAny<XSharp.Error>({ =>
        REPLACE Id WITH 9
    })
    Xunit.Assert.True(denied:Gencode == XSharp.Gencode.EG_READONLY)
    Xunit.Assert.Equal(1, (INT)FieldGet(1))

    SELECT Id FROM implicit_src WHERE Id < 0
    CheckImplicitSelectResult(0)
    Xunit.Assert.False(System.IO.File.Exists(firstPath))

    SELECT a.Id FROM implicit_src a LEFT JOIN implicit_src b ON a.Id = b.Id WHERE a.Id = 2
    CheckImplicitSelectResult(1)
    Xunit.Assert.Equal(2, (INT)FieldGet(1))

    SELECT Id FROM implicit_src UNION ALL SELECT Id FROM implicit_src
    CheckImplicitSelectResult(4)
    VAR parsed := FoxEmbeddedSQL.ParseSqlSelect("SELECT COUNT(*) AS hits FROM implicit_src WHERE Id IN (SELECT Id FROM implicit_src)")
    FOR VAR pass := 1 TO 2
        FoxEmbeddedSQL.ExecuteSelect(parsed)
        CheckImplicitSelectResult(1)
        Xunit.Assert.Equal(pass + 1, (INT)FieldGet(1))
        Xunit.Assert.True(String.IsNullOrEmpty(parsed:TargetCursor))
        IF pass == 1
            INSERT INTO implicit_src VALUES (3)
        ENDIF
    NEXT
    VAR lastPath := (STRING)DbInfo(DBI_FULLPATH)
    USE IN QUERY
    Xunit.Assert.False(System.IO.File.Exists(lastPath))
    RETURN

FUNCTION TestImplicitSelectReplacement() AS VOID
    CREATE CURSOR implicit_src (Id I)
    INSERT INTO implicit_src VALUES (7)
    SELECT * FROM implicit_src INTO CURSOR QUERYRESULT READWRITE
    REPLACE Id WITH 99
    CREATE CURSOR Query (OldId I)
    INSERT INTO Query VALUES (1)
    VAR oldArea := VoDbGetSelect()
    VAR oldPath := (STRING)DbInfo(DBI_FULLPATH)

    SELECT * FROM implicit_src
    CheckImplicitSelectResult(1)
    Xunit.Assert.Equal(oldArea, VoDbGetSelect())
    Xunit.Assert.False(System.IO.File.Exists(oldPath))
    Xunit.Assert.Equal(7, (INT)FieldGet(1))
    SELECT Id + 1 AS NextId FROM Query
    CheckImplicitSelectResult(1)
    Xunit.Assert.Equal(oldArea, VoDbGetSelect())
    Xunit.Assert.False(System.IO.File.Exists(DBF()))
    Xunit.Assert.Equal("NEXTID", FieldName(1))
    Xunit.Assert.Equal(8, (INT)FieldGet(1))

    SELECT implicit_src
    _TALLY := 17
    Xunit.Assert.ThrowsAny<Exception>({ =>
        SELECT implicit_src.MissingColumn FROM implicit_src
    })
    Xunit.Assert.Equal("IMPLICIT_SRC", Alias())
    Xunit.Assert.Equal(17, (INT)_TALLY)
    Xunit.Assert.Equal(1, RuntimeState.Tally)
    SELECT Query
    Xunit.Assert.Equal(oldArea, VoDbGetSelect())
    Xunit.Assert.Equal(8, (INT)FieldGet(1))
    SELECT QUERYRESULT
    Xunit.Assert.False((LOGIC)DbInfo(DBI_READONLY))
    Xunit.Assert.Equal(99, (INT)FieldGet(1))
    RETURN

FUNCTION TestSelectCursorOptions() AS VOID
    LOCAL previousErrorBlock := ErrorBlock() AS USUAL
    LOCAL readOnlyErrorCaught := FALSE AS LOGIC
    CREATE CURSOR sql_cursor_options_source (Id I)
    INSERT INTO sql_cursor_options_source VALUES (1)

    SELECT Id FROM sql_cursor_options_source INTO CURSOR SqlCursorDefault
    DbSelectArea("SqlCursorDefault")
    IF !(LOGIC)DbInfo(DBI_READONLY) .OR. FieldGet(1) != 1
        THROW Exception{"Default INTO CURSOR output should be read-only and leave its source unchanged"}
    ENDIF
    // A custom ErrorBlock keeps the expected read-only error catchable in the
    // test runner instead of invoking the default interactive error dialog.
    ErrorBlock({|oError| ThrowEmbeddedSqlTestError(oError)})
    TRY
        REPLACE Id WITH 9 IN SqlCursorDefault
    CATCH e AS Exception
        IF e IS XSharp.Error VAR xError
            IF xError:Gencode != XSharp.Gencode.EG_READONLY
                THROW Exception{"Updating a read-only SELECT cursor reported the wrong error: " + e:ToString()}
            ENDIF
        ELSE
            THROW Exception{"Updating a read-only SELECT cursor did not report an X# runtime error: " + e:ToString()}
        ENDIF
        readOnlyErrorCaught := TRUE
    FINALLY
        ErrorBlock(previousErrorBlock)
    END TRY
    IF !readOnlyErrorCaught .OR. FieldGet(1) != 1
        THROW Exception{"REPLACE on a read-only SELECT cursor should fail without changing its value"}
    ENDIF
    ErrorBlock({|oError| IgnoreEmbeddedSqlTestError(oError)})
    TRY
        REPLACE Id WITH 10 IN SqlCursorDefault
    FINALLY
        ErrorBlock(previousErrorBlock)
    END TRY
    IF FieldGet(1) != 1
        THROW Exception{"A returning error handler must not allow REPLACE to change a read-only cursor"}
    ENDIF
    DbSelectArea("sql_cursor_options_source")
    IF FieldGet(1) != 1
        THROW Exception{"Default INTO CURSOR output should not modify its source"}
    ENDIF

    SELECT Id FROM sql_cursor_options_source INTO CURSOR SqlCursorNoFilter NOFILTER
    DbSelectArea("SqlCursorNoFilter")
    IF !(LOGIC)DbInfo(DBI_READONLY) .OR. FieldGet(1) != 1
        THROW Exception{"NOFILTER should preserve the default read-only cursor behavior"}
    ENDIF

    SELECT Id FROM sql_cursor_options_source INTO CURSOR SqlCursorReadWrite READWRITE
    DbSelectArea("SqlCursorReadWrite")
    IF (LOGIC)DbInfo(DBI_READONLY)
        THROW Exception{"READWRITE should allow editing the result cursor without changing its source"}
    ENDIF
    REPLACE Id WITH 2 IN SqlCursorReadWrite
    IF FieldGet(1) != 2
        THROW Exception{"READWRITE cursor should accept updates"}
    ENDIF
    DbSelectArea("sql_cursor_options_source")
    IF FieldGet(1) != 1
        THROW Exception{"READWRITE cursor updates should not change the source"}
    ENDIF

    SELECT Id FROM sql_cursor_options_source INTO CURSOR SqlCursorNoFilterReadWrite NOFILTER READWRITE
    DbSelectArea("SqlCursorNoFilterReadWrite")
    IF (LOGIC)DbInfo(DBI_READONLY)
        THROW Exception{"NOFILTER READWRITE should allow editing the result cursor without changing its source"}
    ENDIF
    REPLACE Id WITH 3 IN SqlCursorNoFilterReadWrite
    IF FieldGet(1) != 3
        THROW Exception{"NOFILTER READWRITE cursor should accept updates"}
    ENDIF

    IF Used("SqlCursorDefault")
        DbCloseArea("SqlCursorDefault")
    ENDIF
    IF Used("SqlCursorNoFilter")
        DbCloseArea("SqlCursorNoFilter")
    ENDIF
    IF Used("SqlCursorReadWrite")
        DbCloseArea("SqlCursorReadWrite")
    ENDIF
    IF Used("SqlCursorNoFilterReadWrite")
        DbCloseArea("SqlCursorNoFilterReadWrite")
    ENDIF
    USE IN sql_cursor_options_source
    RETURN

FUNCTION TestSelectCursorReuse() AS VOID
    LOCAL previousErrorBlock := ErrorBlock() AS USUAL
    LOCAL queryErrorCaught := FALSE AS LOGIC
    CREATE CURSOR sql_cursor_reuse_source (Id I, Label C(12))
    INSERT INTO sql_cursor_reuse_source VALUES (1, "one")
    INSERT INTO sql_cursor_reuse_source VALUES (2, "two")

    ErrorBlock({|oError| ThrowEmbeddedSqlTestError(oError)})
    TRY
        SELECT Label AS OldValue FROM sql_cursor_reuse_source WHERE Id = 1 INTO CURSOR SqlCursorReuse
        DbSelectArea("SqlCursorReuse")
        LOCAL targetArea := (DWORD)Select() AS DWORD
        DbSetFilter("OldValue = 'one'")
        IF String.IsNullOrWhiteSpace((STRING)DbInfo(DBI_DBFILTER))
            THROW Exception{"Could not establish the old target filter for cursor reuse test"}
        ENDIF

        SELECT Label FROM sql_cursor_reuse_source WHERE Id = 2 INTO CURSOR SqlCursorReuse
        IF Alias() != "SQLCURSORREUSE" .OR. (DWORD)Select() != targetArea
            THROW Exception{"SELECT INTO CURSOR should reuse the target alias and its work area"}
        ENDIF
        IF FCount() != 1 .OR. FieldName(1) != "LABEL" .OR. RecCount() != 1 .OR. ;
           AllTrim((STRING)FieldGet(1)) != "two"
            THROW Exception{"Replacing an INTO CURSOR target should replace its schema and rows"}
        ENDIF
        IF !String.IsNullOrWhiteSpace((STRING)DbInfo(DBI_DBFILTER))
            THROW Exception{"Replacing an INTO CURSOR target should clear its old filter"}
        ENDIF
        IF !(LOGIC)DbInfo(DBI_READONLY)
            THROW Exception{"A replacement INTO CURSOR should apply the new query's default read-only setting"}
        ENDIF

        // A source-open/preflight error occurs before VFP starts replacing the
        // target, so the existing cursor and its work area must remain intact.
        LOCAL queryErrorBlock := ErrorBlock() AS USUAL
        ErrorBlock({|oError| ThrowEmbeddedSqlTestError(oError)})
        TRY
            SELECT Label FROM missing_cursor_reuse_source INTO CURSOR SqlCursorReuse
        CATCH AS Exception
            queryErrorCaught := TRUE
        FINALLY
            ErrorBlock(queryErrorBlock)
        END TRY
        IF !queryErrorCaught .OR. !Used("SqlCursorReuse") .OR. ;
           (DWORD)Select("SqlCursorReuse") != targetArea
            THROW Exception{"A preflight SELECT failure should preserve the existing INTO CURSOR target"}
        ENDIF
        DbSelectArea("SqlCursorReuse")
        IF FCount() != 1 .OR. FieldName(1) != "LABEL" .OR. RecCount() != 1 .OR. ;
           AllTrim((STRING)FieldGet(1)) != "two"
            THROW Exception{"A preflight SELECT failure changed the existing target cursor"}
        ENDIF
    FINALLY
        ErrorBlock(previousErrorBlock)
        IF Used("SqlCursorReuse")
            DbCloseArea("SqlCursorReuse")
        ENDIF
        IF Used("sql_cursor_reuse_source")
            DbCloseArea("sql_cursor_reuse_source")
        ENDIF
    END TRY
    RETURN

FUNCTION TestSelectSourceWorkAreaOwnership() AS VOID
    LOCAL projectionErrorCaught := FALSE AS LOGIC

    CREATE CURSOR SrcScopeA (Id I)
    CREATE CURSOR SrcScopeB (Id I)
    TRY
        INSERT INTO SrcScopeA VALUES (1)
        INSERT INTO SrcScopeA VALUES (2)
        INSERT INTO SrcScopeB VALUES (1)
        INSERT INTO SrcScopeB VALUES (2)

        // Sources already owned by the caller remain open after SELECT.
        SELECT a.Id FROM SrcScopeA a INTO CURSOR SrcAutoResult
        VerifyTable(2, "SELECT should return rows from an open source", FALSE)
        IF !Used("SrcScopeA") .OR. Alias() != "SRCAUTORESULT"
            THROW Exception{"A successful SELECT should preserve its open source and select its result"}
        ENDIF
        USE IN SrcAutoResult

        // The ownership behavior applies to each source in a join.
        SELECT a.Id FROM SrcScopeA a INNER JOIN SrcScopeB b ON a.Id = b.Id ;
            INTO CURSOR SrcJoinResult
        VerifyTable(2, "SELECT should return rows from open join sources", FALSE)
        IF !Used("SrcScopeA") .OR. !Used("SrcScopeB") .OR. Alias() != "SRCJOINRESULT"
            THROW Exception{"A successful joined SELECT should preserve its open sources and select its result"}
        ENDIF
        USE IN SrcJoinResult

        // Projection validation fails after selecting the source. Preserve the
        // current error-path work-area behavior.
        TRY
            SELECT ISNULL(Id) + 1 AS InvalidValue FROM SrcScopeA INTO CURSOR SrcErrorResult
        CATCH AS Exception
            projectionErrorCaught := TRUE
        END TRY
        IF !projectionErrorCaught
            THROW Exception{"The invalid projection should fail"}
        ENDIF
        IF !Used("SrcScopeA")
            THROW Exception{"A projection error should leave its source open"}
        ENDIF
        IF Alias() != ""
            THROW Exception{"A projection error should preserve the current empty active-alias state"}
        ENDIF
        IF Used("SrcErrorResult")
            THROW Exception{"A failed projection should not leave a result cursor open"}
        ENDIF
    FINALLY
        IF Used("SrcAutoResult")
            USE IN SrcAutoResult
        ENDIF
        IF Used("SrcJoinResult")
            USE IN SrcJoinResult
        ENDIF
        IF Used("SrcErrorResult")
            USE IN SrcErrorResult
        ENDIF
        IF Used("SrcScopeA")
            USE IN SrcScopeA
        ENDIF
        IF Used("SrcScopeB")
            USE IN SrcScopeB
        ENDIF
    END TRY

    LOCAL closedSourceDirectory := System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), ;
        "FoxSqlClosedJoin" + Guid.NewGuid():ToString("N")) AS STRING
    LOCAL previousDefault := SetDefault() AS STRING
    LOCAL closedSourcePaths := List<STRING>{} AS List<STRING>
    TRY
        System.IO.Directory.CreateDirectory(closedSourceDirectory)
        SetDefault(closedSourceDirectory)
        CREATE TABLE ClosedJoinLeft (Id I)
        CREATE TABLE ClosedJoinMiddle (Id I)
        CREATE TABLE ClosedJoinRight (Id I)
        closedSourcePaths:Add(("ClosedJoinLeft")->DbInfo(DBI_FULLPATH))
        closedSourcePaths:Add(("ClosedJoinMiddle")->DbInfo(DBI_FULLPATH))
        closedSourcePaths:Add(("ClosedJoinRight")->DbInfo(DBI_FULLPATH))
        INSERT INTO ClosedJoinLeft VALUES (1)
        INSERT INTO ClosedJoinLeft VALUES (2)
        INSERT INTO ClosedJoinMiddle VALUES (2)
        INSERT INTO ClosedJoinRight VALUES (2)
        INSERT INTO ClosedJoinRight VALUES (3)
        DbCloseArea("ClosedJoinLeft")
        DbCloseArea("ClosedJoinMiddle")
        DbCloseArea("ClosedJoinRight")

        SELECT l.Id, m.Id, r.Id ;
            FROM ClosedJoinLeft l ;
            LEFT JOIN (ClosedJoinMiddle m RIGHT JOIN ClosedJoinRight r ON m.Id = r.Id) ;
                ON l.Id = r.Id ;
            ORDER BY l.Id INTO CURSOR ClosedJoinResult
        VerifyTable(2, "Grouped joins should open closed DBF sources and preserve joined rows", FALSE, ;
            { {1, NULL, NULL}, {2, 2, 2} } )
        IF Used("ClosedJoinLeft") .OR. Used("ClosedJoinMiddle") .OR. Used("ClosedJoinRight")
            THROW Exception{"A successful grouped SELECT should close only its automatically opened DBF sources"}
        ENDIF
        IF Used("ClosedJoinResult")
            DbCloseArea("ClosedJoinResult")
        ENDIF
    FINALLY
        IF Used("ClosedJoinResult")
            DbCloseArea("ClosedJoinResult")
        ENDIF
        FOREACH VAR sourceAlias IN <STRING>{"ClosedJoinLeft", "ClosedJoinMiddle", "ClosedJoinRight"}
            IF Used(sourceAlias)
                DbCloseArea(sourceAlias)
            ENDIF
        NEXT
        SetDefault(previousDefault)
        FOREACH VAR sourcePath IN closedSourcePaths
            FOREACH VAR extension IN <STRING>{".DBF", ".FPT", ".CDX"}
                VAR filePath := System.IO.Path.ChangeExtension(sourcePath, extension)
                IF System.IO.File.Exists(filePath)
                    System.IO.File.Delete(filePath)
                ENDIF
            NEXT
        NEXT
        IF System.IO.Directory.Exists(closedSourceDirectory)
            System.IO.Directory.Delete(closedSourceDirectory)
        ENDIF
    END TRY
    RETURN

FUNCTION TestInsertFromSelect() AS VOID
    LOCAL previousErrorBlock := ErrorBlock() AS USUAL
    LOCAL mismatchErrorCaught := FALSE AS LOGIC
    CREATE CURSOR insert_select_source (Id I, Label C(12), Amount N(8,2))
    INSERT INTO insert_select_source VALUES (1, "one", 1.25)
    INSERT INTO insert_select_source VALUES (2, "two", 2.50)
    INSERT INTO insert_select_source VALUES (2, "two-copy", 3.75)

    CREATE CURSOR insert_select_target (Id I, Label C(12), Amount N(8,2))
    INSERT INTO insert_select_target (Label, Id, Amount) ;
        SELECT Label, Id, Amount FROM insert_select_source WHERE Id = 1
    IF RecCount("insert_select_target") != 1 .OR. _TALLY != 1
        THROW Exception{"INSERT SELECT with a field list should insert one row and set _TALLY"}
    ENDIF
    IF insert_select_target->Id != 1 .OR. AllTrim(insert_select_target->Label) != "one" .OR. insert_select_target->Amount != 1.25
        THROW Exception{"INSERT SELECT should map SELECT expressions to listed target fields by position"}
    ENDIF

    INSERT INTO insert_select_target SELECT Id, Label, Amount FROM insert_select_source WHERE Id = 2
    IF RecCount("insert_select_target") != 3 .OR. _TALLY != 2
        THROW Exception{"INSERT SELECT should preserve duplicate source rows and report the inserted count"}
    ENDIF

    INSERT INTO insert_select_target SELECT Id, Label, Amount FROM insert_select_source WHERE Id < 0
    IF RecCount("insert_select_target") != 3 .OR. _TALLY != 0
        THROW Exception{"An empty INSERT SELECT should insert zero rows and set _TALLY to zero"}
    ENDIF

    DbSelectArea("insert_select_source")
    ErrorBlock({|oError| ThrowEmbeddedSqlTestError(oError)})
    TRY
        INSERT INTO insert_select_target (Id, Label) SELECT Id, Label, Amount FROM insert_select_source
    CATCH
        mismatchErrorCaught := TRUE
    FINALLY
        ErrorBlock(previousErrorBlock)
    END TRY
    IF !mismatchErrorCaught .OR. RecCount("insert_select_target") != 3
        THROW Exception{"A source/target column-count mismatch should fail before inserting rows"}
    ENDIF
    IF Alias() != "INSERT_SELECT_SOURCE"
        THROW Exception{"INSERT SELECT should restore the previously selected work area"}
    ENDIF

    IF Used("insert_select_target")
        DbCloseArea("insert_select_target")
    ENDIF
    IF Used("insert_select_source")
        DbCloseArea("insert_select_source")
    ENDIF
    RETURN

FUNCTION TestDropTable() AS VOID
    LOCAL databaseDirectory := System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), "FoxSqlDrop" + Guid.NewGuid():ToString("N")) AS STRING
    LOCAL databasePath := System.IO.Path.Combine(databaseDirectory, "DropTest") AS STRING
    LOCAL databaseName := System.IO.Path.GetFileName(databasePath):ToUpper() AS STRING
    LOCAL previousDatabase := XSharp.RDD.Dbc.GetCurrent() AS XSharp.RDD.DbcDatabase
    LOCAL previousDefault := SetDefault() AS STRING
    LOCAL previousErrorBlock := ErrorBlock() AS USUAL
    LOCAL openTablePath := "" AS STRING
    LOCAL closedTablePath := "" AS STRING
    LOCAL missingTableErrorCaught := FALSE AS LOGIC

    TRY
        System.IO.Directory.CreateDirectory(databaseDirectory)
        SetDefault(databaseDirectory)
        IF !XSharp.RDD.Dbc.Create(databasePath) .OR. !XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE)
            THROW Exception{"Could not create a temporary database for DROP TABLE tests"}
        ENDIF
        XSharp.RDD.Dbc.Select(databaseName)

        CREATE TABLE DropOpenTable (Id I)
        openTablePath := ("DropOpenTable")->DbInfo(DBI_FULLPATH)
        DROP TABLE DropOpenTable
        IF Used("DropOpenTable")
            THROW Exception{"DROP TABLE should close the open target"}
        ENDIF
        IF System.IO.File.Exists(openTablePath)
            THROW Exception{"DROP TABLE should delete the DBF file: " + openTablePath}
        ENDIF

        CREATE TABLE DropClosedTable (Id I)
        closedTablePath := ("DropClosedTable")->DbInfo(DBI_FULLPATH)
        DbCloseArea("DropClosedTable")
        DROP TABLE DropClosedTable
        IF System.IO.File.Exists(closedTablePath)
            THROW Exception{"DROP TABLE should delete an unopened table's DBF file"}
        ENDIF

        ErrorBlock({|oError| ThrowEmbeddedSqlTestError(oError)})
        TRY
            DROP TABLE MissingDropTable
        CATCH
            missingTableErrorCaught := TRUE
        FINALLY
            ErrorBlock(previousErrorBlock)
        END TRY
        IF !missingTableErrorCaught
            THROW Exception{"DROP TABLE should report an error when the target is not in the active database"}
        ENDIF
    FINALLY
        IF Used("DropOpenTable")
            DbCloseArea("DropOpenTable")
        ENDIF
        IF Used("DropClosedTable")
            DbCloseArea("DropClosedTable")
        ENDIF
        XSharp.RDD.Dbc.Close(databaseName)
        SetDefault(previousDefault)
        IF previousDatabase == NULL_OBJECT
            XSharp.RDD.Dbc.Select()
        ELSE
            XSharp.RDD.Dbc.Select(previousDatabase:Name)
        ENDIF
        FOREACH VAR extension IN <STRING>{".DBC", ".DCT", ".DCX"}
            VAR databaseFile := databasePath + extension
            IF System.IO.File.Exists(databaseFile)
                System.IO.File.Delete(databaseFile)
            ENDIF
        NEXT
        FOREACH VAR tablePath IN <STRING>{openTablePath, closedTablePath}
            IF !String.IsNullOrEmpty(tablePath)
                FOREACH VAR extension IN <STRING>{".DBF", ".FPT", ".CDX"}
                    VAR tableFile := System.IO.Path.ChangeExtension(tablePath, extension)
                    IF System.IO.File.Exists(tableFile)
                        System.IO.File.Delete(tableFile)
                    ENDIF
                NEXT
            ENDIF
        NEXT
        IF System.IO.Directory.Exists(databaseDirectory)
            System.IO.Directory.Delete(databaseDirectory)
        ENDIF
    END TRY
    RETURN

STATIC FUNCTION VerifyFailedDdlReopen(aliasName AS STRING, openNumber AS INT, command AS System.Action) AS VOID
    LOCAL remaining := openNumber AS INT
    LOCAL failed := FALSE AS LOGIC
    LOCAL failReopen := { sender, args =>
        IF remaining > 0 .AND. args:Type == XSharp.RDD.Enums.DbNotificationType.FileOpen .AND. ;
            String.Equals(sender:Alias, aliasName, StringComparison.OrdinalIgnoreCase)
            remaining--
            IF remaining == 0
                THROW InvalidOperationException{"Injected DDL reopen failure"}
            ENDIF
        ENDIF
    } AS XSharp.DbNotifyEventHandler
    CoreDb.Notify += failReopen
    TRY
        command()
    CATCH AS Exception
        failed := TRUE
    FINALLY
        CoreDb.Notify -= failReopen
    END TRY
    Xunit.Assert.True(failed)
    Xunit.Assert.Equal(0, remaining)
    RETURN

FUNCTION TestAlterTableColumns() AS VOID
    LOCAL databaseDirectory := System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), "FoxSqlAlter" + Guid.NewGuid():ToString("N")) AS STRING
    LOCAL databasePath := System.IO.Path.Combine(databaseDirectory, "AlterTest") AS STRING
    LOCAL databaseName := System.IO.Path.GetFileName(databasePath):ToUpper() AS STRING
    LOCAL previousDatabase := XSharp.RDD.Dbc.GetCurrent() AS XSharp.RDD.DbcDatabase
    LOCAL previousDefault := SetDefault() AS STRING
    LOCAL previousErrorBlock := ErrorBlock() AS USUAL
    LOCAL linkedTablePath := "" AS STRING
    LOCAL freeTablePath := "" AS STRING
    LOCAL missingColumnErrorCaught := FALSE AS LOGIC

    TRY
        System.IO.Directory.CreateDirectory(databaseDirectory)
        SetDefault(databaseDirectory)
        IF !XSharp.RDD.Dbc.Create(databasePath) .OR. !XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE)
            THROW Exception{"Could not create a temporary database for ALTER TABLE tests"}
        ENDIF
        XSharp.RDD.Dbc.Select(databaseName)

        CREATE CURSOR AlterTemporary (Id I, Notes M)
        VAR temporaryPath := (STRING)DbInfo(DBI_FULLPATH)
        INSERT INTO AlterTemporary VALUES (1, "kept memo")
        ALTER TABLE AlterTemporary ADD COLUMN Extra I
        SELECT AlterTemporary
        Xunit.Assert.True((LOGIC)DbInfo(DBI_ISTEMPORARY))
        SELECT Id, Notes FROM AlterTemporary INTO CURSOR AlterTemporaryResult
        VerifyTable(1, "ALTER should preserve a temporary cursor and its memo values", TRUE, {{1, "kept memo"}})
        USE IN AlterTemporary
        Xunit.Assert.False(System.IO.File.Exists(temporaryPath))

        VAR database := XSharp.RDD.DbcManager.ActiveDatabase
        VAR callerArea := VoDbGetSelect()
        VerifyFailedDdlReopen("CreateRollback", 1, { =>
            CREATE TABLE CreateRollback (Id I, Notes M)
        })
        Xunit.Assert.Null(database:FindTable("CreateRollback"))
        Xunit.Assert.False(System.IO.File.Exists(System.IO.Path.Combine(databaseDirectory, "CreateRollback.dbf")))
        Xunit.Assert.False(System.IO.File.Exists(System.IO.Path.Combine(databaseDirectory, "CreateRollback.fpt")))
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())
        CREATE TABLE CreateRollback (Id I, Notes M)
        Xunit.Assert.NotNull(database:FindTable("CreateRollback"))
        USE IN CreateRollback

        CREATE TABLE RestoreFree FREE (Id I, Notes M)
        INDEX ON Id TAG RestoreId
        INSERT INTO RestoreFree VALUES (7, "original")
        DbGoTop()
        callerArea := VoDbGetSelect()
        VerifyFailedDdlReopen("RestoreFree", 1, { =>
            CREATE TABLE RestoreFree (Id I)
        })
        Xunit.Assert.Null(database:FindTable("RestoreFree"))
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())
        Xunit.Assert.Equal(1, (INT)OrdCount())
        VerifyTable(1, "Failed CREATE preserves the original rows and memo", TRUE, {{7, "original"}})
        VAR lockedTablePath := System.IO.Path.Combine(databaseDirectory, "RestoreFree.dbf")
        LOCAL lockedCreateFailed := FALSE AS LOGIC
        VAR lockedFile := System.IO.File.Open(lockedTablePath, System.IO.FileMode.Open, ;
            System.IO.FileAccess.ReadWrite, System.IO.FileShare.None)
        TRY
            TRY
                CREATE TABLE RestoreFree (Id I)
            CATCH AS System.IO.IOException
                lockedCreateFailed := TRUE
            END TRY
        FINALLY
            lockedFile:Dispose()
        END TRY
        Xunit.Assert.True(lockedCreateFailed)
        Xunit.Assert.Null(database:FindTable("RestoreFree"))
        Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", lockedTablePath, "RestoreFree", FALSE, FALSE))
        VerifyTable(1, "CREATE lock conflict preserves the original table", TRUE, {{7, "original"}})

        CREATE TABLE AlterTarget (Id I, Label C(12), Notes M)
        Xunit.Assert.False((LOGIC)DbInfo(DBI_SHARED))
        linkedTablePath := ("AlterTarget")->DbInfo(DBI_FULLPATH)
        INDEX ON Id TAG IdTag
        INDEX ON Label TAG LabelTag
        INSERT INTO AlterTarget VALUES (1, "first", "memo one")
        INSERT INTO AlterTarget VALUES (2, "second", "memo two")

        VAR originalRegistration := database:FindTable("AlterTarget")
        VAR originalFieldId := originalRegistration:Fields[1]:ObjectID
        callerArea := VoDbGetSelect()
        VerifyFailedDdlReopen("AlterTarget", 2, { =>
            ALTER TABLE AlterTarget ADD COLUMN FailedColumn C(8)
        })
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())
        Xunit.Assert.Equal(0, (INT)FieldPos("FailedColumn"))
        Xunit.Assert.Equal(3, database:FindTable("AlterTarget"):Fields:Count)
        VerifyFailedDdlReopen("AlterTarget", 2, { =>
            ALTER TABLE AlterTarget DROP COLUMN Notes
        })
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())
        Xunit.Assert.Equal(originalRegistration:ObjectID, database:FindTable("AlterTarget"):ObjectID)
        Xunit.Assert.Equal(originalFieldId, database:FindTable("AlterTarget"):Fields[1]:ObjectID)
        Xunit.Assert.Equal(2, (INT)OrdCount())
        VerifyTable(2, "Failed ALTER preserves rows and memo values", FALSE, ;
            {{1, "first", "memo one"}, {2, "second", "memo two"}})

        ALTER TABLE AlterTarget ADD COLUMN AddedColumnName C(8)
        IF FieldPos("AddedColumnName") == 0 .OR. RecCount() != 2 .OR. OrdCount() != 2
            THROW Exception{"ALTER TABLE ADD should preserve rows and existing indexes"}
        ENDIF
        LOCAL linkedTable := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("AlterTarget") AS XSharp.RDD.DbcTable
        IF linkedTable == NULL_OBJECT .OR. linkedTable:Fields:Count != 4 .OR. ;
                linkedTable:Fields[3]:ObjectName != "AddedColumnName"
            THROW Exception{"ALTER TABLE ADD should synchronize linked DBC field metadata"}
        ENDIF

        ALTER TABLE AlterTarget ALTER COLUMN Label C(20)
        IF DbStruct()[2][3] != 20 .OR. RecCount() != 2 .OR. OrdCount() != 2
            THROW Exception{"ALTER TABLE ALTER should change the field width and preserve rows and indexes"}
        ENDIF
        SET ORDER TO TAG LabelTag
        IF !DbSeek("second")
            THROW Exception{"ALTER TABLE ALTER should rebuild an index over the altered column"}
        ENDIF
        SET ORDER TO TAG IdTag

        ALTER TABLE AlterTarget DROP COLUMN AddedColumnName
        IF FieldPos("AddedColumnName") != 0 .OR. RecCount() != 2 .OR. OrdCount() != 2
            THROW Exception{"ALTER TABLE DROP should remove the field and preserve rows and indexes"}
        ENDIF
        linkedTable := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("AlterTarget")
        IF linkedTable == NULL_OBJECT .OR. linkedTable:Fields:Count != 3
            THROW Exception{"ALTER TABLE DROP should synchronize linked DBC field metadata"}
        ENDIF
        DbGoTop()
        IF AlterTarget->Label != "first" .OR. AlterTarget->Notes != "memo one"
            THROW Exception{"ALTER TABLE should preserve character and memo values"}
        ENDIF
        DbSelectArea("AlterTarget")
        DbGoBottom()
        IF AlterTarget->Id != 2 .OR. AlterTarget->Label != "second" .OR. AlterTarget->Notes != "memo two"
            THROW Exception{"ALTER TABLE should preserve the final source record"}
        ENDIF

        ErrorBlock({|oError| ThrowEmbeddedSqlTestError(oError)})
        TRY
            ALTER TABLE AlterTarget DROP COLUMN MissingAlterColumn
        CATCH
            missingColumnErrorCaught := TRUE
        FINALLY
            ErrorBlock(previousErrorBlock)
        END TRY
        IF !missingColumnErrorCaught .OR. FieldPos("Label") == 0 .OR. RecCount() != 2
            THROW Exception{"A failed ALTER TABLE should leave the linked table unchanged"}
        ENDIF

        LOCAL indexedDropErrorCaught := FALSE AS LOGIC
        ErrorBlock({|oError| ThrowEmbeddedSqlTestError(oError)})
        TRY
            ALTER TABLE AlterTarget DROP COLUMN Label
        CATCH
            indexedDropErrorCaught := TRUE
        FINALLY
            ErrorBlock(previousErrorBlock)
        END TRY
        IF !indexedDropErrorCaught .OR. FieldPos("Label") == 0 .OR. ;
                XSharp.RDD.DbcManager.ActiveDatabase:FindTable("AlterTarget"):Fields:Count != 3
            THROW Exception{"DROP COLUMN must reject an indexed field and preserve linked schema"}
        ENDIF

        ALTER TABLE AlterTarget SET CHECK Id > 0
        IF RecCount() != 2 .OR. FieldPos("Label") == 0 .OR. OrdCount() != 2
            THROW Exception{"ALTER TABLE SET CHECK must preserve rows and indexes"}
        ENDIF
        ALTER TABLE AlterTarget DROP CHECK

        DROP TABLE AlterTarget
        CREATE TABLE AlterTarget FREE (Id I, Label C(12), Notes M)
        freeTablePath := ("AlterTarget")->DbInfo(DBI_FULLPATH)
        INDEX ON Id TAG IdTag
        INDEX ON Label TAG LabelTag
        INSERT INTO AlterTarget VALUES (1, "free one", "free memo one")
        INSERT INTO AlterTarget VALUES (2, "free two", "free memo two")

        ALTER TABLE AlterTarget ADD COLUMN Added C(8)
        ALTER TABLE AlterTarget ALTER COLUMN Label C(20)
        ALTER TABLE AlterTarget DROP COLUMN Added
        IF FieldPos("Added") != 0 .OR. DbStruct()[2][3] != 20 .OR. ;
                RecCount() != 2 .OR. OrdCount() != 2
            THROW Exception{"Free-table ADD, ALTER, and DROP should preserve schema, rows, and indexes"}
        ENDIF
        SET ORDER TO TAG LabelTag
        IF !DbSeek("free two")
            THROW Exception{"Free-table ALTER should rebuild an index over the altered column"}
        ENDIF
        SET ORDER TO TAG IdTag
        DbGoTop()
        IF AlterTarget->Label != "free one" .OR. AlterTarget->Notes != "free memo one"
            THROW Exception{"Free-table ALTER TABLE should preserve character and memo values"}
        ENDIF

        IF XSharp.RDD.DbcManager.ActiveDatabase:FindTable("AlterTarget") != NULL_OBJECT
            THROW Exception{"Free-table ALTER TABLE should not add a table to the active DBC"}
        ENDIF
        IF System.IO.Directory.GetFiles(databaseDirectory, "_SQLALT*").Length != 0 .OR. ;
                System.IO.Directory.GetFiles(databaseDirectory, "_SQLBAK*").Length != 0
            THROW Exception{"ALTER TABLE should remove staged DBF, memo, CDX, and backup files"}
        ENDIF
    FINALLY
        IF Used("AlterTarget")
            DbCloseArea("AlterTarget")
        ENDIF
        XSharp.RDD.Dbc.Close(databaseName)
        SetDefault(previousDefault)
        IF previousDatabase == NULL_OBJECT
            XSharp.RDD.Dbc.Select()
        ELSE
            XSharp.RDD.Dbc.Select(previousDatabase:Name)
        ENDIF
        FOREACH VAR extension IN <STRING>{".DBC", ".DCT", ".DCX"}
            VAR databaseFile := databasePath + extension
            IF System.IO.File.Exists(databaseFile)
                System.IO.File.Delete(databaseFile)
            ENDIF
        NEXT
        FOREACH VAR tablePath IN <STRING>{linkedTablePath, freeTablePath}
            IF !String.IsNullOrEmpty(tablePath)
                FOREACH VAR extension IN <STRING>{".DBF", ".FPT", ".CDX"}
                    VAR tableFile := System.IO.Path.ChangeExtension(tablePath, extension)
                    IF System.IO.File.Exists(tableFile)
                        System.IO.File.Delete(tableFile)
                    ENDIF
                NEXT
            ENDIF
        NEXT
        IF System.IO.Directory.Exists(databaseDirectory)
            FOREACH VAR leftover IN System.IO.Directory.GetFiles(databaseDirectory)
                System.IO.File.Delete(leftover)
            NEXT
            System.IO.Directory.Delete(databaseDirectory)
        ENDIF
    END TRY
    RETURN

FUNCTION TestViewLifecycle() AS VOID
    LOCAL databaseDirectory := System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), "FoxSqlView" + Guid.NewGuid():ToString("N")) AS STRING
    LOCAL databasePath := System.IO.Path.Combine(databaseDirectory, "ViewTest") AS STRING
    LOCAL databaseName := System.IO.Path.GetFileName(databasePath):ToUpper() AS STRING
    LOCAL previousDatabase := XSharp.RDD.Dbc.GetCurrent() AS XSharp.RDD.DbcDatabase
    LOCAL previousDefault := SetDefault() AS STRING
    LOCAL previousErrorBlock := ErrorBlock() AS USUAL
    LOCAL sourcePath := "" AS STRING

    TRY
        System.IO.Directory.CreateDirectory(databaseDirectory)
        SetDefault(databaseDirectory)
        IF !XSharp.RDD.Dbc.Create(databasePath) .OR. !XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE)
            THROW Exception{"Could not create a temporary database for CREATE VIEW tests"}
        ENDIF
        XSharp.RDD.Dbc.Select(databaseName)

        CREATE TABLE ViewSource (Id I, Label C(20))
        sourcePath := ("ViewSource")->DbInfo(DBI_FULLPATH)
        INSERT INTO ViewSource VALUES (1, "hidden")
        INSERT INTO ViewSource VALUES (2, "visible")
        INSERT INTO ViewSource VALUES (3, "also visible")

        LOCAL dynamicView := "MacroView" AS STRING
        LOCAL dynamicSource := "ViewSource" AS STRING
        LOCAL dynamicFields := "Id, Label" AS STRING
        CREATE SQL VIEW (dynamicView) AS SELECT &dynamicFields FROM (dynamicSource)
        VAR macroView := XSharp.RDD.DbcManager.ActiveDatabase:FindView(dynamicView)
        Xunit.Assert.Equal("SELECT Id, Label FROM (dynamicSource)", ;
            macroView:Properties:GetValue<STRING>(XSharp.RDD.DatabasePropertyType.SQL))
        CREATE CURSOR alternate_view_source (Id I, Label C(20))
        INSERT INTO alternate_view_source VALUES (99, "alternate")
        dynamicSource := "alternate_view_source"
        SELECT Id, Label FROM &dynamicView INTO CURSOR macro_view_result
        VerifyTable(1, "A stored parenthesized name should resolve when the view is used", TRUE, {{99, "alternate"}})
        DROP VIEW (dynamicView)
        Xunit.Assert.Equal("Id, Label", dynamicFields)
        Xunit.Assert.Equal("alternate_view_source", dynamicSource)

        CREATE SQL VIEW LocalView AS SELECT Id, Label AS DispLabel FROM ViewSource WHERE Id > 1
        LOCAL createdView := XSharp.RDD.DbcManager.ActiveDatabase:FindView("LocalView") AS XSharp.RDD.DbcView
        IF createdView == NULL_OBJECT
            THROW Exception{"CREATE VIEW should register the view in the active DBC"}
        ENDIF
        IF createdView:Properties:GetValue<STRING>(XSharp.RDD.DatabasePropertyType.SQL) != ;
                "SELECT Id, Label AS DispLabel FROM ViewSource WHERE Id > 1"
            THROW Exception{"CREATE VIEW should persist its SELECT definition; got: " + ;
                createdView:Properties:GetValue<STRING>(XSharp.RDD.DatabasePropertyType.SQL)}
        ENDIF
        IF createdView:Fields:Count != 2 .OR. createdView:Fields[0]:ObjectName != "Id" .OR. ;
                createdView:Fields[1]:ObjectName != "DispLabel"
            THROW Exception{"CREATE VIEW should persist projected field names and aliases"}
        ENDIF

        SELECT LocalView.DispLabel FROM LocalView INTO CURSOR view_result
        VerifyTable(2, "Selecting from a DBC view should evaluate its stored SELECT", TRUE, ;
            {{"visible"}, {"also visible"}})
        IF Used("view_result")
            DbCloseArea("view_result")
        ENDIF

        DROP VIEW LocalView
        IF XSharp.RDD.DbcManager.ActiveDatabase:FindView("LocalView") != NULL_OBJECT
            THROW Exception{"DROP VIEW should remove the DBC view catalog entry"}
        ENDIF
        IF !System.IO.File.Exists(sourcePath)
            THROW Exception{"DROP VIEW must not delete the source table"}
        ENDIF

        LOCAL duplicateErrorCaught := FALSE AS LOGIC
        CREATE SQL VIEW LocalView AS SELECT Id FROM ViewSource
        ErrorBlock({|oError| ThrowEmbeddedSqlTestError(oError)})
        TRY
            CREATE SQL VIEW LocalView AS SELECT Id FROM ViewSource
        CATCH
            duplicateErrorCaught := TRUE
        FINALLY
            ErrorBlock(previousErrorBlock)
        END TRY
        IF !duplicateErrorCaught
            THROW Exception{"CREATE VIEW should reject duplicate object names"}
        ENDIF
        DROP VIEW LocalView

        LOCAL unsupportedOptionErrorCaught := FALSE AS LOGIC
        ErrorBlock({|oError| ThrowEmbeddedSqlTestError(oError)})
        TRY
            CREATE SQL VIEW RemoteView REMOTE AS SELECT Id FROM ViewSource
        CATCH
            unsupportedOptionErrorCaught := TRUE
        FINALLY
            ErrorBlock(previousErrorBlock)
        END TRY
        IF !unsupportedOptionErrorCaught
            THROW Exception{"CREATE VIEW should reject unsupported REMOTE views"}
        ENDIF

        XSharp.RDD.Dbc.Select()
        LOCAL noDatabaseErrorCaught := FALSE AS LOGIC
        ErrorBlock({|oError| ThrowEmbeddedSqlTestError(oError)})
        TRY
            CREATE SQL VIEW NoDatabaseView AS SELECT Id FROM ViewSource
        CATCH
            noDatabaseErrorCaught := TRUE
        FINALLY
            ErrorBlock(previousErrorBlock)
            XSharp.RDD.Dbc.Select(databaseName)
        END TRY
        IF !noDatabaseErrorCaught
            THROW Exception{"CREATE VIEW should require an active DBC"}
        ENDIF

        LOCAL missingErrorCaught := FALSE AS LOGIC
        ErrorBlock({|oError| ThrowEmbeddedSqlTestError(oError)})
        TRY
            DROP VIEW MissingView
        CATCH
            missingErrorCaught := TRUE
        FINALLY
            ErrorBlock(previousErrorBlock)
        END TRY
        IF !missingErrorCaught
            THROW Exception{"DROP VIEW should report a missing view"}
        ENDIF
    FINALLY
        IF Used("view_result")
            DbCloseArea("view_result")
        ENDIF
        IF Used("ViewSource")
            DbCloseArea("ViewSource")
        ENDIF
        XSharp.RDD.Dbc.Close(databaseName)
        SetDefault(previousDefault)
        IF previousDatabase == NULL_OBJECT
            XSharp.RDD.Dbc.Select()
        ELSE
            XSharp.RDD.Dbc.Select(previousDatabase:Name)
        ENDIF
        FOREACH VAR extension IN <STRING>{".DBC", ".DCT", ".DCX"}
            VAR databaseFile := databasePath + extension
            IF System.IO.File.Exists(databaseFile)
                System.IO.File.Delete(databaseFile)
            ENDIF
        NEXT
        IF !String.IsNullOrEmpty(sourcePath)
            FOREACH VAR extension IN <STRING>{".DBF", ".FPT", ".CDX"}
                VAR sourceFile := System.IO.Path.ChangeExtension(sourcePath, extension)
                IF System.IO.File.Exists(sourceFile)
                    System.IO.File.Delete(sourceFile)
                ENDIF
            NEXT
        ENDIF
        IF System.IO.Directory.Exists(databaseDirectory)
            System.IO.Directory.Delete(databaseDirectory)
        ENDIF
    END TRY
    RETURN

FUNCTION TestUpdateFromPhysicalRecords() AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR upd_phys (Id I NULL, Qty I)
    CREATE CURSOR upd_vals (Id I NULL, Delta I)
    INSERT INTO upd_phys VALUES (1, 10)
    INSERT INTO upd_phys VALUES (2, 20)
    INSERT INTO upd_phys VALUES (3, 30)
    INSERT INTO upd_phys VALUES (4, 40)
    INSERT INTO upd_phys VALUES (.NULL., 50)
    UPDATE upd_phys SET Qty = upd_vals.Delta FROM upd_vals WHERE upd_phys.Id = upd_vals.Id
    Xunit.Assert.Equal(0, (INT)_TALLY)

    INSERT INTO upd_vals VALUES (1, 900)
    INSERT INTO upd_vals VALUES (1, 200)
    INSERT INTO upd_vals VALUES (1, 100)
    INSERT INTO upd_vals VALUES (2, 500)
    INSERT INTO upd_vals VALUES (3, 800)
    INSERT INTO upd_vals VALUES (4, 700)
    INSERT INTO upd_vals VALUES (.NULL., 600)
    SELECT upd_phys
    INDEX ON Qty TAG phys_qty
    GO 3
    DELETE
    DbSetFilter("Id = 4")
    SELECT upd_vals
    INDEX ON Delta TAG vals_delta
    GO 6
    DELETE
    DbSetFilter("Id = 4")
    SET DELETED ON

    VAR before := SqlOptimizationCount("HashJoins")
    UPDATE upd_phys SET Qty = upd_vals.Delta FROM upd_vals ;
        WHERE upd_phys.Id = upd_vals.Id AND upd_vals.Delta BETWEEN 100 AND 800
    VerifySqlOptimization("HashJoins", before)
    Xunit.Assert.Equal(2, (INT)_TALLY)
    Xunit.Assert.Equal(2, (INT)RuntimeState.Tally)
    Xunit.Assert.True(String.Equals(Alias(), "upd_vals", StringComparison.OrdinalIgnoreCase))
    Xunit.Assert.True(String.Equals(("upd_phys")->OrdName(), "phys_qty", StringComparison.OrdinalIgnoreCase))
    Xunit.Assert.True(String.Equals(OrdName(), "vals_delta", StringComparison.OrdinalIgnoreCase))
    Xunit.Assert.Equal("Id = 4", ("upd_phys")->DbFilter())
    Xunit.Assert.Equal("Id = 4", DbFilter())
    ("upd_phys")->DbGoto(1)
    Xunit.Assert.Equal(200, (INT)upd_phys->Qty)
    ("upd_phys")->DbGoto(2)
    Xunit.Assert.Equal(500, (INT)upd_phys->Qty)
    ("upd_phys")->DbGoto(3)
    Xunit.Assert.Equal(30, (INT)upd_phys->Qty)
    ("upd_phys")->DbGoto(4)
    Xunit.Assert.Equal(40, (INT)upd_phys->Qty)
    ("upd_phys")->DbGoto(5)
    Xunit.Assert.Equal(50, (INT)upd_phys->Qty)

    UPDATE upd_phys SET Qty = Qty + 1 FROM upd_phys INNER JOIN upd_vals ON upd_phys.Id = upd_vals.Id ;
        WHERE upd_vals.Delta IN (200, 500)
    Xunit.Assert.Equal(2, (INT)_TALLY)
    ("upd_phys")->DbGoto(1)
    Xunit.Assert.Equal(201, (INT)upd_phys->Qty)
    ("upd_phys")->DbGoto(2)
    Xunit.Assert.Equal(501, (INT)upd_phys->Qty)

    SET DELETED OFF
    SELECT upd_phys
    DbSetFilter(NULL)
    INDEX ON Id TAG phys_live FOR !DELETED()
    DbSetFilter("Id = 4")
    // Only the target has a usable index. The first physical duplicate must win.
    VAR seeks := QueryOptimizerIndexSeekCount()
    UPDATE upd_phys SET Qty = s.Delta FROM upd_vals s ;
        WHERE upd_phys.Id = s.Id AND upd_phys.Qty = 201
    VerifyIndexEqualitySeek(seeks, EmbeddedSqlRuntimeOptions.OptimizationsEnabled())
    Xunit.Assert.Equal(1, (INT)_TALLY)
    Xunit.Assert.Equal("Id = 4", DbFilter())
    Xunit.Assert.True(String.Equals(OrdName(), "phys_live", StringComparison.OrdinalIgnoreCase))
    GO 1
    Xunit.Assert.Equal(900, (INT)FieldGet(2))

    // The filtered Id tag omits the deleted row, which is visible to this statement.
    seeks := QueryOptimizerIndexSeekCount()
    UPDATE upd_phys SET Qty = s.Delta FROM upd_vals s WHERE upd_phys.Id = s.Id AND upd_phys.Id = 3
    Xunit.Assert.Equal(1, (INT)_TALLY)
    GO 3
    Xunit.Assert.True(Deleted())
    Xunit.Assert.Equal(800, (INT)FieldGet(2))

    UPDATE upd_phys SET Qty = s.Delta FROM upd_vals s WHERE upd_phys.Id = s.Id AND s.Id = 2
    Xunit.Assert.Equal(1, (INT)_TALLY)
    UPDATE upd_phys SET Qty = s.Delta FROM upd_vals s ;
        WHERE upd_phys.Id = s.Id AND (upd_phys.Qty = 900 OR s.Id = 2)
    Xunit.Assert.Equal(2, (INT)_TALLY)
    UPDATE upd_phys SET Qty = SqlVolatileProbe(s.Delta) FROM upd_vals s ;
        WHERE upd_phys.Id = s.Id AND upd_phys.Qty = 900
    Xunit.Assert.Equal(1, (INT)_TALLY)
    UPDATE upd_phys SET Qty = s.Delta FROM upd_vals s ;
        WHERE upd_phys.Id = s.Id AND upd_phys.Qty = 900 AND SqlVolatileProbe(s.Delta) = 200
    Xunit.Assert.Equal(1, (INT)_TALLY)
    VerifyIndexEqualitySeek(seeks, FALSE)
    RETURN

FUNCTION TestJoinedDmlSources() AS VOID
    VAR previousOptimize := RuntimeState.Optimize
    VAR previousDeleted := SetDeleted()
    TRY
        SET OPTIMIZE ON
        SET DELETED ON
        CREATE CURSOR jd_t (Id I, Grp I NULL, Slot I, MinQty I, Qty I)
        CREATE CURSOR jd_a (Grp I NULL, LinkId I)
        CREATE CURSOR jd_b (LinkId I, Slot I, Delta I)
        INSERT INTO jd_t VALUES (1, 1, 10, 5, 0)
        INSERT INTO jd_t VALUES (2, 1, 10, 0, 0)
        INSERT INTO jd_t VALUES (3, 1, 20, 0, 0)
        INSERT INTO jd_t VALUES (4, 3, 10, 0, 0)
        INSERT INTO jd_a VALUES (1, 1)
        INSERT INTO jd_b VALUES (1, 10, 1)
        INSERT INTO jd_b VALUES (1, 10, 9)
        INSERT INTO jd_b VALUES (1, 10, 7)
        INSERT INTO jd_b VALUES (1, 20, 15)

        // Four targets and four source combinations stay at the scan threshold.
        VAR lookups := SqlOptimizationCount("JoinedDmlHashLookups")
        UPDATE jd_t SET Qty = b.Delta FROM jd_a a JOIN jd_b b ON a.LinkId = b.LinkId ;
            WHERE jd_t.Grp = a.Grp AND b.Slot = jd_t.Slot AND jd_t.MinQty < b.Delta
        Xunit.Assert.Equal(3, (INT)_TALLY)
        Xunit.Assert.Equal(lookups, SqlOptimizationCount("JoinedDmlHashLookups"))

        INSERT INTO jd_t VALUES (5, 2, 10, 0, 0)
        INSERT INTO jd_t VALUES (6, .NULL., 10, 0, 0)
        INSERT INTO jd_a VALUES (2, 2)
        INSERT INTO jd_a VALUES (.NULL., 1)
        INSERT INTO jd_b VALUES (2, 10, 3)

        // The non-first target must skip unmatched rows preserved by RIGHT JOIN.
        UPDATE t SET Qty = 77 FROM (jd_a a RIGHT JOIN jd_t t ON a.Grp = t.Grp)
        Xunit.Assert.Equal(4, (INT)_TALLY)
        Xunit.Assert.Equal(lookups, SqlOptimizationCount("JoinedDmlHashLookups"))
        SELECT Qty FROM jd_t ORDER BY Id INTO CURSOR jd_res
        VerifyTable(6, "Grouped UPDATE skips unmatched targets", TRUE, {{77}, {77}, {77}, {0}, {77}, {0}})

        // The first two targets share a key. Only the first rejects 1, then 9 precedes 7 in source order.
        UPDATE jd_t SET Qty = b.Delta FROM jd_a a JOIN jd_b b ON a.LinkId = b.LinkId ;
            WHERE jd_t.Grp = a.Grp AND b.Slot = jd_t.Slot AND jd_t.MinQty < b.Delta
        Xunit.Assert.Equal(4, (INT)_TALLY)
        VerifySqlOptimization("JoinedDmlHashLookups", lookups)
        SELECT Qty FROM jd_t ORDER BY Id INTO CURSOR jd_res
        VerifyTable(6, "First qualifying joined source per target", TRUE, {{9}, {1}, {15}, {0}, {3}, {0}})

        lookups := SqlOptimizationCount("JoinedDmlHashLookups")
        UPDATE jd_t SET Qty = b.Delta FROM jd_a a JOIN jd_b b ON a.LinkId = b.LinkId ;
            WHERE jd_t.Grp = a.Grp AND b.Slot = jd_t.Slot AND jd_t.MinQty < b.Delta + 0
        Xunit.Assert.Equal(4, (INT)_TALLY)
        SET OPTIMIZE OFF
        UPDATE jd_t SET Qty = b.Delta FROM jd_a a JOIN jd_b b ON a.LinkId = b.LinkId ;
            WHERE jd_t.Grp = a.Grp AND b.Slot = jd_t.Slot AND jd_t.MinQty < b.Delta
        Xunit.Assert.Equal(4, (INT)_TALLY)
        Xunit.Assert.Equal(lookups, SqlOptimizationCount("JoinedDmlHashLookups"))

        SET OPTIMIZE ON
        SELECT jd_t
        INDEX ON Id TAG jd_id
        OrdSetFocus(0)
        UPDATE jd_t SET Qty = b.Delta FROM jd_a a JOIN jd_b b ON a.LinkId = b.LinkId ;
            WHERE jd_t.Id = 5 AND jd_t.Grp = a.Grp
        Xunit.Assert.Equal(1, (INT)_TALLY)
        DELETE jd_t FROM jd_a a, jd_b b WHERE jd_t.Id = 99 AND jd_t.Grp = a.Grp AND a.LinkId = b.LinkId
        Xunit.Assert.Equal(0, (INT)_TALLY)
        Xunit.Assert.Equal(lookups, SqlOptimizationCount("JoinedDmlHashLookups"))

        DELETE jd_t FROM jd_a a, jd_b b WHERE a.LinkId = b.LinkId AND ;
            jd_t.Grp = a.Grp AND b.Slot = jd_t.Slot AND jd_t.MinQty < b.Delta
        Xunit.Assert.Equal(4, (INT)_TALLY)
        VerifySqlOptimization("JoinedDmlHashLookups", lookups)
        SELECT Id FROM jd_t ORDER BY Id INTO CURSOR jd_res
        VerifyTable(2, "DELETE removes each matched target once", TRUE, {{4}, {6}})
    FINALLY
        RuntimeState.Optimize := previousOptimize
        SetDeleted(previousDeleted)
    END TRY
    RETURN

FUNCTION TestUpdateFrom() AS VOID
    CREATE CURSOR update_from_target (Id I, Value I, Label C(12))
    CREATE CURSOR update_from_source (Id I, Delta I, NewLabel C(12))
    INSERT INTO update_from_target VALUES (1, 10, "one")
    INSERT INTO update_from_target VALUES (2, 20, "two")
    INSERT INTO update_from_target VALUES (3, 30, "three")
    INSERT INTO update_from_source VALUES (1, 5, "ONE")
    INSERT INTO update_from_source VALUES (2, 7, "TWO")

    UPDATE update_from_target SET Value = update_from_target.Value + update_from_source.Delta, ;
        Label = update_from_source.NewLabel FROM update_from_source ;
        WHERE update_from_target.Id = update_from_source.Id
    IF _TALLY != 2
        THROW Exception{"UPDATE FROM should set _TALLY to the number of matching target rows"}
    ENDIF

    DbSelectArea("update_from_target")
    DbGoTop()
    IF update_from_target->Value != 15 .OR. AllTrim(update_from_target->Label) != "ONE"
        THROW Exception{"UPDATE FROM should evaluate assignments using both target and source fields"}
    ENDIF
    DbSkip(1)
    IF update_from_target->Value != 27 .OR. AllTrim(update_from_target->Label) != "TWO"
        THROW Exception{"UPDATE FROM should update each matching target row"}
    ENDIF
    DbSkip(1)
    IF update_from_target->Value != 30 .OR. AllTrim(update_from_target->Label) != "three"
        THROW Exception{"UPDATE FROM should leave unmatched target rows unchanged"}
    ENDIF

    DbSelectArea("update_from_source")
    DbGoTop()
    IF update_from_source->Delta != 5 .OR. AllTrim(update_from_source->NewLabel) != "ONE"
        THROW Exception{"UPDATE FROM must not modify source rows"}
    ENDIF

    CREATE CURSOR update_derived_target (Id I, Value I NULL)
    CREATE CURSOR update_derived_source (Id I, Delta I)
    INSERT INTO update_derived_target VALUES (1, 0)
    INSERT INTO update_derived_target VALUES (2, 0)
    INSERT INTO update_derived_target VALUES (3, 0)
    INSERT INTO update_derived_source VALUES (1, 11)
    INSERT INTO update_derived_source VALUES (2, 22)
    UPDATE update_derived_target SET Value = d.Delta ;
        FROM (SELECT Id, Delta FROM update_derived_source) AS d ;
        WHERE update_derived_target.Id = d.Id
    IF _TALLY != 2
        THROW Exception{"UPDATE FROM derived SELECT should tally matched target rows"}
    ENDIF
    DbSelectArea("update_derived_target")
    DbGoto(1)
    IF update_derived_target->Value != 11
        THROW Exception{"UPDATE FROM derived SELECT should assign its projected source value"}
    ENDIF
    DbSkip(1)
    IF update_derived_target->Value != 22
        THROW Exception{"UPDATE FROM derived SELECT should update each matched row"}
    ENDIF
    DbSkip(1)
    IF update_derived_target->Value != 0
        THROW Exception{"UPDATE FROM derived SELECT should preserve unmatched rows"}
    ENDIF

    CREATE CURSOR update_scalar_target (Id I, Value I NULL)
    CREATE CURSOR update_scalar_source (Id I, Value I)
    INSERT INTO update_scalar_target VALUES (1, 0)
    INSERT INTO update_scalar_target VALUES (2, 0)
    INSERT INTO update_scalar_target VALUES (3, 0)
    INSERT INTO update_scalar_source VALUES (1, 101)
    INSERT INTO update_scalar_source VALUES (2, 202)
    UPDATE update_scalar_target SET Value = ;
        (SELECT s.Value FROM update_scalar_source s WHERE s.Id = update_scalar_target.Id)
    IF _TALLY != 3
        THROW Exception{"UPDATE scalar SET subquery should tally each target row"}
    ENDIF
    DbSelectArea("update_scalar_target")
    DbGoto(1)
    IF update_scalar_target->Value != 101
        THROW Exception{"Correlated UPDATE SET subquery should use the current target row"}
    ENDIF
    DbSkip(1)
    IF update_scalar_target->Value != 202
        THROW Exception{"Correlated UPDATE SET subquery should refresh for each target row"}
    ENDIF
    DbSkip(1)
    IF !IsNull(update_scalar_target->Value)
        THROW Exception{"Empty UPDATE SET subquery should assign NULL"}
    ENDIF

    CREATE CURSOR update_multi_target (Id I, Value I)
    CREATE CURSOR update_multi_source (Id I, Delta I)
    CREATE CURSOR update_multi_extra (Id I, Bonus I)
    INSERT INTO update_multi_target VALUES (1, 10)
    INSERT INTO update_multi_target VALUES (2, 20)
    INSERT INTO update_multi_target VALUES (3, 30)
    INSERT INTO update_multi_source VALUES (1, 1)
    INSERT INTO update_multi_source VALUES (1, 4)
    INSERT INTO update_multi_source VALUES (2, 3)
    INSERT INTO update_multi_extra VALUES (1, 100)
    INSERT INTO update_multi_extra VALUES (2, 200)
    UPDATE update_multi_target SET Value = update_multi_target.Value + s.Delta + e.Bonus ;
        FROM update_multi_source AS s, update_multi_extra e ;
        WHERE update_multi_target.Id = s.Id .AND. s.Id = e.Id
    IF _TALLY != 2
        THROW Exception{"UPDATE FROM comma sources should update each matching target once"}
    ENDIF
    DbSelectArea("update_multi_target")
    DbGoto(1)
    IF update_multi_target->Value != 111
        THROW Exception{"UPDATE FROM comma sources should use the first matching source row"}
    ENDIF
    DbGoto(2)
    IF update_multi_target->Value != 223
        THROW Exception{"UPDATE FROM comma sources should combine all source predicates"}
    ENDIF
    DbGoto(3)
    IF update_multi_target->Value != 30
        THROW Exception{"UPDATE FROM comma sources should preserve unmatched targets"}
    ENDIF

    CREATE CURSOR update_join_target (Id I, Value I)
    CREATE CURSOR update_join_source (Id I, Delta I)
    CREATE CURSOR update_join_extra (Id I, Bonus I)
    INSERT INTO update_join_target VALUES (1, 10)
    INSERT INTO update_join_target VALUES (2, 20)
    INSERT INTO update_join_target VALUES (3, 30)
    INSERT INTO update_join_source VALUES (1, 5)
    INSERT INTO update_join_source VALUES (2, 7)
    INSERT INTO update_join_extra VALUES (1, 100)
    INSERT INTO update_join_extra VALUES (2, 200)
    UPDATE update_join_target SET Value = update_join_target.Value + s.Delta + e.Bonus ;
        FROM update_join_source s INNER JOIN update_join_extra e ON s.Id = e.Id ;
        WHERE update_join_target.Id = s.Id
    IF _TALLY != 2
        THROW Exception{"UPDATE FROM INNER JOIN should update matching targets once"}
    ENDIF
    DbSelectArea("update_join_target")
    DbGoto(1)
    IF update_join_target->Value != 115
        THROW Exception{"UPDATE FROM INNER JOIN should evaluate aliases from both sources"}
    ENDIF
    DbGoto(2)
    IF update_join_target->Value != 227
        THROW Exception{"UPDATE FROM INNER JOIN should preserve source join values"}
    ENDIF
    DbGoto(3)
    IF update_join_target->Value != 30
        THROW Exception{"UPDATE FROM INNER JOIN should not update unmatched targets"}
    ENDIF

    CREATE CURSOR update_left_target (Id I, Value I NULL)
    CREATE CURSOR update_left_source (Id I, Value I)
    CREATE CURSOR update_left_optional (Id I, Bonus I)
    INSERT INTO update_left_target VALUES (1, 0)
    INSERT INTO update_left_target VALUES (2, 0)
    INSERT INTO update_left_source VALUES (1, 10)
    INSERT INTO update_left_source VALUES (2, 20)
    INSERT INTO update_left_optional VALUES (1, 99)
    UPDATE update_left_target SET Value = o.Bonus ;
        FROM update_left_source s LEFT OUTER JOIN update_left_optional o ON s.Id = o.Id ;
        WHERE update_left_target.Id = s.Id
    IF _TALLY != 2
        THROW Exception{"UPDATE FROM LEFT JOIN should update targets with a source-side NULL extension"}
    ENDIF
    DbSelectArea("update_left_target")
    DbGoto(1)
    IF update_left_target->Value != 99
        THROW Exception{"UPDATE FROM LEFT JOIN should use the matching optional source value"}
    ENDIF
    DbGoto(2)
    IF !IsNull(update_left_target->Value)
        THROW Exception{"UPDATE FROM LEFT JOIN should expose NULL for an unmatched optional source"}
    ENDIF

    CREATE CURSOR update_right_target (Id I, Value I NULL)
    CREATE CURSOR update_right_source (Id I, Delta I)
    CREATE CURSOR update_right_extra (Id I, Bonus I)
    INSERT INTO update_right_target VALUES (1, 0)
    INSERT INTO update_right_target VALUES (2, 0)
    INSERT INTO update_right_target VALUES (3, 0)
    INSERT INTO update_right_source VALUES (1, 10)
    INSERT INTO update_right_source VALUES (2, 20)
    INSERT INTO update_right_extra VALUES (1, 100)
    INSERT INTO update_right_extra VALUES (3, 300)
    UPDATE update_right_target SET Value = NVL(s.Delta, e.Bonus) ;
        FROM update_right_source s RIGHT OUTER JOIN update_right_extra e ON s.Id = e.Id ;
        WHERE update_right_target.Id = e.Id
    IF _TALLY != 2
        THROW Exception{"UPDATE FROM RIGHT JOIN should update preserved right-source matches once"}
    ENDIF
    DbSelectArea("update_right_target")
    DbGoto(1)
    IF update_right_target->Value != 10
        THROW Exception{"UPDATE FROM RIGHT JOIN should use the matched left-side value"}
    ENDIF
    DbGoto(2)
    IF update_right_target->Value != 0
        THROW Exception{"UPDATE FROM RIGHT JOIN should not update targets without a right-side match"}
    ENDIF
    DbGoto(3)
    IF IsNull(update_right_target->Value) .OR. update_right_target->Value != 300
        THROW Exception{"UPDATE FROM RIGHT JOIN should evaluate the right-only row with NULL extension"}
    ENDIF

    CREATE CURSOR update_full_target (Id I, Value I NULL)
    CREATE CURSOR update_full_left (Id I, Delta I)
    CREATE CURSOR update_full_right (Id I, Bonus I)
    INSERT INTO update_full_target VALUES (1, 0)
    INSERT INTO update_full_target VALUES (2, 0)
    INSERT INTO update_full_target VALUES (3, 0)
    INSERT INTO update_full_target VALUES (4, 0)
    INSERT INTO update_full_left VALUES (1, 11)
    INSERT INTO update_full_left VALUES (2, 22)
    INSERT INTO update_full_right VALUES (2, 200)
    INSERT INTO update_full_right VALUES (3, 300)
    UPDATE update_full_target SET Value = NVL(l.Delta, r.Bonus) ;
        FROM update_full_left l FULL OUTER JOIN update_full_right r ON l.Id = r.Id ;
        WHERE update_full_target.Id = l.Id .OR. update_full_target.Id = r.Id
    IF _TALLY != 3
        THROW Exception{"UPDATE FROM FULL JOIN should update each target matched on either side once"}
    ENDIF
    DbSelectArea("update_full_target")
    DbGoto(1)
    IF update_full_target->Value != 11
        THROW Exception{"UPDATE FROM FULL JOIN should preserve unmatched left-source rows"}
    ENDIF
    DbGoto(2)
    IF update_full_target->Value != 22
        THROW Exception{"UPDATE FROM FULL JOIN should use matched source rows"}
    ENDIF
    DbGoto(3)
    IF IsNull(update_full_target->Value) .OR. update_full_target->Value != 300
        THROW Exception{"UPDATE FROM FULL JOIN should preserve unmatched right-source rows"}
    ENDIF
    DbGoto(4)
    IF update_full_target->Value != 0
        THROW Exception{"UPDATE FROM FULL JOIN should leave unmatched targets unchanged"}
    ENDIF

    CREATE CURSOR update_right_target_source (Id I, Value I)
    CREATE CURSOR update_right_target_left (Id I, Delta I)
    INSERT INTO update_right_target_source VALUES (1, 0)
    INSERT INTO update_right_target_source VALUES (2, 8)
    INSERT INTO update_right_target_left VALUES (1, 5)
    UPDATE update_right_target_source SET Value = NVL(s.Delta, 99) ;
        FROM update_right_target_left s RIGHT JOIN update_right_target_source ;
            ON s.Id = update_right_target_source.Id
    IF _TALLY != 1
        THROW Exception{"UPDATE target on the preserved right side should update only matched source rows"}
    ENDIF
    DbSelectArea("update_right_target_source")
    DbGoto(1)
    IF update_right_target_source->Value != 5
        THROW Exception{"Preserved RIGHT JOIN target should use its matching source row"}
    ENDIF
    DbGoto(2)
    IF update_right_target_source->Value != 8
        THROW Exception{"Preserved RIGHT JOIN target without a matching source should remain unchanged"}
    ENDIF

    LOCAL rejectedTargetOuterJoin := FALSE AS LOGIC
    TRY
        UPDATE update_left_target SET Value = 1 ;
            FROM update_left_source s LEFT JOIN update_left_target ;
                ON s.Id = update_left_target.Id
    CATCH AS Exception
        rejectedTargetOuterJoin := TRUE
    END TRY
    IF !rejectedTargetOuterJoin
        THROW Exception{"UPDATE target on the secondary side of LEFT JOIN should be rejected"}
    ENDIF

    CREATE CURSOR update_target_source (Id I, Value I)
    CREATE CURSOR update_target_source_delta (Id I, Delta I)
    INSERT INTO update_target_source VALUES (1, 5)
    INSERT INTO update_target_source VALUES (2, 8)
    INSERT INTO update_target_source_delta VALUES (1, 10)
    UPDATE update_target_source SET Value = update_target_source.Value + s.Delta ;
        FROM update_target_source INNER JOIN update_target_source_delta s ;
            ON update_target_source.Id = s.Id
    IF _TALLY != 1
        THROW Exception{"UPDATE target included in FROM should update only joined target rows"}
    ENDIF
    DbSelectArea("update_target_source")
    DbGoto(1)
    IF update_target_source->Value != 15
        THROW Exception{"UPDATE target included in FROM should use the target source row"}
    ENDIF
    DbGoto(2)
    IF update_target_source->Value != 8
        THROW Exception{"UPDATE target included in FROM should preserve unmatched target rows"}
    ENDIF

    CREATE CURSOR update_join_derived_target (Id I, Value I)
    CREATE CURSOR update_join_derived_source (Id I, Delta I)
    CREATE CURSOR update_join_derived_extra (Id I, Bonus I)
    INSERT INTO update_join_derived_target VALUES (1, 0)
    INSERT INTO update_join_derived_source VALUES (1, 11)
    INSERT INTO update_join_derived_extra VALUES (1, 20)
    UPDATE update_join_derived_target SET Value = d.Delta + e.Bonus ;
        FROM (SELECT Id, Delta FROM update_join_derived_source) AS d ;
        INNER JOIN update_join_derived_extra e ON d.Id = e.Id ;
        WHERE update_join_derived_target.Id = d.Id
    IF _TALLY != 1
        THROW Exception{"UPDATE FROM should allow a derived SELECT joined to another source"}
    ENDIF
    DbSelectArea("update_join_derived_target")
    DbGoto(1)
    IF update_join_derived_target->Value != 31
        THROW Exception{"UPDATE FROM derived JOIN should evaluate both source values"}
    ENDIF

    CREATE CURSOR update_order_target (Id I, Value I)
    CREATE CURSOR update_order_source (Id I, Delta I)
    INSERT INTO update_order_target VALUES (1, 0)
    INSERT INTO update_order_source VALUES (1, 5)
    INSERT INTO update_order_source VALUES (1, 9)
    UPDATE update_order_target SET Value = s.Delta FROM update_order_source s ;
        WHERE update_order_target.Id = s.Id
    IF _TALLY != 1 .OR. update_order_target->Value != 5
        THROW Exception{"UPDATE FROM should apply only the first physical matching source row"}
    ENDIF

    // VFP SELECT supports parenthesized JOIN groups, while VFP UPDATE FROM
    // rejects this grouping. Keep this as an X# executor extension regression.
    CREATE CURSOR update_group_target (Id I, Value I NULL)
    CREATE CURSOR update_group_middle (Id I)
    CREATE CURSOR update_group_right (Id I, Bonus I)
    INSERT INTO update_group_target VALUES (1, 0)
    INSERT INTO update_group_target VALUES (2, 0)
    INSERT INTO update_group_target VALUES (3, 0)
    INSERT INTO update_group_target VALUES (4, 0)
    INSERT INTO update_group_middle VALUES (1)
    INSERT INTO update_group_middle VALUES (2)
    INSERT INTO update_group_right VALUES (2, 200)
    INSERT INTO update_group_right VALUES (3, 300)
    UPDATE update_group_target SET Value = r.Bonus ;
        FROM update_group_target LEFT JOIN ;
            (update_group_middle m RIGHT JOIN update_group_right r ON m.Id = r.Id) ;
            ON update_group_target.Id = r.Id
    IF _TALLY != 4
        THROW Exception{"UPDATE FROM grouped outer joins should update each preserved target row once"}
    ENDIF
    DbSelectArea("update_group_target")
    DbGoto(1)
    IF !IsNull(update_group_target->Value)
        THROW Exception{"Grouped UPDATE should NULL-extend an unmatched joined source group"}
    ENDIF
    DbGoto(2)
    IF update_group_target->Value != 200
        THROW Exception{"Grouped UPDATE should preserve matches within a nested RIGHT JOIN"}
    ENDIF
    DbGoto(3)
    IF update_group_target->Value != 300
        THROW Exception{"Grouped UPDATE should retain right-only rows inside its nested join group"}
    ENDIF
    DbGoto(4)
    IF !IsNull(update_group_target->Value)
        THROW Exception{"Grouped UPDATE should preserve unmatched target rows after outer extension"}
    ENDIF

    IF Used("update_from_target")
        DbCloseArea("update_from_target")
    ENDIF
    IF Used("update_from_source")
        DbCloseArea("update_from_source")
    ENDIF
    FOREACH VAR updateAlias IN <STRING>{"update_derived_target", "update_derived_source", ;
                                        "update_scalar_target", "update_scalar_source", ;
                                        "update_multi_target", "update_multi_source", "update_multi_extra", ;
                                        "update_join_target", "update_join_source", "update_join_extra", ;
                                        "update_left_target", "update_left_source", "update_left_optional", ;
                                        "update_right_target", "update_right_source", "update_right_extra", ;
                                        "update_full_target", "update_full_left", "update_full_right", ;
                                        "update_right_target_source", "update_right_target_left", ;
                                        "update_target_source", "update_target_source_delta", ;
                                        "update_join_derived_target", "update_join_derived_source", ;
                                        "update_join_derived_extra", "update_order_target", "update_order_source", ;
                                        "update_group_target", "update_group_middle", "update_group_right"}
        IF Used(updateAlias)
            (updateAlias)->DbCloseArea()
        ENDIF
    NEXT
    RETURN

FUNCTION TestExplicitTargetDelete() AS VOID
    LOCAL cutoff := 2 AS INT
    CREATE CURSOR del_target (Id I)
    CREATE CURSOR del_source (Id I)
    INSERT INTO del_target VALUES (1)
    INSERT INTO del_target VALUES (cutoff)
    INSERT INTO del_target VALUES (3)

    DELETE del_target FROM del_source
    Xunit.Assert.Equal(0, (INT)_TALLY)

    INSERT INTO del_source VALUES (1)
    INSERT INTO del_source VALUES (2)
    INSERT INTO del_source VALUES (2)
    SELECT del_source
    GO 1
    DELETE
    DbSetFilter("Id = 1")
    ("del_target")->DbSetFilter("Id = 3")
    SET DELETED ON
    DELETE del_target FROM del_source WHERE del_target.Id = del_source.Id AND del_target.Id BETWEEN 1 AND m.cutoff
    Xunit.Assert.Equal(1, (INT)_TALLY)
    Xunit.Assert.Equal(1, (INT)RuntimeState.Tally)
    Xunit.Assert.True(String.Equals(Alias(), "del_source", StringComparison.OrdinalIgnoreCase))
    ("del_target")->DbGoto(1)
    Xunit.Assert.False(("del_target")->Deleted())
    ("del_target")->DbGoto(2)
    Xunit.Assert.True(("del_target")->Deleted())
    ("del_source")->DbGoto(2)
    Xunit.Assert.False(("del_source")->Deleted())

    SET DELETED OFF
    DELETE del_target FROM del_target, del_source WHERE del_target.Id = del_source.Id
    Xunit.Assert.Equal(2, (INT)_TALLY)
    DELETE del_target FROM del_target WHERE Id = 3
    Xunit.Assert.Equal(1, (INT)_TALLY)
    DELETE del_target FROM del_source
    Xunit.Assert.Equal(3, (INT)_TALLY)

    SELECT del_source
    DbSetFilter(NULL)
    DELETE WHERE FIELD->Id = 2
    Xunit.Assert.Equal(2, (INT)_TALLY)
    SET DELETED ON
    DELETE del_target FROM del_source
    Xunit.Assert.Equal(0, (INT)_TALLY)
    SET DELETED OFF
    DELETE del_target FROM del_source
    Xunit.Assert.Equal(3, (INT)_TALLY)
    RETURN

FUNCTION TestDeleteJoin() AS VOID
    CREATE CURSOR delete_join_target (Id I, Value C(12))
    CREATE CURSOR delete_join_source (Id I, Active L)
    INSERT INTO delete_join_target VALUES (1, "first")
    INSERT INTO delete_join_target VALUES (2, "second")
    INSERT INTO delete_join_target VALUES (3, "third")
    INSERT INTO delete_join_source VALUES (1, TRUE)
    INSERT INTO delete_join_source VALUES (1, TRUE)
    INSERT INTO delete_join_source VALUES (3, TRUE)
    INSERT INTO delete_join_source VALUES (2, FALSE)

    DbSelectArea("delete_join_target")
    DELETE delete_join_target FROM delete_join_target, delete_join_source ;
        WHERE delete_join_target.Id = delete_join_source.Id .AND. delete_join_source.Active

    IF _TALLY != 2 .OR. !String.Equals(Alias(), "delete_join_target", StringComparison.OrdinalIgnoreCase)
        THROW Exception{"DELETE JOIN should tally each matched target once and restore the selected area"}
    ENDIF
    DbSelectArea("delete_join_target")
    DbGoto(1)
    IF !Deleted()
        THROW Exception{"DELETE JOIN should delete the first matching target row"}
    ENDIF
    DbGoto(2)
    IF Deleted()
        THROW Exception{"DELETE JOIN should preserve a target row without an active source match"}
    ENDIF
    DbGoto(3)
    IF !Deleted()
        THROW Exception{"DELETE JOIN should delete only target rows with a qualifying source match"}
    ENDIF

    DbSelectArea("delete_join_source")
    IF RecCount() != 4
        THROW Exception{"DELETE JOIN must leave source rows unchanged"}
    ENDIF
    DbGoTop()
    IF Deleted()
        THROW Exception{"DELETE JOIN unexpectedly marked a source row deleted"}
    ENDIF

    DbSelectArea("delete_join_target")
    DELETE delete_join_target FROM delete_join_target, delete_join_source WHERE delete_join_target.Id = 99
    IF _TALLY != 0
        THROW Exception{"DELETE JOIN should set _TALLY to zero when no target matches"}
    ENDIF

    IF Used("delete_join_target")
        DbCloseArea("delete_join_target")
    ENDIF
    IF Used("delete_join_source")
        DbCloseArea("delete_join_source")
    ENDIF
    RETURN

FUNCTION UnexpectedExistsProjection(value AS USUAL) AS USUAL
    THROW Exception{"EXISTS evaluated its unused projection: " + value:ToString()}

STATIC FUNCTION TestJoinedExists() AS VOID
    CREATE CURSOR ex_keys (Bucket I, Allowed I)
    VAR before := SqlOptimizationCount("JoinedExistsExecutions")
    SELECT Id FROM ex_target WHERE EXISTS (SELECT k.* FROM ex_source s CROSS JOIN ex_keys k) INTO CURSOR ex_result
    VerifySqlOptimization("JoinedExistsExecutions", before)
    VerifyTable(0, "Empty inner source", TRUE)

    FOREACH VAR invalid IN <STRING>{"UnexpectedExistsProjection(k.Missing)", "Bucket", "bad.*"}
        VAR failure := Xunit.Assert.ThrowsAny<Exception>({ =>
            SELECT Id FROM ex_target WHERE EXISTS ;
                (SELECT &invalid FROM ex_source s JOIN ex_keys k ON s.Bucket = k.Bucket) INTO CURSOR ex_result
        })
        VAR expected := IIF(invalid == "Bucket", "Ambiguous", IIF(invalid == "bad.*", "bad", "Missing"))
        Xunit.Assert.Contains(expected, failure:Message, StringComparison.OrdinalIgnoreCase)
        Xunit.Assert.False(Used("ex_result"))
    NEXT

    INSERT INTO ex_keys VALUES (2, 1)
    INSERT INTO ex_keys VALUES (1, 0)
    INSERT INTO ex_keys VALUES (1, 1)
    INSERT INTO ex_keys VALUES (1, 1)
    INSERT INTO ex_keys VALUES (3, 0)
    before := SqlOptimizationCount("JoinedExistsExecutions")
    VAR hashes := SqlOptimizationCount("HashJoins")
    SELECT t.Id FROM ex_target t WHERE EXISTS ;
        (SELECT UnexpectedExistsProjection(k.Allowed) FROM ex_source s JOIN ex_keys k ON s.Bucket = k.Bucket ;
         WHERE s.Grp = t.Grp AND s.Bucket = t.Bucket AND s.Flag = k.Allowed) ORDER BY t.Id INTO CURSOR ex_result
    VerifySqlOptimization("HashJoins", hashes)
    VerifySqlOptimization("JoinedExistsExecutions", before)
    VerifyTable(2, "Joined EXISTS rechecks WHERE and resets each probe", TRUE, {{1}, {2}})

    before := SqlOptimizationCount("JoinedExistsExecutions")
    SELECT t.Id FROM ex_target t WHERE EXISTS ;
        (SELECT t.* FROM ex_source t, ex_source s WHERE s.Grp IS NULL AND t.Bucket = 2) INTO CURSOR ex_result
    VerifySqlOptimization("JoinedExistsExecutions", before)
    VerifyTable(4, "Late self-join match with shadowed alias", TRUE)

    DbSelectArea("ex_keys")
    INDEX ON Bucket TAG bybucket
    OrdSetFocus(0)
    before := SqlOptimizationCount("JoinedExistsExecutions")
    VAR seeks := SqlOptimizationCount("IndexJoins")
    SELECT t.Id FROM ex_target t WHERE NOT EXISTS ;
        (SELECT 1 FROM ex_source s JOIN ex_keys k ON s.Bucket = k.Bucket AND s.Grp = t.Grp ;
         WHERE s.Bucket = t.Bucket AND s.Flag = k.Allowed) ORDER BY t.Id INTO CURSOR ex_result
    VerifySqlOptimization("IndexJoins", seeks)
    VerifySqlOptimization("JoinedExistsExecutions", before)
    VerifyTable(2, "Joined NOT EXISTS with NULL and rejected matches", TRUE, {{3}, {4}})

    before := SqlOptimizationCount("JoinedExistsExecutions")
    SELECT Id FROM ex_target WHERE EXISTS ;
        (SELECT UnexpectedExistsProjection(k.Allowed) FROM ex_source s LEFT JOIN ex_keys k ON s.Bucket = k.Bucket) INTO CURSOR ex_result
    VerifySqlOptimization("JoinedExistsExecutions", before)
    VerifyTable(4, "Outer join skips unused projections", TRUE)
    before := SqlOptimizationCount("JoinedExistsExecutions")
    SELECT Id FROM ex_target WHERE EXISTS (SELECT UnexpectedExistsProjection(j.Allowed) FROM ex_source s ;
        JOIN ex_keys k ON s.Bucket = k.Bucket JOIN ex_keys j ON k.Bucket = j.Bucket) INTO CURSOR ex_result
    VerifySqlOptimization("JoinedExistsExecutions", before)
    VerifyTable(4, "Multi-table join skips unused projections", TRUE)
    before := SqlOptimizationCount("JoinedExistsExecutions")
    SELECT t.Id FROM ex_target t WHERE EXISTS ;
        (SELECT 1 FROM (ex_source s FULL JOIN ex_keys k ON s.Bucket = k.Bucket) ;
         WHERE s.Bucket IS NULL AND k.Bucket = t.Id) INTO CURSOR ex_result
    VerifySqlOptimization("JoinedExistsExecutions", before)
    VerifyTable(1, "Grouped FULL JOIN visits unmatched right rows", TRUE, {{3}})

    before := SqlOptimizationCount("JoinedExistsExecutions")
    SELECT Id FROM ex_target WHERE EXISTS (SELECT DISTINCT s.Bucket FROM ex_source s ;
        JOIN ex_keys k ON s.Bucket = k.Bucket) INTO CURSOR ex_result
    VerifyTable(4, "DISTINCT retains normal subquery execution", TRUE)
    SELECT Id FROM ex_target WHERE EXISTS (SELECT 1 FROM ex_source s CROSS JOIN ex_keys k ;
        WHERE s.Flag = 0 OR k.Allowed = 1) INTO CURSOR ex_result
    VerifyTable(4, "Disjunction retains normal subquery execution", TRUE)

    SqlExpressionEvaluationCount := 0
    SELECT Id FROM ex_target WHERE EXISTS ;
        (SELECT 1 FROM ex_source s JOIN ex_keys k ON CountSqlExpression(s.Bucket) = k.Bucket) INTO CURSOR ex_result
    VerifyTable(4, "Volatile ON keeps full evaluation", TRUE)
    Xunit.Assert.Equal(20, SqlExpressionEvaluationCount)
    VAR lateError := Xunit.Assert.ThrowsAny<Exception>({ =>
        SELECT Id FROM ex_target WHERE EXISTS ;
            (SELECT 1 FROM ex_source s CROSS JOIN ex_keys k WHERE CAST(s.Grp AS I NOT NULL) = 7) INTO CURSOR ex_result
    })
    Xunit.Assert.Contains("CAST expression does not accept NULL", lateError:ToString())
    Xunit.Assert.Equal(before, SqlOptimizationCount("JoinedExistsExecutions"))

    DbSelectArea("ex_keys")
    OrdSetFocus("bybucket")
    SELECT Id FROM ex_target WHERE EXISTS (SELECT 1 FROM ex_source s CROSS JOIN ex_keys k) INTO CURSOR ex_result
    VerifyTable(4, "Active order", TRUE)
    DbSelectArea("ex_keys")
    OrdSetFocus(0)
    DbSetFilter("Allowed = 9")
    SELECT Id FROM ex_target WHERE EXISTS (SELECT 1 FROM ex_source s CROSS JOIN ex_keys k) INTO CURSOR ex_result
    VerifyTable(4, "Joined EXISTS ignores the inner source filter", TRUE)
    DbSelectArea("ex_keys")
    DbSetFilter(NULL)
    TRY
        SET OPTIMIZE OFF
        SELECT Id FROM ex_target WHERE EXISTS ;
            (SELECT UnexpectedExistsProjection(s.Flag) FROM ex_source s CROSS JOIN ex_keys k) INTO CURSOR ex_result
        VerifyTable(4, "SET OPTIMIZE OFF still skips unused projections", TRUE)
        Xunit.Assert.Equal(before, SqlOptimizationCount("JoinedExistsExecutions"))
    FINALLY
        SET OPTIMIZE ON
        DbCloseArea("ex_keys")
    END TRY
    RETURN

FUNCTION TestCorrelatedExists() AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR ex_target (Id I, Grp I NULL, Bucket I)
    CREATE CURSOR ex_source (Grp I NULL, Bucket I, Flag I)
    INSERT INTO ex_target VALUES (1, 7, 1)
    INSERT INTO ex_target VALUES (2, 7, 1)
    INSERT INTO ex_target VALUES (3, 7, 2)
    INSERT INTO ex_target VALUES (4, .NULL., 1)
    INSERT INTO ex_source VALUES (7, 1, 1)
    INSERT INTO ex_source VALUES (7, 1, 1)
    INSERT INTO ex_source VALUES (7, 2, 0)
    INSERT INTO ex_source VALUES (.NULL., 1, 1)

    VAR before := SqlOptimizationCount("CorrelatedExistsPlans")
    SELECT t.Id FROM ex_target t WHERE EXISTS ;
        (SELECT UnexpectedExistsProjection(s.Flag) FROM ex_source s WHERE s.Grp = t.Grp AND s.Bucket = t.Bucket AND s.Flag = 1) ;
        ORDER BY t.Id INTO CURSOR ex_result
    VerifySqlOptimization("CorrelatedExistsPlans", before)
    VerifyTable(2, "EXISTS retains duplicate outer matches", TRUE, {{1}, {2}})

    before := SqlOptimizationCount("CorrelatedExistsPlans")
    SELECT t.Id FROM ex_target t WHERE NOT EXISTS ;
        (SELECT s.Flag FROM ex_source s WHERE s.Grp = t.Grp AND s.Bucket = t.Bucket AND s.Flag = 1) ;
        ORDER BY t.Id INTO CURSOR ex_result
    VerifySqlOptimization("CorrelatedExistsPlans", before)
    VerifyTable(2, "NOT EXISTS includes NULL probes and rejected residuals", TRUE, {{3}, {4}})

    before := SqlOptimizationCount("CorrelatedExistsPlans")
    SELECT t.Id FROM ex_target t WHERE t.Id = 3 OR EXISTS ;
        (SELECT s.Flag FROM ex_source s WHERE s.Grp = t.Grp AND s.Flag = 99) INTO CURSOR ex_result
    VerifySqlOptimization("CorrelatedExistsPlans", before)
    VerifyTable(1, "Compound predicate decorrelates EXISTS and handles an empty result", TRUE, {{3}})

    FOREACH VAR columnName IN <STRING>{"s.NoSuchColumn", "NoSuchColumn"}
        LOCAL rejected := FALSE AS LOGIC
        TRY
            SELECT t.Id FROM ex_target t WHERE EXISTS (SELECT &columnName FROM ex_source s WHERE s.Grp = t.Grp) INTO CURSOR ex_result
        CATCH error AS Exception
            rejected := error:Message:IndexOf("NoSuchColumn", StringComparison.OrdinalIgnoreCase) >= 0
        END TRY
        Xunit.Assert.True(rejected)
    NEXT

    TestJoinedExists()

    before := SqlOptimizationCount("CorrelatedExistsPlans")
    DELETE FROM ex_target WHERE EXISTS (SELECT s.Flag FROM ex_source s ;
        WHERE s.Grp = ex_target.Grp AND s.Bucket = ex_target.Bucket AND s.Flag = 1)
    VerifySqlOptimization("CorrelatedExistsPlans", before)
    Xunit.Assert.Equal(2, (INT)_TALLY)
    FOR LOCAL recordNumber := 1 AS INT TO 4
        ("ex_target")->DbGoto(recordNumber)
        Xunit.Assert.Equal(recordNumber <= 2, ("ex_target")->Deleted())
    NEXT
    before := SqlOptimizationCount("CorrelatedExistsPlans")
    DELETE FROM ex_target WHERE NOT EXISTS (SELECT s.Flag FROM ex_source s ;
        WHERE s.Grp = ex_target.Grp AND s.Bucket = ex_target.Bucket AND s.Flag = 1)
    VerifySqlOptimization("CorrelatedExistsPlans", before)
    Xunit.Assert.Equal(2, (INT)_TALLY)
    FOR LOCAL recordNumber := 1 AS INT TO 4
        ("ex_target")->DbGoto(recordNumber)
        Xunit.Assert.True(("ex_target")->Deleted())
    NEXT
    DbCloseArea("ex_target")
    DbCloseArea("ex_source")
    RETURN

FUNCTION TestExpandedCorrelatedSubqueries() AS VOID
    LOCAL previousOptimize := RuntimeState.Optimize AS LOGIC
    LOCAL optimizationsDisabled := !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    TRY
        SET OPTIMIZE ON
        SET DELETED OFF

        // 1. General correlated IN / NOT IN with full 3-valued NULL semantics (outer value != correlation key).
        CREATE CURSOR gci_orders (RowId I, CustId I NULL, ItemId I NULL, Active L)
        CREATE CURSOR gci_lines (CustId I NULL, ItemId I NULL, Qty I)
        INSERT INTO gci_orders VALUES (1, 10, 100, .T.)     // matches (10, 100)
        INSERT INTO gci_orders VALUES (2, 10, 200, .T.)     // bucket {100}, no NULL -> NOT IN is TRUE
        INSERT INTO gci_orders VALUES (3, 10, .NULL., .T.)  // bucket {100}, NULL outer -> UNKNOWN
        INSERT INTO gci_orders VALUES (4, 20, 100, .T.)     // bucket {100, NULL} -> IN TRUE, NOT IN FALSE
        INSERT INTO gci_orders VALUES (5, 20, 300, .T.)     // bucket {100, NULL} -> UNKNOWN
        INSERT INTO gci_orders VALUES (6, 30, 100, .T.)     // empty bucket -> IN FALSE, NOT IN TRUE
        INSERT INTO gci_orders VALUES (7, 30, .NULL., .T.)  // empty bucket -> IN FALSE, NOT IN TRUE even for NULL!
        INSERT INTO gci_orders VALUES (8, .NULL., 100, .T.) // NULL correlation key -> empty -> NOT IN TRUE
        INSERT INTO gci_orders VALUES (9, .NULL., .NULL., .F.) // NULL key + NULL item -> empty -> NOT IN TRUE

        INSERT INTO gci_lines VALUES (10, 100, 1)
        INSERT INTO gci_lines VALUES (10, 100, 2)
        INSERT INTO gci_lines VALUES (20, 100, 1)
        INSERT INTO gci_lines VALUES (20, .NULL., 1)
        INSERT INTO gci_lines VALUES (.NULL., 100, 1)

        VAR inPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
        SELECT o.RowId FROM gci_orders o ;
            WHERE o.ItemId IN (SELECT l.ItemId FROM gci_lines l WHERE l.CustId = o.CustId) ;
            ORDER BY o.RowId INTO CURSOR gci_res
        VerifySqlOptimization("CorrelatedInPlans", inPlansBefore)
        VerifyTable(2, "General correlated IN must match non-key membership column", TRUE, {{1}, {4}})

        inPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
        SELECT o.RowId FROM gci_orders o ;
            WHERE o.ItemId NOT IN (SELECT l.ItemId FROM gci_lines l WHERE l.CustId = o.CustId) ;
            ORDER BY o.RowId INTO CURSOR gci_res
        VerifySqlOptimization("CorrelatedInPlans", inPlansBefore)
        VerifyTable(5, "General correlated NOT IN must preserve 3-valued NULL and empty-set semantics", TRUE, ;
            {{2}, {6}, {7}, {8}, {9}})

        inPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
        SELECT o.RowId FROM gci_orders o ;
            WHERE NOT (o.ItemId IN (SELECT l.ItemId FROM gci_lines l WHERE l.CustId = o.CustId)) ;
            ORDER BY o.RowId INTO CURSOR gci_res
        VerifySqlOptimization("CorrelatedInPlans", inPlansBefore)
        VerifyTable(5, "NOT around general correlated IN must match NOT IN semantics", TRUE, ;
            {{2}, {6}, {7}, {8}, {9}})

        inPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
        SELECT o.RowId FROM gci_orders o ;
            WHERE o.Active AND o.ItemId IN (SELECT DISTINCT l.ItemId FROM gci_lines l WHERE l.CustId = o.CustId) ;
            ORDER BY o.RowId INTO CURSOR gci_res
        VerifySqlOptimization("CorrelatedInPlans", inPlansBefore)
        VerifyTable(2, "Compound AND + DISTINCT general correlated IN must decorrelate", TRUE, {{1}, {4}})

        inPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
        SELECT o.RowId FROM gci_orders o ;
            WHERE o.ItemId IN (SELECT l.ItemId FROM gci_lines l WHERE l.CustId = o.CustId GROUP BY l.ItemId) ;
            ORDER BY o.RowId INTO CURSOR gci_res
        VerifySqlOptimization("CorrelatedInPlans", inPlansBefore)
        VerifyTable(2, "Grouped correlated IN without HAVING must decorrelate", TRUE, {{1}, {4}})

        // 2. Compound EXISTS / NOT EXISTS with DISTINCT, GROUP BY, multi-table INNER/LEFT JOIN.
        VAR existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        VAR existsExecBefore := SqlOptimizationCount("ExistsExecutions")
        SELECT o.RowId FROM gci_orders o ;
            WHERE o.Active AND EXISTS (SELECT DISTINCT l.ItemId FROM gci_lines l WHERE l.CustId = o.CustId AND l.Qty = 2) ;
            ORDER BY o.RowId INTO CURSOR gci_res
        VerifySqlOptimization("CorrelatedExistsPlans", existsPlansBefore)
        Xunit.Assert.Equal(IIF(optimizationsDisabled, 9, 0), SqlOptimizationCount("ExistsExecutions") - existsExecBefore)
        VerifyTable(3, "Compound AND + DISTINCT correlated EXISTS must decorrelate with zero per-row executions", TRUE, ;
            {{1}, {2}, {3}})

        existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        SELECT o.RowId FROM gci_orders o ;
            WHERE EXISTS (SELECT l.CustId FROM gci_lines l WHERE l.CustId = o.CustId GROUP BY l.CustId) ;
              AND NOT EXISTS (SELECT l.CustId FROM gci_lines l WHERE l.CustId = o.CustId AND l.Qty = 2) ;
            ORDER BY o.RowId INTO CURSOR gci_res
        Xunit.Assert.Equal(IIF(optimizationsDisabled, 0, 2), SqlOptimizationCount("CorrelatedExistsPlans") - existsPlansBefore)
        VerifyTable(2, "Grouped EXISTS combined with NOT EXISTS must decorrelate both subqueries", TRUE, {{4}, {5}})

        // Invalid column in grouped EXISTS must still fail clearly (not silently bypassed).
        LOCAL invalidGroupedRejected := FALSE AS LOGIC
        TRY
            SELECT o.RowId FROM gci_orders o WHERE EXISTS (SELECT l.Qty FROM gci_lines l WHERE l.CustId = o.CustId GROUP BY l.CustId) INTO CURSOR gci_res
        CATCH AS Exception
            invalidGroupedRejected := TRUE
        END TRY
        Xunit.Assert.True(invalidGroupedRejected)

        CREATE CURSOR gci_cust (CustId I, Tier C(4))
        INSERT INTO gci_cust VALUES (10, "GOLD")
        INSERT INTO gci_cust VALUES (20, "GOLD")
        INSERT INTO gci_cust VALUES (30, "BASE")

        existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        SELECT o.RowId FROM gci_orders o INNER JOIN gci_cust c ON o.CustId = c.CustId ;
            WHERE c.Tier = "GOLD" AND EXISTS (SELECT 1 FROM gci_lines l WHERE l.CustId = o.CustId AND l.Qty = 2) ;
            ORDER BY o.RowId INTO CURSOR gci_res
        VerifySqlOptimization("CorrelatedExistsPlans", existsPlansBefore)
        VerifyTable(3, "Multi-table INNER JOIN with correlated EXISTS must decorrelate", TRUE, {{1}, {2}, {3}})

        inPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
        SELECT o.RowId FROM gci_orders o LEFT JOIN gci_cust c ON o.CustId = c.CustId ;
            WHERE o.ItemId IN (SELECT l.ItemId FROM gci_lines l WHERE l.CustId = c.CustId) ;
            ORDER BY o.RowId INTO CURSOR gci_res
        VerifySqlOptimization("CorrelatedInPlans", inPlansBefore)
        VerifyTable(2, "LEFT JOIN with NULL-extended outer key and general correlated IN must match baseline", TRUE, {{1}, {4}})

        // 3. DELETE and UPDATE with general correlated IN/NOT IN and compound EXISTS.
        CREATE CURSOR gci_del (RowId I, CustId I NULL, ItemId I NULL)
        INSERT INTO gci_del VALUES (1, 10, 100)
        INSERT INTO gci_del VALUES (2, 10, 200)
        INSERT INTO gci_del VALUES (3, 20, 300)
        INSERT INTO gci_del VALUES (4, 30, 100)
        INSERT INTO gci_del VALUES (5, .NULL., .NULL.)

        inPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
        DELETE FROM gci_del WHERE gci_del.ItemId NOT IN (SELECT l.ItemId FROM gci_lines l WHERE l.CustId = gci_del.CustId)
        VerifySqlOptimization("CorrelatedInPlans", inPlansBefore)
        Xunit.Assert.Equal(3, (INT)_TALLY) // rows 2, 4, 5 (row 3 has NULL in bucket 20 -> UNKNOWN)
        ("gci_del")->DbGoto(1); Xunit.Assert.False(("gci_del")->Deleted())
        ("gci_del")->DbGoto(2); Xunit.Assert.True(("gci_del")->Deleted())
        ("gci_del")->DbGoto(3); Xunit.Assert.False(("gci_del")->Deleted())
        ("gci_del")->DbGoto(4); Xunit.Assert.True(("gci_del")->Deleted())
        ("gci_del")->DbGoto(5); Xunit.Assert.True(("gci_del")->Deleted())
        RECALL ALL IN gci_del

        CREATE CURSOR gci_upd (RowId I, CustId I NULL, ItemId I NULL, Flag I)
        INSERT INTO gci_upd VALUES (1, 10, 100, 0)
        INSERT INTO gci_upd VALUES (2, 10, 200, 0)
        INSERT INTO gci_upd VALUES (3, 20, 100, 0)
        INSERT INTO gci_upd VALUES (4, .NULL., 100, 0)

        existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        UPDATE gci_upd SET Flag = 1 ;
            WHERE gci_upd.ItemId = 100 AND EXISTS (SELECT 1 FROM gci_lines l WHERE l.CustId = gci_upd.CustId)
        VerifySqlOptimization("CorrelatedExistsPlans", existsPlansBefore)
        Xunit.Assert.Equal(2, (INT)_TALLY)

        inPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
        UPDATE gci_upd SET Flag = 2 ;
            WHERE gci_upd.ItemId IN (SELECT l.ItemId FROM gci_lines l WHERE l.CustId = gci_upd.CustId AND l.Qty = 2)
        VerifySqlOptimization("CorrelatedInPlans", inPlansBefore)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        ("gci_upd")->DbGoto(1); Xunit.Assert.Equal(2, (INT)("gci_upd")->FieldGet(4))
        ("gci_upd")->DbGoto(3); Xunit.Assert.Equal(1, (INT)("gci_upd")->FieldGet(4))

        // 4. Correlated scalar memoization in WHERE, UPDATE SET, UPDATE WHERE, and DISTINCT/GROUP BY/HAVING/TOP.
        CREATE CURSOR gcs_outer (RowId I, Grp I NULL, Tag I NULL, Total I)
        CREATE CURSOR gcs_inner (Grp I NULL, Tag I NULL, Val I)
        INSERT INTO gcs_outer VALUES (1, 1, 1, 0)
        INSERT INTO gcs_outer VALUES (2, 1, 1, 0)
        INSERT INTO gcs_outer VALUES (3, 2, 1, 0)
        INSERT INTO gcs_outer VALUES (4, .NULL., 1, 0)
        INSERT INTO gcs_outer VALUES (5, .NULL., 2, 0)
        INSERT INTO gcs_inner VALUES (1, 1, 10)
        INSERT INTO gcs_inner VALUES (1, 1, 20)
        INSERT INTO gcs_inner VALUES (2, 1, 5)

        VAR scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
        VAR scalarExecBefore := SqlOptimizationCount("ScalarExecutions")
        SELECT o.RowId FROM gcs_outer o ;
            WHERE (SELECT COUNT(*) FROM gcs_inner i WHERE i.Grp = o.Grp) = 2 ;
            ORDER BY o.RowId INTO CURSOR gcs_res
        VerifyTable(2, "Correlated scalar in WHERE must match via single-pass precomputation", TRUE, {{1}, {2}})
        Xunit.Assert.Equal(IIF(optimizationsDisabled, 0, 1), SqlOptimizationCount("CorrelatedScalarPlans") - scalarPlansBefore)
        Xunit.Assert.Equal(IIF(optimizationsDisabled, 5, 0), SqlOptimizationCount("ScalarExecutions") - scalarExecBefore)

        // GROUP BY COUNT(*) on a NULL correlation key returns 0 rows -> NULL, NOT 0!
        VAR scalarCachePlansBefore := SqlOptimizationCount("CorrelatedScalarCachePlans")
        VAR scalarCacheHitsBefore := SqlOptimizationCount("CorrelatedScalarCacheHits")
        SELECT o.RowId, (SELECT COUNT(*) FROM gcs_inner i WHERE i.Grp = o.Grp GROUP BY i.Grp) AS GrpCnt ;
            FROM gcs_outer o ORDER BY o.RowId INTO CURSOR gcs_res
        VerifyTable(5, "Grouped correlated scalar COUNT(*) must return NULL on 0 matches and memoize repeated keys", TRUE, ;
            {{1, 2}, {2, 2}, {3, 1}, {4, NULL}, {5, NULL}})
        Xunit.Assert.Equal(IIF(optimizationsDisabled, 0, 1), SqlOptimizationCount("CorrelatedScalarCachePlans") - scalarCachePlansBefore)
        Xunit.Assert.Equal(IIF(optimizationsDisabled, 0, 1), SqlOptimizationCount("CorrelatedScalarCacheHits") - scalarCacheHitsBefore)

        // DISTINCT + ORDER BY + TOP 1 correlated scalar memoization.
        scalarCachePlansBefore := SqlOptimizationCount("CorrelatedScalarCachePlans")
        scalarCacheHitsBefore := SqlOptimizationCount("CorrelatedScalarCacheHits")
        SELECT o.RowId, (SELECT DISTINCT TOP 1 i.Val FROM gcs_inner i WHERE i.Grp = o.Grp ORDER BY i.Val DESC) AS TopVal ;
            FROM gcs_outer o ORDER BY o.RowId INTO CURSOR gcs_res
        VerifyTable(5, "DISTINCT TOP 1 ORDER BY correlated scalar must memoize repeated keys", TRUE, ;
            {{1, 20}, {2, 20}, {3, 5}, {4, NULL}, {5, NULL}})
        Xunit.Assert.Equal(IIF(optimizationsDisabled, 0, 1), SqlOptimizationCount("CorrelatedScalarCachePlans") - scalarCachePlansBefore)
        Xunit.Assert.Equal(IIF(optimizationsDisabled, 0, 1), SqlOptimizationCount("CorrelatedScalarCacheHits") - scalarCacheHitsBefore)

        // Composite NULL key with non-shortcutted expression (COUNT(*) + 1) must not corrupt cache keys.
        SELECT o.RowId, (SELECT COUNT(*) + 1 FROM gcs_inner i WHERE i.Grp = o.Grp AND i.Tag = o.Tag) AS CntPlus ;
            FROM gcs_outer o ORDER BY o.RowId INTO CURSOR gcs_res
        VerifyTable(5, "Composite NULL key with compound COUNT(*)+1 must evaluate cleanly", TRUE, ;
            {{1, 3}, {2, 3}, {3, 2}, {4, 1}, {5, 1}})

        // UPDATE SET correlated scalar single-pass precomputation.
        scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
        scalarExecBefore := SqlOptimizationCount("ScalarExecutions")
        UPDATE gcs_outer SET Total = (SELECT COUNT(*) FROM gcs_inner i WHERE i.Grp = gcs_outer.Grp)
        Xunit.Assert.Equal(5, (INT)_TALLY)
        Xunit.Assert.Equal(IIF(optimizationsDisabled, 0, 1), SqlOptimizationCount("CorrelatedScalarPlans") - scalarPlansBefore)
        Xunit.Assert.Equal(IIF(optimizationsDisabled, 5, 0), SqlOptimizationCount("ScalarExecutions") - scalarExecBefore)
        ("gcs_outer")->DbGoto(1); Xunit.Assert.Equal(2, (INT)("gcs_outer")->FieldGet(4))
        ("gcs_outer")->DbGoto(4); Xunit.Assert.Equal(0, (INT)("gcs_outer")->FieldGet(4))

        // 5. SET OPTIMIZE OFF disables correlated IN, EXISTS, and scalar precomputation/memoization uniformly.
        SET OPTIMIZE OFF
        inPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
        existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
        scalarCachePlansBefore := SqlOptimizationCount("CorrelatedScalarCachePlans")
        SELECT o.RowId FROM gci_orders o ;
            WHERE o.ItemId IN (SELECT l.ItemId FROM gci_lines l WHERE l.CustId = o.CustId) ;
              AND EXISTS (SELECT 1 FROM gci_lines l WHERE l.CustId = o.CustId) ;
            ORDER BY o.RowId INTO CURSOR gci_res
        VerifyTable(2, "SET OPTIMIZE OFF must preserve exact results", TRUE, {{1}, {4}})
        SELECT o.RowId FROM gcs_outer o WHERE (SELECT COUNT(*) FROM gcs_inner i WHERE i.Grp = o.Grp) = 2 ;
            ORDER BY o.RowId INTO CURSOR gcs_res
        VerifyTable(2, "SET OPTIMIZE OFF must preserve scalar WHERE results", TRUE, {{1}, {2}})
        Xunit.Assert.Equal(inPlansBefore, SqlOptimizationCount("CorrelatedInPlans"))
        Xunit.Assert.Equal(existsPlansBefore, SqlOptimizationCount("CorrelatedExistsPlans"))
        Xunit.Assert.Equal(scalarPlansBefore, SqlOptimizationCount("CorrelatedScalarPlans"))
        Xunit.Assert.Equal(scalarCachePlansBefore, SqlOptimizationCount("CorrelatedScalarCachePlans"))
    FINALLY
        RuntimeState.Optimize := previousOptimize
        FOREACH VAR aliasName IN <STRING>{"gci_orders", "gci_lines", "gci_cust", "gci_del", "gci_upd", "gcs_outer", "gcs_inner", "gci_res", "gcs_res"}
            IF Used(aliasName)
                DbCloseArea(aliasName)
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestDeleteSubqueryPredicates() AS VOID
    LOCAL limitId := 4 AS INT
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR dq_target (Id I NULL)
    CREATE CURSOR dq_source (Id I NULL)
    INSERT INTO dq_target VALUES (1)
    INSERT INTO dq_target VALUES (2)
    INSERT INTO dq_target VALUES (limitId)
    INSERT INTO dq_target VALUES (.NULL.)
    INSERT INTO dq_source VALUES (1)
    INSERT INTO dq_source VALUES (2)
    INSERT INTO dq_source VALUES (2)
    INSERT INTO dq_source VALUES (.NULL.)

    DELETE FROM dq_target WHERE Id NOT IN (SELECT Id FROM dq_source)
    Xunit.Assert.Equal(0, (INT)_TALLY)
    DELETE FROM dq_target WHERE Id NOT IN (SELECT Id FROM dq_source WHERE Id = 99)
    VerifyDeleteSubqueryRows(TRUE, TRUE, TRUE, TRUE)
    DELETE FROM dq_target WHERE Id = (SELECT Id FROM dq_source WHERE Id = 1)
    VerifyDeleteSubqueryRows(TRUE, FALSE, FALSE, FALSE)
    DELETE FROM dq_target WHERE Id = ANY (SELECT Id FROM dq_source)
    VerifyDeleteSubqueryRows(TRUE, TRUE, FALSE, FALSE)

    SELECT dq_source
    DELETE FROM dq_target WHERE Id = m.limitId OR EXISTS (SELECT dq_source.Id FROM dq_source WHERE dq_source.Id = dq_target.Id)
    Xunit.Assert.True(String.Equals(Alias(), "dq_source", StringComparison.OrdinalIgnoreCase))
    VerifyDeleteSubqueryRows(TRUE, TRUE, TRUE, FALSE)
    DELETE FROM dq_target WHERE NOT EXISTS (SELECT dq_source.Id FROM dq_source WHERE dq_source.Id = dq_target.Id)
    VerifyDeleteSubqueryRows(FALSE, FALSE, TRUE, TRUE)

    DELETE FROM dq_target WHERE dq_target.Id NOT IN (SELECT dq_source.Id FROM dq_source WHERE dq_source.Id = dq_target.Id)
    VerifyDeleteSubqueryRows(FALSE, FALSE, TRUE, TRUE)
    ("dq_target")->DbGoto(1)
    ("dq_target")->__DbDelete()
    SET DELETED ON
    VAR before := SqlOptimizationCount("CorrelatedInPlans")
    DELETE FROM dq_target WHERE dq_target.Id IN (SELECT dq_source.Id FROM dq_source WHERE dq_source.Id = dq_target.Id)
    VerifySqlOptimization("CorrelatedInPlans", before)
    Xunit.Assert.Equal(1, (INT)_TALLY)
    SET DELETED OFF
    SELECT dq_target
    RECALL ALL

    SELECT dq_source
    LOCAL rejected := FALSE AS LOGIC
    TRY
        DELETE FROM dq_target WHERE dq_target.Id = (SELECT dq_source.Id FROM dq_source WHERE dq_source.Id = dq_target.Id)
    CATCH error AS Exception
        rejected := error:Message:Contains("more than one record")
    END TRY
    Xunit.Assert.True(rejected)
    Xunit.Assert.True(String.Equals(Alias(), "dq_source", StringComparison.OrdinalIgnoreCase))
    FOR LOCAL recordNumber := 1 AS LONG TO 4
        ("dq_target")->DbGoto(recordNumber)
        Xunit.Assert.False(("dq_target")->Deleted())
    NEXT
    DbCloseArea("dq_target")
    DbCloseArea("dq_source")
    RETURN

FUNCTION VerifyDeleteSubqueryRows(first AS LOGIC, second AS LOGIC, third AS LOGIC, fourth AS LOGIC) AS VOID
    VAR expected := <LOGIC>{first, second, third, fourth}
    LOCAL count := 0 AS LONG
    FOR LOCAL recordNumber := 1 AS INT TO expected:Length
        ("dq_target")->DbGoto(recordNumber)
        Xunit.Assert.Equal(expected[recordNumber], ("dq_target")->Deleted())
        IF expected[recordNumber]
            count++
        ENDIF
    NEXT
    Xunit.Assert.Equal(count, (LONG)_TALLY)
    RECALL ALL IN dq_target
    RETURN

FUNCTION TestDeleteInSubquery() AS VOID
    CREATE CURSOR delete_in_target (Id I, Value C(12))
    CREATE CURSOR delete_in_source (Id I)
    INSERT INTO delete_in_target VALUES (1, "one")
    INSERT INTO delete_in_target VALUES (2, "two")
    INSERT INTO delete_in_target VALUES (3, "three")
    INSERT INTO delete_in_target VALUES (4, "four")
    INSERT INTO delete_in_source VALUES (1)
    INSERT INTO delete_in_source VALUES (1)
    INSERT INTO delete_in_source VALUES (3)

    DbSelectArea("delete_in_target")
    DELETE FROM delete_in_target WHERE delete_in_target.Id IN (SELECT Id FROM delete_in_source WHERE Id > 0)
    IF _TALLY != 2 .OR. !String.Equals(Alias(), "delete_in_target", StringComparison.OrdinalIgnoreCase)
        THROW Exception{"DELETE IN should tally matching target rows once and restore the selected area"}
    ENDIF
    DbGoto(1)
    IF !Deleted()
        THROW Exception{"DELETE IN should delete a target row present in the subquery"}
    ENDIF
    DbGoto(2)
    IF Deleted()
        THROW Exception{"DELETE IN should preserve a target row absent from the subquery"}
    ENDIF
    DbGoto(3)
    IF !Deleted()
        THROW Exception{"DELETE IN should delete every matching target row"}
    ENDIF
    DbGoto(4)
    IF Deleted()
        THROW Exception{"DELETE IN should preserve a target row absent from the subquery"}
    ENDIF

    DbSelectArea("delete_in_source")
    IF RecCount() != 3
        THROW Exception{"DELETE IN must leave subquery source rows unchanged"}
    ENDIF
    DbGoTop()
    DO WHILE !Eof()
        IF Deleted()
            THROW Exception{"DELETE IN unexpectedly marked a subquery source row deleted"}
        ENDIF
        DbSkip(1)
    ENDDO

    DbSelectArea("delete_in_target")
    DELETE FROM delete_in_target WHERE delete_in_target.Id IN (SELECT Id FROM delete_in_source WHERE Id = 99)
    IF _TALLY != 0
        THROW Exception{"DELETE IN should set _TALLY to zero for an empty subquery result"}
    ENDIF
    DbGoto(2)
    IF Deleted()
        THROW Exception{"DELETE IN with an empty result must preserve unmatched target rows"}
    ENDIF
    DbGoto(4)
    IF Deleted()
        THROW Exception{"DELETE IN with an empty result must preserve all unmatched target rows"}
    ENDIF

    DELETE FROM delete_in_target WHERE Id NOT IN (SELECT Id FROM delete_in_source)
    Xunit.Assert.Equal(2, (INT)_TALLY)

    IF Used("delete_in_target")
        DbCloseArea("delete_in_target")
    ENDIF
    IF Used("delete_in_source")
        DbCloseArea("delete_in_source")
    ENDIF
    RETURN

FUNCTION IgnoreEmbeddedSqlTestError(oError AS OBJECT) AS USUAL
    RETURN NIL

FUNCTION TestCrossJoinFunctionality() AS VOID

    // Create test tables for CROSS JOIN
    CREATE CURSOR cross_join_table_a (Id N(5), Name C(20))
    CREATE CURSOR cross_join_table_b (Id N(5), Desc C(30))
    CREATE CURSOR cross_join_table_c (Id N(5), Label C(20))

    IF !Used("cross_join_table_a") .OR. !Used("cross_join_table_b") .OR. !Used("cross_join_table_c")
        THROW Exception{"Failed: Failed to create test tables for CROSS JOIN"}
    ENDIF


    // Insert test data
    INSERT INTO cross_join_table_a VALUES (1, "Item A1")
    INSERT INTO cross_join_table_a VALUES (2, "Item A2")

    INSERT INTO cross_join_table_b VALUES (1, "Description B1")
    INSERT INTO cross_join_table_b VALUES (2, "Description B2")
    INSERT INTO cross_join_table_b VALUES (3, "Description B3")
    INSERT INTO cross_join_table_c VALUES (2, "Label C2")
    INSERT INTO cross_join_table_c VALUES (3, "Label C3")


// Test explicit CROSS JOIN syntax

    SELECT cross_join_table_a.Name, cross_join_table_b.Desc ;
        FROM cross_join_table_a ;
        CROSS JOIN cross_join_table_b
    VerifyTable(6, "Failed: Expected 6 records from explicit CROSS JOIN", TRUE, ;
            { {"Item A1", "Description B1"}, ;
              {"Item A1", "Description B2"}, ;
              {"Item A1", "Description B3"}, ;
              {"Item A2", "Description B1"}, ;
              {"Item A2", "Description B2"}, ;
              {"Item A2", "Description B3"} } )

// Test CROSS JOIN with aliases

    SELECT a.Name, b.Desc ;
        FROM cross_join_table_a a ;
        CROSS JOIN cross_join_table_b b
    VerifyTable(6, "Failed: Expected 6 records from CROSS JOIN with aliases", TRUE, ;
            { {"Item A1", "Description B1"}, ;
              {"Item A1", "Description B2"}, ;
              {"Item A1", "Description B3"}, ;
              {"Item A2", "Description B1"}, ;
              {"Item A2", "Description B2"}, ;
              {"Item A2", "Description B3"} } )

// Test CROSS JOIN with WHERE clause

    SELECT a.Name, b.Desc ;
        FROM cross_join_table_a a ;
        CROSS JOIN cross_join_table_b b ;
        WHERE a.Id = 1
    VerifyTable(3, "Failed: Expected 3 records from CROSS JOIN with WHERE", TRUE, ;
            { {"Item A1", "Description B1"}, ;
              {"Item A1", "Description B2"}, ;
              {"Item A1", "Description B3"} } )

    SELECT a.Name, b.Desc ;
        FROM cross_join_table_a a ;
        CROSS JOIN cross_join_table_b b ;
        WHERE b.Id >= 2
    VerifyTable(4, "Failed: Inner-table-only candidates changed cross-join results", TRUE)

    // Multi-table candidate bitmaps must prune both sides without changing
    // the nested-loop result set. The full WHERE expression remains authoritative.
    SELECT a.Name, b.Desc ;
        FROM cross_join_table_a a ;
        CROSS JOIN cross_join_table_b b ;
        WHERE a.Id = 2 AND b.Id >= 2
    VerifyTable(2, "Failed: Per-table candidates changed multi-table AND results", TRUE, ;
            { {"Item A2", "Description B2"}, ;
              {"Item A2", "Description B3"} } )

    SELECT a.Name, b.Desc, c.Label ;
        FROM cross_join_table_a a ;
        CROSS JOIN cross_join_table_b b ;
        CROSS JOIN cross_join_table_c c ;
        WHERE a.Id = 2 AND b.Id >= 2 AND c.Id >= 2
    VerifyTable(4, "Failed: Three-table candidate carry/reset changed rows", TRUE)

    SELECT a.Name, b.Desc ;
        FROM cross_join_table_a a ;
        CROSS JOIN cross_join_table_b b ;
        WHERE a.Id = 99 AND b.Id = 2
    VerifyTable(0, "Failed: Empty candidate list should produce no rows", TRUE)

    SELECT a.Name, b.Desc ;
        FROM cross_join_table_a a ;
        CROSS JOIN cross_join_table_b b ;
        WHERE a.Id = 2 AND b.Id = 99
    VerifyTable(0, "Failed: Empty inner candidate list should produce no rows", TRUE)

    SELECT a.Name, b.Desc ;
        FROM cross_join_table_a a ;
        CROSS JOIN cross_join_table_b b ;
        WHERE a.Id = 1 OR b.Id = 3
    VerifyTable(4, "Failed: Cross-table OR candidate fallback returned incorrect rows", TRUE, ;
            { {"Item A1", "Description B1"}, ;
              {"Item A1", "Description B2"}, ;
              {"Item A1", "Description B3"}, ;
              {"Item A2", "Description B3"} } )

    // Bare JOIN and INNER JOIN both apply their ON predicate.
    SELECT a.Name, b.Desc ;
        FROM cross_join_table_a a ;
        JOIN cross_join_table_b b ON a.Id = b.Id
    VerifyTable(2, "Failed: Expected matching rows from JOIN ON", TRUE, ;
            { {"Item A1", "Description B1"}, ;
              {"Item A2", "Description B2"} } )

    SELECT a.Name, b.Desc ;
        FROM cross_join_table_a a ;
        INNER JOIN cross_join_table_b b ON a.Id = b.Id AND b.Id > 1 ;
        WHERE a.Id = 2
    VerifyTable(1, "Failed: Expected ON predicates and WHERE to both apply", TRUE, ;
            { {"Item A2", "Description B2"} } )

    SELECT a.Name, c.Label ;
        FROM cross_join_table_a a ;
        JOIN cross_join_table_b b ON a.Id = b.Id ;
        INNER JOIN cross_join_table_c c ON b.Id = c.Id
    VerifyTable(1, "Failed: Expected chained JOIN predicates to apply", TRUE, ;
            { {"Item A2", "Label C2"} } )

    // Duplicate source rows must remain distinct result combinations.
    INSERT INTO cross_join_table_b VALUES (2, "Description B2 duplicate")
    SELECT a.Name, b.Desc ;
        FROM cross_join_table_a a ;
        CROSS JOIN cross_join_table_b b ;
        WHERE a.Id = 1 AND b.Id = 2
    VerifyTable(2, "Failed: Duplicate candidate rows were collapsed", TRUE)

    // Candidate generation must ignore SET FILTER and leave the caller's filter intact.
    DbSelectArea("cross_join_table_b")
    DbSetFilter("Id = 2")
    SELECT a.Name, b.Desc ;
        FROM cross_join_table_a a ;
        CROSS JOIN cross_join_table_b b ;
        WHERE b.Id >= 2
    VerifyTable(6, "CROSS JOIN applies WHERE independently of SET FILTER", TRUE)
    DbSelectArea("cross_join_table_b")
    IF String.IsNullOrWhiteSpace((STRING)DbInfo(DBI_DBFILTER))
        THROW Exception{"SELECT cleared the source-table filter"}
    ENDIF
    DbSetFilter(NULL)

    // Candidate record lists must preserve the source's active RDD order.
    INSERT INTO cross_join_table_b VALUES (4, "Description B4")
    INSERT INTO cross_join_table_b VALUES (0, "Description B0")
    DbSelectArea("cross_join_table_b")
    IF !DbCreateOrder("IdOrder",, "Id")
        THROW Exception{"Could not create order for candidate traversal test"}
    ENDIF
    OrdSetFocus("IdOrder")
    SELECT a.Name, b.Id ;
        FROM cross_join_table_a a ;
        CROSS JOIN cross_join_table_b b ;
        WHERE a.Id = 1 AND b.Id >= 0
    VerifyTable(6, "Failed: Candidate lists changed active-index traversal order", TRUE, ;
        { {"Item A1", 0}, ;
          {"Item A1", 1}, ;
          {"Item A1", 2}, ;
          {"Item A1", 2}, ;
          {"Item A1", 3}, ;
          {"Item A1", 4} } )
    DbSelectArea("cross_join_table_b")
    OrdSetFocus(0)

    // Close the test tables
    USE IN cross_join_table_a
    USE IN cross_join_table_b
    USE IN cross_join_table_c

    RETURN

FUNCTION TestDeletedCandidateRows() AS VOID
    CREATE CURSOR deleted_candidate_left (Id N(5))
    CREATE CURSOR deleted_candidate_right (Id N(5))
    INSERT INTO deleted_candidate_left VALUES (1)
    INSERT INTO deleted_candidate_left VALUES (2)
    INSERT INTO deleted_candidate_right VALUES (1)
    INSERT INTO deleted_candidate_right VALUES (2)
    DbSelectArea("deleted_candidate_right")
    GO 2
    __DbDelete()
    INSERT INTO deleted_candidate_right VALUES (3)

    LOCAL oldDeleted := SetDeleted() AS LOGIC
    TRY
        SetDeleted(TRUE)

        SELECT a.Id, b.Id ;
            FROM deleted_candidate_left a ;
            CROSS JOIN deleted_candidate_right b ;
            WHERE b.Id >= 1
        VerifyTable(4, "Failed: Candidate scan included a deleted source row", TRUE)
    FINALLY
        SetDeleted(oldDeleted)
        IF Used("deleted_candidate_left")
            USE IN deleted_candidate_left
        ENDIF
        IF Used("deleted_candidate_right")
            USE IN deleted_candidate_right
        ENDIF
    END TRY
    RETURN

FUNCTION TestUnionFunctionality() AS VOID
    CREATE CURSOR union_left (Id N(5) NULL, Label C(20) NULL)
    CREATE CURSOR union_middle (Id N(5) NULL, Label C(20) NULL)
    CREATE CURSOR union_right (Id N(5) NULL, Label C(20) NULL)
    CREATE CURSOR union_empty (Id N(5) NULL, Label C(20) NULL)
    CREATE CURSOR union_integer (Id I NULL, Label C(20) NULL)
    CREATE CURSOR union_null_left (Id N(5))
    CREATE CURSOR union_null_right (Id N(5))

    INSERT INTO union_left VALUES (1, "one")
    INSERT INTO union_left VALUES (2, "shared")
    INSERT INTO union_left VALUES (2, "duplicate value")
    INSERT INTO union_middle VALUES (2, "shared")
    INSERT INTO union_middle VALUES (3, "three")
    INSERT INTO union_right VALUES (1, "one")
    INSERT INTO union_right VALUES (4, "four")
    INSERT INTO union_integer VALUES (5, "five")

    CREATE CURSOR union_dates (Moment D NULL)
    CREATE CURSOR union_times (Moment T NULL)
    INSERT INTO union_dates VALUES (DATE(2024, 1, 2))
    INSERT INTO union_dates VALUES (NULL)
    INSERT INTO union_times VALUES (DATETIME(2024, 1, 2, 0, 0, 0))
    INSERT INTO union_times VALUES (DATETIME(2024, 1, 2, 12, 0, 0))
    INSERT INTO union_times VALUES (NULL)
    SELECT Moment FROM union_dates UNION SELECT Moment FROM union_times INTO CURSOR union_temporal_keys
    VerifyTable(3, "Temporal UNION groups midnight with Date while preserving time and NULL", TRUE, ;
        {{DateTime{2024, 1, 2}}, {NULL}, {DateTime{2024, 1, 2, 12, 0, 0}}})

    VAR before := SqlOptimizationCount("StreamingUnionAll")
    SELECT Moment FROM union_dates UNION ALL SELECT Moment FROM union_times INTO TABLE union_out
    VerifySqlOptimization("StreamingUnionAll", before)
    Xunit.Assert.False((LOGIC)DbInfo(DBI_ISTEMPORARY))
    VerifyTable(5, "UNION ALL into a table widens dates and retains duplicate timestamps", TRUE, ;
        {{DateTime{2024, 1, 2}}, {NULL}, {DateTime{2024, 1, 2}}, {DateTime{2024, 1, 2, 12, 0, 0}}, {NULL}})

    CREATE CURSOR union_wide (Id N(8, 2) NULL, Label C(32) NULL, Notes M NULL)
    INSERT INTO union_wide VALUES (3.75, "a label wider than twenty", "memo value")
    INSERT INTO union_wide VALUES (NULL, NULL, NULL)
    before := SqlOptimizationCount("StreamingUnionAll")
    SELECT Id, Label AS Title, Label AS Body FROM union_left WHERE Id = 1 ;
        UNION ALL SELECT Id, Label, Label AS Txt FROM union_empty ;
        UNION ALL SELECT Id, Label, Notes FROM union_wide INTO CURSOR union_merged READWRITE
    VerifySqlOptimization("StreamingUnionAll", before)
    Xunit.Assert.False((LOGIC)DbInfo(DBI_READONLY))
    Xunit.Assert.Equal(1, (INT)RecNo())
    Xunit.Assert.Equal(3, (INT)_TALLY)
    Xunit.Assert.Equal("TITLE", FieldName(2):ToUpperInvariant())
    VerifySchemaColumn(DbStruct(), 2, "C", 32, 0, TRUE)
    VerifySchemaColumn(DbStruct(), 3, "M", 4, 0, TRUE)
    VerifyTable(3, "Last UNION ALL branch widens earlier rows", TRUE, ;
        {{1, "one", "one"}, {3.75, "a label wider than twenty", "memo value"}, {NULL, NULL, NULL}})

    SELECT Id AS SortId, 1 AS Bucket, Label FROM union_left ;
        UNION ALL SELECT Id, 2 AS Bucket, Label FROM union_middle ;
        UNION SELECT Id, 1 AS Bucket, Label FROM union_right ;
        UNION ALL SELECT Id, 1 AS Bucket, Label FROM union_wide ORDER BY SortId, 2 DESC
    CheckImplicitSelectResult(8)
    VerifySchemaColumn(DbStruct(), 3, "C", 32, 0, TRUE)
    VerifyTable(8, "UNION sorts by alias and ordinal with stable ties after widening", TRUE, ;
        {{NULL, 1, NULL}, {1, 1, "one"}, {2, 2, "shared"}, {2, 1, "shared"}, ;
         {2, 1, "duplicate value"}, {3, 2, "three"}, {3.75, 1, "a label wider than twenty"}, {4, 1, "four"}})
    USE IN union_wide

    SELECT Id FROM union_empty UNION ALL SELECT Id FROM union_left WHERE Id < 0
    CheckImplicitSelectResult(0)
    USE IN QUERY

    CREATE CURSOR union_double (Id B NULL)
    INSERT INTO union_double VALUES (0.125)
    INSERT INTO union_double VALUES (5.0)
    INSERT INTO union_double VALUES (NULL)

    SELECT Id FROM union_integer UNION SELECT Id FROM union_double INTO CURSOR union_double_distinct
    VerifyTable(3, "Mixed Integer and Double UNION preserves fractions and removes duplicates", TRUE, ;
        {{5}, {0.125}, {NULL}})

    SELECT Id FROM union_double UNION ALL SELECT Id FROM union_integer INTO CURSOR union_double_all
    VerifyTable(4, "Mixed Double and Integer UNION ALL preserves fractions and duplicates", TRUE, ;
        {{0.125}, {5}, {NULL}, {5}})

    SELECT Id, Label FROM union_left UNION ALL SELECT Id, Label FROM union_middle INTO CURSOR UnionAllResult
    VerifyTable(5, "UNION ALL should preserve duplicates and branch order", TRUE, ;
        { {1, "one"}, {2, "shared"}, {2, "duplicate value"}, {2, "shared"}, {3, "three"} } )

    before := SqlOptimizationCount("StreamingUnionAll")
    SELECT Id, Label FROM union_left UNION SELECT Id, Label FROM union_middle INTO CURSOR UnionDistinctResult
    VerifyTable(4, "UNION should remove duplicates across branches", TRUE, ;
        { {1, "one"}, {2, "shared"}, {2, "duplicate value"}, {3, "three"} } )

    SELECT Id, Label FROM union_left UNION ALL SELECT Id, Label FROM union_middle UNION SELECT Id, Label FROM union_right
    VerifyTable(5, "Mixed UNION operators should apply left to right", TRUE)
    Xunit.Assert.Equal(before, SqlOptimizationCount("StreamingUnionAll"))

    SELECT Id FROM union_left UNION SELECT Id FROM union_middle UNION SELECT Id FROM union_right ;
        UNION ALL SELECT Id FROM union_left UNION ALL SELECT Id FROM union_integer ;
        UNION SELECT Id FROM union_empty UNION ALL SELECT Id FROM union_middle
    CheckImplicitSelectResult(7)
    VerifyTable(7, "An empty UNION deduplicates all preceding rows and preserves trailing ALL rows", TRUE, ;
        {{1}, {2}, {3}, {4}, {5}, {2}, {3}})

    VAR savedCollation := SetFoxCollation("MACHINE")
    TRY
        SELECT 'A' AS Txt FROM union_integer UNION SELECT 'a' AS Txt FROM union_integer ;
            UNION SELECT CAST(SetFoxCollation('GENERAL') AS C(10)) AS Txt FROM union_integer
        VerifyTable(2, "UNION rechecks earlier rows when a branch changes collation", TRUE, {{"A"}, {"GENERAL"}})
    FINALLY
        SetFoxCollation(savedCollation)
    END TRY

    SELECT Id, Label FROM union_left UNION ALL SELECT Id, Label FROM union_empty
    VerifyTable(3, "An empty UNION ALL branch should add no rows", TRUE)

    SELECT Id, Label FROM union_left UNION ALL SELECT Id, Label FROM union_integer
    VerifyTable(4, "Compatible numeric branch types should combine", TRUE)

    SELECT TOP 1 Id, Label FROM union_left UNION ALL SELECT TOP 1 Id, Label FROM union_middle
    VerifyTable(2, "TOP should apply independently to each UNION branch", TRUE)

    before := SqlOptimizationCount("StreamingUnionAll")
    SELECT DISTINCT Id FROM union_left UNION ALL SELECT TOP 1 Id FROM union_middle ;
        UNION ALL SELECT COUNT(*) FROM union_right
    VerifySqlOptimization("StreamingUnionAll", before)
    CheckImplicitSelectResult(4)
    VerifyTable(4, "DISTINCT, TOP and COUNT apply within each branch", TRUE, {{1}, {2}, {2}, {2}})

    before := SqlOptimizationCount("StreamingUnionAll")
    SELECT Id, Label FROM union_left UNION ALL SELECT Id, Label FROM union_middle ORDER BY Id DESC INTO CURSOR UnionOrderedResult
    Xunit.Assert.Equal(before, SqlOptimizationCount("StreamingUnionAll"))
    VerifyTable(5, "Final ORDER BY should sort the combined UNION result", TRUE, ;
        { {3, "three"}, {2, "shared"}, {2, "duplicate value"}, {2, "shared"}, {1, "one"} } )

    SELECT SUM(Id) AS Total FROM union_null_left UNION ALL SELECT SUM(Id) AS Total FROM union_null_right
    VerifyTable(2, "UNION ALL should preserve NULL values", TRUE, { {NULL}, {NULL} } )

    SELECT SUM(Id) AS Total FROM union_null_left UNION SELECT SUM(Id) AS Total FROM union_null_right
    VerifyTable(1, "UNION should treat NULL result rows as duplicates", TRUE, { {NULL} } )

    LOCAL incompatibleSchemaError := FALSE AS LOGIC
    TRY
        SELECT Label FROM union_left UNION ALL SELECT Id FROM union_integer
    CATCH ex AS Exception
        incompatibleSchemaError := ex:Message:Contains("incompatible types")
    END TRY
    IF !incompatibleSchemaError
        THROW Exception{"UNION should reject incompatible column types"}
    ENDIF

    VAR mismatch := Xunit.Assert.ThrowsAny<Exception>({ =>
        SELECT Id FROM union_left UNION ALL SELECT Id, Label FROM union_empty INTO CURSOR bad_union
    })
    Xunit.Assert.Contains("same number of columns", mismatch:Message)
    Xunit.Assert.False(Used("bad_union"))

    SELECT union_integer
    VAR original := RuntimeState.Workareas:CurrentWorkarea
    VAR areaCount := RuntimeState.Workareas:OpenAliases:Count
    VAR failure := Xunit.Assert.ThrowsAny<Error>({ =>
        SELECT Id FROM union_integer UNION SELECT Id FROM union_left ;
            UNION SELECT SqlDynamicThrowUdf(Id) AS Boom FROM union_right INTO CURSOR union_integer
    })
    Xunit.Assert.Contains("Dynamic UDF error", failure:Message)
    Xunit.Assert.Same(original, RuntimeState.Workareas:CurrentWorkarea)
    Xunit.Assert.Equal(areaCount, RuntimeState.Workareas:OpenAliases:Count)
    VerifyTable(1, "A later failed UNION branch preserves the original destination", FALSE, {{5, "five"}})

    SELECT union_empty
    VAR oldArea := VoDbGetSelect()
    before := SqlOptimizationCount("StreamingUnionAll")
    SELECT Id FROM union_middle UNION ALL SELECT Id FROM union_right INTO CURSOR union_empty
    Xunit.Assert.Equal(oldArea, VoDbGetSelect())
    VerifyTable(4, "UNION ALL replacing an existing cursor", FALSE, {{2}, {3}, {1}, {4}})
    SELECT Id FROM union_empty UNION ALL SELECT Id FROM union_integer INTO CURSOR union_empty
    Xunit.Assert.Equal(oldArea, VoDbGetSelect())
    Xunit.Assert.Equal(before, SqlOptimizationCount("StreamingUnionAll"))
    VerifyTable(5, "Self-replacing UNION ALL", TRUE, {{2}, {3}, {1}, {4}, {5}})

    IF Used("union_left")
        USE IN union_left
    ENDIF
    IF Used("union_middle")
        USE IN union_middle
    ENDIF
    IF Used("union_right")
        USE IN union_right
    ENDIF
    IF Used("union_empty")
        USE IN union_empty
    ENDIF
    IF Used("union_integer")
        USE IN union_integer
    ENDIF
    IF Used("union_null_left")
        USE IN union_null_left
    ENDIF
    IF Used("union_null_right")
        USE IN union_null_right
    ENDIF
    RETURN

FUNCTION TestNestedSubqueryFunctionality() AS VOID
    AppContext.TryGetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, OUT VAR optimizationsDisabled)

    CREATE CURSOR nested_parent (Id N(5) NULL)
    CREATE CURSOR nested_parent_duplicates (Id N(5) NULL)
    CREATE CURSOR nested_group_parent (Bucket I, Id N(5) NULL)
    CREATE CURSOR nested_child (Id N(5) NULL, Label C(20))
    CREATE CURSOR nested_empty (Id N(5) NULL)
    CREATE CURSOR nested_repeat (Id N(5) NULL)
    CREATE CURSOR nested_scalar_unique (Id N(5) NULL)
    CREATE CURSOR nested_scalar_extra (Id N(5) NULL, Amount N(5) NULL)
    CREATE CURSOR nested_composite_parent (Id N(5) NULL, Bucket N(5) NULL)
    CREATE CURSOR nested_composite_child (Id N(5) NULL, Bucket N(5) NULL, OutVal N(5) NULL)
    CREATE CURSOR nested_char_parent (Id N(5) NULL, Code C(5) NULL)
    CREATE CURSOR nested_char_child (Code C(5) NULL, OutVal N(5) NULL)
    CREATE CURSOR nested_currency_parent (Id I, Amount Y NULL)
    CREATE CURSOR nested_currency_child (Amount Y NULL, OutVal I)
    CREATE CURSOR nested_key_parent (Id I NULL, Code C(5) NULL, Amount Y NULL)
    CREATE CURSOR nested_key_child (Id I NULL, Code C(5) NULL, Amount Y NULL)
    CREATE CURSOR nested_temporal_parent (Id I NULL, Dte D, Stamp T, Active L NULL)
    CREATE CURSOR nested_temporal_child (Id I NULL, Dte D, Stamp T, Active L NULL)
    CREATE CURSOR nested_nullable_temporal_parent (Id I NULL, Dte D NULL, Stamp T NULL, Active L NULL, Extra L NULL)
    CREATE CURSOR nested_nullable_temporal_child (Id I NULL, Dte D NULL, Stamp T NULL, Active L NULL, Extra L NULL)
    CREATE CURSOR nested_binary_parent (Id I, DoubleKey B, FloatKey F(10,2))
    CREATE CURSOR nested_binary_child (DoubleKey B, FloatKey F(12,3), OutVal I)
    CREATE CURSOR nested_numeric_parent (Id I, NKey N(10,4), YKey Y)
    CREATE CURSOR nested_numeric_child (OutVal I, BKey B, FKey F(12,3))
    INSERT INTO nested_parent VALUES (1)
    INSERT INTO nested_parent VALUES (2)
    INSERT INTO nested_parent VALUES (3)
    INSERT INTO nested_parent VALUES (4)
    INSERT INTO nested_parent VALUES (NULL)
    INSERT INTO nested_parent_duplicates VALUES (2)
    INSERT INTO nested_parent_duplicates VALUES (2)
    INSERT INTO nested_parent_duplicates VALUES (4)
    INSERT INTO nested_parent_duplicates VALUES (NULL)
    INSERT INTO nested_group_parent VALUES (1, 2)
    INSERT INTO nested_group_parent VALUES (1, 4)
    INSERT INTO nested_group_parent VALUES (2, 2)
    INSERT INTO nested_child VALUES (2, "first")
    INSERT INTO nested_child VALUES (2, "duplicate")
    INSERT INTO nested_child VALUES (4, "four")
    INSERT INTO nested_child VALUES (NULL, "null")
    INSERT INTO nested_scalar_unique VALUES (2)
    INSERT INTO nested_scalar_unique VALUES (4)
    INSERT INTO nested_scalar_extra VALUES (2, 10)
    INSERT INTO nested_scalar_extra VALUES (4, 20)
    INSERT INTO nested_composite_parent VALUES (2, 1)
    INSERT INTO nested_composite_parent VALUES (2, 1)
    INSERT INTO nested_composite_parent VALUES (2, 2)
    INSERT INTO nested_composite_parent VALUES (4, 1)
    INSERT INTO nested_composite_parent VALUES (NULL, 1)
    INSERT INTO nested_composite_parent VALUES (4, NULL)
    INSERT INTO nested_composite_child VALUES (2, 1, 21)
    INSERT INTO nested_composite_child VALUES (2, 2, 22)
    INSERT INTO nested_composite_child VALUES (4, 1, 41)
    INSERT INTO nested_char_parent VALUES (1, "abc")
    INSERT INTO nested_char_parent VALUES (2, "ABC")
    INSERT INTO nested_char_parent VALUES (3, "abc")
    INSERT INTO nested_char_parent VALUES (4, "xyz")
    INSERT INTO nested_char_child VALUES ("abc", 11)
    INSERT INTO nested_char_child VALUES ("ABC", 12)
    INSERT INTO nested_currency_parent VALUES (1, 2.5)
    INSERT INTO nested_currency_parent VALUES (2, 2.5)
    INSERT INTO nested_currency_parent VALUES (3, 4.125)
    INSERT INTO nested_currency_parent VALUES (4, NULL)
    INSERT INTO nested_currency_child VALUES (2.5, 25)
    INSERT INTO nested_currency_child VALUES (4.125, 41)
    INSERT INTO nested_key_parent VALUES (1, "abc", 2.5)
    INSERT INTO nested_key_parent VALUES (1, "abc", 2.5)
    INSERT INTO nested_key_parent VALUES (1, "ABC", 2.5)
    INSERT INTO nested_key_parent VALUES (1, "abc", 4.125)
    INSERT INTO nested_key_parent VALUES (2, "abc", 2.5)
    INSERT INTO nested_key_parent VALUES (3, "abc", NULL)
    INSERT INTO nested_key_child VALUES (1, "abc", 2.5)
    INSERT INTO nested_key_child VALUES (1, "abc", 2.5)
    INSERT INTO nested_key_child VALUES (1, "ABC", 2.5)
    INSERT INTO nested_key_child VALUES (1, "abc", 4.125)
    InsertTemporalKeyRow("nested_temporal_parent", 1, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    InsertTemporalKeyRow("nested_temporal_parent", 1, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    InsertTemporalKeyRow("nested_temporal_parent", 1, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, FALSE)
    InsertTemporalKeyRow("nested_temporal_parent", 2, DateTime{2024, 1, 3}, DateTime{2024, 1, 3, 12, 34, 56}, FALSE)
    InsertTemporalKeyRow("nested_temporal_parent", 3, DateTime{2024, 1, 4}, DateTime{2024, 1, 4, 12, 34, 56}, TRUE)
    InsertTemporalKeyRow("nested_temporal_parent", 4, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, NULL)
    InsertTemporalKeyRow("nested_temporal_child", 1, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    InsertTemporalKeyRow("nested_temporal_child", 1, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    InsertTemporalKeyRow("nested_temporal_child", 1, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, FALSE)
    InsertTemporalKeyRow("nested_temporal_child", 2, DateTime{2024, 1, 3}, DateTime{2024, 1, 3, 12, 34, 56}, FALSE)
    InsertTemporalKeyRow("nested_nullable_temporal_parent", 1, DateTime{2024, 1, 2}, ;
        DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    FieldPut(5, TRUE)
    InsertTemporalKeyRow("nested_nullable_temporal_parent", 2, NULL, NULL, TRUE)
    FieldPut(5, NULL)
    InsertTemporalKeyRow("nested_nullable_temporal_child", 1, DateTime{2024, 1, 2}, ;
        DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    FieldPut(5, TRUE)
    InsertTemporalKeyRow("nested_nullable_temporal_child", 2, NULL, NULL, TRUE)
    FieldPut(5, NULL)
    INSERT INTO nested_binary_parent VALUES (1, 1.25, 1.25)
    INSERT INTO nested_binary_parent VALUES (2, 1.25, 1.25)
    INSERT INTO nested_binary_parent VALUES (3, -2.5, -2.5)
    INSERT INTO nested_binary_parent VALUES (4, 3.75, 3.75)
    INSERT INTO nested_binary_child VALUES (1.25, 1.25, 1)
    INSERT INTO nested_binary_child VALUES (1.25, 1.25, 2)
    INSERT INTO nested_binary_child VALUES (-2.5, -2.5, 3)
    INSERT INTO nested_binary_child VALUES (3.75, 3.75, 4)
    INSERT INTO nested_numeric_parent VALUES (1, 1.25, 4.5)
    INSERT INTO nested_numeric_parent VALUES (1, 1.25, 4.5)
    INSERT INTO nested_numeric_parent VALUES (2, 1.25, 4.5)
    INSERT INTO nested_numeric_child VALUES (1, 1.25, 4.5)
    INSERT INTO nested_numeric_child VALUES (2, 1.25, 4.5)

    LOCAL openAreas := XSharp.__FoxArray{} AS ARRAY
    LOCAL workAreaCountBeforeDerived := AUsed(openAreas) AS DWORD
    SELECT d.Id, d.Label FROM (SELECT c.Id, c.Label FROM nested_child c WHERE c.Id > 1) d ;
        WHERE d.Id >= 2 ORDER BY d.Id, d.Label
    VerifyTable(3, "Derived table fields should support outer filtering and ordering", TRUE, ;
        {{2, "duplicate"}, {2, "first"}, {4, "four"}})
    IF AUsed(openAreas) != workAreaCountBeforeDerived
        THROW Exception{"Derived table cursor should close after the outer SELECT completes"}
    ENDIF

    SELECT d.Id, COUNT(*) AS Quantity FROM (SELECT c.Id FROM nested_child c WHERE c.Id > 1) d ;
        GROUP BY d.Id ORDER BY d.Id
    VerifyTable(2, "Outer grouping should work over a derived table", TRUE, {{2, 2}, {4, 1}})
    IF AUsed(openAreas) != workAreaCountBeforeDerived
        THROW Exception{"Derived table cursor should close after grouped SELECT execution"}
    ENDIF

    LOCAL hashJoinBeforeDerived := SqlOptimizationCount("HashJoins") AS INT
    SELECT p.Id, d.Label FROM nested_parent p INNER JOIN ;
        (SELECT c.Id, c.Label FROM nested_child c WHERE c.Id > 1) d ON p.Id = d.Id ;
        ORDER BY p.Id, d.Label
    VerifyTable(3, "INNER JOIN should resolve fields from a derived right source", TRUE, ;
        {{2, "duplicate"}, {2, "first"}, {4, "four"}})
    Xunit.Assert.Equal(hashJoinBeforeDerived, SqlOptimizationCount("HashJoins"))
    IF AUsed(openAreas) != workAreaCountBeforeDerived
        THROW Exception{"Joined derived table cursor should close after execution"}
    ENDIF

    SELECT d.Id, p.Id FROM (SELECT c.Id FROM nested_child c WHERE c.Id > 1) d ;
        INNER JOIN nested_parent p ON d.Id = p.Id ORDER BY d.Id
    VerifyTable(3, "INNER JOIN should resolve a derived left source", TRUE, {{2, 2}, {2, 2}, {4, 4}})

    SELECT d.Id, p.Id FROM (SELECT c.Id FROM nested_child c WHERE c.Id > 1) d, nested_parent p ;
        WHERE d.Id = 2 AND p.Id = 2
    VerifyTable(2, "A comma source list should materialize a derived table and preserve duplicates", TRUE, ;
        {{2, 2}, {2, 2}})

    SELECT d.Id, p.Id FROM nested_parent p CROSS JOIN ;
        (SELECT c.Id FROM nested_child c WHERE c.Id > 1) d ;
        WHERE p.Id = 2 AND d.Id = 2
    VerifyTable(2, "CROSS JOIN should accept a derived right source", TRUE, {{2, 2}, {2, 2}})

    SELECT d.Id, p.Id FROM (SELECT c.Id FROM nested_child c WHERE c.Id = 2) d ;
        CROSS JOIN nested_parent p WHERE p.Id = 2
    VerifyTable(2, "CROSS JOIN should accept a derived left source", TRUE, {{2, 2}, {2, 2}})

    SELECT d.Id, p.Id FROM (SELECT c.Id FROM nested_child c WHERE c.Id > 1) d ;
        LEFT JOIN nested_empty p ON d.Id = p.Id ORDER BY d.Id
    VerifyTable(3, "LEFT JOIN should preserve derived left rows and NULL-extend unmatched physical rows", TRUE, ;
        {{2, NULL}, {2, NULL}, {4, NULL}})

    SELECT p.Id, d.Id FROM nested_parent p LEFT JOIN ;
        (SELECT c.Id FROM nested_empty c) d ON p.Id = d.Id ORDER BY p.Id
    VerifyTable(5, "LEFT JOIN should NULL-extend an empty derived right source (ORDER BY sorts NULL first per VFP 9)", TRUE, ;
        {{NULL, NULL}, {1, NULL}, {2, NULL}, {3, NULL}, {4, NULL}})

    SELECT p.Id, d.Id FROM nested_parent p, ;
        (SELECT c.Id FROM nested_child c WHERE c.Id > 1) d ;
        LEFT JOIN nested_empty e ON d.Id = e.Id ;
        WHERE p.Id = 2
    VerifyTable(3, "Mixed comma and LEFT JOIN sources should preserve written source order", TRUE, ;
        {{2, 2}, {2, 2}, {2, 4}})
    IF AUsed(openAreas) != workAreaCountBeforeDerived
        THROW Exception{"Derived sources in comma and outer-join queries should close after execution"}
    ENDIF

    SELECT p.Id FROM nested_parent p INNER JOIN (SELECT c.Id FROM nested_empty c) d ON p.Id = d.Id
    VerifyTable(0, "An empty derived source should produce no INNER JOIN matches", TRUE)
    IF AUsed(openAreas) != workAreaCountBeforeDerived
        THROW Exception{"Empty joined derived table cursor should close after execution"}
    ENDIF

    LOCAL twoDerivedHashBefore := SqlOptimizationCount("HashJoins") AS INT
    LOCAL twoDerivedExecutionsBefore := SqlOptimizationCount("DerivedTableExecutions") AS INT
    SELECT a.Id, b.Label FROM (SELECT c.Id FROM nested_child c WHERE c.Id > 1) a ;
        INNER JOIN (SELECT x.Id, x.Label FROM nested_child x WHERE x.Id > 1) b ON a.Id = b.Id ;
        ORDER BY a.Id, b.Label
    VerifyTable(5, "Two derived inputs should preserve duplicate INNER JOIN matches", TRUE, ;
        {{2, "duplicate"}, {2, "duplicate"}, {2, "first"}, {2, "first"}, {4, "four"}})
    Xunit.Assert.Equal(twoDerivedHashBefore, SqlOptimizationCount("HashJoins"))
    IF SqlOptimizationCount("DerivedTableExecutions") - twoDerivedExecutionsBefore != 2 .OR. ;
       AUsed(openAreas) != workAreaCountBeforeDerived
        THROW Exception{"Each derived source should materialize once and close after the joined SELECT"}
    ENDIF

    LOCAL chainDerivedExecutionsBefore := SqlOptimizationCount("DerivedTableExecutions") AS INT
    SELECT p.Id, a.Id, b.Label FROM nested_parent p ;
        INNER JOIN (SELECT c.Id FROM nested_child c WHERE c.Id > 1) a ON p.Id = a.Id ;
        INNER JOIN (SELECT x.Id, x.Label FROM nested_child x WHERE x.Id > 1) b ON a.Id = b.Id ;
        ORDER BY p.Id, b.Label
    VerifyTable(5, "Multiple derived sources should work in a three-source INNER JOIN chain", TRUE, ;
        {{2, 2, "duplicate"}, {2, 2, "duplicate"}, {2, 2, "first"}, {2, 2, "first"}, {4, 4, "four"}})
    IF SqlOptimizationCount("DerivedTableExecutions") - chainDerivedExecutionsBefore != 2 .OR. ;
       AUsed(openAreas) != workAreaCountBeforeDerived
        THROW Exception{"Derived sources in a longer join chain should execute once and close"}
    ENDIF

    LOCAL failedDerivedExecutionRejected := FALSE AS LOGIC
    LOCAL derivedFailureCallerArea := VoDbGetSelect() AS DWORD
    TRY
        SELECT d.Id FROM (SELECT c.Id FROM nested_child c) d ;
            WHERE d.Id = (SELECT c.Id FROM nested_child c WHERE c.Id = 2)
    CATCH ex AS Exception
        failedDerivedExecutionRejected := ex:Message:Contains("more than one record")
    END TRY
    IF !failedDerivedExecutionRejected .OR. AUsed(openAreas) != workAreaCountBeforeDerived .OR. ;
       VoDbGetSelect() != derivedFailureCallerArea
        THROW Exception{"Failing outer SELECT should close the derived cursor and restore workarea"}
    ENDIF

    LOCAL secondDerivedFailureRejected := FALSE AS LOGIC
    LOCAL secondDerivedFailureCallerArea := VoDbGetSelect() AS DWORD
    LOCAL secondDerivedExecutionsBefore := SqlOptimizationCount("DerivedTableExecutions") AS INT
    TRY
        SELECT a.Id FROM (SELECT c.Id FROM nested_child c) a ;
            INNER JOIN (SELECT x.Id FROM nested_child x WHERE x.Id = ;
                (SELECT y.Id FROM nested_child y WHERE y.Id = 2)) b ON a.Id = b.Id
    CATCH ex AS Exception
        secondDerivedFailureRejected := ex:Message:Contains("more than one record")
    END TRY
    IF !secondDerivedFailureRejected .OR. ;
       SqlOptimizationCount("DerivedTableExecutions") - secondDerivedExecutionsBefore != 2 .OR. ;
       AUsed(openAreas) != workAreaCountBeforeDerived .OR. VoDbGetSelect() != secondDerivedFailureCallerArea
        THROW Exception{"Failure while materializing a later derived source should clean prior cursors and restore workarea"}
    ENDIF

    LOCAL correlatedDerivedRejected := FALSE AS LOGIC
    TRY
        SELECT d.Id FROM (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id) d
    CATCH ex AS Exception
        correlatedDerivedRejected := ex:Message:Contains("cannot be correlated")
    END TRY
    IF !correlatedDerivedRejected .OR. AUsed(openAreas) != workAreaCountBeforeDerived
        THROW Exception{"Correlated derived tables should be rejected without leaking a workarea"}
    ENDIF

    LOCAL projectionScalarBefore := SqlOptimizationCount("ScalarExecutions") AS INT
    SELECT p.Id, (SELECT c.Id FROM nested_child c WHERE c.Label = "four") AS ScalarId ;
        FROM nested_parent p WHERE p.Id <= 2 ORDER BY p.Id
    VerifyTable(2, "Uncorrelated scalar projection should repeat its value for outer rows", TRUE, {{1, 4}, {2, 4}})
    IF SqlOptimizationCount("ScalarExecutions") - projectionScalarBefore != 1
        THROW Exception{"Uncorrelated projection subquery should execute once per outer SELECT"}
    ENDIF

    SELECT (SELECT c.Label FROM nested_child c WHERE c.Label = "four") AS LabelValue FROM nested_parent p WHERE p.Id = 1
    VerifyTable(1, "Character scalar projections should preserve their value", FALSE, {{"four"}})
    VAR scalarProjectionStruct := DbStruct()
    IF scalarProjectionStruct[1][2]:ToString():Trim():ToUpperInvariant() != "C"
        THROW Exception{"Character scalar projection should preserve the subquery field type"}
    ENDIF
    USE IN QUERY

    SELECT (SELECT c.Id FROM nested_empty c) AS MissingValue FROM nested_parent p WHERE p.Id = 1
    VerifyTable(1, "Empty scalar projection should produce NULL", FALSE, {{NULL}})
    VAR emptyScalarProjectionStruct := DbStruct()
    IF emptyScalarProjectionStruct[1][2]:ToString():Trim():ToUpperInvariant() != "N" .OR. ;
       ((LONG)emptyScalarProjectionStruct[1][6] & (LONG)DBFFieldFlags.Nullable) == 0
        THROW Exception{"Empty scalar projection should retain numeric type and allow NULL"}
    ENDIF
    USE IN QUERY

    SELECT p.Id + (SELECT c.Id FROM nested_child c WHERE c.Label = "four") AS Total ;
        FROM nested_parent p WHERE p.Id <= 2 ORDER BY p.Id
    VerifyTable(2, "Numeric scalar subqueries should work inside projection expressions", TRUE, {{5}, {6}})

    SELECT p.Label + (SELECT c.Label FROM nested_child c WHERE c.Label = "four") AS Joined ;
        FROM nested_child p WHERE p.Id = 2 ORDER BY p.Label
    VerifyTable(2, "Character scalar subqueries should work inside concatenation expressions", TRUE, ;
        {{"duplicate           four                "}, {"first               four                "}})

    SELECT COUNT(*) + (SELECT c.Id FROM nested_child c WHERE c.Label = "four") AS Total ;
        FROM nested_parent p
    VerifyTable(1, "Scalar projections should compose with outer aggregates", TRUE, {{9}})

    SELECT p.Id FROM nested_parent p WHERE p.Id = ANY (SELECT c.Id FROM nested_child c WHERE c.Id > 0)
    VerifyTable(2, "ANY should match a value occurring in the subquery set", TRUE, {{2}, {4}})
    SELECT p.Id FROM nested_parent p WHERE p.Id == SOME (SELECT c.Id FROM nested_child c WHERE c.Id > 0)
    VerifyTable(2, "SOME should be an alias for ANY", TRUE, {{2}, {4}})
    SELECT p.Id FROM nested_parent p WHERE p.Id < ALL (SELECT c.Id FROM nested_child c WHERE c.Id > 0)
    VerifyTable(1, "ALL should require the comparison to match every non-NULL set value", TRUE, {{1}})
    SELECT p.Id FROM nested_parent p WHERE p.Id >= ANY (SELECT c.Id FROM nested_child c WHERE c.Label = "four")
    VerifyTable(1, "ANY should support ordered comparisons", TRUE, {{4}})
    SELECT p.Id FROM nested_parent p WHERE p.Id > ANY (SELECT c.Id FROM nested_child c WHERE c.Id = 2)
    VerifyTable(2, "ANY should support greater-than comparisons", TRUE, {{3}, {4}})
    SELECT p.Id FROM nested_parent p WHERE p.Id <= ANY (SELECT c.Id FROM nested_child c WHERE c.Id = 2)
    VerifyTable(2, "ANY should support less-than-or-equal comparisons", TRUE, {{1}, {2}})
    SELECT p.Id FROM nested_parent p WHERE p.Id != ALL (SELECT c.Id FROM nested_child c WHERE c.Id = 2)
    VerifyTable(3, "ALL should support inequality comparisons", TRUE, {{1}, {3}, {4}})
    SELECT p.Id FROM nested_parent p WHERE p.Id = ANY (SELECT c.Id FROM nested_empty c)
    VerifyTable(0, "ANY over an empty set should be false", TRUE)
    SELECT p.Id FROM nested_parent p WHERE p.Id = ALL (SELECT c.Id FROM nested_empty c)
    VerifyTable(5, "ALL over an empty set should be true, including for a NULL left operand", TRUE, ;
        {{1}, {2}, {3}, {4}, {NULL}})
    SELECT p.Id FROM nested_parent p WHERE p.Id = ANY (SELECT c.Id FROM nested_child c WHERE c.Label = "null")
    VerifyTable(0, "ANY comparisons with only NULL values should be unknown", TRUE)
    SELECT p.Id FROM nested_parent p WHERE p.Id < ANY (SELECT c.Id FROM nested_child c WHERE c.Id = 4 OR c.Label = "null")
    VerifyTable(3, "ANY should propagate NULL only when no comparison is true", TRUE, {{1}, {2}, {3}})
    SELECT p.Id FROM nested_parent p WHERE p.Id < ALL (SELECT c.Id FROM nested_child c WHERE c.Id = 4 OR c.Label = "null")
    VerifyTable(0, "ALL should propagate NULL when no comparison is false", TRUE)
    LOCAL correlatedFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackCorrelatedPredicate") AS INT
    LOCAL disabledFallbacksBefore := SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") AS INT
    SELECT p.Id FROM nested_parent p WHERE p.Id < ANY (SELECT c.Id FROM nested_child c WHERE c.Id >= p.Id)
    IF optimizationsDisabled
        IF SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") <= disabledFallbacksBefore .OR. ;
           SqlOptimizationCount("AccessPlanFallbackCorrelatedPredicate") != correlatedFallbacksBefore
            THROW Exception{"Correlated predicate should use the disabled-optimization fallback"}
        ENDIF
    ELSE
        IF SqlOptimizationCount("AccessPlanFallbackCorrelatedPredicate") <= correlatedFallbacksBefore .OR. ;
           SqlOptimizationCount("AccessPlanFallbackOptimizationsDisabled") != disabledFallbacksBefore
            THROW Exception{"Correlated predicate should be classified as a safe fallback"}
        ENDIF
    ENDIF
    VerifyTable(3, "Correlated ANY should evaluate its set for each outer row", TRUE, {{1}, {2}, {3}})
    SELECT p.Id FROM nested_parent p WHERE EXISTS ( ;
        SELECT c.Id FROM nested_child c WHERE (c.Id + 0) = p.Id)
    VerifyTable(2, "Correlation through nested arithmetic should be detected", ;
        TRUE, {{2}, {4}})
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = ANY (SELECT c.Id FROM nested_child c WHERE c.Label = "null"))
    VerifyTable(0, "NOT should preserve UNKNOWN from a quantified comparison", TRUE)
    SELECT p.Id FROM nested_parent p WHERE p.Id = 1 OR p.Id = ANY (SELECT c.Id FROM nested_child c WHERE c.Id = 4)
    VerifyTable(2, "Quantified comparisons should compose with OR", TRUE, {{1}, {4}})
    SELECT p.Id FROM nested_parent p WHERE p.Id = ANY (SELECT c.Id FROM nested_child c WHERE c.Id > 0) AND EXISTS (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id)
    VerifyTable(2, "Quantified predicates should compose with correlated EXISTS", TRUE, {{2}, {4}})

    LOCAL scalarBefore := SqlOptimizationCount("ScalarExecutions") AS INT
    SELECT p.Id FROM nested_parent p WHERE p.Id = (SELECT c.Id FROM nested_child c WHERE c.Label = "four")
    VerifyTable(1, "Scalar comparison should match the single value", TRUE, {{4}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != 1
        THROW Exception{"Uncorrelated scalar subquery should execute once"}
    ENDIF
    SELECT p.Id FROM nested_parent p WHERE p.Id < (SELECT c.Id FROM nested_child c WHERE c.Label = "four")
    VerifyTable(3, "Scalar less-than comparison should match", TRUE, {{1}, {2}, {3}})
    SELECT p.Id FROM nested_parent p WHERE p.Id <= (SELECT c.Id FROM nested_child c WHERE c.Label = "four")
    VerifyTable(4, "Scalar less-than-or-equal comparison should match", TRUE, {{1}, {2}, {3}, {4}})
    SELECT p.Id FROM nested_parent p WHERE p.Id > (SELECT c.Id FROM nested_child c WHERE c.Label = "four")
    VerifyTable(0, "Scalar greater-than comparison should match", TRUE)
    SELECT p.Id FROM nested_parent p WHERE p.Id >= (SELECT c.Id FROM nested_child c WHERE c.Label = "four")
    VerifyTable(1, "Scalar greater-than-or-equal comparison should match", TRUE, {{4}})
    SELECT p.Id FROM nested_parent p WHERE p.Id == (SELECT c.Id FROM nested_child c WHERE c.Label = "four")
    VerifyTable(1, "Scalar exact equality should match", TRUE, {{4}})
    SELECT p.Id FROM nested_parent p WHERE p.Id != (SELECT c.Id FROM nested_child c WHERE c.Label = "four")
    VerifyTable(3, "Scalar inequality should exclude NULL", TRUE, {{1}, {2}, {3}})
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = (SELECT c.Id FROM nested_child c WHERE c.Label = "four"))
    VerifyTable(3, "Negated scalar equality should exclude NULL", TRUE, {{1}, {2}, {3}})
    SELECT p.Id FROM nested_parent p WHERE p.Id = (SELECT c.Id FROM nested_empty c)
    VerifyTable(0, "Empty scalar subquery should compare as NULL", TRUE)
    SELECT p.Id FROM nested_parent p WHERE p.Id != (SELECT c.Id FROM nested_empty c)
    VerifyTable(0, "Empty scalar inequality should compare as NULL", TRUE)
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = (SELECT c.Id FROM nested_empty c))
    VerifyTable(0, "Negated NULL scalar comparison should not match", TRUE)
    SELECT p.Id FROM nested_parent p WHERE p.Id = (SELECT c.Id FROM nested_child c WHERE c.Label = "null")
    VerifyTable(0, "NULL scalar value should not match", TRUE)
    SELECT p.Id FROM nested_parent p WHERE p.Id = (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id AND c.Label = "four")
    VerifyTable(1, "Correlated scalar subquery should use the current outer row", TRUE, {{4}})
    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    SELECT p.Id FROM nested_parent p WHERE p.Id = (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id AND c.Label = "four") AND p.Id <= (SELECT c.Id FROM nested_child c WHERE c.Label = "four")
    VerifyTable(1, "Mixed scalar subqueries should retain correlation", TRUE, {{4}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 6, 1)
        THROW Exception{"Uncorrelated scalar subqueries should execute once and correlated scalar should precompute in a single pass"}
    ENDIF
    SELECT p.Id FROM nested_parent p WHERE p.Id < (SELECT COUNT(*) FROM nested_child)
    VerifyTable(3, "Scalar subquery should allow aggregate values", TRUE, {{1}, {2}, {3}})
    SELECT p.Id FROM nested_parent p WHERE (p.Id = (SELECT c.Id FROM nested_child c WHERE c.Label = "four") OR p.Id = 1) AND EXISTS (SELECT Id FROM nested_child)
    VerifyTable(2, "Scalar comparisons should preserve logical precedence", TRUE, {{1}, {4}})
    SELECT p.Id FROM nested_parent p WHERE p.Id = (SELECT c.Id FROM nested_child c WHERE c.Id IN (SELECT e.Id FROM nested_empty e))
    VerifyTable(0, "Scalar subqueries should support nested IN", TRUE)
    SELECT c.Id FROM nested_child c WHERE c.Label = (SELECT p.Label FROM nested_child p WHERE p.Label = "four")
    VerifyTable(1, "Scalar comparisons should preserve character values", TRUE, {{4}})
    SELECT nested_parent
    LOCAL scalarCallerArea := VoDbGetSelect() AS DWORD
    LOCAL scalarRowsRejected := FALSE AS LOGIC
    TRY
        SELECT p.Id FROM nested_parent p WHERE p.Id = (SELECT c.Id FROM nested_child c WHERE c.Id = 2)
    CATCH ex AS Exception
        scalarRowsRejected := ex:Message:Contains("more than one record")
    END TRY
    IF !scalarRowsRejected .OR. VoDbGetSelect() != scalarCallerArea .OR. Used("QUERY")
        THROW Exception{"Scalar subquery should reject duplicate rows and restore workarea and result state"}
    ENDIF
    LOCAL scalarColumnsRejected := FALSE AS LOGIC
    TRY
        SELECT p.Id FROM nested_parent p WHERE p.Id = (SELECT c.Id, c.Label FROM nested_child c WHERE c.Id = 4)
    CATCH ex AS Exception
        scalarColumnsRejected := ex:Message:Contains("one column")
    END TRY
    IF !scalarColumnsRejected
        THROW Exception{"Scalar subquery should reject multiple columns"}
    ENDIF
    LOCAL projectionRowsRejected := FALSE AS LOGIC
    TRY
        SELECT p.Id, (SELECT c.Id FROM nested_child c WHERE c.Id = 2) AS ChildId ;
            FROM nested_parent p
    CATCH ex AS Exception
        projectionRowsRejected := ex:Message:Contains("more than one record")
    END TRY
    IF !projectionRowsRejected
        THROW Exception{"Scalar projection should reject multiple result rows"}
    ENDIF
    LOCAL quantifiedColumnsRejected := FALSE AS LOGIC
    TRY
        SELECT p.Id FROM nested_parent p WHERE p.Id >= ANY (SELECT c.Id, c.Label FROM nested_child c)
    CATCH ex AS Exception
        quantifiedColumnsRejected := ex:Message:Contains("one column")
    END TRY
    IF !quantifiedColumnsRejected
        THROW Exception{"Quantified subqueries should reject multiple columns"}
    ENDIF
    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    LOCAL scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans") AS INT
    SELECT p.Id, (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id AND c.Label != "duplicate") AS ChildId ;
        FROM nested_parent p
    VerifyTable(5, "Correlated scalar projection should evaluate once per outer row", TRUE, ;
        {{1, NULL}, {2, 2}, {3, NULL}, {4, 4}, {NULL, NULL}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 5, 0) .OR. ;
       SqlOptimizationCount("CorrelatedScalarPlans") - scalarPlansBefore != IIF(optimizationsDisabled, 0, 1)
        THROW Exception{"Correlated scalar projection should precompute in a single pass when optimizations are enabled"}
    ENDIF

    LOCAL scalarCachePlansBefore := SqlOptimizationCount("CorrelatedScalarCachePlans") AS INT
    LOCAL scalarCacheHitsBefore := SqlOptimizationCount("CorrelatedScalarCacheHits") AS INT
    scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    SELECT p.Id, (SELECT c.Id FROM nested_scalar_unique c WHERE c.Id = p.Id) AS ChildId ;
        FROM nested_parent_duplicates p
    VerifyTable(4, "Correlated scalar projection should reuse repeated keys and preserve NULL results", TRUE, ;
        {{2, 2}, {2, 2}, {4, 4}, {NULL, NULL}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 4, 0) .OR. ;
       SqlOptimizationCount("CorrelatedScalarPlans") - scalarPlansBefore != IIF(optimizationsDisabled, 0, 1)
        THROW Exception{"Single-pass correlated scalar projection should avoid per-key subquery executions"}
    ENDIF

    scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    SELECT p.Id, (SELECT c.OutVal FROM nested_char_child c WHERE c.Code = p.Code) AS ChildVal ;
        FROM nested_char_parent p
    VerifyTable(4, "Character scalar keys should preserve case-sensitive VFP equality and reuse identical keys", TRUE, ;
        {{1, 11}, {2, 12}, {3, 11}, {4, NULL}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 4, 0) .OR. ;
       SqlOptimizationCount("CorrelatedScalarPlans") - scalarPlansBefore != IIF(optimizationsDisabled, 0, 1)
        THROW Exception{"Character scalar precomputation should preserve exact case-sensitive keys without per-key executions"}
    ENDIF

    scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    SELECT p.Id, (SELECT c.OutVal FROM nested_currency_child c WHERE c.Amount = p.Amount) AS ChildVal ;
        FROM nested_currency_parent p
    VerifyTable(4, "Currency scalar keys should match exact values, reuse duplicates, and propagate NULL", TRUE, ;
        {{1, 25}, {2, 25}, {3, 41}, {4, NULL}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 4, 0) .OR. ;
       SqlOptimizationCount("CorrelatedScalarPlans") - scalarPlansBefore != IIF(optimizationsDisabled, 0, 1)
        THROW Exception{"Currency scalar precomputation should avoid per-key executions when enabled"}
    ENDIF

    scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    SELECT p.Id, p.Bucket, ;
        (SELECT c.OutVal FROM nested_composite_child c ;
            WHERE c.Id = p.Id AND c.Bucket = p.Bucket) AS OutVal ;
        FROM nested_composite_parent p
    VerifyTable(6, "Composite scalar keys should distinguish partial matches and propagate NULL components", TRUE, ;
        {{2, 1, 21}, {2, 1, 21}, {2, 2, 22}, {4, 1, 41}, {NULL, 1, NULL}, {4, NULL, NULL}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 6, 0) .OR. ;
       SqlOptimizationCount("CorrelatedScalarPlans") - scalarPlansBefore != IIF(optimizationsDisabled, 0, 1)
        THROW Exception{"Composite scalar precomputation should use complete non-NULL tuples without per-key executions"}
    ENDIF

    scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    SELECT p.Id, (SELECT COUNT(*) FROM nested_key_child c ;
        WHERE c.Id = p.Id AND c.Code = p.Code AND c.Amount = p.Amount) AS Matches ;
        FROM nested_key_parent p
    VerifyTable(6, "Composite character and currency scalar keys should precompute as one tuple", TRUE, ;
        {{1, 2}, {1, 2}, {1, 1}, {1, 1}, {2, 0}, {3, 0}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 6, 0) .OR. ;
       SqlOptimizationCount("CorrelatedScalarPlans") - scalarPlansBefore != IIF(optimizationsDisabled, 0, 1)
        THROW Exception{"Mixed character/currency scalar tuples should precompute in a single pass when enabled"}
    ENDIF

    scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    SELECT p.Id, (SELECT COUNT(*) FROM nested_temporal_child c ;
        WHERE c.Id = p.Id AND c.Dte = p.Dte AND c.Stamp = p.Stamp AND c.Active = p.Active) AS Matches ;
        FROM nested_temporal_parent p
    VerifyTable(6, "Date, datetime, and logical scalar keys should precompute as a composite tuple", TRUE, ;
        {{1, 2}, {1, 2}, {1, 1}, {2, 1}, {3, 0}, {4, 0}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 6, 0) .OR. ;
       SqlOptimizationCount("CorrelatedScalarPlans") - scalarPlansBefore != IIF(optimizationsDisabled, 0, 1)
        THROW Exception{"Date/datetime/logical composite scalar keys should precompute in a single pass"}
    ENDIF

    scalarCachePlansBefore := SqlOptimizationCount("CorrelatedScalarCachePlans")
    scalarCacheHitsBefore := SqlOptimizationCount("CorrelatedScalarCacheHits")
    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    SELECT p.Id, (SELECT c.Id FROM nested_scalar_unique c ;
        INNER JOIN nested_scalar_extra x ON c.Id = x.Id WHERE c.Id = p.Id) AS CalcVal ;
        FROM nested_parent_duplicates p
    VerifyTable(4, "Joined correlated scalar projections should be memoized", TRUE, ;
        {{2, 2}, {2, 2}, {4, 4}, {NULL, NULL}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 4, 2) .OR. ;
       SqlOptimizationCount("CorrelatedScalarCachePlans") - scalarCachePlansBefore != IIF(optimizationsDisabled, 0, 1) .OR. ;
       SqlOptimizationCount("CorrelatedScalarCacheHits") - scalarCacheHitsBefore != IIF(optimizationsDisabled, 0, 1)
        THROW Exception{"Joined scalar memoization should reduce repeated-key executions only when enabled"}
    ENDIF

    scalarCachePlansBefore := SqlOptimizationCount("CorrelatedScalarCachePlans")
    scalarCacheHitsBefore := SqlOptimizationCount("CorrelatedScalarCacheHits")
    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    SELECT p.Id, (SELECT d.Id + 1 FROM (SELECT c.Id FROM nested_scalar_unique c) d ;
        WHERE d.Id = p.Id) AS DerVal FROM nested_parent_duplicates p
    VerifyTable(4, "Derived correlated scalar projections should infer computed schema and cache results", TRUE, ;
        {{2, 3}, {2, 3}, {4, 5}, {NULL, NULL}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 4, 2) .OR. ;
       SqlOptimizationCount("CorrelatedScalarCachePlans") - scalarCachePlansBefore != IIF(optimizationsDisabled, 0, 1) .OR. ;
       SqlOptimizationCount("CorrelatedScalarCacheHits") - scalarCacheHitsBefore != IIF(optimizationsDisabled, 0, 1)
        THROW Exception{"Derived scalar memoization should reduce repeated-key executions only when enabled"}
    ENDIF

    scalarCachePlansBefore := SqlOptimizationCount("CorrelatedScalarCachePlans")
    SELECT p.Id, (SELECT c.Id FROM nested_scalar_unique c WHERE c.Id = nested_parent_duplicates.Id OR nested_parent_duplicates.Id = 999) AS ChildId ;
        FROM nested_parent_duplicates p
    IF SqlOptimizationCount("CorrelatedScalarCachePlans") != scalarCachePlansBefore
        THROW Exception{"OR-correlated scalar subqueries should remain on the safe uncached path"}
    ENDIF

    LOCAL correlatedProjectionRowsRejected := FALSE AS LOGIC
    TRY
        SELECT p.Id, (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id) AS ChildId ;
            FROM nested_parent p
    CATCH ex AS Exception
        correlatedProjectionRowsRejected := ex:Message:Contains("more than one record")
    END TRY
    IF !correlatedProjectionRowsRejected
        THROW Exception{"Correlated scalar projection should reject multiple matching rows"}
    ENDIF

    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
    SELECT p.Id, COUNT(*) AS ParentCount, ;
        (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id AND c.Label != "duplicate") AS ChildId ;
        FROM nested_group_parent p GROUP BY p.Id ORDER BY p.Id
    VerifyTable(2, "Grouped correlated scalar projection should evaluate for each group", TRUE, ;
        {{2, 2, 2}, {4, 1, 4}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 2, 0) .OR. ;
       SqlOptimizationCount("CorrelatedScalarPlans") - scalarPlansBefore != IIF(optimizationsDisabled, 0, 1)
        THROW Exception{"Grouped correlated scalar projection should precompute in a single pass when enabled"}
    ENDIF

    scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    SELECT p.Id, p.Bucket, COUNT(*) AS ParentCount, ;
        (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id AND c.Label != "duplicate") AS ChildId ;
        FROM nested_group_parent p GROUP BY p.Id, p.Bucket ORDER BY p.Id, p.Bucket
    VerifyTable(3, "Grouped scalar projection should reuse a key across distinct groups", TRUE, ;
        {{2, 1, 1, 2}, {2, 2, 1, 2}, {4, 1, 1, 4}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 3, 0) .OR. ;
       SqlOptimizationCount("CorrelatedScalarPlans") - scalarPlansBefore != IIF(optimizationsDisabled, 0, 1)
        THROW Exception{"Grouped scalar precomputation should avoid per-group executions when enabled"}
    ENDIF

    LOCAL ungroupedProjectionCorrelationRejected := FALSE AS LOGIC
    TRY
        SELECT p.Bucket, (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id) AS ChildId ;
            FROM nested_group_parent p GROUP BY p.Bucket
    CATCH ex AS Exception
        ungroupedProjectionCorrelationRejected := ex:Message:Contains("GROUP BY")
    END TRY
    IF !ungroupedProjectionCorrelationRejected
        THROW Exception{"Grouped correlated projection should reject outer references that are not group keys"}
    ENDIF
    SELECT p.Id FROM nested_parent p WHERE EXISTS (SELECT c.Id FROM nested_child c WHERE c.Id = (SELECT e.Id FROM nested_empty e WHERE e.Id = p.Id))
    VerifyTable(0, "Grandparent-correlated scalar subquery against empty table should match zero rows", TRUE)
    // Reference: VFP 9 keeps UNKNOWN through NOT, AND and OR.
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = 1 OR p.Id = (SELECT Id FROM nested_empty))
    VerifyTable(0, "NOT (true OR unknown) and NOT (false OR unknown) should not match", TRUE)
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = 1 AND p.Id = (SELECT Id FROM nested_empty))
    VerifyTable(3, "NOT (false AND unknown) should match", TRUE, {{2}, {3}, {4}})
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = (SELECT Id FROM nested_empty) AND p.Id = 1)
    VerifyTable(3, "Unknown AND false should be false in either operand order", TRUE, {{2}, {3}, {4}})
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = (SELECT Id FROM nested_empty) OR p.Id IN (SELECT Id FROM nested_child))
    VerifyTable(0, "Unknown OR IN containing NULL should not match under NOT", TRUE)
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = (SELECT Id FROM nested_empty) AND p.Id IN (SELECT Id FROM nested_child))
    VerifyTable(0, "Unknown AND IN containing NULL should not match under NOT", TRUE)
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = (SELECT Id FROM nested_empty) AND p.Id NOT IN (SELECT Id FROM nested_child))
    VerifyTable(2, "Unknown AND NOT IN should distinguish matches from unknown", TRUE, {{2}, {4}})
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = (SELECT Id FROM nested_empty) AND p.Id NOT IN (2, NULL))
    VerifyTable(1, "NOT IN list should distinguish matches from unknown", TRUE, {{2}})
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = (SELECT Id FROM nested_empty) AND EXISTS (SELECT Id FROM nested_empty))
    VerifyTable(5, "Unknown AND false EXISTS should be false", TRUE)
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = (SELECT c.Id FROM nested_child c WHERE c.Label = "four") AND p.Id NOT IN (2, NULL))
    VerifyTable(3, "NOT IN with NULL should preserve unknown in a compound predicate", TRUE, {{1}, {2}, {3}})
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = (SELECT c.Id FROM nested_child c WHERE c.Label = "four") AND p.Id IN (SELECT Id FROM nested_empty))
    VerifyTable(5, "IN an empty set should be false even for NULL outer values", TRUE)
    SELECT p.Id FROM nested_parent p WHERE NOT (p.Id = (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id AND c.Label = "four") OR EXISTS (SELECT Id FROM nested_empty))
    VerifyTable(0, "Correlated scalar NULL results should remain unknown under NOT", TRUE)

    SELECT p.Id FROM nested_parent p WHERE EXISTS (SELECT c.Id, c.Label FROM nested_child c WHERE c.Id = p.Id)
    VerifyTable(2, "Correlated EXISTS should find matching outer rows", TRUE, {{2}, {4}})
    SELECT p.Id FROM nested_parent p WHERE NOT EXISTS (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id)
    VerifyTable(3, "Correlated NOT EXISTS should include unmatched and NULL outer rows", TRUE, {{1}, {3}, {NULL}})
    SELECT Id FROM nested_parent WHERE EXISTS (SELECT Id FROM nested_empty)
    VerifyTable(0, "EXISTS with an empty result should be false", TRUE)
    SELECT Id FROM nested_parent WHERE NOT EXISTS (SELECT Id FROM nested_empty)
    VerifyTable(5, "NOT EXISTS with an empty result should be true", TRUE)
    SELECT p.Id FROM nested_parent p WHERE p.Id > 1 AND EXISTS (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id)
    VerifyTable(2, "EXISTS should work within a logical expression", TRUE, {{2}, {4}})
    SELECT p.Id FROM nested_parent p WHERE EXISTS (SELECT c.Id FROM nested_child c WHERE c.Id > p.Id)
    VerifyTable(3, "Correlated EXISTS should support inequalities", TRUE, {{1}, {2}, {3}})
    SELECT p.Id FROM nested_parent p WHERE EXISTS (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id AND EXISTS (SELECT e.Id FROM nested_empty e))
    VerifyTable(0, "Nested EXISTS should respect an empty inner result", TRUE)
    LOCAL existsAggregateRejected := FALSE AS LOGIC
    TRY
        SELECT Id FROM nested_parent WHERE EXISTS (SELECT COUNT(*) FROM nested_empty)
    CATCH AS Exception
        existsAggregateRejected := TRUE
    END TRY
    IF !existsAggregateRejected
        THROW Exception{"VFP rejects aggregate SELECT lists in EXISTS subqueries"}
    ENDIF
    SELECT Id FROM nested_parent WHERE EXISTS (SELECT c.Id FROM nested_child c GROUP BY c.Id)
    VerifyTable(5, "EXISTS should see grouped subquery results", TRUE)
    SELECT p.Id FROM nested_parent p WHERE EXISTS (SELECT p.Id FROM nested_child p WHERE p.Id = 2)
    VerifyTable(5, "An inner alias should shadow the outer alias", TRUE)
    LOCAL existsBefore := SqlOptimizationCount("ExistsExecutions") AS INT
    LOCAL existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans") AS INT
    SELECT p.Id FROM nested_parent p WHERE EXISTS (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id) AND EXISTS (SELECT Id FROM nested_child)
    VerifyTable(2, "Mixed correlated and uncorrelated EXISTS predicates should match", TRUE, {{2}, {4}})
    VerifySqlOptimization("CorrelatedExistsPlans", existsPlansBefore)
    IF SqlOptimizationCount("ExistsExecutions") - existsBefore != IIF(optimizationsDisabled, 6, 1)
        THROW Exception{"Uncorrelated EXISTS should execute once and correlated EXISTS should decorrelate when optimized"}
    ENDIF

    SELECT p.Id FROM nested_parent p WHERE p.Id IN (SELECT c.Id FROM nested_child c) AND NOT EXISTS (SELECT e.Id FROM nested_empty e)
    VerifyTable(2, "Mixed IN and EXISTS predicates should match", TRUE, {{2}, {4}})
    SELECT Id FROM nested_parent WHERE EXISTS (SELECT Id FROM nested_repeat)
    VerifyTable(0, "Empty EXISTS should be false before insertion", TRUE)
    SELECT p.Id FROM nested_parent p WHERE p.Id = (SELECT Id FROM nested_repeat)
    VerifyTable(0, "Empty scalar subquery should not match before insertion", TRUE)
    INSERT INTO nested_repeat VALUES (4)
    SELECT Id FROM nested_parent WHERE EXISTS (SELECT Id FROM nested_repeat)
    VerifyTable(5, "EXISTS should be reevaluated after data changes", TRUE)
    SELECT p.Id FROM nested_parent p WHERE p.Id = (SELECT Id FROM nested_repeat)
    VerifyTable(1, "Scalar subquery should be reevaluated after data changes", TRUE, {{4}})

    SELECT p.Id FROM nested_parent p WHERE EXISTS (SELECT c.Id FROM nested_child c WHERE EXISTS (SELECT e.Id FROM nested_empty e WHERE e.Id = p.Id))
    VerifyTable(0, "Grandparent-correlated EXISTS against empty table should match zero rows", TRUE)

    SELECT nested_parent
    LOCAL callerArea := VoDbGetSelect() AS DWORD
    LOCAL failureRejected := FALSE AS LOGIC
    TRY
        SELECT p.Id FROM nested_parent p WHERE EXISTS (SELECT c.Id FROM nested_child c WHERE c.Id IN (SELECT Id, Label FROM nested_child))
    CATCH AS Exception
        failureRejected := TRUE
    END TRY
    IF !failureRejected .OR. VoDbGetSelect() != callerArea .OR. Used("QUERY")
        THROW Exception{"Failed inner SELECT should restore the workarea and close its result"}
    ENDIF

    SELECT p.Id FROM nested_parent p WHERE EXISTS (SELECT c.Id FROM nested_child c WHERE EXISTS (SELECT e.Id FROM nested_parent e WHERE e.Id = c.Id))
    VerifyTable(5, "Innermost correlation should resolve the immediate parent", TRUE)

    SELECT Id FROM nested_parent WHERE Id IN (SELECT Id FROM nested_child)
    VerifyTable(2, "IN subquery should return matching outer values once", TRUE, {{2}, {4}})

    SELECT Id FROM nested_parent WHERE Id IN (SELECT Id FROM nested_child WHERE Id = 2)
    VerifyTable(1, "IN subquery should execute its own WHERE clause", TRUE, {{2}})

    SELECT Id FROM nested_parent WHERE Id IN (2, 4)
    VerifyTable(2, "Literal IN lists should remain executable", TRUE, {{2}, {4}})

    SELECT Id FROM nested_parent WHERE NOT (Id IN (2, 4))
    VerifyTable(2, "NOT around a literal IN list should preserve unknown for NULL outer values", TRUE, {{1}, {3}})

    SELECT Id FROM nested_parent WHERE NOT (NOT (Id IN (2, 4)))
    VerifyTable(2, "Nested NOT around a literal IN list should preserve membership semantics", TRUE, {{2}, {4}})

    SELECT Id FROM nested_parent WHERE NOT (Id IN (2, NULL))
    VerifyTable(0, "NOT around a literal IN list containing NULL should preserve UNKNOWN", TRUE)

    SELECT Id FROM nested_parent WHERE Id IN (SELECT Id FROM nested_child WHERE Id = 2 UNION SELECT Id FROM nested_child WHERE Id = 4)
    VerifyTable(2, "IN subquery should support a UNION result", TRUE, {{2}, {4}})

    SELECT Id FROM nested_parent WHERE Id NOT IN (SELECT Id FROM nested_child WHERE Id > 0)
    VerifyTable(2, "NOT IN should exclude matching values and NULL outer values", TRUE, {{1}, {3}})

    SELECT Id FROM nested_parent WHERE NOT (Id IN (SELECT Id FROM nested_child WHERE Id > 0))
    VerifyTable(2, "NOT around an IN subquery should match direct NOT IN semantics", TRUE, {{1}, {3}})

    SELECT Id FROM nested_parent WHERE Id NOT IN (SELECT Id FROM nested_child)
    VerifyTable(0, "NOT IN should match no rows when the subquery contains NULL", TRUE)

    SELECT Id FROM nested_parent WHERE NOT (Id IN (SELECT Id FROM nested_child))
    VerifyTable(0, "NOT around an IN subquery containing NULL should preserve UNKNOWN", TRUE)

    SELECT Id FROM nested_parent WHERE Id IN (SELECT Id FROM nested_empty)
    VerifyTable(0, "IN an empty subquery should match no rows", TRUE)

    SELECT Id FROM nested_parent WHERE Id NOT IN (SELECT Id FROM nested_empty)
    VerifyTable(5, "NOT IN an empty subquery should match every outer row", TRUE)

    SELECT Id FROM nested_parent WHERE NOT (Id IN (SELECT Id FROM nested_empty))
    VerifyTable(5, "NOT around an IN empty subquery should match every row", TRUE)

    LOCAL invalidArityRejected := FALSE AS LOGIC
    TRY
        SELECT Id FROM nested_parent WHERE Id IN (SELECT Id, Label FROM nested_child)
    CATCH ex AS Exception
        invalidArityRejected := ex:Message:Contains("exactly one column")
    END TRY
    IF !invalidArityRejected
        THROW Exception{"IN subquery should reject a result with multiple columns"}
    ENDIF

    LOCAL correlatedPlansBefore := SqlOptimizationCount("CorrelatedInPlans") AS INT
    SELECT p.Id FROM nested_parent p WHERE p.Id IN (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id)
    VerifySqlOptimization("CorrelatedInPlans", correlatedPlansBefore)
    VerifyTable(2, "Correlated IN subqueries should evaluate against the current outer row", TRUE, {{2}, {4}})

    SELECT p.Id FROM nested_parent p WHERE p.Id IN (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id AND c.Label = "four")
    VerifyTable(1, "Correlated IN should retain inner-only filters", TRUE, {{4}})

    correlatedPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
    SELECT p.Id FROM nested_parent p WHERE p.Id NOT IN (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id)
    VerifySqlOptimization("CorrelatedInPlans", correlatedPlansBefore)
    VerifyTable(3, "Correlated NOT IN should complement per-row matches, including NULL outer values", TRUE, {{1}, {3}, {NULL}})

    SELECT p.Id FROM nested_parent_duplicates p WHERE p.Id IN (SELECT c.Id FROM nested_child c WHERE c.Id = p.Id)
    VerifyTable(3, "Correlated IN should preserve outer duplicates without multiplying inner duplicates", TRUE, {{2}, {2}, {4}})

    correlatedPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
    SELECT p.Id FROM nested_key_parent p WHERE p.Id IN (SELECT c.Id FROM nested_key_child c ;
        WHERE c.Id = p.Id AND c.Code = p.Code AND c.Amount = p.Amount) ORDER BY p.Id
    VerifySqlOptimization("CorrelatedInPlans", correlatedPlansBefore)
    VerifyTable(4, "Composite correlated IN should match complete numeric, character, and currency keys", TRUE, ;
        {{1}, {1}, {1}, {1}})

    correlatedPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
    SELECT p.Id FROM nested_temporal_parent p WHERE p.Id IN (SELECT c.Id FROM nested_temporal_child c ;
        WHERE c.Id = p.Id AND c.Dte = p.Dte AND c.Stamp = p.Stamp AND c.Active = p.Active)
    VerifySqlOptimization("CorrelatedInPlans", correlatedPlansBefore)
    VerifyTable(4, "Composite correlated IN should support date, datetime, and logical keys", TRUE, ;
        {{1}, {1}, {1}, {2}})

    correlatedPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
    SELECT p.Id FROM nested_nullable_temporal_parent p WHERE p.Id IN ;
        (SELECT c.Id FROM nested_nullable_temporal_child c WHERE c.Id = p.Id AND ;
            c.Dte = p.Dte AND c.Stamp = p.Stamp AND c.Active = p.Active AND c.Extra = p.Extra)
    VerifySqlOptimization("CorrelatedInPlans", correlatedPlansBefore)
    VerifyTable(1, "Nullable date/time correlation should preserve NULL comparison semantics", TRUE, {{1}})

    SELECT d.Id, d.Dte, d.Stamp, d.Active, d.Extra FROM ;
        (SELECT n.Id, n.Dte, n.Stamp, n.Active, n.Extra FROM nested_nullable_temporal_parent n) d ;
        ORDER BY d.Id INTO CURSOR NullableDateProjection
    VerifyTable(2, "Derived table materialization should preserve nullable date/time values", FALSE)
    GO TOP
    IF IsNull(FieldGet(2)) .OR. IsNull(FieldGet(3))
        THROW Exception{"Non-NULL date/time values became NULL in derived table materialization"}
    ENDIF
    SKIP
    IF !IsNull(FieldGet(2)) .OR. !IsNull(FieldGet(3))
        THROW Exception{"NULL date/time values were not preserved in derived table materialization"}
    ENDIF
    USE IN NullableDateProjection

    correlatedPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
    SELECT p.Id FROM nested_binary_parent p WHERE p.Id IN ;
        (SELECT c.OutVal FROM nested_binary_child c WHERE c.OutVal = p.Id AND ;
            c.DoubleKey = p.DoubleKey AND c.FloatKey = p.FloatKey)
    VerifySqlOptimization("CorrelatedInPlans", correlatedPlansBefore)
    VerifyTable(4, "Correlated IN should support Double and differently sized Float keys", TRUE, {{1}, {2}, {3}, {4}})

    scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
    scalarBefore := SqlOptimizationCount("ScalarExecutions")
    SELECT p.Id, (SELECT COUNT(*) FROM nested_binary_child c ;
        WHERE c.DoubleKey = p.DoubleKey AND c.FloatKey = p.FloatKey) AS Matches ;
        FROM nested_binary_parent p ORDER BY p.Id
    VerifyTable(4, "Correlated scalar precomputation should accept Double and Float composite keys", TRUE, ;
        {{1, 2}, {2, 2}, {3, 1}, {4, 1}})
    IF SqlOptimizationCount("ScalarExecutions") - scalarBefore != IIF(optimizationsDisabled, 4, 0) .OR. ;
       SqlOptimizationCount("CorrelatedScalarPlans") - scalarPlansBefore != IIF(optimizationsDisabled, 0, 1)
        THROW Exception{"Double/Float scalar precomputation should avoid per-key executions when enabled"}
    ENDIF

    correlatedPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
    SELECT p.Id FROM nested_numeric_parent p WHERE p.Id IN ;
        (SELECT c.OutVal FROM nested_numeric_child c WHERE c.OutVal = p.Id AND ;
            c.BKey = p.NKey AND c.FKey = p.YKey)
    Xunit.Assert.Equal(correlatedPlansBefore, SqlOptimizationCount("CorrelatedInPlans"))
    VerifyTable(3, "Correlated IN should preserve mixed Currency and Float matches", TRUE, {{1}, {1}, {2}})

    scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
    SELECT p.Id, (SELECT COUNT(*) FROM nested_numeric_child c ;
        WHERE c.BKey = p.NKey AND c.FKey = p.YKey) AS Matches FROM nested_numeric_parent p
    VerifyTable(3, "Correlated scalar counts preserve mixed Currency and Float matches", TRUE, ;
        {{1, 2}, {1, 2}, {2, 2}})
    Xunit.Assert.Equal(scalarPlansBefore, SqlOptimizationCount("CorrelatedScalarPlans"))

    CREATE CURSOR nested_floatdelta_parent (FloatValue F(10,3))
    CREATE CURSOR nested_floatdelta_child (FloatValue F(10,3))
    INSERT INTO nested_floatdelta_parent VALUES (1.000)
    INSERT INTO nested_floatdelta_child VALUES (1.005)
    LOCAL savedNestedFloatDelta := RuntimeState.FloatDelta AS REAL8
    LOCAL floatDeltaScalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans") AS INT
    LOCAL floatDeltaPlansBefore := SqlOptimizationCount("CorrelatedScalarCachePlans") AS INT
    TRY
        RuntimeState.FloatDelta := 0.01
        SELECT p.FloatValue, (SELECT COUNT(*) FROM nested_floatdelta_child c WHERE c.FloatValue = p.FloatValue) AS Matches ;
            FROM nested_floatdelta_parent p
        VerifyTable(1, "FLOATDELTA scalar equality should match baseline semantics", TRUE, {{1.0, 1}})
        IF SqlOptimizationCount("CorrelatedScalarPlans") != floatDeltaScalarPlansBefore .OR. ;
           SqlOptimizationCount("CorrelatedScalarCachePlans") != floatDeltaPlansBefore
            THROW Exception{"Approximate FLOAT scalar keys must bypass precomputation and memoization"}
        ENDIF
    FINALLY
        RuntimeState.FloatDelta := savedNestedFloatDelta
        IF Used("nested_floatdelta_parent")
            USE IN nested_floatdelta_parent
        ENDIF
        IF Used("nested_floatdelta_child")
            USE IN nested_floatdelta_child
        ENDIF
    END TRY

    DbSelectArea("nested_parent")
    DbGoTo(2)
    SELECT p.Id FROM nested_parent p WHERE p.Id IN (SELECT nested_parent.Id FROM nested_child c WHERE c.Id > 0) ORDER BY p.Id
    VerifyTable(1, "IN projecting the starting work-area record", TRUE, {{2}})

    IF Used("nested_parent")
        USE IN nested_parent
    ENDIF
    IF Used("nested_parent_duplicates")
        USE IN nested_parent_duplicates
    ENDIF
    IF Used("nested_group_parent")
        USE IN nested_group_parent
    ENDIF
    IF Used("nested_child")
        USE IN nested_child
    ENDIF
    IF Used("nested_empty")
        USE IN nested_empty
    ENDIF
    IF Used("nested_repeat")
        USE IN nested_repeat
    ENDIF
    IF Used("nested_scalar_unique")
        USE IN nested_scalar_unique
    ENDIF
    IF Used("nested_scalar_extra")
        USE IN nested_scalar_extra
    ENDIF
    IF Used("nested_composite_parent")
        USE IN nested_composite_parent
    ENDIF
    IF Used("nested_composite_child")
        USE IN nested_composite_child
    ENDIF
    IF Used("nested_char_parent")
        USE IN nested_char_parent
    ENDIF
    IF Used("nested_char_child")
        USE IN nested_char_child
    ENDIF
    IF Used("nested_currency_parent")
        USE IN nested_currency_parent
    ENDIF
    IF Used("nested_currency_child")
        USE IN nested_currency_child
    ENDIF
    IF Used("nested_key_parent")
        USE IN nested_key_parent
    ENDIF
    IF Used("nested_key_child")
        USE IN nested_key_child
    ENDIF
    IF Used("nested_temporal_parent")
        USE IN nested_temporal_parent
    ENDIF
    IF Used("nested_temporal_child")
        USE IN nested_temporal_child
    ENDIF
    IF Used("nested_nullable_temporal_parent")
        USE IN nested_nullable_temporal_parent
    ENDIF
    IF Used("nested_nullable_temporal_child")
        USE IN nested_nullable_temporal_child
    ENDIF
    IF Used("nested_binary_parent")
        USE IN nested_binary_parent
    ENDIF
    IF Used("nested_binary_child")
        USE IN nested_binary_child
    ENDIF
    IF Used("nested_numeric_parent")
        USE IN nested_numeric_parent
    ENDIF
    IF Used("nested_numeric_child")
        USE IN nested_numeric_child
    ENDIF
    RETURN

FUNCTION TestTemporarySqlNames() AS VOID
    LOCAL occupiedAlias := "SQLTMPAABBCCDD" AS STRING
    TRY
        CREATE CURSOR SQLTMPAABBCCDD (Id I)

        VAR assembly := System.Reflection.Assembly.Load("XSharp.Data")
        VAR temporaryNamesType := assembly:GetType("XSharp.Data.Sql.SqlTemporaryNames", TRUE)
        VAR bindingFlags := System.Reflection.BindingFlags.Static | ;
            System.Reflection.BindingFlags.NonPublic
        VAR aliasFactory := temporaryNamesType:GetMethod("NewAliasWithToken", bindingFlags)
        VAR pathFactory := temporaryNamesType:GetMethod("CreatePath", bindingFlags)
        IF aliasFactory == NULL .OR. pathFactory == NULL
            THROW Exception{"Temporary SQL name helpers are not available"}
        ENDIF

        VAR generatedAlias := (STRING)aliasFactory:Invoke(NULL, ;
            <OBJECT>{"SQLTMP", "AABBCCDD11223344556677889900AABB"})
        IF String.Equals(generatedAlias, occupiedAlias, StringComparison.OrdinalIgnoreCase) .OR. ;
           !generatedAlias:StartsWith("SQLTMP", StringComparison.OrdinalIgnoreCase) .OR. ;
           Used(generatedAlias)
            THROW Exception{"Temporary SQL aliases should retain their prefix and avoid active aliases"}
        ENDIF

        LOCAL token := "11223344556677889900AABBCCDDEEFF" AS STRING
        VAR generatedPath := (STRING)pathFactory:Invoke(NULL, ;
            <OBJECT>{"temporary", "foxouter_", ".dbf", token})
        VAR expectedPath := System.IO.Path.Combine("temporary", "foxouter_" + token + ".dbf")
        IF !String.Equals(generatedPath, expectedPath, StringComparison.Ordinal)
            THROW Exception{"Temporary SQL paths should preserve the requested directory, prefix, and extension"}
        ENDIF
    FINALLY
        IF Used(occupiedAlias)
            USE IN SQLTMPAABBCCDD
        ENDIF
    END TRY
    RETURN

FUNCTION TestIntermediateCursorCleanup() AS VOID
    LOCAL temporaryDirectory := System.IO.Path.Combine(System.IO.Path.GetTempPath(), ;
        "FoxEmbeddedSqlIntermediate-" + System.Guid.NewGuid():ToString("N")) AS STRING
    VAR assembly := System.Reflection.Assembly.Load("XSharp.Data")
    VAR temporaryNamesType := assembly:GetType("XSharp.Data.Sql.SqlTemporaryNames", TRUE)
    VAR bindingFlags := System.Reflection.BindingFlags.Static | ;
        System.Reflection.BindingFlags.NonPublic
    VAR setTemporaryDirectory := temporaryNamesType:GetMethod("SetTemporaryDirectoryForTesting", bindingFlags)
    IF setTemporaryDirectory == NULL
        THROW Exception{"Temporary SQL directory test hook is not available"}
    ENDIF

    LOCAL previousTemporaryDirectory AS STRING
    LOCAL temporaryDirectoryInstalled := FALSE AS LOGIC
    System.IO.Directory.CreateDirectory(temporaryDirectory)
    TRY
        CREATE CURSOR cleanup_left (Id I)
        CREATE CURSOR cleanup_right (Id I)
        CREATE CURSOR cleanup_text (Value C(5))
        CREATE CURSOR cleanup_insert_target (Id I)
        CREATE CURSOR cleanup_insert_mismatch_target (Id I, OtherId I)
        INSERT INTO cleanup_left VALUES (1)
        INSERT INTO cleanup_left VALUES (2)
        INSERT INTO cleanup_left VALUES (3)
        INSERT INTO cleanup_right VALUES (1)
        INSERT INTO cleanup_right VALUES (2)
        INSERT INTO cleanup_text VALUES ("one")

        previousTemporaryDirectory := (STRING)setTemporaryDirectory:Invoke(NULL, <OBJECT>{temporaryDirectory})
        temporaryDirectoryInstalled := TRUE

        SELECT l.Id, r.Id AS RightId FROM cleanup_left l ;
            LEFT JOIN cleanup_right r ON l.Id = r.Id INTO CURSOR cleanup_outer_result READWRITE
        VerifyOpenTemporarySqlResult(temporaryDirectory, "cleanup_outer_result", ;
            "LEFT JOIN should dispose its nullable-side work table")
        VerifyTable(3, "LEFT JOIN cleanup test should return its rows", TRUE, ;
            {{1, 1}, {2, 2}, {3, NULL}})
        VerifyTemporarySqlFiles(temporaryDirectory, "", "Closing the LEFT JOIN result should remove its file")

        SELECT Id FROM cleanup_left UNION ALL SELECT Id FROM cleanup_right ;
            INTO CURSOR cleanup_union_result READWRITE
        VAR unionPath := VerifyOpenTemporarySqlResult(temporaryDirectory, "cleanup_union_result", ;
            "UNION should dispose its branch cursors")
        Xunit.Assert.NotEqual(IntPtr.Zero, (IntPtr)DbInfo(DBI_FILEHANDLE))
        VerifyTemporarySqlFiles(temporaryDirectory, unionPath, "Requesting a handle should create only the UNION result file")
        VerifyTable(5, "UNION cleanup test should preserve branch rows", TRUE, ;
            {{1}, {2}, {3}, {1}, {2}})
        VerifyTemporarySqlFiles(temporaryDirectory, "", "Closing the UNION result should remove its file")

        SELECT d.Id FROM (SELECT Id FROM cleanup_left) d INTO CURSOR cleanup_derived_result READWRITE
        VerifyOpenTemporarySqlResult(temporaryDirectory, "cleanup_derived_result", ;
            "Derived-table materialization should dispose its intermediate cursor")
        VerifyTable(3, "Derived-table cleanup test should return its rows", TRUE, {{1}, {2}, {3}})
        VerifyTemporarySqlFiles(temporaryDirectory, "", "Closing the derived-table result should remove its file")

        SELECT l.Id FROM cleanup_left l WHERE l.Id IN ;
            (SELECT r.Id FROM cleanup_right r) INTO CURSOR cleanup_subquery_result READWRITE
        VerifyOpenTemporarySqlResult(temporaryDirectory, "cleanup_subquery_result", ;
            "IN subquery materialization should dispose its intermediate cursor")
        VerifyTable(2, "IN subquery cleanup test should return its matches", TRUE, {{1}, {2}})
        VerifyTemporarySqlFiles(temporaryDirectory, "", "Closing the subquery result should remove its file")

        LOCAL correlatedPlansBefore := SqlOptimizationCount("CorrelatedInPlans") AS INT
        SELECT l.Id FROM cleanup_left l WHERE l.Id IN ;
            (SELECT r.Id FROM cleanup_right r WHERE r.Id = l.Id) ;
            INTO CURSOR cleanup_correlated_result READWRITE
        VerifySqlOptimization("CorrelatedInPlans", correlatedPlansBefore)
        VerifyOpenTemporarySqlResult(temporaryDirectory, "cleanup_correlated_result", ;
            "Correlated IN optimization should dispose its inner cursor")
        VerifyTable(2, "Correlated IN cleanup test should return its matches", TRUE, {{1}, {2}})
        VerifyTemporarySqlFiles(temporaryDirectory, "", "Closing the correlated result should remove its file")

        TestCorrelatedExists()
        VerifyTemporarySqlFiles(temporaryDirectory, "", "EXISTS should dispose cursors after success and failure")
        TestExpandedCorrelatedSubqueries()
        VerifyTemporarySqlFiles(temporaryDirectory, "", "Expanded correlated subqueries should leave no temp files")
        TestCommaAndGroupedOuterJoins()
        VerifyTemporarySqlFiles(temporaryDirectory, "", "Zero-copy outer and grouped joins should leave no temp files")
        TestDeleteSubqueryPredicates()
        VerifyTemporarySqlFiles(temporaryDirectory, "", "DELETE subqueries should dispose cursors after success and failure")

        LOCAL arrayResult AS __FoxArray
        arrayResult := __FoxArray{1, 1}
        SELECT Id FROM cleanup_left ORDER BY Id DESC INTO ARRAY arrayResult
        IF ALen(arrayResult, 1) != 3 .OR. ALen(arrayResult, 2) != 1 .OR. ;
           arrayResult[1, 1] != 3 .OR. arrayResult[3, 1] != 1
            THROW Exception{"SELECT INTO ARRAY cleanup test should preserve its result"}
        ENDIF
        VerifyTemporarySqlFiles(temporaryDirectory, "", "SELECT INTO ARRAY should remove its result cursor")

        LOCAL tablePath := System.IO.Path.Combine(SetDefault(), "FoxSqlIntermediateCleanup.DBF") AS STRING
        SELECT Id FROM cleanup_left INTO TABLE (tablePath)
        IF RecCount() != 3 .OR. FieldGet(1) != 1 .OR. !System.IO.File.Exists(tablePath)
            THROW Exception{"SELECT INTO TABLE cleanup test should preserve its result"}
        ENDIF
        VerifyTemporarySqlFiles(temporaryDirectory, "", "SELECT INTO TABLE should remove its result cursor")

        INSERT INTO cleanup_insert_target SELECT Id FROM cleanup_left WHERE Id = 2
        IF RecCount("cleanup_insert_target") != 1 .OR. cleanup_insert_target->Id != 2
            THROW Exception{"INSERT SELECT cleanup test should preserve its inserted row"}
        ENDIF
        VerifyTemporarySqlFiles(temporaryDirectory, "", "INSERT SELECT should remove its result cursor")

        LOCAL unionFailureCaught := FALSE AS LOGIC
        TRY
            SELECT Id FROM cleanup_left UNION ALL SELECT Value FROM cleanup_text ;
                INTO CURSOR cleanup_union_failure READWRITE
        CATCH AS Exception
            unionFailureCaught := TRUE
        END TRY
        IF !unionFailureCaught .OR. Used("cleanup_union_failure")
            THROW Exception{"A failing UNION should report its error without retaining its result alias"}
        ENDIF
        VerifyTemporarySqlFiles(temporaryDirectory, "", "A failing UNION should dispose every branch cursor")

        LOCAL outerFailureCaught := FALSE AS LOGIC
        TRY
            SELECT l.MissingField FROM cleanup_left l ;
                LEFT JOIN cleanup_right r ON l.Id = r.Id INTO CURSOR cleanup_outer_failure READWRITE
        CATCH AS Exception
            outerFailureCaught := TRUE
        END TRY
        IF !outerFailureCaught .OR. Used("cleanup_outer_failure")
            THROW Exception{"A failing LEFT JOIN should report its error without retaining its result alias"}
        ENDIF
        VerifyTemporarySqlFiles(temporaryDirectory, "", ;
            "A failing LEFT JOIN should dispose its nullable-side work table")

        LOCAL derivedFailureCaught := FALSE AS LOGIC
        TRY
            SELECT d.MissingField FROM (SELECT n.Id FROM (SELECT Id FROM cleanup_left) n) d ;
                INTO CURSOR cleanup_derived_failure READWRITE
        CATCH AS Exception
            derivedFailureCaught := TRUE
        END TRY
        IF !derivedFailureCaught .OR. Used("cleanup_derived_failure")
            THROW Exception{"A failing derived-table query should report its error without retaining its result alias"}
        ENDIF
        VerifyTemporarySqlFiles(temporaryDirectory, "", ;
            "A failing parent query should dispose its derived-table cursor")

        LOCAL laterDerivedFailureCaught := FALSE AS LOGIC
        LOCAL callerArea := VoDbGetSelect() AS DWORD
        LOCAL openAreas := XSharp.__FoxArray{} AS ARRAY
        LOCAL beforeFailure := AUsed(openAreas) AS DWORD
        TRY
            SELECT a.Id FROM (SELECT Id FROM cleanup_left) a ;
                INNER JOIN (SELECT n.Id FROM (SELECT Id FROM cleanup_right ;
                    WHERE Id = (SELECT Id FROM cleanup_left)) n) b ;
                ON a.Id = b.Id INTO CURSOR cleanup_later_derived_failure
        CATCH ex AS Error
            Xunit.Assert.Contains("more than one record", ex:Message, StringComparison.OrdinalIgnoreCase)
            laterDerivedFailureCaught := TRUE
        END TRY
        Xunit.Assert.True(laterDerivedFailureCaught)
        Xunit.Assert.False(Used("cleanup_later_derived_failure"))
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())
        Xunit.Assert.Equal(beforeFailure, AUsed(openAreas))
        VerifyTemporarySqlFiles(temporaryDirectory, "", "A later nested source failure should dispose earlier cursors")

        LOCAL scalarFailureCaught := FALSE AS LOGIC
        TRY
            SELECT Id FROM cleanup_left WHERE Id = (SELECT Id FROM cleanup_right) ;
                INTO CURSOR cleanup_scalar_failure READWRITE
        CATCH AS Exception
            scalarFailureCaught := TRUE
        END TRY
        IF !scalarFailureCaught .OR. Used("cleanup_scalar_failure")
            THROW Exception{"A multi-row scalar subquery should fail without retaining its result alias"}
        ENDIF
        VerifyTemporarySqlFiles(temporaryDirectory, "", ;
            "A failing scalar subquery should dispose its intermediate cursor")

        LOCAL scalarArrayTarget := 42 AS INT
        LOCAL arrayFailureCaught := FALSE AS LOGIC
        TRY
            SELECT Id FROM cleanup_left INTO ARRAY scalarArrayTarget
        CATCH AS Exception
            arrayFailureCaught := TRUE
        END TRY
        IF !arrayFailureCaught .OR. scalarArrayTarget != 42
            THROW Exception{"A rejected SELECT INTO ARRAY should preserve the target and report its error"}
        ENDIF
        VerifyTemporarySqlFiles(temporaryDirectory, "", ;
            "A failing SELECT INTO ARRAY consumer should dispose its result cursor")

        LOCAL insertFailureCaught := FALSE AS LOGIC
        TRY
            INSERT INTO cleanup_insert_mismatch_target (Id, OtherId) SELECT Id FROM cleanup_left
        CATCH AS Exception
            insertFailureCaught := TRUE
        END TRY
        IF !insertFailureCaught
            THROW Exception{"A mismatched INSERT SELECT should report its error"}
        ENDIF
        VerifyTemporarySqlFiles(temporaryDirectory, "", ;
            "A failing INSERT SELECT should dispose its result cursor")
    FINALLY
        TRY
            __VFPCloseDatabases(TRUE)
        FINALLY
            IF temporaryDirectoryInstalled
                setTemporaryDirectory:Invoke(NULL, <OBJECT>{previousTemporaryDirectory})
            ENDIF
            IF System.IO.Directory.Exists(temporaryDirectory)
                System.IO.Directory.Delete(temporaryDirectory, TRUE)
            ENDIF
        END TRY
    END TRY
    RETURN

FUNCTION VerifyOpenTemporarySqlResult(temporaryDirectory AS STRING, aliasName AS STRING, ;
    message AS STRING) AS STRING
    IF !Used(aliasName)
        THROW Exception{message + " (result alias is not open)"}
    ENDIF
    LOCAL resultPath := (STRING)(aliasName)->DbInfo(DBI_FULLPATH) AS STRING
    IF !String.Equals(System.IO.Path.GetDirectoryName(resultPath), temporaryDirectory, StringComparison.OrdinalIgnoreCase) .OR. ;
       System.IO.File.Exists(resultPath)
        THROW Exception{message + " (expected an in-memory cursor at " + resultPath + ")"}
    ENDIF
    VerifyTemporarySqlFiles(temporaryDirectory, "", message)
    RETURN resultPath

FUNCTION VerifyTemporarySqlFiles(temporaryDirectory AS STRING, expectedFile AS STRING, ;
    message AS STRING) AS VOID
    LOCAL files := System.IO.Directory.GetFiles(temporaryDirectory) AS STRING[]
    IF String.IsNullOrEmpty(expectedFile)
        IF files:Length != 0
            THROW Exception{message + " (found " + files:Length:ToString() + ;
                " leftover file(s) in " + temporaryDirectory + ")"}
        ENDIF
        RETURN
    ENDIF
    IF files:Length != 1
        THROW Exception{message + " (expected only the open result file, found " + ;
            files:Length:ToString() + " file(s): " + System.String.Join(", ", files) + ")"}
    ENDIF
    IF !String.Equals(System.IO.Path.GetFullPath(files[1]), ;
        System.IO.Path.GetFullPath(expectedFile), StringComparison.OrdinalIgnoreCase)
        THROW Exception{message + " (unexpected temporary file: " + files[1] + ")"}
    ENDIF
    RETURN

FUNCTION TestHashJoin() AS VOID

    CREATE CURSOR hash_join_left (JoinId N(8,2) NULL, LeftName C(20))
    CREATE CURSOR hash_join_right (JoinId N(8,2) NULL, RightName C(20), Active L)
    CREATE CURSOR hash_join_third (JoinId N(8,2), ThirdName C(20))

    INSERT INTO hash_join_left VALUES (1, "Left A")
    INSERT INTO hash_join_left VALUES (1, "Left B")
    INSERT INTO hash_join_left VALUES (2, "Left C")
    INSERT INTO hash_join_left VALUES (4, "Left D")
    INSERT INTO hash_join_left VALUES (NULL, "Left Null")

    INSERT INTO hash_join_right VALUES (1, "Right A", .T.)
    INSERT INTO hash_join_right VALUES (1, "Right inactive", .F.)
    INSERT INTO hash_join_right VALUES (1, "Right B", .T.)
    INSERT INTO hash_join_right VALUES (2, "Right C", .T.)
    INSERT INTO hash_join_right VALUES (3, "Right D", .T.)
    INSERT INTO hash_join_right VALUES (NULL, "Right Null", .T.)
    INSERT INTO hash_join_third VALUES (1, "Third A")
    INSERT INTO hash_join_third VALUES (2, "Third B")

    // Duplicate keys must produce every matching pair, while residual ON and WHERE
    // predicates still run after the hash lookup.
    LOCAL hashJoinsBefore := SqlOptimizationCount("HashJoins") AS INT
    SELECT lhs.LeftName, rhs.RightName ;
        FROM hash_join_left lhs ;
        INNER JOIN hash_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T. ;
        WHERE lhs.JoinId <= 2 ;
        ORDER BY lhs.LeftName, rhs.RightName
    VerifySqlOptimization("HashJoins", hashJoinsBefore)
    VerifyTable(5, "Failed: Hash join lost duplicate matches or residual predicates", TRUE, ;
        { {"Left A", "Right A"}, ;
          {"Left A", "Right B"}, ;
          {"Left B", "Right A"}, ;
          {"Left B", "Right B"}, ;
          {"Left C", "Right C"} } )

    // Every join step in a multiway inner chain should be able to use its own
    // lookup while preserving duplicate combinations and the complete ON checks.
    hashJoinsBefore := SqlOptimizationCount("HashJoins")
    SELECT lhs.LeftName, rhs.RightName, third.ThirdName ;
        FROM hash_join_left lhs ;
        JOIN hash_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T. ;
        JOIN hash_join_third third ON lhs.JoinId = third.JoinId ;
        WHERE lhs.JoinId <= 2 ;
        ORDER BY lhs.LeftName, rhs.RightName
    VerifySqlOptimization("HashJoins", hashJoinsBefore)
    VerifyTable(5, "Multiway hash joins should retain duplicate matches at each join step", TRUE, ;
        { {"Left A", "Right A", "Third A"}, {"Left A", "Right B", "Third A"}, ;
          {"Left B", "Right A", "Third A"}, {"Left B", "Right B", "Third A"}, ;
          {"Left C", "Right C", "Third B"} } )

    SELECT DISTINCT lhs.JoinId ;
        FROM hash_join_left lhs ;
        JOIN hash_join_right rhs ON rhs.JoinId = lhs.JoinId AND rhs.Active = .T. ;
        ORDER BY lhs.JoinId DESC
    VerifyTable(2, "Failed: DISTINCT should apply after hash join matches", TRUE, ;
        { {2}, {1} } )

    SELECT TOP 2 lhs.LeftName, rhs.RightName ;
        FROM hash_join_left lhs ;
        JOIN hash_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T. ;
        ORDER BY lhs.LeftName DESC, rhs.RightName DESC INTO CURSOR HashJoinCursor
    VerifyTable(2, "Failed: TOP/ORDER BY/INTO CURSOR failed with hash join", FALSE, ;
        { {"Left C", "Right C"}, {"Left B", "Right B"} } )
    USE IN HashJoinCursor

    // Stopping early must not advance either source past the returned pair.
    hashJoinsBefore := SqlOptimizationCount("HashJoins")
    SELECT TOP 1 lhs.LeftName, rhs.RightName ;
        FROM hash_join_left lhs JOIN hash_join_right rhs ON lhs.JoinId = rhs.JoinId
    VerifySqlOptimization("HashJoins", hashJoinsBefore)
    VerifyTable(1, "TOP should retain the first join pair", TRUE, {{"Left A", "Right A"}})
    IF ("hash_join_left")->RecNo() != 1 .OR. ("hash_join_right")->RecNo() != 1
        THROW Exception{"TOP must leave join sources on the returned pair"}
    ENDIF

    // A non-equality ON predicate must retain the nested-loop fallback.
    SELECT lhs.LeftName, rhs.RightName ;
        FROM hash_join_left lhs ;
        JOIN hash_join_right rhs ON lhs.JoinId < rhs.JoinId ;
        WHERE lhs.JoinId <= 2
    VerifyTable(5, "Failed: Nested-loop JOIN candidates changed result rows", TRUE)

    USE IN hash_join_left
    USE IN hash_join_right
    USE IN hash_join_third

    CREATE CURSOR hash_fraction_left (Id N(8,2), TextKey C(4))
    CREATE CURSOR hash_fraction_right (Id N(10,3), TextKey C(4))
    INSERT INTO hash_fraction_left VALUES (1.25, "one")
    INSERT INTO hash_fraction_left VALUES (-2.50, "two")
    INSERT INTO hash_fraction_right VALUES (1.25, "one")
    INSERT INTO hash_fraction_right VALUES (-2.50, "two")
    FOR VAR extra := 10 TO 16
        INSERT INTO hash_fraction_right VALUES (extra, "none")
    NEXT
    hashJoinsBefore := SqlOptimizationCount("HashJoins")
    SELECT a.Id FROM hash_fraction_left a JOIN hash_fraction_right b ON a.Id = b.Id
    VerifySqlOptimization("HashJoins", hashJoinsBefore)
    VerifyTable(2, "Fractional numeric keys should match across field widths", TRUE, {{1.25}, {-2.50}})

    hashJoinsBefore := SqlOptimizationCount("HashJoins")
    SELECT a.TextKey FROM hash_fraction_left a JOIN hash_fraction_right b ON a.TextKey = b.TextKey
    VerifySqlOptimization("HashJoins", hashJoinsBefore)
    VerifyTable(2, "Fixed-width character join should use the key optimization", TRUE)

    CREATE CURSOR hash_width_right (Id N(8,2), TextKey C(5))
    INSERT INTO hash_width_right VALUES (1.25, "one")
    INSERT INTO hash_width_right VALUES (-2.50, "two")
    hashJoinsBefore := SqlOptimizationCount("HashJoins")
    SELECT a.Id FROM hash_fraction_left a JOIN hash_width_right b ;
        ON a.Id = b.Id AND a.TextKey = b.TextKey
    Xunit.Assert.Equal(hashJoinsBefore, SqlOptimizationCount("HashJoins")) // Tiny inputs keep the scan.
    VerifyTable(2, "Mismatched-width character equality should match under VFP SQL SET ANSI semantics", TRUE, {{1.25}, {-2.50}})
    FOR VAR extra := 1 TO 7
        INSERT INTO hash_width_right VALUES (1.25, "other")
    NEXT
    FOREACH VAR predicate IN <STRING>{"a.Id = b.Id AND a.TextKey = b.TextKey", ;
            "(b.TextKey) = a.TextKey AND ((a.Id)) == b.Id"}
        hashJoinsBefore := SqlOptimizationCount("HashJoins")
        SELECT a.Id FROM hash_fraction_left a JOIN hash_width_right b ON &predicate
        VerifySqlOptimization("HashJoins", hashJoinsBefore)
        VerifyTable(2, predicate, TRUE, {{1.25}, {-2.50}})
    NEXT
    USE IN hash_fraction_left
    USE IN hash_fraction_right
    USE IN hash_width_right

    CREATE CURSOR hash_composite_left (Id I NULL, Code C(5) NULL, Amount Y NULL)
    CREATE CURSOR hash_composite_right (Id I NULL, Code C(5) NULL, Amount Y NULL)
    INSERT INTO hash_composite_left VALUES (1, "abc", 2.5)
    INSERT INTO hash_composite_left VALUES (1, "ABC", 2.5)
    INSERT INTO hash_composite_left VALUES (1, "abc", 4.125)
    INSERT INTO hash_composite_left VALUES (2, "abc", 2.5)
    INSERT INTO hash_composite_left VALUES (3, "abc", NULL)
    INSERT INTO hash_composite_right VALUES (1, "abc", 2.5)
    INSERT INTO hash_composite_right VALUES (1, "abc", 2.5)
    INSERT INTO hash_composite_right VALUES (1, "ABC", 2.5)
    INSERT INTO hash_composite_right VALUES (1, "abc", 4.125)
    hashJoinsBefore := SqlOptimizationCount("HashJoins")
    SELECT a.Id, a.Code, a.Amount FROM hash_composite_left a JOIN hash_composite_right b ;
        ON a.Id = b.Id AND a.Code = b.Code AND a.Amount = b.Amount
    VerifySqlOptimization("HashJoins", hashJoinsBefore)
    VerifyTable(4, "Composite join keys should cover integer, character, and currency fields", TRUE, ;
        {{1, "abc  ", 2.5}, {1, "abc  ", 2.5}, {1, "ABC  ", 2.5}, {1, "abc  ", 4.125}})
    hashJoinsBefore := SqlOptimizationCount("HashJoins")
    SELECT COUNT(*) FROM hash_composite_left a JOIN hash_composite_right b ;
        ON ((a.Amount)) == b.Amount AND b.Code == a.Code AND b.Id == a.Id
    VerifySqlOptimization("HashJoins", hashJoinsBefore)
    VerifyTable(1, "Exact composite keys preserve duplicate matches", TRUE, {{4}})
    USE IN hash_composite_left
    USE IN hash_composite_right

    CREATE CURSOR hash_temporal_left (Id I NULL, Dte D, Stamp T, Active L NULL)
    CREATE CURSOR hash_temporal_right (Id I NULL, Dte D, Stamp T, Active L NULL)
    InsertTemporalKeyRow("hash_temporal_left", 1, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    InsertTemporalKeyRow("hash_temporal_left", 1, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    InsertTemporalKeyRow("hash_temporal_left", 1, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, FALSE)
    InsertTemporalKeyRow("hash_temporal_left", 2, DateTime{2024, 1, 3}, DateTime{2024, 1, 3, 12, 34, 56}, FALSE)
    InsertTemporalKeyRow("hash_temporal_left", 3, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, NULL)
    InsertTemporalKeyRow("hash_temporal_right", 1, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    InsertTemporalKeyRow("hash_temporal_right", 1, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    InsertTemporalKeyRow("hash_temporal_right", 1, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, FALSE)
    InsertTemporalKeyRow("hash_temporal_right", 2, DateTime{2024, 1, 3}, DateTime{2024, 1, 3, 12, 34, 56}, FALSE)
    InsertTemporalKeyRow("hash_temporal_right", 3, DateTime{2024, 1, 2}, DateTime{2024, 1, 2, 12, 34, 56}, TRUE)
    hashJoinsBefore := SqlOptimizationCount("HashJoins")
    SELECT a.Id, a.Active FROM hash_temporal_left a JOIN hash_temporal_right b ;
        ON a.Id = b.Id AND a.Dte = b.Dte AND a.Stamp = b.Stamp AND a.Active = b.Active
    VerifySqlOptimization("HashJoins", hashJoinsBefore)
    VerifyTable(6, "Composite hash joins should support date, datetime, and logical keys", TRUE, ;
        {{1, TRUE}, {1, TRUE}, {1, TRUE}, {1, TRUE}, {1, FALSE}, {2, FALSE}})
    hashJoinsBefore := SqlOptimizationCount("HashJoins")
    SELECT COUNT(*) FROM hash_temporal_left a JOIN hash_temporal_right b ;
        ON a.Dte == (b.Dte) AND (a.Stamp) == b.Stamp AND a.Active == b.Active
    VerifySqlOptimization("HashJoins", hashJoinsBefore)
    VerifyTable(1, "Exact temporal and logical keys exclude NULLs", TRUE, {{8}})
    USE IN hash_temporal_left
    USE IN hash_temporal_right

    CREATE CURSOR hash_binary_left (DoubleKey B, FloatKey F(10,2))
    CREATE CURSOR hash_binary_right (DoubleKey B, FloatKey F(12,3))
    INSERT INTO hash_binary_left VALUES (1.25, 1.25)
    INSERT INTO hash_binary_left VALUES (-2.5, -2.5)
    INSERT INTO hash_binary_left VALUES (3.75, 3.75)
    INSERT INTO hash_binary_right VALUES (1.25, 1.25)
    INSERT INTO hash_binary_right VALUES (-2.5, -2.5)
    INSERT INTO hash_binary_right VALUES (4.0, 4.0)
    FOR VAR extra := 10 TO 12
        INSERT INTO hash_binary_right VALUES (extra, extra)
    NEXT
    hashJoinsBefore := SqlOptimizationCount("HashJoins")
    SELECT a.DoubleKey, a.FloatKey FROM hash_binary_left a JOIN hash_binary_right b ;
        ON a.DoubleKey = b.DoubleKey AND a.FloatKey = b.FloatKey ORDER BY a.DoubleKey
    VerifySqlOptimization("HashJoins", hashJoinsBefore)
    VerifyTable(2, "Double and Float composite keys should match fractional and negative values across Float precisions", TRUE, ;
        {{-2.5, -2.5}, {1.25, 1.25}})
    USE IN hash_binary_left
    USE IN hash_binary_right

    LOCAL savedFloatDelta := RuntimeState.FloatDelta AS REAL8
    TRY
        RuntimeState.FloatDelta := 0
        CREATE CURSOR hash_numeric_cross_left (NKey N(10,4) NULL, IKey I NULL, BKey B NULL, ;
            FKey F(10,4) NULL, YKey Y NULL)
        CREATE CURSOR hash_numeric_cross_right (NKey I NULL, IKey B NULL, BKey F(12,3) NULL, ;
            FKey Y NULL, YKey N(10,4) NULL)
        INSERT INTO hash_numeric_cross_left VALUES (1, 2, 3.25, 4.5, 5.25)
        INSERT INTO hash_numeric_cross_left VALUES (8, 9, 10.5, NULL, 11.5)
        INSERT INTO hash_numeric_cross_right VALUES (1, 2, 3.25, 4.5, 5.25)
        INSERT INTO hash_numeric_cross_right VALUES (8, 9, 10.5, NULL, 11.5)
        FOR VAR extra := 20 TO 26
            INSERT INTO hash_numeric_cross_right VALUES (extra, 0, 0, 0, 0)
        NEXT
        hashJoinsBefore := SqlOptimizationCount("HashJoins")
        SELECT a.NKey, a.IKey, a.BKey, a.FKey, a.YKey FROM hash_numeric_cross_left a ;
            JOIN hash_numeric_cross_right b ON a.NKey = b.NKey AND a.IKey = b.IKey AND ;
                a.BKey = b.BKey AND a.FKey = b.FKey AND a.YKey = b.YKey
        Xunit.Assert.Equal(hashJoinsBefore, SqlOptimizationCount("HashJoins"))
        VerifyTable(1, "Joins with mixed Currency and Float preserve matches", TRUE, ;
            {{1, 2, 3.25, 4.5, 5.25}})

        CREATE CURSOR hash_numeric_cross2_left (NKey N(10,4), IKey I, BKey B, FKey F(10,4), YKey Y)
        CREATE CURSOR hash_numeric_cross2_right (NKey F(12,3), IKey Y, BKey Y, FKey I, YKey B)
        INSERT INTO hash_numeric_cross2_left VALUES (1.25, 2, 3.5, 4, 5)
        INSERT INTO hash_numeric_cross2_right VALUES (1.25, 2, 3.5, 4, 5)
        FOR VAR extra := 20 TO 35
            INSERT INTO hash_numeric_cross2_right VALUES (extra, 0, 0, 0, 0)
        NEXT
        hashJoinsBefore := SqlOptimizationCount("HashJoins")
        SELECT a.NKey, a.IKey, a.BKey, a.FKey, a.YKey FROM hash_numeric_cross2_left a ;
            JOIN hash_numeric_cross2_right b ON a.NKey = b.NKey AND a.IKey = b.IKey AND ;
                a.BKey = b.BKey AND a.FKey = b.FKey AND a.YKey = b.YKey
        // Only the leading non-nullable equalities can reject a row before the conversion.
        VerifySqlOptimization("HashJoins", hashJoinsBefore)
        VerifyTable(1, "Joins with mixed Currency and Float preserve matches", TRUE, ;
            {{1.25, 2, 3.5, 4, 5}})
        hashJoinsBefore := SqlOptimizationCount("HashJoins")
        SELECT a.NKey FROM hash_numeric_cross2_left a JOIN hash_numeric_cross2_right b ;
            ON (a.BKey) == b.BKey AND a.NKey = b.NKey
        Xunit.Assert.Equal(hashJoinsBefore, SqlOptimizationCount("HashJoins"))
        VerifyTable(1, "A leading Currency to Double comparison requires a scan", TRUE, {{1.25}})
    FINALLY
        RuntimeState.FloatDelta := savedFloatDelta
        IF Used("hash_numeric_cross_left")
            USE IN hash_numeric_cross_left
        ENDIF
        IF Used("hash_numeric_cross_right")
            USE IN hash_numeric_cross_right
        ENDIF
        IF Used("hash_numeric_cross2_left")
            USE IN hash_numeric_cross2_left
        ENDIF
        IF Used("hash_numeric_cross2_right")
            USE IN hash_numeric_cross2_right
        ENDIF
    END TRY

    savedFloatDelta := RuntimeState.FloatDelta
    TRY
        RuntimeState.FloatDelta := 0.01
        CREATE CURSOR hash_floatdelta_left (FloatValue F(10,3))
        CREATE CURSOR hash_floatdelta_right (FloatValue F(10,3))
        INSERT INTO hash_floatdelta_left VALUES (1.000)
        INSERT INTO hash_floatdelta_right VALUES (1.005)
        FOR VAR extra := 10 TO 25
            INSERT INTO hash_floatdelta_right VALUES (extra)
        NEXT
        hashJoinsBefore := SqlOptimizationCount("HashJoins")
        SELECT a.FloatValue FROM hash_floatdelta_left a JOIN hash_floatdelta_right b ON a.FloatValue = b.FloatValue
        IF SqlOptimizationCount("HashJoins") != hashJoinsBefore
            THROW Exception{"Approximate FLOAT equality must retain the non-hash fallback"}
        ENDIF
        VerifyTable(1, "FLOATDELTA equality should match the baseline when hash joins are bypassed", TRUE, {{1.0}})
        SELECT a.FloatValue FROM hash_floatdelta_left a JOIN hash_floatdelta_right b ON (a.FloatValue) == b.FloatValue
        Xunit.Assert.Equal(hashJoinsBefore, SqlOptimizationCount("HashJoins"))
        VerifyTable(1, "Exact FLOAT comparison also honors FLOATDELTA", TRUE, {{1.0}})
    FINALLY
        RuntimeState.FloatDelta := savedFloatDelta
        IF Used("hash_floatdelta_left")
            USE IN hash_floatdelta_left
        ENDIF
        IF Used("hash_floatdelta_right")
            USE IN hash_floatdelta_right
        ENDIF
    END TRY
    RETURN

FUNCTION TestSelectFunctionProjections() AS VOID
    CREATE CURSOR select_function_source (Id I NOT NULL, OptionalId I NULL)
    CREATE CURSOR select_function_empty (Id I NOT NULL)
    INSERT INTO select_function_source VALUES (1, NULL)
    INSERT INTO select_function_source VALUES (2, 2)
    INSERT INTO select_function_source VALUES (3, 3)

    TRY
        SELECT (.T.) AS TrueValue, (Id = 1) AS IdEqOne, ;
               (OptionalId = 2) AS OptEqTwo, ISNULL(OptionalId) AS IsNullVal, ;
               INLIST(Id, 1, 2) AS InListVal ;
            FROM select_function_source ORDER BY Id INTO CURSOR SelectFunctionResult
        VerifyTable(3, "VFP logical and function projections should preserve values", FALSE, ;
            { {.T., .T., NULL, .T., .T.}, {.T., .F., .T., .F., .T.}, {.T., .F., .F., .F., .F.} })
        VerifyFieldType("SelectFunctionResult", "TrueValue", "L", "Logical literals should retain logical type")
        VerifyFieldType("SelectFunctionResult", "IdEqOne", "L", "Comparisons should retain logical type")
        VerifyFieldType("SelectFunctionResult", "IsNullVal", "L", "ISNULL should return logical")
        VerifyFieldType("SelectFunctionResult", "InListVal", "L", "INLIST should return logical")
        VerifyFieldNullability("SelectFunctionResult", "TrueValue", FALSE, ;
            "Logical literals should be nonnullable")
        VerifyFieldNullability("SelectFunctionResult", "IdEqOne", FALSE, ;
            "Comparison of nonnullable operands should be nonnullable")
        VerifyFieldNullability("SelectFunctionResult", "OptEqTwo", TRUE, ;
            "Comparison with a nullable operand should be nullable")
        VerifyFieldNullability("SelectFunctionResult", "IsNullVal", FALSE, ;
            "ISNULL should always return a nonnullable logical value")
        VerifyFieldNullability("SelectFunctionResult", "InListVal", FALSE, ;
            "INLIST with nonnullable arguments should be nonnullable")
        USE IN SelectFunctionResult

        SELECT INLIST(OptionalId, 1, 2) AS NullVal, ;
               INLIST(Id, NULL, 2) AS NullList ;
            FROM select_function_source ORDER BY Id INTO CURSOR SelectFunctionNullResult
        VerifyTable(3, "INLIST should propagate NULL from its arguments", FALSE, ;
            { {NULL, NULL}, {.T., .T.}, {.F., NULL} })
        VerifyFieldNullability("SelectFunctionNullResult", "NullVal", TRUE, ;
            "INLIST should be nullable when its first argument is nullable")
        VerifyFieldNullability("SelectFunctionNullResult", "NullList", TRUE, ;
            "INLIST should be nullable when a list argument is NULL")
        USE IN SelectFunctionNullResult

        SqlExpressionEvaluationCount := 0
        SELECT (CountSqlExpression(OptionalId) = CountSqlExpression(2)) AS Compared, ;
               INLIST(CountSqlExpression(OptionalId), CountSqlExpression(1), CountSqlExpression(2)) AS Listed, ;
               CountSqlExpression(OptionalId) IN (1, 2) AS InList, ;
               CountSqlExpression(OptionalId) IN (SELECT Id FROM select_function_source WHERE Id < 3) AS InSubquery ;
            FROM select_function_source ORDER BY Id INTO CURSOR SelectSingleEvaluationResult
        VerifyTable(3, "NULL-sensitive expressions should preserve results", FALSE, ;
            { {NULL, NULL, NULL, NULL}, {.T., .T., .T., .T.}, {.F., .F., .F., .F.} })
        // Ten comparison and INLIST preparation calls, then seven per row.
        Xunit.Assert.Equal(31, SqlExpressionEvaluationCount)
        USE IN SelectSingleEvaluationResult

        SELECT INLIST(ISNULL(OptionalId), .T., .F.) AS NestedVal, ;
               ISNULL(INLIST(OptionalId, 1, 2)) AS WrappedVal ;
            FROM select_function_source ORDER BY Id INTO CURSOR SelectFunctionNestedResult
        VerifyTable(3, "Nested function calls should preserve VFP function semantics", FALSE, ;
            { {.T., .T.}, {.T., .F.}, {.T., .F.} })
        VerifyFieldType("SelectFunctionNestedResult", "NestedVal", "L", ;
            "Nested INLIST should retain logical type")
        VerifyFieldNullability("SelectFunctionNestedResult", "NestedVal", FALSE, ;
            "Nested calls with nonnullable arguments should be nonnullable")
        VerifyFieldNullability("SelectFunctionNestedResult", "WrappedVal", FALSE, ;
            "ISNULL should clear nullable metadata from its argument")

        SELECT Id FROM select_function_source ;
            WHERE ISNULL(OptionalId) = .T. AND INLIST(Id, 1, 2) = .T. ;
            ORDER BY Id INTO CURSOR SelectFunctionPredicateResult
        VerifyTable(1, "ISNULL and INLIST should remain valid comparison operands", TRUE, {{1}})

        LOCAL rejectedIsNullArithmetic := FALSE AS LOGIC
        TRY
            SELECT ISNULL(OptionalId) + 1 AS InvalidValue ;
                FROM select_function_source INTO CURSOR InvalidIsNullArithmetic
        CATCH AS Exception
            rejectedIsNullArithmetic := TRUE
        END TRY
        IF !rejectedIsNullArithmetic
            THROW Exception{"ISNULL arithmetic should raise a datatype error"}
        ENDIF

        LOCAL rejectedInListArithmetic := FALSE AS LOGIC
        TRY
            SELECT INLIST(Id, 1, 2) + 1 AS InvalidValue ;
                FROM select_function_source INTO CURSOR InvalidInListArithmetic
        CATCH AS Exception
            rejectedInListArithmetic := TRUE
        END TRY
        IF !rejectedInListArithmetic
            THROW Exception{"INLIST arithmetic should raise a datatype error"}
        ENDIF

        LOCAL rejectedEmptySourceArithmetic := FALSE AS LOGIC
        TRY
            SELECT ISNULL(Id) + 1 AS InvalidValue ;
                FROM select_function_empty INTO CURSOR InvalidEmptySourceArithmetic
        CATCH AS Exception
            rejectedEmptySourceArithmetic := TRUE
        END TRY
        IF !rejectedEmptySourceArithmetic
            THROW Exception{"Special-function arithmetic should fail even when the source is empty"}
        ENDIF
    FINALLY
        IF Used("SelectFunctionResult")
            USE IN SelectFunctionResult
        ENDIF
        IF Used("SelectFunctionNullResult")
            USE IN SelectFunctionNullResult
        ENDIF
        IF Used("SelectFunctionNestedResult")
            USE IN SelectFunctionNestedResult
        ENDIF
        IF Used("SelectFunctionPredicateResult")
            USE IN SelectFunctionPredicateResult
        ENDIF
        IF Used("InvalidIsNullArithmetic")
            USE IN InvalidIsNullArithmetic
        ENDIF
        IF Used("InvalidInListArithmetic")
            USE IN InvalidInListArithmetic
        ENDIF
        IF Used("InvalidEmptySourceArithmetic")
            USE IN InvalidEmptySourceArithmetic
        ENDIF
        IF Used("select_function_empty")
            USE IN select_function_empty
        ENDIF
        IF Used("select_function_source")
            USE IN select_function_source
        ENDIF
    END TRY
    RETURN

FUNCTION TestSelectNullability() AS VOID
    CREATE CURSOR select_null_left (Id I NOT NULL, OptionalId I NULL)
    CREATE CURSOR select_null_right (Id I NOT NULL, Value I NOT NULL)
    CREATE CURSOR select_null_third (Id I NOT NULL)
    INSERT INTO select_null_left VALUES (1, NULL)
    INSERT INTO select_null_left VALUES (2, 20)
    INSERT INTO select_null_right VALUES (1, 100)
    INSERT INTO select_null_third VALUES (1)

    TRY
        SELECT l.Id AS LeftId, l.OptionalId AS OptionalId, r.Id AS RightId, ;
               l.Id + 10 AS LeftExpr, r.Id + 10 AS RightExpr ;
            FROM select_null_left l LEFT JOIN select_null_right r ON l.Id = r.Id ;
            ORDER BY l.Id INTO CURSOR SelectNullJoinResult
        VerifyTable(2, "LEFT JOIN nullability projection should preserve rows and values", FALSE, ;
            { {1, NULL, 1, 11, 11}, {2, 20, NULL, 12, NULL} })
        VerifyFieldNullability("SelectNullJoinResult", "LeftId", FALSE, ;
            "A preserved-side NOT NULL field should stay nonnullable")
        VerifyFieldNullability("SelectNullJoinResult", "OptionalId", TRUE, ;
            "A preserved-side nullable field should stay nullable")
        VerifyFieldNullability("SelectNullJoinResult", "RightId", TRUE, ;
            "A NULL-extended right-side field should be nullable")
        VerifyFieldNullability("SelectNullJoinResult", "LeftExpr", FALSE, ;
            "A computed expression over preserved nonnullable fields should stay nonnullable")
        VerifyFieldNullability("SelectNullJoinResult", "RightExpr", TRUE, ;
            "A computed expression over NULL-extended fields should be nullable")
        USE IN SelectNullJoinResult

        SELECT a.Id AS AId, b.Id AS BId, c.Id AS CId ;
            FROM select_null_left a LEFT JOIN select_null_right b ON a.Id = b.Id ;
            LEFT JOIN select_null_third c ON b.Id = c.Id ;
            ORDER BY a.Id INTO CURSOR SelectNullChainResult
        VerifyTable(2, "Chained LEFT JOIN nullability should retain NULL extension", FALSE, ;
            { {1, 1, 1}, {2, NULL, NULL} })
        VerifyFieldNullability("SelectNullChainResult", "AId", FALSE, ;
            "The preserved source should remain nonnullable in a chained LEFT JOIN")
        VerifyFieldNullability("SelectNullChainResult", "BId", TRUE, ;
            "The first optional source should be nullable in a chained LEFT JOIN")
        VerifyFieldNullability("SelectNullChainResult", "CId", TRUE, ;
            "The second optional source should be nullable in a chained LEFT JOIN")
        USE IN SelectNullChainResult

        SELECT l.*, r.*, t.Id AS ThirdId FROM select_null_left l ;
            LEFT JOIN (select_null_right r RIGHT JOIN select_null_third t ON r.Id = t.Id) ON l.Id = t.Id ;
            ORDER BY l.Id INTO CURSOR SelectNullJoinResult
        VAR joined := DbStruct()
        VerifySchemaColumn(joined, 1, "I", 4, 0, FALSE)
        FOR VAR col := 2 TO 5
            VerifySchemaColumn(joined, col, "I", 4, 0, TRUE)
        NEXT
        VerifyTable(2, "The outer LEFT JOIN can extend both sides of the nested RIGHT JOIN", TRUE, ;
            {{1, NULL, 1, 100, 1}, {2, 20, NULL, NULL, NULL}})

        SELECT COUNT(*) AS RowCount, COUNT(r.Id) AS MatchCount, SUM(r.Id) AS TotalId, ;
               AVG(r.Id) AS AverageId, MIN(r.Id) AS MinimumId, MAX(r.Id) AS MaximumId ;
            FROM select_null_left l LEFT JOIN select_null_right r ON l.Id = r.Id ;
            INTO CURSOR SelectNullAggregateResult
        VerifyTable(1, "Aggregate nullability query should return one row", FALSE, ;
            { {2, 1, 1, 1, 1, 1} })
        VerifyFieldNullability("SelectNullAggregateResult", "RowCount", FALSE, ;
            "COUNT(*) should be nonnullable")
        VerifyFieldNullability("SelectNullAggregateResult", "MatchCount", FALSE, ;
            "COUNT(field) should be nonnullable")
        VerifyFieldNullability("SelectNullAggregateResult", "TotalId", TRUE, ;
            "SUM should be nullable")
        VerifyFieldNullability("SelectNullAggregateResult", "AverageId", TRUE, ;
            "AVG should be nullable")
        VerifyFieldNullability("SelectNullAggregateResult", "MinimumId", TRUE, ;
            "MIN should be nullable")
        VerifyFieldNullability("SelectNullAggregateResult", "MaximumId", TRUE, ;
            "MAX should be nullable")
    FINALLY
        IF Used("SelectNullJoinResult")
            USE IN SelectNullJoinResult
        ENDIF
        IF Used("SelectNullChainResult")
            USE IN SelectNullChainResult
        ENDIF
        IF Used("SelectNullAggregateResult")
            USE IN SelectNullAggregateResult
        ENDIF
        IF Used("select_null_left")
            USE IN select_null_left
        ENDIF
        IF Used("select_null_right")
            USE IN select_null_right
        ENDIF
        IF Used("select_null_third")
            USE IN select_null_third
        ENDIF
    END TRY
    RETURN

FUNCTION TestNullableCdxKeyEncoding() AS VOID
    VAR savedDelta := RuntimeState.FloatDelta
    CREATE CURSOR nullable_cdx_keys (Id I, Amount N(10,2) NULL, EventDate D NULL, Whole I NULL, FQty F(5,2) NULL, BQty B(2) NULL)
    TRY
        RuntimeState.FloatDelta := 0
        INSERT INTO nullable_cdx_keys VALUES (1, .NULL., .NULL., .NULL., .NULL., .NULL.)
        INSERT INTO nullable_cdx_keys VALUES (2, 42.6, DATE(2024, 2, 1), 42, 42.6, 42.6)
        INSERT INTO nullable_cdx_keys VALUES (3, 42.6, DATE(2024, 2, 1), 42, 42.6, 42.6)
        INSERT INTO nullable_cdx_keys VALUES (4, -1.25, DATE(2023, 12, 31), -1, -1.25, -1.25)

        DbSelectArea("nullable_cdx_keys")
        IF !DbCreateOrder("Amt",, "Amount") .OR. ;
           !DbCreateOrder("FQty",, "FQty") .OR. ;
           !DbCreateOrder("BQty",, "BQty") .OR. ;
           !DbCreateOrder("EvtDate",, "EventDate") .OR. ;
           !DbCreateOrder("Whole",, "Whole") .OR. ;
           !DbCreateOrder("AmtExpr",, "Amount + 0")
            THROW Exception{"Could not create nullable CDX key regression orders"}
        ENDIF

        OrdSetFocus("Amt")
        IF !DbSeek(42.6) .OR. nullable_cdx_keys->Amount != 42.6
            THROW Exception{"Nullable numeric CDX seek should find the matching key"}
        ENDIF
        IF !DbSeek(-1.25) .OR. nullable_cdx_keys->Amount != -1.25
            THROW Exception{"Nullable numeric CDX seek should encode negative values"}
        ENDIF

        OrdSetFocus("EvtDate")
        IF !DbSeek(DATE(2024, 2, 1)) .OR. nullable_cdx_keys->EventDate != DATE(2024, 2, 1)
            THROW Exception{"Nullable Date CDX seek should find the matching key"}
        ENDIF

        OrdSetFocus("Whole")
        IF !DbSeek(42) .OR. nullable_cdx_keys->Whole != 42
            THROW Exception{"Nullable Integer CDX seek should find the matching key"}
        ENDIF

        OrdSetFocus("AmtExpr")
        IF !DbSeek(42.6) .OR. nullable_cdx_keys->Amount != 42.6
            THROW Exception{"Nullable numeric expression CDX seek should find the matching key"}
        ENDIF

        OrdSetFocus("Amt")
        VAR enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
        FOREACH VAR fieldName IN <STRING>{"Amount", "FQty", "BQty"}
            VAR seeks := QueryOptimizerIndexSeekCount()
            VAR predicate := fieldName + " = 42.6"
            SELECT Id FROM nullable_cdx_keys WHERE &predicate ORDER BY Id INTO CURSOR nullable_cdx_sql_result
            VerifyTable(2, predicate, TRUE, {{2}, {3}})
            VerifyIndexEqualitySeek(seeks, enabled)

            seeks := QueryOptimizerIndexSeekCount()
            predicate := fieldName + " = -1.26"
            SELECT Id FROM nullable_cdx_keys WHERE &predicate INTO CURSOR nullable_cdx_sql_result
            VerifyTable(0, predicate, TRUE)
            VerifyIndexEqualitySeek(seeks, enabled)
        NEXT
    FINALLY
        RuntimeState.FloatDelta := savedDelta
        IF Used("nullable_cdx_sql_result")
            USE IN nullable_cdx_sql_result
        ENDIF
        IF Used("nullable_cdx_keys")
            USE IN nullable_cdx_keys
        ENDIF
    END TRY
    RETURN

FUNCTION TestTypedIndexJoin() AS VOID
    VAR savedDelta := RuntimeState.FloatDelta
    TRY
        RuntimeState.FloatDelta := 0
        CREATE CURSOR key_probes (Id I, Qty N(8,2), FQty F(8,2), BQty B, DayKey D)
        INSERT INTO key_probes VALUES (1, -1.25, -1.25, -1.25, {^2024-01-02})
        INSERT INTO key_probes VALUES (2, 0, 0, 0, SToD(""))
        INSERT INTO key_probes VALUES (3, -1.26, -1.26, -1.26, {^2024-01-03})
        INSERT INTO key_probes VALUES (4, -1.25, -1.25, -1.25, {^2024-01-02})
        INSERT INTO key_probes VALUES (5, 0, 0, 0, SToD(""))
        CREATE CURSOR key_values (Id I, Qty N(8,2), FQty F(12,2), BQty B, DayKey D)
        INSERT INTO key_values VALUES (1, -1.25, -1.25, -1.25, {^2024-01-02})
        INSERT INTO key_values VALUES (2, 0, 0, 0, SToD(""))
        INSERT INTO key_values VALUES (3, -1.26, -1.26, -1.26, {^2024-01-03})
        INSERT INTO key_values VALUES (4, 1.25, 1.25, 1.25, {^2024-01-04})
        INSERT INTO key_values VALUES (5, 1.26, 1.26, 1.26, {^2024-01-05})
        DbSelectArea("key_values")
        INDEX ON Qty TAG Qty
        INDEX ON FQty TAG FQty
        INDEX ON BQty TAG BQty
        INDEX ON DayKey TAG DayKey
        OrdSetFocus(0)
        FOREACH VAR predicate IN <STRING>{"p.Qty = v.Qty", "p.FQty = v.Qty", "p.BQty = v.Qty", ;
            "p.FQty = v.FQty", "p.BQty = v.BQty", "p.DayKey = v.DayKey", ;
            "(v.Qty) == p.Qty", "p.FQty == v.FQty", "p.BQty == v.BQty", "((p.DayKey)) == (v.DayKey)"}
            VAR hits := SqlOptimizationCount("IndexJoinCacheHits")
            SELECT p.Id, v.Id FROM key_probes p JOIN key_values v ON &predicate ORDER BY p.Id INTO CURSOR key_result
            VerifyTable(5, predicate, TRUE, {{1,1}, {2,2}, {3,3}, {4,1}, {5,2}})
            // Repeated zero and empty dates require scans and must never populate the cache.
            Xunit.Assert.Equal(IIF(EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), 1, 0), SqlOptimizationCount("IndexJoinCacheHits") - hits)
        NEXT

        VAR before := SqlOptimizationCount("IndexJoinCacheHits")
        CREATE CURSOR key_child (Id I)
        INSERT INTO key_child VALUES (1)
        SELECT p.Id, v.Id FROM (key_probes p JOIN key_child c ON c.Id = 1) ;
            LEFT JOIN key_values v ON p.Qty = v.Qty ORDER BY p.Id INTO CURSOR key_result
        VerifyTable(5, "Grouped join reuses keys from intermediate rows", TRUE, {{1,1}, {2,2}, {3,3}, {4,1}, {5,2}})
        VerifySqlOptimization("IndexJoinCacheHits", before)

        before := SqlOptimizationCount("IndexJoinCacheHits")
        DbSelectArea("key_child")
        INDEX ON Id TAG Id
        DbSelectArea("key_probes")
        Xunit.Assert.True(DbSetRelation("key_child", {|| 1}, "1"))
        SELECT p.Id FROM key_probes p JOIN key_values v ON p.Qty = v.Qty INTO CURSOR key_result
        VerifyTable(5, "Relation callbacks require fresh probes", TRUE)
        DbSelectArea("key_probes")
        DbClearRelation()
        RuntimeState.FloatDelta := 0.02
        SELECT p.Id FROM key_probes p JOIN key_values v ON p.Qty = v.Qty INTO CURSOR key_result
        VerifyTable(8, "Approximate equality cannot reuse index probes", TRUE)
        Xunit.Assert.Equal(before, SqlOptimizationCount("IndexJoinCacheHits"))
    FINALLY
        RuntimeState.FloatDelta := savedDelta
    END TRY
    RETURN

FUNCTION TestIndexJoin() AS VOID
    VAR previousDeleted := SetDeleted()
    TRY
        CREATE CURSOR index_join_left (JoinId I NULL, LeftName C(20))
        CREATE CURSOR index_join_right (JoinId I NULL, RightName C(20), Active L)
        INDEX ON JoinId TAG JoinIdTag
        SET ORDER TO TAG JoinIdTag

        INSERT INTO index_join_left VALUES (1, "Left A")
        INSERT INTO index_join_left VALUES (1, "Left B")
        INSERT INTO index_join_left VALUES (2, "Left C")
        INSERT INTO index_join_left VALUES (3, "Left D")
        INSERT INTO index_join_left VALUES (NULL, "Left Null")

        INSERT INTO index_join_right VALUES (1, "Right A", .T.)
        INSERT INTO index_join_right VALUES (1, "Right inactive", .F.)
        INSERT INTO index_join_right VALUES (1, "Right B", .T.)
        INSERT INTO index_join_right VALUES (2, "Right C", .T.)
        INSERT INTO index_join_right VALUES (4, "Right D", .T.)
        INSERT INTO index_join_right VALUES (NULL, "Right Null", .T.)

        LOCAL scopeTop := ("index_join_right")->DbOrderInfo(DBOI_SCOPETOP, "", 1, NIL) AS USUAL
        LOCAL scopeBottom := ("index_join_right")->DbOrderInfo(DBOI_SCOPEBOTTOM, "", 1, NIL) AS USUAL
        LOCAL indexJoinsBefore := SqlOptimizationCount("IndexJoins") AS INT
        VAR hits := SqlOptimizationCount("IndexJoinCacheHits")
        SELECT lhs.LeftName, rhs.RightName ;
            FROM index_join_left lhs ;
            INNER JOIN index_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T. ;
            ORDER BY lhs.LeftName, rhs.RightName
        VerifySqlOptimization("IndexJoins", indexJoinsBefore)
        VerifySqlOptimization("IndexJoinCacheHits", hits)
        VerifyTable(5, "Indexed join should preserve duplicate keys and residual ON predicates", TRUE, ;
            { {"Left A", "Right A"}, {"Left A", "Right B"}, ;
              {"Left B", "Right A"}, {"Left B", "Right B"}, ;
              {"Left C", "Right C"} })
        scopeTop := ("index_join_right")->DbOrderInfo(DBOI_SCOPETOP, "", 1, NIL)
        scopeBottom := ("index_join_right")->DbOrderInfo(DBOI_SCOPEBOTTOM, "", 1, NIL)
        IF !IsNull(scopeTop) .OR. !IsNull(scopeBottom)
            THROW Exception{"Index join planning should not change the caller's order scopes"}
        ENDIF

        ("index_join_right")->DbSetFilter("Active")
        indexJoinsBefore := SqlOptimizationCount("IndexJoins")
        SELECT lhs.LeftName, rhs.RightName ;
            FROM index_join_left lhs ;
            INNER JOIN index_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T. ;
            ORDER BY lhs.LeftName, rhs.RightName
        IF SqlOptimizationCount("IndexJoins") != indexJoinsBefore
            THROW Exception{"An active work-area filter should keep the indexed join path disabled"}
        ENDIF
        VerifyTable(5, "Filtered indexed join should preserve duplicate matches and residual predicates", TRUE, ;
            { {"Left A", "Right A"}, {"Left A", "Right B"}, ;
              {"Left B", "Right A"}, {"Left B", "Right B"}, ;
              {"Left C", "Right C"} })
        ("index_join_right")->DbSetFilter(NULL)

        hits := SqlOptimizationCount("IndexJoinCacheHits")
        SELECT lhs.LeftName, rhs.RightName ;
            FROM index_join_left lhs ;
            LEFT JOIN index_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T. ;
            ORDER BY lhs.LeftName, rhs.RightName
        VerifySqlOptimization("IndexJoinCacheHits", hits)
        VerifyTable(7, "Indexed LEFT JOIN should retain unmatched rows and duplicate matches", TRUE)

        INSERT INTO index_join_left VALUES (3, "Left E")
        INSERT INTO index_join_left VALUES (1, "Left F")
        INSERT INTO index_join_left VALUES (NULL, "Left Null 2")
        // Keep the indexed inner bitmap at least as large as the outer source.
        FOR VAR i := 1 TO 6
            INSERT INTO index_join_right VALUES (1, "Inactive", .F.)
        NEXT
        DbSelectArea("index_join_right")
        OrdSetFocus(0)
        DbGoTo(3)
        DbDelete()
        DbGoTo(4)
        SET DELETED ON

        VAR prefiltered := SqlOptimizationCount("WherePrefilteredJoins")
        hits := SqlOptimizationCount("IndexJoinCacheHits")
        SELECT lhs.LeftName, rhs.RightName FROM index_join_left lhs ;
            JOIN index_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T. AND lhs.LeftName <> "Left B" ;
            WHERE rhs.JoinId = 1 ORDER BY lhs.LeftName
        VerifyTable(2, "Recheck ON for each outer row and exclude deleted matches", TRUE, ;
            {{"Left A", "Right A"}, {"Left F", "Right A"}})
        VerifySqlOptimization("WherePrefilteredJoins", prefiltered)
        // Two repeats of key 1, one repeated miss for key 3, and no reuse for NULL.
        VAR optimized := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
        Xunit.Assert.Equal(IIF(optimized, 3, 0), SqlOptimizationCount("IndexJoinCacheHits") - hits)
        Xunit.Assert.Equal(4, (INT)("index_join_right")->RecNo())
        Xunit.Assert.Equal(0, (INT)("index_join_right")->OrdNumber())

        VAR streams := SqlOptimizationCount("StreamingOuterJoins")
        hits := SqlOptimizationCount("IndexJoinCacheHits")
        SELECT lhs.LeftName, rhs.RightName FROM index_join_left lhs ;
            LEFT JOIN index_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T. AND lhs.LeftName <> "Left B"
        VerifySqlOptimization("StreamingOuterJoins", streams)
        Xunit.Assert.Equal(IIF(optimized, 3, 0), SqlOptimizationCount("IndexJoinCacheHits") - hits)
        VerifyTable(8, "Recheck ON for cached keys and preserve misses in source order", TRUE, ;
            {{"Left A", "Right A"}, {"Left B", NULL}, {"Left C", "Right C"}, {"Left D", NULL}, ;
             {"Left Null", NULL}, {"Left E", NULL}, {"Left F", "Right A"}, {"Left Null 2", NULL}})
        Xunit.Assert.Equal(4, (INT)("index_join_right")->RecNo())
        Xunit.Assert.Equal(0, (INT)("index_join_right")->OrdNumber())

        streams := SqlOptimizationCount("StreamingOuterJoins")
        indexJoinsBefore := SqlOptimizationCount("IndexJoins")
        hits := SqlOptimizationCount("IndexJoinCacheHits")
        SELECT lhs.LeftName, rhs.RightName FROM index_join_left lhs ;
            RIGHT JOIN index_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T. AND lhs.LeftName <> "Left B" ;
            WHERE rhs.RightName <> "Inactive"
        VerifySqlOptimization("StreamingOuterJoins", streams)
        VerifySqlOptimization("IndexJoins", indexJoinsBefore)
        VerifySqlOptimization("IndexJoinCacheHits", hits)
        VerifyTable(6, "RIGHT JOIN preserves rejected duplicates and skips deleted records in both passes", TRUE, ;
            {{"Left A", "Right A"}, {"Left C", "Right C"}, {"Left F", "Right A"}, ;
             {NULL, "Right inactive"}, {NULL, "Right D"}, {NULL, "Right Null"}})
        Xunit.Assert.Equal(4, (INT)("index_join_right")->RecNo())
        Xunit.Assert.Equal(0, (INT)("index_join_right")->OrdNumber())

        hits := SqlOptimizationCount("IndexJoinCacheHits")
        SELECT lhs.LeftName, rhs.RightName FROM (index_join_left lhs ;
            JOIN index_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T. AND lhs.LeftName <> "Left A") ;
            ORDER BY lhs.LeftName
        VerifyTable(3, "Grouped join rechecks candidates rejected for an earlier key", TRUE, ;
            {{"Left B", "Right A"}, {"Left C", "Right C"}, {"Left F", "Right A"}})
        Xunit.Assert.Equal(IIF(optimized, 3, 0), SqlOptimizationCount("IndexJoinCacheHits") - hits)

        hits := SqlOptimizationCount("IndexJoinCacheHits")
        SELECT TOP 4 lhs.LeftName FROM index_join_left lhs ;
            JOIN index_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T.
        VerifyTable(4, "Unordered TOP probes both misses before its last match", TRUE, ;
            {{"Left A"}, {"Left B"}, {"Left C"}, {"Left F"}})
        Xunit.Assert.Equal(IIF(optimized, 2, 0), SqlOptimizationCount("IndexJoinCacheHits") - hits)
        Xunit.Assert.Equal(7, (INT)("index_join_left")->RecNo())
        Xunit.Assert.Equal(1, (INT)("index_join_right")->RecNo())

        hits := SqlOptimizationCount("IndexJoinCacheHits")
        SELECT lhs.LeftName FROM index_join_left lhs ;
            JOIN index_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T. ;
            WHERE CountSqlExpression(lhs.JoinId) = 1
        VerifyTable(3, "Volatile WHERE keeps fresh probes", TRUE)
        ("index_join_left")->DbSetFilter("LeftName <> 'Left C'")
        SELECT lhs.LeftName FROM index_join_left lhs ;
            JOIN index_join_right rhs ON lhs.JoinId = rhs.JoinId AND rhs.Active = .T.
        VerifyTable(4, "An outer filter keeps fresh probes without restricting SQL rows", TRUE)
        Xunit.Assert.Equal(hits, SqlOptimizationCount("IndexJoinCacheHits"))
    FINALLY
        SET DELETED (previousDeleted)
        IF Used("index_join_left")
            USE IN index_join_left
        ENDIF
        IF Used("index_join_right")
            USE IN index_join_right
        ENDIF
    END TRY
    RETURN

FUNCTION TestLeftOuterJoin() AS VOID
    CREATE CURSOR outer_left (Id I, LeftName C(20))
    CREATE CURSOR outer_right (Id I, RightName C(20), Active L)
    CREATE CURSOR outer_empty (Id I, RightName C(20))
    CREATE CURSOR outer_no_left (Id I, LeftName C(20))
    CREATE CURSOR outer_detail (Id I, DetailName C(20))
    CREATE CURSOR outer_inner (Id I, InnerName C(20))
    CREATE CURSOR outer_group_left (Id I)
    CREATE CURSOR outer_group_middle (Id I)
    CREATE CURSOR outer_group_right (Id I)

    INSERT INTO outer_left VALUES (1, "left one")
    INSERT INTO outer_left VALUES (2, "left two")
    INSERT INTO outer_left VALUES (3, "left three")
    INSERT INTO outer_right VALUES (1, "right one a", .T.)
    INSERT INTO outer_right VALUES (1, "right one b", .T.)
    INSERT INTO outer_right VALUES (2, "right two inactive", .F.)
    INSERT INTO outer_right VALUES (4, "right four", .F.)
    INSERT INTO outer_detail VALUES (1, "detail one")
    INSERT INTO outer_detail VALUES (2, "detail two")
    INSERT INTO outer_inner VALUES (1, "inner one")
    INSERT INTO outer_inner VALUES (3, "inner three")
    INSERT INTO outer_group_left VALUES (1)
    INSERT INTO outer_group_left VALUES (2)
    INSERT INTO outer_group_left VALUES (3)
    INSERT INTO outer_group_middle VALUES (1)
    INSERT INTO outer_group_middle VALUES (2)
    INSERT INTO outer_group_right VALUES (2)
    INSERT INTO outer_group_right VALUES (3)

    // ON filtering must not discard preserved left rows. Matching right duplicates remain distinct.
    LOCAL hashJoinCount := SqlOptimizationCount("HashJoins") AS INT
    VAR streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT l.Id, r.RightName ;
        FROM outer_left l ;
        LEFT OUTER JOIN outer_right r ON l.Id = r.Id AND r.Active = .T. ;
        ORDER BY l.Id, r.RightName
    VerifySqlOptimization("HashJoins", hashJoinCount)
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(4, "LEFT JOIN should preserve unmatched rows and matching duplicates", TRUE, ;
        { {1, "right one a"}, {1, "right one b"}, {2, NULL}, {3, NULL} } )

    streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT TOP 1 l.Id, r.RightName FROM outer_left l LEFT JOIN outer_right r ON l.Id = r.Id ORDER BY l.Id
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(2, "LEFT JOIN retains cutoff ties in source order", TRUE, ;
        {{1, "right one a"}, {1, "right one b"}})

    streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT DISTINCT r.Id FROM outer_left l LEFT JOIN outer_right r ON l.Id = r.Id AND r.Active = .T.
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(2, "DISTINCT collapses duplicate matches and unmatched rows", TRUE, {{1}, {NULL}})

    streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT r.Id, COUNT(*) AS RowCount, COUNT(r.Id) AS MatchCount FROM outer_left l ;
        LEFT JOIN outer_right r ON l.Id = r.Id AND r.Active = .T. GROUP BY r.Id ORDER BY r.Id
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(2, "Unmatched rows form a single NULL group", TRUE, {{NULL, 2, 0}, {1, 2, 2}})

    streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT l.Id, r.Id, r.RightName ;
        FROM outer_left l RIGHT JOIN outer_right r ON l.Id = r.Id ;
        ORDER BY r.Id, r.RightName
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(4, "RIGHT JOIN SELECT should preserve right rows, duplicates, and unmatched rows", TRUE, ;
        { {1, 1, "right one a"}, {1, 1, "right one b"}, ;
          {2, 2, "right two inactive"}, {NULL, 4, "right four"} } )

    streams := SqlOptimizationCount("StreamingOuterJoins")
    hashJoinCount := SqlOptimizationCount("HashJoins")
    SELECT l.Id, r.Id, r.RightName ;
        FROM outer_left l FULL OUTER JOIN outer_right r ON l.Id = r.Id
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifySqlOptimization("HashJoins", hashJoinCount)
    VerifyTable(5, "FULL JOIN SELECT should preserve unmatched rows on both sides and duplicate matches", TRUE, ;
        { {1, 1, "right one a"}, {1, 1, "right one b"}, ;
          {2, 2, "right two inactive"}, {3, NULL, NULL}, {NULL, 4, "right four"} } )

    streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT l.Id, r.Id FROM outer_left l FULL JOIN outer_right r ON l.Id = r.Id AND r.Active = .T. ;
        WHERE l.Id IS NULL OR r.Id IS NULL
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(4, "Only ON rejections can reappear as unmatched rows", TRUE, ;
        {{2, NULL}, {3, NULL}, {NULL, 2}, {NULL, 4}})

    streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT l.Id, r.Id FROM outer_left l FULL JOIN outer_left r ON l.Id < r.Id
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(5, "FULL self-join scan preserves pair order and clears each alias's NULL state", TRUE, ;
        {{1, 2}, {1, 3}, {2, 3}, {3, NULL}, {NULL, 1}})

    streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT l.Id, e.Id, e.RightName ;
        FROM outer_left l FULL OUTER JOIN outer_empty e ON l.Id = e.Id
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(3, "FULL JOIN SELECT should preserve the left side when the right input is empty", TRUE, ;
        { {1, NULL, NULL}, {2, NULL, NULL}, {3, NULL, NULL} } )

    streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT l.Id, r.Id, r.RightName ;
        FROM outer_no_left l FULL OUTER JOIN outer_right r ON l.Id = r.Id ;
        ORDER BY r.Id, r.RightName
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(4, "FULL JOIN SELECT should preserve the right side when the left input is empty", TRUE, ;
        { {NULL, 1, "right one a"}, {NULL, 1, "right one b"}, ;
          {NULL, 2, "right two inactive"}, {NULL, 4, "right four"} } )

    SELECT l.Id, e.Id FROM outer_left l RIGHT JOIN outer_empty e ON l.Id = e.Id
    VerifyTable(0, "RIGHT JOIN omits left misses when the right side is empty", TRUE)

    // A WHERE predicate on the nullable side applies after NULL extension.
    SELECT l.Id, r.RightName ;
        FROM outer_left l ;
        LEFT JOIN outer_right r ON l.Id = r.Id ;
        WHERE r.Active = .T. ;
        ORDER BY l.Id, r.RightName
    VerifyTable(2, "WHERE on the nullable side should filter unmatched rows", TRUE, ;
        { {1, "right one a"}, {1, "right one b"} } )

    streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT l.Id, r.Id FROM outer_left l LEFT JOIN outer_right r ON l.Id = r.Id ;
        WHERE r.Id IS NULL OR r.Active = .F.
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(2, "Rejecting all matches in WHERE must not create a NULL row", TRUE, {{2, 2}, {3, NULL}})

    // The internal NULL-extension row is not a real ON candidate when ON is true for every input pair.
    streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT l.Id, r.RightName ;
        FROM outer_left l ;
        LEFT JOIN outer_right r ON l.Id > 0
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(12, "LEFT JOIN should not expose its synthetic row when real matches exist", TRUE)

    // An empty right input still yields one NULL-extended row per left row.
    streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT l.Id, e.RightName ;
        FROM outer_left l ;
        LEFT JOIN outer_empty e ON l.Id = e.Id ;
        ORDER BY l.Id
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(3, "LEFT JOIN to an empty table should preserve every left row", TRUE, ;
        { {1, NULL}, {2, NULL}, {3, NULL} } )

    streams := SqlOptimizationCount("StreamingOuterJoins")
    SELECT l.Id, e.RightName ;
        FROM outer_no_left l ;
        LEFT JOIN outer_empty e ON l.Id = e.Id
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifyTable(0, "LEFT JOIN with an empty preserved side should return no rows", TRUE)

    // Chained outer joins retain the accumulated left side at each stage.
    hashJoinCount := SqlOptimizationCount("HashJoins")
    SELECT l.Id, r.RightName, d.DetailName ;
        FROM outer_left l ;
        LEFT JOIN outer_right r ON l.Id = r.Id AND r.Active = .T. ;
        LEFT OUTER JOIN outer_detail d ON l.Id = d.Id ;
        ORDER BY l.Id, r.RightName
    VerifySqlOptimization("HashJoins", hashJoinCount)
    VerifyTable(4, "Chained LEFT JOIN should preserve NULL-extended combinations", TRUE, ;
        { {1, "right one a", "detail one"}, ;
          {1, "right one b", "detail one"}, ;
          {2, NULL, "detail two"}, ;
          {3, NULL, NULL} } )

    // Parentheses preserve the RIGHT JOIN result as the right operand of the
    // outer LEFT JOIN. Flattening these joins changes which rows survive.
    SELECT l.Id, m.Id, r.Id ;
        FROM outer_group_left l ;
        LEFT JOIN (outer_group_middle m RIGHT JOIN outer_group_right r ON m.Id = r.Id) ;
            ON l.Id = r.Id ;
        ORDER BY l.Id
    VerifyTable(3, "Grouped LEFT/RIGHT joins should preserve the parenthesized join tree", TRUE, ;
        { {1, NULL, NULL}, {2, 2, 2}, {3, NULL, 3} } )

    SELECT l.Id, r.RightName, d.DetailName ;
        FROM outer_left l ;
        LEFT JOIN outer_right r ON l.Id = r.Id AND r.Active = .T. ;
        CROSS JOIN outer_detail d
    VerifyTable(8, "CROSS JOIN after LEFT JOIN should retain all produced combinations", TRUE)

    // An INNER JOIN after LEFT JOIN filters rows only at its own stage.
    SELECT l.Id, r.RightName, i.InnerName ;
        FROM outer_left l ;
        LEFT JOIN outer_right r ON l.Id = r.Id AND r.Active = .T. ;
        INNER JOIN outer_inner i ON l.Id = i.Id ;
        ORDER BY l.Id, r.RightName
    VerifyTable(3, "LEFT JOIN followed by INNER JOIN should preserve join order semantics", TRUE, ;
        { {1, "right one a", "inner one"}, ;
          {1, "right one b", "inner one"}, ;
          {3, NULL, "inner three"} } )

    // VFP9 reads a work-area's entry record when a LEFT JOIN ON expression
    // references an alias from an earlier comma group.
    outer_left->DbGoto(3)
    SELECT a.Id, c.Id ;
        FROM outer_left a, outer_right b ;
        LEFT JOIN outer_inner c ON a.Id = c.Id ;
        ORDER BY a.Id, b.Id
    VerifyTable(12, "Out-of-group LEFT JOIN references should use the source work-area entry record", TRUE, ;
        { {1, 3}, {1, 3}, {1, 3}, {1, 3}, {2, 3}, {2, 3}, {2, 3}, {2, 3}, ;
          {3, 3}, {3, 3}, {3, 3}, {3, 3} } )

    outer_left->DbGoto(1)
    SELECT a.Id, c.Id ;
        FROM outer_left a, outer_right b ;
        LEFT JOIN outer_inner c ON a.Id = c.Id ;
        ORDER BY a.Id, b.Id
    VerifyTable(12, "Out-of-group LEFT JOIN references should follow a changed source work-area record", TRUE, ;
        { {1, 1}, {1, 1}, {1, 1}, {1, 1}, {2, 1}, {2, 1}, {2, 1}, {2, 1}, ;
          {3, 1}, {3, 1}, {3, 1}, {3, 1} } )

    // Disabling the compatibility switch restores row-wise X# evaluation.
    LOCAL compatibilitySwitch := EmbeddedSqlRuntimeOptions.DisableOutOfScopeJoinWorkAreaCompatibilitySwitch AS STRING
    LOCAL compatibilitySwitchWasSet := AppContext.TryGetSwitch(compatibilitySwitch, OUT VAR previousCompatibilitySwitch) AS LOGIC
    TRY
        AppContext.SetSwitch(compatibilitySwitch, TRUE)
        outer_left->DbGoto(3)
        SELECT a.Id, c.Id ;
            FROM outer_left a, outer_right b ;
            LEFT JOIN outer_inner c ON a.Id = c.Id ;
            ORDER BY a.Id, b.Id
        VerifyTable(12, "Disabling work-area compatibility should restore row-wise ON evaluation", TRUE, ;
            { {1, 1}, {1, 1}, {1, 1}, {1, 1}, {2, NULL}, {2, NULL}, {2, NULL}, {2, NULL}, ;
              {3, 3}, {3, 3}, {3, 3}, {3, 3} } )
    FINALLY
        AppContext.SetSwitch(compatibilitySwitch, IIF(compatibilitySwitchWasSet, previousCompatibilitySwitch, FALSE))
    END TRY

    SELECT outer_right
    INDEX ON Id TAG activeids FOR Active
    OrdSetFocus(0)
    streams := SqlOptimizationCount("StreamingOuterJoins")
    hashJoinCount := SqlOptimizationCount("HashJoins")
    VAR indexJoins := SqlOptimizationCount("IndexJoins")
    SELECT l.Id, COUNT(*) AS RowCount, COUNT(r.Id) AS RightRows FROM outer_left l ;
        FULL JOIN outer_right r ON l.Id = r.Id GROUP BY l.Id ORDER BY l.Id
    VerifySqlOptimization("StreamingOuterJoins", streams)
    VerifySqlOptimization("HashJoins", hashJoinCount)
    Xunit.Assert.Equal(indexJoins, SqlOptimizationCount("IndexJoins"))
    VerifyTable(4, "An incomplete tag must not hide matches or split the NULL groups", TRUE, ;
        {{NULL, 1, 1}, {1, 2, 2}, {2, 1, 1}, {3, 1, 0}})

    USE IN outer_left
    USE IN outer_right
    USE IN outer_empty
    USE IN outer_no_left
    USE IN outer_detail
    USE IN outer_inner
    USE IN outer_group_left
    USE IN outer_group_middle
    USE IN outer_group_right
    RETURN

FUNCTION TestCommaAndGroupedOuterJoins() AS VOID
    TRY
        SET DELETED OFF

        // 1. Comma + RIGHT JOIN precedence: a is NOT NULL-extended when c has no match in b.
        CREATE CURSOR cj_a (Id I, Tag I)
        CREATE CURSOR cj_b (Id I, Val I)
        CREATE CURSOR cj_c (Id I, Bid I)
        CREATE CURSOR cj_empty (Id I, Val I)
        INSERT INTO cj_a VALUES (10, 0)
        INSERT INTO cj_a VALUES (20, 0)
        INSERT INTO cj_b VALUES (1, 100)
        INSERT INTO cj_b VALUES (2, 200)
        INSERT INTO cj_c VALUES (1, 1)
        INSERT INTO cj_c VALUES (3, 99) // unmatched in b

        SELECT a.Id, b.Id, c.Id FROM cj_a a, cj_b b RIGHT JOIN cj_c c ON b.Id = c.Bid ;
            ORDER BY a.Id, c.Id INTO CURSOR cj_res
        VerifyTable(4, "Comma + RIGHT JOIN must cross every row of a with RIGHT JOIN (b, c) without NULL-extending a", TRUE, ;
            { {10, 1, 1}, {10, NULL, 3}, {20, 1, 1}, {20, NULL, 3} })

        // Empty earlier comma source produces 0 rows (never NULL-extended).
        SELECT a.Id, b.Id, c.Id FROM cj_empty a, cj_b b RIGHT JOIN cj_c c ON b.Id = c.Bid INTO CURSOR cj_res
        VerifyTable(0, "Empty comma source before RIGHT JOIN must produce 0 rows", TRUE)

        // Comma + FULL JOIN: a is never NULL-extended; b and c are independently NULL-extended.
        SELECT a.Id, b.Id, c.Id FROM cj_a a, cj_b b FULL OUTER JOIN cj_c c ON b.Id = c.Bid ;
            ORDER BY a.Id, b.Id, c.Id INTO CURSOR cj_res
        VerifyTable(6, "Comma + FULL JOIN must preserve a on every row while NULL-extending b and c independently", TRUE, ;
            { {10, NULL, 3}, {10, 1, 1}, {10, 2, NULL}, {20, NULL, 3}, {20, 1, 1}, {20, 2, NULL} })

        // Explicit parentheses (a, b) RIGHT JOIN c DO NULL-extend both a and b.
        SELECT a.Id, b.Id, c.Id FROM (cj_a a, cj_b b) RIGHT JOIN cj_c c ON b.Id = c.Bid ;
            ORDER BY a.Id, c.Id INTO CURSOR cj_res
        VerifyTable(3, "Explicitly parenthesized (a, b) RIGHT JOIN c must NULL-extend both a and b", TRUE, ;
            { {NULL, NULL, 3}, {10, 1, 1}, {20, 1, 1} })

        // UPDATE targeting earlier comma source a with a later RIGHT JOIN must be allowed (a is not nullable!).
        UPDATE cj_a SET Tag = NVL(b.Val, c.Id) FROM cj_a, cj_b b RIGHT JOIN cj_c c ON b.Id = c.Bid ;
            WHERE c.Id = 3
        Xunit.Assert.Equal(2, (INT)_TALLY)
        ("cj_a")->DbGoto(1); Xunit.Assert.Equal(3, (INT)("cj_a")->FieldGet(2))
        ("cj_a")->DbGoto(2); Xunit.Assert.Equal(3, (INT)("cj_a")->FieldGet(2))

        // 2. Expanded grouped-join tree coverage: empty operands, duplicate keys, deeper 4-table tree,
        //    expressions/aggregates/SELECT */correlated subqueries over zero-copy NULL-extended columns.
        CREATE CURSOR gt_a (Id I, Amt I)
        CREATE CURSOR gt_b (Id I, Aid I, Amt I)
        CREATE CURSOR gt_c (Id I, Cid I)
        CREATE CURSOR gt_d (Id I, Cid I, Bonus I)
        INSERT INTO gt_a VALUES (1, 10)
        INSERT INTO gt_a VALUES (2, 20)
        INSERT INTO gt_a VALUES (3, 30)
        INSERT INTO gt_b VALUES (10, 1, 5)
        INSERT INTO gt_b VALUES (11, 1, 7) // duplicate Aid = 1
        INSERT INTO gt_c VALUES (1, 1)
        INSERT INTO gt_c VALUES (2, 2)
        INSERT INTO gt_d VALUES (1, 1, 100)
        INSERT INTO gt_d VALUES (3, 3, 300) // unmatched in c

        // 4-table parenthesized tree: (a LEFT JOIN b) INNER JOIN (c RIGHT JOIN d)
        SELECT a.Id, b.Id, c.Id, d.Bonus ;
            FROM (gt_a a LEFT JOIN gt_b b ON a.Id = b.Aid) ;
                 INNER JOIN (gt_c c RIGHT JOIN gt_d d ON c.Cid = d.Cid) ON a.Id = d.Cid ;
            ORDER BY a.Id, b.Id INTO CURSOR cj_res
        VerifyTable(3, "4-table parenthesized join tree must handle duplicates and NULL extensions on both sides", TRUE, ;
            { {1, 10, 1, 100}, {1, 11, 1, 100}, {3, NULL, NULL, 300} })

        // Empty operands inside grouped join tree.
        SELECT a.Id, e.Id, d.Bonus ;
            FROM gt_a a LEFT JOIN (cj_empty e RIGHT JOIN gt_d d ON e.Id = d.Cid) ON a.Id = d.Cid ;
            ORDER BY a.Id INTO CURSOR cj_res
        VerifyTable(3, "Grouped join with empty middle operand must NULL-extend middle and unmatched right", TRUE, ;
            { {1, NULL, 100}, {2, NULL, NULL}, {3, NULL, 300} })

        SELECT a.Id, b.Id, e.Id ;
            FROM gt_a a LEFT JOIN (gt_b b INNER JOIN cj_empty e ON b.Aid = e.Id) ON a.Id = b.Aid ;
            ORDER BY a.Id INTO CURSOR cj_res
        VerifyTable(3, "Grouped LEFT JOIN against empty inner subtree must preserve all left rows with NULLs", TRUE, ;
            { {1, NULL, NULL}, {2, NULL, NULL}, {3, NULL, NULL} })

        // Expressions, aggregates, GROUP BY, and correlated subqueries (both decorrelated and per-row) over NULL-extended columns.
        SELECT a.Id, COUNT(b.Id) AS MatchCnt, SUM(b.Amt) AS TotalAmt, NVL(SUM(b.Amt), -1) AS SafeAmt ;
            FROM gt_a a LEFT JOIN gt_b b ON a.Id = b.Aid ;
            GROUP BY a.Id ORDER BY a.Id INTO CURSOR cj_res
        VerifyTable(3, "Aggregates over zero-copy LEFT JOIN must treat NULL-extended columns as NULL", TRUE, ;
            { {1, 2, 12, 12}, {2, 0, NULL, -1}, {3, 0, NULL, -1} })

        SELECT * FROM gt_a a LEFT JOIN gt_b b ON a.Id = b.Aid ORDER BY a.Id, b.Id INTO CURSOR cj_res
        VerifyTable(4, "SELECT * over zero-copy LEFT JOIN must expose NULLs for unmatched rows", TRUE, ;
            { {1, 10, 10, 1, 5}, {1, 10, 11, 1, 7}, {2, 20, NULL, NULL, NULL}, {3, 30, NULL, NULL, NULL} })

        // Per-row inequality-correlated EXISTS referencing a NULL-extended outer column.
        SELECT a.Id FROM gt_a a LEFT JOIN gt_b b ON a.Id = b.Aid ;
            WHERE EXISTS (SELECT 1 FROM gt_d d WHERE d.Bonus > b.Amt) ;
            ORDER BY a.Id INTO CURSOR cj_res
        VerifyTable(2, "Per-row correlated EXISTS over NULL-extended outer column must treat NULL comparison as false", TRUE, ;
            { {1}, {1} })

        // Chained LEFT JOIN where step 2 joins on step 1's NULL-extended column.
        SELECT a.Id, b.Id, d.Bonus ;
            FROM gt_a a LEFT JOIN gt_b b ON a.Id = b.Aid LEFT JOIN gt_d d ON b.Aid = d.Cid ;
            ORDER BY a.Id, b.Id INTO CURSOR cj_res
        VerifyTable(4, "Chained LEFT JOIN on a NULL-extended column must not match when intermediate side is NULL", TRUE, ;
            { {1, 10, 100}, {1, 11, 100}, {2, NULL, NULL}, {3, NULL, NULL} })
    FINALLY
        FOREACH VAR aliasName IN <STRING>{"cj_a", "cj_b", "cj_c", "cj_empty", "cj_res", "gt_a", "gt_b", "gt_c", "gt_d"}
            IF Used(aliasName)
                DbCloseArea(aliasName)
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestRefactoringRegressions() AS VOID
    // 1. FieldInTable must not falsely claim missing unqualified identifiers
    //    belong to the currently selected work area.
    CREATE CURSOR reg_active (Id I, Name C(10))
    INSERT INTO reg_active VALUES (1, "alpha")
    DbSelectArea("reg_active")
    VAR activeAliases := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
    activeAliases["REG_ACTIVE"] := "REG_ACTIVE"
    VAR missingExpr := ParseSqlExpressionForTest("MissingField")
    VAR missingDeps := missingExpr:GetTableDependencies(activeAliases)
    IF missingDeps:Count != 0
        USE IN reg_active
        THROW Exception{"FieldInTable falsely matched missing identifier against the active work area"}
    ENDIF
    VAR resolvedMissing := missingExpr:ToResolvedString(activeAliases)
    IF resolvedMissing != "MissingField"
        USE IN reg_active
        THROW Exception{"Missing unqualified identifier should stay unqualified, got: " + resolvedMissing}
    ENDIF
    USE IN reg_active

    // 2. ALTER TABLE DROP COLUMN should use token matching so a string literal
    //    in an index expression does not block dropping an unrelated column.
    LOCAL alterDir := System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), ;
        "xs_sql_reg_" + System.Guid.NewGuid():ToString("N")) AS STRING
    System.IO.Directory.CreateDirectory(alterDir)
    LOCAL alterTablePath := System.IO.Path.Combine(alterDir, "reg_alter.dbf") AS STRING
    TRY
        CREATE TABLE (alterTablePath) (Id I, Note C(10), Extra C(10))
        INSERT INTO reg_alter VALUES (1, "first", "x")
        DbSelectArea("reg_alter")
        IF !DbCreateOrder("TagLit", System.IO.Path.ChangeExtension(alterTablePath, ".cdx"), ;
                          "IIF(Id > 0, 'EXTRA', 'NONE')")
            THROW Exception{"Could not create literal-expression index for ALTER TABLE regression test"}
        ENDIF
        ALTER TABLE reg_alter DROP COLUMN Extra
        IF FieldPos("Extra") != 0
            THROW Exception{"ALTER TABLE DROP COLUMN Extra should succeed when EXTRA appears only inside a string literal"}
        ENDIF

        IF !DbCreateOrder("TagNote", System.IO.Path.ChangeExtension(alterTablePath, ".cdx"), "Note")
            THROW Exception{"Could not create Note index for ALTER TABLE regression test"}
        ENDIF
        LOCAL droppedIndexedColumn := FALSE AS LOGIC
        TRY
            ALTER TABLE reg_alter DROP COLUMN Note
            droppedIndexedColumn := TRUE
        CATCH AS Exception
            droppedIndexedColumn := FALSE
        END TRY
        IF droppedIndexedColumn
            THROW Exception{"ALTER TABLE DROP COLUMN Note should still reject columns referenced by an index key"}
        ENDIF
    FINALLY
        IF Used("reg_alter")
            USE IN reg_alter
        ENDIF
        IF System.IO.Directory.Exists(alterDir)
            System.IO.Directory.Delete(alterDir, TRUE)
        ENDIF
    END TRY

    // 3. UNION deduplication with HashSet + SqlUnionRowComparer across mixed
    //    numeric types, NULLs, and ORDER BY.
    CREATE CURSOR reg_u1 (Id N(5) NULL, Label C(15) NULL)
    CREATE CURSOR reg_u2 (Id I NULL, Label C(15) NULL)
    FOR LOCAL n := 1 AS INT TO 40
        INSERT INTO reg_u1 VALUES (n, "Item" + AllTrim(Str(n)))
        INSERT INTO reg_u2 VALUES (n + 20, "Item" + AllTrim(Str(n + 20)))
    NEXT
    INSERT INTO reg_u1 VALUES (NULL, NULL)
    INSERT INTO reg_u2 VALUES (NULL, NULL)

    SELECT Id, Label FROM reg_u1 UNION SELECT Id, Label FROM reg_u2 ORDER BY Id INTO CURSOR reg_union_out
    // 1..40 U 21..60 = 60 distinct numeric rows + 1 deduplicated NULL row = 61 rows
    VerifyTable(61, "UNION should deduplicate overlapping cross-type numeric, padded string, and NULL rows", TRUE)
    USE IN reg_u1
    USE IN reg_u2

    // 4. UPDATE with FROM indexing and arithmetic wrapping a correlated scalar subquery.
    CREATE CURSOR reg_upd_tgt (Id I, Score N(10, 2))
    CREATE CURSOR reg_upd_src (Id I, Bonus N(10, 2))
    FOR LOCAL n := 1 AS INT TO 25
        INSERT INTO reg_upd_tgt VALUES (n, n * 10)
        IF n % 2 == 0
            INSERT INTO reg_upd_src VALUES (n, n * 1.5)
        ENDIF
    NEXT

    UPDATE reg_upd_tgt ;
        SET Score = (SELECT s.Bonus FROM reg_upd_src s WHERE s.Id = reg_upd_tgt.Id) + 100 ;
        WHERE Id = 4
    SELECT Score FROM reg_upd_tgt WHERE Id = 4 INTO CURSOR reg_upd_check1
    VerifyTable(1, "UPDATE SET arithmetic wrapping correlated scalar subquery should evaluate without per-row MCompile", TRUE, { {106.00} })

    UPDATE reg_upd_tgt ;
        SET Score = reg_upd_tgt.Score + reg_upd_src.Bonus ;
        FROM reg_upd_tgt INNER JOIN reg_upd_src ON reg_upd_tgt.Id = reg_upd_src.Id ;
        WHERE reg_upd_tgt.Id = 6
    SELECT Score FROM reg_upd_tgt WHERE Id = 6 INTO CURSOR reg_upd_check2
    VerifyTable(1, "UPDATE FROM indexed sourceRows should apply exact target-row updates", TRUE, { {69.00} })

    USE IN reg_upd_tgt
    USE IN reg_upd_src

    // 5. Reuse the parsed query across a failed execution and a change to both sources.
    CREATE CURSOR reg_reuse_a (Id I, GroupId I)
    CREATE CURSOR reg_reuse_b (GroupId I, Val I)
    INSERT INTO reg_reuse_a VALUES (1, 10)
    INSERT INTO reg_reuse_a VALUES (2, 20)
    INSERT INTO reg_reuse_b VALUES (10, 100)
    INSERT INTO reg_reuse_b VALUES (20, 200)

    VAR reusableQuery := XSharp.VFP.FoxEmbeddedSQL.ParseSqlSelect( ;
        "SELECT a.Id, (SELECT b.Val FROM reg_reuse_b b WHERE b.GroupId = a.GroupId) + 5 AS Total " + ;
        "FROM reg_reuse_a a WHERE a.GroupId IN (SELECT b.GroupId FROM reg_reuse_b b) ORDER BY a.Id INTO CURSOR reg_reuse_out")
    XSharp.VFP.FoxEmbeddedSQL.ExecuteSelect(reusableQuery)
    VerifyTable(2, "First execution of parsed subquery AST should return expected rows", TRUE, { {1, 105}, {2, 205} })

    INSERT INTO reg_reuse_b VALUES (20, 300)
    VAR failure := Xunit.Assert.ThrowsAny<Exception>({ => XSharp.VFP.FoxEmbeddedSQL.ExecuteSelect(reusableQuery) })
    Xunit.Assert.Contains("more than one record", failure:Message)
    Xunit.Assert.False(Used("reg_reuse_out"))
    VAR membership := (SqlSubqueryExpressionContext)reusableQuery:WhereClause
    Xunit.Assert.False(membership:IsPrepared)
    Xunit.Assert.Null(membership:Values)

    UPDATE reg_reuse_b SET GroupId = 30 WHERE Val = 300
    INSERT INTO reg_reuse_a VALUES (3, 30)
    XSharp.VFP.FoxEmbeddedSQL.ExecuteSelect(reusableQuery)
    VerifyTable(3, "Retry should refresh both membership and scalar results", TRUE, {{1, 105}, {2, 205}, {3, 305}})

    USE IN reg_reuse_a
    USE IN reg_reuse_b
    RETURN

FUNCTION TestVfp9SelectCoreAndClauses() AS VOID
    LOCAL previousAnsi := RuntimeState.GetValue<LOGIC>(Set.SqlAnsi) AS LOGIC
    TRY
        // 1. ORDER BY preserved on LEFT JOIN, grouped join, and 3-table hash join,
        //    plus ORDER BY ordinals, aliases, and NULL-first sorting.
        CREATE CURSOR v9_left (Id I, Tag C(5))
        CREATE CURSOR v9_right (Id I, RightVal C(6))
        CREATE CURSOR v9_third (Id I, Score I)
        INSERT INTO v9_left VALUES (3, "C")
        INSERT INTO v9_left VALUES (1, "A")
        INSERT INTO v9_left VALUES (2, "B")
        INSERT INTO v9_right VALUES (1, "R1")
        INSERT INTO v9_right VALUES (3, "R3")
        INSERT INTO v9_third VALUES (1, 10)
        INSERT INTO v9_third VALUES (3, 30)

        SELECT l.Id, r.RightVal FROM v9_left l LEFT JOIN v9_right r ON l.Id = r.Id ORDER BY l.Id DESC INTO CURSOR v9_lj_ord
        IF RecNo() != 1 .OR. _TALLY != 3
            THROW Exception{"SELECT LEFT JOIN should position at RecNo 1 and update _TALLY"}
        ENDIF
        VerifyFieldNullability("v9_lj_ord", "RightVal", TRUE, "LEFT JOIN non-nullable right column must become nullable in result")
        VerifyTable(3, "LEFT JOIN must preserve ORDER BY DESC", TRUE, {{3, "R3"}, {2, NULL}, {1, "R1"}})

        SELECT l.Id, r.RightVal, t.Score FROM v9_left l ;
            INNER JOIN v9_right r ON l.Id = r.Id ;
            INNER JOIN v9_third t ON r.Id = t.Id ;
            ORDER BY t.Score DESC INTO CURSOR v9_3way_ord
        VerifyTable(2, "3-table flat hash join must preserve ORDER BY", TRUE, {{3, "R3", 30}, {1, "R1", 10}})

        SELECT l.Id, l.Id * 10 AS Scaled FROM v9_left l ORDER BY 2 DESC INTO CURSOR v9_ord_ordinal
        VerifyTable(3, "Non-aggregate ORDER BY ordinal should sort by projected column", TRUE, {{3, 30}, {2, 20}, {1, 10}})

        SELECT l.Id, l.Id * 10 AS Scaled FROM v9_left l ORDER BY Scaled ASC INTO CURSOR v9_ord_alias
        VerifyTable(3, "Non-aggregate ORDER BY alias should sort by projected column", TRUE, {{1, 10}, {2, 20}, {3, 30}})

        // 2. Self-replacing cursor, work-area preservation and DBI_ISTEMPORARY cleanup.
        CREATE CURSOR v9_self (Id I, Name C(10))
        INSERT INTO v9_self VALUES (1, "One")
        INSERT INTO v9_self VALUES (2, "Two")
        INSERT INTO v9_self VALUES (3, "Three")
        LOCAL selfArea := (DWORD)Select("v9_self") AS DWORD
        SELECT Id, Name FROM v9_self WHERE Id >= 2 ORDER BY Id INTO CURSOR v9_self READWRITE
        IF (DWORD)Select("v9_self") != selfArea .OR. _TALLY != 2 .OR. RecNo() != 1
            THROW Exception{"Self-replacing SELECT INTO CURSOR should preserve work area, _TALLY, and RecNo 1"}
        ENDIF
        LOCAL tempDbfPath := (STRING)("v9_self")->DbInfo(DBI_FULLPATH) AS STRING
        VerifyTable(2, "Self-replacing cursor should retain filtered rows", TRUE, {{2, "Two"}, {3, "Three"}})
        IF System.IO.File.Exists(tempDbfPath)
            THROW Exception{"Temporary SELECT cursor file should be deleted on close (DBI_ISTEMPORARY): " + tempDbfPath}
        ENDIF

        SELECT Id, Tag FROM v9_left ORDER BY Id INTO CURSOR v9_ro_cur
        LOCAL roArea := (DWORD)Select("v9_ro_cur") AS DWORD
        SELECT Id, Tag FROM v9_left WHERE Id <= 2 ORDER BY Id INTO CURSOR v9_ro_cur
        IF (DWORD)Select("v9_ro_cur") != roArea
            THROW Exception{"Replacing a read-only INTO CURSOR should preserve its work-area number"}
        ENDIF
        LOCAL roTempPath := (STRING)("v9_ro_cur")->DbInfo(DBI_FULLPATH) AS STRING
        VerifyTable(2, "Replaced read-only cursor should contain new rows", TRUE, {{1, "A"}, {2, "B"}})
        IF System.IO.File.Exists(roTempPath)
            THROW Exception{"Read-only SELECT cursor temp file should be deleted on close: " + roTempPath}
        ENDIF

        // 3. IS [NOT] NULL, [NOT] LIKE, [NOT] BETWEEN, CAST, literals & escaped quotes.
        CREATE CURSOR v9_pred (Id I, Name C(15) NULL, Amt N(8,2) NULL)
        INSERT INTO v9_pred VALUES (1, "O'Brien", 15.50)
        INSERT INTO v9_pred VALUES (2, "Alpha_1", 25.00)
        INSERT INTO v9_pred VALUES (3, "Alpine", 50.00)
        INSERT INTO v9_pred VALUES (4, NULL, NULL)

        SELECT Id FROM v9_pred WHERE Name IS NULL INTO CURSOR v9_isnull
        VerifyTable(1, "IS NULL should match only NULL rows", TRUE, {{4}})

        SELECT Id FROM v9_pred WHERE Name IS NOT NULL AND Amt BETWEEN 15 AND 30 ORDER BY Id INTO CURSOR v9_between
        VerifyTable(2, "IS NOT NULL + BETWEEN should include endpoints and exclude NULLs", TRUE, {{1}, {2}})

        SELECT Id FROM v9_pred WHERE Amt NOT BETWEEN 20 AND 40 ORDER BY Id INTO CURSOR v9_not_between
        VerifyTable(2, "NOT BETWEEN should exclude NULLs (3VL)", TRUE, {{1}, {3}})

        SELECT Id FROM v9_pred WHERE Name LIKE 'Alp%' ORDER BY Id INTO CURSOR v9_like
        VerifyTable(2, "LIKE with % should match prefixes and exclude NULLs", TRUE, {{2}, {3}})

        SELECT Id FROM v9_pred WHERE Name LIKE "O'B%" INTO CURSOR v9_like_quote_inline
        VerifyTable(1, "Double-quoted LIKE pattern with apostrophe should match", TRUE, {{1}})

        PRIVATE quotedPattern := "'O''B%'"
        SELECT Id FROM v9_pred WHERE Name LIKE &quotedPattern INTO CURSOR v9_like_quote
        VerifyTable(1, "Doubled SQL single quotes should match apostrophes", TRUE, {{1}})

        SELECT Id FROM v9_pred WHERE Name NOT LIKE 'Alp%' ORDER BY Id INTO CURSOR v9_not_like
        VerifyTable(1, "NOT LIKE should exclude NULLs (3VL)", TRUE, {{1}})

        PRIVATE quotedLiteral := "'O''Brien'"
        SELECT Id, CAST(Amt AS I NULL) AS IntAmt, CAST(Name AS V(5) NULL) AS ShortName, ;
            1.5 AS DecLit, -5 AS NegLit, &quotedLiteral AS QuoteLit FROM v9_pred WHERE Id = 1 INTO CURSOR v9_cast
        VAR castSchema := DbStruct()
        VerifySchemaColumn(castSchema, 2, "I", 4, 0, TRUE)
        VerifySchemaColumn(castSchema, 3, "V", 5, 0, TRUE)
        VerifyTable(1, "CAST and literal/negative projections should produce exact values", TRUE, ;
            {{1, 15, "O'Bri", 1.5, -5, "O'Brien"}})

        CREATE CURSOR v9_cast_insert (Amount I, Kind C(1))
        INSERT INTO v9_cast_insert SELECT CAST(Amt AS I NULL), VARTYPE(Name) FROM ;
            (SELECT Id, Amt, Name FROM v9_pred WHERE Id = 1) typed
        INSERT INTO v9_cast_insert VALUES (CAST(15.75 AS I), VARTYPE(15.75))
        SELECT Amount, Kind FROM v9_cast_insert ORDER BY Amount, Kind INTO CURSOR v9_cast_insert_result
        VerifyTable(2, "SQL and FoxPro integer casts truncate fractional values", TRUE, {{15, "C"}, {15, "N"}})
        SELECT v9_pred
        Xunit.Assert.Equal("V9_PRED", Alias())
        Xunit.Assert.Equal(15, (INT)CAST(15.75 AS I))
        Xunit.Assert.Equal("N", VARTYPE(15.75))

        // 4. SET ANSI ON vs OFF string comparison in SQL = and IN.
        CREATE CURSOR v9_ansi (Id I, Code C(5))
        INSERT INTO v9_ansi VALUES (1, "AB")
        INSERT INTO v9_ansi VALUES (2, "ABC")
        INSERT INTO v9_ansi VALUES (3, "XYZ")

        RuntimeState.SetValue(Set.SqlAnsi, FALSE)
        SELECT Id FROM v9_ansi WHERE Code = 'AB' ORDER BY Id INTO CURSOR v9_ansi_off
        VerifyTable(2, "SET ANSI OFF should match prefix 'AB' against 'AB   ' and 'ABC  '", TRUE, {{1}, {2}})

        CREATE CURSOR v9_ansi_rhs (Rid I)
        INSERT INTO v9_ansi_rhs VALUES (9)
        VAR previousExact := Set(_SET_EXACT)
        TRY
            Set(_SET_EXACT, TRUE)
            SELECT v9_ansi.Id FROM v9_ansi, v9_ansi_rhs ;
                WHERE v9_ansi.Code = 'AB' AND v9_ansi_rhs.Rid = 9 ;
                ORDER BY v9_ansi.Id INTO CURSOR v9_ansi_join
            VerifyTable(2, "SQL join pruning must use SQL ANSI semantics even with SET EXACT ON", TRUE, {{1}, {2}})
        FINALLY
            Set(_SET_EXACT, previousExact)
        END TRY

        RuntimeState.SetValue(Set.SqlAnsi, TRUE)
        SELECT Id FROM v9_ansi WHERE Code = 'AB' ORDER BY Id INTO CURSOR v9_ansi_on
        VerifyTable(1, "SET ANSI ON should blank-pad 'AB' to match only 'AB   '", TRUE, {{1}})

        SELECT Id FROM v9_ansi WHERE Code IN ('AB', 'XYZ') ORDER BY Id INTO CURSOR v9_ansi_in
        VerifyTable(2, "SQL IN should respect SET ANSI ON", TRUE, {{1}, {3}})
        RuntimeState.SetValue(Set.SqlAnsi, previousAnsi)

        // 5. TOP nExpr [PERCENT] with VFP 9 tie-inclusion and validation.
        CREATE CURSOR v9_top (Id I, Score I)
        INSERT INTO v9_top VALUES (1, 100)
        INSERT INTO v9_top VALUES (2, 90)
        INSERT INTO v9_top VALUES (3, 90)
        INSERT INTO v9_top VALUES (4, 80)
        INSERT INTO v9_top VALUES (5, 70)

        SELECT TOP 2 Id, Score FROM v9_top ORDER BY Score DESC INTO CURSOR v9_top_ties
        VerifyTable(3, "TOP 2 ORDER BY should include rows tying on the 2nd sort key per VFP 9", TRUE, ;
            {{1, 100}, {2, 90}, {3, 90}})

        SELECT TOP 40 PERCENT Id, Score FROM v9_top ORDER BY Score DESC INTO CURSOR v9_top_pct
        VerifyTable(3, "TOP 40 PERCENT of 5 rows (=2) with tie at 90 should return 3 rows", TRUE, ;
            {{1, 100}, {2, 90}, {3, 90}})

        LOCAL invalidTopRejected := FALSE AS LOGIC
        TRY
            SELECT TOP 0 Id FROM v9_top ORDER BY Id INTO CURSOR v9_top_bad
        CATCH AS Exception
            invalidTopRejected := TRUE
        END TRY
        IF !invalidTopRejected
            THROW Exception{"TOP 0 should raise an error"}
        ENDIF

        // 6. Aggregates: DISTINCT, empty table, compound NULL-sensitive aggregate, apostrophes, ORDER BY ordinal.
        CREATE CURSOR v9_empty (Id I, Amt N(8,2) NULL)
        SELECT COUNT(*) AS Cnt, COUNT(*) + 1 AS CntPlus, SUM(Amt) AS SumAmt FROM v9_empty INTO CURSOR v9_empty_agg
        VerifyTable(1, "Empty-table aggregate without GROUP BY should return COUNT=0, COUNT+1=1, SUM=NULL", TRUE, ;
            {{0, 1, NULL}})

        SELECT COUNT(*) AS Cnt FROM v9_empty HAVING COUNT(*) = 0 INTO CURSOR v9_empty_hav
        VerifyTable(1, "HAVING COUNT(*) = 0 on empty table should match", TRUE, {{0}})

        CREATE CURSOR v9_agg (Grp C(10), Amt I NULL)
        INSERT INTO v9_agg VALUES ("O'Brien", 10)
        INSERT INTO v9_agg VALUES ("O'Brien", 10)
        INSERT INTO v9_agg VALUES ("O'Brien", 20)
        INSERT INTO v9_agg VALUES ("O'Brien", NULL)
        INSERT INTO v9_agg VALUES ("D'Angelo", -5)
        INSERT INTO v9_agg VALUES ("D'Angelo", 5)

        SELECT Grp, COUNT(DISTINCT Amt) AS DistCnt, SUM(DISTINCT Amt) AS DistSum ;
            FROM v9_agg GROUP BY Grp HAVING SUM(IIF(Amt > 0, Amt, 0)) > 15 ORDER BY 1 INTO CURSOR v9_dist_agg
        VerifyTable(1, "DISTINCT aggregates + compound HAVING SUM(IIF(...)) + apostrophe group keys should work cleanly", TRUE, ;
            {{"O'Brien", 2, 30}})

        // 7. UNION schema widening (C width, numeric precision, C+M -> M, nullability, derived table in UNION branch).
        CREATE CURSOR v9_u1 (Id I, Label C(4))
        CREATE CURSOR v9_u2 (Id N(10, 2) NULL, Label C(12) NULL)
        INSERT INTO v9_u1 VALUES (1, "Abcd")
        INSERT INTO v9_u2 VALUES (2.75, "LongerLabel!")
        INSERT INTO v9_u2 VALUES (NULL, NULL)

        SELECT Id, Label FROM v9_u1 UNION ALL SELECT Id, Label FROM v9_u2 ORDER BY Id INTO CURSOR v9_u_widen
        IF _TALLY != 3 .OR. RecNo() != 1
            THROW Exception{"UNION should set _TALLY and position at RecNo 1"}
        ENDIF
        VerifyFieldNullability("v9_u_widen", "Id", TRUE, "UNION should propagate nullability from branch 2")
        VerifyFieldNullability("v9_u_widen", "Label", TRUE, "UNION should propagate Label nullability from branch 2")
        VerifyTable(3, "UNION should widen numeric precision and character width across branches", TRUE, ;
            {{NULL, NULL}, {1.00, "Abcd"}, {2.75, "LongerLabel!"}})

        SELECT u.Id FROM (SELECT Id FROM v9_u1) u UNION ALL SELECT d.Id FROM (SELECT Id FROM v9_u1) d INTO CURSOR v9_u_derived
        VerifyTable(2, "UNION branches containing derived tables should materialize cleanly", TRUE, {{1}, {1}})

        // 8. 0-row INTO ARRAY sets _TALLY = 0 and leaves array untouched.
        _TALLY := 99
        SELECT Id FROM v9_empty INTO ARRAY v9_empty_arr
        IF _TALLY != 0
            THROW Exception{"0-row SELECT INTO ARRAY must set _TALLY to 0"}
        ENDIF
    FINALLY
        RuntimeState.SetValue(Set.SqlAnsi, previousAnsi)
        FOREACH VAR a IN <STRING>{"v9_left", "v9_right", "v9_third", "v9_self", "v9_ro_cur", ;
                                   "v9_pred", "v9_ansi", "v9_top", "v9_empty", "v9_agg", "v9_u1", "v9_u2"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN


FUNCTION TestSelectUDC() AS VOID
    CREATE CURSOR udc_source (Id I, Label C(10))
    INSERT INTO udc_source VALUES (1, "Alpha")
    INSERT INTO udc_source VALUES (2, "Beta")
    INSERT INTO udc_source VALUES (3, "Alpha")

    SELECT Id, Label FROM udc_source WHERE Id >= 2 ORDER BY Id INTO CURSOR udc_result
    VerifyTable(2, "SELECT command should project and filter rows", TRUE, {{2, "Beta"}, {3, "Alpha"}})

    SELECT DISTINCT Label FROM udc_source ORDER BY Label INTO CURSOR udc_result
    VerifyTable(2, "SELECT DISTINCT command should eliminate duplicates", TRUE, {{"Alpha"}, {"Beta"}})

    SELECT TOP 1 Id FROM udc_source ORDER BY Id DESC INTO CURSOR udc_result
    VerifyTable(1, "SELECT TOP command should respect sort order", TRUE, {{3}})
    RETURN

FUNCTION TestConvertAndSafetyGuards() AS VOID
    VAR savedCulture := System.Threading.Thread.CurrentThread:CurrentCulture
    TRY
        // 1. FoxEmbeddedSQL.Convert / INSERT into nullable, DateTime, Logic, Currency, Float->Int,
        //    and invariant decimal parsing under a comma-decimal culture (de-DE).
        System.Threading.Thread.CurrentThread:CurrentCulture := System.Globalization.CultureInfo{"de-DE"}

        CREATE CURSOR conv_tgt (Id I NULL, Amount N(10, 2) NULL, Price Y NULL, Active L NULL, Stamp T NULL, Label C(12) NULL)
        CREATE CURSOR conv_src (Id N(10, 2) NULL, Amount C(10) NULL, Price N(10, 2) NULL, Active C(4) NULL, Stamp T NULL, Label I NULL)
        LOCAL expectedStamp := System.DateTime{2026, 4, 15, 10, 30, 0} AS System.DateTime
        INSERT INTO conv_src VALUES (12.6, "45.75", 19.95, ".T.", expectedStamp, 777)
        INSERT INTO conv_src VALUES (NULL, NULL, NULL, NULL, NULL, NULL)

        INSERT INTO conv_tgt SELECT Id, Amount, Price, Active, Stamp, Label FROM conv_src
        Xunit.Assert.Equal(2, (INT)_TALLY)

        DbSelectArea("conv_tgt")
        DbGoto(1)
        Xunit.Assert.Equal(13, (INT)conv_tgt->Id)
        Xunit.Assert.Equal(45.75, (REAL8)conv_tgt->Amount, 2)
        Xunit.Assert.Equal(19.95m, (DECIMAL)(CURRENCY)conv_tgt->Price)
        Xunit.Assert.False((LOGIC)conv_tgt->Active)
        Xunit.Assert.Equal(expectedStamp, (System.DateTime)conv_tgt->Stamp)
        Xunit.Assert.Equal("         777", (STRING)conv_tgt->Label)

        DbGoto(2)
        Xunit.Assert.True(IsNull(conv_tgt->Id))
        Xunit.Assert.True(IsNull(conv_tgt->Amount))
        Xunit.Assert.True(IsNull(conv_tgt->Price))
        Xunit.Assert.True(IsNull(conv_tgt->Active))
        Xunit.Assert.True(IsNull(conv_tgt->Stamp))
        Xunit.Assert.True(IsNull(conv_tgt->Label))

        // INSERT FROM ARRAY into nullable columns with non-NULL and NULL values (previously returned NIL / threw NRE).
        LOCAL arrRow := { 9.4, "12.50", 3.25, "TRUE", expectedStamp, 42 } AS ARRAY
        INSERT INTO conv_tgt FROM ARRAY arrRow
        DbSelectArea("conv_tgt")
        DbGoBottom()
        Xunit.Assert.Equal(9, (INT)conv_tgt->Id)
        Xunit.Assert.Equal(12.50, (REAL8)conv_tgt->Amount, 2)
        Xunit.Assert.Equal(3.25m, (DECIMAL)(CURRENCY)conv_tgt->Price)
        Xunit.Assert.True((LOGIC)conv_tgt->Active)
        Xunit.Assert.Equal(expectedStamp, (System.DateTime)conv_tgt->Stamp)
        Xunit.Assert.Equal("42", AllTrim((STRING)conv_tgt->Label))

        LOCAL arrNullRow := { NULL, NULL, NULL, NULL, NULL, NULL } AS ARRAY
        INSERT INTO conv_tgt FROM ARRAY arrNullRow
        DbSelectArea("conv_tgt")
        DbGoBottom()
        Xunit.Assert.True(IsNull(conv_tgt->Id))
        Xunit.Assert.True(IsNull(conv_tgt->Label))

        // Direct FoxEmbeddedSQL.Convert edge cases: NULL input must not NRE; float-to-int must round cleanly.
        Xunit.Assert.True(IsNull(XSharp.VFP.FoxEmbeddedSQL.Convert(0, NULL)))
        Xunit.Assert.Equal(7, (INT)XSharp.VFP.FoxEmbeddedSQL.Convert(0, 6.8))
        Xunit.Assert.Equal(3.5, (REAL8)XSharp.VFP.FoxEmbeddedSQL.Convert(0.0, "3.5"), 2)
        Xunit.Assert.True((LOGIC)XSharp.VFP.FoxEmbeddedSQL.Convert(FALSE, ".T."))
        Xunit.Assert.Equal(expectedStamp, (System.DateTime)XSharp.VFP.FoxEmbeddedSQL.Convert(System.DateTime.MinValue, expectedStamp))

        // 2. Workarea restoration when ALTER TABLE fails before file swap.
        CREATE CURSOR guard_anchor (Id I)
        INSERT INTO guard_anchor VALUES (1)
        CREATE CURSOR guard_alt (Id I, Name C(10))
        INSERT INTO guard_alt VALUES (1, "One")

        DbSelectArea("guard_anchor")
        LOCAL anchorArea := Select() AS DWORD
        LOCAL alterFailed := FALSE AS LOGIC
        TRY
            ALTER TABLE guard_alt DROP COLUMN NonExistentCol
        CATCH AS Exception
            alterFailed := TRUE
        END TRY
        Xunit.Assert.True(alterFailed)
        Xunit.Assert.Equal(anchorArea, (DWORD)Select())

        // 3. Record lock release when INSERT fails mid-row (invalid field name in INSERT VALUES).
        CREATE CURSOR guard_lock (Id I, Name C(10))
        LOCAL insertFailed := FALSE AS LOGIC
        TRY
            INSERT INTO guard_lock (Id, MissingCol) VALUES (1, "X")
        CATCH AS Exception
            insertFailed := TRUE
        END TRY
        Xunit.Assert.True(insertFailed)
        DbSelectArea("guard_lock")
        Xunit.Assert.Equal(0, (INT)ALen(DbRLockList()))
    FINALLY
        System.Threading.Thread.CurrentThread:CurrentCulture := savedCulture
        FOREACH VAR a IN <STRING>{"conv_tgt", "conv_src", "guard_anchor", "guard_alt", "guard_lock"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestSelfJoinsAndSelfCorrelatedSubqueries(disableOptimizations AS LOGIC) AS VOID
    LOCAL diskAlias := "sj_disk_" + System.Guid.NewGuid():ToString("N"):Substring(0, 8) AS STRING
    LOCAL diskPath := System.IO.Path.Combine(SetDefault(), diskAlias + ".dbf") AS STRING
    TRY
        SET DELETED ON
        CREATE CURSOR sj_emp (Id I, MgrId I, Dept I, Sal I, Name C(12))
        INSERT INTO sj_emp VALUES (1, 0, 10, 100, "CEO")
        INSERT INTO sj_emp VALUES (2, 1, 10, 80, "VP")
        INSERT INTO sj_emp VALUES (3, 2, 10, 60, "Lead")
        INSERT INTO sj_emp VALUES (4, 2, 20, 90, "Eng1")
        INSERT INTO sj_emp VALUES (5, 4, 20, 50, "Eng2")

        DbSelectArea("sj_emp")
        Xunit.Assert.True(DbCreateOrder("IdTag",, "Id"))
        Xunit.Assert.True(DbCreateOrder("DeptTag",, "Dept"))
        OrdSetFocus(0)

        // 1. INNER self-join with join optimization.
        LOCAL joinsBefore := SqlOptimizationCount("HashJoins") + SqlOptimizationCount("IndexJoins") AS INT
        SELECT e.Id, e.Name, m.Name AS MgrName ;
            FROM sj_emp e ;
            INNER JOIN sj_emp m ON e.MgrId = m.Id ;
            ORDER BY e.Id ;
            INTO CURSOR sj_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("HashJoins") + SqlOptimizationCount("IndexJoins") > joinsBefore)
        ENDIF
        VerifyTable(4, "INNER self-join should pair each employee with their manager", FALSE, ;
            { {2, "VP", "CEO"}, {3, "Lead", "VP"}, {4, "Eng1", "VP"}, {5, "Eng2", "Eng1"} })

        // 2. LEFT OUTER self-join + nullability metadata (preserved side non-nullable, optional side nullable).
        SELECT e.Id, e.Name, m.Name AS MgrName ;
            FROM sj_emp e ;
            LEFT JOIN sj_emp m ON e.MgrId = m.Id ;
            ORDER BY e.Id ;
            INTO CURSOR sj_res
        DbSelectArea("sj_res")
        LOCAL resStruct := DbStruct() AS ARRAY
        Xunit.Assert.Equal(0, ((LONG)resStruct[2][6]) & (LONG)XSharp.RDD.Enums.DBFFieldFlags.Nullable)
        Xunit.Assert.NotEqual(0, ((LONG)resStruct[3][6]) & (LONG)XSharp.RDD.Enums.DBFFieldFlags.Nullable)
        VerifyTable(5, "LEFT self-join should NULL-extend only the optional side", FALSE, ;
            { {1, "CEO", NULL}, {2, "VP", "CEO"}, {3, "Lead", "VP"}, {4, "Eng1", "VP"}, {5, "Eng2", "Eng1"} })

        // 3. RIGHT and FULL self-joins.
        SELECT e.Id AS EmpId, m.Id AS MgrId ;
            FROM sj_emp e ;
            RIGHT JOIN sj_emp m ON e.MgrId = m.Id ;
            ORDER BY m.Id, e.Id ;
            INTO CURSOR sj_res
        VerifyTable(6, "RIGHT self-join should preserve managers without reports", FALSE, ;
            { {2, 1}, {3, 2}, {4, 2}, {NULL, 3}, {5, 4}, {NULL, 5} })

        SELECT e.Id AS EmpId, m.Id AS MgrId ;
            FROM sj_emp e ;
            FULL JOIN sj_emp m ON e.MgrId = m.Id ;
            ORDER BY e.Id, m.Id ;
            INTO CURSOR sj_res
        VerifyTable(7, "FULL self-join should preserve unmatched rows on both sides", FALSE, ;
            { {NULL, 3}, {NULL, 5}, {1, NULL}, {2, 1}, {3, 2}, {4, 2}, {5, 4} })

        // 4. 3-way comma self-join and grouped self-join.
        SELECT a.Name AS Emp, b.Name AS Mgr, c.Name AS GrandMgr ;
            FROM sj_emp a, sj_emp b, sj_emp c ;
            WHERE a.MgrId = b.Id AND b.MgrId = c.Id ;
            ORDER BY a.Id ;
            INTO CURSOR sj_res
        VerifyTable(3, "3-way comma self-join should resolve three independent workareas", FALSE, ;
            { {"Lead", "VP", "CEO"}, {"Eng1", "VP", "CEO"}, {"Eng2", "Eng1", "VP"} })

        SELECT a.Name AS Emp, b.Name AS Mgr, c.Name AS GrandMgr ;
            FROM (sj_emp a INNER JOIN sj_emp b ON a.MgrId = b.Id) ;
            LEFT JOIN sj_emp c ON b.MgrId = c.Id ;
            ORDER BY a.Id ;
            INTO CURSOR sj_res
        VerifyTable(4, "Grouped self-join should combine inner and outer self-join branches", FALSE, ;
            { {"VP", "CEO", NULL}, {"Lead", "VP", "CEO"}, {"Eng1", "VP", "CEO"}, {"Eng2", "Eng1", "VP"} })

        // 5. Alias wildcard and unaliased + aliased self-joins in both orders.
        SELECT e.Id, sj_emp.Name AS MgrName FROM sj_emp e INNER JOIN sj_emp ON e.MgrId = sj_emp.Id WHERE e.Id = 3 INTO CURSOR sj_res
        VerifyTable(1, "Aliased-left + unaliased-right self-join should stay independent", FALSE, { {3, "VP"} })

        SELECT sj_emp.Id, m.Name AS MgrName FROM sj_emp INNER JOIN sj_emp m ON sj_emp.MgrId = m.Id WHERE sj_emp.Id = 3 INTO CURSOR sj_res
        VerifyTable(1, "Unaliased-left + aliased-right self-join should stay independent", FALSE, { {3, "VP"} })

        SELECT e.*, m.Name AS MgrName FROM sj_emp e INNER JOIN sj_emp m ON e.MgrId = m.Id WHERE e.Id = 2 INTO CURSOR sj_res
        DbSelectArea("sj_res")
        Xunit.Assert.Equal(6, (INT)FCount())
        Xunit.Assert.Equal("VP", AllTrim((STRING)sj_res->Name))
        Xunit.Assert.Equal("CEO", AllTrim((STRING)sj_res->MgrName))

        // 6. Duplicate source aliases in same FROM must be rejected (both explicit and unaliased).
        LOCAL dupAliasRejected := FALSE AS LOGIC
        TRY
            SELECT a.Id FROM sj_emp a INNER JOIN sj_emp a ON a.Id = a.Id INTO CURSOR sj_dup
        CATCH ex AS Exception
            dupAliasRejected := ex:Message:Contains("Duplicate table alias")
        END TRY
        Xunit.Assert.True(dupAliasRejected)

        LOCAL dupUnaliasedRejected := FALSE AS LOGIC
        TRY
            SELECT sj_emp.Id FROM sj_emp INNER JOIN sj_emp ON sj_emp.Id = sj_emp.Id INTO CURSOR sj_dup
        CATCH ex AS Exception
            dupUnaliasedRejected := ex:Message:Contains("Duplicate source alias")
        END TRY
        Xunit.Assert.True(dupUnaliasedRejected)

        // 7. Self-joins on a closed DBF, an exclusive table and SELECT cursors.
        DbCreate(diskPath, { {"Id", "I", 4, 0}, {"MgrId", "I", 4, 0}, {"Name", "C", 12, 0} }, "DBFVFP", TRUE, diskAlias)
        INSERT INTO (diskAlias) VALUES (1, 0, "CEO")
        INSERT INTO (diskAlias) VALUES (2, 1, "VP")
        INSERT INTO (diskAlias) VALUES (3, 2, "Lead")
        DbCloseArea(diskAlias)
        Xunit.Assert.False(Used(diskAlias))

        SELECT e.Id, m.Name AS MgrName FROM (diskAlias) e INNER JOIN (diskAlias) m ON e.MgrId = m.Id ORDER BY e.Id INTO CURSOR sj_res
        Xunit.Assert.False(Used(diskAlias))
        VerifyTable(2, "Self-join on closed on-disk DBF should open and clean up both handles", FALSE, ;
            { {2, "CEO"}, {3, "VP"} })

        // Exclusive table self-join (exercises snapshot fallback without sharing violation).
        Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", diskPath, diskAlias, FALSE, FALSE))
        DbSelectArea(diskAlias)
        DbGoto(2)
        SELECT e.Id, m.Name AS MgrName FROM (diskAlias) e LEFT JOIN (diskAlias) m ON e.MgrId = m.Id ORDER BY e.Id INTO CURSOR sj_res
        VerifyTable(3, "Self-join on exclusively-opened table should use snapshot fallback", FALSE, ;
            { {1, NULL}, {2, "CEO"}, {3, "VP"} })

        SELECT Id, MgrId FROM sj_emp ORDER BY Id INTO CURSOR sj_ro
        DbGoto(3)
        VAR source := RuntimeState.Workareas:CurrentWorkarea
        VAR areaCount := RuntimeState.Workareas:OpenAliases:Count
        SELECT e.Id, m.Id AS Manager FROM sj_ro e JOIN sj_ro m ON e.MgrId = m.Id ORDER BY e.Id INTO CURSOR sj_res
        VerifyTable(4, "Self-join on a read-only result", FALSE, { {2, 1}, {3, 2}, {4, 2}, {5, 4} })
        Xunit.Assert.Equal(3u, source:RecNo)
        SELECT e.Id FROM sj_ro e WHERE EXISTS (SELECT 1 FROM sj_ro m WHERE m.MgrId = e.Id) ORDER BY e.Id INTO CURSOR sj_res
        VerifyTable(3, "Correlated EXISTS on a read-only result", FALSE, { {1}, {2}, {4} })
        Xunit.Assert.Equal(3u, source:RecNo)
        Xunit.Assert.Equal(areaCount, RuntimeState.Workareas:OpenAliases:Count)

        // SELECT INTO CURSOR READWRITE (opened exclusive by DbCreate) + self-replacing self-join.
        SELECT Id, MgrId, Name FROM sj_emp WHERE Id <= 3 ORDER BY Id INTO CURSOR sj_rw READWRITE
        SELECT e.Id, NVL(m.Name, "NONE") AS MgrName ;
            FROM sj_rw e ;
            LEFT JOIN sj_rw m ON e.MgrId = m.Id ;
            ORDER BY e.Id ;
            INTO CURSOR sj_rw READWRITE
        VerifyTable(3, "Self-replacing self-join on READWRITE cursor should succeed cleanly", FALSE, ;
            { {1, "NONE"}, {2, "CEO"}, {3, "VP"} })

        // 8. Self-correlated subqueries in SELECT (aliased outer AND unaliased outer).
        LOCAL existsBefore := SqlOptimizationCount("CorrelatedExistsPlans") AS INT
        SELECT e.Id FROM sj_emp e ;
            WHERE EXISTS (SELECT 1 FROM sj_emp m WHERE m.MgrId = e.Id) ;
            ORDER BY e.Id ;
            INTO CURSOR sj_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("CorrelatedExistsPlans") > existsBefore)
        ENDIF
        VerifyTable(3, "Aliased self-correlated EXISTS should return managers", FALSE, { {1}, {2}, {4} })

        // Unaliased outer + aliased inner (previously misclassified as uncorrelated).
        existsBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        SELECT sj_emp.Id FROM sj_emp ;
            WHERE EXISTS (SELECT 1 FROM sj_emp m WHERE m.MgrId = sj_emp.Id) ;
            ORDER BY sj_emp.Id ;
            INTO CURSOR sj_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("CorrelatedExistsPlans") > existsBefore)
        ENDIF
        VerifyTable(3, "Unaliased-outer self-correlated EXISTS should detect correlation", FALSE, { {1}, {2}, {4} })

        LOCAL inBefore := SqlOptimizationCount("CorrelatedInPlans") AS INT
        SELECT e.Id FROM sj_emp e ;
            WHERE e.Id IN (SELECT m.MgrId FROM sj_emp m WHERE m.Dept = e.Dept) ;
            ORDER BY e.Id ;
            INTO CURSOR sj_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("CorrelatedInPlans") > inBefore)
        ENDIF
        VerifyTable(3, "Self-correlated IN should match same-department managers", FALSE, { {1}, {2}, {4} })

        LOCAL scalarBefore := SqlOptimizationCount("CorrelatedScalarPlans") AS INT
        SELECT e.Id FROM sj_emp e ;
            WHERE e.Sal > (SELECT AVG(m.Sal) FROM sj_emp m WHERE m.Dept = e.Dept) ;
            ORDER BY e.Id ;
            INTO CURSOR sj_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("CorrelatedScalarPlans") > scalarBefore)
        ENDIF
        VerifyTable(2, "Self-correlated scalar AVG in WHERE should compare against dept average", FALSE, { {1}, {4} })

        SELECT sj_emp.Id, (SELECT COUNT(*) FROM sj_emp m WHERE m.MgrId = sj_emp.Id) AS Reports ;
            FROM sj_emp ;
            ORDER BY sj_emp.Id ;
            INTO CURSOR sj_res
        VerifyTable(5, "Unaliased-outer self-correlated scalar in SELECT projection should count direct reports", FALSE, ;
            { {1, 1}, {2, 2}, {3, 0}, {4, 1}, {5, 0} })

        // 9. UPDATE FROM target-alias self-joins (target outside FROM, target at index 0, target at index 1, LEFT JOIN, exclusive).
        CREATE CURSOR sj_upd (Id I, MgrId I, Bonus I, Name C(12), MgrName C(12))
        INSERT INTO sj_upd VALUES (1, 0, 10, "CEO", "")
        INSERT INTO sj_upd VALUES (2, 1, 10, "VP", "")
        INSERT INTO sj_upd VALUES (3, 2, 10, "Lead", "")
        INSERT INTO sj_upd VALUES (4, 2, 10, "Eng1", "")

        LOCAL hashBefore := SqlOptimizationCount("HashJoins") AS INT
        UPDATE sj_upd SET MgrName = m.Name FROM sj_upd m WHERE sj_upd.MgrId = m.Id
        Xunit.Assert.Equal(hashBefore, SqlOptimizationCount("HashJoins"))
        Xunit.Assert.Equal(3, (INT)_TALLY)
        DbSelectArea("sj_upd")
        DbGoto(1) ; Xunit.Assert.Equal("", AllTrim((STRING)sj_upd->MgrName))
        DbGoto(2) ; Xunit.Assert.Equal("CEO", AllTrim((STRING)sj_upd->MgrName))
        DbGoto(3) ; Xunit.Assert.Equal("VP", AllTrim((STRING)sj_upd->MgrName))
        DbGoto(4) ; Xunit.Assert.Equal("VP", AllTrim((STRING)sj_upd->MgrName))

        // Target at index 1 (m) in FROM self-join (must update managers 1 & 2, NOT reports 2, 3, 4!).
        UPDATE m SET Bonus = m.Bonus + 50 FROM sj_upd e INNER JOIN sj_upd m ON e.MgrId = m.Id
        VerifySqlOptimization("HashJoins", hashBefore)
        Xunit.Assert.Equal(2, (INT)_TALLY)
        DbSelectArea("sj_upd")
        DbGoto(1) ; Xunit.Assert.Equal(60, (INT)sj_upd->Bonus)
        DbGoto(2) ; Xunit.Assert.Equal(60, (INT)sj_upd->Bonus)
        DbGoto(3) ; Xunit.Assert.Equal(10, (INT)sj_upd->Bonus)
        DbGoto(4) ; Xunit.Assert.Equal(10, (INT)sj_upd->Bonus)

        // Target at index 0 (e) on preserved side of LEFT JOIN.
        UPDATE e SET MgrName = NVL(m.Name, "TOP") FROM sj_upd e LEFT JOIN sj_upd m ON e.MgrId = m.Id
        Xunit.Assert.Equal(4, (INT)_TALLY)
        DbSelectArea("sj_upd")
        DbGoto(1) ; Xunit.Assert.Equal("TOP", AllTrim((STRING)sj_upd->MgrName))
        DbGoto(3) ; Xunit.Assert.Equal("VP", AllTrim((STRING)sj_upd->MgrName))

        // Target on nullable right side of LEFT JOIN must still be rejected.
        LOCAL updOuterRejected := FALSE AS LOGIC
        TRY
            UPDATE m SET Bonus = 1 FROM sj_upd e LEFT JOIN sj_upd m ON e.MgrId = m.Id
        CATCH AS Exception
            updOuterRejected := TRUE
        END TRY
        Xunit.Assert.True(updOuterRejected)

        // Exclusive-table UPDATE self-join.
        UPDATE (diskAlias) SET Name = m.Name FROM (diskAlias) m ;
            WHERE &diskAlias..MgrId = m.Id AND &diskAlias..Id = 3
        Xunit.Assert.Equal(1, (INT)_TALLY)
        DbSelectArea(diskAlias)
        DbGoto(3)
        Xunit.Assert.Equal("VP", AllTrim((STRING)FieldGet(3)))

        // 10. DELETE correlated self-reads (EXISTS, scalar AVG, IN).
        CREATE CURSOR sj_del (Id I, MgrId I, Dept I, Sal I)
        INSERT INTO sj_del VALUES (1, 0, 10, 100)
        INSERT INTO sj_del VALUES (2, 1, 10, 80)
        INSERT INTO sj_del VALUES (3, 2, 10, 60)
        INSERT INTO sj_del VALUES (4, 2, 20, 90)
        INSERT INTO sj_del VALUES (5, 4, 20, 50)

        SET DELETED OFF
        DbSelectArea("sj_emp")
        DELETE FROM sj_del WHERE EXISTS (SELECT 1 FROM sj_del m WHERE m.MgrId = sj_del.Id)
        Xunit.Assert.Equal(3, (INT)_TALLY)
        Xunit.Assert.True(String.Equals(Alias(), "sj_emp", StringComparison.OrdinalIgnoreCase))
        DbSelectArea("sj_del")
        DbGoto(1) ; Xunit.Assert.True(Deleted())
        DbGoto(2) ; Xunit.Assert.True(Deleted())
        DbGoto(3) ; Xunit.Assert.False(Deleted())
        DbGoto(4) ; Xunit.Assert.True(Deleted())
        DbGoto(5) ; Xunit.Assert.False(Deleted())
        RECALL ALL IN sj_del

        DELETE FROM sj_del WHERE sj_del.Sal < (SELECT AVG(m.Sal) FROM sj_del m WHERE m.Dept = sj_del.Dept)
        Xunit.Assert.Equal(2, (INT)_TALLY)
        DbSelectArea("sj_del")
        DbGoto(1) ; Xunit.Assert.False(Deleted())
        DbGoto(2) ; Xunit.Assert.False(Deleted())
        DbGoto(3) ; Xunit.Assert.True(Deleted())
        DbGoto(4) ; Xunit.Assert.False(Deleted())
        DbGoto(5) ; Xunit.Assert.True(Deleted())
        RECALL ALL IN sj_del

        DELETE FROM sj_del WHERE sj_del.Id IN (SELECT m.MgrId FROM sj_del m WHERE m.Dept = sj_del.Dept)
        Xunit.Assert.Equal(3, (INT)_TALLY)
        DbSelectArea("sj_del")
        DbGoto(1) ; Xunit.Assert.True(Deleted())
        DbGoto(2) ; Xunit.Assert.True(Deleted())
        DbGoto(3) ; Xunit.Assert.False(Deleted())
        DbGoto(4) ; Xunit.Assert.True(Deleted())
        DbGoto(5) ; Xunit.Assert.False(Deleted())
    FINALLY
        SET DELETED OFF
        FOREACH VAR a IN <STRING>{"sj_emp", "sj_res", "sj_ro", "sj_rw", "sj_dup", "sj_upd", "sj_del", diskAlias}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
        FOREACH VAR ext IN <STRING>{".dbf", ".fpt", ".cdx"}
            VAR filePath := System.IO.Path.ChangeExtension(diskPath, ext)
            IF System.IO.File.Exists(filePath)
                System.IO.File.Delete(filePath)
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestSinglePassCorrelatedScalarAndInMemoryExists(disableOptimizations AS LOGIC) AS VOID
    TRY
        SET OPTIMIZE ON
        SET DELETED ON

        CREATE CURSOR sp_outer (Id I NULL, Bucket I, Label C(10))
        INSERT INTO sp_outer VALUES (1, 1, "Alpha")
        INSERT INTO sp_outer VALUES (2, 1, "Beta")
        INSERT INTO sp_outer VALUES (3, 2, "Gamma")
        INSERT INTO sp_outer VALUES (4, 2, "Delta")
        INSERT INTO sp_outer VALUES (NULL, 1, "NullRow")
        DbSelectArea("sp_outer")
        Xunit.Assert.True(DbCreateOrder("BktTag",, "Bucket"))
        OrdSetFocus(0)

        CREATE CURSOR sp_inner (CustId I NULL, Qty I NULL, Price I NULL, Status C(4))
        INSERT INTO sp_inner VALUES (1, 2, 10, "PAID")
        INSERT INTO sp_inner VALUES (1, 2, 10, "PAID")
        INSERT INTO sp_inner VALUES (1, 3, 20, "PAID")
        INSERT INTO sp_inner VALUES (1, NULL, 50, "PAID")
        INSERT INTO sp_inner VALUES (1, 9, 99, "VOID")
        INSERT INTO sp_inner VALUES (2, 5, 4, "PAID")
        INSERT INTO sp_inner VALUES (3, NULL, NULL, "PAID")
        INSERT INTO sp_inner VALUES (99, 1, 10, "PAID")
        INSERT INTO sp_inner VALUES (99, 2, 20, "PAID")

        // 1. Single-pass COUNT(*), COUNT(col), COUNT(DISTINCT col), SUM(expr), SUM(DISTINCT col), AVG, MIN, MAX.
        LOCAL plansBefore := SqlOptimizationCount("CorrelatedScalarPlans") AS INT
        LOCAL execBefore := SqlOptimizationCount("ScalarExecutions") AS INT
        SELECT o.Id, ;
            (SELECT COUNT(*) FROM sp_inner i WHERE i.CustId = o.Id AND i.Status = "PAID") AS CntAll, ;
            (SELECT COUNT(i.Qty) FROM sp_inner i WHERE i.CustId = o.Id AND i.Status = "PAID") AS CntQty, ;
            (SELECT COUNT(DISTINCT i.Qty) FROM sp_inner i WHERE i.CustId = o.Id AND i.Status = "PAID") AS CntDist, ;
            (SELECT SUM(i.Qty * i.Price) FROM sp_inner i WHERE i.CustId = o.Id AND i.Status = "PAID") AS SumAmt, ;
            (SELECT SUM(DISTINCT i.Qty) FROM sp_inner i WHERE i.CustId = o.Id AND i.Status = "PAID") AS SumDist, ;
            (SELECT AVG(i.Qty) FROM sp_inner i WHERE i.CustId = o.Id AND i.Status = "PAID") AS AvgQty, ;
            (SELECT MIN(i.Price) FROM sp_inner i WHERE i.CustId = o.Id AND i.Status = "PAID") AS MinP, ;
            (SELECT MAX(i.Price) FROM sp_inner i WHERE i.CustId = o.Id AND i.Status = "PAID") AS MaxP ;
            FROM sp_outer o ;
            ORDER BY o.Id ;
            INTO CURSOR sp_res
        IF !disableOptimizations
            Xunit.Assert.Equal(8, SqlOptimizationCount("CorrelatedScalarPlans") - plansBefore)
            Xunit.Assert.Equal(0, SqlOptimizationCount("ScalarExecutions") - execBefore)
        ENDIF
        VerifyTable(5, "Single-pass correlated scalar aggregates should match VFP semantics for NULLs and missing keys", FALSE, ;
            { {NULL, 0, 0, 0, NULL, NULL, NULL, NULL, NULL}, ;
              {1, 4, 3, 2, 100.0, 5.0, 2, 10, 50}, ;
              {2, 1, 1, 1, 20.0, 5.0, 5.0, 4, 4}, ;
              {3, 1, 0, 0, NULL, NULL, NULL, NULL, NULL}, ;
              {4, 0, 0, 0, NULL, NULL, NULL, NULL, NULL} })

        // 2. Lazy cardinality check on bare non-aggregate scalar lookup:
        //    Key 99 has 2 rows in sp_inner, but is never probed by sp_outer -> MUST SUCCEED.
        CREATE CURSOR sp_lookup (Id I NULL, Tag C(8))
        INSERT INTO sp_lookup VALUES (1, "One")
        INSERT INTO sp_lookup VALUES (2, "Two")
        INSERT INTO sp_lookup VALUES (99, "DupA")
        INSERT INTO sp_lookup VALUES (99, "DupB")

        plansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
        execBefore := SqlOptimizationCount("ScalarExecutions")
        SELECT o.Id, (SELECT l.Tag FROM sp_lookup l WHERE l.Id = o.Id) AS Tag ;
            FROM sp_outer o ORDER BY o.Id INTO CURSOR sp_res
        IF !disableOptimizations
            Xunit.Assert.Equal(1, SqlOptimizationCount("CorrelatedScalarPlans") - plansBefore)
            Xunit.Assert.Equal(0, SqlOptimizationCount("ScalarExecutions") - execBefore)
        ENDIF
        VerifyTable(5, "Unprobed duplicate key in inner table must not trigger spurious cardinality error", FALSE, ;
            { {NULL, NULL}, {1, "One"}, {2, "Two"}, {3, NULL}, {4, NULL} })

        // Probing key 99 MUST throw "more than one record".
        INSERT INTO sp_outer VALUES (99, 2, "DupProbe")
        LOCAL dupThrew := FALSE AS LOGIC
        TRY
            SELECT o.Id, (SELECT l.Tag FROM sp_lookup l WHERE l.Id = o.Id) AS Tag ;
                FROM sp_outer o INTO CURSOR sp_res
        CATCH ex AS Exception
            dupThrew := ex:Message:Contains("more than one record")
        END TRY
        Xunit.Assert.True(dupThrew)
        DELETE FROM sp_outer WHERE Id = 99

        // 3. Outer Rushmore index bitmap composition alongside precomputed aggregate scalar subquery.
        LOCAL seeksBefore := QueryOptimizerIndexSeekCount() AS INT
        plansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
        execBefore := SqlOptimizationCount("ScalarExecutions")
        SELECT o.Id FROM sp_outer o ;
            WHERE o.Bucket = 1 AND (SELECT COUNT(*) FROM sp_inner i WHERE i.CustId = o.Id AND i.Status = "PAID") >= 1 ;
            ORDER BY o.Id INTO CURSOR sp_res
        IF !disableOptimizations
            Xunit.Assert.True(QueryOptimizerIndexSeekCount() > seeksBefore)
            Xunit.Assert.Equal(1, SqlOptimizationCount("CorrelatedScalarPlans") - plansBefore)
            Xunit.Assert.Equal(0, SqlOptimizationCount("ScalarExecutions") - execBefore)
        ENDIF
        VerifyTable(2, "Precomputed aggregate scalar should compose with outer Rushmore index bitmap", FALSE, ;
            { {1}, {2} })

        // 4. Grouped outer query with unaliased self-correlated scalar in HAVING and SELECT.
        CREATE CURSOR sp_emp (Id I, Dept I, Sal I)
        INSERT INTO sp_emp VALUES (1, 10, 100)
        INSERT INTO sp_emp VALUES (2, 10, 60)
        INSERT INTO sp_emp VALUES (3, 20, 40)
        INSERT INTO sp_emp VALUES (4, 20, 20)

        plansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
        execBefore := SqlOptimizationCount("ScalarExecutions")
        SELECT sp_emp.Dept, (SELECT MAX(m.Sal) FROM sp_emp m WHERE m.Dept = sp_emp.Dept) AS MaxSal ;
            FROM sp_emp ;
            GROUP BY sp_emp.Dept ;
            HAVING (SELECT AVG(m.Sal) FROM sp_emp m WHERE m.Dept = sp_emp.Dept) >= 50 ;
            ORDER BY sp_emp.Dept INTO CURSOR sp_res
        IF !disableOptimizations
            Xunit.Assert.Equal(2, SqlOptimizationCount("CorrelatedScalarPlans") - plansBefore)
            Xunit.Assert.Equal(0, SqlOptimizationCount("ScalarExecutions") - execBefore)
        ENDIF
        VerifyTable(1, "Grouped outer query with unaliased self-correlated scalar in HAVING/SELECT should precompute cleanly", FALSE, ;
            { {10, 100} })

        // 5. Zero-temp-DBF non-equality correlated EXISTS and self-correlated non-equality EXISTS.
        LOCAL existsBefore := SqlOptimizationCount("ExistsExecutions") AS INT
        SELECT o.Id FROM sp_outer o ;
            WHERE EXISTS (SELECT 1 FROM sp_inner i WHERE i.Status = "PAID" AND i.Price / 15 > o.Id) ;
            ORDER BY o.Id INTO CURSOR sp_res
        Xunit.Assert.True(SqlOptimizationCount("ExistsExecutions") > existsBefore)
        VerifyTable(3, "Non-equality correlated EXISTS should evaluate accurately in memory", FALSE, ;
            { {1}, {2}, {3} })

        SELECT sp_emp.Id FROM sp_emp ;
            WHERE EXISTS (SELECT 1 FROM sp_emp m WHERE m.Dept = sp_emp.Dept AND m.Sal > sp_emp.Sal) ;
            ORDER BY sp_emp.Id INTO CURSOR sp_res
        VerifyTable(2, "Self-correlated non-equality EXISTS should isolate workarea in memory", FALSE, ;
            { {2}, {4} })
    FINALLY
        SET DELETED OFF
        FOREACH VAR a IN <STRING>{"sp_outer", "sp_inner", "sp_lookup", "sp_emp", "sp_res"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

CLASS SqlInsertTestPoco
    PUBLIC PROPERTY Id AS INT AUTO
    PUBLIC PROPERTY Label AS STRING AUTO
    CONSTRUCTOR(id AS INT, label AS STRING)
        SELF:Id := id
        SELF:Label := label
        RETURN
END CLASS

CLASS SqlInsertTestCustom INHERIT XSharp.VFP.Custom
    PUBLIC PROPERTY Id AS INT AUTO
    CONSTRUCTOR(id AS INT)
        SUPER()
        SELF:Id := id
        RETURN
END CLASS

STATIC FUNCTION TestSqlCallerLocalReads(minimum AS INT) AS VOID
    CREATE CURSOR local_input (Id I, Amount I)
    CREATE CURSOR local_output (Id I, Amount I)
    INSERT INTO local_input VALUES (1, 10)
    INSERT INTO local_input VALUES (2, 20)
    LOCAL adjustment := 5 AS INT

    UPDATE local_input SET Amount = Amount + m.adjustment WHERE Id >= m.minimum
    Xunit.Assert.Equal(1, (INT)_TALLY)
    INSERT INTO local_output SELECT Id, Amount + m.adjustment FROM local_input WHERE Id >= m.minimum
    Xunit.Assert.Equal(1, (INT)_TALLY)
    DbSelectArea("local_output")
    VerifyTable(1, "INSERT SELECT reads locals and parameters", FALSE, {{2, 30}})
    DELETE FROM local_input WHERE Amount < m.minimum * m.adjustment + 1
    Xunit.Assert.Equal(1, (INT)_TALLY)
    VAR previousDeleted := SetDeleted(TRUE)
    TRY
        SELECT Id, Amount FROM local_input INTO CURSOR local_remaining
        VerifyTable(1, "UPDATE and DELETE read locals and parameters", TRUE, {{2, 25}})
    FINALLY
        SetDeleted(previousDeleted)
    END TRY
    Xunit.Assert.Equal(5, adjustment)
    Xunit.Assert.Equal(2, minimum)
    RETURN

FUNCTION TestDmlAndCatalogParity() AS VOID
    LOCAL previousDefault := SetDefault() AS STRING
    LOCAL dbDir := System.IO.Path.Combine(System.IO.Path.GetTempPath(), ;
        "xs_dml_parity_" + System.Guid.NewGuid():ToString("N"):Substring(0, 8)) AS STRING
    LOCAL dbName := "DmlParityDb" AS STRING
    LOCAL dbPath := System.IO.Path.Combine(dbDir, dbName + ".dbc") AS STRING
    TestSqlCallerLocalReads(2)

    TRY
        System.IO.Directory.CreateDirectory(dbDir)
        SetDefault(dbDir)

        // 1. INSERT parity: _TALLY across all 5 forms, LOCALs, 2D arrays, non-Empty objects, validation.
        CREATE CURSOR dml_ins (Id I, Label C(16))
        CREATE CURSOR dml_src (Id I, Label C(16))
        INSERT INTO dml_src VALUES (1, "Src1")
        INSERT INTO dml_src VALUES (2, "Src2")
        INSERT INTO dml_src VALUES (3, "Src3")

        // 1a. INSERT VALUES preserves _TALLY.
        _TALLY := 5
        RuntimeState.Tally := 7
        INSERT INTO dml_ins VALUES (10, "ValuesRow")
        Xunit.Assert.Equal(5, (INT)_TALLY)
        Xunit.Assert.Equal(7L, RuntimeState.Tally)

        // 1b. INSERT FROM MEMVAR reads LOCAL variables and preserves _TALLY.
        LOCAL Id := 20 AS INT
        LOCAL Label := "LocalMemVar" AS STRING
        _TALLY := 5
        INSERT INTO dml_ins FROM MEMVAR
        Xunit.Assert.Equal(5, (INT)_TALLY)
        Xunit.Assert.Equal(20, Id)
        Xunit.Assert.Equal("LocalMemVar", Label)

        // 1c. INSERT FROM NAME: Empty, plain X# class, VFP Custom subclass with dynamic property, and NULL rejection.
        LOCAL oEmpty := CreateObject("Empty") AS OBJECT
        AddProperty(oEmpty, "Id", 30)
        AddProperty(oEmpty, "Label", "EmptyObj")
        _TALLY := 5
        INSERT INTO dml_ins FROM NAME oEmpty
        Xunit.Assert.Equal(5, (INT)_TALLY)

        LOCAL oPoco := SqlInsertTestPoco{40, "PocoObj"} AS OBJECT
        _TALLY := 5
        INSERT INTO dml_ins FROM NAME oPoco
        Xunit.Assert.Equal(5, (INT)_TALLY)

        LOCAL oCustom := SqlInsertTestCustom{50} AS OBJECT
        AddProperty(oCustom, "Label", "CustomObj")
        _TALLY := 5
        INSERT INTO dml_ins FROM NAME oCustom
        Xunit.Assert.Equal(5, (INT)_TALLY)

        LOCAL nullObjRejected := FALSE AS LOGIC
        TRY
            LOCAL oNull := NULL_OBJECT AS OBJECT
            INSERT INTO dml_ins FROM NAME oNull
        CATCH AS Exception
            nullObjRejected := TRUE
        END TRY
        Xunit.Assert.True(nullObjRejected)

        // 1d. INSERT FROM ARRAY: 1D array, 2D __FoxArray, nested X# array-of-arrays, and NULL rejection.
        LOCAL a1d := { 60, "Arr1D" } AS ARRAY
        _TALLY := 0
        INSERT INTO dml_ins FROM ARRAY a1d
        Xunit.Assert.Equal(1, (INT)_TALLY)

        DIMENSION a2d[2, 2]
        a2d[1, 1] := 70 ; a2d[1, 2] := "Fox2D_1"
        a2d[2, 1] := 71 ; a2d[2, 2] := "Fox2D_2"
        _TALLY := 0
        INSERT INTO dml_ins FROM ARRAY a2d
        Xunit.Assert.Equal(2, (INT)_TALLY)

        LOCAL aNested := { {80, "Nest1"}, {81, "Nest2"}, {82, "Nest3"} } AS ARRAY
        _TALLY := 0
        INSERT INTO dml_ins FROM ARRAY aNested
        Xunit.Assert.Equal(3, (INT)_TALLY)

        LOCAL nullArrRejected := FALSE AS LOGIC
        TRY
            LOCAL aNull := NULL_ARRAY AS ARRAY
            INSERT INTO dml_ins FROM ARRAY aNull
        CATCH AS Exception
            nullArrRejected := TRUE
        END TRY
        Xunit.Assert.True(nullArrRejected)

        // 1e. INSERT SELECT reads LOCAL variable and sets _TALLY = 2.
        LOCAL localLimit := 2 AS INT
        _TALLY := 0
        INSERT INTO dml_ins (Id, Label) SELECT Id, Label FROM dml_src WHERE Id <= m.localLimit
        Xunit.Assert.Equal(localLimit, (INT)_TALLY)

        SELECT Id, Label FROM dml_ins ORDER BY Id INTO CURSOR dml_check
        VerifyTable(13, "All 5 INSERT forms should write expected rows", FALSE, ;
            { {1, "Src1"}, {2, "Src2"}, {10, "ValuesRow"}, {20, "LocalMemVar"}, ;
              {30, "EmptyObj"}, {40, "PocoObj"}, {50, "CustomObj"}, {60, "Arr1D"}, ;
              {70, "Fox2D_1"}, {71, "Fox2D_2"}, {80, "Nest1"}, {81, "Nest2"}, {82, "Nest3"} })

        // 2. INSERT VALUES validation: mismatched counts and unknown column must throw with 0 stray rows.
        LOCAL rowsBefore := (LONG)("dml_ins")->RecCount() AS LONG
        LOCAL errCount := 0 AS INT
        TRY
            INSERT INTO dml_ins (Id, Label) VALUES (99)
        CATCH AS Exception
            errCount++
        END TRY
        TRY
            INSERT INTO dml_ins (Id) VALUES (99, "Extra")
        CATCH AS Exception
            errCount++
        END TRY
        TRY
            INSERT INTO dml_ins VALUES (99)
        CATCH AS Exception
            errCount++
        END TRY
        TRY
            INSERT INTO dml_ins VALUES (99, "X", 123)
        CATCH AS Exception
            errCount++
        END TRY
        TRY
            INSERT INTO dml_ins (Id, NoSuchCol) VALUES (99, "X")
        CATCH AS Exception
            errCount++
        END TRY
        Xunit.Assert.Equal(5, errCount)
        Xunit.Assert.Equal(rowsBefore, (LONG)("dml_ins")->RecCount())
        DbSelectArea("dml_ins")
        Xunit.Assert.Equal(0, (INT)ALen(DbRLockList()))

        // 3. Free-table DROP TABLE (without active DBC): closed, own alias + RECYCLE, alternate alias, missing, cursor.
        CREATE TABLE DmlFreeClosed (Id I)
        LOCAL freeClosedPath := (STRING)("DmlFreeClosed")->DbInfo(DBI_FULLPATH) AS STRING
        DbCloseArea("DmlFreeClosed")
        DROP TABLE DmlFreeClosed
        Xunit.Assert.False(System.IO.File.Exists(freeClosedPath))

        CREATE TABLE DmlFreeRecycle (Id I)
        LOCAL freeRecyclePath := (STRING)("DmlFreeRecycle")->DbInfo(DBI_FULLPATH) AS STRING
        DROP TABLE DmlFreeRecycle RECYCLE
        Xunit.Assert.False(Used("DmlFreeRecycle"))
        Xunit.Assert.False(System.IO.File.Exists(freeRecyclePath))

        CREATE TABLE DmlFreeAlt (Id I)
        LOCAL freeAltPath := (STRING)("DmlFreeAlt")->DbInfo(DBI_FULLPATH) AS STRING
        DbCloseArea("DmlFreeAlt")
        Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", freeAltPath, "alt_free_alias", TRUE, FALSE))
        DROP TABLE DmlFreeAlt
        Xunit.Assert.False(Used("alt_free_alias"))
        Xunit.Assert.False(System.IO.File.Exists(freeAltPath))

        LOCAL cursorDropRejected := FALSE AS LOGIC
        TRY
            DROP TABLE dml_ins
        CATCH AS Exception
            cursorDropRejected := TRUE
        END TRY
        Xunit.Assert.True(cursorDropRejected)

        LOCAL missingDropRejected := FALSE AS LOGIC
        TRY
            DROP TABLE NoSuchFreeTable99
        CATCH AS Exception
            missingDropRejected := TRUE
        END TRY
        Xunit.Assert.True(missingDropRejected)

        // 4. DBC tests: long field INSERT FROM MEMVAR, CREATE VIEW wildcard (*) expansion, DBC DROP TABLE with alternate/AGAIN aliases and FREE table.
        Xunit.Assert.True(XSharp.RDD.Dbc.Create(dbPath))
        Xunit.Assert.True(XSharp.RDD.Dbc.Open(dbPath, FALSE, FALSE, FALSE))
        XSharp.RDD.Dbc.Select(dbName)

        CREATE TABLE DmlLongTbl (Id I, LongDescription C(20))
        LOCAL LongDescription := "LongFieldValue" AS STRING
        Id := 5
        _TALLY := 5
        INSERT INTO DmlLongTbl FROM MEMVAR
        Xunit.Assert.Equal(5, (INT)_TALLY)
        DbSelectArea("DmlLongTbl")
        DbGoTop()
        Xunit.Assert.Equal(5, (INT)FieldGet(1))
        Xunit.Assert.Equal(LongDescription, AllTrim((STRING)FieldGet(2)))

        CREATE TABLE DmlViewA (Id I, Label C(12))
        INSERT INTO DmlViewA VALUES (1, "One")
        INSERT INTO DmlViewA VALUES (2, "Two")

        CREATE TABLE DmlViewB (Id I, Extra C(12))
        INSERT INTO DmlViewB VALUES (1, "ExOne")
        INSERT INTO DmlViewB VALUES (2, "ExTwo")
        DbCloseArea("DmlViewB")
        Xunit.Assert.False(Used("DmlViewB"))

        // Wildcard CREATE VIEW against a closed DBC table must expand real columns and leave source closed.
        CREATE SQL VIEW WildViewAll AS SELECT * FROM DmlViewB WHERE Id = 2
        Xunit.Assert.False(Used("DmlViewB"))
        VAR wildAllView := XSharp.RDD.DbcManager.ActiveDatabase:FindView("WildViewAll")
        Xunit.Assert.NotNull(wildAllView)
        Xunit.Assert.Equal(2, wildAllView:Fields:Count)
        Xunit.Assert.Equal("ID", wildAllView:Fields[0]:ObjectName:ToUpperInvariant())
        Xunit.Assert.Equal("EXTRA", wildAllView:Fields[1]:ObjectName:ToUpperInvariant())
        SELECT * FROM WildViewAll INTO CURSOR dml_check
        VerifyTable(1, "Wildcard CREATE VIEW should return expected rows", FALSE, { {2, "ExTwo"} })

        // Wildcard + aliased column join view.
        CREATE SQL VIEW WildViewJoin AS SELECT a.*, b.Extra AS DispExtra FROM DmlViewA a INNER JOIN DmlViewB b ON a.Id = b.Id
        VAR wildJoinView := XSharp.RDD.DbcManager.ActiveDatabase:FindView("WildViewJoin")
        Xunit.Assert.NotNull(wildJoinView)
        Xunit.Assert.Equal(3, wildJoinView:Fields:Count)
        Xunit.Assert.Equal("ID", wildJoinView:Fields[0]:ObjectName:ToUpperInvariant())
        Xunit.Assert.Equal("LABEL", wildJoinView:Fields[1]:ObjectName:ToUpperInvariant())
        Xunit.Assert.Equal("DISPEXTRA", wildJoinView:Fields[2]:ObjectName:ToUpperInvariant())
        SELECT * FROM WildViewJoin ORDER BY Id INTO CURSOR dml_check
        VerifyTable(2, "Join wildcard CREATE VIEW should project expanded and aliased columns", FALSE, ;
            { {1, "One", "ExOne"}, {2, "Two", "ExTwo"} })

        // DROP TABLE on a DBC table open under an alternate alias AND opened AGAIN in a second area.
        CREATE TABLE DmlDropDbc (Id I)
        LOCAL dropDbcPath := (STRING)("DmlDropDbc")->DbInfo(DBI_FULLPATH) AS STRING
        DbCloseArea("DmlDropDbc")
        Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", dropDbcPath, "alt_dbc_1", TRUE, FALSE))
        Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", dropDbcPath, "alt_dbc_2", TRUE, TRUE))
        DROP TABLE DmlDropDbc RECYCLE
        Xunit.Assert.False(Used("alt_dbc_1"))
        Xunit.Assert.False(Used("alt_dbc_2"))
        Xunit.Assert.False(System.IO.File.Exists(dropDbcPath))
        Xunit.Assert.Null(XSharp.RDD.DbcManager.ActiveDatabase:FindTable("DmlDropDbc"))

        // DROP TABLE on a FREE table while a DBC is active.
        CREATE TABLE DmlFreeInDbc FREE (Id I)
        LOCAL freeInDbcPath := (STRING)("DmlFreeInDbc")->DbInfo(DBI_FULLPATH) AS STRING
        DROP TABLE DmlFreeInDbc
        Xunit.Assert.False(Used("DmlFreeInDbc"))
        Xunit.Assert.False(System.IO.File.Exists(freeInDbcPath))
    FINALLY
        FOREACH VAR a IN <STRING>{"dml_ins", "dml_src", "dml_check", "DmlLongTbl", "DmlViewA", "DmlViewB", ;
                                   "DmlFreeClosed", "DmlFreeRecycle", "DmlFreeAlt", "alt_free_alias", ;
                                   "DmlDropDbc", "alt_dbc_1", "alt_dbc_2", "DmlFreeInDbc"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
        TRY
            XSharp.RDD.Dbc.Close(dbName)
        CATCH AS Exception
            NOP
        END TRY
        SetDefault(previousDefault)
        IF System.IO.Directory.Exists(dbDir)
            TRY
                System.IO.Directory.Delete(dbDir, TRUE)
            CATCH AS Exception
                NOP
            END TRY
        ENDIF
    END TRY
    RETURN

FUNCTION TestDeleteMultiSourceAndSubqueryParity() AS VOID
    LOCAL previousOptimize := RuntimeState.Optimize AS LOGIC
    LOCAL previousDeleted := SetDeleted() AS LOGIC
    TRY
        SET OPTIMIZE ON
        SET DELETED ON

        CREATE CURSOR del_m_t (Id I, Tag C(6), Amount I)
        CREATE CURSOR del_m_s1 (Id I, Code C(4), Active L)
        CREATE CURSOR del_m_s2 (Code C(4), Flag L)
        CREATE CURSOR del_m_sub (Code C(4), Limit I)

        FOR LOCAL i := 1 AS INT TO 8
            INSERT INTO del_m_t VALUES (i, "T" + AllTrim(Str(i)), i * 10)
        NEXT
        INSERT INTO del_m_s1 VALUES (3, "A1", TRUE)
        INSERT INTO del_m_s1 VALUES (4, "A2", TRUE)
        INSERT INTO del_m_s1 VALUES (5, "B1", FALSE)
        INSERT INTO del_m_s1 VALUES (6, "A1", TRUE)
        INSERT INTO del_m_s1 VALUES (7, "C1", TRUE)

        INSERT INTO del_m_s2 VALUES ("A1", TRUE)
        INSERT INTO del_m_s2 VALUES ("A2", FALSE)
        INSERT INTO del_m_s2 VALUES ("C1", TRUE)

        INSERT INTO del_m_sub VALUES ("A1", 25)
        INSERT INTO del_m_sub VALUES ("A2", 35)
        INSERT INTO del_m_sub VALUES ("C1", 90)

        // 1. Single-table aliased DELETE (omitted target and explicit target alias).
        DELETE FROM del_m_t t WHERE t.Id = 1
        Xunit.Assert.Equal(1, (INT)_TALLY)
        Xunit.Assert.Equal(8, (INT)("del_m_t")->RecNo())
        DELETE t FROM del_m_t AS t WHERE t.Id = 2
        Xunit.Assert.Equal(1, (INT)_TALLY)
        Xunit.Assert.Equal(8, (INT)("del_m_t")->RecNo())

        // 2. Multi-source DELETE with 3 aliased tables (target in FROM) + HashJoin check.
        VAR hashBefore := SqlOptimizationCount("HashJoins")
        DELETE t FROM del_m_t t, del_m_s1 a, del_m_s2 b ;
            WHERE t.Id = a.Id AND a.Code = b.Code AND b.Flag AND t.Id <= 4
        VerifySqlOptimization("HashJoins", hashBefore)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        Xunit.Assert.Equal(8, (INT)("del_m_t")->RecNo())

        // 3. Separate-target multi-source DELETE with 2 distinct aliased sources.
        DELETE del_m_t FROM del_m_s1 a, del_m_s2 b ;
            WHERE del_m_t.Id = a.Id AND a.Code = b.Code AND b.Flag AND del_m_t.Id = 6
        Xunit.Assert.Equal(1, (INT)_TALLY)
        Xunit.Assert.Equal(8, (INT)("del_m_t")->RecNo())

        // 4. Separate-source DELETE with uncorrelated IN, correlated EXISTS, and correlated scalar subqueries
        //    AND active string + codeblock SET FILTER on target, source, and inner subquery tables.
        DbSelectArea("del_m_t")
        DbSetFilter("Id = 8")
        DbSelectArea("del_m_s1")
        DbSetFilter({ => (INT)FieldGet(1) == 999 }, "Id = 999")
        DbSelectArea("del_m_sub")
        DbSetFilter("Code = 'NONE'")
        DbSelectArea("del_m_s2")

        // Uncorrelated IN subquery on separate-source DELETE (must ignore all active workarea filters).
        hashBefore := SqlOptimizationCount("HashJoins")
        DELETE del_m_t FROM del_m_s1 s ;
            WHERE del_m_t.Id = s.Id AND s.Code IN (SELECT sub.Code FROM del_m_sub sub WHERE sub.Limit = 35)
        VerifySqlOptimization("HashJoins", hashBefore)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        Xunit.Assert.Equal(8, (INT)("del_m_t")->RecNo())
        Xunit.Assert.True(String.Equals(Alias(), "del_m_s2", StringComparison.OrdinalIgnoreCase))
        Xunit.Assert.Equal("Id = 8", ("del_m_t")->DbFilter())
        Xunit.Assert.Equal("Id = 999", ("del_m_s1")->DbFilter())
        Xunit.Assert.Equal("Code = 'NONE'", ("del_m_sub")->DbFilter())

        // Correlated EXISTS + correlated scalar subquery on separate-source DELETE (ignoring inner filters).
        DELETE del_m_t FROM del_m_s1 s ;
            WHERE del_m_t.Id = s.Id AND ;
                  EXISTS (SELECT 1 FROM del_m_sub sub WHERE sub.Code = s.Code AND del_m_t.Amount < sub.Limit) AND ;
                  del_m_t.Amount < (SELECT MAX(sub.Limit) FROM del_m_sub sub WHERE sub.Code = s.Code)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        Xunit.Assert.Equal(8, (INT)("del_m_t")->RecNo())

        // Single-table DELETE subquery ignoring inner table SET FILTER.
        DELETE FROM del_m_t WHERE Amount > (SELECT MIN(Limit) FROM del_m_sub WHERE Code = 'A1') AND Id = 8
        Xunit.Assert.Equal(1, (INT)_TALLY)

        // Verify caller filters remained active and intact after DELETE.
        DbSelectArea("del_m_sub")
        Xunit.Assert.Equal("Code = 'NONE'", DbFilter())
        DbGoTop()
        Xunit.Assert.True(Eof())
        DbSetFilter(NULL)
        DbSelectArea("del_m_s1")
        Xunit.Assert.Equal("Id = 999", DbFilter())
        DbGoTop()
        Xunit.Assert.True(Eof())
        DbSetFilter(NULL)
        DbSelectArea("del_m_t")
        Xunit.Assert.Equal("Id = 8", DbFilter())
        DbSetFilter(NULL)

        // Only Id = 5 should remain non-deleted in del_m_t.
        SELECT Id FROM del_m_t ORDER BY Id INTO CURSOR del_m_check
        VerifyTable(1, "Multi-source and subquery DELETE should leave only Id 5", FALSE, {{5}})

        // 5. Derived table in DELETE FROM.
        INSERT INTO del_m_t VALUES (9, "T9", 90)
        INSERT INTO del_m_t VALUES (10, "T10", 100)
        DELETE t FROM del_m_t t, (SELECT Id FROM del_m_s1 WHERE !Active) d WHERE t.Id = d.Id
        Xunit.Assert.Equal(1, (INT)_TALLY)
        SELECT Id FROM del_m_t ORDER BY Id INTO CURSOR del_m_check
        VerifyTable(2, "Derived table DELETE should delete Id 5 and leave 9 and 10", FALSE, {{9}, {10}})

        // 6. Self-join DELETE under SET DELETED ON must evaluate against the pre-delete snapshot.
        CREATE CURSOR del_self (Id I, ParentId I)
        INSERT INTO del_self VALUES (1, 0)
        INSERT INTO del_self VALUES (2, 1)
        INSERT INTO del_self VALUES (3, 2)
        INSERT INTO del_self VALUES (4, 99)
        DELETE t FROM del_self t, del_self other WHERE t.ParentId = other.Id
        Xunit.Assert.Equal(2, (INT)_TALLY)
        SELECT Id FROM del_self ORDER BY Id INTO CURSOR del_m_check
        VerifyTable(2, "Self-join DELETE should remove both rows 2 and 3 from pre-delete snapshot", FALSE, {{1}, {4}})

        // 7. Negative cases must fail cleanly and preserve caller filters and workarea.
        DbSelectArea("del_m_t")
        DbSetFilter("Id = 9")
        LOCAL rejectedCount := 0 AS INT
        FOREACH VAR invalidSql IN <STRING>{ ;
            "DELETE FROM del_m_t, del_m_s1", ;
            "DELETE d FROM (SELECT Id FROM del_m_s1) d", ;
            "DELETE del_m_t FROM no_such_delete_src_99 WHERE del_m_t.Id = no_such_delete_src_99.Id" }
            TRY
                VAR fromAt := invalidSql:IndexOf(" FROM ", StringComparison.Ordinal)
                PRIVATE deleteTarget := invalidSql:Substring(6, fromAt - 6):Trim()
                PRIVATE deleteSources := invalidSql:Substring(fromAt + 6)
                DELETE &deleteTarget FROM &deleteSources
            CATCH AS Exception
                rejectedCount++
            END TRY
        NEXT
        Xunit.Assert.Equal(3, rejectedCount)
        Xunit.Assert.True(String.Equals(Alias(), "del_m_t", StringComparison.OrdinalIgnoreCase))
        Xunit.Assert.Equal("Id = 9", DbFilter())
        DbGoTop()
        Xunit.Assert.Equal(9, (INT)FieldGet(1))
        DbSetFilter(NULL)
    FINALLY
        RuntimeState.Optimize := previousOptimize
        SetDeleted(previousDeleted)
        FOREACH VAR a IN <STRING>{"del_m_t", "del_m_s1", "del_m_s2", "del_m_sub", "del_m_check", "del_self"}
            IF Used(a)
                (a)->DbCloseArea()
            ENDIF
        NEXT
    END TRY
    RETURN

FUNCTION TestCurrencyAggregates(disableOptimizations AS LOGIC) AS VOID
    CREATE CURSOR cur_amt (Grp I, Amt Y NULL)
    AppendCurrencyAggregateRow(1, (CURRENCY)500000000000000.0000m)
    AppendCurrencyAggregateRow(1, (CURRENCY)0.0003m)
    AppendCurrencyAggregateRow(1, (CURRENCY)-500000000000000.0000m)
    AppendCurrencyAggregateRow(2, (CURRENCY)0.0001m)
    AppendCurrencyAggregateRow(2, (CURRENCY)0.0002m)
    AppendCurrencyAggregateRow(3, (CURRENCY)-0.0001m)
    AppendCurrencyAggregateRow(3, (CURRENCY)-0.0002m)
    AppendCurrencyAggregateRow(4, DBNull.Value)
    SELECT Grp, SUM((a.Amt)) AS Total, AVG(a.Amt) AS Mean ;
        FROM cur_amt a GROUP BY Grp ORDER BY Grp
    VAR schema := DbStruct()
    FOR VAR column := 2 TO 3
        Xunit.Assert.Equal("Y:0", (STRING)schema[column][2])
        Xunit.Assert.Equal(8, (INT)schema[column][3])
    NEXT
    VerifyTable(4, "Currency aggregates preserve precision, rounding and NULL", TRUE, ;
        {{1, (CURRENCY)0.0003m, (CURRENCY)0.0001m}, {2, (CURRENCY)0.0003m, (CURRENCY)0.0002m}, ;
         {3, (CURRENCY)-0.0003m, (CURRENCY)-0.0002m}, {4, DBNull.Value, DBNull.Value}})

    SELECT SUM(d.Amt) AS Total, AVG(d.Amt) AS Mean ;
        FROM (SELECT Amt FROM cur_amt WHERE Grp = 99) d
    Xunit.Assert.Equal("Y:0", (STRING)DbStruct()[1][2])
    VerifyTable(1, "Empty Currency aggregates return NULL", TRUE, {{DBNull.Value, DBNull.Value}})

    AppendCurrencyAggregateRow(2, (CURRENCY)0.0002m)
    SELECT SUM(DISTINCT Amt) AS Total FROM cur_amt WHERE Grp = 2
    VerifyTable(1, "Currency DISTINCT removes duplicates", TRUE, {{(CURRENCY)0.0003m}})

    CREATE CURSOR cur_keys (Grp I)
    INSERT INTO cur_keys VALUES (1)
    INSERT INTO cur_keys VALUES (4)
    INSERT INTO cur_keys VALUES (5)
    VAR plansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
    SELECT k.Grp, (SELECT SUM(a.Amt) FROM cur_amt a WHERE a.Grp = k.Grp) AS Total ;
        FROM cur_keys k ORDER BY k.Grp
    IF !disableOptimizations
        Xunit.Assert.True(SqlOptimizationCount("CorrelatedScalarPlans") > plansBefore)
    ENDIF
    Xunit.Assert.Equal("Y:0", (STRING)DbStruct()[2][2])
    VerifyTable(3, "Correlated Currency SUM preserves values and NULLs", TRUE, ;
        {{1, (CURRENCY)0.0003m}, {4, DBNull.Value}, {5, DBNull.Value}})

    AppendCurrencyAggregateRow(9, (CURRENCY)600000000000000m)
    AppendCurrencyAggregateRow(9, (CURRENCY)600000000000000m)
    SELECT k.Grp, (SELECT AVG(a.Amt) FROM cur_amt a WHERE a.Grp = k.Grp) AS Mean ;
        FROM cur_keys k WHERE k.Grp = 1
    VerifyTable(1, "Unprobed overflow does not fail a correlated query", TRUE, {{1, (CURRENCY)0.0001m}})
    INSERT INTO cur_keys VALUES (9)
    LOCAL overflowed := FALSE AS LOGIC
    TRY
        SELECT (SELECT AVG(a.Amt) FROM cur_amt a WHERE a.Grp = k.Grp) AS Mean ;
            FROM cur_keys k WHERE k.Grp = 9
    CATCH error AS Exception
        overflowed := error:ToString():Contains("Currency value is out of range.")
    END TRY
    Xunit.Assert.True(overflowed)
    RETURN

STATIC FUNCTION AppendCurrencyAggregateRow(groupId AS INT, amount AS USUAL) AS VOID
    LOCAL previousArea := Select() AS DWORD
    DbSelectArea("cur_amt")
    TRY
        DbAppend()
        FieldPut(1, groupId)
        FieldPut(2, amount)
    FINALLY
        DbSelectArea(previousArea)
    END TRY
    RETURN


FUNCTION TestTemporalProjections() AS VOID
    LOCAL previousArea := VoDbGetSelect() AS DWORD
    TRY
        CREATE CURSOR temporal_src (Id I, DayVal D NULL, Stamp T NULL, FixedDay D)
        VAR sourceStamp := System.DateTime{2024, 1, 2, 12, 34, 56}
        INSERT INTO temporal_src VALUES (1, {^2024-01-02}, m.sourceStamp, {^2024-01-02})
        INSERT INTO temporal_src VALUES (2, .NULL., .NULL., SToD(""))
        LOCAL before := System.DateTime.Now:AddSeconds(-1) AS System.DateTime
        SELECT DATE() AS TodayVal, DATETIME() AS NowVal, dToT(DayVal) AS DayStamp, ;
            TTOD(Stamp) AS StampDay, DTOT(FixedDay) AS FixedStamp, DTOT(.NULL.) AS NullStamp ;
            FROM temporal_src ORDER BY Id INTO CURSOR temporal_result
        LOCAL after := System.DateTime.Now:AddSeconds(1) AS System.DateTime
        VerifyTemporalProjectionSchema()
        DbGoTop()
        VAR today := (System.DateTime)(DATE)FieldGet(1)
        VAR nowValue := (System.DateTime)FieldGet(2)
        Xunit.Assert.True(today >= before:Date .AND. today <= after:Date)
        Xunit.Assert.True(nowValue >= before .AND. nowValue <= after)
        Xunit.Assert.Equal(System.DateTime{2024, 1, 2}, (System.DateTime)FieldGet(3))
        Xunit.Assert.True((DATE)FieldGet(4) == {^2024-01-02})
        Xunit.Assert.True(IsNull(FieldGet(6)))
        DbSkip()
        Xunit.Assert.True(IsNull(FieldGet(3)) .AND. IsNull(FieldGet(4)))
        Xunit.Assert.True(Empty(FieldGet(5)))

        SELECT DATE() AS TodayVal, DATETIME() AS NowVal, DTOT(DayVal) AS DayStamp, ;
            TTOD(Stamp) AS StampDay, DTOT(FixedDay) AS FixedStamp, DTOT(.NULL.) AS NullStamp ;
            FROM temporal_src WHERE Id < 0 INTO CURSOR temporal_result
        VerifyTemporalProjectionSchema()
        Xunit.Assert.Equal(0, (INT)_TALLY)

        SELECT d.Id FROM (SELECT Id, DTOT(DayVal) AS DayStamp FROM temporal_src) d ;
            WHERE d.DayStamp = {^2024-01-02 00:00:00} INTO CURSOR temporal_result
        VerifyTable(1, "Derived projection retains its DateTime type", FALSE, {{1}})

        SELECT Id FROM temporal_src WHERE DayVal = ;
            (SELECT TTOD(Stamp) FROM temporal_src WHERE Id = 1) INTO CURSOR temporal_result
        VerifyTable(1, "Scalar projection retains its Date type", FALSE, {{1}})

        CREATE CURSOR temporal_left (Id I)
        INSERT INTO temporal_left VALUES (99)
        SELECT DTOT(s.FixedDay) AS DayStamp FROM temporal_left l ;
            LEFT JOIN temporal_src s ON l.Id = s.Id INTO CURSOR temporal_result
        DbGoTop()
        Xunit.Assert.True(IsNull(FieldGet(1)))

        SELECT UPPER("abc") AS OtherVal FROM temporal_src WHERE Id = 1 INTO CURSOR temporal_result
        Xunit.Assert.Equal(3, (INT)DbStruct()[1][3])

        LOCAL invalidRejected := FALSE AS LOGIC
        TRY
            SELECT DTOT(DayVal, DayVal) AS InvalidVal FROM temporal_src WHERE Id = 1 INTO CURSOR temporal_invalid
        CATCH AS Exception
            invalidRejected := TRUE
        END TRY
        Xunit.Assert.True(invalidRejected)
        Xunit.Assert.False(Used("temporal_invalid"))
    FINALLY
        FOREACH VAR cursorName IN <STRING>{"temporal_invalid", "temporal_result", "temporal_left", "temporal_src"}
            IF Used(cursorName)
                DbSelectArea(cursorName)
                DbCloseArea()
            ENDIF
        NEXT
        DbSelectArea(previousArea)
    END TRY
    RETURN

FUNCTION VerifyTemporalProjectionSchema() AS VOID
    VAR schema := DbStruct()
    VAR types := <STRING>{"D", "T", "T", "D", "T", "T"}
    FOR LOCAL i := 1 AS INT TO types:Length
        Xunit.Assert.Equal(types[i], ((STRING)schema[i][2]):Substring(0, 1))
        Xunit.Assert.Equal(8, (INT)schema[i][3])
        Xunit.Assert.Equal(0, (INT)schema[i][4])
        Xunit.Assert.Equal(i == 3 .OR. i == 4 .OR. i == 6, ;
            ((LONG)schema[i][6] & (LONG)XSharp.RDD.Enums.DBFFieldFlags.Nullable) != 0)
    NEXT
    RETURN

FUNCTION TestSelectSourceAcquisitionCleanup() AS VOID
    LOCAL previousDefault := SetDefault() AS STRING
    LOCAL directory := System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), ;
        "FoxSqlSourceCleanup" + Guid.NewGuid():ToString("N")) AS STRING
    TRY
        System.IO.Directory.CreateDirectory(directory)
        SetDefault(directory)
        CREATE TABLE CleanupSourceA (Id I)
        INSERT INTO CleanupSourceA VALUES (1)
        DbCloseArea("CleanupSourceA")
        CREATE TABLE CleanupSourceB (Id I)
        INSERT INTO CleanupSourceB VALUES (1)
        DbCloseArea("CleanupSourceB")
        CREATE CURSOR CleanupCaller (Id I)
        LOCAL callerArea := VoDbGetSelect() AS DWORD

        FOREACH VAR sql IN <STRING>{ ;
            "SELECT Id FROM MissingCleanupSource", ;
            "SELECT a.Id FROM CleanupSourceA a, CleanupSourceB b, MissingCleanupSource m", ;
            "SELECT a.Id FROM CleanupSourceA a LEFT JOIN MissingCleanupSource m ON a.Id = m.Id", ;
            "SELECT d.Id FROM (SELECT a.Id FROM CleanupSourceA a, MissingCleanupSource m) d", ;
            "SELECT a.Id FROM CleanupSourceA a WHERE a.Id = (SELECT Id FROM CleanupCaller UNION ALL SELECT Id FROM CleanupSourceB)"}
            LOCAL failed := FALSE AS LOGIC
            TRY
                IF sql:Contains("UNION ALL")
                    INSERT INTO CleanupCaller VALUES (1)
                ENDIF
                DbSelectArea(callerArea)
                VAR parser := SQLParser{XTokenList{XSqlLexer{sql + " INTO CURSOR CleanupAcquireResult"}:AllTokens()}}
                Xunit.Assert.True(parser:ParseSelectStatement(OUT VAR query), parser:Error)
                XSharp.VFP.FoxEmbeddedSQL.ExecuteSelect(query)
            CATCH ex AS Error
                Xunit.Assert.Contains(IIF(sql:Contains("UNION ALL"), "more than one record", "MissingCleanupSource"), ex:Message, StringComparison.OrdinalIgnoreCase)
                failed := TRUE
            END TRY
            Xunit.Assert.True(failed, sql)
            Xunit.Assert.Equal(callerArea, VoDbGetSelect())
            Xunit.Assert.True(Used("CleanupCaller"))
            Xunit.Assert.False(Used("CleanupSourceA"))
            Xunit.Assert.False(Used("CleanupSourceB"))
            Xunit.Assert.False(Used("CleanupAcquireResult"))
        NEXT

        SELECT Id FROM CleanupSourceA INTO CURSOR CleanupAcquireResult
        VerifyTable(1, "Successful SELECT should release its automatically opened source", TRUE, {{1}})
        Xunit.Assert.False(Used("CleanupSourceA"))
        SELECT Id FROM CleanupSourceA INTO CURSOR CleanupSourceA
        Xunit.Assert.True(Used("CleanupSourceA"))
        VerifyTable(1, "Self-replacing SELECT should retain the result cursor", TRUE, {{1}})
    FINALLY
        FOREACH VAR sourceAlias IN <STRING>{"CleanupSourceA", "CleanupSourceB", "CleanupCaller", "CleanupAcquireResult"}
            IF Used(sourceAlias)
                DbCloseArea(sourceAlias)
            ENDIF
        NEXT
        SetDefault(previousDefault)
        IF System.IO.Directory.Exists(directory)
            System.IO.Directory.Delete(directory, TRUE)
        ENDIF
    END TRY
    RETURN

FUNCTION TestFlexibleSelectInto() AS VOID
    CREATE CURSOR flexible_src (Id I)
    INSERT INTO flexible_src VALUES (1)
    INSERT INTO flexible_src VALUES (2)

    SELECT Id, COUNT(*) AS Total FROM flexible_src WHERE Id > 0 INTO CURSOR flexible_group READWRITE NOFILTER ;
        GROUP BY Id HAVING COUNT(*) = 1 ORDER BY Id DESC
    VerifyTable(2, "Early INTO should preserve grouping and ordering", TRUE, {{2, 1}, {1, 1}})
    Xunit.Assert.Equal(2, (INT)_TALLY)

    SELECT Id INTO CURSOR flexible_union FROM flexible_src WHERE Id = 1 ;
        UNION ALL SELECT Id FROM flexible_src ORDER BY Id DESC
    VerifyTable(3, "The first branch destination should receive the whole UNION ALL", TRUE, {{2}, {1}, {1}})
    Xunit.Assert.Equal(3, (INT)_TALLY)

    SELECT Id FROM flexible_src WHERE Id = 1 UNION SELECT Id FROM flexible_src ;
        INTO CURSOR flexible_distinct ORDER BY Id DESC
    VerifyTable(2, "The final branch destination should receive the deduplicated UNION", TRUE, {{2}, {1}})

    LOCAL callerArea := VoDbGetSelect() AS DWORD
    TRY
        SELECT Id INTO CURSOR flexible_invalid FROM flexible_src INTO CURSOR flexible_second
        THROW InvalidOperationException{"Duplicate INTO should fail"}
    CATCH error AS Exception WHEN error:Message:Contains("only one INTO destination")
        Xunit.Assert.False(Used("flexible_invalid"))
        Xunit.Assert.False(Used("flexible_second"))
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())
    END TRY
    RETURN

FUNCTION TestNestedDerivedSources() AS VOID
    CREATE CURSOR nested_sales (Id I, Qty I NULL)
    INSERT INTO nested_sales VALUES (1, 4)
    INSERT INTO nested_sales VALUES (1, .NULL.)
    INSERT INTO nested_sales VALUES (2, 1)
    INSERT INTO nested_sales VALUES (3, 5)
    CREATE CURSOR nested_keys (Id I)
    INSERT INTO nested_keys VALUES (1)
    INSERT INTO nested_keys VALUES (1)
    INSERT INTO nested_keys VALUES (2)

    LOCAL areas := XSharp.__FoxArray{} AS ARRAY
    LOCAL initialCount := AUsed(areas) AS DWORD
    LOCAL callerArea := VoDbGetSelect() AS DWORD
    FOREACH VAR unionOp IN <STRING>{"UNION ALL", "UNION"}
        VAR sql := "SELECT g.KeyId, g.Total, r.RightId FROM " + ;
            "(SELECT x.Id AS KeyId, SUM(x.Qty) AS Total FROM nested_sales x " + ;
            "GROUP BY x.Id HAVING SUM(x.Qty) >= 4) g " + ;
            "LEFT JOIN (SELECT x.Id AS RightId FROM " + ;
            "(SELECT Id FROM nested_keys " + unionOp + " SELECT Id FROM nested_keys WHERE Id = 1) x) r " + ;
            "ON g.KeyId = r.RightId ORDER BY g.KeyId INTO CURSOR nested_result"
        VAR parser := SQLParser{XTokenList{XSqlLexer{sql}:AllTokens()}}
        Xunit.Assert.True(parser:ParseSelectStatement(OUT VAR query), parser:Error)
        FOR LOCAL pass := 1 AS INT TO 2
            XSharp.VFP.FoxEmbeddedSQL.ExecuteSelect(query)
            IF unionOp == "UNION ALL"
                VerifyTable(5, sql, FALSE, {{1, 4, 1}, {1, 4, 1}, {1, 4, 1}, {1, 4, 1}, {3, 5, .NULL.}})
            ELSE
                VerifyTable(2, sql, FALSE, {{1, 4, 1}, {3, 5, .NULL.}})
            ENDIF
            VAR schema := DbStruct()
            Xunit.Assert.Equal("KEYID", Upper((STRING)schema[1][1]))
            Xunit.Assert.Equal("TOTAL", Upper((STRING)schema[2][1]))
            Xunit.Assert.Equal("RIGHTID", Upper((STRING)schema[3][1]))
            Xunit.Assert.Equal("I", (STRING)schema[1][2])
            Xunit.Assert.Equal("I:0", (STRING)schema[3][2])
            DbCloseArea("nested_result")
            Xunit.Assert.Equal(initialCount, AUsed(areas))
        NEXT
    NEXT

    SELECT x.Id, r.RightId FROM nested_sales x ;
        LEFT JOIN (SELECT x.Id AS RightId FROM ;
            (SELECT Id FROM nested_keys WHERE Id < 0 ORDER BY Id DESC) x) r ;
        ON x.Id = r.RightId ORDER BY x.Id INTO CURSOR nested_result
    VerifyTable(4, "An empty nested source should NULL-extend every left row", FALSE, ;
        {{1, .NULL.}, {1, .NULL.}, {2, .NULL.}, {3, .NULL.}})
    DbCloseArea("nested_result")

    DbSelectArea(callerArea)
    LOCAL rejected := FALSE AS LOGIC
    TRY
        SELECT x.Id FROM nested_sales x ;
            INNER JOIN (SELECT d.Id FROM ;
                (SELECT k.Id FROM nested_keys k WHERE k.Id = x.Id) d) r ;
            ON x.Id = r.Id INTO CURSOR nested_result
    CATCH ex AS Error
        Xunit.Assert.Contains("cannot be correlated", ex:Message, StringComparison.OrdinalIgnoreCase)
        rejected := TRUE
    END TRY
    Xunit.Assert.True(rejected)
    Xunit.Assert.False(Used("nested_result"))
    Xunit.Assert.Equal(callerArea, VoDbGetSelect())
    Xunit.Assert.Equal(initialCount, AUsed(areas))
    RETURN

GLOBAL SqlDynamicNullUdfCalls := 0 AS INT

FUNCTION SqlDynamicIntUdf(id AS INT) AS USUAL
    IF id == 1
        RETURN .NULL.
    ENDIF
    RETURN id * 100

FUNCTION SqlDynamicStringUdf(id AS INT) AS USUAL
    IF id == 1
        RETURN .NULL.
    ENDIF
    IF id >= 100
        RETURN Replicate("X", 270)
    ENDIF
    RETURN "val_" + AllTrim(Str(id))

FUNCTION SqlDynamicDateUdf(id AS INT) AS USUAL
    IF id == 1
        RETURN .NULL.
    ENDIF
    RETURN {^2025-06-15} + id

FUNCTION SqlDynamicDateTimeUdf(id AS INT) AS USUAL
    RETURN System.DateTime{2025, 6, 15, 9, 30, id}

FUNCTION SqlDynamicCurrencyUdf(id AS INT) AS USUAL
    RETURN (CURRENCY)(id * 12.3456m)

FUNCTION SqlDynamicDecimalUdf(id AS INT) AS USUAL
    RETURN (System.Decimal)id + 0.123456m

FUNCTION SqlDynamicLogicUdf(id AS INT) AS USUAL
    RETURN (id % 2) == 0

FUNCTION SqlDynamicNullOnlyUdf(id AS INT) AS USUAL
    SqlDynamicNullUdfCalls++
    RETURN .NULL.

FUNCTION SqlDynamicThrowUdf(id AS INT) AS USUAL
    THROW Error{"Dynamic UDF error for id " + id:ToString()}

FUNCTION VerifySchemaColumn(schema AS ARRAY, columnIndex AS INT, expectedType AS STRING, ;
    expectedWidth AS INT, expectedDecimals AS INT, expectedNullable AS LOGIC) AS VOID
    VAR col := (ARRAY)schema[columnIndex]
    VAR actualType := ((STRING)col[2]):ToUpperInvariant()
    VAR actualCode := IIF(actualType:Length >= 1, actualType:Substring(0, 1), "")
    Xunit.Assert.Equal(expectedType, actualCode)
    IF expectedWidth >= 0
        Xunit.Assert.Equal(expectedWidth, (INT)col[3])
    ENDIF
    IF expectedDecimals >= 0
        Xunit.Assert.Equal(expectedDecimals, (INT)col[4])
    ENDIF
    LOCAL actualNullable := ((LONG)col[6] & (LONG)XSharp.RDD.Enums.DBFFieldFlags.Nullable) != 0 AS LOGIC
    Xunit.Assert.Equal(expectedNullable, actualNullable)
    RETURN

FUNCTION TestSelectProjectionNaming() AS VOID
    LOCAL previousArea := VoDbGetSelect() AS DWORD
    LOCAL databaseDirectory := System.IO.Path.Combine(System.IO.Directory.GetCurrentDirectory(), ;
        "FoxSqlNamingView" + Guid.NewGuid():ToString("N")) AS STRING
    LOCAL previousDatabase := XSharp.RDD.Dbc.GetCurrent() AS XSharp.RDD.DbcDatabase
    LOCAL previousDefault := SetDefault() AS STRING
    TRY
        CREATE CURSOR naming_src (Id I, Name C(10), Amount N(8, 2))
        INSERT INTO naming_src VALUES (1, "Alice", 10.50)
        INSERT INTO naming_src VALUES (2, "Bob", 20.25)

        // 1. Unnamed expressions receive sequential EXP_1, EXP_2, ... names.
        SELECT Id + 1, UPPER(Name), 42, "hi", (Id), (SELECT MAX(Id) FROM naming_src) ;
            FROM naming_src ORDER BY Id INTO CURSOR naming_res
        Xunit.Assert.Equal(6, (INT)FCount())
        Xunit.Assert.Equal("EXP_1", FieldName(1))
        Xunit.Assert.Equal("EXP_2", FieldName(2))
        Xunit.Assert.Equal("EXP_3", FieldName(3))
        Xunit.Assert.Equal("EXP_4", FieldName(4))
        Xunit.Assert.Equal("EXP_5", FieldName(5))
        Xunit.Assert.Equal("EXP_6", FieldName(6))
        VerifyTable(2, "Unnamed expression values should match", TRUE, ;
            {{2, "ALICE", 42, "hi", 1, 2}, {3, "BOB", 42, "hi", 2, 2}})

        // 2. Unnamed aggregates follow VFP naming: CNT, SUM_<col>, AVG_<col>, MIN_<col>, MAX_<col>, CNT_<col>, EXP_1 for expressions.
        SELECT COUNT(*), CNT(*), SUM(Amount), AVG(Amount), MIN(Name), MAX(Name), COUNT(Id), SUM(Amount * 2) ;
            FROM naming_src INTO CURSOR naming_res
        Xunit.Assert.Equal(8, (INT)FCount())
        Xunit.Assert.Equal("CNT_A", FieldName(1))
        Xunit.Assert.Equal("CNT_B", FieldName(2))
        Xunit.Assert.Equal("SUM_AMOUNT", FieldName(3))
        Xunit.Assert.Equal("AVG_AMOUNT", FieldName(4))
        Xunit.Assert.Equal("MIN_NAME", FieldName(5))
        Xunit.Assert.Equal("MAX_NAME", FieldName(6))
        Xunit.Assert.Equal("CNT_ID", FieldName(7))
        Xunit.Assert.Equal("EXP_1", FieldName(8))
        DbCloseArea("naming_res")

        // 3. Single COUNT(*) gets CNT; duplicate aggregate names keep the full name with _A/_B suffixes.
        SELECT COUNT(*), SUM(Amount), SUM(Amount) FROM naming_src INTO CURSOR naming_res
        Xunit.Assert.Equal("CNT", FieldName(1))
        Xunit.Assert.Equal("SUM_AMOUNT_A", FieldName(2))
        Xunit.Assert.Equal("SUM_AMOUNT_B", FieldName(3))
        DbCloseArea("naming_res")

        // 4. Explicit EXP_1 alias preserves its name; unnamed expressions skip EXP_1.
        SELECT 1 AS Exp_1, Id + 1, Id + 2 FROM naming_src ORDER BY Id INTO CURSOR naming_res
        Xunit.Assert.Equal("EXP_1", FieldName(1))
        Xunit.Assert.Equal("EXP_2", FieldName(2))
        Xunit.Assert.Equal("EXP_3", FieldName(3))
        DbCloseArea("naming_res")

        // 5. Duplicate explicit EXP_1 aliases get _A/_B and unnamed expression skips EXP_1 to EXP_2.
        SELECT 1 AS Exp_1, 2 AS Exp_1, Id + 1 FROM naming_src ORDER BY Id INTO CURSOR naming_res
        Xunit.Assert.Equal("EXP_1_A", FieldName(1))
        Xunit.Assert.Equal("EXP_1_B", FieldName(2))
        Xunit.Assert.Equal("EXP_2", FieldName(3))
        DbCloseArea("naming_res")

        // 6. Distinct long aliases can share a physical prefix.
        SELECT Id AS VeryLongName1, Id AS VeryLongName2, Id AS VeryLong_A ;
            FROM naming_src ORDER BY Id INTO CURSOR naming_res
        Xunit.Assert.Equal("VERYLONGNAME1", FieldName(1))
        Xunit.Assert.Equal("VERYLONGNAME2", FieldName(2))
        Xunit.Assert.Equal("VERYLONG_A", FieldName(3))
        DbCloseArea("naming_res")

        // The base names fit in ten characters. Their generated suffixes do not.
        SELECT Id AS LongChoice, Amount AS LongChoice, Name AS LongChoi_A FROM naming_src INTO CURSOR naming_res
        Xunit.Assert.Equal("LONGCHOICE_A", FieldName(1))
        Xunit.Assert.Equal("LONGCHOICE_B", FieldName(2))
        Xunit.Assert.Equal(1, (INT)FieldPos("LONGCHOI_B"))
        Xunit.Assert.Equal(2, (INT)FieldPos("LONGCHOI_C"))
        Xunit.Assert.Equal(3, (INT)FieldPos("LONGCHOI_A"))
        DbCloseArea("naming_res")

        // 7. ORDER BY EXP_1 and derived table referencing EXP_1.
        SELECT Id + 10 FROM naming_src ORDER BY Exp_1 DESC INTO CURSOR naming_res
        VerifyTable(2, "ORDER BY Exp_1 should sort by unnamed expression", TRUE, {{12}, {11}})

        SELECT d.Exp_1 FROM (SELECT Id + 5 FROM naming_src) d ORDER BY d.Exp_1 INTO CURSOR naming_res
        VerifyTable(2, "Derived table should expose EXP_1", TRUE, {{6}, {7}})

        // 8. CREATE VIEW reuses EXP_1/EXP_2 naming consistently.
        System.IO.Directory.CreateDirectory(databaseDirectory)
        SetDefault(databaseDirectory)
        LOCAL dbPath := System.IO.Path.Combine(databaseDirectory, "NamingDbc") AS STRING
        LOCAL dbName := System.IO.Path.GetFileName(dbPath):ToUpper() AS STRING
        Xunit.Assert.True(XSharp.RDD.Dbc.Create(dbPath) .AND. XSharp.RDD.Dbc.Open(dbPath, FALSE, FALSE, FALSE))
        XSharp.RDD.Dbc.Select(dbName)
        CREATE SQL VIEW NamingView AS SELECT Id, Id + 1, UPPER(Name) FROM naming_src
        VAR viewObj := XSharp.RDD.DbcManager.ActiveDatabase:FindView("NamingView")
        Xunit.Assert.NotNull(viewObj)
        Xunit.Assert.Equal(3, viewObj:Fields:Count)
        Xunit.Assert.Equal("Id", viewObj:Fields[0]:ObjectName)
        Xunit.Assert.Equal("EXP_1", viewObj:Fields[1]:ObjectName)
        Xunit.Assert.Equal("EXP_2", viewObj:Fields[2]:ObjectName)
        DROP VIEW NamingView
    FINALLY
        FOREACH VAR aliasName IN <STRING>{"naming_res", "naming_src"}
            IF Used(aliasName)
                DbCloseArea(aliasName)
            ENDIF
        NEXT
        IF XSharp.RDD.Dbc.GetCurrent() != previousDatabase
            XSharp.RDD.Dbc.Close("NAMINGDBC")
            IF previousDatabase != NULL_OBJECT
                XSharp.RDD.Dbc.Select(previousDatabase:Name)
            ENDIF
        ENDIF
        SetDefault(previousDefault)
        IF System.IO.Directory.Exists(databaseDirectory)
            System.IO.Directory.Delete(databaseDirectory, TRUE)
        ENDIF
        DbSelectArea(previousArea)
    END TRY
    RETURN

FUNCTION TestSelectProjectionTypeInference() AS VOID
    LOCAL previousArea := VoDbGetSelect() AS DWORD
    TRY
        CREATE CURSOR infer_src (Id I, Name C(12), VarCol V(10), Price N(8, 2), ;
            NullPrice N(8, 2) NULL, PriceY Y, OrderDate D, NullDate D NULL, ;
            Stamp T, Active L, EmptyStr C(8) NULL)
        VAR stamp1 := System.DateTime{2025, 1, 10, 8, 15, 0}
        VAR stamp2 := System.DateTime{2025, 2, 20, 14, 30, 0}
        INSERT INTO infer_src VALUES (1, "Alice", "v1", 10.50, .NULL., $25.50, {^2025-01-10}, .NULL., m.stamp1, .T., .NULL.)
        INSERT INTO infer_src VALUES (2, "Bob", "v22", 20.25, 15.75, $40.00, {^2025-02-20}, {^2025-03-01}, m.stamp2, .F., "present")
        INSERT INTO infer_src VALUES (3, "Charlie", "v333", 30.00, 5.00, $10.00, {^2025-04-05}, {^2025-04-06}, m.stamp2, .T., "")

        // 1. Static function inference — verify identical schema on both populated AND 0-row queries.
        FOREACH VAR whereClause IN <STRING>{"Id > 0", "Id < 0"}
            SELECT ;
                NVL(NullPrice, 0) AS NvlNum, ;
                NVL(NullDate, {^2025-01-01}) AS NvlDate, ;
                NVL(NullDate, DATETIME()) AS NvlDt, ;
                EVL(EmptyStr, 'fallback') AS EvlStr, ;
                IIF(Active, Price, 0) AS IifNum, ;
                IIF(Active, .NULL., 'abc') AS IifNullStr, ;
                ICASE(Id = 1, 'One', Id = 2, 'TwoHundred', 'Other') AS IcaseDef, ;
                ICASE(Id = 1, 'One', Id = 2, 'Two') AS IcaseNoDef, ;
                UPPER(Name) AS UpName, LOWER(Name) AS LoName, ALLTRIM(Name) AS TrimName, ;
                LEFT(Name, 4) AS LeftName, RIGHT(Name, 3) AS RightName, ;
                SUBSTR(Name, 2, 5) AS SubLen, SUBSTR(Name, 5) AS SubRest, ;
                PADR(Name, 20) AS PadName, SPACE(6) AS SpaceCol, ;
                REPLICATE('ab', 3) AS RepCol, CHR(65) AS ChrCol, VARTYPE(Name) AS VtCol, ;
                STR(Id, 5) AS StrCol, DTOS(OrderDate) AS DtosCol, DTOC(OrderDate) AS DtocCol, ;
                CTOD('2025-01-02') AS CtodCol, STOD('20250102') AS StodCol, GOMONTH(OrderDate, 1) AS GoMonCol, ;
                YEAR(OrderDate) AS YrCol, MONTH(OrderDate) AS MoCol, DAY(OrderDate) AS DyCol, ;
                LEN(Name) AS LenCol, VAL('12.5') AS ValCol, INT(Price) AS IntCol, ;
                ROUND(Price, 1) AS RndCol, ABS(Price) AS AbsCol, MOD(Id, 2) AS ModCol, ;
                RECNO() AS RecCol, EMPTY(NullPrice) AS EmpCol, DELETED() AS DelCol, ;
                BETWEEN(Id, 1, 3) AS BetCol, MAX(Id, 10) AS MaxArgCol, CAST(.NULL. AS L) AS TypedNull ;
                FROM infer_src WHERE &whereClause ORDER BY Id INTO CURSOR infer_res
            VAR s := DbStruct()
            VerifySchemaColumn(s, 1, "N", 8, 2, TRUE)        // NVL(NullPrice, 0)
            VerifySchemaColumn(s, 2, "D", 8, 0, TRUE)        // NVL(NullDate, date)
            VerifySchemaColumn(s, 3, "T", 8, 0, TRUE)        // NVL(NullDate, DATETIME())
            VerifySchemaColumn(s, 4, "C", 8, 0, TRUE)        // EVL(EmptyStr, 'fallback') preserves NULL from arg 1
            VerifySchemaColumn(s, 5, "N", 8, 2, FALSE)       // IIF(Active, Price, 0)
            VerifySchemaColumn(s, 6, "C", 3, 0, TRUE)        // IIF(Active, .NULL., 'abc')
            VerifySchemaColumn(s, 7, "C", 3, 0, FALSE)       // ICASE with default
            VerifySchemaColumn(s, 8, "C", 3, 0, TRUE)        // ICASE without default
            VerifySchemaColumn(s, 9, "C", 12, 0, FALSE)      // UPPER(Name)
            VerifySchemaColumn(s, 10, "C", 12, 0, FALSE)     // LOWER(Name)
            VerifySchemaColumn(s, 11, "C", 12, 0, FALSE)     // ALLTRIM(Name)
            VerifySchemaColumn(s, 12, "C", 4, 0, FALSE)      // LEFT(Name, 4)
            VerifySchemaColumn(s, 13, "C", 3, 0, FALSE)      // RIGHT(Name, 3)
            VerifySchemaColumn(s, 14, "C", 5, 0, FALSE)      // SUBSTR(Name, 2, 5)
            VerifySchemaColumn(s, 15, "C", 8, 0, FALSE)      // SUBSTR(Name, 5)
            VerifySchemaColumn(s, 16, "C", 20, 0, FALSE)     // PADR(Name, 20)
            VerifySchemaColumn(s, 17, "C", 6, 0, FALSE)      // SPACE(6)
            VerifySchemaColumn(s, 18, "C", 6, 0, FALSE)      // REPLICATE('ab', 3)
            VerifySchemaColumn(s, 19, "C", 1, 0, FALSE)      // CHR(65)
            VerifySchemaColumn(s, 20, "C", 1, 0, FALSE)      // VARTYPE(Name)
            VerifySchemaColumn(s, 21, "C", 5, 0, FALSE)      // STR(Id, 5)
            VerifySchemaColumn(s, 22, "C", 8, 0, FALSE)      // DTOS(OrderDate)
            VerifySchemaColumn(s, 23, "C", 10, 0, FALSE)     // DTOC(OrderDate)
            VerifySchemaColumn(s, 24, "D", 8, 0, FALSE)      // CTOD(...)
            VerifySchemaColumn(s, 25, "D", 8, 0, FALSE)      // STOD(...)
            VerifySchemaColumn(s, 26, "D", 8, 0, FALSE)      // GOMONTH(...)
            VerifySchemaColumn(s, 27, "N", 5, 0, FALSE)      // YEAR(...)
            VerifySchemaColumn(s, 28, "N", 3, 0, FALSE)      // MONTH(...)
            VerifySchemaColumn(s, 29, "N", 3, 0, FALSE)      // DAY(...)
            VerifySchemaColumn(s, 30, "N", 10, 0, FALSE)     // LEN(...)
            VerifySchemaColumn(s, 31, "N", 7, 2, FALSE)      // VAL(...)
            VerifySchemaColumn(s, 32, "N", 8, 0, FALSE)      // INT(Price)
            VerifySchemaColumn(s, 33, "N", 9, 1, FALSE)      // ROUND(Price, 1)
            VerifySchemaColumn(s, 34, "N", 8, 2, FALSE)      // ABS(Price)
            VerifySchemaColumn(s, 35, "N", 12, 0, FALSE)     // MOD(Id, 2)
            VerifySchemaColumn(s, 36, "N", 10, 0, FALSE)     // RECNO()
            VerifySchemaColumn(s, 37, "L", 1, 0, FALSE)      // EMPTY(NullPrice)
            VerifySchemaColumn(s, 38, "L", 1, 0, FALSE)      // DELETED()
            VerifySchemaColumn(s, 39, "L", 1, 0, FALSE)      // BETWEEN(Id, 1, 3)
            VerifySchemaColumn(s, 40, "N", 11, 0, FALSE)     // MAX(Id, 10)
            VerifySchemaColumn(s, 41, "L", 1, 0, TRUE)       // CAST(.NULL. AS L)
            IF whereClause == "Id > 0"
                DbGoTop()
                Xunit.Assert.Equal(0.0d, Convert.ToDouble(FieldGet(1)))
                Xunit.Assert.True((DATE)FieldGet(2) == {^2025-01-01})
                Xunit.Assert.True(IsNull(FieldGet(4)))
                Xunit.Assert.True(IsNull(FieldGet(6)))
                Xunit.Assert.Equal("One", AllTrim((STRING)FieldGet(7)))
                Xunit.Assert.Equal("ALICE", AllTrim((STRING)FieldGet(9)))
                Xunit.Assert.Equal("Alic", (STRING)FieldGet(12))
                Xunit.Assert.Equal(2025, Convert.ToInt32(FieldGet(27)))
                Xunit.Assert.Equal(1, Convert.ToInt32(FieldGet(28)))
                Xunit.Assert.Equal(10, Convert.ToInt32(FieldGet(29)))
                Xunit.Assert.Equal(10.5d, Convert.ToDouble(FieldGet(33)))
                Xunit.Assert.False((LOGIC)FieldGet(37))
                Xunit.Assert.True((LOGIC)FieldGet(39))
                Xunit.Assert.Equal(10, Convert.ToInt32(FieldGet(40)))
                Xunit.Assert.True(IsNull(FieldGet(41)))
                DbSkip(2)
                Xunit.Assert.Equal("fallback", AllTrim((STRING)FieldGet(4)))
            ELSE
                Xunit.Assert.Equal(0, (INT)_TALLY)
            ENDIF
            DbCloseArea("infer_res")
        NEXT

        // 2. Non-column MIN/MAX aggregates preserve expression types (not N(20,4)).
        SELECT MAX(UPPER(Name)) AS MaxUp, MIN(LEFT(Name, 3)) AS MinLeft, MAX(DTOT(OrderDate)) AS MaxDt ;
            FROM infer_src INTO CURSOR infer_res
        VAR aggSchema := DbStruct()
        VerifySchemaColumn(aggSchema, 1, "C", 12, 0, TRUE)
        VerifySchemaColumn(aggSchema, 2, "C", 3, 0, TRUE)
        VerifySchemaColumn(aggSchema, 3, "T", 8, 0, TRUE)
        DbGoTop()
        Xunit.Assert.Equal("CHARLIE", AllTrim((STRING)FieldGet(1)))
        Xunit.Assert.Equal("Ali", (STRING)FieldGet(2))
        Xunit.Assert.Equal(System.DateTime{2025, 4, 5}, (System.DateTime)FieldGet(3))
        DbCloseArea("infer_res")

        // 3. Date, DateTime, Currency, VarChar, Memo, and NULL arithmetic.
        SELECT OrderDate + 7 AS NextWeek, OrderDate - {^2025-01-01} AS DayDiff, ;
            Stamp + 60 AS PlusMin, PriceY * 2 AS DoubleY, PriceY + PriceY AS SumY, ;
            Name - "!" AS TrimCat, VarCol + "!" AS VarCat, ;
            CAST(REPLICATE("x", 150) + REPLICATE("y", 150) AS M) AS LongMemo, Price + CAST(NULL AS N(8,2)) AS NullSum ;
            FROM infer_src WHERE Id = 1 INTO CURSOR infer_res
        VAR arithSchema := DbStruct()
        VerifySchemaColumn(arithSchema, 1, "D", 8, 0, FALSE)
        VerifySchemaColumn(arithSchema, 2, "N", 10, 0, FALSE)
        VerifySchemaColumn(arithSchema, 3, "T", 8, 0, FALSE)
        VerifySchemaColumn(arithSchema, 4, "Y", 8, 4, FALSE)
        VerifySchemaColumn(arithSchema, 5, "Y", 8, 4, FALSE)
        VerifySchemaColumn(arithSchema, 6, "C", 13, 0, FALSE)
        VerifySchemaColumn(arithSchema, 7, "V", 11, 0, FALSE)
        VerifySchemaColumn(arithSchema, 8, "M", 4, 0, FALSE)
        VerifySchemaColumn(arithSchema, 9, "N", 9, 2, TRUE)
        DbGoTop()
        Xunit.Assert.True((DATE)FieldGet(1) == {^2025-01-17})
        Xunit.Assert.Equal(9, Convert.ToInt32(FieldGet(2)))
        Xunit.Assert.Equal(stamp1:AddSeconds(60), (System.DateTime)FieldGet(3))
        Xunit.Assert.Equal((CURRENCY)51.00m, (CURRENCY)FieldGet(4))
        Xunit.Assert.Equal(300, ((STRING)FieldGet(8)):Length)
        Xunit.Assert.True(IsNull(FieldGet(9)))
        DbCloseArea("infer_res")

        // 4. Memory variables (PRIVATE MemVars) and X# LOCAL variables in projections.
        PRIVATE pnMemInt := 77
        PRIVATE pcMemStr := "HelloMem"
        PRIVATE pdMemDate := {^2026-03-14}
        PRIVATE pyMemCurr := $99.50
        PRIVATE plMemFlag := .T.
        LOCAL localInt := 42 AS INT
        LOCAL localStr := "LocalTxt" AS STRING
        SELECT m.pnMemInt AS MemInt, m.pcMemStr AS MemStr, m.pdMemDate AS MemDate, ;
            m.pyMemCurr AS MemCurr, m.plMemFlag AS MemFlag, localInt AS LocInt, localStr AS LocStr ;
            FROM infer_src WHERE Id = 1 INTO CURSOR infer_res
        VAR varSchema := DbStruct()
        VerifySchemaColumn(varSchema, 1, "I", 4, 0, FALSE)
        VerifySchemaColumn(varSchema, 2, "C", 8, 0, FALSE)
        VerifySchemaColumn(varSchema, 3, "D", 8, 0, FALSE)
        VerifySchemaColumn(varSchema, 4, "Y", 8, 4, FALSE)
        VerifySchemaColumn(varSchema, 5, "L", 1, 0, FALSE)
        VerifySchemaColumn(varSchema, 6, "I", 4, 0, TRUE)
        VerifySchemaColumn(varSchema, 7, "C", 8, 0, TRUE)
        VerifyTable(1, "MemVar and LOCAL values should round-trip with exact types", TRUE, ;
            {{77, "HelloMem", {^2026-03-14}, $99.50, .T., localInt, localStr}})

        // 5. A caller variable keeps inference deferred through the leading NULL row.
        PRIVATE probeOffset := 0
        SELECT Id, SqlDynamicIntUdf(Id+m.probeOffset) AS DynInt, SqlDynamicStringUdf(Id+m.probeOffset) AS DynStr, ;
            SqlDynamicDateUdf(Id+m.probeOffset) AS DynDate, IIF(Id = 3, OrderDate, SqlDynamicDateTimeUdf(Id+m.probeOffset)) AS DynDt, ;
            IIF(Id = 3, Price, SqlDynamicCurrencyUdf(Id+m.probeOffset)) AS DynCurr, ;
            IIF(Id = 3, 42.125, SqlDynamicDecimalUdf(Id+m.probeOffset)) AS DynDec, ;
            SqlDynamicLogicUdf(Id+m.probeOffset) AS DynLog ;
            FROM infer_src INTO CURSOR infer_res
        VAR dynSchema := DbStruct()
        VerifySchemaColumn(dynSchema, 2, "I", 4, 0, TRUE)
        VerifySchemaColumn(dynSchema, 3, "C", 5, 0, TRUE)
        VerifySchemaColumn(dynSchema, 4, "D", 8, 0, TRUE)
        VerifySchemaColumn(dynSchema, 5, "T", 8, 0, TRUE)
        VerifySchemaColumn(dynSchema, 6, "Y", 8, 4, TRUE)
        VerifySchemaColumn(dynSchema, 7, "N", 20, 6, TRUE)
        VerifySchemaColumn(dynSchema, 8, "L", 1, 0, TRUE)
        Xunit.Assert.Equal(3, (INT)RecCount())
        DbGoTop()
        Xunit.Assert.Equal(1, (INT)FieldGet(1))
        Xunit.Assert.True(IsNull(FieldGet(2)) .AND. IsNull(FieldGet(3)) .AND. IsNull(FieldGet(4)))
        DbSkip()
        Xunit.Assert.Equal(2, (INT)FieldGet(1))
        Xunit.Assert.Equal(200, (INT)FieldGet(2))
        Xunit.Assert.Equal("val_2", (STRING)FieldGet(3))
        Xunit.Assert.True((DATE)FieldGet(4) == {^2025-06-17})
        Xunit.Assert.Equal((CURRENCY)24.6912m, (CURRENCY)FieldGet(6))
        Xunit.Assert.True((LOGIC)FieldGet(8))
        DbSkip()
        Xunit.Assert.Equal(3, (INT)FieldGet(1))
        Xunit.Assert.Equal(300, (INT)FieldGet(2))
        // Once the schema is fixed, later rows still need date, currency and numeric conversions.
        Xunit.Assert.Equal(System.DateTime{2025, 4, 5}, (System.DateTime)FieldGet(5))
        Xunit.Assert.Equal((CURRENCY)30.00m, (CURRENCY)FieldGet(6))
        Xunit.Assert.Equal((REAL8)42.125, (REAL8)FieldGet(7))
        DbCloseArea("infer_res")

        // A numeric-looking string still conflicts with a dynamically bound numeric column.
        Xunit.Assert.Equal(9u, Xunit.Assert.ThrowsAny<Error>({ =>
            SELECT IIF(Id = 3, "42.125", SqlDynamicDecimalUdf(Id+m.probeOffset)) AS DynDec FROM infer_src INTO CURSOR infer_res
        }):SubCode)

        // 6. A long dynamic string needs an explicit Memo projection.
        CREATE CURSOR infer_memo_src (Id I)
        INSERT INTO infer_memo_src VALUES (100)
        Xunit.Assert.Equal(1903u, Xunit.Assert.ThrowsAny<Error>({ =>
            SELECT SqlDynamicStringUdf(Id) AS LongVal FROM infer_memo_src INTO CURSOR infer_res
        }):SubCode)
        SELECT CAST(SqlDynamicStringUdf(Id) AS M) AS LongVal FROM infer_memo_src INTO CURSOR infer_res
        VerifySchemaColumn(DbStruct(), 1, "M", 4, 0, FALSE)
        DbGoTop()
        Xunit.Assert.Equal(270, ((STRING)FieldGet(1)):Length)
        DbCloseArea("infer_res")

        // 7. Buffered ORDER BY + TOP + DISTINCT + GROUP BY + MAX(UDF) with dynamic projections.
        SELECT TOP 2 Id, SqlDynamicIntUdf(Id+m.probeOffset) AS DynInt FROM infer_src ORDER BY Id DESC INTO CURSOR infer_res
        VerifySchemaColumn(DbStruct(), 2, "I", 4, 0, TRUE)
        VerifyTable(2, "Buffered ORDER BY + TOP dynamic UDF should resolve types and sort", TRUE, ;
            {{3, 300}, {2, 200}})

        SELECT DISTINCT Active, MAX(SqlDynamicStringUdf(Id+m.probeOffset)) AS MaxDyn ;
            FROM infer_src GROUP BY Active ORDER BY Active INTO CURSOR infer_res
        VerifySchemaColumn(DbStruct(), 2, "C", 5, 0, TRUE)
        VerifyTable(2, "Grouped MAX(UDF) should infer dynamic string type", TRUE, ;
            {{.F., "val_2"}, {.T., "val_3"}})

        // 8. Self-replacing cursor and work-area reuse with dynamic projections.
        CREATE CURSOR infer_self (Id I)
        INSERT INTO infer_self VALUES (1)
        INSERT INTO infer_self VALUES (2)
        LOCAL selfArea := (DWORD)Select("infer_self") AS DWORD
        SELECT Id, SqlDynamicIntUdf(Id+m.probeOffset) AS DynInt FROM infer_self INTO CURSOR infer_self
        Xunit.Assert.Equal(selfArea, (DWORD)Select("infer_self"))
        VerifySchemaColumn(DbStruct(), 2, "I", 4, 0, TRUE)
        VerifyTable(2, "Self-replacing dynamic projection should retain values and work area", FALSE, ;
            {{1, .NULL.}, {2, 200}})

        // 9. 0-row and all-NULL dynamic UDF queries fall back to C(50) NULL; the argument is deferred.
        SqlDynamicNullUdfCalls := 0
        SELECT SqlDynamicNullOnlyUdf(Id+m.probeOffset) AS EmptyDyn FROM infer_src WHERE Id < 0 INTO CURSOR infer_res
        VerifySchemaColumn(DbStruct(), 1, "C", 50, 0, TRUE)
        Xunit.Assert.Equal(0, (INT)_TALLY)
        Xunit.Assert.Equal(0, SqlDynamicNullUdfCalls)
        DbCloseArea("infer_res")

        SELECT Id, SqlDynamicNullOnlyUdf(Id+m.probeOffset) AS AllNullDyn FROM infer_src ORDER BY Id INTO CURSOR infer_res
        VerifySchemaColumn(DbStruct(), 2, "C", 50, 0, TRUE)
        VerifyTable(3, "All-NULL dynamic projection should keep all rows", TRUE, ;
            {{1, .NULL.}, {2, .NULL.}, {3, .NULL.}})

        // 10. Derived table and correlated scalar subquery with newly inferred functions & dynamic UDFs.
        SELECT d.Id, d.UpName, d.DynInt FROM ;
            (SELECT Id, UPPER(Name) AS UpName, SqlDynamicIntUdf(Id+m.probeOffset) AS DynInt FROM infer_src) d ;
            WHERE d.Id = 2 INTO CURSOR infer_res
        VerifySchemaColumn(DbStruct(), 2, "C", 12, 0, FALSE)
        VerifySchemaColumn(DbStruct(), 3, "I", 4, 0, TRUE)
        VerifyTable(1, "Derived table should carry static and dynamic types to parent SELECT", TRUE, ;
            {{2, "BOB", 200}})

        SELECT s.Id, (SELECT UPPER(i.Name) FROM infer_src i WHERE i.Id = s.Id) AS CorUp, ;
            (SELECT NVL(i.NullPrice, 0) FROM infer_src i WHERE i.Id = s.Id) AS CorNvl ;
            FROM infer_src s ORDER BY s.Id INTO CURSOR infer_res
        VerifySchemaColumn(DbStruct(), 2, "C", 12, 0, TRUE)
        VerifySchemaColumn(DbStruct(), 3, "N", 8, 2, TRUE)
        VerifyTable(3, "Correlated scalar subqueries should infer function projection types", TRUE, ;
            {{1, "ALICE", 0.00}, {2, "BOB", 15.75}, {3, "CHARLIE", 5.00}})

        // 11. Negative case: dynamic UDF error cleans up target cursor and restores caller work area.
        DbSelectArea("infer_src")
        LOCAL callerArea := VoDbGetSelect() AS DWORD
        LOCAL udfFailed := FALSE AS LOGIC
        TRY
            SELECT Id, SqlDynamicThrowUdf(Id) AS Boom FROM infer_src INTO CURSOR infer_boom
        CATCH ex AS Error
            Xunit.Assert.Contains("Dynamic UDF error", ex:Message)
            udfFailed := TRUE
        END TRY
        Xunit.Assert.True(udfFailed)
        Xunit.Assert.False(Used("infer_boom"))
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())
    FINALLY
        FOREACH VAR aliasName IN <STRING>{"infer_boom", "infer_self", "infer_memo_src", "infer_res", "infer_src"}
            IF Used(aliasName)
                DbCloseArea(aliasName)
            ENDIF
        NEXT
        DbSelectArea(previousArea)
    END TRY
    RETURN

FUNCTION TestExtendedCorrelatedSubqueries() AS VOID
    LOCAL previousArea := VoDbGetSelect() AS DWORD
    LOCAL previousOptimize := RuntimeState.Optimize AS LOGIC
    LOCAL optimizationsDisabled := !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
    LOCAL tempDir := System.IO.Path.Combine(System.IO.Path.GetTempPath(), "xs_ecs_" + Guid.NewGuid():ToString("N")) AS STRING
    LOCAL oldDefault := SetDefault() AS STRING
    TRY
        System.IO.Directory.CreateDirectory(tempDir)
        SET OPTIMIZE ON
        SET DELETED OFF

        CREATE CURSOR ecs_cust (CustId I, Name C(10), Grp I, Discount N(6,2), MinAmt N(8,2), Region C(4))
        INSERT INTO ecs_cust VALUES (1, "ALICE",   10,  5.00, 100.00, "EAST")
        INSERT INTO ecs_cust VALUES (2, "BOB",     10, 10.00, 250.00, "WEST")
        INSERT INTO ecs_cust VALUES (3, "CHARLIE", 20,  0.00,  50.00, "EAST")
        INSERT INTO ecs_cust VALUES (4, "DANA",    20,  2.50,  10.00, "NORTH")

        CREATE CURSOR ecs_ord (OrdId I, Cid I, Amt N(8,2), Tag C(4))
        INSERT INTO ecs_ord VALUES (101, 1,  60.00, "A")
        INSERT INTO ecs_ord VALUES (102, 1,  80.00, "B")
        INSERT INTO ecs_ord VALUES (103, 2, 120.00, "A")
        INSERT INTO ecs_ord VALUES (104, 3, 200.00, "B")

        CREATE CURSOR ecs_item (ItemId I, Oid I, Region C(4), Price N(8,2))
        INSERT INTO ecs_item VALUES (1001, 101, "EAST",  60.00)
        INSERT INTO ecs_item VALUES (1002, 103, "EAST", 120.00)
        INSERT INTO ecs_item VALUES (1003, 104, "EAST", 200.00)
        INSERT INTO ecs_item VALUES (1004, 102, "WEST",  80.00)

        CREATE CURSOR ecs_u1 (Cid I, Code C(2))
        INSERT INTO ecs_u1 VALUES (1, "X1")
        INSERT INTO ecs_u1 VALUES (2, "X2")

        CREATE CURSOR ecs_u2 (Cid I, Code C(2))
        INSERT INTO ecs_u2 VALUES (3, "X3")
        INSERT INTO ecs_u2 VALUES (1, "X1")

        // 1. Unqualified outer column references + single-pass decorrelation + shadowing + memvar precedence.
        VAR existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        VAR existsExecBefore := SqlOptimizationCount("ExistsExecutions")
        SELECT CustId FROM ecs_cust WHERE EXISTS (SELECT 1 FROM ecs_ord WHERE Cid = CustId) ORDER BY CustId INTO CURSOR ecs_res
        VerifySqlOptimization("CorrelatedExistsPlans", existsPlansBefore)
        Xunit.Assert.Equal(IIF(optimizationsDisabled, 4, 0), SqlOptimizationCount("ExistsExecutions") - existsExecBefore)
        VerifyTable(3, "Unqualified correlated EXISTS should match and decorrelate", TRUE, {{1}, {2}, {3}})

        SELECT CustId FROM ecs_cust WHERE NOT EXISTS (SELECT 1 FROM ecs_ord WHERE Cid = CustId) ORDER BY CustId INTO CURSOR ecs_res
        VerifyTable(1, "Unqualified correlated NOT EXISTS should return unmatched outer row", TRUE, {{4}})

        VAR inPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
        SELECT CustId FROM ecs_cust WHERE CustId IN (SELECT Cid FROM ecs_ord WHERE Cid = CustId AND Amt >= 120) ORDER BY CustId INTO CURSOR ecs_res
        VerifySqlOptimization("CorrelatedInPlans", inPlansBefore)
        VerifyTable(2, "Unqualified correlated IN should match and decorrelate", TRUE, {{2}, {3}})

        SELECT CustId FROM ecs_cust WHERE CustId IN (SELECT Cid FROM ecs_ord WHERE Amt > MinAmt) ORDER BY CustId INTO CURSOR ecs_res
        VerifyTable(1, "Unqualified correlated IN inequality should match outer MinAmt", TRUE, {{3}})

        SELECT CustId FROM ecs_cust WHERE CustId = ANY (SELECT Cid FROM ecs_ord WHERE Amt > MinAmt) ORDER BY CustId INTO CURSOR ecs_res
        VerifyTable(1, "Unqualified correlated quantified subquery should match outer MinAmt", TRUE, {{3}})

        VAR scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
        SELECT CustId, (SELECT COUNT(*) FROM ecs_ord WHERE Cid = CustId) AS OrdCnt FROM ecs_cust ORDER BY CustId INTO CURSOR ecs_res
        VerifySqlOptimization("CorrelatedScalarPlans", scalarPlansBefore)
        VerifyTable(4, "Unqualified correlated scalar COUNT(*) should match and decorrelate", TRUE, ;
            {{1, 2}, {2, 1}, {3, 1}, {4, 0}})

        CREATE CURSOR ecs_shadow (OrdId I, CustId I)
        INSERT INTO ecs_shadow VALUES (101, 99)
        SELECT CustId FROM ecs_cust WHERE EXISTS (SELECT 1 FROM ecs_shadow WHERE CustId = 99) ORDER BY CustId INTO CURSOR ecs_res
        VerifyTable(4, "Inner column must shadow unqualified outer column of the same name", TRUE, {{1}, {2}, {3}, {4}})

        // Outer table column takes precedence over memory variable unless prefixed with m.
        PRIVATE MinAmt := 9999.00
        SELECT CustId FROM ecs_cust WHERE EXISTS (SELECT 1 FROM ecs_ord WHERE Cid = CustId AND Amt > MinAmt) ORDER BY CustId INTO CURSOR ecs_res
        VerifyTable(1, "Unqualified outer column should take precedence over memory variable", TRUE, {{3}})
        SELECT CustId FROM ecs_cust WHERE EXISTS (SELECT 1 FROM ecs_ord WHERE Cid = CustId AND Amt < m.MinAmt) ORDER BY CustId INTO CURSOR ecs_res
        VerifyTable(3, "m. qualifier should explicitly bind to memory variable", TRUE, {{1}, {2}, {3}})

        // Unopened disk DBF inner table with unqualified outer reference and shadowing.
        SET DEFAULT TO (tempDir)
        CREATE TABLE ecs_disk_ord FREE (OrdId I, Cid I)
        INSERT INTO ecs_disk_ord VALUES (1, 1)
        INSERT INTO ecs_disk_ord VALUES (2, 3)
        USE IN ecs_disk_ord
        CREATE TABLE ecs_disk_shd FREE (OrdId I, CustId I)
        INSERT INTO ecs_disk_shd VALUES (1, 99)
        USE IN ecs_disk_shd
        VAR diskError := Xunit.Assert.ThrowsAny<Error>({ =>
            SELECT CustId FROM ecs_cust WHERE .F. AND CustId IN (SELECT CustId FROM ecs_disk_ord) INTO CURSOR ecs_err
        })
        Xunit.Assert.Equal(1806u, diskError:SubCode)
        Xunit.Assert.False(Used("ecs_disk_ord"))
        SELECT CustId FROM ecs_cust WHERE EXISTS (SELECT 1 FROM ecs_disk_ord WHERE Cid = CustId) ORDER BY CustId INTO CURSOR ecs_res
        VerifyTable(2, "Unopened disk DBF inner table should resolve unqualified outer column", TRUE, {{1}, {3}})
        Xunit.Assert.False(Used("ecs_disk_ord"))
        SELECT CustId FROM ecs_cust WHERE EXISTS (SELECT 1 FROM ecs_disk_shd WHERE CustId = 99) ORDER BY CustId INTO CURSOR ecs_res
        VerifyTable(4, "Unopened disk DBF inner table column should shadow outer column", TRUE, {{1}, {2}, {3}, {4}})
        Xunit.Assert.False(Used("ecs_disk_shd"))
        SET DEFAULT TO (oldDefault)

        // UPDATE and DELETE with unqualified outer column references.
        CREATE CURSOR ecs_dml (CustId I, Flag I)
        INSERT INTO ecs_dml VALUES (1, 0)
        INSERT INTO ecs_dml VALUES (2, 0)
        INSERT INTO ecs_dml VALUES (4, 0)
        UPDATE ecs_dml SET Flag = (SELECT COUNT(*) FROM ecs_ord WHERE Cid = CustId)
        Xunit.Assert.Equal(3, (INT)_TALLY)
        SELECT CustId, Flag FROM ecs_dml ORDER BY CustId INTO CURSOR ecs_res
        VerifyTable(3, "UPDATE SET with unqualified correlated scalar should update each row", TRUE, {{1, 2}, {2, 1}, {4, 0}})
        DELETE FROM ecs_dml WHERE NOT EXISTS (SELECT 1 FROM ecs_ord WHERE Cid = CustId)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        SET DELETED ON
        SELECT CustId FROM ecs_dml ORDER BY CustId INTO CURSOR ecs_res
        VerifyTable(2, "DELETE WHERE with unqualified correlated NOT EXISTS should delete unmatched row", TRUE, {{1}, {2}})
        SET DELETED OFF

        // 2. Correlation in subquery SELECT list (and non-stale memoization guard).
        SELECT c.CustId, (SELECT MAX(o.Amt) FROM ecs_ord o WHERE o.Cid = c.CustId) - c.Discount AS NetMax ;
            FROM ecs_cust c ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(4, "Correlated scalar and outer column arithmetic", TRUE, ;
            {{1, 75.00}, {2, 110.00}, {3, 200.00}, {4, .NULL.}})

        CREATE CURSOR ecs_memo_p (Id I, KeyVal I, Bonus I)
        INSERT INTO ecs_memo_p VALUES (1, 10, 5)
        INSERT INTO ecs_memo_p VALUES (2, 10, 20)
        CREATE CURSOR ecs_memo_c (KeyVal I, Amt I)
        INSERT INTO ecs_memo_c VALUES (10, 100)
        DbSelectArea("ecs_memo_p")
        DbGoTop()
        VAR memoPlansBefore := SqlOptimizationCount("CorrelatedScalarCachePlans")
        SELECT p.Id, (SELECT SUM(c.Amt) + ecs_memo_p.Bonus FROM ecs_memo_c c WHERE c.KeyVal = p.KeyVal) AS Total ;
            FROM ecs_memo_p p ORDER BY p.Id INTO CURSOR ecs_res
        Xunit.Assert.Equal(memoPlansBefore, SqlOptimizationCount("CorrelatedScalarCachePlans"))
        VerifyTable(2, "A physical qualifier stays on the original work-area record", TRUE, ;
            {{1, 105}, {2, 105}})

        SELECT c.CustId, (SELECT ecs_cust.Name FROM ecs_ord o WHERE o.Cid = c.CustId AND o.OrdId < 0) AS OutName ;
            FROM ecs_cust c ORDER BY c.CustId INTO CURSOR ecs_res
        VerifySchemaColumn(DbStruct(), 2, "C", 10, 0, TRUE)
        VerifyTable(4, "Correlated scalar projecting outer column should infer schema even on empty matches", TRUE, ;
            {{1, .NULL.}, {2, .NULL.}, {3, .NULL.}, {4, .NULL.}})

        // 3. Correlation in subquery HAVING, grouped name shadowing, inner alias in HAVING, and outer row-level HAVING.
        VAR badHaving := Xunit.Assert.ThrowsAny<Error>({ =>
            SELECT c.CustId FROM ecs_cust c ;
                WHERE EXISTS (SELECT o.Cid FROM ecs_ord o GROUP BY o.Cid HAVING o.Cid = c.CustId AND SUM(o.Amt) > c.MinAmt) ;
                ORDER BY c.CustId INTO CURSOR ecs_res
        })
        Xunit.Assert.Equal(13u, badHaving:SubCode)
        SELECT c.CustId FROM ecs_cust c ;
            WHERE c.MinAmt < (SELECT SUM(o.Amt) FROM ecs_ord o WHERE o.Cid = c.CustId GROUP BY o.Cid) ;
            ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(2, "Correlated aggregate compared with outer column", TRUE, {{1}, {3}})

        SELECT c.CustId, (SELECT SUM(o.Amt) FROM ecs_ord o WHERE o.Cid = c.CustId GROUP BY o.Cid HAVING SUM(o.Amt)>0) AS SumAmt ;
            FROM ecs_cust c ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(4, "Correlated scalar subquery with grouped HAVING should match", TRUE, ;
            {{1, 140.00}, {2, 120.00}, {3, 200.00}, {4, .NULL.}})

        CREATE CURSOR ecs_grp_p (Id I)
        INSERT INTO ecs_grp_p VALUES (1)
        INSERT INTO ecs_grp_p VALUES (2)
        CREATE CURSOR ecs_grp_c (Id I, Val I)
        INSERT INTO ecs_grp_c VALUES (1, 10)
        INSERT INTO ecs_grp_c VALUES (1, 20)
        SELECT p.Id FROM ecs_grp_p p ;
            WHERE EXISTS (SELECT Id FROM ecs_grp_c WHERE Id = p.Id GROUP BY Id HAVING COUNT(*) = 2) ;
            ORDER BY p.Id INTO CURSOR ecs_res
        VerifyTable(1, "Outer column p.Id in WHERE must not bind to inner unqualified GROUP BY Id slot", TRUE, {{1}})

        SELECT c.CustId FROM ecs_cust c ;
            WHERE (SELECT SUM(o.Amt) AS MinAmt FROM ecs_ord o WHERE o.Cid = c.CustId GROUP BY o.Cid HAVING MinAmt > 150) IS NOT NULL ;
            ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(1, "Inner SELECT alias in HAVING must not be mistaken for outer column", TRUE, {{3}})

        SELECT c.CustId FROM ecs_cust c ;
            HAVING EXISTS (SELECT 1 FROM ecs_ord o WHERE o.Cid = c.CustId AND o.Amt >= 120) ;
            ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(2, "Non-aggregate outer HAVING with correlated EXISTS should refresh per row", TRUE, {{2}, {3}})

        // 4. Correlation in subquery JOIN ON and correlated subquery inside outer JOIN ON.
        SELECT c.CustId FROM ecs_cust c ;
            WHERE EXISTS (SELECT 1 FROM ecs_ord o INNER JOIN ecs_item i ON o.OrdId = i.Oid AND o.Cid = c.CustId AND i.Region = c.Region) ;
            ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(2, "Subquery INNER JOIN ON with outer references and no WHERE should match", TRUE, {{1}, {3}})

        SELECT c.CustId FROM ecs_cust c ;
            WHERE EXISTS (SELECT 1 FROM ecs_ord o LEFT JOIN ecs_item i ON o.OrdId = i.Oid AND i.Region = c.Region WHERE o.Cid = c.CustId AND i.ItemId IS NULL) ;
            ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(2, "Subquery LEFT JOIN ON with outer reference should preserve NULL-extended unmatched rows", TRUE, {{1}, {2}})

        SELECT c.CustId, o.OrdId FROM ecs_cust c ;
            LEFT JOIN ecs_ord o ON o.Cid = c.CustId AND EXISTS (SELECT 1 FROM ecs_item i WHERE i.Oid = o.OrdId AND i.Region = c.Region) ;
            ORDER BY c.CustId, o.OrdId INTO CURSOR ecs_res
        VerifyTable(4, "Outer LEFT JOIN ON containing correlated EXISTS should evaluate per candidate pair", TRUE, ;
            {{1, 101}, {2, .NULL.}, {3, 104}, {4, .NULL.}})

        SELECT c.CustId, o.OrdId FROM ecs_cust c ;
            INNER JOIN ecs_ord o ON o.Cid = c.CustId AND EXISTS (SELECT 1 FROM ecs_item i WHERE i.Oid = o.OrdId AND i.Region = c.Region) ;
            ORDER BY c.CustId, o.OrdId INTO CURSOR ecs_res
        VerifyTable(2, "Outer INNER JOIN ON containing correlated EXISTS should evaluate per candidate pair", TRUE, ;
            {{1, 101}, {3, 104}})

        // 5. Correlation in subquery ORDER BY, outer ORDER BY, and correlated UNION / UNION ALL.
        SELECT c.CustId, (SELECT TOP 1 o.OrdId FROM ecs_ord o WHERE o.Cid = c.CustId ORDER BY ABS(o.Amt - c.MinAmt), o.OrdId) AS NearestOrd ;
            FROM ecs_cust c ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(4, "Subquery ORDER BY referencing outer column should rank per outer row", TRUE, ;
            {{1, 102}, {2, 103}, {3, 104}, {4, .NULL.}})

        SELECT c.CustId, (SELECT TOP 1 o.Amt AS MinAmt FROM ecs_ord o WHERE o.Cid = c.CustId ;
            ORDER BY MinAmt DESC, o.OrdId) AS Largest FROM ecs_cust c GROUP BY c.CustId ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(4, "Inner ORDER BY alias should shadow the ungrouped outer MinAmt", TRUE, ;
            {{1, 80}, {2, 120}, {3, 200}, {4, .NULL.}})

        SELECT c.CustId FROM ecs_cust c ;
            ORDER BY (SELECT COUNT(*) FROM ecs_ord o WHERE o.Cid = c.CustId) DESC, c.CustId ASC INTO CURSOR ecs_res
        VerifyTable(4, "Outer ORDER BY containing correlated scalar subquery should refresh per row", TRUE, ;
            {{1}, {2}, {3}, {4}})

        SELECT c.CustId FROM ecs_cust c ;
            WHERE EXISTS (SELECT a.Code FROM ecs_u1 a WHERE a.Cid = c.CustId UNION SELECT b.Code FROM ecs_u2 b WHERE b.Cid = c.CustId) ;
            ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(3, "Correlated UNION inside EXISTS should evaluate both branches against outer row", TRUE, {{1}, {2}, {3}})

        SELECT c.CustId FROM ecs_cust c ;
            WHERE "X1" IN (SELECT a.Code FROM ecs_u1 a WHERE a.Cid = c.CustId UNION ALL SELECT b.Code FROM ecs_u2 b WHERE b.Cid = c.CustId) ;
            ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(1, "Correlated UNION ALL inside IN should match across branches", TRUE, {{1}})

        SELECT c.CustId, (SELECT a.Code FROM ecs_u1 a WHERE a.Cid = c.CustId UNION SELECT b.Code FROM ecs_u2 b WHERE b.Cid = c.CustId) AS Code ;
            FROM ecs_cust c ORDER BY c.CustId INTO CURSOR ecs_res
        VerifySchemaColumn(DbStruct(), 2, "C", 2, 0, TRUE)
        VerifyTable(4, "Correlated scalar UNION should deduplicate duplicate values across branches", TRUE, ;
            {{1, "X1"}, {2, "X2"}, {3, "X3"}, {4, .NULL.}})

        LOCAL unionAllCardinalityRejected := FALSE AS LOGIC
        TRY
            SELECT c.CustId, (SELECT a.Code FROM ecs_u1 a WHERE a.Cid = c.CustId UNION ALL SELECT b.Code FROM ecs_u2 b WHERE b.Cid = c.CustId) AS Code ;
                FROM ecs_cust c INTO CURSOR ecs_res
        CATCH ex AS Exception
            unionAllCardinalityRejected := ex:Message:Contains("more than one record")
        END TRY
        Xunit.Assert.True(unionAllCardinalityRejected)

        SELECT c.CustId FROM ecs_cust c ;
            WHERE EXISTS (SELECT x.CustId FROM ecs_cust x WHERE x.CustId = c.CustId AND x.Grp = 10 ;
                          UNION SELECT y.CustId FROM ecs_cust y WHERE y.CustId = c.CustId AND y.Region = "NORTH") ;
            ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(3, "Self-table correlated UNION should isolate duplicate work areas across branches", TRUE, {{1}, {2}, {4}})

        // 6. Multi-level outer scopes (grandparent, pass-through middle, shadowing, 3-level self-table, LEFT JOIN NULL propagation).
        SELECT c.CustId FROM ecs_cust c ;
            WHERE EXISTS (SELECT o.OrdId FROM ecs_ord o WHERE o.Cid = c.CustId AND ;
                          EXISTS (SELECT i.ItemId FROM ecs_item i WHERE i.Oid = o.OrdId AND i.Region = c.Region)) ;
            ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(2, "Three-level correlated EXISTS referencing both parent and grandparent should match", TRUE, {{1}, {3}})

        SELECT c.CustId FROM ecs_cust c ;
            WHERE EXISTS (SELECT o.OrdId FROM ecs_ord o WHERE EXISTS (SELECT i.ItemId FROM ecs_item i WHERE i.Oid = o.OrdId AND i.Region = c.Region)) ;
            ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(3, "Indirect grandparent correlation with uncorrelated middle WHERE should refresh per grandparent row", TRUE, ;
            {{1}, {2}, {3}})

        CREATE CURSOR ecs_g (Gid I, SharedVal I, GOnly I)
        INSERT INTO ecs_g VALUES (1, 100, 7)
        INSERT INTO ecs_g VALUES (2, 200, 9)
        CREATE CURSOR ecs_p (Pid I, SharedVal I)
        INSERT INTO ecs_p VALUES (10, 50)
        CREATE CURSOR ecs_c (Cid I)
        INSERT INTO ecs_c VALUES (7)
        SELECT Gid FROM ecs_g ;
            WHERE EXISTS (SELECT Pid FROM ecs_p WHERE EXISTS (SELECT Cid FROM ecs_c WHERE Cid = GOnly AND SharedVal = Cid + 43)) ;
            ORDER BY Gid INTO CURSOR ecs_res
        VerifyTable(1, "Multi-level unqualified resolution should bind SharedVal to parent and GOnly to grandparent", TRUE, {{1}})

        SELECT e.CustId FROM ecs_cust e ;
            WHERE EXISTS (SELECT e.OrdId FROM ecs_ord e WHERE e.Cid = 1 AND EXISTS (SELECT 1 FROM ecs_item i WHERE i.Oid = e.OrdId)) ;
            ORDER BY e.CustId INTO CURSOR ecs_res
        VerifyTable(4, "Intermediate alias e should shadow grandparent alias e", TRUE, {{1}, {2}, {3}, {4}})

        CREATE CURSOR ecs_emp (Id I, Mgr I)
        INSERT INTO ecs_emp VALUES (1, 0)
        INSERT INTO ecs_emp VALUES (2, 1)
        INSERT INTO ecs_emp VALUES (3, 2)
        SELECT g.Id FROM ecs_emp g ;
            WHERE EXISTS (SELECT 1 FROM ecs_emp p WHERE p.Mgr = g.Id AND EXISTS (SELECT 1 FROM ecs_emp c WHERE c.Mgr = p.Id AND c.Id > g.Id)) ;
            ORDER BY g.Id INTO CURSOR ecs_res
        VerifyTable(1, "Three-level self-table correlation should isolate all three work areas", TRUE, {{1}})

        SELECT c.CustId FROM ecs_cust c LEFT JOIN ecs_ord o ON o.Cid = c.CustId ;
            WHERE NOT EXISTS (SELECT 1 FROM ecs_item i WHERE EXISTS (SELECT 1 FROM ecs_u1 u WHERE u.Cid = o.Cid)) ;
            ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(2, "Grandparent LEFT JOIN NULL-extended state should propagate to nested subqueries", TRUE, {{3},{4}})

        // 7. QueryOptimizer outer-table index safety in single-table correlated subquery.
        DbSelectArea("ecs_cust")
        INDEX ON Grp TAG Grp
        OrdSetFocus(0)
        SELECT c.CustId, (SELECT MAX(o.OrdId) FROM ecs_ord o WHERE o.Cid = c.CustId AND o.Cid + 17 = c.Grp) AS MaxOrd ;
            FROM ecs_cust c ORDER BY c.CustId INTO CURSOR ecs_res
        VerifyTable(4, "Indexed outer-table predicate inside correlated subquery must not hijack inner bitmap", TRUE, ;
            {{1, .NULL.}, {2, .NULL.}, {3, 104}, {4, .NULL.}})

        // 8. Re-executing the same parsed FoxSelectContext twice should stay clean (no AST mutation).
        VAR parsed := XSharp.VFP.FoxEmbeddedSQL.ParseSqlSelect( ;
            "SELECT c.CustId, (SELECT MAX(o.Amt) FROM ecs_ord o WHERE o.Cid = c.CustId) - c.Discount AS NetMax " + ;
            "FROM ecs_cust c ORDER BY c.CustId INTO CURSOR ecs_res")
        XSharp.VFP.FoxEmbeddedSQL.ExecuteSelect(parsed)
        VerifyTable(4, "First execution of parsed correlated query should match", TRUE, ;
            {{1, 75.00}, {2, 110.00}, {3, 200.00}, {4, .NULL.}})
        XSharp.VFP.FoxEmbeddedSQL.ExecuteSelect(parsed)
        VerifyTable(4, "Second execution of same parsed correlated query should match identically", TRUE, ;
            {{1, 75.00}, {2, 110.00}, {3, 200.00}, {4, .NULL.}})

        // 9. Negative cases + work-area restoration.
        DbSelectArea("ecs_cust")
        LOCAL callerArea := VoDbGetSelect() AS DWORD

        LOCAL unknownAliasRejected := FALSE AS LOGIC
        TRY
            SELECT c.CustId FROM ecs_cust c WHERE EXISTS (SELECT 1 FROM ecs_ord o WHERE ghost.Id = o.Cid) INTO CURSOR ecs_err
        CATCH ex AS Exception
            unknownAliasRejected := ex:Message:Contains("Unknown table alias")
        END TRY
        Xunit.Assert.True(unknownAliasRejected)
        Xunit.Assert.False(Used("ecs_err"))
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())

        LOCAL derivedGrandparentRejected := FALSE AS LOGIC
        TRY
            SELECT c.CustId FROM ecs_cust c WHERE EXISTS (SELECT d.Cid FROM (SELECT o.Cid FROM ecs_ord o WHERE o.Cid = c.CustId) d) INTO CURSOR ecs_err
        CATCH ex AS Exception
            derivedGrandparentRejected := ex:Message:Contains("Derived table subqueries cannot be correlated")
        END TRY
        Xunit.Assert.True(derivedGrandparentRejected)
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())

        LOCAL outerWildcardRejected := FALSE AS LOGIC
        TRY
            SELECT c.CustId FROM ecs_cust c WHERE EXISTS (SELECT c.* FROM ecs_ord o WHERE o.Cid = c.CustId) INTO CURSOR ecs_err
        CATCH ex AS Exception
            outerWildcardRejected := ex:Message:Contains("Invalid alias specification") .OR. ex:Message:Contains("Invalid EXISTS")
        END TRY
        Xunit.Assert.True(outerWildcardRejected)
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())

        LOCAL ambiguousOuterRejected := FALSE AS LOGIC
        TRY
            SELECT a.CustId FROM ecs_cust a, ecs_shadow b WHERE EXISTS (SELECT 1 FROM ecs_ord o WHERE o.Cid = CustId) INTO CURSOR ecs_err
        CATCH ex AS Exception
            ambiguousOuterRejected := ex:Message:Contains("Ambiguous field reference")
        END TRY
        Xunit.Assert.True(ambiguousOuterRejected)
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())

        FOREACH VAR badGroupedSql IN <STRING>{ ;
            "SELECT c.Grp, (SELECT MAX(o.Amt) - c.Discount FROM ecs_ord o WHERE o.Cid = c.Grp) AS BadSel FROM ecs_cust c GROUP BY c.Grp INTO CURSOR ecs_err", ;
            "SELECT c.Grp, (SELECT COUNT(*) FROM ecs_ord o GROUP BY o.Cid HAVING SUM(o.Amt) > c.MinAmt) AS BadHav FROM ecs_cust c GROUP BY c.Grp INTO CURSOR ecs_err", ;
            "SELECT c.Grp, (SELECT COUNT(*) FROM ecs_ord o INNER JOIN ecs_item i ON o.OrdId = i.Oid AND i.Region = c.Region) AS BadOn FROM ecs_cust c GROUP BY c.Grp INTO CURSOR ecs_err", ;
            "SELECT c.Grp, (SELECT TOP 1 o.Amt FROM ecs_ord o ORDER BY ABS(o.Amt - c.MinAmt)) AS BadOrd FROM ecs_cust c GROUP BY c.Grp INTO CURSOR ecs_err", ;
            "SELECT c.Grp, (SELECT a.Code FROM ecs_u1 a WHERE a.Cid = c.Grp UNION SELECT b.Code FROM ecs_u2 b WHERE b.Cid = c.CustId) AS BadUnion FROM ecs_cust c GROUP BY c.Grp INTO CURSOR ecs_err", ;
            "SELECT c.Grp, (SELECT COUNT(*) FROM ecs_ord o WHERE o.Cid = CustId) AS BadUnq FROM ecs_cust c GROUP BY c.Grp INTO CURSOR ecs_err" ;
        }
            LOCAL groupedRejected := FALSE AS LOGIC
            TRY
                VAR fromAt := badGroupedSql:IndexOf(" FROM ", StringComparison.Ordinal)
                PRIVATE projection := badGroupedSql:Substring(7, fromAt - 7)
                PRIVATE sources := badGroupedSql:Substring(fromAt + 6)
                SELECT &projection FROM &sources
            CATCH ex AS Exception
                groupedRejected := ex:Message:Contains("GROUP BY")
            END TRY
            IF !groupedRejected
                THROW Exception{"Expected GROUP BY rejection for: " + badGroupedSql}
            ENDIF
        NEXT
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())
    FINALLY
        SET DEFAULT TO (oldDefault)
        RuntimeState.Optimize := previousOptimize
        FOREACH VAR aliasName IN <STRING>{ ;
            "ecs_err", "ecs_res", "ecs_emp", "ecs_c", "ecs_p", "ecs_g", ;
            "ecs_grp_c", "ecs_grp_p", "ecs_memo_c", "ecs_memo_p", "ecs_dml", ;
            "ecs_disk_shd", "ecs_disk_ord", "ecs_shadow", "ecs_u2", "ecs_u1", ;
            "ecs_item", "ecs_ord", "ecs_cust"}
            IF Used(aliasName)
                DbCloseArea(aliasName)
            ENDIF
        NEXT
        IF System.IO.Directory.Exists(tempDir)
            TRY
                System.IO.Directory.Delete(tempDir, TRUE)
            CATCH
                NOP
            END TRY
        ENDIF
        DbSelectArea(previousArea)
    END TRY
    RETURN

FUNCTION TestInMemoryScalarAndValueListSubqueries(disableOptimizations AS LOGIC) AS VOID
    LOCAL previousArea := VoDbGetSelect() AS DWORD
    LOCAL previousOptimize := RuntimeState.Optimize AS LOGIC
    LOCAL previousDeleted := SetDeleted() AS LOGIC
    TRY
        RuntimeState.Optimize := TRUE
        SET DELETED OFF

        CREATE CURSOR ims_outer (Id I, MinAmt N(10, 2), Discount N(10, 2), TargetVal I NULL)
        INSERT INTO ims_outer VALUES (1, 150.00, 10.00, 200)
        INSERT INTO ims_outer VALUES (2, 250.00, 5.00, 300)
        INSERT INTO ims_outer VALUES (3, 999.00, 0.00, .NULL.)
        INSERT INTO ims_outer VALUES (4, 50.00, 2.50, 100)

        CREATE CURSOR ims_inner (Id I, Status C(6), Amt N(10, 2), Price Y, TagVal I NULL, Label C(5))
        INSERT INTO ims_inner VALUES (1, "OPEN  ", 100.00, $10.0005, 100, "A    ")
        INSERT INTO ims_inner VALUES (2, "OPEN  ", 200.00, $20.0010, 200, "B    ")
        INSERT INTO ims_inner VALUES (3, "OPEN  ", 200.00, $20.0010, 200, "B    ")
        INSERT INTO ims_inner VALUES (4, "CLOSED", 300.00, $30.0015, 300, "C    ")
        INSERT INTO ims_inner VALUES (5, "OPEN  ", 400.00, $40.0020, .NULL., "D    ")

        DbSelectArea("ims_inner")
        Xunit.Assert.True(DbCreateOrder("StatusTag",, "Status"))
        OrdSetFocus(0)

        // 1. Non-decorrelated correlated inequality scalar (single match + empty match + inner index bitmap).
        LOCAL inMemScalarBefore := SqlOptimizationCount("InMemoryScalarExecutions") AS INT
        SELECT o.Id, (SELECT i.Label FROM ims_inner i WHERE i.Status = "OPEN" AND i.Amt - 200 > o.MinAmt) AS TopLabel ;
            FROM ims_outer o ORDER BY o.Id INTO CURSOR ims_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("InMemoryScalarExecutions") > inMemScalarBefore)
        ELSE
            Xunit.Assert.Equal(inMemScalarBefore, SqlOptimizationCount("InMemoryScalarExecutions"))
        ENDIF
        VerifyTable(4, "Correlated inequality scalar should evaluate in memory with inner index pruning", TRUE, ;
            {{1, "D    "}, {2, .NULL.}, {3, .NULL.}, {4, "D    "}})

        // 2. Non-DISTINCT scalar cardinality error vs DISTINCT equal duplicates vs DISTINCT distinct duplicates.
        LOCAL multiRowThrew := FALSE AS LOGIC
        TRY
            SELECT o.Id, (SELECT i.Label FROM ims_inner i WHERE i.Status = "OPEN" AND i.Amt > o.MinAmt AND i.Amt < 300) AS Lbl ;
                FROM ims_outer o WHERE o.Id = 1 INTO CURSOR ims_err
        CATCH ex AS Exception
            multiRowThrew := ex:Message:Contains("more than one record")
        END TRY
        Xunit.Assert.True(multiRowThrew)

        inMemScalarBefore := SqlOptimizationCount("InMemoryScalarExecutions")
        SELECT o.Id, (SELECT DISTINCT i.Label FROM ims_inner i WHERE i.Status = "OPEN" AND i.Amt > o.MinAmt AND i.Amt - 100 <= o.MinAmt) AS Lbl ;
            FROM ims_outer o ORDER BY o.Id INTO CURSOR ims_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("InMemoryScalarExecutions") > inMemScalarBefore)
        ENDIF
        VerifyTable(4, "Correlated DISTINCT scalar should collapse equal duplicates in memory", TRUE, ;
            {{1, "B    "}, {2, .NULL.}, {3, .NULL.}, {4, "A    "}})

        LOCAL distinctMultiThrew := FALSE AS LOGIC
        TRY
            SELECT o.Id, (SELECT DISTINCT i.Label FROM ims_inner i WHERE i.Status = "OPEN" AND i.Amt > o.MinAmt) AS Lbl ;
                FROM ims_outer o WHERE o.Id = 1 INTO CURSOR ims_err
        CATCH ex AS Exception
            distinctMultiThrew := ex:Message:Contains("more than one record")
        END TRY
        Xunit.Assert.True(distinctMultiThrew)

        // 3. Compound aggregate scalar, COUNT(DISTINCT), Currency SUM/AVG, and empty-match defaults.
        inMemScalarBefore := SqlOptimizationCount("InMemoryScalarExecutions")
        SELECT o.Id, ;
            (SELECT MAX(i.Amt) FROM ims_inner i WHERE i.Status = "OPEN" AND i.Amt > o.MinAmt) - o.Discount AS NetMax, ;
            (SELECT COUNT(*) + 1 FROM ims_inner i WHERE i.Status = "OPEN" AND i.Amt > o.MinAmt) AS CntPlus, ;
            (SELECT NVL(SUM(i.Amt), 0) FROM ims_inner i WHERE i.Status = "OPEN" AND i.Amt > o.MinAmt) AS SafeSum, ;
            (SELECT COUNT(DISTINCT i.Amt) FROM ims_inner i WHERE i.Status = "OPEN" AND i.Amt > o.MinAmt) AS DistCnt, ;
            (SELECT AVG(i.Price) FROM ims_inner i WHERE i.Status = "OPEN" AND i.Amt > o.MinAmt) AS AvgPrice ;
            FROM ims_outer o ORDER BY o.Id INTO CURSOR ims_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("InMemoryScalarExecutions") >= inMemScalarBefore + 20)
        ENDIF
        VerifyTable(4, "Compound and currency aggregate scalars should evaluate accurately in memory", TRUE, ;
            { ;
                {1, 390.00, 4, 800.00, 2, $26.6680}, ;
                {2, 395.00, 2, 400.00, 1, $40.0020}, ;
                {3, .NULL., 1, 0.00, 0, .NULL.}, ;
                {4, 397.50, 5, 900.00, 3, $22.5011} ;
            })

        // 4. Correlated inequality IN / NOT IN with NULL candidate, NULL inner value, empty set, and DISTINCT.
        LOCAL inMemValBefore := SqlOptimizationCount("InMemoryValueListExecutions") AS INT
        SELECT o.Id FROM ims_outer o ;
            WHERE o.TargetVal IN (SELECT DISTINCT i.TagVal FROM ims_inner i WHERE i.Amt > o.MinAmt) ;
            ORDER BY o.Id INTO CURSOR ims_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("InMemoryValueListExecutions") > inMemValBefore)
        ELSE
            Xunit.Assert.Equal(inMemValBefore, SqlOptimizationCount("InMemoryValueListExecutions"))
        ENDIF
        VerifyTable(3, "Correlated inequality IN should evaluate in memory", TRUE, {{1}, {2}, {4}})

        // NULL NOT IN empty set => TRUE (Id=3), non-matching value with NULL in inner set => UNKNOWN (excluded).
        inMemValBefore := SqlOptimizationCount("InMemoryValueListExecutions")
        SELECT o.Id FROM ims_outer o ;
            WHERE o.TargetVal NOT IN (SELECT i.TagVal FROM ims_inner i WHERE i.Amt > o.MinAmt) ;
            ORDER BY o.Id INTO CURSOR ims_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("InMemoryValueListExecutions") > inMemValBefore)
        ENDIF
        VerifyTable(1, "Correlated inequality NOT IN should preserve NULL and empty-set semantics", TRUE, {{3}})

        // 5. Quantified subqueries (> ALL, = ANY, < SOME) — both correlated and uncorrelated, including empty sets.
        inMemValBefore := SqlOptimizationCount("InMemoryValueListExecutions")
        SELECT o.Id FROM ims_outer o ;
            WHERE o.MinAmt > ALL (SELECT i.Amt FROM ims_inner i WHERE i.Status = "CLOSED") ;
            ORDER BY o.Id INTO CURSOR ims_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("InMemoryValueListExecutions") > inMemValBefore)
        ENDIF
        VerifyTable(1, "Uncorrelated > ALL should evaluate in memory", TRUE, {{3}})

        inMemValBefore := SqlOptimizationCount("InMemoryValueListExecutions")
        SELECT o.Id FROM ims_outer o ;
            WHERE o.MinAmt > ALL (SELECT i.Amt FROM ims_inner i WHERE i.Amt < o.MinAmt) ;
            ORDER BY o.Id INTO CURSOR ims_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("InMemoryValueListExecutions") > inMemValBefore)
        ENDIF
        VerifyTable(4, "Correlated > ALL including empty inner set should evaluate in memory", TRUE, {{1}, {2}, {3}, {4}})

        SELECT o.Id FROM ims_outer o ;
            WHERE o.TargetVal = ANY (SELECT i.TagVal FROM ims_inner i WHERE i.Amt > o.MinAmt) ;
            ORDER BY o.Id INTO CURSOR ims_res
        VerifyTable(3, "Correlated = ANY should evaluate in memory", TRUE, {{1}, {2}, {4}})

        SELECT o.Id FROM ims_outer o ;
            WHERE o.MinAmt < SOME (SELECT i.Amt FROM ims_inner i WHERE i.Status = "OPEN" AND i.Amt > o.MinAmt) ;
            ORDER BY o.Id INTO CURSOR ims_res
        VerifyTable(3, "Correlated < SOME should evaluate in memory", TRUE, {{1}, {2}, {4}})

        // 6. Self-correlated inequality scalar, IN, and quantified subqueries (work-area isolation).
        CREATE CURSOR ims_emp (Id I, Dept I, Sal I)
        INSERT INTO ims_emp VALUES (1, 10, 100)
        INSERT INTO ims_emp VALUES (2, 10, 200)
        INSERT INTO ims_emp VALUES (3, 10, 300)
        INSERT INTO ims_emp VALUES (4, 20, 150)
        INSERT INTO ims_emp VALUES (5, 20, 250)

        inMemScalarBefore := SqlOptimizationCount("InMemoryScalarExecutions")
        SELECT e.Id, (SELECT MAX(m.Sal) FROM ims_emp m WHERE m.Dept = e.Dept AND m.Sal < e.Sal) AS PrevSal ;
            FROM ims_emp e ORDER BY e.Id INTO CURSOR ims_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("InMemoryScalarExecutions") > inMemScalarBefore)
        ENDIF
        VerifyTable(5, "Self-correlated inequality scalar should isolate workarea in memory", TRUE, ;
            {{1, .NULL.}, {2, 100}, {3, 200}, {4, .NULL.}, {5, 150}})

        inMemValBefore := SqlOptimizationCount("InMemoryValueListExecutions")
        SELECT e.Id FROM ims_emp e ;
            WHERE e.Sal >= ALL (SELECT m.Sal FROM ims_emp m WHERE m.Dept = e.Dept) ;
            ORDER BY e.Id INTO CURSOR ims_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("InMemoryValueListExecutions") > inMemValBefore)
        ENDIF
        VerifyTable(2, "Self-correlated >= ALL should isolate workarea in memory", TRUE, {{3}, {5}})

        // 7. SET DELETED ON filtering + EXISTS in-memory diagnostic check.
        DELETE FROM ims_inner WHERE Id = 5
        SET DELETED ON

        LOCAL inMemExistsBefore := SqlOptimizationCount("InMemoryExistsExecutions") AS INT
        SELECT o.Id FROM ims_outer o ;
            WHERE EXISTS (SELECT DISTINCT 1 FROM ims_inner i WHERE i.Status = "OPEN" AND i.Amt > o.MinAmt) ;
            ORDER BY o.Id INTO CURSOR ims_res
        IF !disableOptimizations
            Xunit.Assert.True(SqlOptimizationCount("InMemoryExistsExecutions") > inMemExistsBefore)
        ELSE
            Xunit.Assert.Equal(inMemExistsBefore, SqlOptimizationCount("InMemoryExistsExecutions"))
        ENDIF
        VerifyTable(2, "SET DELETED ON should filter deleted inner rows in in-memory EXISTS", TRUE, {{1}, {4}})

        SELECT o.Id, (SELECT MAX(i.Amt) FROM ims_inner i WHERE i.Status = "OPEN" AND i.Amt > o.MinAmt) AS MaxOpen ;
            FROM ims_outer o ORDER BY o.Id INTO CURSOR ims_res
        VerifyTable(4, "SET DELETED ON should filter deleted inner rows in in-memory scalar", TRUE, ;
            {{1, 200.00}, {2, .NULL.}, {3, .NULL.}, {4, 200.00}})
    FINALLY
        SET DELETED (previousDeleted)
        RuntimeState.Optimize := previousOptimize
        FOREACH VAR aliasName IN <STRING>{"ims_err", "ims_res", "ims_emp", "ims_inner", "ims_outer"}
            IF Used(aliasName)
                DbCloseArea(aliasName)
            ENDIF
        NEXT
        DbSelectArea(previousArea)
    END TRY
    RETURN

FUNCTION TestCorrelatedUnionSubqueryOptimization(disableOptimizations AS LOGIC) AS VOID
    LOCAL previousArea := VoDbGetSelect() AS DWORD
    LOCAL previousOptimize := RuntimeState.Optimize AS LOGIC
    LOCAL previousDeleted := SetDeleted() AS LOGIC
    TRY
        RuntimeState.Optimize := TRUE
        SET DELETED OFF

        CREATE CURSOR cu_cust (Id I NULL, Code C(4) NULL, MatchVal I NULL, Grp I)
        INSERT INTO cu_cust VALUES (1, "A   ", 10, 1)
        INSERT INTO cu_cust VALUES (2, "B   ", 20, 1)
        INSERT INTO cu_cust VALUES (3, "C   ", 30, 2)
        INSERT INTO cu_cust VALUES (4, "D   ", .NULL., 2)
        INSERT INTO cu_cust VALUES (.NULL., "E   ", 50, 3)

        CREATE CURSOR cu_a (Cid I NULL, Val I NULL, Name C(5), Amt N(10, 2), Active L)
        INSERT INTO cu_a VALUES (1, 10, "Alpha", 100.00, .T.)
        INSERT INTO cu_a VALUES (2, 20, "Beta ", 200.00, .T.)
        INSERT INTO cu_a VALUES (2, 99, "Beta ", 200.00, .F.)

        CREATE CURSOR cu_b (Cid I NULL, Code C(4) NULL, Val I NULL, Name C(10), Amt N(10, 2))
        INSERT INTO cu_b VALUES (1, "A   ", 10, "Alpha     ", 100.00)
        INSERT INTO cu_b VALUES (3, "C   ", .NULL., "GammaLong ", 300.00)
        INSERT INTO cu_b VALUES (99, "E   ", 50, "Epsilon   ", 500.00)

        CREATE CURSOR cu_const (Val I NULL)
        CREATE CURSOR cu_const_nonempty (Val I NULL)
        INSERT INTO cu_const_nonempty VALUES (77)

        // 1. Correlated UNION / UNION ALL EXISTS: same key, different keys per branch, wildcard, mixed uncorrelated.
        LOCAL existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans") AS INT
        LOCAL existsExecBefore := SqlOptimizationCount("ExistsExecutions") AS INT
        SELECT c.Id FROM cu_cust c ;
            WHERE EXISTS ( ;
                SELECT a.Cid FROM cu_a a WHERE a.Cid = c.Id AND a.Active ;
                UNION ;
                SELECT b.Cid FROM cu_b b WHERE b.Cid = c.Id ;
            ) ;
            ORDER BY c.Id INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedExistsPlans", existsPlansBefore)
        IF !disableOptimizations
            Xunit.Assert.Equal(existsExecBefore, SqlOptimizationCount("ExistsExecutions"))
        ENDIF
        VerifyTable(3, "Correlated UNION EXISTS with shared key should decorrelate cleanly", TRUE, {{1}, {2}, {3}})

        // Different outer keys per branch, including NULL in branch 0 key while branch 1 matches on Code='E'.
        existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        existsExecBefore := SqlOptimizationCount("ExistsExecutions")
        SELECT c.Code FROM cu_cust c ;
            WHERE EXISTS ( ;
                SELECT 1 FROM cu_a a WHERE a.Cid = c.Id ;
                UNION ALL ;
                SELECT 1 FROM cu_b b WHERE b.Code = c.Code ;
            ) ;
            ORDER BY c.Code INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedExistsPlans", existsPlansBefore)
        IF !disableOptimizations
            Xunit.Assert.Equal(existsExecBefore, SqlOptimizationCount("ExistsExecutions"))
        ENDIF
        VerifyTable(4, "Correlated UNION ALL EXISTS with different outer keys should match NULL-keyed outer row via branch 1", TRUE, ;
            {{"A   "}, {"B   "}, {"C   "}, {"E   "}})

        // Wildcard SELECT * in UNION EXISTS.
        existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        SELECT c.Code FROM cu_cust c ;
            WHERE NOT EXISTS ( ;
                SELECT * FROM cu_a a WHERE a.Cid = c.Id ;
                UNION ;
                SELECT * FROM cu_a a2 WHERE a2.Cid = c.Id AND a2.Active ;
            ) ;
            ORDER BY c.Code INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedExistsPlans", existsPlansBefore)
        VerifyTable(3, "Correlated UNION NOT EXISTS with wildcard branches should decorrelate", TRUE, ;
            {{"C   "}, {"D   "}, {"E   "}})

        // Mixed correlated + empty uncorrelated branch, and mixed correlated + non-empty uncorrelated branch.
        existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        SELECT c.Code FROM cu_cust c ;
            WHERE EXISTS ( ;
                SELECT a.Val FROM cu_a a WHERE a.Cid = c.Id ;
                UNION ;
                SELECT k.Val FROM cu_const k ;
            ) ;
            ORDER BY c.Code INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedExistsPlans", existsPlansBefore)
        VerifyTable(2, "Correlated UNION EXISTS with empty uncorrelated branch should match only correlated rows", TRUE, ;
            {{"A   "}, {"B   "}})

        existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        SELECT c.Code FROM cu_cust c ;
            WHERE EXISTS ( ;
                SELECT k.Val FROM cu_const k ;
                UNION ;
                SELECT a.Val FROM cu_a a WHERE a.Cid = c.Id ;
            ) ;
            ORDER BY c.Code INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedExistsPlans", existsPlansBefore)
        VerifyTable(2, "Correlated UNION EXISTS with uncorrelated branch 0 and correlated branch 1 should decorrelate", TRUE, ;
            {{"A   "}, {"B   "}})

        existsPlansBefore := SqlOptimizationCount("CorrelatedExistsPlans")
        SELECT c.Code FROM cu_cust c ;
            WHERE EXISTS ( ;
                SELECT a.Val FROM cu_a a WHERE a.Cid = c.Id ;
                UNION ;
                SELECT k.Val FROM cu_const_nonempty k ;
            ) ;
            ORDER BY c.Code INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedExistsPlans", existsPlansBefore)
        VerifyTable(5, "Correlated UNION EXISTS with non-empty uncorrelated branch should match all outer rows", TRUE, ;
            {{"A   "}, {"B   "}, {"C   "}, {"D   "}, {"E   "}})

        // 2. Correlated UNION / UNION ALL IN and NOT IN (different outer keys, NULL candidate, NULL in branch 1, mixed uncorrelated).
        LOCAL inPlansBefore := SqlOptimizationCount("CorrelatedInPlans") AS INT
        SELECT c.Code FROM cu_cust c ;
            WHERE c.MatchVal IN ( ;
                SELECT a.Val FROM cu_a a WHERE a.Cid = c.Id ;
                UNION ;
                SELECT b.Val FROM cu_b b WHERE b.Code = c.Code ;
            ) ;
            ORDER BY c.Code INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedInPlans", inPlansBefore)
        VerifyTable(3, "Correlated UNION IN with different outer keys should decorrelate", TRUE, ;
            {{"A   "}, {"B   "}, {"E   "}})

        // Id=4 has MatchVal=.NULL. and 0 rows in both branches => NULL NOT IN empty => TRUE.
        // Id=3 has MatchVal=30 and branch 1 yields .NULL. => 30 NOT IN (.NULL.) => UNKNOWN (excluded).
        inPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
        SELECT c.Code FROM cu_cust c ;
            WHERE c.MatchVal NOT IN ( ;
                SELECT a.Val FROM cu_a a WHERE a.Cid = c.Id ;
                UNION ALL ;
                SELECT b.Val FROM cu_b b WHERE b.Code = c.Code ;
            ) ;
            ORDER BY c.Code INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedInPlans", inPlansBefore)
        VerifyTable(1, "Correlated UNION ALL NOT IN should preserve NULL and empty-set 3VL", TRUE, {{"D   "}})

        // Mixed correlated + uncorrelated IN branch (77 does not match any outer MatchVal, so result equals correlated matches).
        inPlansBefore := SqlOptimizationCount("CorrelatedInPlans")
        SELECT c.Code FROM cu_cust c ;
            WHERE c.MatchVal IN ( ;
                SELECT a.Val FROM cu_a a WHERE a.Cid = c.Id ;
                UNION ;
                SELECT k.Val FROM cu_const_nonempty k ;
            ) ;
            ORDER BY c.Code INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedInPlans", inPlansBefore)
        VerifyTable(2, "Correlated UNION IN with uncorrelated branch should decorrelate", TRUE, {{"A   "}, {"B   "}})

        // 3. Correlated UNION vs UNION ALL scalar decorrelation + SELECT DISTINCT scalar decorrelation.
        // For Id=1: cu_a yields "Alpha" (C(5)) and cu_b yields "Alpha     " (C(10)) => UNION deduplicates to 1 row, padded to C(10)!
        LOCAL scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans") AS INT
        LOCAL scalarExecBefore := SqlOptimizationCount("ScalarExecutions") AS INT
        SELECT c.Code, ;
            (SELECT a.Name FROM cu_a a WHERE a.Cid = c.Id ;
             UNION ;
             SELECT b.Name FROM cu_b b WHERE b.Code = c.Code) AS MergedName ;
            FROM cu_cust c ORDER BY c.Code INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedScalarPlans", scalarPlansBefore)
        IF !disableOptimizations
            Xunit.Assert.Equal(scalarExecBefore, SqlOptimizationCount("ScalarExecutions"))
        ENDIF
        VerifySchemaColumn(DbStruct(), 2, "C", 10, 0, TRUE)
        VerifyTable(5, "Correlated UNION scalar should deduplicate equal values across branches and widen character width", TRUE, ;
            { ;
                {"A   ", "Alpha     "}, ;
                {"B   ", "Beta      "}, ;
                {"C   ", "GammaLong "}, ;
                {"D   ", .NULL.}, ;
                {"E   ", "Epsilon   "} ;
            })

        // Exact-length == comparison on widened C(10) UNION scalar in WHERE.
        SELECT c.Code FROM cu_cust c ;
            WHERE (SELECT a.Name FROM cu_a a WHERE a.Cid = c.Id ;
                   UNION ;
                   SELECT b.Name FROM cu_b b WHERE b.Code = c.Code) == "Beta      " ;
            ORDER BY c.Code INTO CURSOR cu_res
        VerifyTable(1, "Correlated UNION scalar should pad character results to widened UNION width for exact == comparison", TRUE, {{"B   "}})

        // Same query with UNION ALL must throw on Id=1 (two identical "Alpha" rows) and Id=2 (two "Beta" rows).
        LOCAL unionAllScalarThrew := FALSE AS LOGIC
        TRY
            SELECT c.Code, ;
                (SELECT a.Name FROM cu_a a WHERE a.Cid = c.Id ;
                 UNION ALL ;
                 SELECT b.Name FROM cu_b b WHERE b.Code = c.Code) AS MergedName ;
                FROM cu_cust c WHERE c.Code = "A   " INTO CURSOR cu_err
        CATCH ex AS Exception
            unionAllScalarThrew := ex:Message:Contains("more than one record")
        END TRY
        Xunit.Assert.True(unionAllScalarThrew)

        // Pure UNION ALL succeeds when at most one branch returns one row per outer row.
        scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
        scalarExecBefore := SqlOptimizationCount("ScalarExecutions")
        SELECT c.Code, ;
            (SELECT a.Amt FROM cu_a a WHERE a.Cid = c.Id AND a.Active ;
             UNION ALL ;
             SELECT b.Amt FROM cu_b b WHERE b.Code = c.Code AND b.Cid != 1) AS OnlyAmt ;
            FROM cu_cust c ORDER BY c.Code INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedScalarPlans", scalarPlansBefore)
        IF !disableOptimizations
            Xunit.Assert.Equal(scalarExecBefore, SqlOptimizationCount("ScalarExecutions"))
        ENDIF
        VerifyTable(5, "Correlated UNION ALL scalar should decorrelate when single row per outer row", TRUE, ;
            {{"A   ", 100.00}, {"B   ", 200.00}, {"C   ", 300.00}, {"D   ", .NULL.}, {"E   ", 500.00}})

        // Distinct values across two UNION branches must still throw cardinality error!
        CREATE CURSOR cu_diff_b (Cid I, Name C(10))
        INSERT INTO cu_diff_b VALUES (1, "Different ")
        LOCAL unionDistinctMultiThrew := FALSE AS LOGIC
        TRY
            SELECT c.Id, ;
                (SELECT a.Name FROM cu_a a WHERE a.Cid = c.Id ;
                 UNION ;
                 SELECT d.Name FROM cu_diff_b d WHERE d.Cid = c.Id) AS Nm ;
                FROM cu_cust c WHERE c.Id = 1 INTO CURSOR cu_err
        CATCH ex AS Exception
            unionDistinctMultiThrew := ex:Message:Contains("more than one record")
        END TRY
        Xunit.Assert.True(unionDistinctMultiThrew)

        // Single-branch SELECT DISTINCT correlated scalar decorrelation.
        scalarPlansBefore := SqlOptimizationCount("CorrelatedScalarPlans")
        scalarExecBefore := SqlOptimizationCount("ScalarExecutions")
        SELECT c.Code, (SELECT DISTINCT a.Name FROM cu_a a WHERE a.Cid = c.Id) AS DistinctName ;
            FROM cu_cust c ORDER BY c.Code INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedScalarPlans", scalarPlansBefore)
        IF !disableOptimizations
            Xunit.Assert.Equal(scalarExecBefore, SqlOptimizationCount("ScalarExecutions"))
        ENDIF
        VerifyTable(5, "Single-branch SELECT DISTINCT correlated scalar should decorrelate and collapse duplicates", TRUE, ;
            {{"A   ", "Alpha"}, {"B   ", "Beta "}, {"C   ", .NULL.}, {"D   ", .NULL.}, {"E   ", .NULL.}})

        // 4. Correlated UNION / UNION ALL scalar memoization (grouped UNION, mixed UNION/UNION ALL, NULL key component).
        CREATE CURSOR cu_memo_outer (RowId I, K1 I NULL, K2 C(4) NULL, Extra I)
        INSERT INTO cu_memo_outer VALUES (1, 1, "X   ", 10)
        INSERT INTO cu_memo_outer VALUES (2, 1, "X   ", 20)
        INSERT INTO cu_memo_outer VALUES (3, .NULL., "E   ", 30)
        INSERT INTO cu_memo_outer VALUES (4, .NULL., "E   ", 40)
        INSERT INTO cu_memo_outer VALUES (5, 3, "C   ", 50)

        LOCAL memoPlansBefore := SqlOptimizationCount("CorrelatedScalarCachePlans") AS INT
        LOCAL memoHitsBefore := SqlOptimizationCount("CorrelatedScalarCacheHits") AS INT
        LOCAL nullShortcutsBefore := SqlOptimizationCount("CorrelatedScalarNullKeys") AS INT
        SELECT m.RowId, ;
            (SELECT SUM(a.Amt) FROM cu_a a WHERE a.Cid = m.K1 GROUP BY a.Cid ;
             UNION ;
             SELECT SUM(b.Amt) FROM cu_b b WHERE b.Code = m.K2 GROUP BY b.Code) AS UnionSum ;
            FROM cu_memo_outer m ORDER BY m.RowId INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedScalarCachePlans", memoPlansBefore)
        IF !disableOptimizations
            // Rows (1, "X") and (2, "X") share key -> 1 hit; Rows (.NULL., "E") and (.NULL., "E") share key -> 1 hit.
            Xunit.Assert.Equal(2, SqlOptimizationCount("CorrelatedScalarCacheHits") - memoHitsBefore)
            // UNION memo must NOT falsely NULL-shortcut when K1 is NULL because branch 1 matches K2="E"!
            Xunit.Assert.Equal(nullShortcutsBefore, SqlOptimizationCount("CorrelatedScalarNullKeys"))
        ENDIF
        VerifyTable(5, "Correlated grouped UNION scalar should memoize safely including NULL-key components", TRUE, ;
            {{1, 100.00}, {2, 100.00}, {3, 500.00}, {4, 500.00}, {5, 300.00}})

        // Mixed UNION + UNION ALL (3-branch) falls through decorrelation and uses memoization.
        memoPlansBefore := SqlOptimizationCount("CorrelatedScalarCachePlans")
        memoHitsBefore := SqlOptimizationCount("CorrelatedScalarCacheHits")
        SELECT m.RowId, ;
            (SELECT a.Amt FROM cu_a a WHERE a.Cid = m.K1 ;
             UNION ;
             SELECT a2.Amt FROM cu_a a2 WHERE a2.Cid = m.K1 ;
             UNION ALL ;
             SELECT b.Amt FROM cu_b b WHERE b.Code = m.K2 AND b.Cid != 1) AS MixedAmt ;
            FROM cu_memo_outer m ORDER BY m.RowId INTO CURSOR cu_res
        VerifySqlOptimization("CorrelatedScalarCachePlans", memoPlansBefore)
        IF !disableOptimizations
            Xunit.Assert.Equal(2, SqlOptimizationCount("CorrelatedScalarCacheHits") - memoHitsBefore)
        ENDIF
        VerifyTable(5, "Mixed UNION + UNION ALL correlated scalar should memoize accurately", TRUE, ;
            {{1, 100.00}, {2, 100.00}, {3, 500.00}, {4, 500.00}, {5, 300.00}})

        // A work-area reference is independent of the UNION correlation keys.
        memoPlansBefore := SqlOptimizationCount("CorrelatedScalarCachePlans")
        SELECT m.RowId, ;
            (SELECT a.Amt + cu_memo_outer.Extra FROM cu_a a WHERE a.Cid = m.K1 ;
             UNION ;
             SELECT b.Amt + cu_memo_outer.Extra FROM cu_b b WHERE b.Code = m.K2) AS Adjusted ;
            FROM cu_memo_outer m ORDER BY m.RowId INTO CURSOR cu_res
        Xunit.Assert.Equal(memoPlansBefore, SqlOptimizationCount("CorrelatedScalarCachePlans"))
        VerifyTable(5, "UNION branches read the same initial work-area record", TRUE, ;
            {{1, 150.00}, {2, 150.00}, {3, 550.00}, {4, 550.00}, {5, 350.00}})

        // 5. SET DELETED ON with correlated UNION EXISTS / IN / scalar.
        DELETE FROM cu_b WHERE Cid = 99
        SET DELETED ON

        SELECT c.Code FROM cu_cust c ;
            WHERE EXISTS ( ;
                SELECT a.Cid FROM cu_a a WHERE a.Cid = c.Id ;
                UNION ;
                SELECT b.Cid FROM cu_b b WHERE b.Code = c.Code ;
            ) ;
            ORDER BY c.Code INTO CURSOR cu_res
        VerifyTable(3, "SET DELETED ON should exclude deleted rows in decorrelated UNION EXISTS", TRUE, ;
            {{"A   "}, {"B   "}, {"C   "}})

        // 6. Negative error cases (column-count mismatch, incompatible UNION types, aggregate in EXISTS branch 1).
        CREATE CURSOR cu_dates (Cid I, Dt D)
        INSERT INTO cu_dates VALUES (1, {^2025-01-01})

        DbSelectArea("cu_cust")
        LOCAL callerArea := VoDbGetSelect() AS DWORD

        FOREACH VAR badUnionSql IN <STRING>{ ;
            "SELECT c.Id FROM cu_cust c WHERE EXISTS (SELECT a.Cid FROM cu_a a WHERE a.Cid = c.Id UNION SELECT b.Cid, b.Val FROM cu_b b WHERE b.Cid = c.Id) INTO CURSOR cu_err", ;
            "SELECT c.Id FROM cu_cust c WHERE EXISTS (SELECT a.Cid FROM cu_a a WHERE a.Cid = c.Id UNION SELECT d.Dt FROM cu_dates d WHERE d.Cid = c.Id) INTO CURSOR cu_err", ;
            "SELECT c.Id FROM cu_cust c WHERE c.MatchVal IN (SELECT a.Val FROM cu_a a WHERE a.Cid = c.Id UNION SELECT d.Dt FROM cu_dates d WHERE d.Cid = c.Id) INTO CURSOR cu_err", ;
            "SELECT c.Id, (SELECT a.Val FROM cu_a a WHERE a.Cid = c.Id UNION SELECT d.Dt FROM cu_dates d WHERE d.Cid = c.Id) AS BadU FROM cu_cust c INTO CURSOR cu_err", ;
            "SELECT c.Id FROM cu_cust c WHERE EXISTS (SELECT a.Cid FROM cu_a a WHERE a.Cid = c.Id UNION SELECT COUNT(*) FROM cu_b b WHERE b.Cid = c.Id) INTO CURSOR cu_err" ;
        }
            LOCAL threw := FALSE AS LOGIC
            TRY
                VAR fromAt := badUnionSql:IndexOf(" FROM ", StringComparison.Ordinal)
                PRIVATE projection := badUnionSql:Substring(7, fromAt - 7)
                PRIVATE sources := badUnionSql:Substring(fromAt + 6)
                SELECT &projection FROM &sources
            CATCH AS Exception
                threw := TRUE
            END TRY
            IF !threw
                THROW Exception{"Expected UNION subquery validation failure for: " + badUnionSql}
            ENDIF
        NEXT
        Xunit.Assert.Equal(callerArea, VoDbGetSelect())
    FINALLY
        SET DELETED (previousDeleted)
        RuntimeState.Optimize := previousOptimize
        FOREACH VAR aliasName IN <STRING>{ ;
            "cu_err", "cu_res", "cu_dates", "cu_memo_outer", "cu_diff_b", ;
            "cu_const_nonempty", "cu_const", "cu_b", "cu_a", "cu_cust"}
            IF Used(aliasName)
                DbCloseArea(aliasName)
            ENDIF
        NEXT
        DbSelectArea(previousArea)
    END TRY
    RETURN

FUNCTION TestSelectOptionsParity() AS VOID
    LOCAL previousArea := VoDbGetSelect() AS DWORD
    LOCAL previousDefault := SetDefault() AS STRING
    LOCAL previousSafety := SetSafety() AS LOGIC
    LOCAL previousDatabase := XSharp.RDD.Dbc.GetCurrent() AS XSharp.RDD.DbcDatabase
    LOCAL testDir := System.IO.Path.Combine(System.IO.Path.GetTempPath(), "FoxSqlOpt" + Guid.NewGuid():ToString("N")) AS STRING
    LOCAL db1Path := System.IO.Path.Combine(testDir, "OptDbOne") AS STRING
    LOCAL db2Path := System.IO.Path.Combine(testDir, "OptDbTwo") AS STRING
    LOCAL db3Path := System.IO.Path.Combine(testDir, "OptDbAuto") AS STRING
    LOCAL db1Name := "OPTDBONE" AS STRING
    LOCAL db2Name := "OPTDBTWO" AS STRING
    LOCAL db3Name := "OPTDBAUTO" AS STRING

    TRY
        System.IO.Directory.CreateDirectory(testDir)
        SetDefault(testDir)
        SetSafety(FALSE)

        IF !XSharp.RDD.Dbc.Create(db1Path) .OR. !XSharp.RDD.Dbc.Open(db1Path, FALSE, FALSE, FALSE)
            THROW Exception{"Could not create/open OptDbOne database"}
        ENDIF
        IF !XSharp.RDD.Dbc.Create(db2Path) .OR. !XSharp.RDD.Dbc.Open(db2Path, FALSE, FALSE, FALSE)
            THROW Exception{"Could not create/open OptDbTwo database"}
        ENDIF
        IF !XSharp.RDD.Dbc.Create(db3Path)
            THROW Exception{"Could not create OptDbAuto database"}
        ENDIF
        XSharp.RDD.Dbc.Select(db1Name)

        CREATE CURSOR opt_src (Id I, Name C(12), DeptId I)
        INSERT INTO opt_src VALUES (1, "Alice", 10)
        INSERT INTO opt_src VALUES (2, "Bob", 20)
        INSERT INTO opt_src VALUES (3, "Cara", 10)

        CREATE CURSOR opt_dept (DeptId I, DeptName C(10))
        INSERT INTO opt_dept VALUES (10, "Eng")
        INSERT INTO opt_dept VALUES (20, "Sales")

        // 1. INTO TABLE ... DATABASE (active DBC) with long column alias (>10 chars).
        SELECT Id, Name AS CustomerFullName FROM opt_src ORDER BY Id INTO TABLE tbl_active DATABASE OptDbOne
        Xunit.Assert.Equal("TBL_ACTIVE", Alias():ToUpperInvariant())
        Xunit.Assert.Equal(3, (INT)_TALLY)
        VerifyTable(3, "INTO TABLE DATABASE active DBC should write sorted rows", FALSE, ;
            {{1, "Alice       "}, {2, "Bob         "}, {3, "Cara        "}})
        VAR activeDbc := XSharp.RDD.DbcManager.ActiveDatabase
        Xunit.Assert.Equal(db1Name, activeDbc:Name:ToUpperInvariant())
        VAR activeTbl := activeDbc:FindTable("tbl_active")
        Xunit.Assert.NotNull(activeTbl)
        Xunit.Assert.Equal(2, activeTbl:Fields:Count)
        Xunit.Assert.Equal("CustomerFullName", activeTbl:Fields[1]:ObjectName, StringComparer.OrdinalIgnoreCase)
        VAR linkedRdd := (XSharp.RDD.IDbCatalogLink)RuntimeState.DataSession:CurrentWorkarea
        Xunit.Assert.False(String.IsNullOrEmpty(linkedRdd:CatalogName))
        DbCloseArea("tbl_active")

        // 2. INTO DBF ... DATABASE (non-active open DBC) NAME LongReportName preserves active DBC and opens under LongReportName.
        SELECT Id, Name AS VeryLongDisplayName FROM opt_src WHERE DeptId = 10 ORDER BY Id ;
            INTO DBF short_rpt DATABASE OptDbTwo NAME LongReportName
        Xunit.Assert.Equal("LONGREPORTNAME", Alias():ToUpperInvariant())
        Xunit.Assert.Equal(2, (INT)_TALLY)
        VerifyTable(2, "INTO DBF DATABASE NAME should write filtered rows under long alias", FALSE, ;
            {{1, "Alice       "}, {3, "Cara        "}})
        // Caller's active DBC must remain OptDbOne.
        Xunit.Assert.Equal(db1Name, XSharp.RDD.DbcManager.ActiveDatabase:Name:ToUpperInvariant())
        VAR db2 := XSharp.RDD.DbcManager.FindDatabaseByName(db2Name)
        VAR rptTbl := db2:FindTable("LongReportName")
        Xunit.Assert.NotNull(rptTbl)
        Xunit.Assert.Equal(2, rptTbl:Fields:Count)
        Xunit.Assert.Equal("VeryLongDisplayName", rptTbl:Fields[1]:ObjectName, StringComparer.OrdinalIgnoreCase)

        Xunit.Assert.Equal("VeryLongDisplayName", FieldName(2), StringComparer.OrdinalIgnoreCase)
        Xunit.Assert.Equal(2, (INT)FieldPos("VeryLongDisplayName"))

        // 3. Wildcard expansion from a DBC table preserves long column names into the new DBC table.
        SELECT * FROM LongReportName ORDER BY Id INTO TABLE wild_out DATABASE OptDbTwo NAME WildLongReport
        Xunit.Assert.Equal("WILDLONGREPORT", Alias():ToUpperInvariant())
        VerifyTable(2, "Wildcard INTO TABLE DATABASE should copy rows", FALSE, ;
            {{1, "Alice       "}, {3, "Cara        "}})
        VAR wildTbl := db2:FindTable("WildLongReport")
        Xunit.Assert.NotNull(wildTbl)
        Xunit.Assert.Equal("VeryLongDisplayName", wildTbl:Fields[1]:ObjectName, StringComparer.OrdinalIgnoreCase)
        DbCloseArea("WildLongReport")
        DbCloseArea("LongReportName")

        // 4. UNION ... INTO TABLE ... DATABASE ... NAME ... with ORDER BY long alias.
        SELECT Id, Name AS UnionLongLabel FROM opt_src WHERE Id = 3 ;
            UNION ALL ;
            SELECT Id, Name FROM opt_src WHERE Id = 1 ;
            ORDER BY UnionLongLabel ;
            INTO TABLE union_out DATABASE OptDbTwo NAME UnionLongTable
        Xunit.Assert.Equal("UNIONLONGTABLE", Alias():ToUpperInvariant())
        VerifyTable(2, "UNION INTO TABLE DATABASE NAME should order by long alias", FALSE, ;
            {{1, "Alice       "}, {3, "Cara        "}})
        VAR unionTbl := db2:FindTable("UnionLongTable")
        Xunit.Assert.NotNull(unionTbl)
        Xunit.Assert.Equal("UnionLongLabel", unionTbl:Fields[1]:ObjectName, StringComparer.OrdinalIgnoreCase)
        DbCloseArea("UnionLongTable")

        // 5. Name expressions and unopened DBC auto-open (leaving caller's active DBC intact).
        PRIVATE pcAutoTbl := "auto_out"
        PRIVATE pcAutoDbc := db3Path
        PRIVATE pcAutoLong := "AutoOpenedReport"
        SELECT Id FROM opt_src ORDER BY Id INTO TABLE (pcAutoTbl) DATABASE (pcAutoDbc) NAME (pcAutoLong)
        Xunit.Assert.Equal("AUTOOPENEDREPORT", Alias():ToUpperInvariant())
        VerifyTable(3, "Unopened DBC should be opened automatically for INTO TABLE DATABASE", TRUE, ;
            {{1}, {2}, {3}})
        Xunit.Assert.Equal(db1Name, XSharp.RDD.DbcManager.ActiveDatabase:Name:ToUpperInvariant())
        VAR db3 := XSharp.RDD.DbcManager.FindDatabaseByName(db3Name)
        Xunit.Assert.NotNull(db3)
        Xunit.Assert.NotNull(db3:FindTable("AutoOpenedReport"))

        // 6. INTO TABLE without DATABASE creates a free table even when a DBC is active.
        SELECT Id FROM opt_src WHERE Id = 2 INTO TABLE free_out
        Xunit.Assert.Equal("FREE_OUT", Alias():ToUpperInvariant())
        VAR freeRdd := (XSharp.RDD.IDbCatalogLink)RuntimeState.DataSession:CurrentWorkarea
        Xunit.Assert.True(String.IsNullOrEmpty(freeRdd:CatalogName))
        Xunit.Assert.Null(XSharp.RDD.DbcManager.ActiveDatabase:FindTable("free_out"))
        DbCloseArea("free_out")

        // 7. 0-row INTO TABLE DATABASE registers empty table and sets _TALLY = 0.
        SELECT Id, Name AS EmptyLongCol FROM opt_src WHERE Id < 0 INTO TABLE empty_out DATABASE OptDbOne NAME EmptyLongTbl
        Xunit.Assert.Equal("EMPTYLONGTBL", Alias():ToUpperInvariant())
        Xunit.Assert.Equal(0, (INT)_TALLY)
        Xunit.Assert.Equal(0, (INT)RecCount())
        Xunit.Assert.NotNull(XSharp.RDD.DbcManager.ActiveDatabase:FindTable("EmptyLongTbl"))
        DbCloseArea("EmptyLongTbl")

        // 8. SET SAFETY ON prevents overwrite of existing DBF or DBC table; SET SAFETY OFF replaces cleanly.
        SetSafety(TRUE)
        DbSelectArea("opt_src")
        LOCAL safetyCallerArea := VoDbGetSelect() AS DWORD
        LOCAL threwSafetyFile := FALSE AS LOGIC
        TRY
            SELECT Id FROM opt_src WHERE Id = 1 INTO TABLE tbl_active DATABASE OptDbOne
        CATCH AS Exception
            threwSafetyFile := TRUE
        END TRY
        Xunit.Assert.True(threwSafetyFile, "SET SAFETY ON should reject overwriting existing DBF")
        Xunit.Assert.Equal(safetyCallerArea, VoDbGetSelect())

        LOCAL threwSafetyDbc := FALSE AS LOGIC
        TRY
            SELECT Id FROM opt_src WHERE Id = 1 INTO TABLE fresh_file DATABASE OptDbOne NAME tbl_active
        CATCH AS Exception
            threwSafetyDbc := TRUE
        END TRY
        Xunit.Assert.True(threwSafetyDbc, "SET SAFETY ON should reject duplicate DBC table name")
        Xunit.Assert.False(System.IO.File.Exists(System.IO.Path.Combine(testDir, "fresh_file.DBF")))
        Xunit.Assert.Equal(safetyCallerArea, VoDbGetSelect())

        SetSafety(FALSE)
        SELECT Id FROM opt_src WHERE Id = 2 INTO TABLE tbl_active DATABASE OptDbOne
        VerifyTable(1, "SET SAFETY OFF should replace existing DBC table cleanly", TRUE, {{2}})
        Xunit.Assert.NotNull(XSharp.RDD.DbcManager.ActiveDatabase:FindTable("tbl_active"))

        VAR originalTable := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("tbl_active")
        Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", System.IO.Path.Combine(testDir, "tbl_active.DBF"), "tbl_active", TRUE, FALSE))
        VAR savedArea := VoDbGetSelect()
        LOCAL reopenFailed := FALSE AS LOGIC
        LOCAL injectReopenFailure := TRUE AS LOGIC
        LOCAL failReopen := { sender, args =>
            IF injectReopenFailure .AND. args:Type == XSharp.RDD.Enums.DbNotificationType.FileOpen .AND. ;
                String.Equals(sender:Alias, "tbl_active", StringComparison.OrdinalIgnoreCase)
                injectReopenFailure := FALSE
                THROW InvalidOperationException{"Injected SELECT destination reopen failure"}
            ENDIF
        } AS XSharp.DbNotifyEventHandler
        CoreDb.Notify += failReopen
        TRY
            SELECT Id FROM opt_src WHERE Id = 1 INTO TABLE tbl_active DATABASE OptDbOne
        CATCH AS Exception
            reopenFailed := TRUE
        FINALLY
            CoreDb.Notify -= failReopen
        END TRY
        Xunit.Assert.True(reopenFailed)
        Xunit.Assert.False(injectReopenFailure)
        VAR restoredTable := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("tbl_active")
        Xunit.Assert.Equal(originalTable:ObjectID, restoredTable:ObjectID)
        Xunit.Assert.Equal(savedArea, VoDbGetSelect())
        Xunit.Assert.Equal("TBL_ACTIVE", Alias())
        VerifyTable(1, "Failed SELECT INTO TABLE must restore original rows", TRUE, {{2}})

        // 9. Failure cleanup: missing DBC leaves no orphaned DBF and restores work area and active DBC.
        DbSelectArea("opt_src")
        LOCAL missingCallerArea := VoDbGetSelect() AS DWORD
        LOCAL threwMissingDbc := FALSE AS LOGIC
        TRY
            SELECT Id FROM opt_src INTO TABLE ghost_tbl DATABASE NoSuchDbc
        CATCH ex AS Exception
            threwMissingDbc := TRUE
            Xunit.Assert.Contains("Database", ex:Message, StringComparison.OrdinalIgnoreCase)
        END TRY
        Xunit.Assert.True(threwMissingDbc)
        Xunit.Assert.False(System.IO.File.Exists(System.IO.Path.Combine(testDir, "ghost_tbl.DBF")))
        Xunit.Assert.Equal(missingCallerArea, VoDbGetSelect())
        Xunit.Assert.Equal(db1Name, XSharp.RDD.DbcManager.ActiveDatabase:Name:ToUpperInvariant())

        // 10. Per-table WITH (BUFFERING = .F.) across single-table, JOIN, nested groups, UNION, derived, subqueries, UPDATE/DELETE.
        PRIVATE plBufFalse := .F.
        PRIVATE plBufTrue := .T.
        LOCAL lLocalBufFalse := .F. AS LOGIC
        LOCAL lLocalBufTrue := .T. AS LOGIC
        Xunit.Assert.False(lLocalBufFalse)
        Xunit.Assert.True(lLocalBufTrue)

        SELECT Id FROM opt_src WITH (BUFFERING = .F.) ORDER BY Id INTO CURSOR buf_res
        VerifyTable(3, "Single-table WITH (BUFFERING = .F.) should succeed", TRUE, {{1}, {2}, {3}})

        SELECT s.Id, d.DeptName FROM opt_src s WITH (BUFFERING = m.plBufFalse) ;
            INNER JOIN opt_dept d WITH (BUFFERING = lLocalBufFalse) ON s.DeptId = d.DeptId ;
            ORDER BY s.Id INTO CURSOR buf_res
        VerifyTable(3, "JOIN with per-table WITH (BUFFERING = .F.) via memvar/local should succeed", TRUE, ;
            {{1, "Eng       "}, {2, "Sales     "}, {3, "Eng       "}})

        SELECT d.Id FROM (SELECT Id FROM opt_src WITH (BUFFERING = .F.) WHERE Id <= 2) d ;
            WHERE EXISTS (SELECT 1 FROM opt_dept p WITH (BUFFERING = .F.) WHERE p.DeptId = 10) ;
            UNION ALL ;
            SELECT Id FROM opt_src WITH (BUFFERING = .F.) WHERE Id = 3 ;
            ORDER BY Id INTO CURSOR buf_res
        VerifyTable(3, "Derived table, subquery, and UNION with WITH (BUFFERING = .F.) should succeed", TRUE, ;
            {{1}, {2}, {3}})

        CREATE CURSOR opt_dml (Id I, Tag C(4))
        INSERT INTO opt_dml VALUES (1, "old")
        INSERT INTO opt_dml VALUES (2, "old")
        UPDATE opt_dml SET Tag = "new" WHERE EXISTS (SELECT 1 FROM opt_src WITH (BUFFERING = .F.) WHERE opt_src.Id = opt_dml.Id AND opt_src.DeptId = 10)
        SELECT Id, Tag FROM opt_dml ORDER BY Id INTO CURSOR buf_res
        VerifyTable(2, "UPDATE subquery with WITH (BUFFERING = .F.) should succeed", TRUE, ;
            {{1, "new "}, {2, "old "}})

        DELETE FROM opt_dml WHERE EXISTS (SELECT 1 FROM opt_src WITH (BUFFERING = .F.) WHERE opt_src.Id = opt_dml.Id AND opt_src.DeptId = 20)
        Xunit.Assert.Equal(1, (INT)_TALLY)
        SELECT Id FROM opt_dml WHERE !DELETED() ORDER BY Id INTO CURSOR buf_res
        VerifyTable(1, "DELETE subquery with WITH (BUFFERING = .F.) should succeed", TRUE, {{1}})

        // 11. Negative runtime cases for WITH (BUFFERING = .T.), non-logical, subquery/aggregate expressions, and unsupported output options.
        DbSelectArea("opt_src")
        LOCAL errCallerArea := VoDbGetSelect() AS DWORD

        LOCAL threwLocalTrue := FALSE AS LOGIC
        TRY
            SELECT Id FROM opt_src WITH (BUFFERING = lLocalBufTrue) INTO CURSOR buf_err
        CATCH ex AS Exception
            threwLocalTrue := TRUE
            Xunit.Assert.Contains("BUFFERING = .T.", ex:Message, StringComparison.OrdinalIgnoreCase)
        END TRY
        Xunit.Assert.True(threwLocalTrue, "WITH (BUFFERING = lLocalBufTrue) must be rejected")
        Xunit.Assert.False(Used("buf_err"))
        Xunit.Assert.Equal(errCallerArea, VoDbGetSelect())

        VAR badSelectCases := List<KeyValuePair<STRING, STRING>>{}
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src WITH (BUFFERING = .T.) INTO CURSOR buf_err", "BUFFERING = .T."})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src WITH (BUFFERING = m.plBufTrue) INTO CURSOR buf_err", "BUFFERING = .T."})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT s.Id FROM opt_src s WITH (BUFFERING = .F.) JOIN opt_dept d WITH (BUFFERING = .T.) ON s.DeptId = d.DeptId INTO CURSOR buf_err", "BUFFERING = .T."})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src WITH (BUFFERING = .F.) UNION ALL SELECT Id FROM opt_src WITH (BUFFERING = .T.) INTO CURSOR buf_err", "BUFFERING = .T."})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT d.Id FROM (SELECT Id FROM opt_src WITH (BUFFERING = .T.)) d INTO CURSOR buf_err", "BUFFERING = .T."})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT s.Id FROM opt_src s WHERE EXISTS (SELECT 1 FROM opt_dept d WITH (BUFFERING = .T.) WHERE d.DeptId = s.DeptId) INTO CURSOR buf_err", "BUFFERING = .T."})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src WITH (BUFFERING = 1) INTO CURSOR buf_err", "logical"})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src WITH (BUFFERING = 'F') INTO CURSOR buf_err", "logical"})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src WITH (BUFFERING = .NULL.) INTO CURSOR buf_err", "logical"})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src WITH (BUFFERING = (SELECT .F. FROM opt_dept WHERE DeptId = 10)) INTO CURSOR buf_err", "subquer"})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src WITH (BUFFERING = COUNT(*) > 0) INTO CURSOR buf_err", "aggregate"})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src TO FILE out.txt", "TO FILE"})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src TO PRINTER PROMPT", "TO PRINTER"})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src TO SCREEN", "TO SCREEN"})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src PREFERENCE mypref", "PREFERENCE"})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src NOCONSOLE", "NOCONSOLE"})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src PLAIN", "PLAIN"})
        badSelectCases:Add(KeyValuePair<STRING, STRING>{"SELECT Id FROM opt_src NOWAIT", "NOWAIT"})
        FOREACH VAR badCase IN badSelectCases
            LOCAL threw := FALSE AS LOGIC
            TRY
                VAR fromAt := badCase:Key:IndexOf(" FROM ", StringComparison.Ordinal)
                PRIVATE projection := badCase:Key:Substring(7, fromAt - 7)
                PRIVATE sources := badCase:Key:Substring(fromAt + 6)
                SELECT &projection FROM &sources
            CATCH ex AS Exception
                threw := TRUE
                Xunit.Assert.Contains(badCase:Value, ex:Message, StringComparison.OrdinalIgnoreCase)
            END TRY
            Xunit.Assert.True(threw, "Expected error for: " + badCase:Key)
            Xunit.Assert.False(Used("buf_err"))
            Xunit.Assert.Equal(errCallerArea, VoDbGetSelect())
        NEXT

        LOCAL threwUpdBuf := FALSE AS LOGIC
        TRY
            UPDATE opt_dml SET Tag = "bad" WHERE EXISTS (SELECT 1 FROM opt_src WITH (BUFFERING = .T.) WHERE opt_src.Id = opt_dml.Id)
        CATCH ex AS Exception
            threwUpdBuf := TRUE
            Xunit.Assert.Contains("BUFFERING = .T.", ex:Message, StringComparison.OrdinalIgnoreCase)
        END TRY
        Xunit.Assert.True(threwUpdBuf, "UPDATE subquery with WITH (BUFFERING = .T.) must be rejected")

        LOCAL threwDelBuf := FALSE AS LOGIC
        TRY
            DELETE FROM opt_dml WHERE EXISTS (SELECT 1 FROM opt_src WITH (BUFFERING = .T.) WHERE opt_src.Id = opt_dml.Id)
        CATCH ex AS Exception
            threwDelBuf := TRUE
            Xunit.Assert.Contains("BUFFERING = .T.", ex:Message, StringComparison.OrdinalIgnoreCase)
        END TRY
        Xunit.Assert.True(threwDelBuf, "DELETE subquery with WITH (BUFFERING = .T.) must be rejected")
        Xunit.Assert.Equal(errCallerArea, VoDbGetSelect())
    FINALLY
        FOREACH VAR aliasName IN <STRING>{ ;
            "buf_err", "buf_res", "opt_dml", "tbl_active", "LongReportName", "WildLongReport", ;
            "UnionLongTable", "AutoOpenedReport", "free_out", "EmptyLongTbl", "opt_dept", "opt_src"}
            IF Used(aliasName)
                DbCloseArea(aliasName)
            ENDIF
        NEXT
        FOREACH VAR dbName IN <STRING>{db3Name, db2Name, db1Name}
            IF XSharp.RDD.Dbc.IsUsed(dbName)
                XSharp.RDD.Dbc.Close(dbName)
            ENDIF
        NEXT
        IF previousDatabase == NULL_OBJECT
            XSharp.RDD.Dbc.Select()
        ELSE
            XSharp.RDD.Dbc.Select(previousDatabase:Name)
        ENDIF
        SetSafety(previousSafety)
        SetDefault(previousDefault)
        IF System.IO.Directory.Exists(testDir)
            TRY
                System.IO.Directory.Delete(testDir, TRUE)
            CATCH
                NOP
            END TRY
        ENDIF
        DbSelectArea(previousArea)
    END TRY
    RETURN

FUNCTION VerifyCursorFieldNameMapping() AS VOID
    VAR rdd := (XSharp.RDD.IRdd)RuntimeState.Workareas:CurrentWorkarea
    VAR physicalName := rdd:GetField(1):Name
    VAR otherPhysicalName := rdd:GetField(2):Name
    VAR originalAlias := rdd:FieldName(1)
    VAR otherAlias := rdd:FieldName(2)

    rdd:FieldInfo(1, DbFieldInfo.DBS_ALIAS, "temporary_name")
    rdd:FieldInfo(1, DbFieldInfo.DBS_ALIAS, "TEMPORARY_NAME")
    Xunit.Assert.Equal("TEMPORARY_NAME", rdd:FieldName(1))
    Xunit.Assert.Equal(1, (INT)rdd:FieldIndex(physicalName))
    Xunit.Assert.Equal(1, (INT)rdd:FieldIndex("temporary_name"))
    Xunit.Assert.Equal(0, (INT)rdd:FieldIndex(originalAlias))

    rdd:FieldInfo(1, DbFieldInfo.DBS_ALIAS, "replacement_name")
    Xunit.Assert.Equal(0, (INT)rdd:FieldIndex("temporary_name"))
    Xunit.Assert.Equal(1, (INT)rdd:FieldIndex("replacement_name"))
    Xunit.Assert.Equal(1, (INT)rdd:FieldIndex(physicalName))

    LOCAL duplicateRejected := FALSE AS LOGIC
    TRY
        rdd:FieldInfo(1, DbFieldInfo.DBS_ALIAS, otherPhysicalName)
    CATCH ex AS ArgumentException
        duplicateRejected := ex:Message:Contains(otherPhysicalName:Trim():ToUpperInvariant())
    END TRY
    Xunit.Assert.True(duplicateRejected)
    duplicateRejected := FALSE
    TRY
        rdd:FieldInfo(1, DbFieldInfo.DBS_ALIAS, otherAlias)
    CATCH ex AS ArgumentException
        duplicateRejected := ex:Message:Contains(otherAlias:Trim():ToUpperInvariant())
    END TRY
    Xunit.Assert.True(duplicateRejected)
    Xunit.Assert.Equal("REPLACEMENT_NAME", rdd:FieldName(1))
    Xunit.Assert.Equal(1, (INT)rdd:FieldIndex(physicalName))
    Xunit.Assert.Equal(1, (INT)rdd:FieldIndex("replacement_name"))
    Xunit.Assert.Equal(2, (INT)rdd:FieldIndex(otherAlias))

    rdd:FieldInfo(1, DbFieldInfo.DBS_ALIAS, String.Empty)
    Xunit.Assert.Equal(physicalName, rdd:FieldName(1))
    Xunit.Assert.Equal(1, (INT)rdd:FieldIndex(physicalName))
    Xunit.Assert.Equal(0, (INT)rdd:FieldIndex("replacement_name"))

    rdd:FieldInfo(1, DbFieldInfo.DBS_ALIAS, originalAlias)
    Xunit.Assert.Equal(originalAlias, rdd:FieldName(1))
    Xunit.Assert.Equal(1, (INT)rdd:FieldIndex(physicalName))
    Xunit.Assert.Equal(1, (INT)rdd:FieldIndex(originalAlias))
    RETURN

FUNCTION TestLongCursorFieldNames() AS VOID
    CREATE CURSOR long_source (customer_name C(10), customer_nickname C(10))
    INSERT INTO long_source (customer_name, customer_nickname) VALUES ("Alice", "Al")
    Xunit.Assert.Equal("CUSTOMER_NAME", FieldName(1))
    Xunit.Assert.Equal("CUSTOMER_NICKNAME", FieldName(2))

    SELECT customer_name, customer_nickname FROM long_source INTO CURSOR long_result
    Xunit.Assert.Equal("CUSTOMER_NAME", FieldName(1))
    Xunit.Assert.Equal("CUSTOMER_NICKNAME", FieldName(2))
    VAR resultRdd := (XSharp.RDD.IRdd)RuntimeState.Workareas:CurrentWorkarea
    VAR physicalName := resultRdd:GetField(1):Name
    VerifyCursorFieldNameMapping()
    Xunit.Assert.Equal(1, (INT)FieldPos("Customer_Name"))
    Xunit.Assert.Equal(1, (INT)FieldPos(physicalName))
    VAR schema := DbStruct()
    Xunit.Assert.Equal("CUSTOMER_NAME", (STRING)schema[1, 1])
    Xunit.Assert.Equal("CUSTOMER_NICKNAME", (STRING)schema[2, 1])
    Xunit.Assert.Equal("Alice", AllTrim((STRING)long_result->customer_name))

    SELECT *, customer_name AS customer_n FROM long_result INTO CURSOR long_result READWRITE
    Xunit.Assert.Equal(3, (INT)FieldPos("customer_n"))
    SELECT r.customer_name, r.customer_nickname FROM long_result r ;
        UNION ALL SELECT customer_name, customer_nickname FROM long_source ;
        ORDER BY customer_name INTO CURSOR long_union
    Xunit.Assert.Equal("CUSTOMER_NAME", FieldName(1))
    Xunit.Assert.Equal("CUSTOMER_NICKNAME", FieldName(2))
    VerifyTable(2, "UNION preserves logical names and values", TRUE, {{"Alice", "Al"}, {"Alice", "Al"}})

    SELECT * FROM long_result
    Xunit.Assert.Equal("CUSTOMER_NAME", FieldName(1))
    SELECT customer_name, customer_nickname FROM long_result INTO TABLE long_free
    Xunit.Assert.Equal(0, (INT)FieldPos("customer_name"))
    Xunit.Assert.True(FieldName(1):Length <= 10)
    VerifyTable(1, "Free DBF preserves both values with physical names", TRUE, {{"Alice", "Al"}})

    SELECT customer_name AS customer_n FROM long_result INTO CURSOR long_result READWRITE
    Xunit.Assert.Equal("CUSTOMER_N", FieldName(1))
    Xunit.Assert.Equal(1, (INT)FieldPos("customer_n"))
    Xunit.Assert.Equal(0, (INT)FieldPos("customer_name"))
    RETURN

#command SELECT ProbeValue FROM UdcPrecedenceSource INTO CURSOR UdcPrecedenceResult => CREATE CURSOR UdcPrecedenceResult (ProbeValue I)

FUNCTION TestSqlUdcCommandPrecedence() AS VOID
    SELECT ProbeValue FROM UdcPrecedenceSource INTO CURSOR UdcPrecedenceResult
    Xunit.Assert.True(Used("UdcPrecedenceResult"))
    Xunit.Assert.Equal(1, (INT)FieldPos("ProbeValue"))
    USE IN UdcPrecedenceResult
    RETURN
