USING System
USING XSharp.RDD
USING XSharp.RDD.Support

#include "FoxProSql.xh"

FUNCTION CreateRiCatalog() AS VOID
    VAR path := System.IO.Path.Combine(SetDefault(), "cascade_catalog.dbc")
    Xunit.Assert.True(Dbc.Create(path))
    Xunit.Assert.True(Dbc.Open(path, FALSE, FALSE, FALSE))
    Dbc.Select("cascade_catalog")
    RETURN

FUNCTION EnableRiTable(name AS STRING, shared := FALSE AS LOGIC) AS VOID
    VAR table := DbcManager.ActiveDatabase:FindTable(name)
    VAR path := (STRING)DbInfo(DBI_FULLPATH)
    DbCloseArea()
    table:Properties:Add(DatabasePropertyType.InsertTrigger, "__ri_insert_" + name + "()")
    table:Properties:Add(DatabasePropertyType.UpdateTrigger, "__ri_update_" + name + "()")
    table:Properties:Add(DatabasePropertyType.DeleteTrigger, "__ri_delete_" + name + "()")
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", path, name, shared, FALSE))
    RETURN

