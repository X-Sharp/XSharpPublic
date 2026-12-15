// xsc -dialect:FoxPro -lb+ -memvar+ -vo4+ -r:XSharp.Core.dll -r:XSharp.RT.dll -r:XSharp.VFP.dll
FUNCTION Start() AS VOID
    ? Test("c4", {{"NOMBRE_MUY_LARGO", "C", 10, 0}})
    ? Test("c5", {{"NOMBRE_MUY", "C", 10, 0, "NOMBRE_MUY_LARGO"}})
    ? Test("c6", {{"NOMBRE_MUY", "C", 10, 0, "NOMBRE_MUY_LARGO", 0}})
    RETURN

FUNCTION Test(cId AS STRING, aEst AS ARRAY) AS STRING
    LOCAL cRes AS STRING
    DbCreate(System.IO.Path.GetTempFileName(), aEst, "DBFVFP", TRUE, "cur" + cId)
    cRes := cId + "|fieldname=" + FieldName(1) + ;
        "|dbs_alias=" + AsString(DbFieldInfo(DBS_ALIAS, 1)) + ;
        "|fieldpos_long=" + AllTrim(Str(FieldPos("NOMBRE_MUY_LARGO")))
    DbCloseArea()
    RETURN cRes
