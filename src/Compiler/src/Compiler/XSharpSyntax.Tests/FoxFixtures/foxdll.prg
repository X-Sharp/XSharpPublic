* DECLARE ... IN: functions in external DLLs
DECLARE INTEGER GetTickCount IN kernel32
DECLARE INTEGER MessageBox IN user32 AS MsgBox INTEGER hWnd, STRING cText, STRING cCaption, INTEGER nType
DECLARE SHORT Beep IN kernel32 INTEGER, INTEGER
DECLARE INTEGER GetLastError IN kernel32.dll
DECLARE STRING GetEnv IN mylib STRING @cName
