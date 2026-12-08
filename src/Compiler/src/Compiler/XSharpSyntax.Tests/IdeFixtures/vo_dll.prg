// dialect: VO
_DLL FUNCTION GetTickCount() AS DWORD PASCAL:KERNEL32.GetTickCount
_DLL FUNC GetProcAddress(hModule AS PTR, lpProcName AS PSZ) AS PTR PASCAL:KERNEL32.GetProcAddress
INTERNAL _DLL FUNCTION CharToOemBuffA(lpszSrc AS PSZ, lpszDst AS PTR, cchDstLength AS DWORD) AS LOGIC PASCAL:USER32.CharToOemBuffA
_DLL PROCEDURE Sleep(dwMilliseconds AS DWORD) AS VOID PASCAL:KERNEL32.Sleep
_DLL PROCEDURE DoNothing() STRICT:my.dll.Entry

_DLL FUNCTION ByOrdinal() AS INT PASCAL:KERNEL32.123
_DLL FUNCTION ByHint(a AS INT) AS INT PASCAL:"my.dll".Name#12 AUTO
_DLL FUNCTION ByAddress(a AS INT) AS INT PASCAL:USER32.Name@12 ANSI
_DLL FUNCTION ExtOrdinal() AS INT PASCAL:my.dll.123 UNICODE

_DLL FUNC GetPrivateProfileInt(lpAppName AS PSZ, lpKeyName AS PSZ, nDefault AS INT,;
	lpFileName AS PSZ) AS DWORD PASCAL:KERNEL32.GetPrivateProfileIntA

[System.Runtime.InteropServices.DllImportAttribute("USER32.dll")];
_DLL FUNC SetForegroundWindow(hWnd AS IntPtr) AS LOGIC PASCAL:USER32.SetForegroundWindow

FUNCTION Start() AS VOID
    RETURN
