// Proyecto: XSharp.VFP
// Fichero: Win32.prg

USING System
USING System.Runtime.InteropServices

BEGIN NAMESPACE XSharp.VFP

    INTERNAL PARTIAL STATIC CLASS Win32
        PUBLIC CONST DESKTOP_HORZRES := 117 AS INT
        PUBLIC CONST DESKTOP_VERTRES := 118 AS INT

        [DllImport("gdi32.dll", CharSet := CharSet.Auto, SetLastError := TRUE, ExactSpelling := TRUE)];
        PUBLIC STATIC EXTERN METHOD GetDeviceCaps(hDC AS IntPtr, nIndex AS INT) AS INT

        [DllImport("user32.dll", CharSet := CharSet.Auto, SetLastError := TRUE, ExactSpelling := TRUE)];
        PUBLIC STATIC EXTERN METHOD GetDC(hWnd AS IntPtr) AS IntPtr

        [DllImport("user32.dll", CharSet := CharSet.Auto, SetLastError := TRUE, ExactSpelling := TRUE)];
        PUBLIC STATIC EXTERN METHOD ReleaseDC(hWnd AS IntPtr, hDC AS IntPtr) AS INT

        [DllImport("kernel32.dll", CharSet := CharSet.Auto,  SetLastError := TRUE)];
        PUBLIC STATIC EXTERN METHOD GetDriveType(lpRootPathName AS STRING) AS DWORD

        [DllImport("user32.dll", CharSet := CharSet.Auto, ExactSpelling := TRUE, SetLastError := TRUE)];
        PUBLIC STATIC EXTERN METHOD GetSystemMetrics(nIndex AS INT) AS INT

        [DllImport("kernel32.dll")];
        PUBLIC STATIC EXTERN METHOD GetConsoleWindow() AS IntPtr

        [DllImport("winspool.drv", CharSet := CharSet.Unicode, SetLastError := TRUE)];
        PUBLIC STATIC EXTERN METHOD GetDefaultPrinter(pszBuffer AS System.Text.StringBuilder, pcchBuffer REF INT) AS LOGIC

        /// <summary>The name of the Windows default printer, or "" when there is none.</summary>
        PUBLIC STATIC METHOD GetDefaultPrinterName() AS STRING
            LOCAL nSize := 0 AS INT
            GetDefaultPrinter(NULL, REF nSize)
            IF nSize <= 0
                RETURN ""
            ENDIF
            VAR sb := System.Text.StringBuilder{nSize}
            IF GetDefaultPrinter(sb, REF nSize)
                RETURN sb:ToString()
            ENDIF
            RETURN ""

        PUBLIC CONST FO_DELETE          := 3 AS DWORD
        PUBLIC CONST FOF_SILENT         := 0x0004 AS WORD
        PUBLIC CONST FOF_NOCONFIRMATION := 0x0010 AS WORD
        PUBLIC CONST FOF_ALLOWUNDO      := 0x0040 AS WORD
        PUBLIC CONST FOF_NOERRORUI      := 0x0400 AS WORD

        // SHFILEOPSTRUCT is packed on 1 byte in a 32-bit process, and on 8 bytes in a 64-bit process
        [StructLayout(LayoutKind.Sequential, CharSet := CharSet.Unicode, Pack := 1)];
        PUBLIC STRUCTURE SHFILEOPSTRUCT32
            PUBLIC hwnd AS IntPtr
            PUBLIC wFunc AS DWORD
            PUBLIC pFrom AS STRING
            PUBLIC pTo AS STRING
            PUBLIC fFlags AS WORD
            [MarshalAs(UnmanagedType.Bool)];
            PUBLIC fAnyOperationsAborted AS LOGIC
            PUBLIC hNameMappings AS IntPtr
            PUBLIC lpszProgressTitle AS STRING
        END STRUCTURE

        [StructLayout(LayoutKind.Sequential, CharSet := CharSet.Unicode)];
        PUBLIC STRUCTURE SHFILEOPSTRUCT64
            PUBLIC hwnd AS IntPtr
            PUBLIC wFunc AS DWORD
            PUBLIC pFrom AS STRING
            PUBLIC pTo AS STRING
            PUBLIC fFlags AS WORD
            [MarshalAs(UnmanagedType.Bool)];
            PUBLIC fAnyOperationsAborted AS LOGIC
            PUBLIC hNameMappings AS IntPtr
            PUBLIC lpszProgressTitle AS STRING
        END STRUCTURE

        [DllImport("shell32.dll", CharSet := CharSet.Unicode, EntryPoint := "SHFileOperationW")];
        PUBLIC STATIC EXTERN METHOD SHFileOperation32(lpFileOp REF SHFILEOPSTRUCT32) AS INT

        [DllImport("shell32.dll", CharSet := CharSet.Unicode, EntryPoint := "SHFileOperationW")];
        PUBLIC STATIC EXTERN METHOD SHFileOperation64(lpFileOp REF SHFILEOPSTRUCT64) AS INT

        /// <summary>Moves a file to the Recycle Bin, without any dialog.</summary>
        PUBLIC STATIC METHOD SendToRecycleBin(cFile AS STRING) AS LOGIC
            LOCAL nFlags := (WORD) (FOF_ALLOWUNDO | FOF_NOCONFIRMATION | FOF_SILENT | FOF_NOERRORUI) AS WORD
            // pFrom is a list of names that ends with two zero characters
            LOCAL cFrom := cFile + e"\0" AS STRING
            IF IntPtr.Size == 4
                VAR op := SHFILEOPSTRUCT32{}
                op:wFunc  := FO_DELETE
                op:pFrom  := cFrom
                op:fFlags := nFlags
                RETURN SHFileOperation32(REF op) == 0 .AND. ! op:fAnyOperationsAborted
            ENDIF
            VAR op64 := SHFILEOPSTRUCT64{}
            op64:wFunc  := FO_DELETE
            op64:pFrom  := cFrom
            op64:fFlags := nFlags
            RETURN SHFileOperation64(REF op64) == 0 .AND. ! op64:fAnyOperationsAborted
    END CLASS

END NAMESPACE
