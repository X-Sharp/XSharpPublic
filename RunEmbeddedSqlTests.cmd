@echo off
powershell.exe -NoProfile -ExecutionPolicy RemoteSigned -File "%~dp0src\Runtime\TestSupport\RunRuntimeTests.ps1" --sql-coverage %*
exit /b %errorlevel%
