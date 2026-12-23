@echo off
powershell.exe -NoProfile -ExecutionPolicy RemoteSigned -File "%~dp0src\Tests\FoxEmbeddedSql.Durability\Run.ps1" %*
exit /b %errorlevel%
