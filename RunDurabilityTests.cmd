@echo off
powershell.exe -NoProfile -ExecutionPolicy RemoteSigned -File "%~dp0src\Tests\EmbeddedSql.Durability\Run.ps1" %*
exit /b %errorlevel%
